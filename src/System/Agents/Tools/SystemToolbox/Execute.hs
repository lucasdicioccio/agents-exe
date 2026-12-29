{-# LANGUAGE ScopedTypeVariables #-}
{- | Arbitrary command execution for the SystemToolbox.

This module implements the @execute-command@ capability. When the capability
is enabled, the LLM can ask the toolbox to run an arbitrary shell command.

If the toolbox configuration includes a 'systemToolboxCommandFilter', the
requested command is first passed on stdin to that filter command. The filter
must print a single JSON object on stdout:

> {"acceptance":"allowed", "note":"optional explanation"}
> {"acceptance":"refused", "note":"reason for refusal"}

Any other output (including malformed JSON, missing fields, or non-zero exit)
is treated as an invalid filter output and the tool call is rejected.

When no filter is configured, commands are executed directly.

A command may run for 'commandTimeoutSeconds'. Then it is stopped, with what it
started.
-}
module System.Agents.Tools.SystemToolbox.Execute (
    executeCommand,
    executeCommandWithin,
    CommandOutput (..),
    commandTimeoutSeconds,
    backgroundExample,
    waitExample,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, race, wait, withAsync)
import Control.Exception (IOException, SomeException, onException, try)
import Control.Monad (unless)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose)
import System.Posix.Signals (sigTERM)
import System.Process (CreateProcess (..), StdStream (..), shell, waitForProcess, withCreateProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)

import System.Agents.Tools.Bash (killGraceMicros, stopProcessGroup)
import System.Agents.Tools.SystemToolbox.Types (QueryError (..))

-- | Result of executing a command.
data CommandOutput = CommandOutput
    { commandOutputStdout :: !Text
    , commandOutputStderr :: !Text
    , commandOutputExitCode :: !Int
    }
    deriving (Show, Eq)

-- | How long a command may run, in seconds.
commandTimeoutSeconds :: Int
commandTimeoutSeconds = 30

-- | Execute an arbitrary shell command, optionally filtered by a configured
-- approval command.
--
-- When a filter command is provided, the requested command is written to the
-- filter's stdin. The filter must emit a JSON object with an @acceptance@
-- field of either @"allowed"@ or @"refused"@ and an optional @note@ field.
executeCommand ::
    -- | Optional filter command (e.g. "/path/to/filter.sh")
    Maybe Text ->
    -- | Command to execute
    Text ->
    IO (Either QueryError CommandOutput)
executeCommand = executeCommandWithin commandTimeoutSeconds

-- | 'executeCommand' with a limit in seconds.
executeCommandWithin :: Int -> Maybe Text -> Text -> IO (Either QueryError CommandOutput)
executeCommandWithin seconds mFilterCommand requestedCommand = do
    -- Run the filter if configured
    filterResult <- maybe (pure (Right FilterAllowed)) (runFilter requestedCommand) mFilterCommand
    case filterResult of
        Left err -> pure $ Left err
        Right FilterAllowed -> runCommandWithin seconds requestedCommand
        Right (FilterRefused note) -> pure $ Left $ CommandRefusedError note

-- | Internal result of running the filter command.
data FilterResult
    = FilterAllowed
    | FilterRefused !Text
    deriving (Show, Eq)

-- | Run the configured filter command with the requested command on stdin.
runFilter :: Text -> Text -> IO (Either QueryError FilterResult)
runFilter requestedCommand filterCommand = do
    result <- try $ readCreateProcessWithExitCode (shell (Text.unpack filterCommand)) (Text.encodeUtf8 requestedCommand)
    case result of
        Left (e :: SomeException) ->
            pure $ Left $ InvalidFilterOutputError $ "Filter command failed: " <> Text.pack (show e)
        Right (ExitFailure code, _, err) ->
            pure $ Left $ InvalidFilterOutputError $ "Filter command exited with code " <> Text.pack (show code) <> ": " <> decodeLenient err
        Right (ExitSuccess, out, _) ->
            pure $ parseFilterOutput out

-- | Parse the filter command's stdout as a JSON acceptance object.
parseFilterOutput :: ByteString -> Either QueryError FilterResult
parseFilterOutput out =
    case Aeson.eitherDecode (LByteString.fromStrict out) of
        Left jsonErr ->
            Left $ InvalidFilterOutputError $ "Filter output is not valid JSON: " <> Text.pack jsonErr
        Right value ->
            case Aeson.parseEither parseFilterResponse value of
                Left parseErr ->
                    Left $ InvalidFilterOutputError $ "Filter output missing required fields: " <> Text.pack parseErr
                Right (acceptance, mNote) ->
                    case acceptance of
                        "allowed" -> Right FilterAllowed
                        "refused" -> Right $ FilterRefused $ fromMaybe "Command refused by filter" mNote
                        other ->
                            Left $ InvalidFilterOutputError $ "Filter returned unknown acceptance value: " <> other

-- | Parser for the filter's JSON response.
parseFilterResponse :: Aeson.Value -> Aeson.Parser (Text, Maybe Text)
parseFilterResponse = Aeson.withObject "FilterResponse" $ \v ->
    (,) <$> v Aeson..: "acceptance" <*> v Aeson..:? "note"

{- | Run the requested shell command, with nothing to read on its input, for at
most that many seconds. At the limit it is stopped with every process it
started and still has in its process group, and the error has what it printed.
-}
runCommandWithin :: Int -> Text -> IO (Either QueryError CommandOutput)
runCommandWithin seconds requestedCommand = do
    result <- try $ do
        out <- newIORef []
        err <- newIORef []
        withCreateProcess (shell (Text.unpack requestedCommand)){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True} $ \mIn mOut mErr ph -> do
            mapM_ hClose mIn
            let output = decodeLenient . ByteString.concat . reverse <$> readIORef out
                errors = decodeLenient . ByteString.concat . reverse <$> readIORef err
                toItsEnd = do
                    concurrently_ (mapM_ (drain out) mOut) (mapM_ (drain err) mErr)
                    waitForProcess ph
                stop = stopProcessGroup (sigTERM, killGraceMicros) ph
            -- The processes are stopped before the reading is: waiting for a
            -- process cannot be interrupted, so it has to end first.
            withAsync toItsEnd $ \running -> (`onException` stop) $ do
                ended <- race (threadDelay (seconds * 1000000)) (wait running)
                case ended of
                    Right code -> Right <$> (CommandOutput <$> output <*> errors <*> pure (exitCodeToInt code))
                    Left () -> do
                        stop
                        Left <$> (stoppedError seconds <$> output <*> errors)
    pure $ case result of
        Left (e :: IOException) -> Left $ SystemInfoError $ "Command execution failed: " <> Text.pack (show e)
        Right ended -> ended
  where
    drain :: IORef [ByteString] -> Handle -> IO ()
    drain ref h = do
        chunk <- ByteString.hGetSome h 32768
        unless (ByteString.null chunk) $ modifyIORef' ref (chunk :) >> drain ref h

    exitCodeToInt :: ExitCode -> Int
    exitCodeToInt ExitSuccess = 0
    exitCodeToInt (ExitFailure n) = n

-- | What a command that was stopped at the limit is answered with.
stoppedError :: Int -> Text -> Text -> QueryError
stoppedError seconds out err =
    SystemInfoError $
        Text.intercalate "\n" $
            [ "the command did not end within " <> Text.pack (show seconds) <> " seconds and was stopped. What it did until then is not undone, so look at that before you run it again. "
                <> "A command that takes longer has to run in the background with its output in a file: " <> backgroundExample <> ", and later calls wait for it: " <> waitExample
            ]
                <> section "stdout" out
                <> section "stderr" err
  where
    section name txt
        | Text.null (Text.strip txt) = []
        | otherwise = ["", "--- " <> name <> " until then ---", txt]

-- | How to start a command that may take longer than 'commandTimeoutSeconds'.
backgroundExample :: Text
backgroundExample = "./build.sh > build.log 2>&1 &"

-- | How to wait for it in a later call, which has the same limit.
waitExample :: Text
waitExample = "sleep 25; tail build.log"

-- | Decode bytes to text, replacing invalid UTF-8 bytes safely.
decodeLenient :: ByteString -> Text
decodeLenient = Text.decodeUtf8With lenientDecode

