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

A command may run for a number of seconds ('CommandLimits'): the toolbox's
default, or what the call asks for, up to the toolbox's maximum. Then it is
stopped, with what it started.
-}
module System.Agents.Tools.SystemToolbox.Execute (
    executeCommand,
    executeCommandWithin,
    CommandOutput (..),

    -- * How long a command may run
    CommandLimits (..),
    commandLimits,
    commandTimeoutSeconds,
    maxCommandTimeoutSeconds,
    backgroundExample,
    waitExample,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, race, wait, withAsync)
import Control.Exception (IOException, SomeException, onException, try)
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as ByteStringChar8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose)
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), getPid, shell, waitForProcess, withCreateProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import System.Agents.Base (SystemToolboxDescription (..))
import System.Agents.Tools.Arguments (argumentProblem, invalidArguments)
import System.Agents.Tools.Bash (killGraceMicros, stopProcessGroup)
import System.Agents.Tools.SystemToolbox.Types (QueryError (..), maxWaitSeconds)

-- | Result of executing a command.
data CommandOutput = CommandOutput
    { commandOutputStdout :: !Text
    , commandOutputStderr :: !Text
    , commandOutputExitCode :: !Int
    }
    deriving (Show, Eq)

-- | How long the commands of a toolbox may run, in seconds.
data CommandLimits = CommandLimits
    { limitDefault :: !Int
    -- ^ A command whose call asks for nothing
    , limitMax :: !Int
    -- ^ The most a call can ask for
    }
    deriving (Show, Eq)

-- | 'limitDefault' when the agent file does not set it.
commandTimeoutSeconds :: Int
commandTimeoutSeconds = 30

-- | 'limitMax' when the agent file does not set it: as long as a @wait@.
maxCommandTimeoutSeconds :: Int
maxCommandTimeoutSeconds = maxWaitSeconds

{- | The limits an agent file sets, or what is wrong with them. Each of the two
settings moves the built-in value of the other out of its way; only when both
are set can they contradict each other.
-}
commandLimits :: SystemToolboxDescription -> Either String CommandLimits
commandLimits desc = do
    forM_ [("CommandTimeoutSeconds", mDefault), ("MaxCommandTimeoutSeconds", mMax)] $ \(name, mSeconds) ->
        forM_ mSeconds $ \n ->
            when (n < 1 || n > oneDay) $
                Left (name <> " of the system toolbox must be from 1 to " <> show oneDay <> " seconds, but is " <> show n)
    case (mDefault, mMax) of
        (Just d, Just m)
            | d > m -> Left ("CommandTimeoutSeconds of the system toolbox (" <> show d <> ") must not be more than its MaxCommandTimeoutSeconds (" <> show m <> ")")
            | otherwise -> Right (CommandLimits d m)
        (Just d, Nothing) -> Right (CommandLimits d (max d maxCommandTimeoutSeconds))
        (Nothing, Just m) -> Right (CommandLimits (min m commandTimeoutSeconds) m)
        (Nothing, Nothing) -> Right (CommandLimits commandTimeoutSeconds maxCommandTimeoutSeconds)
  where
    mDefault = systemToolboxCommandTimeoutSeconds desc
    mMax = systemToolboxMaxCommandTimeoutSeconds desc
    oneDay = 86400 :: Int

{- | Execute an arbitrary shell command, optionally filtered by a configured
approval command.

When a filter command is provided, the requested command is written to the
filter's stdin. The filter must emit a JSON object with an @acceptance@
field of either @"allowed"@ or @"refused"@ and an optional @note@ field.

What the call asks for is checked before the filter runs, and nothing is run
when it cannot be had. The time the filter takes does not count.
-}
executeCommand ::
    CommandLimits ->
    -- | Optional filter command (e.g. "/path/to/filter.sh")
    Maybe Text ->
    -- | When the Lua script that makes the call is stopped, if one does
    Maybe UTCTime ->
    -- | The seconds the call asks for
    Maybe Int ->
    -- | Command to execute
    Text ->
    IO (Either QueryError CommandOutput)
executeCommand limits mFilterCommand mDeadline mAsked requestedCommand = do
    refusal <- maybe (pure Nothing) (refusedLimit limits mDeadline) mAsked
    case refusal of
        Just problem -> pure $ Left $ SystemInfoError $ invalidArguments $ argumentProblem "timeout_seconds" problem
        Nothing -> do
            -- Run the filter if configured
            filterResult <- maybe (pure (Right FilterAllowed)) (runFilter requestedCommand) mFilterCommand
            case filterResult of
                Left err -> pure $ Left err
                Right FilterAllowed -> do
                    limit <- boundedBy mDeadline (fromMaybe (limitDefault limits) mAsked)
                    runCommandWithin limits limit requestedCommand
                Right (FilterRefused note) -> pure $ Left $ CommandRefusedError note

-- | 'executeCommand' with a limit in seconds, for a caller that asks for no other.
executeCommandWithin :: Int -> Maybe Text -> Text -> IO (Either QueryError CommandOutput)
executeCommandWithin seconds mFilterCommand =
    executeCommand (CommandLimits seconds seconds) mFilterCommand Nothing Nothing

{- | Why a call cannot have the seconds it asks for: they are not in the
toolbox's limits, or the script that makes the call is stopped before.
-}
refusedLimit :: CommandLimits -> Maybe UTCTime -> Int -> IO (Maybe Text)
refusedLimit limits mDeadline asked
    | asked < 1 = pure $ Just $ "expected a whole number from 1 to " <> tshow (limitMax limits) <> ", but got a smaller one. The command was not run"
    | asked > limitMax limits =
        pure . Just $
            "a command may run for at most "
                <> inSeconds (limitMax limits)
                <> " here, but the call asks for more. The command was not run. Ask for "
                <> tshow (limitMax limits)
                <> " or less. "
                <> inBackground limits
    | otherwise = maybe (pure Nothing) (fmap tooLate . secondsUntil) mDeadline
  where
    tooLate left
        | asked <= usable = Nothing
        | otherwise =
            Just $
                "the Lua script that makes the call is stopped in "
                    <> inSeconds (max 0 (floor left))
                    <> " (its toolbox's MaxExecutionTimeSeconds), before the time the call asks for is over. The command was not run. "
                    <> (if usable >= 1 then "Ask for at most " <> tshow usable <> ", or call it" else "Call it")
                    <> " from the model instead of from the script"
      where
        usable = floor left - 1 :: Int

-- | What ends a command.
data Limit = Limit
    { limitMicros :: !Int
    , limitReason :: !LimitReason
    }

data LimitReason
    = -- | The seconds of the call or of the toolbox
      OfTheCall !Int
    | -- | The end of the Lua script that makes the call
      OfTheScript

{- | A command of a script is stopped half a second before the script is, so
that the script gets the answer. One that starts in the script's last second
is left to the end of the script.
-}
boundedBy :: Maybe UTCTime -> Int -> IO Limit
boundedBy mDeadline asked = do
    mLeft <- traverse secondsUntil mDeadline
    pure $ case mLeft of
        Just left | left > 1, left - 0.5 < fromIntegral asked -> Limit (round ((left - 0.5) * 1000000)) OfTheScript
        _ -> Limit (asked * 1000000) (OfTheCall asked)

secondsUntil :: UTCTime -> IO Double
secondsUntil deadline = realToFrac . diffUTCTime deadline <$> getCurrentTime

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

{- | Run the requested shell command, with nothing to read on its input, up to
the limit. Then it is stopped with what it started ('stopWithDescendants'), and
the error has what it printed. It is stopped the same way when this thread is
cancelled.
-}
runCommandWithin :: CommandLimits -> Limit -> Text -> IO (Either QueryError CommandOutput)
runCommandWithin limits limit requestedCommand = do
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
                stop = stopWithDescendants ph
            -- The processes are stopped before the reading is: waiting for a
            -- process cannot be interrupted, so it has to end first.
            withAsync toItsEnd $ \running -> (`onException` stop) $ do
                ended <- race (threadDelay (limitMicros limit)) (wait running)
                case ended of
                    Right code -> Right <$> (CommandOutput <$> output <*> errors <*> pure (exitCodeToInt code))
                    Left () -> do
                        stop
                        Left <$> (stoppedError limits (limitReason limit) <$> output <*> errors)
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

{- | Stop a command: its process group ('stopProcessGroup'), and the processes
below it that have left the group, as what @timeout 60 make@ runs has. A process
whose parent has ended already and that is in another group is not found.
-}
stopWithDescendants :: ProcessHandle -> IO ()
stopWithDescendants ph = do
    mPid <- getPid ph
    outside <- case mPid of
        Nothing -> pure Map.empty
        Just pid -> Map.filter ((/= fromIntegral pid) . procGroup) . below [fromIntegral pid] <$> runningProcesses
    signalAll sigTERM outside
    stopProcessGroup (sigTERM, killGraceMicros) ph
    unless (Map.null outside) $ do
        now <- runningProcesses
        -- The same processes, not new ones with their numbers, and what they
        -- have started since.
        let still = Map.filterWithKey (\pid p -> fmap procStarted (Map.lookup pid outside) == Just (procStarted p)) now
        signalAll sigKILL (still <> below (Map.keys still) now)
  where
    signalAll :: Signal -> Map.Map Int Proc -> IO ()
    signalAll signal procs =
        forM_ (Map.keys procs) $ \pid ->
            try (signalProcess signal (fromIntegral pid)) :: IO (Either IOException ())

    below :: [Int] -> Map.Map Int Proc -> Map.Map Int Proc
    below parents procs
        | Map.null children = Map.empty
        | otherwise = children <> below (Map.keys children) (procs `Map.difference` children)
      where
        children = Map.filter ((`elem` parents) . procParent) procs

data Proc = Proc
    { procParent :: !Int
    , procGroup :: !Int
    , procStarted :: !ByteString
    }

-- | The machine's processes by number, from @/proc@: none where there is no such directory.
runningProcesses :: IO (Map.Map Int Proc)
runningProcesses = do
    names <- either (const []) id <$> (try (listDirectory "/proc") :: IO (Either IOException [FilePath]))
    Map.fromList . catMaybes <$> mapM described [pid | Just pid <- map readMaybe names]
  where
    described :: Int -> IO (Maybe (Int, Proc))
    described pid = do
        stat <- try (ByteString.readFile ("/proc/" <> show pid <> "/stat")) :: IO (Either IOException ByteString)
        pure $ do
            line <- either (const Nothing) Just stat
            -- pid (name) state parent group ... : the name can have any character.
            case ByteStringChar8.words (snd (ByteStringChar8.breakEnd (== ')') line)) of
                (_state : parent : rest@(grp : _))
                    | (started : _) <- drop 17 rest ->
                        (,) pid <$> (Proc <$> (fst <$> ByteStringChar8.readInt parent) <*> (fst <$> ByteStringChar8.readInt grp) <*> pure started)
                _ -> Nothing

-- | What a command that was stopped is answered with.
stoppedError :: CommandLimits -> LimitReason -> Text -> Text -> QueryError
stoppedError limits reason out err =
    SystemInfoError $
        Text.intercalate "\n" $
            [ whatStoppedIt
                <> " What it did until then is not undone, so look at that before you run it again. "
                <> moreTime
            ]
                <> section "stdout" out
                <> section "stderr" err
  where
    whatStoppedIt = case reason of
        OfTheCall n -> "the command did not end within " <> inSeconds n <> " and was stopped."
        OfTheScript -> "the command was stopped because the Lua script that started it has no time left (its toolbox's MaxExecutionTimeSeconds)."
    moreTime = case reason of
        OfTheCall n | n < limitMax limits -> "To give it more time, pass timeout_seconds, at most " <> tshow (limitMax limits) <> ". " <> inBackground limits
        OfTheCall _ -> "No call can have more time. " <> inBackground limits
        OfTheScript -> "timeout_seconds does not change that: call it from the model instead of from the script. " <> inBackground limits
    section name txt
        | Text.null (Text.strip txt) = []
        | otherwise = ["", "--- " <> name <> " until then ---", txt]

-- | What to do with a command that no call can wait for.
inBackground :: CommandLimits -> Text
inBackground limits =
    "A command that takes longer than "
        <> inSeconds (limitMax limits)
        <> " has to run in the background with its output in a file: "
        <> backgroundExample
        <> ", and later calls wait for it: "
        <> waitExample limits

-- | How to start a command that takes longer than a call may.
backgroundExample :: Text
backgroundExample = "./build.sh > build.log 2>&1 &"

-- | How to wait for it in a later call, which ends within the default limit.
waitExample :: CommandLimits -> Text
waitExample limits = "sleep " <> tshow (n - max 1 (n `div` 6)) <> "; tail build.log"
  where
    n = limitDefault limits

inSeconds :: Int -> Text
inSeconds n = tshow n <> (if n == 1 then " second" else " seconds")

tshow :: Int -> Text
tshow = Text.pack . show

-- | Decode bytes to text, replacing invalid UTF-8 bytes safely.
decodeLenient :: ByteString -> Text
decodeLenient = Text.decodeUtf8With lenientDecode

