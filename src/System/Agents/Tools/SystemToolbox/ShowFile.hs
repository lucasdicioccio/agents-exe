{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @show-file@ capability: the tool @show_file(path, caption?)@, which
presents a file to the user in the agent's turn.

The file is read where the agent's other tools see it: inside the session's
sandbox when the session has one now (through the sandbox hook, as the bash
tool and the web UI's sandbox file routes do, with the same size cap), on
the host otherwise, through the toolbox's file sandbox (read permission
required; deny-all unless configured).

The result is a 'PresentedFile': stored in the session like other media, so
the web UI renders it, but the model is only told a short line about it
('System.Agents.Media.Types.presentedModelText').
-}
module System.Agents.Tools.SystemToolbox.ShowFile (
    executeShowFile,
    executeShowFileWith,
    showFileHostMaxBytes,
    presentedFrom,
) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (doesFileExist, getFileSize)
import System.FilePath (takeFileName)

import System.Agents.FileSandbox.Predicate (pathErrorText)
import System.Agents.Base (SystemToolCapability (..), SystemToolboxDescription (..))
import System.Agents.FileSandbox (AccessResult (..), validateFileRead)
import System.Agents.Media.Types (MediaAttachment (..), PresentedFile (..))
import System.Agents.SessionSandbox.Files (FileContent (..), contentTypeFor)
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.Tools.SystemToolbox.Types (QueryError (..), Toolbox (..))

{- | The largest file presented from the host: 20 MiB, the default of the
web UI's @--session-sandbox-file-max-mb@ (a file in a session sandbox is
capped by that flag itself).
-}
showFileHostMaxBytes :: Int
showFileHostMaxBytes = 20 * 1024 * 1024

-- | 'executeShowFileWith' with 'showFileHostMaxBytes'.
executeShowFile :: Toolbox -> Maybe SessionSandboxHook -> FilePath -> Maybe Text -> IO (Either QueryError PresentedFile)
executeShowFile = executeShowFileWith showFileHostMaxBytes

{- | Read the file to present: from the session's sandbox when it has one
now, else from the host within the toolbox's file sandbox, refusing a file
over @hostCap@ bytes there.
-}
executeShowFileWith :: Int -> Toolbox -> Maybe SessionSandboxHook -> FilePath -> Maybe Text -> IO (Either QueryError PresentedFile)
executeShowFileWith hostCap toolbox mHook path caption
    | SystemToolShowFile `notElem` toolbox.toolboxCapabilities = pure (Left (CapabilityNotEnabledError "show-file"))
    | null path = pure (Left (MissingParameterError "path"))
    | otherwise = do
        inSandbox <- maybe (pure False) (.sshActive) mHook
        case mHook of
            Just hook | inSandbox -> fromSessionSandbox hook
            _ -> fromHost
  where
    present :: Text -> BS.ByteString -> Either QueryError PresentedFile
    present name bytes = Right (presentedFrom toolbox path caption name bytes)

    fromSessionSandbox :: SessionSandboxHook -> IO (Either QueryError PresentedFile)
    fromSessionSandbox hook =
        hook.sshReadFile path >>= \case
            Left err -> pure (Left (SystemInfoError ("show-file: " <> err)))
            Right fc -> pure (present fc.fcName fc.fcBytes)

    fromHost :: IO (Either QueryError PresentedFile)
    fromHost = case toolbox.toolboxFileSandbox of
        Nothing -> pure (Left (FileAccessDeniedError path "no file sandbox is configured for show-file"))
        Just sandbox ->
            validateFileRead sandbox path >>= \case
                AccessDenied err -> pure (Left (FileAccessDeniedError path (pathErrorText err)))
                AccessGranted -> do
                    exists <- doesFileExist path
                    if not exists
                        then pure (Left (FileNotFoundError path))
                        else do
                            size <- getFileSize path
                            if size > fromIntegral hostCap
                                then pure (Left (FileTooLargeError path hostCap))
                                else
                                    try (BS.readFile path) >>= \case
                                        Left (e :: IOException) -> pure (Left (SystemInfoError ("show-file: could not read the file: " <> Text.pack (show e))))
                                        Right bytes
                                            -- a file that grew since its size was read
                                            | BS.length bytes > hostCap -> pure (Left (FileTooLargeError path hostCap))
                                            | otherwise -> pure (present (Text.pack (takeFileName path)) bytes)

{- | The presented file for these bytes: the MIME type from the name, or
sniffed (text or @application/octet-stream@), as the sandbox file routes
serve it, without its parameters.
-}
presentedFrom :: Toolbox -> FilePath -> Maybe Text -> Text -> BS.ByteString -> PresentedFile
presentedFrom toolbox path caption name bytes =
    PresentedFile
        { presentedMedia =
            MediaAttachment
                { mediaMimeType = Text.strip (Text.takeWhile (/= ';') (contentTypeFor (Text.unpack name) bytes))
                , mediaBase64Data = Text.decodeUtf8 (B64.encode bytes)
                , mediaFilename = Just name
                }
        , presentedPath = Text.pack path
        , presentedSize = BS.length bytes
        , presentedCaption = case fmap Text.strip caption of
            Just c | not (Text.null c) -> Just c
            _ -> Nothing
        , presentedToModel = toolbox.toolboxConfig.systemToolboxShowFileToModel == Just True
        }
