{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Reading the files of a session's sandbox for a person: a directory's
listing and one file's bytes, for the serve UI's file browser
(@GET /v1/sessions/:id/sandbox/files@ and @/sandbox/file@).

Both go through the backend's 'sbExec', as a tool call does (for podman,
@podman exec@ under its supervisor), never through the host's filesystem:
the instance is the boundary, so a path, a @..@ or a symbolic link is
resolved inside it. The commands are POSIX @sh@, @stat -c@ and @cat@, which
both coreutils and busybox images have.

A file larger than the cap is refused before it is read ('FileTooLarge'),
and the read stops at the cap whatever @stat@ said, for a file that grows.
-}
module System.Agents.SessionSandbox.Files (
    -- * Results
    FileEntry (..),
    DirListing (..),
    FileContent (..),
    FileError (..),
    fileErrorText,

    -- * Reading
    listDirectory,
    readSandboxFile,
    maxListedEntries,

    -- * Pure parts
    listScript,
    readScript,
    parseListing,
    contentTypeFor,
) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (IOException, try)
import Data.Aeson (ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, takeFileName)
import System.IO (Handle, hClose)
import System.Process (CreateProcess (..), StdStream (..), proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import System.Agents.SessionSandbox.Backend (ExecRequest (..))
import System.Agents.Tools.ScriptRuntime (Launch (..))

-- | One entry of a directory.
data FileEntry = FileEntry
    { feName :: Text
    , feType :: Text
    -- ^ @dir@, @file@, @link@ (a dangling link) or @other@ (a fifo, a socket, a device).
    , feLink :: Bool
    -- ^ A symbolic link; 'feType' is what it points at.
    , feSize :: Maybe Integer
    , feMtime :: Maybe Integer
    -- ^ Seconds since the epoch.
    }
    deriving (Show, Eq)

instance ToJSON FileEntry where
    toJSON e = Aeson.object ["name" .= e.feName, "type" .= e.feType, "link" .= e.feLink, "size" .= e.feSize, "mtime" .= e.feMtime]

data DirListing = DirListing
    { dlPath :: Text
    -- ^ The directory, resolved inside the instance (@pwd -P@).
    , dlEntries :: [FileEntry]
    -- ^ Directories first, then by name.
    , dlTruncated :: Bool
    -- ^ More than 'maxListedEntries' entries; the rest are left out.
    }
    deriving (Show, Eq)

instance ToJSON DirListing where
    toJSON l = Aeson.object ["path" .= l.dlPath, "entries" .= l.dlEntries, "truncated" .= l.dlTruncated]

data FileContent = FileContent
    { fcName :: Text
    -- ^ The file's name, for @Content-Disposition@.
    , fcContentType :: Text
    , fcBytes :: BS.ByteString
    }

data FileError
    = FileNotFound
    | -- | Not what was asked for: a directory asked as a file, a file as a directory, a fifo.
      FileWrongKind Text
    | FileDenied
    | -- | Its size and the cap, in bytes.
      FileTooLarge (Maybe Integer) Int
    | -- | The command failed or timed out.
      FileCommandFailed Text
    deriving (Show, Eq)

fileErrorText :: FileError -> Text
fileErrorText = \case
    FileNotFound -> "no such file or directory in the sandbox"
    FileWrongKind why -> why
    FileDenied -> "permission denied in the sandbox"
    FileTooLarge size cap -> "the file is " <> maybe "larger than the cap" (\s -> Text.pack (show s) <> " bytes, over the cap of") size <> " " <> Text.pack (show cap) <> " bytes (--session-sandbox-file-max-mb)"
    FileCommandFailed why -> why

-- | Entries listed at most; the rest are left out and the listing says so.
maxListedEntries :: Int
maxListedEntries = 5000

-- | How long one read may take.
readTimeoutMicros :: Int
readTimeoutMicros = 30 * 1000000

{- | @sh -c listScript agents-ls DIR MAX@: the resolved directory, a NUL,
then for each entry @D|L|TYPE|SIZE|MTIME@ NUL @NAME@ NUL, where D is @d@
for a directory (through a link), L is @l@ for a link, and the rest is
@stat -c '%F|%s|%Y'@ of what a link points at (of the link when dangling).
@TRUNCATED@ NUL ends a listing cut at MAX. Exit 3: no such directory; 4:
not a directory; 6: not allowed.
-}
listScript :: String
listScript =
    unlines
        [ "if ! cd -- \"$1\" 2>/dev/null; then"
        , "  if [ -d \"$1\" ]; then echo 'permission denied' >&2; exit 6"
        , "  elif [ -e \"$1\" ]; then echo 'not a directory' >&2; exit 4"
        , "  else echo 'no such directory' >&2; exit 3; fi"
        , "fi"
        , "pwd -P"
        , "printf '\\000'"
        , "n=0"
        , "for f in .* *; do"
        , "  case \"$f\" in .|..) continue;; esac"
        , "  [ -e \"$f\" ] || [ -L \"$f\" ] || continue"
        , "  n=$((n+1))"
        , "  if [ \"$n\" -gt \"$2\" ]; then printf 'TRUNCATED\\000'; break; fi"
        , "  if [ -d \"$f\" ]; then d=d; else d=-; fi"
        , "  if [ -L \"$f\" ]; then l=l; else l=-; fi"
        , "  m=$(stat -L -c '%F|%s|%Y' -- \"$f\" 2>/dev/null || stat -c '%F|%s|%Y' -- \"$f\" 2>/dev/null)"
        , "  printf '%s|%s|%s\\000%s\\000' \"$d\" \"$l\" \"$m\" \"$f\""
        , "done"
        ]

{- | @sh -c readScript agents-cat FILE MAX@: the file's bytes. Exit 3: no
such file; 4: not a regular file; 5: larger than MAX (its size on stderr);
6: not allowed.
-}
readScript :: String
readScript =
    unlines
        [ "f=$1"
        , "if [ -d \"$f\" ]; then echo 'is a directory' >&2; exit 4; fi"
        , "if [ ! -e \"$f\" ]; then echo 'no such file' >&2; exit 3; fi"
        , "if [ ! -f \"$f\" ]; then echo 'not a regular file' >&2; exit 4; fi"
        , "if [ ! -r \"$f\" ]; then echo 'permission denied' >&2; exit 6; fi"
        , "s=$(stat -L -c %s -- \"$f\") || exit 7"
        , "if [ \"$s\" -gt \"$2\" ]; then echo \"$s\" >&2; exit 5; fi"
        , "exec cat -- \"$f\""
        ]

-- | The listing a 'listScript' printed.
parseListing :: BS.ByteString -> Maybe DirListing
parseListing out = case BS.split 0 out of
    [] -> Nothing
    (dir : rest) -> Just (go (TextEnc.decodeUtf8Lenient (BS8.strip dir)) [] rest)
  where
    go dir acc = \case
        ("TRUNCATED" : _) -> DirListing dir (sortEntries acc) True
        (meta : name : more) | Just e <- entry meta name -> go dir (e : acc) more
        (_ : _ : more) -> go dir acc more
        _ -> DirListing dir (sortEntries acc) False
    entry meta name = case BS8.split '|' meta of
        (d : l : kind : size : mtime : _) ->
            Just
                FileEntry
                    { feName = TextEnc.decodeUtf8Lenient name
                    , feType = kindOf (d == "d") (l == "l") kind
                    , feLink = l == "l"
                    , feSize = readMaybe (BS8.unpack size)
                    , feMtime = readMaybe (BS8.unpack mtime)
                    }
        (d : l : _) -> Just (FileEntry (TextEnc.decodeUtf8Lenient name) (kindOf (d == "d") (l == "l") "") (l == "l") Nothing Nothing)
        _ -> Nothing
    kindOf isDir isLink kind
        | isDir = "dir"
        | "regular" `BS.isPrefixOf` kind = "file"
        | kind == "symbolic link" = "link"
        | isLink && BS.null kind = "link"
        | otherwise = "other"
    sortEntries = sortOn (\e -> (e.feType /= "dir", e.feName))

{- | A directory's listing, through an exec builder; a relative path (or
none) is taken from the workdir.
-}
listDirectory :: (ExecRequest -> Launch) -> FilePath -> FilePath -> IO (Either FileError DirListing)
listDirectory exec workdir path = do
    r <- runCapped (64 * 1024 * 1024) (exec (request workdir ["sh", "-c", listScript, "agents-ls", orDot path, show maxListedEntries]))
    pure $ case r of
        Left why -> Left (FileCommandFailed why)
        Right (ExitSuccess, out, _, False) -> maybe (Left (FileCommandFailed "could not read the listing")) Right (parseListing out)
        Right (ExitSuccess, _, _, True) -> Left (FileCommandFailed "the listing is too large")
        Right (ExitFailure c, _, err, _) -> Left (exitError c err Nothing 0)

-- | One file's bytes, at most @cap@ of them, through an exec builder.
readSandboxFile :: (ExecRequest -> Launch) -> FilePath -> Int -> FilePath -> IO (Either FileError FileContent)
readSandboxFile exec workdir cap path = do
    r <- runCapped cap (exec (request workdir ["sh", "-c", readScript, "agents-cat", path, show cap]))
    pure $ case r of
        Left why -> Left (FileCommandFailed why)
        Right (_, _, _, True) -> Left (FileTooLarge Nothing cap)
        Right (ExitSuccess, out, _, False) ->
            let name = Text.pack (takeFileName path)
             in Right (FileContent name (contentTypeFor (takeFileName path) out) out)
        Right (ExitFailure c, _, err, _) -> Left (exitError c err (readMaybe (BS8.unpack (BS8.strip err))) cap)

request :: FilePath -> [String] -> ExecRequest
request workdir argv = ExecRequest argv [] (Just workdir) Nothing False

orDot :: FilePath -> FilePath
orDot p = if null p then "." else p

exitError :: Int -> BS.ByteString -> Maybe Integer -> Int -> FileError
exitError code err size cap = case code of
    3 -> FileNotFound
    4 -> FileWrongKind (msg "not the right kind of file")
    5 -> FileTooLarge size cap
    6 -> FileDenied
    _ -> FileCommandFailed (msg ("the command failed with exit code " <> Text.pack (show code)))
  where
    msg dflt = let t = Text.strip (TextEnc.decodeUtf8Lenient (BS.take 2000 err)) in if Text.null t then dflt else t

{- | Run a launch with the host's environment (the backend's own command
runs with it, as in 'System.Agents.SessionSandbox.Manager.hookFor'), reading
at most @cap@ bytes of its output: the last field says the output went past
it, and the process is stopped then. 'Left' when it cannot start or takes
longer than 'readTimeoutMicros'.
-}
runCapped :: Int -> Launch -> IO (Either Text (ExitCode, BS.ByteString, BS.ByteString, Bool))
runCapped cap l = do
    hostEnv <- getEnvironment
    let cp =
            (proc l.launchCommand l.launchArgs)
                { env = Just (if null l.launchEnv then hostEnv else l.launchEnv)
                , cwd = l.launchCwd
                , std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = CreatePipe
                }
    r <- try $ timeout readTimeoutMicros $ withCreateProcess cp $ \min' mout merr ph -> case (min', mout, merr) of
        (Just hin, Just hout, Just herr) -> do
            hClose hin
            withAsync (drainKeeping herr) $ \errA -> do
                (out, over) <- readUpTo hout
                if over then terminateProcess ph else pure ()
                err <- wait errA
                c <- waitForProcess ph
                pure (c, out, err, over)
        _ -> pure (ExitFailure 1, "", "no pipes", False)
    pure $ case r of
        Left (e :: IOException) -> Left (Text.pack (show e))
        Right Nothing -> Left "reading from the sandbox timed out"
        Right (Just x) -> Right x
  where
    -- stderr to its end, keeping its first 64 KiB
    drainKeeping :: Handle -> IO BS.ByteString
    drainKeeping h = go [] 0
      where
        go acc n = do
            chunk <- BS.hGetSome h 65536
            if BS.null chunk
                then pure (BS.take 65536 (BS.concat (reverse acc)))
                else go (if n < 65536 then chunk : acc else acc) (n + BS.length chunk)
    readUpTo :: Handle -> IO (BS.ByteString, Bool)
    readUpTo h = go [] 0
      where
        go acc n = do
            chunk <- BS.hGetSome h 65536
            if BS.null chunk
                then pure (BS.concat (reverse acc), False)
                else
                    let n' = n + BS.length chunk
                     in if n' > cap then pure (BS.concat (reverse acc), True) else go (chunk : acc) n'

{- | The @Content-Type@ a file is served with: by its extension, else
@text/plain@ when its bytes are UTF-8 without a NUL, else
@application/octet-stream@.
-}
contentTypeFor :: FilePath -> BS.ByteString -> Text
contentTypeFor name bytes = case map toLower (takeExtension name) of
    ".png" -> "image/png"
    ".jpg" -> "image/jpeg"
    ".jpeg" -> "image/jpeg"
    ".gif" -> "image/gif"
    ".webp" -> "image/webp"
    ".svg" -> "image/svg+xml"
    ".ico" -> "image/x-icon"
    ".pdf" -> "application/pdf"
    ".html" -> "text/html; charset=utf-8"
    ".htm" -> "text/html; charset=utf-8"
    ".csv" -> "text/csv; charset=utf-8"
    ".tsv" -> "text/tab-separated-values; charset=utf-8"
    ".json" -> "application/json"
    ".md" -> "text/markdown; charset=utf-8"
    ".zip" -> "application/zip"
    ".gz" -> "application/gzip"
    ".tar" -> "application/x-tar"
    _
        | looksText -> "text/plain; charset=utf-8"
        | otherwise -> "application/octet-stream"
  where
    sample = BS.take 8192 bytes
    looksText = not (BS.elem 0 sample) && utf8Ok
    -- a sample cut inside a character is still text
    utf8Ok = any (\k -> either (const False) (const True) (TextEnc.decodeUtf8' (BS.take (BS.length sample - k) sample))) [0 .. min 3 (BS.length sample)]
