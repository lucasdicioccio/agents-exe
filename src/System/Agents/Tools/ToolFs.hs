{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The file interface of the tools that touch files for the model
(@todos/session-sandbox.md@ §9, decision 10): the Developer Toolbox's
file, search and directory capabilities, its build command, and the Lua
@fs@ module.

'hostFs' is what those tools always did, on the machine the runtime runs
on. 'sandboxFs' does each operation with one command run inside the
session's instance (@cat@, @stat@, @find@, a write to a temporary file then
@mv@), so an image needs a POSIX shell and coreutils and nothing of ours.
Paths are then paths inside the instance, relative ones against its
@workdir@.

A 'FileSandbox' keeps working with either: 'fsValidateRead' and
'fsValidateWrite' canonicalise through the interface, so its predicates
read paths of the filesystem the tool works on.
-}
module System.Agents.Tools.ToolFs (
    -- * The interface
    ToolFs (..),
    FsError (..),
    fsErrorText,
    FileKind (..),
    FileStat (..),
    ExecOutput (..),

    -- * Implementations
    hostFs,
    sandboxFs,
    ExecRunner,
    localExecRunner,
    hookExecRunner,

    -- * Helpers
    fsIsHost,
    fsFileExists,
    fsDirExists,
    fsReadOrThrow,
    fsWriteOrThrow,
    fsValidateRead,
    fsValidateWrite,
    fsValidateAccess,
    toolFsFor,
    fsIgnoredPaths,
) where

import Control.Exception (IOException, SomeException, throwIO, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified System.Directory as Directory
import System.Exit (ExitCode (..))
import System.FilePath (dropTrailingPathSeparator, hasTrailingPathSeparator, makeRelative, splitDirectories, takeDirectory, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withTempFile)
import System.Process (CreateProcess (..), proc)
import qualified System.Process.ByteString as PBS
import Text.Read (readMaybe)

import System.Agents.FileSandbox (AccessResult (..), FileSandbox (..), FileSandboxConfig (..))
import qualified System.Agents.FileSandbox as FileSandbox
import System.Agents.FileSandbox.Predicate (PathError (..), evaluatePredicate', normalizePredicatePaths)
import System.Agents.SessionSandbox.Backend (ExecRequest (..))
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.Tools.DirectoryListing (FileEntry (..), FileType (..), IgnoreSource (..), IgnoredPaths (..), ListDirectoryOp (..), applyFilters, isHiddenFile)
import qualified System.Agents.Tools.DirectoryListing as DirectoryListing
import System.Agents.Tools.ScriptRuntime (Launch (..))
import System.Agents.OS.Security.FileScope (ScopeError (..))

data FsError
    = -- | Nothing at this path.
      FsNotFound FilePath
    | -- | The operation failed; the path and why.
      FsFailed FilePath Text
    deriving (Show, Eq)

fsErrorText :: FsError -> Text
fsErrorText = \case
    FsNotFound p -> "no such file or directory: " <> Text.pack p
    FsFailed p why -> Text.pack p <> ": " <> why

data FileKind = KindFile | KindDirectory | KindOther
    deriving (Show, Eq)

-- | What 'fsStat' says of a path, following symbolic links.
data FileStat = FileStat
    { fstKind :: FileKind
    , fstSize :: Integer
    , fstModified :: UTCTime
    }
    deriving (Show, Eq)

-- | What a command run by 'fsExec' printed, and how it ended.
data ExecOutput = ExecOutput
    { eoExit :: ExitCode
    , eoStdout :: ByteString
    , eoStderr :: ByteString
    }
    deriving (Show, Eq)

data ToolFs = ToolFs
    { fsName :: Text
    -- ^ @host@ or @sandbox@, for traces and messages.
    , fsRead :: FilePath -> IO (Either FsError ByteString)
    , fsReadMany :: [FilePath] -> IO [Either FsError ByteString]
    -- ^ Several files at once: one exec in a sandbox.
    , fsWriteAtomic :: FilePath -> ByteString -> IO (Either FsError ())
    {- ^ Through a temporary file in the same directory, then a rename;
    creates the missing parent directories.
    -}
    , fsWrite :: FilePath -> ByteString -> IO (Either FsError ())
    -- ^ In place, keeping the file; creates the missing parent directories.
    , fsMkdir :: FilePath -> IO (Either FsError ())
    -- ^ With its missing parents.
    , fsListNames :: FilePath -> IO (Either FsError [FilePath])
    -- ^ The names in a directory, hidden ones included.
    , fsStat :: FilePath -> IO (Either FsError (Maybe FileStat))
    -- ^ 'Nothing' when nothing is at the path.
    , fsCanonical :: FilePath -> IO (Either FsError FilePath)
    -- ^ Absolute, symbolic links resolved; the path need not exist.
    , fsRemove :: FilePath -> IO (Either FsError ())
    , fsListTree :: ListDirectoryOp -> IO (Either ScopeError [FileEntry])
    -- ^ The entries under a directory, filtered as the operation says.
    , fsExec :: [String] -> IO (Either FsError ExecOutput)
    -- ^ A command, from the working directory (the build command).
    }

fsIsHost :: ToolFs -> Bool
fsIsHost fs = fs.fsName == "host"

fsFileExists :: ToolFs -> FilePath -> IO Bool
fsFileExists fs p = fs.fsStat p >>= \case
    Right (Just st) -> pure (st.fstKind == KindFile)
    _ -> pure False

fsDirExists :: ToolFs -> FilePath -> IO Bool
fsDirExists fs p = fs.fsStat p >>= \case
    Right (Just st) -> pure (st.fstKind == KindDirectory)
    _ -> pure False

-- | 'fsRead' as an 'IOException' on failure, for code written around 'try'.
fsReadOrThrow :: ToolFs -> FilePath -> IO ByteString
fsReadOrThrow fs p = fs.fsRead p >>= either (throwIO . userError . Text.unpack . fsErrorText) pure

fsWriteOrThrow :: ToolFs -> FilePath -> ByteString -> IO ()
fsWriteOrThrow fs p b = fs.fsWriteAtomic p b >>= either (throwIO . userError . Text.unpack . fsErrorText) pure

-------------------------------------------------------------------------------
-- The host
-------------------------------------------------------------------------------

-- | The machine the runtime runs on: what the tools always did.
hostFs :: ToolFs
hostFs =
    ToolFs
        { fsName = "host"
        , fsRead = \p -> catchFs p (BS.readFile p)
        , fsReadMany = mapM (\p -> catchFs p (BS.readFile p))
        , fsWriteAtomic = \p b -> catchFs p (hostWriteAtomic p b)
        , fsWrite = \p b -> catchFs p (Directory.createDirectoryIfMissing True (takeDirectory p) >> BS.writeFile p b)
        , fsMkdir = \p -> catchFs p (Directory.createDirectoryIfMissing True p)
        , fsListNames = \p -> catchFs p (Directory.listDirectory p)
        , fsStat = \p -> catchFs p (hostStat p)
        , fsCanonical = \p -> catchFs p (Directory.canonicalizePath p)
        , fsRemove = \p -> catchFs p (Directory.removePathForcibly p)
        , fsListTree = DirectoryListing.listDirectory
        , fsExec = \case
            [] -> pure (Left (FsFailed "" "empty command"))
            (c : args) -> do
                r <- try (PBS.readCreateProcessWithExitCode (proc c args) BS.empty)
                pure $ case r of
                    Left (e :: SomeException) -> Left (FsFailed c (Text.pack (show e)))
                    Right (code, out, err) -> Right (ExecOutput code out err)
        }
  where
    hostStat p = do
        isFile <- Directory.doesFileExist p
        isDir <- Directory.doesDirectoryExist p
        if not isFile && not isDir
            then do
                exists <- Directory.doesPathExist p
                if exists
                    then Just <$> (FileStat KindOther 0 <$> Directory.getModificationTime p)
                    else pure Nothing
            else do
                size <- if isFile then Directory.getFileSize p else pure 0
                mtime <- Directory.getModificationTime p
                pure (Just (FileStat (if isFile then KindFile else KindDirectory) size mtime))

hostWriteAtomic :: FilePath -> ByteString -> IO ()
hostWriteAtomic p b = do
    let dir = takeDirectory p
    Directory.createDirectoryIfMissing True dir
    withTempFile dir ".write-file-range-tmp-" $ \tmp h -> do
        BS.hPut h b
        hClose h
        exists <- Directory.doesFileExist p
        if exists then Directory.removeFile p else pure ()
        Directory.renameFile tmp p

catchFs :: FilePath -> IO a -> IO (Either FsError a)
catchFs p act =
    try act >>= \case
        Right a -> pure (Right a)
        Left (e :: IOException)
            | isDoesNotExistError e -> pure (Left (FsNotFound p))
            | otherwise -> pure (Left (FsFailed p (Text.pack (show e))))

-------------------------------------------------------------------------------
-- A session sandbox
-------------------------------------------------------------------------------

{- | Runs one command inside the instance, with this standard input. The
'ExecRequest' names the argv, its variables and its working directory.
-}
type ExecRunner = ExecRequest -> ByteString -> IO (Either Text ExecOutput)

-- | The runner of a session's sandbox: the hook's exec, run on the host.
hookExecRunner :: SessionSandboxHook -> ExecRunner
hookExecRunner hook req input =
    hook.sshExec req >>= \case
        Left why -> pure (Left why)
        Right l -> runLaunch l input

{- | Runs the command on this machine, from the given directory: the
commands 'sandboxFs' sends, without an instance. For tests.
-}
localExecRunner :: FilePath -> ExecRunner
localExecRunner workdir req input = case req.erArgv of
    [] -> pure (Left "empty command")
    (c : args) -> runLaunch (Launch c args [] (Just (maybe workdir id req.erWorkdir))) input

runLaunch :: Launch -> ByteString -> IO (Either Text ExecOutput)
runLaunch l input = do
    let cp = (proc l.launchCommand l.launchArgs){cwd = l.launchCwd, env = if null l.launchEnv then Nothing else Just l.launchEnv}
    r <- try (PBS.readCreateProcessWithExitCode cp input)
    pure $ case r of
        Left (e :: SomeException) -> Left (Text.pack (show e))
        Right (code, out, err) -> Right (ExecOutput code out err)

{- | The filesystem of a session's instance, one command per operation.
The working directory is the instance's @workdir@, which relative paths
are read against.
-}
sandboxFs :: ExecRunner -> ToolFs
sandboxFs run =
    ToolFs
        { fsName = "sandbox"
        , fsRead = \p ->
            sh p readScript [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o -> pure $ case o.eoExit of
                    ExitSuccess -> Right o.eoStdout
                    ExitFailure 3 -> Left (FsNotFound p)
                    ExitFailure 4 -> Left (FsFailed p "is a directory")
                    _ -> Left (failed p o)
        , fsReadMany = \case
            [] -> pure []
            ps@(p0 : _) ->
                sh p0 readManyScript ps BS.empty >>= \case
                    Left e -> pure (map (const (Left e)) ps)
                    Right o -> pure (parseMany ps o.eoStdout)
        , fsWriteAtomic = \p b ->
            sh p writeScript [p] b >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit == ExitSuccess -> pure (Right ())
                    | otherwise -> pure (Left (failed p o))
        , fsWrite = \p b ->
            sh p "mkdir -p -- \"$(dirname -- \"$1\")\" && cat > \"$1\"" [p] b >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit == ExitSuccess -> pure (Right ())
                    | otherwise -> pure (Left (failed p o))
        , fsMkdir = \p ->
            sh p "mkdir -p -- \"$1\"" [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit == ExitSuccess -> pure (Right ())
                    | otherwise -> pure (Left (failed p o))
        , fsListNames = \p ->
            sh p "[ -e \"$1\" ] || exit 3; cd -- \"$1\" && ls -A1" [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o -> pure $ case o.eoExit of
                    ExitSuccess -> Right (map Text.unpack (filter (not . Text.null) (Text.lines (decode o.eoStdout))))
                    ExitFailure 3 -> Left (FsNotFound p)
                    _ -> Left (failed p o)
        , fsStat = \p ->
            sh p statScript [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit /= ExitSuccess -> pure (Left (failed p o))
                    | BS8.strip o.eoStdout == "missing" -> pure (Right Nothing)
                    | otherwise -> pure $ case parseStatLine (Text.strip (decode o.eoStdout)) of
                        Just (st, _, _) -> Right (Just st)
                        Nothing -> Left (FsFailed p ("unreadable stat output: " <> decode o.eoStdout))
        , fsCanonical = \p ->
            sh p "realpath -m -- \"$1\"" [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit == ExitSuccess -> pure (Right (Text.unpack (Text.strip (decode o.eoStdout))))
                    | otherwise -> pure (Left (failed p o))
        , fsRemove = \p ->
            sh p "rm -rf -- \"$1\"" [p] BS.empty >>= \case
                Left e -> pure (Left e)
                Right o
                    | o.eoExit == ExitSuccess -> pure (Right ())
                    | otherwise -> pure (Left (failed p o))
        , fsListTree = \op -> do
            let p = op.targetPath
                depth = if op.recursive then [] else ["-maxdepth", "1"]
                hidden = if op.includeHidden then [] else ["-name", ".*", "-prune", "-o"]
                -- skipped directories are pruned (a cap keeps argv short);
                -- every skipped path is also dropped from the output below
                skipped = concat [["-path", findGlobEscape (p </> dropTrailingPathSeparator s), "-prune", "-o"] | s <- take 200 (filter hasTrailingPathSeparator op.skipPaths)]
                script = "[ -d \"$1\" ] || exit 3; p=\"$1\"; shift; find -L \"$p\" -mindepth 1 \"$@\" -exec stat -L -c '%F|%s|%Y|%a|%n' {} +; exit 0"
            r <- run (execArgs script (p : depth <> hidden <> skipped)) BS.empty
            case r of
                Left why -> pure (Left (PathNotResolvable p (Text.unpack why)))
                Right o -> case o.eoExit of
                    ExitFailure 3 -> pure (Left (PathDoesNotExist p))
                    ExitFailure _ -> pure (Left (PathNotResolvable p (Text.unpack (decode o.eoStderr))))
                    ExitSuccess -> do
                        let entries = catMaybes [toEntry <$> parseStatLine l | l <- Text.lines (decode o.eoStdout)]
                            visible = DirectoryListing.dropSkipped op.skipPaths p [e | e <- entries, op.includeHidden || not (isHiddenFile e.fileEntryPath)]
                        Right . catMaybes <$> mapM (applyFilters op) visible
        , fsExec = \argv ->
            run (ExecRequest argv [] Nothing Nothing False) BS.empty >>= \case
                Left why -> pure (Left (FsFailed (unwords argv) why))
                Right o -> pure (Right o)
        }
  where
    sh :: FilePath -> Text -> [FilePath] -> ByteString -> IO (Either FsError ExecOutput)
    sh p script args input =
        run (execArgs script args) input >>= \case
            Left why -> pure (Left (FsFailed p why))
            Right o -> pure (Right o)
    execArgs :: Text -> [String] -> ExecRequest
    execArgs script args = ExecRequest (["sh", "-c", Text.unpack script, "agents-fs"] <> args) [] Nothing Nothing True
    readScript = "[ -e \"$1\" ] || exit 3; [ -d \"$1\" ] && exit 4; exec cat -- \"$1\""
    readManyScript = "for f; do if [ -f \"$f\" ] && [ -r \"$f\" ]; then n=$(wc -c < \"$f\"); printf '%s\\n' $n; head -c \"$n\" -- \"$f\"; elif [ -e \"$f\" ]; then printf -- '-2\\n'; else printf -- '-1\\n'; fi; done"
    -- the file keeps its mode; a new one gets 644
    writeScript = "d=$(dirname -- \"$1\"); mkdir -p -- \"$d\" && t=$(mktemp \"$d/.write-file-range-tmp-XXXXXX\") && cat > \"$t\" && { if [ -e \"$1\" ]; then chmod \"$(stat -L -c %a -- \"$1\")\" \"$t\"; else chmod 644 \"$t\"; fi; } && mv -f -- \"$t\" \"$1\""
    statScript = "[ -e \"$1\" ] || { echo missing; exit 0; }; exec stat -L -c '%F|%s|%Y|%a|%n' -- \"$1\""
    failed :: FilePath -> ExecOutput -> FsError
    failed p o = FsFailed p (let e = Text.strip (decode o.eoStderr) in if Text.null e then "exit " <> Text.pack (show o.eoExit) else e)
    toEntry :: (FileStat, Text, FilePath) -> FileEntry
    toEntry (st, mode, path) =
        let ftype = case st.fstKind of
                KindFile -> File
                KindDirectory -> Directory
                KindOther -> Other
         in FileEntry
                { fileEntryPath = path
                , fileEntryType = ftype
                , fileEntrySize = if ftype == File then Just st.fstSize else Nothing
                , fileEntryModifiedTime = st.fstModified
                , fileEntryPermissions = Text.pack (typeChar ftype : modeString mode)
                }
    typeChar = \case
        File -> '-'
        Directory -> 'd'
        Symlink -> 'l'
        Other -> '?'

decode :: ByteString -> Text
decode = Text.decodeUtf8With Text.lenientDecode

-- | A line of @stat -c '%F|%s|%Y|%a|%n'@: the stat, the mode and the name.
parseStatLine :: Text -> Maybe (FileStat, Text, FilePath)
parseStatLine l = case Text.splitOn "|" l of
    (kind : size : mtime : mode : rest@(_ : _)) -> do
        sz <- readMaybe (Text.unpack size)
        secs :: Integer <- readMaybe (Text.unpack mtime)
        let k
                | "regular" `Text.isPrefixOf` kind = KindFile
                | kind == "directory" = KindDirectory
                | otherwise = KindOther
        pure (FileStat k sz (posixSecondsToUTCTime (fromIntegral secs)), mode, Text.unpack (Text.intercalate "|" rest))
    _ -> Nothing

-- | @rwxr-xr-x@ from an octal mode such as @755@.
modeString :: Text -> String
modeString m =
    let digits = Text.unpack (Text.takeEnd 3 (Text.justifyRight 3 '0' m))
        one c = case readMaybe [c] :: Maybe Int of
            Just n -> [if n >= 4 then 'r' else '-', if n `mod` 4 >= 2 then 'w' else '-', if odd n then 'x' else '-']
            Nothing -> "---"
     in concatMap one digits

-- | The length-prefixed output of the read-many script.
parseMany :: [FilePath] -> ByteString -> [Either FsError ByteString]
parseMany [] _ = []
parseMany (p : ps) bytes =
    let (line, rest) = BS8.break (== '\n') bytes
        body = BS.drop 1 rest
     in case BS8.readInteger line of
            Just (-1, _) -> Left (FsNotFound p) : parseMany ps body
            Just (n, _)
                | n < 0 -> Left (FsFailed p "not a readable file") : parseMany ps body
                | otherwise ->
                    let (content, after) = BS.splitAt (fromIntegral n) body
                     in Right content : parseMany ps after
            Nothing -> map (\q -> Left (FsFailed q "unreadable output")) (p : ps)

-------------------------------------------------------------------------------
-- A file sandbox through the interface
-------------------------------------------------------------------------------

{- | 'System.Agents.FileSandbox.validateFileRead' with the path
canonicalised by the interface. On the host it is that function exactly.
-}
fsValidateRead :: ToolFs -> FileSandbox -> FilePath -> IO AccessResult
fsValidateRead fs sandbox path
    | fsIsHost fs = FileSandbox.validateFileRead sandbox path
    | otherwise =
    withCanonical fs path $ \canonical -> do
        predicateOk fs sandbox canonical >>= \case
            Left err -> pure (AccessDenied err)
            Right () -> case (sandboxConfig sandbox).fsbMaxFileSize of
                Nothing -> pure AccessGranted
                Just maxSize ->
                    fs.fsStat canonical >>= \case
                        Right (Just st) | st.fstKind == KindFile && st.fstSize > maxSize -> pure (AccessDenied (FileTooLarge canonical st.fstSize maxSize))
                        Left e -> pure (AccessDenied (PathIOError path (Text.unpack (fsErrorText e))))
                        _ -> pure AccessGranted

-- | 'System.Agents.FileSandbox.validateFileWrite' through the interface.
fsValidateWrite :: ToolFs -> FileSandbox -> FilePath -> IO AccessResult
fsValidateWrite fs sandbox path
    | fsIsHost fs = FileSandbox.validateFileWrite sandbox path
    | otherwise =
    withCanonical fs path $ \canonical -> do
        exists <- fsFileExists fs canonical
        let target = if exists then canonical else takeDirectory canonical
        either AccessDenied (const AccessGranted) <$> predicateOk fs sandbox target

-- | 'System.Agents.FileSandbox.validateFileAccess' through the interface.
fsValidateAccess :: ToolFs -> FileSandbox -> FilePath -> IO AccessResult
fsValidateAccess fs sandbox path
    | fsIsHost fs = FileSandbox.validateFileAccess sandbox path
    | otherwise =
        withCanonical fs path $ \canonical ->
            either AccessDenied (const AccessGranted) <$> predicateOk fs sandbox canonical

{- | The filesystem of a tool call (@todos/session-sandbox.md@ §9): its
session's sandbox when the session has one now, the host otherwise.
-}
toolFsFor :: Maybe SessionSandboxHook -> IO ToolFs
toolFsFor = \case
    Nothing -> pure hostFs
    Just hook -> do
        active <- hook.sshActive
        pure (if active then sandboxFs (hookExecRunner hook) else hostFs)

withCanonical :: ToolFs -> FilePath -> (FilePath -> IO AccessResult) -> IO AccessResult
withCanonical fs path k =
    fs.fsCanonical path >>= \case
        Left e -> pure (AccessDenied (PathIOError path (Text.unpack (fsErrorText e))))
        Right c -> k c

{- | The predicate on a canonical path. Relative paths in the predicate are
read against the working directory of the filesystem: the runtime's on
the host, the instance's @workdir@ in a sandbox.
-}
predicateOk :: ToolFs -> FileSandbox -> FilePath -> IO (Either PathError ())
predicateOk fs sandbox canonical = do
    base <- fs.fsCanonical "." >>= either (const Directory.getCurrentDirectory) pure
    evaluatePredicate' (normalizePredicatePaths base ((sandboxConfig sandbox).fsbPredicate)) canonical

-------------------------------------------------------------------------------
-- Ignored paths
-------------------------------------------------------------------------------

{- | What a recursive listing or search of a directory leaves out by default
('IgnoredPaths'), found with one command run where the files are (the host,
or the session's instance):

* in a git work tree, what @.gitignore@ ignores: @git ls-files --others
  --ignored --exclude-standard --directory@, which collapses an ignored
  directory to one line; nothing when the directory itself is ignored (the
  caller named it on purpose);
* elsewhere, or when git is missing or refuses, the directories named in
  'DirectoryListing.defaultSkippedDirNames', found with @find@;
* when neither command runs, nothing.

Hidden paths are not reported unless asked for: the listing leaves them out
anyway.
-}
fsIgnoredPaths :: ToolFs -> Bool -> FilePath -> IO IgnoredPaths
fsIgnoredPaths fs withHidden dir = do
    git <- fs.fsExec ["git", "-C", dir, "ls-files", "-z", "--others", "--ignored", "--exclude-standard", "--directory"]
    case git of
        Right o | o.eoExit == ExitSuccess ->
            pure $ IgnoredPaths IgnoredByGitignore $ case DirectoryListing.parseGitIgnoredOutput (decode o.eoStdout) of
                Nothing -> []
                Just ps -> visible ps
        _ -> do
            let names = concat (zipWith (\i n -> (if i == (0 :: Int) then [] else ["-o"]) <> ["-name", n]) [0 ..] DirectoryListing.defaultSkippedDirNames)
                hidden = if withHidden then [] else ["-name", ".*", "-prune", "-o"]
            found <- fs.fsExec (["find", "-H", dir, "-mindepth", "1"] <> hidden <> ["-type", "d", "("] <> names <> [")", "-prune", "-print"])
            pure $ IgnoredPaths IgnoredByDefaultList $ case found of
                -- find exits non-zero on an unreadable directory but still
                -- prints what it found
                Right o ->
                    visible $
                        DirectoryListing.normalizeIgnored
                            [makeRelative dir (Text.unpack l) <> "/" | l <- Text.lines (decode o.eoStdout), not (Text.null l)]
                Left _ -> []
  where
    visible ps
        | withHidden = ps
        | otherwise = [p | p <- ps, not (any isHiddenFile (splitDirectories p))]

{- | A path for @find -path@, its glob characters escaped. -}
findGlobEscape :: FilePath -> String
findGlobEscape = concatMap (\c -> if c `elem` ("*?[]\\" :: String) then ['\\', c] else [c])
