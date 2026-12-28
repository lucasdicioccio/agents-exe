{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The git repositories skills are loaded from.

A repository's files are kept per commit, in the user's cache directory
(@$XDG_CACHE_HOME\/agents-exe\/skills\/NAME-HASH\/COMMIT@), and never changed
there: skills' scripts run from that directory for as long as an agent lives,
and a session's sandbox mounts it, also after a restart.

* Each load asks the repository for the commit of its default branch, and
  clones when that commit is not there yet. When the repository cannot be
  reached, the last commit used is used again, and 'checkoutStale' says why.
* Two processes at once need no lock: each clones into a directory of its
  own, and an atomic rename puts the result in place. The first one wins.
* The address comes from an agent's configuration and the files from the
  repository, so neither is trusted with more than it needs: see
  'checkAddress', 'gitEnvironment' and 'escapingLinks'.
-}
module System.Agents.Tools.Skills.Git (
    GitSettings (..),
    defaultGitSettings,
    Checkout (..),
    checkoutRepository,
    checkoutSubdirectory,

    -- * Addresses
    checkAddress,
    redactAddress,
) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (IOException, onException, try)
import Control.Monad (filterM, unless, void)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString as ByteString
import Data.Char (isAlphaNum, isAscii, isControl, isHexDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as Text
import System.Directory (
    XdgDirectory (XdgCache),
    canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    getCurrentDirectory,
    getXdgDirectory,
    listDirectory,
    pathIsSymbolicLink,
    removePathForcibly,
    renameDirectory,
    renameFile,
 )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, makeRelative, splitDirectories, (</>))
import System.IO (Handle, IOMode (ReadMode), withFile)
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process (CreateProcess (..), StdStream (..), getPid, proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

import System.Agents.Tools.Skills.Types (GitUrl, Subdirectory)

data GitSettings = GitSettings
    { gitCacheDir :: FilePath
    -- ^ Where the files are kept, a directory per repository.
    , gitAskSeconds :: Int
    -- ^ Time limit to ask a repository for its latest commit.
    , gitCloneSeconds :: Int
    -- ^ Time limit of a clone.
    }
    deriving (Show, Eq)

defaultGitSettings :: IO GitSettings
defaultGitSettings = do
    dir <- getXdgDirectory XdgCache ("agents-exe" </> "skills")
    pure GitSettings{gitCacheDir = dir, gitAskSeconds = 30, gitCloneSeconds = 300}

-- | The files of a repository at one commit, without its @.git@ directory.
data Checkout = Checkout
    { checkoutDir :: FilePath
    , checkoutCommit :: Text
    , checkoutStale :: Maybe Text
    {- ^ Why the repository could not be asked or cloned, when these are the
    files of the last load that could.
    -}
    }
    deriving (Show, Eq)

-- | The files of a repository's default branch. Never throws an 'IOException'.
checkoutRepository :: GitSettings -> GitUrl -> IO (Either Text Checkout)
checkoutRepository settings rawUrl = do
    here <- getCurrentDirectory
    case checkAddress here rawUrl of
        Left err -> pure (Left err)
        Right url ->
            try (checkout settings url) >>= \case
                Right result -> pure result
                Left (e :: IOException) ->
                    pure (Left ("git repository " <> redactAddress url <> ": cannot keep its files in " <> Text.pack settings.gitCacheDir <> ": " <> Text.pack (show e)))

checkout :: GitSettings -> GitUrl -> IO (Either Text Checkout)
checkout settings url = do
    createDirectoryIfMissing True settings.gitCacheDir
    -- Programs are run from here: nobody else gets to look or write.
    setFileMode settings.gitCacheDir 0o700
    createDirectoryIfMissing True repoDir
    asked <- runGit settings.gitAskSeconds url ["ls-remote", "--quiet", "--", Text.unpack url, "HEAD"]
    case asked of
        Left err -> lastUsed ("cannot reach git repository " <> shown <> ": " <> err)
        Right out -> case [commit | [commit, "HEAD"] <- map Text.words (Text.lines out), isCommit commit] of
            (commit : _) -> do
                there <- doesDirectoryExist (dirOf commit)
                if there then use commit else clone
            [] -> pure (Left ("git repository " <> shown <> " has no commit on its default branch"))
  where
    shown = redactAddress url
    repoDir = settings.gitCacheDir </> Text.unpack (repositoryKey url)
    dirOf commit = repoDir </> Text.unpack commit
    currentFile = repoDir </> "current"

    use commit = do
        known <- readCurrent
        unless (known == Just commit) $
            withTempDirectory repoDir "current-" $ \tmp -> do
                Text.writeFile (tmp </> "current") commit
                renameFile (tmp </> "current") currentFile
        pure (Right (Checkout (dirOf commit) commit Nothing))

    lastUsed err =
        readCurrent >>= \case
            Nothing -> pure (Left err)
            Just commit -> do
                there <- doesDirectoryExist (dirOf commit)
                pure $ if there then Right (Checkout (dirOf commit) commit (Just err)) else Left err

    readCurrent = do
        content <- try (Text.readFile currentFile)
        pure $ case content of
            Right commit | isCommit commit -> Just commit
            Right _ -> Nothing
            Left (_ :: IOException) -> Nothing

    clone = withTempDirectory repoDir "clone-" $ \tmp -> do
        let new = tmp </> "repo"
        cloned <-
            runGit settings.gitCloneSeconds url $
                ["clone", "--quiet", "--depth", "1", "--single-branch", "--no-tags", "--no-local"]
                    <> ["--no-recurse-submodules", "--template=", "--", Text.unpack url, new]
        commitOf <- either (pure . Left) (const (runGit settings.gitAskSeconds url ["-C", new, "rev-parse", "HEAD"])) cloned
        case Text.strip <$> commitOf of
            Left err -> lastUsed ("cannot clone git repository " <> shown <> ": " <> err)
            Right commit
                | not (isCommit commit) -> pure (Left ("git repository " <> shown <> " has no commit on its default branch"))
                | otherwise -> do
                    -- It can hold the address with its password, and nothing needs it.
                    removePathForcibly (new </> ".git")
                    escaping <- escapingLinks new
                    case escaping of
                        (link : _) ->
                            pure . Left $
                                "git repository "
                                    <> shown
                                    <> " is refused: its symbolic link "
                                    <> Text.pack (makeRelative new link)
                                    <> " leads outside the repository"
                        [] -> do
                            moved <- try (renameDirectory new (dirOf commit))
                            there <- doesDirectoryExist (dirOf commit)
                            case moved of
                                -- another process was first, with the same files
                                Left (e :: IOException) | not there -> ioError e
                                _ -> use commit

-- | The directory of a repository to search for skills, given its @subdir@.
checkoutSubdirectory :: GitUrl -> Checkout -> Maybe Subdirectory -> IO (Either Text FilePath)
checkoutSubdirectory _ checked Nothing = pure (Right checked.checkoutDir)
checkoutSubdirectory url checked (Just subdir)
    | isAbsolute path || ".." `elem` splitDirectories path =
        pure (Left (inRepo <> "subdir " <> quoted <> " has to be a path inside the repository, without \"..\""))
    | otherwise = do
        let dir = checked.checkoutDir </> path
        there <- doesDirectoryExist dir
        pure $ if there then Right dir else Left (inRepo <> "there is no directory " <> quoted <> " at commit " <> Text.take 12 checked.checkoutCommit)
  where
    path = Text.unpack subdir
    quoted = Text.pack (show path)
    inRepo = "git repository " <> redactAddress url <> ": "

isCommit :: Text -> Bool
isCommit t = Text.length t >= 40 && Text.all isHexDigit t

-- | A directory name for a repository: its last part, and a hash of its address.
repositoryKey :: GitUrl -> Text
repositoryKey url = name <> "-" <> Text.take 16 (Text.pack (show digest))
  where
    digest = hash (Text.encodeUtf8 url) :: Digest SHA256
    name = Text.take 40 (Text.filter ok (Text.takeWhileEnd (`notElem` ['/', ':']) (Text.dropWhileEnd (== '/') url)))
    ok c = isAscii c && (isAlphaNum c || c `elem` ("-_." :: String))

{- | The symbolic links below a directory that lead out of it. A skill is read,
run and mounted into sandboxes by its path, so such a link would give a
repository the host's files.
-}
escapingLinks :: FilePath -> IO [FilePath]
escapingLinks root = do
    canonicalRoot <- canonicalizePath root
    let inside target = splitDirectories canonicalRoot `isPrefixOf` splitDirectories target
        go dir = do
            entries <- map (dir </>) <$> listDirectory dir
            links <- filterM pathIsSymbolicLink entries
            escaping <- filterM (fmap (not . inside) . canonicalizePath) links
            dirs <- filterM doesDirectoryExist (filter (`notElem` links) entries)
            (escaping <>) . concat <$> mapM go dirs
    go root

-------------------------------------------------------------------------------
-- Addresses
-------------------------------------------------------------------------------

{- | The address to give to git, with a relative path taken from the given
directory, or why it is refused.

Skills are programs that run with this process's account, so only transports
that say who answers are accepted: @https@, @ssh@ (also as
@user\@host:path@) and the local file system. That leaves out @http@ and
@git@, where anybody on the way can answer, and the transports that run a
command (@ext::@, @fd::@). 'gitEnvironment' holds git to the same list, for
redirects and rewritten addresses.
-}
checkAddress :: FilePath -> GitUrl -> Either Text GitUrl
checkAddress here url
    | Text.null (Text.strip url) = Left "a git skill source has an empty url"
    | Text.any isControl url = refused "it has a control character"
    | "-" `Text.isPrefixOf` url = refused "it starts with a dash, which git would read as an option"
    | (transport, rest) <- Text.breakOn "::" url
    , not (Text.null rest)
    , not (Text.null transport)
    , Text.all (\c -> isAlphaNum c || c `elem` ("+-." :: String)) transport =
        refused ("transport \"" <> transport <> "::\" is not allowed; " <> allowed)
    | (scheme, rest) <- Text.breakOn "://" url
    , not (Text.null rest) =
        if
            | Text.toLower scheme `notElem` ["https", "ssh", "file"] -> refused ("\"" <> scheme <> "://\" is not allowed; " <> allowed)
            | "-" `Text.isPrefixOf` hostOf (Text.drop 3 rest) -> dashHost
            | otherwise -> Right url
    | (host, rest) <- Text.breakOn ":" url
    , not (Text.null rest)
    , not (Text.any (== '/') host) =
        if "-" `Text.isPrefixOf` hostOf host then dashHost else Right url
    | otherwise = Right (Text.pack (here </> Text.unpack url))
  where
    refused why = Left ("git repository " <> redactAddress url <> " is refused: " <> why)
    allowed = "use https://, ssh:// (or user@host:path), file:// or a local path"
    dashHost = refused "its host name starts with a dash"
    hostOf = snd . Text.breakOnEnd "@" . Text.takeWhile (/= '/')

-- | The user part of an address, with what in it is a secret.
addressSecret :: GitUrl -> Maybe Text
addressSecret url
    | Text.null rest || Text.null user = Nothing
    | Text.toLower scheme == "ssh" = case Text.breakOn ":" user of
        (_, password) | not (Text.null password) -> Just (Text.drop 1 password)
        _ -> Nothing
    | otherwise = Just user
  where
    (scheme, rest) = Text.breakOn "://" url
    user = Text.dropEnd 1 (fst (Text.breakOnEnd "@" (Text.takeWhile (/= '/') (Text.drop 3 rest))))

-- | An address, or a message about it, without the password or token in it.
redact :: GitUrl -> Text -> Text
redact url message = case addressSecret url of
    Just secret | not (Text.null secret) -> Text.replace secret "***" message
    _ -> message

redactAddress :: GitUrl -> Text
redactAddress url = redact url url

-------------------------------------------------------------------------------
-- Running git
-------------------------------------------------------------------------------

{- | Run git and give what it printed, or why it failed, in words for the user.

It has no terminal to ask anything on: it is a session of its own, reads
nothing, and is killed with its children at the time limit.
-}
runGit :: Int -> GitUrl -> [String] -> IO (Either Text Text)
runGit seconds url args = do
    environment <- gitEnvironment <$> getEnvironment
    result <- try $ withFile "/dev/null" ReadMode $ \nothing -> do
        let process =
                (proc "git" (safety <> args))
                    { env = Just environment
                    , std_in = UseHandle nothing
                    , std_out = CreatePipe
                    , std_err = CreatePipe
                    , close_fds = True
                    , new_session = True
                    }
        withCreateProcess process $ \_ mOut mErr ph -> case (mOut, mErr) of
            (Just hOut, Just hErr) -> do
                let kill = getPid ph >>= mapM_ (\pid -> try (signalProcessGroup sigKILL pid) >>= \(_ :: Either IOException ()) -> pure ())
                    run = collecting hOut $ \readOut -> collecting hErr $ \readErr -> do
                        code <- waitForProcess ph
                        (,,) code <$> readOut <*> readErr
                finished <- timeout (seconds * 1000000) run `onException` kill
                case finished of
                    Nothing -> Nothing <$ kill
                    Just done -> pure (Just done)
            _ -> error "runGit: process pipes were not created"
    pure $ case result of
        Left (e :: IOException)
            | isDoesNotExistError e -> Left "the git command is not installed, or not on the PATH"
            | otherwise -> Left ("git did not run: " <> Text.pack (show e))
        Right Nothing -> Left ("git " <> verb <> " took more than " <> Text.pack (show seconds) <> " seconds and was stopped")
        Right (Just (ExitSuccess, out, _)) -> Right (decode out)
        Right (Just (ExitFailure code, _, err)) -> Left (failure code (Text.strip (decode err)))
  where
    decode = Text.decodeUtf8With lenientDecode
    verb = maybe "" Text.pack (listToMaybe args)

    -- No hooks of the user's, and nothing fetched beyond the repository.
    safety = ["-c", "core.hooksPath=/dev/null", "-c", "submodule.recurse=false"]

    failure code err
        | Text.null err = "git " <> verb <> " exited with code " <> Text.pack (show code)
        | any (`Text.isInfixOf` err) ["terminal prompts disabled", "Permission denied", "Host key verification failed", "Authentication failed"] =
            said <> " (git cannot ask for a password or a confirmation here: set up a credential helper or an ssh agent, and check that git can read the repository in a terminal)"
        | otherwise = said
      where
        said = Text.take 1000 (redact url err)

{- | Read a pipe while an action runs. The action gets what was read, once it
asks: the end of the pipe is waited for only shortly, because a background
process of ssh (@ControlPersist@) can hold it open long after git is done.
-}
collecting :: Handle -> (IO ByteString.ByteString -> IO a) -> IO a
collecting h action = do
    chunks <- newIORef []
    let loop = do
            chunk <- ByteString.hGetSome h 32768
            unless (ByteString.null chunk) $ modifyIORef' chunks (chunk :) >> loop
    withAsync loop $ \reader -> action $ do
        void (timeout 1000000 (wait reader))
        ByteString.concat . reverse <$> readIORef chunks

{- | This process's environment, for a git that must not ask for anything, use
another transport than those of 'checkAddress', or work on the repository of
a git command this process was started by (a hook sets @GIT_DIR@).
-}
gitEnvironment :: [(String, String)] -> [(String, String)]
gitEnvironment inherited = set <> [(k, v) | (k, v) <- inherited, k `notElem` map fst set, k `notElem` unset]
  where
    set =
        [ ("GIT_TERMINAL_PROMPT", "0")
        , ("GIT_ASKPASS", "") -- set and empty: also not core.askPass or SSH_ASKPASS
        , ("SSH_ASKPASS_REQUIRE", "never")
        , ("GCM_INTERACTIVE", "never")
        , ("GIT_ALLOW_PROTOCOL", "https:ssh:file")
        , ("LC_ALL", "C")
        ]
    unset =
        ["GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE", "GIT_OBJECT_DIRECTORY"]
            <> ["GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE", "GIT_PREFIX", "GIT_SHALLOW_FILE", "GIT_TEMPLATE_DIR"]
