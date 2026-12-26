{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What the operator lets a session's container have of the host: its
directories and its network. The agent file asks (@sessionSandbox.mounts@,
@sessionSandbox.net@); whoever may write one is not necessarily trusted with
the server's account.

'resolveMounts' is the one check of a mount. It runs when an agent loads, for
an early and clear message, and again each time an instance is created or
started, on the spec the session was recorded with: that second check is the
one that holds, since a symlink can change after the load and a record can be
older than the server's options.

How a mount is judged, when they are restricted:

* The path is canonicalized first (@..@ and every symlink), and the resolved
  path is what podman is given, so what was checked is what is mounted.
* It must be in an allowed directory. A read-only allowance covers the
  directory and what is below it. A read-write one covers that directory
  only: a container that writes there could otherwise replace a directory
  below it by a symlink to anywhere, between the check of another session's
  mount and podman's use of it.
* A container engine's socket, and any directory above one, is refused even in
  an allowed directory: the socket is the server's account on the host.
-}
module System.Agents.SessionSandbox.Limits (
    HostMounts (..),
    AllowedMount (..),
    parseAllowedMount,
    allowedMountsProblem,
    resolveMounts,
    imageRefused,
    engineSockets,
) where

import Control.Exception (IOException, try)
import Data.Either (isRight)
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (canonicalizePath)
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute, normalise, splitDirectories, (</>))
import System.Posix.Files (getFileStatus, isSocket)
import System.Posix.User (getRealUserID)

import System.Agents.SessionSandbox.Spec (SandboxMount (..))

-- | A host directory the operator lets agents mount.
data AllowedMount = AllowedMount
    { amDir :: FilePath
    , amRw :: Bool
    -- ^ Also read-write, and then this directory only, not those below it.
    }
    deriving (Show, Eq)

-- | The operator's rule for host mounts.
data HostMounts
    = -- | Whatever the agent file says (the default).
      AnyHostMounts
    | -- | Only these; none when empty.
      OnlyHostMounts [AllowedMount]
    deriving (Show, Eq)

-- | @--session-sandbox-allow-mount DIR[:ro|:rw]@.
parseAllowedMount :: String -> Either String AllowedMount
parseAllowedMount raw
    | not (isAbsolute dir) = Left (show raw <> ": expected an absolute directory, with an optional :rw")
    | ':' `elem` dir = Left (show raw <> ": a path with a colon cannot be mounted, and the only modes are ro and rw")
    | otherwise = Right (AllowedMount (normalise dir) rw)
  where
    (dir, rw) = case (stripEnd ":rw" raw, stripEnd ":ro" raw) of
        (Just d, _) -> (d, True)
        (_, Just d) -> (d, False)
        _ -> (raw, False)
    stripEnd s t
        | s == drop (length t - length s) t = Just (take (length t - length s) t)
        | otherwise = Nothing

{- | Why a list of allowed directories cannot be enforced: one of them is
below a read-write one, so a container could replace it.
-}
allowedMountsProblem :: HostMounts -> IO (Maybe Text)
allowedMountsProblem = \case
    AnyHostMounts -> pure Nothing
    OnlyHostMounts allowed -> do
        dirs <- mapM (\a -> (,) a <$> canonicalizePath a.amDir) allowed
        pure $ case [(a, b) | (a, ca) <- dirs, a.amRw, (b, cb) <- dirs, ca /= cb, ca `contains` cb] of
            ((a, b) : _) ->
                Just $
                    "--session-sandbox-allow-mount "
                        <> Text.pack b.amDir
                        <> " is below "
                        <> Text.pack a.amDir
                        <> ", which is allowed read-write: a container writing there could replace it"
            [] -> Nothing

{- | The mounts as podman gets them, or why each refused one is. Messages name
the path as it was written, never what it resolves to.

The directories given are the server's own, where it writes the tool files of
stored agents: what is in them can be mounted read-only under any rule.
-}
resolveMounts :: HostMounts -> [FilePath] -> [SandboxMount] -> IO (Either [Text] [SandboxMount])
resolveMounts rule own mounts = do
    rs <- mapM one mounts
    let refused = [e | Left e <- rs]
    pure (if null refused then Right [m | Right m <- rs] else Left refused)
  where
    one :: SandboxMount -> IO (Either Text SandboxMount)
    one m
        -- podman's HOST:AT:MODE would read another path than the one checked
        | ':' `elem` m.mountHost || ':' `elem` m.mountAt = pure (Left (shown m <> " has a colon in its path, which podman cannot mount"))
        | otherwise = case rule of
            AnyHostMounts -> pure (Right m)
            OnlyHostMounts allowed -> do
                path <- canonicalizePath m.mountHost
                again <- canonicalizePath path
                dirs <- mapM (\a -> (,) a.amRw <$> canonicalizePath a.amDir) allowed
                sockets <- mapM canonicalizePath =<< engineSockets
                status <- try (getFileStatus path)
                ours <- mapM canonicalizePath own
                pure $ if not m.mountRw && path == again && any (`contains` path) ours && isRight status then Right m{mountHost = path} else verdict m path again dirs sockets (either (\(_ :: IOException) -> Nothing) (Just . isSocket) status)

    verdict :: SandboxMount -> FilePath -> FilePath -> [(Bool, FilePath)] -> [FilePath] -> Maybe Bool -> Either Text SandboxMount
    verdict m path again dirs sockets socket
        -- something changed it under us, or it could not be resolved
        | path /= again || ".." `elem` splitDirectories path = Left (notAllowed m)
        | any (\(rw, d) -> rw && d /= path && d `contains` path) dirs =
            Left (shown m <> " is refused: it is below a directory --session-sandbox-allow-mount allows read-write, which can only be mounted itself")
        | not (any (\(rw, d) -> d == path || (not rw && d `contains` path)) dirs) = Left (notAllowed m)
        | m.mountRw && not (any (\(rw, d) -> rw && d == path) dirs) =
            Left (shown m <> " is refused: --session-sandbox-allow-mount allows it read-only (append :rw to that directory to allow it read-write)")
        | socket == Just True || any (path `contains`) sockets =
            Left (shown m <> " is refused: it is or holds a container engine's socket, which gives control of the host")
        | socket == Nothing = Left (shown m <> " does not exist on this host")
        | ':' `elem` path = Left (shown m <> " resolves to a path with a colon, which podman cannot mount")
        | otherwise = Right m{mountHost = path}

    notAllowed, shown :: SandboxMount -> Text
    notAllowed m | rule == OnlyHostMounts [] = shown m <> " is refused: this server allows no host mounts (--session-sandbox-no-host-mounts)"
    notAllowed m = shown m <> " is refused: it is not in a directory allowed by --session-sandbox-allow-mount"
    shown m = "host directory " <> Text.pack m.mountHost

-- | Whether a canonical path is the other, or above it.
contains :: FilePath -> FilePath -> Bool
contains dir path = splitDirectories dir `isPrefixOf` splitDirectories path

{- | Where the sockets of the usual container engines are, whether or not they
exist now, with those the environment names.
-}
engineSockets :: IO [FilePath]
engineSockets = do
    uid <- getRealUserID
    runtime <- maybe [] pure <$> lookupEnv "XDG_RUNTIME_DIR"
    named <- mapM lookupEnv ["DOCKER_HOST", "CONTAINER_HOST"]
    let runDirs = ["/run", "/var/run", "/run/user/" <> show uid] <> runtime
    pure $
        [d </> s | d <- runDirs, s <- ["docker.sock", "podman/podman.sock", "containerd/containerd.sock", "crio/crio.sock"]]
            <> mapMaybe (fmap Text.unpack . (>>= Text.stripPrefix "unix://") . fmap Text.pack) named

{- | Why an image name cannot be given to podman: one that starts with a dash
is an option of @podman create@ (@--network=host@), and, when mounts are
restricted, one that names a host path (@oci-archive:\/path@) reads it.
-}
imageRefused :: HostMounts -> Text -> Maybe Text
imageRefused rule image
    | "-" `Text.isPrefixOf` name = Just ("image " <> image <> " is refused: an image name cannot start with a dash")
    | rule /= AnyHostMounts
    , any (`Text.isPrefixOf` Text.toLower name) ["dir:", "oci:", "oci-archive:", "docker-archive:", "ostree:", "sif:"] || "/" `Text.isPrefixOf` name || "." `Text.isPrefixOf` name =
        Just ("image " <> image <> " is refused: it is read from a host path, and host mounts are restricted on this server")
    | otherwise = Nothing
  where
    name = Text.strip image
