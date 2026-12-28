{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | MCP servers that run per session, inside the session's sandbox
(@todos/session-sandbox.md@ §9.2, decision 13).

An agent's tools are registered at load, before any session exists, so the
tool list of such a server is taken from a /probe instance/: an instance of
the agent's image with its mounts and no session, in which the server is
started and asked for its tools, and which is then removed. The list is
cached by image and server entry.

A session's own server starts at its first call to one of the server's
tools, through the session's sandbox ('SessionSandboxHook'), and is owned by
the session: it is stopped when the instance stops (the idle step, a manual
stop, a delete, shutdown), and the next call starts it again. A server that
exits fails the call with its name, and the next call starts it again.
-}
module System.Agents.SessionSandbox.Mcp (
    -- * The probe (load time)
    McpProbe (..),
    setMcpProbe,
    McpServerEntry (..),
    probeMcpTools,

    -- * Per-session servers
    sessionMcpToolbox,
    stopSessionMcp,
    runningSessionMcp,
) where

import Control.Concurrent.Async (poll)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (CreateProcess (..), proc)

import qualified Data.Aeson as Aeson
import qualified Network.JSONRPC as Rpc
import System.Agents.Session.Types (SessionId)
import System.Agents.SessionSandbox.Backend (ExecRequest (..))
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.SessionSandbox.Spec (SandboxSpec (..))
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.Tools.ScriptRuntime (Launch (..))

-- | What starts an MCP server: the entry of the agent file, its @env@ resolved.
data McpServerEntry = McpServerEntry
    { mseName :: Text
    , mseExecutable :: FilePath
    -- ^ A path inside the instance.
    , mseArgs :: [String]
    , mseEnv :: [(String, String)]
    -- ^ Passed through the exec, never at create.
    }
    deriving (Show, Eq)

{- | Runs an action against a fresh probe instance of a spec, given the
host command of an argv run inside it, and removes the instance after. Set
by the host that has a session sandbox backend.
-}
newtype McpProbe = McpProbe (forall a. SandboxSpec -> ((ExecRequest -> Launch) -> IO a) -> IO (Either Text a))

{-# NOINLINE probeRef #-}
probeRef :: IORef (Maybe McpProbe)
probeRef = unsafePerformIO (newIORef Nothing)

-- | The probe of this process' session sandbox backend (process-wide, as the tool runtime configuration).
setMcpProbe :: McpProbe -> IO ()
setMcpProbe = writeIORef probeRef . Just

{-# NOINLINE probeCache #-}
probeCache :: MVar (Map.Map (Text, Text, FilePath, [String], [String]) [McpToolbox.ToolDescription])
probeCache = unsafePerformIO (newMVar Map.empty)

-- | How long a server has to answer @initialize@ and @tools/list@.
discoverySeconds :: Int
discoverySeconds = 30

{- | The tools of a per-session server, from a probe instance of the
agent's image (cached by image and entry). Fails when this process has no
session sandbox backend, or when the server does not start or list its
tools in the instance.
-}
probeMcpTools :: Tracer IO McpToolbox.Trace -> SandboxSpec -> McpServerEntry -> IO (Either Text [McpToolbox.ToolDescription])
probeMcpTools tracer spec entry = do
    let key = (spec.specImage, entry.mseName, entry.mseExecutable, entry.mseArgs, map fst entry.mseEnv)
    cached <- Map.lookup key <$> readMVar probeCache
    case cached of
        Just tools -> pure (Right tools)
        Nothing ->
            readIORef probeRef >>= \case
                Nothing -> pure (Left (entry.mseName <> ": a per-session MCP server needs the session sandbox backend (--session-sandbox), to list its tools from the agent's image"))
                Just (McpProbe probe) -> do
                    r <- probe spec $ \execIn -> do
                        started <- startToolbox tracer entry (execIn (serverExec entry))
                        case started of
                            Left e -> pure (Left e)
                            Right tb -> do
                                tools <- readTVarIO tb.toolsList
                                McpToolbox.stopMcpToolbox tb
                                pure (Right tools)
                    case r of
                        Left e -> pure (Left (entry.mseName <> ": probe instance: " <> e))
                        Right (Left e) -> pure (Left e)
                        Right (Right tools) -> do
                            modifyMVar_ probeCache (pure . Map.insert key tools)
                            pure (Right tools)

serverExec :: McpServerEntry -> ExecRequest
serverExec entry = ExecRequest (entry.mseExecutable : entry.mseArgs) entry.mseEnv Nothing Nothing True

-- | Start a server from a host command and wait for its tool list.
startToolbox :: Tracer IO McpToolbox.Trace -> McpServerEntry -> Launch -> IO (Either Text McpToolbox.Toolbox)
startToolbox tracer entry launch = do
    let cp = (proc launch.launchCommand launch.launchArgs){env = if null launch.launchEnv then Nothing else Just launch.launchEnv, cwd = launch.launchCwd}
    r <- try (McpToolbox.initializeMcpToolbox tracer entry.mseName cp Nothing)
    case r of
        Left (e :: SomeException) -> pure (Left (entry.mseName <> ": the MCP server did not start: " <> Text.pack (show e)))
        Right tb -> do
            ok <- McpToolbox.waitForInitialDiscoveryTimeout (discoverySeconds * 1000000) tb
            if ok
                then pure (Right tb)
                else do
                    McpToolbox.stopMcpToolbox tb
                    pure (Left (entry.mseName <> ": the MCP server did not answer initialize and tools/list within " <> Text.pack (show discoverySeconds) <> "s"))

-------------------------------------------------------------------------------
-- Per-session servers
-------------------------------------------------------------------------------

{-# NOINLINE sessionServers #-}
sessionServers :: TVar (Map.Map (SessionId, Text) McpToolbox.Toolbox)
sessionServers = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE startLock #-}
startLock :: MVar ()
startLock = unsafePerformIO (newMVar ())

{- | The session's own server for this entry, started inside its sandbox
if it does not run (first call, or after a stop or a crash). The toolbox's
calls fail with the server's name if it exits during one.
-}
sessionMcpToolbox :: Tracer IO McpToolbox.Trace -> Maybe SessionSandboxHook -> SessionId -> McpServerEntry -> IO (Either Text McpToolbox.Toolbox)
sessionMcpToolbox tracer mHook sid entry = case mHook of
    Nothing -> pure (Left (entry.mseName <> ": this MCP server runs inside the session's sandbox, and this call has no session sandbox"))
    Just hook -> withMVar startLock $ \_ -> do
        let key = (sid, entry.mseName)
        existing <- Map.lookup key <$> readTVarIO sessionServers
        alive <- case existing of
            Nothing -> pure Nothing
            Just tb -> poll tb.job >>= \case
                Nothing -> pure (Just tb)
                Just _ -> do
                    McpToolbox.stopMcpToolbox tb
                    atomically $ modifyTVar' sessionServers (Map.delete key)
                    pure Nothing
        case alive of
            Just tb -> pure (Right (guarded tb))
            Nothing ->
                hook.sshExec (serverExec entry) >>= \case
                    Left e -> pure (Left (entry.mseName <> ": " <> e))
                    Right launch ->
                        startToolbox tracer entry launch >>= \case
                            Left e -> pure (Left e)
                            Right tb -> do
                                atomically $ modifyTVar' sessionServers (Map.insert key tb)
                                pure (Right (guarded tb))
  where
    -- a call to a server that exits fails instead of waiting forever
    guarded tb =
        tb
            { McpToolbox.callTool = \d args cb ->
                McpToolbox.callTool tb d args cb >>= \case
                    Just res -> pure (Just res)
                    Nothing ->
                        poll tb.job >>= \ended ->
                            pure (ended >> Just (Left (Rpc.ErrorObj (Text.unpack entry.mseName <> ": the MCP server exited during the call; the next call starts it again") (-32000) Aeson.Null)))
            }

-- | Stop the per-session servers of these sessions (§9.2: at the idle step, a stop, a delete, shutdown).
stopSessionMcp :: [SessionId] -> IO ()
stopSessionMcp sids = do
    stopped <- atomically $ do
        m <- readTVar sessionServers
        let (gone, kept) = Map.partitionWithKey (\(s, _) _ -> s `elem` sids) m
        writeTVar sessionServers kept
        pure (Map.elems gone)
    mapM_ McpToolbox.stopMcpToolbox stopped

-- | The names of a session's running servers, for @GET .../sandbox@.
runningSessionMcp :: SessionId -> IO [Text]
runningSessionMcp sid = do
    m <- readTVarIO sessionServers
    pure [n | (s, n) <- Map.keys m, s == sid]
