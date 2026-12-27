{- | What a tool sees of its session's sandbox (@todos/session-sandbox.md@
§9): a way to turn the host command it prepared into one that runs inside
the session's instance. The runner puts one in each tool call's context for
a session that has a sandbox; tools that find none run on the host, as they
always did.
-}
module System.Agents.SessionSandbox.Hook (
    SessionSandboxHook (..),
    insideRuntimeConfig,
) where

import qualified Data.Aeson as Aeson
import Data.Text (Text)

import System.Agents.SessionSandbox.Backend (ExecRequest)
import System.Agents.SessionSandbox.Files (FileContent)
import System.Agents.Tools.ScriptRuntime (Launch, SandboxMechanism (..), ToolRuntimeConfig (..))

data SessionSandboxHook = SessionSandboxHook
    { sshActive :: IO Bool
    {- ^ Whether the session has a sandbox now. A session without one runs
    its tools on the host, exactly as before.
    -}
    , sshWrap :: Launch -> IO (Either Text Launch)
    {- ^ Make sure the instance runs, then give the host command that runs
    this launch inside it: its command and arguments, its variables (all
    of them, so only those the call sets, none of the host's), and its working
    directory (the sandbox's @workdir@ when it has none). Fails closed: a 'Left' is the
    tool's error, the tool never runs on the host instead.
    -}
    , sshExec :: ExecRequest -> IO (Either Text Launch)
    -- ^ The same, for a plain command (file operations, MCP servers).
    , sshStatus :: IO (Maybe Aeson.Value)
    -- ^ The @sandbox@ capability's @status@: the record, its snapshots and limits.
    , sshSnapshot :: Maybe Text -> IO (Either Text Aeson.Value)
    -- ^ The @sandbox@ capability's @snapshot@ (@reason: manual@), with a label.
    , sshReadFile :: FilePath -> IO (Either Text FileContent)
    {- ^ One file's bytes, read inside the instance (started when it is not
    running, as for a tool call) by 'System.Agents.SessionSandbox.Files.readSandboxFile',
    capped like the web UI's sandbox file routes (@--session-sandbox-file-max-mb@).
    A relative path is read from the sandbox's @workdir@. For @show-file@.
    -}
    }

{- | The tool runtime configuration for a tool that runs inside an instance
(§9.1): @runtime.sandbox@ is enforced by bwrap inside, whatever the host
offers, and Landlock, which needs the agents-exe binary, is refused.
-}
insideRuntimeConfig :: ToolRuntimeConfig -> Either Text ToolRuntimeConfig
insideRuntimeConfig cfg = case cfg.sandboxMechanism of
    Just SandboxLandlock -> Left "runtime.sandbox: --sandbox landlock cannot confine a tool that runs inside a session sandbox (only bwrap runs inside the instance)"
    Just _ -> Right cfg{sandboxMechanism = Just SandboxBwrap}
    Nothing -> Right cfg
