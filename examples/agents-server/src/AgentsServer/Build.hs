{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What a client can know about this server's program: which build it is,
and what it can do.
-}
module AgentsServer.Build (serverVersion, serverFeatures) where

import Control.Exception (IOException, evaluate, try)
import Crypto.Hash (Digest, SHA256, hashlazy)
import qualified Data.ByteString.Lazy as LByteString
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Environment (getExecutablePath)
import System.IO.Unsafe (unsafePerformIO)

import System.Agents.Host (Host (..))
import System.Agents.Host.Coordination (Coordination (..))
import System.Agents.SessionSandbox.Manager (SandboxConfig (..), SandboxManager (..))

{- | The package's version and a digest of the program that runs:
@0.1.0.0+1f0c9a7be2d4@. The package's version alone has been the same for
long, and the program may be built where there is no git checkout to name, so
the program names itself. Two builds of one source may differ; a program that
is copied keeps its version. Just the package's version where the program
cannot be read.

Worked out once, when it is first asked for: that reads the whole program.
-}
serverVersion :: Text
serverVersion = unsafePerformIO $ do
    -- The program that runs, also when its file was replaced since.
    running <- digestOf "/proc/self/exe"
    digest <- maybe (getExecutablePath >>= digestOf) (pure . Just) running
    pure $ CURRENT_PACKAGE_VERSION <> maybe "" ("+" <>) digest
  where
    digestOf :: FilePath -> IO (Maybe Text)
    digestOf path =
        try (LByteString.readFile path >>= evaluate . Text.take 12 . Text.pack . show . (hashlazy :: LByteString.ByteString -> Digest SHA256)) >>= \r -> pure $ case r of
            Right digest -> Just digest
            Left (_ :: IOException) -> Nothing
{-# NOINLINE serverVersion #-}

{- | What this server can do that one before it could not, as far as a client
has to know before it asks: a name is added when a request would otherwise be
answered as if it had been understood. Never renamed or taken away while the
server can do it.

* @session_narrowing@: @narrow@ on @POST \/v1\/sessions@. A server without it
  ignores the field.
* @script_client_calls@: a Lua script can call the tools a client runs. Not
  on a server that keeps its sessions in Postgres, which refuses such calls.
* @agent_reload@: SIGHUP reads the agent files again. It stops a server
  without it.
* @failure_cause@: @cause@ and @cause_limit_seconds@ on a session and on
  @session.failed@. A server without it says nothing but the text.
* @model_timeout@: @modelTimeoutSeconds@ in an agent's file. A server without
  it ignores the setting.
* @sandbox_from@: @sandbox_from@ on @POST \/v1\/sessions@. A server without it
  ignores the field: the session starts from its image.
* @session_value_rules@: @input@ and @used_for@ on a template's parameters in
  @GET \/v1\/agents@, and @session_values@ on @GET \/v1\/server@ when the
  owner set rules. A server without it has no such rules.
* @session_budget@: @budget@ on @POST \/v1\/sessions@ and the requests that
  start a run, and @PUT \/v1\/sessions\/:id\/budget@. Only on a server started
  with @--session-budget-url@; another one refuses the field, and an older one
  ignores it: nothing would be counted.
* @container_budget@: @report.container@ in an agent's @budget@. A server
  without it does not load the agent.
* @session_trace@: @GET \/v1\/sessions\/:id\/trace@.
* @sandbox_export@: @GET \/v1\/sessions\/:id\/sandbox\/export@. Only on a
  server started with @--session-sandbox-export@.
-}
serverFeatures :: Host -> [Text]
serverFeatures host =
    ["agent_reload", "session_narrowing", "failure_cause", "model_timeout", "sandbox_from", "session_value_rules", "model_address", "expected_model_address", "container_budget", "session_trace"]
        <> ["session_budget" | isJust host.hostSessionBudgets]
        <> ["sandbox_export" | Just mgr <- [host.hostSandbox], isJust mgr.smConfig.scExport]
        <> ["script_client_calls" | not host.hostCoordination.coEnabled]
