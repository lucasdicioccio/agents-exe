{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Command-line options and the server's lifecycle.
module AgentsServer.Server (
    ServerOptions (..),
    serverOptions,
    agentsServerOptions,
    runServer,

    -- * Reusing the server flags from another executable (@agents-exe serve@)
    agentFileOption,
    apiKeysOption,
    ServerFlags (..),
    serverFlags,
    serverOptionsFromFlags,
    SessionSandboxFlags (..),
    sessionSandboxFlags,
) where

import Control.Concurrent.Async (concurrently_, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, check, newTVarIO, readTVar, writeTVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, catch, displayException, evaluate, finally, fromException, throwIO, try)
import Control.Monad (forM_, forever, join, void, when)
import Data.Aeson ((.=))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (NominalDiffTime)
import Network.Wai.Handler.Warp
import Network.Wai.Handler.WarpTLS (runTLS)
import qualified Network.Socket as Socket
import Options.Applicative
import System.Directory (doesFileExist, removeFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Signals (Handler (Catch, CatchOnce, Default, Ignore), installHandler, raiseSignal, sigHUP, sigINT, sigTERM)

import AgentsServer.Acme
import AgentsServer.Api
import AgentsServer.Auth (loadAuthTokens)
import AgentsServer.Build (serverVersion)
import AgentsServer.Log
import AgentsServer.OpenApi (apiDocument)
import AgentsServer.UI (uiEnabled)
import qualified Data.ByteString.Char8 as Char8
import System.Agents.Host
import System.Agents.Host.Runner (SessionRunner, recoverOnStartup, rereadAgentFiles, withSessionRunner)
import System.Agents.Postgres (isPostgresUrl, withPostgresStores)
import System.Agents.Session.Types (IsolationSpec (..))
import System.Agents.SessionSandbox.Limits (parseAllowedMount)
import System.Agents.SessionSandbox.Spec (normalizeCapability)
import System.Agents.Budget.Run (BudgetSetting (..), getBudgetSetting)
import System.Agents.SessionBudget (readBudgetUrl)
import System.Agents.SessionValues (SessionValueRules (..), listedOnly, parseUrlBound)
import System.Agents.Tools.Params.Types (ProcessParams, ProcessValue (..))
import System.Agents.Tools.ScriptRuntime (ToolRuntimeConfig)
import System.Agents.Tools.ScriptRuntime.Options (parseToolRuntimeOptions)

data ServerOptions = ServerOptions
    { soAgentFiles :: [FilePath]
    , soCurrentAgentFiles :: IO [FilePath]
    {- ^ The agent files to read on SIGHUP: 'soAgentFiles', unless a
    configuration names them, where one may have been added since. An
    exception leaves every agent as it is.
    -}
    , soApiKeysFile :: Maybe FilePath
    {- ^ @--api-keys@. 'Nothing': no keys, the agents call their models
    without authentication (an unauthenticated endpoint such as a LAN
    llama.cpp or ollama server).
    -}
    , soDatabase :: FilePath
    , soBind :: String
    , soPort :: Int
    , soLiveSessionTtl :: NominalDiffTime
    , soShutdownGrace :: Int
    -- ^ Seconds to let open requests finish on shutdown.
    , soAuthTokens :: Maybe FilePath
    -- ^ Bearer tokens and their owners; without, no authentication.
    , soStreamTokens :: Bool
    -- ^ Stream LLM answers as @text.delta@ events.
    , soAdminOwners :: [Text]
    -- ^ Owners allowed to store and delete agents.
    , soNoUI :: Bool
    -- ^ Do not serve the chat page, even on a loopback bind.
    , soCorsOrigins :: [Text]
    {- ^ @--cors-origin@, repeatable: origins allowed to call this server
    cross-origin. @"*"@ is refused at startup when @--auth-tokens@ is on
    (see 'runServer').
    -}
    , soSocket :: Maybe FilePath
    {- ^ @--socket@: also listen on this Unix domain socket, in addition to
    @--bind@\/@--port@ (or instead of them, with 'soNoTcp'). A stale file at
    this path is removed at start; the socket is created with mode 0600.
    Requests over it need no bearer token beyond what @--auth-tokens@ imposes
    elsewhere: the socket itself, and who can reach it, is the trust
    boundary. A request carrying an @Origin@ (a browser's, forwarded by a
    reverse proxy) gets the same origin check as over TCP.
    -}
    , soNoTcp :: Bool
    {- ^ @--no-tcp@: listen on 'soSocket' only; 'soBind' and 'soPort' are not
    used. Refused at startup without a socket.
    -}
    , soAcme :: AcmeFlags
    {- ^ @--acme-*@: the TCP listener speaks HTTPS, with certificates the
    server gets and renews itself (see "AgentsServer.Acme"). 'noAcmeFlags':
    plain HTTP. The Unix socket is not concerned.
    -}
    , soOwnerApiKeys :: [(Text, FilePath)]
    {- ^ @--owner-api-keys OWNER=FILE@, repeatable: the owner's sessions call
    the LLM with the keys in this file instead of the shared @--api-keys@
    ('Host.hcOwnerApiKeysFiles'). Needs @--auth-tokens@.
    -}
    , soIsolateTools :: Maybe IsolationSpec
    {- ^ @--isolate-tools docker:IMAGE|process:PATH@: run bash and MCP tool
    calls outside the server process ('Host.hcToolIsolation').
    -}
    , soSessionSandbox :: Maybe SessionSandboxFlags
    {- ^ @--session-sandbox podman@ and its options (@todos/session-sandbox.md@
    §3): each session of an agent with a @sessionSandbox@ carries a podman
    container ('Host.hcSessionSandbox').
    -}
    , soSessionValues :: Maybe SessionValueRules
    {- ^ @--session-values-listed@, @--session-typed-model-urls@ and
    @--session-typed-images@: what a session may type itself
    ('Host.hcSessionValues').
    -}
    , soSessionBudgetUrl :: Maybe Text
    {- ^ @--session-budget-url@: where a session's own budget is reported
    ('Host.hcSessionBudgetUrl').
    -}
    , soLegacySessionDirs :: [FilePath]
    {- ^ Read-only fallback locations for old @conv.<uuid>.json@ session
    history, honoured through 'Host.hcLegacySessionDirs'
    (@todos/os-as-standalone-server.md@ §6). Plain @agents-server@ (flags
    only) leaves this empty; @agents-exe serve@ fills it in from the
    resolved config's session-store read prefixes.
    -}
    , soTemplateLibraries :: TemplateLibraries
    -- ^ Libraries @.tramaj@ agent files may import. Plain @agents-server@
    -- has the standard library only; @agents-exe serve@ adds the config's
    -- @tramajLibraries@.
    , soProcessParams :: ProcessParams
    {- ^ @--set@/@--set-json@/@--pin@/@--pin-json@: process-scope parameter
    values shared by every loaded agent (@todos/tool-partial-application.md@,
    §4). A pinned one cannot be overridden by a session or message value.
    -}
    }

serverOptions :: Parser ServerOptions
serverOptions =
    serverOptionsFromFlags
        <$> agentFileOption
        <*> apiKeysOption
        <*> serverFlags "agents-server.db"
        <*> parseProcessParamsOptions

{- | The @agents-server@ command line: 'serverOptions' and the bash tools'
runtime options (@--sandbox@, @--envdir-root@, @--run-as-mechanism@,
@--backend@), which the caller applies with
'System.Agents.Tools.ScriptRuntime.setToolRuntimeConfig' before 'runServer'.
@agents-exe serve@ uses 'serverOptions' alone: there these options are
global, given before @serve@.
-}
agentsServerOptions :: Parser (ServerOptions, ToolRuntimeConfig)
agentsServerOptions = (,) <$> serverOptions <*> parseToolRuntimeOptions

-- | @--agent-file@, repeatable, required at least once (as for @agents-server@).
agentFileOption :: Parser [FilePath]
agentFileOption = some (strOption (long "agent-file" <> metavar "FILE" <> help "Root agent file; repeat for several agents"))

{- | @--api-keys@, optional: without it the agents call their models
without an @Authorization@ header, for LLM endpoints that need no key.
-}
apiKeysOption :: Parser (Maybe FilePath)
apiKeysOption = optional (strOption (long "api-keys" <> metavar "FILE" <> help "API keys file (optional: without it, LLM endpoints are called without authentication)"))

{- | The server's own flags: everything in 'ServerOptions' except the agent
files, the API keys file and the process parameters, which @agents-exe
serve@ gets from agents-exe's own global @--agent-file@\/@--agent@,
@--api-keys@ and @--set@\/@--pin@ instead of duplicating them (see
'AgentsServer.Server.ServerOptions' vs. 'ServerFlags').
-}
data ServerFlags = ServerFlags
    { sfDatabase :: FilePath
    , sfBind :: String
    , sfPort :: Int
    , sfLiveSessionTtl :: NominalDiffTime
    , sfShutdownGrace :: Int
    , sfAuthTokens :: Maybe FilePath
    , sfStreamTokens :: Bool
    , sfAdminOwners :: [Text]
    , sfNoUI :: Bool
    , sfCorsOrigins :: [Text]
    , sfSocket :: Maybe FilePath
    , sfNoTcp :: Bool
    , sfAcme :: AcmeFlags
    , sfOwnerApiKeys :: [(Text, FilePath)]
    , sfIsolateTools :: Maybe IsolationSpec
    , sfSessionSandbox :: Maybe SessionSandboxFlags
    , sfSessionValues :: Maybe SessionValueRules
    , sfSessionBudgetUrl :: Maybe Text
    }

{- | The rules for the values a session gives to an agent's template. Each of
the three turns them on for every kind of value; the last two also let one
kind be typed.
-}
sessionValueFlags :: Parser (Maybe SessionValueRules)
sessionValueFlags =
    build
        <$> switch (long "session-values-listed" <> help "What a session gives to an agent's template (template_params) may only be chosen from a list in the agent's file (one-of) where it decides the model's address, the container image, a host directory, the network, a command or the name of a stored key. An agent file that breaks this is left out, with a log line. Default: a typed value may be used for anything")
        <*> typedUrls
        <*> switch (long "session-typed-images" <> help "As --session-values-listed, but a session may type the container image, within --session-sandbox-images (needed)")
  where
    build listed urls images
        | listed || images || isJust urls = Just listedOnly{svrModelUrls = urls, svrImages = images}
        | otherwise = Nothing
    -- Each pattern was read already, so together they are fine too.
    typedUrls = (>>= either (const Nothing) Just . parseUrlBound) <$> optional (some (option urlPattern (long "session-typed-model-urls" <> metavar "PATTERN|any" <> help "As --session-values-listed, but a session may type the address of the model, if it matches: https://HOST[:PORT][/PATH], for that path and below it; HOST may start with *. and PORT may be *. Repeat for several, or write any for every address. A stored key is never sent to a typed address, only one that came with the session")))
    urlPattern = eitherReader $ \raw -> let t = Text.pack raw in either (Left . Text.unpack) (const (Right t)) (parseUrlBound [t])

sessionSandboxFlags :: Parser (Maybe SessionSandboxFlags)
sessionSandboxFlags =
    build
        <$> optional (option (eitherReader parseBackend) (long "session-sandbox" <> metavar "podman" <> help "Give each session of an agent that declares sessionSandbox its own podman container, which follows the session: started at its first run, stopped or snapshotted when idle, restored on resume, branched by a fork, removed on delete. Off by default; an agent that declares sessionSandbox then fails to load"))
        <*> many (Text.pack <$> strOption (long "session-sandbox-images" <> metavar "PATTERN" <> help "An image an agent file may name must match one of these glob patterns; repeat for several (default: any)"))
        <*> option auto (long "session-sandbox-idle-seconds" <> metavar "N" <> value 300 <> showDefault <> help "Idle time after a run stops before a sandbox is snapshotted or stopped, for agents that do not say")
        <*> option auto (long "session-sandbox-keep" <> metavar "N" <> value 3 <> showDefault <> help "Snapshots kept per session, beyond those something points at, for agents that do not say")
        <*> optional (option auto (long "session-sandbox-snapshot-max-age" <> metavar "SECONDS" <> help "Age after which a snapshot nothing points at is dropped (the newest excepted), for agents that do not say (default: no limit)"))
        <*> option auto (long "session-sandbox-max-running" <> metavar "N" <> value 8 <> showDefault <> help "Session sandboxes running at once on this host; a start beyond it is refused")
        <*> optional (option auto (long "session-sandbox-disk-quota-mb" <> metavar "N" <> help "Disk used by all snapshots on this host; a snapshot beyond it fails (default: reported, not limited)"))
        <*> optional (Text.pack <$> strOption (long "session-sandbox-host-id" <> metavar "ID" <> help "This machine's sandbox host id, stable across restarts (default: the hostname)"))
        <*> option auto (long "session-sandbox-file-max-mb" <> metavar "N" <> value 20 <> showDefault <> help "The largest file the web UI's sandbox file browser reads from a session sandbox; a larger one is refused (413)")
        <*> many (option (eitherReader parseCap) (long "session-sandbox-allow-cap" <> metavar "CAP" <> help "A Linux capability an agent's sessionSandbox.capAdd may add to its container (e.g. NET_RAW, for ping); repeat for several (default: none). An agent asking for one not allowed fails to load"))
        <*> switch (long "session-sandbox-no-host-mounts" <> help "Refuse every host directory in a session sandbox: an agent's sessionSandbox.mounts, and the directories of its bash tools (keep those outside with runs: host, or allow them with --session-sandbox-allow-mount). Default: any is allowed")
        <*> many (option (eitherReader parseAllowedMount) (long "session-sandbox-allow-mount" <> metavar "DIR[:rw]" <> help "Refuse every host directory in a session sandbox but DIR and those below it, read-only; with :rw, also read-write, and then DIR itself only; repeat for several"))
        <*> switch (long "session-sandbox-no-host-network" <> help "Refuse sessionSandbox.net: host. Default: allowed")
        <*> optional (option (eitherReader parseMb) (long "session-sandbox-disk-mb" <> metavar "N" <> help "What one session may write in its container. Measured every 5 seconds: a session over it is stopped and says so (default: no limit)"))
        <*> switch (long "session-sandbox-export" <> help "agents-server and agents-exe serve: let the owner of a session download a snapshot of its sandbox (GET /v1/sessions/:id/sandbox/export), with every file in it but those of host directories, secrets that the agent wrote down included. Default: refused")
        <*> option (eitherReader parseMb) (long "session-sandbox-export-max-mb" <> metavar "N" <> value 4096 <> showDefault <> help "With --session-sandbox-export: a larger snapshot is refused (413)")
        <*> option (eitherReader parseMb) (long "session-sandbox-exports" <> metavar "N" <> value 2 <> showDefault <> help "With --session-sandbox-export: how many downloads at once. Each may need the space of the snapshot's largest layer in TMPDIR (/var/tmp when not set)")
  where
    build backend images idle keep maxAge maxRunning quota hostId fileMax caps noMounts mounts noNet diskMb export exportMax exports =
        (\b -> SessionSandboxFlags b images idle keep maxAge maxRunning quota hostId fileMax caps noMounts mounts noNet diskMb export exportMax exports) <$> backend
    parseMb raw = case reads raw of
        [(n, "")] | n > (0 :: Int) -> Right n
        _ -> Left "expected a positive number"
    parseCap = normalizeCapability . Text.pack
    parseBackend raw = case raw of
        "podman" -> Right ("podman" :: Text)
        _ -> Left "the only session sandbox backend is podman"

-- | @db@'s default value is the caller's to choose (@agents-exe serve@
-- defaults it next to the resolved sessions directory; @agents-server@
-- defaults it to @agents-server.db@ in the current directory).
serverFlags :: FilePath -> Parser ServerFlags
serverFlags defaultDb =
    ServerFlags
        <$> strOption (long "db" <> metavar "FILE|URL" <> value defaultDb <> showDefault <> help "SQLite file, or postgresql:// URL, for sessions")
        <*> strOption (long "bind" <> metavar "HOST" <> value "127.0.0.1" <> showDefault <> help "Address to listen on")
        <*> option auto (long "port" <> metavar "PORT" <> value 8080 <> showDefault <> help "Port to listen on")
        <*> (fromInteger <$> option auto (long "live-session-ttl" <> metavar "SECONDS" <> value 900 <> showDefault <> help "Idle time before a session's in-memory state is dropped"))
        <*> option auto (long "shutdown-grace" <> metavar "SECONDS" <> value 10 <> showDefault <> help "Time open requests get to finish on shutdown")
        <*> optional (strOption (long "auth-tokens" <> metavar "FILE" <> help "Bearer tokens and their owners; callers then only see their own sessions"))
        <*> switch (long "stream-tokens" <> help "Stream LLM answers, sending text.delta events as the text arrives")
        <*> ( maybe [] (filter (not . Text.null) . map Text.strip . Text.splitOn ",")
                <$> optional (strOption (long "admin-owners" <> metavar "OWNER,…" <> help "Owners allowed to store and delete agents over the API (needs --auth-tokens)"))
            )
        <*> switch (long "no-ui" <> help "Do not serve the chat page at /")
        <*> many (Text.pack <$> strOption (long "cors-origin" <> metavar "ORIGIN" <> help "Allow this origin to call the server cross-origin (e.g. http://localhost:5173); repeat for several, or pass \"*\" for any (needs no --auth-tokens)"))
        <*> optional (strOption (long "socket" <> metavar "PATH" <> help "Also listen on this Unix domain socket (in addition to --bind/--port, or alone with --no-tcp); a stale file there is removed at start, the socket is created 0600. The socket is the local trust boundary: requests over it need no bearer token beyond --auth-tokens"))
        <*> switch (long "no-tcp" <> help "Listen on the --socket only: no TCP port is opened, --bind and --port are not used (needs --socket)")
        <*> acmeFlags
        <*> many (option (eitherReader parseOwnerApiKeys) (long "owner-api-keys" <> metavar "OWNER=FILE" <> help "This owner's sessions call the LLM with the keys in FILE (same format as --api-keys) instead of the shared ones; repeat for several owners (needs --auth-tokens)"))
        <*> optional (option (eitherReader parseIsolateTools) (long "isolate-tools" <> metavar "docker:IMAGE|process:PATH" <> help "Run bash and MCP tool calls outside the server: each call is handed, as a JSON envelope on stdin, to `docker run --rm -i IMAGE` or to the worker executable at PATH. Off by default"))
        <*> sessionSandboxFlags
        <*> sessionValueFlags
        <*> optional (option (eitherReader (either (Left . Text.unpack) Right . readBudgetUrl . Text.pack)) (long "session-budget-url" <> metavar "URL" <> help "Let a session bring a budget of its own: a bucket, a key for it and labels, reported to the buckette at URL and nowhere else. An agent with a budget then loads also without --buckette-url; a session of it that has no budget is not counted, and says so. Not with --no-budget. Default: a session cannot bring one"))

-- | @OWNER=FILE@, split at the first @=@.
parseOwnerApiKeys :: String -> Either String (Text, FilePath)
parseOwnerApiKeys raw = case break (== '=') raw of
    (owner@(_ : _), '=' : file@(_ : _)) -> Right (Text.pack owner, file)
    _ -> Left "expected OWNER=FILE"

-- | @docker:IMAGE@ or @process:PATH@.
parseIsolateTools :: String -> Either String IsolationSpec
parseIsolateTools raw = case break (== ':') raw of
    ("docker", ':' : image@(_ : _)) -> Right (Docker (Text.pack image))
    ("process", ':' : path@(_ : _)) -> Right (LocalProcess path)
    _ -> Left "expected docker:IMAGE or process:PATH"

-- | Assemble a 'ServerOptions' from agent files, an API keys path, 'ServerFlags' and process parameters.
serverOptionsFromFlags :: [FilePath] -> Maybe FilePath -> ServerFlags -> ProcessParams -> ServerOptions
serverOptionsFromFlags agentFiles apiKeysFile flags params =
    ServerOptions
        { soAgentFiles = agentFiles
        , soCurrentAgentFiles = pure agentFiles
        , soApiKeysFile = apiKeysFile
        , soDatabase = flags.sfDatabase
        , soBind = flags.sfBind
        , soPort = flags.sfPort
        , soLiveSessionTtl = flags.sfLiveSessionTtl
        , soShutdownGrace = flags.sfShutdownGrace
        , soAuthTokens = flags.sfAuthTokens
        , soStreamTokens = flags.sfStreamTokens
        , soAdminOwners = flags.sfAdminOwners
        , soNoUI = flags.sfNoUI
        , soCorsOrigins = flags.sfCorsOrigins
        , soSocket = flags.sfSocket
        , soNoTcp = flags.sfNoTcp
        , soAcme = flags.sfAcme
        , soOwnerApiKeys = flags.sfOwnerApiKeys
        , soIsolateTools = flags.sfIsolateTools
        , soSessionSandbox = flags.sfSessionSandbox
        , soSessionValues = flags.sfSessionValues
        , soSessionBudgetUrl = flags.sfSessionBudgetUrl
        , soLegacySessionDirs = []
        , soProcessParams = params
        , soTemplateLibraries = standardLibraries
        }

{- | Parse @--set@/@--set-json@/@--pin@/@--pin-json@ (all repeatable) into
'ProcessParams'. The @-json@ variant accepts any JSON value; the plain
variant always produces a string. @--pin@ marks the value so a session or
message value cannot override it (see @todos/tool-partial-application.md@, §4).
-}
parseProcessParamsOptions :: Parser ProcessParams
parseProcessParamsOptions =
    Map.fromList . concat
        <$> sequenceA
            [ many (parseOneParam False "set" "NAME=VALUE" "Set a process-scope parameter value; repeatable" parseStringValue)
            , many (parseOneParam True "pin" "NAME=VALUE" "Set a parameter value that sessions cannot override; repeatable" parseStringValue)
            , many (parseOneParam False "set-json" "NAME=JSON" "Set a parameter to any JSON value; repeatable" parseJsonValue)
            , many (parseOneParam True "pin-json" "NAME=JSON" "Set a JSON parameter value that sessions cannot override; repeatable" parseJsonValue)
            ]
  where
    parseOneParam :: Bool -> String -> String -> String -> (String -> Either String Aeson.Value) -> Parser (Text, ProcessValue)
    parseOneParam pinned longName meta helpText parseVal =
        option
            (eitherReader (parseNameValue pinned parseVal))
            (long longName <> metavar meta <> help helpText)

    parseNameValue :: Bool -> (String -> Either String Aeson.Value) -> String -> Either String (Text, ProcessValue)
    parseNameValue pinned parseVal raw = case break (== '=') raw of
        (name, '=' : val) | not (null name) -> do
            v <- parseVal val
            Right (Text.pack name, ProcessValue v pinned)
        _ -> Left ("expected NAME=VALUE, got: " <> raw)

    parseStringValue :: String -> Either String Aeson.Value
    parseStringValue = Right . Aeson.String . Text.pack

    parseJsonValue :: String -> Either String Aeson.Value
    parseJsonValue raw = case Aeson.eitherDecodeStrict (TextEnc.encodeUtf8 (Text.pack raw)) of
        Left err -> Left ("invalid JSON: " <> err)
        Right v -> Right v

{- | Load the agents, open the database, and serve until SIGTERM or SIGINT.

On a signal the server stops accepting connections, ends event streams,
answers waiting requests with the current state, gives open requests the
grace period, then cancels active runs (storing their sessions) and closes
the database.

The SIGTERM and SIGINT handlers it installs are the process's own, so they
are put back as they were when it returns, however it returns: a process
that goes on after 'runServer' (a test suite) still stops on a signal.
-}
runServer :: ServerOptions -> Logger -> IO ()
runServer opts logger = withHangups logger $ \awaitHangup -> do
    when (opts.soNoTcp && null opts.soSocket) $
        throwIO $
            userError "--no-tcp needs --socket: without a TCP port and a Unix socket, there is nothing to listen on"
    when (opts.soNoTcp && opts.soAcme /= noAcmeFlags) $
        throwIO $
            userError "the --acme-* options need a TCP port: they cannot be used with --no-tcp"
    auth <- traverse loadAuthTokens opts.soAuthTokens
    when (not (null opts.soAdminOwners) && null auth) $
        throwIO $
            userError "--admin-owners needs --auth-tokens: without authentication, owners cannot be told apart"
    when (not (null opts.soOwnerApiKeys) && null auth) $
        throwIO $
            userError "--owner-api-keys needs --auth-tokens: without authentication, owners cannot be told apart"
    when ("*" `elem` opts.soCorsOrigins && isJust auth) $
        throwIO $
            userError "--cors-origin '*' needs no authentication: with --auth-tokens, list the exact origins allowed to send bearer tokens"
    setting <- getBudgetSetting
    case setting of
        BudgetDisabled | isJust opts.soSessionBudgetUrl -> throwIO $ userError "--session-budget-url cannot be used with --no-budget: one says to count the sessions that bring a budget, the other to ignore every budget"
        _ -> pure ()
    acme <- setupAcme logger opts.soAcme
    let cfg =
            (defaultHostConfig opts.soAgentFiles opts.soApiKeysFile opts.soDatabase)
                { hcLiveSessionTtl = opts.soLiveSessionTtl
                , hcStreamTokens = opts.soStreamTokens
                , hcProcessParams = opts.soProcessParams
                , hcTemplateLibraries = opts.soTemplateLibraries
                , hcLegacySessionDirs = opts.soLegacySessionDirs
                , hcOwnerApiKeysFiles = opts.soOwnerApiKeys
                , hcToolIsolation = opts.soIsolateTools
                , hcSessionSandbox = sessionSandboxSetup <$> opts.soSessionSandbox
                , hcSessionValues = opts.soSessionValues
                , hcSessionBudgetUrl = opts.soSessionBudgetUrl
                }
        tracer = hostTraceLogger logger
        withStores k
            | isPostgresUrl opts.soDatabase =
                withPostgresStores (Char8.pack opts.soDatabase) $ \stores -> withHostStores cfg stores tracer k
            | otherwise = withHost cfg tracer k
    withStores $ \host ->
        withSessionRunner host $ \runner -> (recoverOnStartup runner *>) . beside (awaitHangup >> rereadAgents runner) $ do
            env0 <- newServerEnv host runner auth
            -- The socket alone is as local as a loopback bind, whatever --bind says.
            -- With certificates of its own the server is meant to be reached from
            -- elsewhere, through a port forward if --bind is loopback.
            let localBind = if isJust acme then "" else Text.pack opts.soBind
                ui = not opts.soNoUI && (opts.soNoTcp || uiEnabled localBind (isJust auth))
                env =
                    env0
                        { envAdmins = opts.soAdminOwners
                        , envUI = ui
                        , envDocument = Aeson.toJSON (apiDocument (maybe (baseUrl opts) (Just . acmeBaseUrl) acme))
                        , envCorsOrigins = opts.soCorsOrigins
                        }
            mUnixSock <- traverse openUnixSocket opts.soSocket
            restoreSignals <- newIORef (pure ())
            listening <- newEmptyMVar
            let started = do
                    void $ tryPutMVar listening ()
                    agentSlugs <- Map.keys <$> hostFileAgents host
                    templateSlugs <- Map.keys <$> hostFileTemplates host
                    logLine logger "server.started" $
                        [ "bind" .= unlessNoTcp opts.soBind
                        , "port" .= unlessNoTcp opts.soPort
                        , "socket" .= opts.soSocket
                        , "agents" .= agentSlugs
                        , "template_agents" .= templateSlugs
                        , "admin_owners" .= opts.soAdminOwners
                        , "database" .= redactDatabase opts.soDatabase
                        , "authentication" .= (maybe "none" (const "bearer") auth :: String)
                        , "ui" .= ui
                        , "cors_origins" .= opts.soCorsOrigins
                        ]
                            <> [ "warning" .= ("no authentication: anyone who can reach this address can run the agents" :: String)
                               | Nothing <- [auth]
                               ]
                            <> maybe [] acmeStartedFields acme
                app = requestLogger logger (application env)
                listener = setGracefulShutdownTimeout (Just opts.soShutdownGrace) defaultSettings
                -- One listener reports the start and installs the OS signal
                -- handlers (once): the TCP one, or the Unix socket's with
                -- --no-tcp. 'onSignals' closes that listener's own socket and
                -- the other one it is given, so all of them stop accepting new
                -- connections on the same SIGTERM/SIGINT.
                mainListener otherSock =
                    setBeforeMainLoop started
                        . setInstallShutdownHandler (onSignals restoreSignals env otherSock)
                        $ listener
                tcpSettings = setHost (fromString opts.soBind) (setPort opts.soPort (mainListener mUnixSock))
                -- Over TCP it is HTTPS or plain HTTP, never one for the other.
                runTcp = case acme of
                    Nothing -> runSettings tcpSettings app
                    Just a -> withAcme a opts.soBind (readMVar listening) (runTLS (acmeTlsSettings a) (logConnectionErrors logger tcpSettings) app)
                runUnix settings sock = runSettingsSocket settings sock app `finally` closeUnixSocket sock opts.soSocket
            (`finally` join (atomicModifyIORef' restoreSignals (\restore -> (pure (), restore)))) $ case mUnixSock of
                Nothing -> runTcp
                Just sock
                    | opts.soNoTcp -> runUnix (mainListener Nothing) sock
                    | otherwise -> concurrently_ runTcp (runUnix listener sock)
            logLine logger "server.stopping" []
    logLine logger "server.stopped" []
  where
    -- Serve, and do this again and again meanwhile.
    beside :: IO () -> IO b -> IO b
    beside onHangup serve =
        withAsync (forever onHangup) $ \_ ->
            -- The first answer of /healthz need not wait for it.
            withAsync (void (evaluate serverVersion)) $ const serve

    -- SIGHUP: read the agent files again, one reload at a time.
    rereadAgents :: SessionRunner -> IO ()
    rereadAgents runner = do
        files <- try opts.soCurrentAgentFiles
        done <- try $ rereadAgentFiles runner (either (\(e :: SomeException) -> Left (Text.pack (displayException e))) Right files)
        case done of
            Right _ -> pure ()
            Left (e :: SomeException)
                | Just (async :: SomeAsyncException) <- fromException e -> throwIO async
                | otherwise -> logLine logger "agents.not_reloaded" ["reason" .= displayException e]

    unlessNoTcp :: a -> Maybe a
    unlessNoTcp a = if opts.soNoTcp then Nothing else Just a

    onSignals :: IORef (IO ()) -> ServerEnv -> Maybe Socket.Socket -> IO () -> IO ()
    onSignals restoreSignals env mUnixSock closeSocket = do
        let stop = do
                logLine logger "server.signal" []
                requestShutdown env
                closeSocket
                -- Stop accepting on the Unix socket too; connections it already
                -- accepted keep running until they finish (bounded in practice
                -- by the process exiting, same as the TCP listener's --shutdown-grace).
                forM_ mUnixSock $ \sock -> try (Socket.close sock) >>= \case
                    Right () -> pure ()
                    Left (_ :: IOException) -> pure ()
        previousTerm <- installHandler sigTERM (CatchOnce stop) Nothing
        previousInt <- installHandler sigINT (CatchOnce stop) Nothing
        atomicModifyIORef' restoreSignals $ \earlier ->
            (earlier >> installHandler sigTERM previousTerm Nothing >> installHandler sigINT previousInt Nothing >> pure (), ())

{- | Run a server that takes SIGHUP as the request to read its agent files
again. The action it is given waits for the next one; signals that come
while a reload runs make one more after it, and one that comes before the
server is up is kept for then. The handler goes as 'runServer' returns.

A terminal that closes sends SIGHUP too. The server then stops, as it always
did (or goes on, under @nohup@).
-}
withHangups :: Logger -> (IO () -> IO a) -> IO a
withHangups logger serve = do
    hungUp <- newTVarIO False
    hadTerminal <- terminalIsThere
    ignored <- hangupIsIgnored
    previous <- newIORef Default
    let onHangup = do
            closed <- if hadTerminal then not <$> terminalIsThere else pure False
            if closed
                then do
                    -- What it would have done without this handler. Nothing
                    -- is logged: that may go to the terminal that is gone.
                    _ <- readIORef previous >>= \before -> installHandler sigHUP before Nothing
                    raiseSignal sigHUP
                else do
                    atomically $ writeTVar hungUp True
                    logLine logger "server.hangup" ["message" .= ("the agent files are read again" :: String)]
        awaitHangup = atomically $ readTVar hungUp >>= check >> writeTVar hungUp False
    bracket
        (installHandler sigHUP (Catch onHangup) Nothing >>= \replaced -> let old = if ignored then Ignore else replaced in old <$ writeIORef previous old)
        (\old -> installHandler sigHUP old Nothing)
        (\_ -> serve awaitHangup)
  where
    -- 'installHandler' answers Default for a signal nohup had set to be
    -- ignored, so ask the system. Signal 1 is the lowest bit of a hex mask.
    hangupIsIgnored :: IO Bool
    hangupIsIgnored =
        try (Char8.readFile "/proc/self/status") >>= \case
            Right status -> pure $ or [Char8.last mask `elem` ("13579bdf" :: String) | ["SigIgn:", mask] <- map Char8.words (Char8.lines status)]
            Left (_ :: IOException) -> pure False

    terminalIsThere :: IO Bool
    terminalIsThere =
        try (bracket (openFd "/dev/tty" ReadOnly defaultFileFlags{noctty = True}) closeFd (const (pure ()))) >>= \case
            Right () -> pure True
            Left (_ :: IOException) -> pure False

{- | Bind, listen, and secure the Unix domain socket for @--socket@: remove a
stale file at the path (from a previous, uncleanly stopped run), then
create the socket 0600.
-}
openUnixSocket :: FilePath -> IO Socket.Socket
openUnixSocket path = do
    stale <- doesFileExist path
    when stale $ removeFile path `catch` \(_ :: IOException) -> pure ()
    sock <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind sock (Socket.SockAddrUnix path)
    Socket.listen sock Socket.maxListenQueue
    setFileMode path (ownerReadMode `unionFileModes` ownerWriteMode)
    pure sock

-- | Close and unlink the socket on shutdown; tolerant of it having already
-- been closed by 'onSignals', or the file already having been removed.
closeUnixSocket :: Socket.Socket -> Maybe FilePath -> IO ()
closeUnixSocket sock mpath = do
    _ <- try (Socket.close sock) :: IO (Either IOException ())
    forM_ mpath $ \path -> removeFile path `catch` \(_ :: IOException) -> pure ()

{- | The URL the OpenAPI document names as this server's own. A wildcard
bind is reported as localhost, which is where a reader of the document on
this machine would reach it. With @--no-tcp@ there is none to name: the
document then has no @servers@, which OpenAPI reads as the URL it was
fetched from.
-}
baseUrl :: ServerOptions -> Maybe Text
baseUrl opts
    | opts.soNoTcp = Nothing
    | otherwise = Just ("http://" <> host <> ":" <> Text.pack (show opts.soPort))
  where
    host
        | opts.soBind `elem` ["0.0.0.0", "::", "*"] = "127.0.0.1"
        | otherwise = Text.pack opts.soBind

{- | A database for the logs: a Postgres URL loses its user and password,
@postgresql://user:secret\@db.example/agents@ becoming
@postgresql://db.example/agents@.
-}
redactDatabase :: String -> String
redactDatabase db = case break (== ':') db of
    (scheme, ':' : '/' : '/' : rest)
        | isPostgresUrl db ->
            let (authority, path) = break (== '/') rest
                host = reverse (takeWhile (/= '@') (reverse authority))
             in scheme <> "://" <> host <> path
    _ -> db
