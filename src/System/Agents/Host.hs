{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Everything a long-lived process needs to run agents without the TUI:
the loaded agents, the database, and the stores built on it.

'withHost' loads each root agent file, opens (and migrates) one SQLite
database for sessions and continuations, and wires sub-agent tools so that
sub-agents store their sessions in that database, labelled with their
parent. Root agents are built with 'hostDeps', which stores nothing: the
session runner ("System.Agents.Host.Runner") stores their sessions itself,
with versioned writes.
-}
module System.Agents.Host (
    Host (..),
    HostConfig (..),
    defaultHostConfig,
    TemplateLibraries,
    standardLibraries,
    HostTrace (..),
    HostError (..),
    withHost,
    HostStores (..),
    withHostStores,

    -- * Session sandboxes
    SessionSandboxSetup (..),
    podmanSandboxSetup,
    SessionSandboxFlags (..),
    sessionSandboxSetup,
    nodeSandboxNeeds,
    SandboxNeeds (..),
    checkSandboxNeeds,
    openSandboxBackend,

    -- * Agents
    TemplateAgent (..),
    lookupTemplateAgent,
    whyLeftOut,
    instantiateTemplateAgent,
    templateAgentAddresses,
    nodeAddresses,
    FileAgents,
    fixedFileAgents,
    hostFileAgents,
    hostFileTemplates,
    hostFileRoots,
    reloadAgentFiles,
    ReloadReport (..),
    StoredAgents,
    noStoredAgents,
    AgentSource (..),
    hostAllAgents,
    lookupAgent,
    AgentEditError (..),
    formatHelperError,
    putStoredAgent,
    putStoredAgentWithFiles,
    deleteStoredAgent,
    setStoredNodeRetirement,
) where

import System.Agents.Budget.Agents (checkBudgetNeeds)
import System.Agents.Budget.Session (SessionBudgets, closeSessionBudgets, openSessionBudgets)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (Exception (displayException), IOException, SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Control.Monad (forM, forM_, when, zipWithM)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (partition)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.SQLite.Simple (Only (..), query_, withConnection)
import Prod.Tracer (Tracer (..), contramap, runTracer)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import System.Agents.AgentFactory (AgentDeps (..), Completion, SessionSink (..), defaultAgentDeps)
import qualified System.Agents.AgentFactory as AgentFactory
import System.Agents.AgentAddresses (AgentAddresses, addressesOf, openAddressesOf, unknownAddresses)
import System.Agents.AgentStore (AgentStore (..), HelperError (..), StoredAgent (..), ToolFiles, fileBasedFields, materializeToolFiles, mkSqliteAgentStore, referencedSlugs, resolveHelpers, storedPathErrors)
import qualified System.Agents.AgentTree.ToolPaths as ToolPaths
import System.Agents.AgentTree (AgentConfigGraph (..), AgentConfigNode (..), LoadAgentResult (..), LoadingError (..), OSAgentNode (..), OSAgentTree (..), Props (..), discoverAgentConfigsOf, formatLoadingError, formatLoadingErrors, loadAgentTree, loadAgentTreeFromConfigs, loadAgentTreeOf, releaseAgentNode, templateEvaluate, validateGraph)
import System.Agents.ApiKeys (LoadedApiKeys (..), addApiKeys, readOpenApiKeysFileStrict)
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.FailureCause (FailureCause)
import System.Agents.FileLoader (TemplateLibraries, standardLibraries)
import qualified System.Agents.FileLoader.Template as Template
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Text.Encoding as TextEnc
import qualified Data.Text.IO as Text.IO
import System.Agents.AgentTree.Trace (TreeTrace)
import System.Agents.FileLoader.TemplateDepends (Unsure (..), templateParts)
import qualified System.Agents.Base as Base
import System.Agents.Host.Fingerprint (treeFingerprint, treeMark)
import System.Agents.Host.Coordination (Coordination, noCoordination)
import System.Agents.Session.Async (ContinuationStore, mkSqliteContinuationStore)
import System.Agents.Session.Mailbox (MailStore)
import System.Agents.Session.MailStore (mkSqliteMailStore)
import System.Agents.Session.Types (IsolationSpec, SessionId)
import System.Agents.Session.WatchStore (WatchStore, mkSqliteWatchStore)
import System.Agents.SessionStore (FileSessionStore (..), SessionBackend, backendCatalog, fileSessionBackend, mkCompositeSessionStore, mkSqliteSessionStore)
import System.Agents.SessionValues (SessionValueRules (..), SessionValues (..), kindName, splitValues, valueUses)
import System.Agents.SessionSandbox.Backend (BackendSupport (..), SandboxBackend (..), SandboxHostId (..), singleHost)
import System.Agents.SessionSandbox.Manager (ExportLimits (..), SandboxConfig (..), SandboxManager (..), defaultSandboxConfig, imageAllowed, newSandboxManager, operatorRefusals, withProbeInstance)
import System.Agents.SessionSandbox.Limits (AllowedMount, HostMounts (..), allowedMountsProblem, resolveMounts)
import System.Agents.SessionSandbox.Mcp (McpProbe (..), setMcpProbe)
import System.Agents.SessionSandbox.Podman (PodmanConfig (..), defaultPodmanConfig, podmanBackend)
import System.Agents.SessionSandbox.Spec (SandboxMount (..), HelperSandbox (..), SandboxSpec (..), ToolRuns (..))
import System.Agents.SessionSandbox.Store (SandboxStore, mkSqliteSandboxStore)
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.Tools.Base (Tool (..), ToolDef (..))
import System.Agents.Tools.Isolated (toolIsolationFromSpec)
import System.Agents.Tools.ScriptRuntime (SandboxMechanism (..), ScriptRuntime (..), ToolRuntimeConfig (..), getToolRuntimeConfig)
import System.Agents.Tools.ScriptTypes (ScriptDescription (..), scriptRuntimeOf)
import System.Agents.Tools.Skills.Toolbox (skillDirectoryOfScript)
import System.Posix.Unistd (getSystemID, nodeName)
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory)
import Data.List (nub)
import System.Agents.Tools.Params.Types (ParamName, ProcessParams, ProcessValue (..), TemplateParam (..))

-- | Loaded agents and the stores sessions live in.
data Host = Host
    { hostFiles :: FileAgents
    {- ^ Root agents from files, by slug, which 'reloadAgentFiles' replaces.
    See 'hostAllAgents' for all agents, 'hostFileAgents' and
    'hostFileTemplates' for these.
    -}
    , hostStoredAgents :: StoredAgents
    -- ^ Root agents from the database, which can change while the host runs.
    , hostDeps :: AgentDeps
    -- ^ For root agents: no session sink, the runner stores their sessions.
    , hostOwnerApiKeys :: Map Text LoadedApiKeys
    {- ^ API keys of the owners that have their own ('hcOwnerApiKeysFiles').
    The runner builds the agents of such an owner's sessions, sub-sessions
    included, with these keys instead of the ones in 'hostDeps'.
    -}
    , hostSubAgentDeps :: AgentDeps
    -- ^ For sub-agents: they store their own sessions in 'hostBackend'.
    , hostBackend :: SessionBackend
    , hostContinuations :: ContinuationStore
    , hostMail :: MailStore
    -- ^ Durable mail (@todos/session-mailbox.md@, Phase 3), one row per
    -- envelope ever accepted by any session this host runs.
    , hostWatches :: WatchStore
    -- ^ Durable @watch-session@ registrations (@todos/os-as-standalone-server.md@
    -- G11), so 'System.Agents.Host.Runner.recoverOnStartup' can re-register
    -- the ones still active after a restart.
    , hostCoordination :: Coordination
    {- ^ Run leases and signals shared with the other processes on the same
    database, if any ("System.Agents.Host.Coordination").
    -}
    , hostTracer :: Tracer IO HostTrace
    , hostStreamTokens :: Bool
    -- ^ Whether the runner streams LLM answers as text deltas.
    , hostLiveSessionTtl :: NominalDiffTime
    {- ^ How long an idle session keeps its in-memory agent (and the
    background calls it runs) before the runner evicts it.
    -}
    , hostProcessParams :: ProcessParams
    {- ^ Operator-supplied parameter values (@--set@ / @--pin@ / ...), shared
    by every agent this host loaded. A 'pinned' one cannot be overridden by
    a session or message value (@todos/tool-partial-application.md@, Phase 4).
    -}
    , hostSessionValues :: Maybe SessionValueRules
    -- ^ See 'hcSessionValues'.
    , hostSessionBudgets :: Maybe SessionBudgets
    -- ^ See 'hcSessionBudgetUrl'.
    , hostSandbox :: Maybe SandboxManager
    {- ^ Session sandboxes (@todos/session-sandbox.md@), when the operator
    enabled a backend ('hcSessionSandbox').
    -}
    }

{- | A root agent file that is a @.tramaj@ template reading parameters the
operator did not supply (@--set@, @--params-file@, ...). Instead of failing
to load, it waits for a session to supply them ('instantiateTemplateAgent'),
the way @agents-exe --set NAME=VALUE@ would.
-}
data TemplateAgent = TemplateAgent
    { taSlug :: Text
    , taFile :: FilePath
    , taSource :: Text
    -- ^ The template, as it was read.
    , taAgent :: Base.Agent
    {- ^ The agent the template describes with placeholder values: for
    listing its slug, announce, model and other parameters only.
    -}
    , taParams :: [TemplateParam]
    -- ^ What a session has to supply, in the order the agent declares them.
    , taLoad :: Map ParamName Aeson.Value -> IO (Either Text OSAgentNode)
    -- ^ Load the agent tree for these values (no cache, no check).
    , taLook :: Map ParamName Aeson.Value -> IO (Either Text (Base.Agent, [Base.Agent]))
    {- ^ The agent and those below it that 'taLoad' would load for these
    values, without starting any of their tools.
    -}
    , taAddresses :: IO AgentAddresses
    -- ^ What is known of their models' addresses before a session gives values.
    , taInstances :: TVar (Map Text (OSAgentNode, Maybe Text))
    {- ^ The trees loaded so far, by their values (as JSON), each with its
    'treeFingerprint': sessions with the same values share one. They stay
    loaded until the host stops, or a reload replaces the template.
    -}
    , taLock :: MVar ()
    -- ^ Serialises loads, so that one set of values loads once.
    }

-- | The template agent with this slug, if there is one.
lookupTemplateAgent :: Host -> Text -> IO (Maybe TemplateAgent)
lookupTemplateAgent host slug = Map.lookup slug <$> hostFileTemplates host

{- | The agent tree of a template agent for a session's values: loaded
once per distinct set of values, then shared. The values must name exactly
'taParams' (checked by the caller); the evaluated agent must keep the slug
the template was listed under.
-}
instantiateTemplateAgent :: TemplateAgent -> Map ParamName Aeson.Value -> IO (Either Text OSAgentNode)
instantiateTemplateAgent ta values = do
    let key = TextEnc.decodeUtf8 (LByteString.toStrict (Aeson.encode values))
    cached <- fmap fst . Map.lookup key <$> readTVarIO ta.taInstances
    case cached of
        Just node -> pure (Right node)
        Nothing -> withMVar ta.taLock $ \_ ->
            fmap fst . Map.lookup key <$> readTVarIO ta.taInstances >>= \case
                Just node -> pure (Right node)
                Nothing -> do
                    started <- getPOSIXTime
                    ta.taLoad values >>= \case
                        Left err -> pure (Left err)
                        Right node
                            | Just why <- otherSlug ta node.osNodeConfig -> do
                                releaseAgentNode node
                                pure $ Left why
                            | otherwise -> do
                                mark <- treeMark started node
                                atomically $ modifyTVar' ta.taInstances (Map.insert key (node, mark))
                                pure (Right node)

otherSlug :: TemplateAgent -> Base.Agent -> Maybe Text
otherSlug ta agent
    | Base.slug agent == ta.taSlug = Nothing
    | otherwise = Just $ "the template evaluates to the agent " <> Base.slug agent <> " with these values, not " <> ta.taSlug <> ": an agent template's slug must not depend on its parameters"

{- | The addresses of the agent 'instantiateTemplateAgent' gives for these
values: of the tree that is loaded already, when there is one, as the next
session gets that one. None is loaded for the question.
-}
templateAgentAddresses :: TemplateAgent -> Map ParamName Aeson.Value -> IO (Either Text AgentAddresses)
templateAgentAddresses ta values = do
    cached <- fmap fst . Map.lookup (TextEnc.decodeUtf8 (LByteString.toStrict (Aeson.encode values))) <$> readTVarIO ta.taInstances
    case cached of
        Just node -> pure (Right (nodeAddresses node))
        Nothing ->
            ta.taLook values >>= \case
                Left err -> pure (Left err)
                Right (root, below) -> pure $ maybe (Right (addressesOf root below)) Left (otherSlug ta root)

-- | The addresses of a loaded agent and those below it.
nodeAddresses :: OSAgentNode -> AgentAddresses
nodeAddresses node = addressesOf node.osNodeConfig (map (.osNodeConfig) (concatMap allNodes node.osNodeChildren))

data HostConfig = HostConfig
    { hcAgentFiles :: [FilePath]
    -- ^ Root agent files; each root is addressable by its slug.
    , hcApiKeysFile :: Maybe FilePath
    {- ^ The LLM API keys. 'Nothing' means no keys: every agent calls its
    model without authentication (no @Authorization@ header), which is what
    an unauthenticated endpoint (a llama.cpp or ollama server on the LAN)
    expects. A tool secret sourced from an API key then fails to resolve.
    With a file, an agent naming a key id it does not hold fails to load; an
    empty @apiKeyId@ is an agent without a key.
    -}
    , hcDatabasePath :: FilePath
    -- ^ SQLite database, for 'withHost'; 'withHostStores' ignores it.
    , hcCompletion :: Maybe (OSAgentNode -> Completion)
    -- ^ Replaces every LLM call, e.g. with a mock in tests.
    , hcLiveSessionTtl :: NominalDiffTime
    , hcStreamTokens :: Bool
    -- ^ Stream root agents' LLM answers (see 'hostStreamTokens').
    , hcProcessParams :: ProcessParams
    -- ^ See 'hostProcessParams'.
    , hcTemplateLibraries :: TemplateLibraries
    -- ^ Libraries @.tramaj@ agent files may import; 'standardLibraries' by default.
    , hcOwnerApiKeysFiles :: [(Text, FilePath)]
    {- ^ Owners that call the LLM with their own API keys: an owner and a
    keys file in the format of 'hcApiKeysFile'. That file replaces
    'hcApiKeysFile' for the owner's sessions, it is not merged with it: a
    key id it does not hold is not looked up in 'hcApiKeysFile'. Owners not
    listed here, and sessions without an owner, use 'hcApiKeysFile'.
    A file that cannot be read or parsed, or an owner listed twice, fails
    the start ('OwnerApiKeysFailed').
    -}
    , hcToolIsolation :: Maybe IsolationSpec
    {- ^ Run the bash and MCP tool calls of every agent this host builds
    outside the process ("System.Agents.Tools.Isolated"). 'Nothing' (the
    default) runs them in-process, as before.
    -}
    , hcSessionSandbox :: Maybe SessionSandboxSetup
    {- ^ @--session-sandbox@ (@todos/session-sandbox.md@ §3): the backend
    that gives each session of an agent with a @sessionSandbox@ its own
    environment. 'Nothing': such an agent fails to load. Refused together
    with 'hcToolIsolation', since both claim bash tool calls.
    -}
    , hcSessionBudgetUrl :: Maybe Text
    {- ^ The one address of buckette at which a session may bring a budget of
    its own ("System.Agents.Budget.Session"), as
    'System.Agents.SessionBudget.readBudgetUrl' writes it. 'Nothing': none may.
    Agents with a @budget@ then load without the process's buckette.
    -}
    , hcSessionValues :: Maybe SessionValueRules
    {- ^ What a session may type itself, among the values it gives to an
    agent's template, and what it may only choose from a list. 'Nothing'
    (the default): a template can use a typed value anywhere. A file that
    breaks the rules is left out at the start ('HostAgentFileRefused').
    -}
    , hcLegacySessionDirs :: [FilePath]
    {- ^ Read-only fallback locations for pre-existing @conv.<uuid>.json@
    session history (@todos/os-as-standalone-server.md@ Design §6). When
    non-empty, 'withHost' and 'withHostStores' composite the primary
    backend with a file-backed read fallback over these directories
    ('mkCompositeSessionStore'), so old file-store history stays visible
    once the primary backend (SQLite or Postgres) is the one being written
    to. Both the TUI and @agents-exe serve@ go through this: passing a
    config's resolved session-store read prefixes here is what "serve gets
    the legacy fallback for free" means.
    -}
    }

-- | A configuration with the default idle time of 15 minutes.
defaultHostConfig :: [FilePath] -> Maybe FilePath -> FilePath -> HostConfig
defaultHostConfig files keysFile dbPath =
    HostConfig
        { hcAgentFiles = files
        , hcApiKeysFile = keysFile
        , hcDatabasePath = dbPath
        , hcCompletion = Nothing
        , hcLiveSessionTtl = 15 * 60
        , hcStreamTokens = False
        , hcProcessParams = mempty
        , hcTemplateLibraries = standardLibraries
        , hcOwnerApiKeysFiles = []
        , hcToolIsolation = Nothing
        , hcSessionSandbox = Nothing
        , hcSessionBudgetUrl = Nothing
        , hcSessionValues = Nothing
        , hcLegacySessionDirs = []
        }

data HostTrace
    = HostAgentTrace !AgentFactory.Trace
    | HostSubAgentTrace !OneShotTool.Trace
    | HostTreeTrace !TreeTrace
    | HostRecoveredSessions ![SessionId]
    | -- | Recovered sessions that were given a run at boot, to start again
      -- the background calls marked as safe to re-run (see
      -- 'Runner.recoverOnStartup').
      HostResumedForReruns ![SessionId]
    | -- | A recovered session whose running calls were failed because these
      -- required parameters are no longer bound (see 'Runner.recoverOnStartup').
      HostRecoveredParamsRequired !SessionId ![Text]
    | {- | A detached helper's report could not be delivered to its parent
      (its mailbox is full, or the hop limit is reached): the answer stays
      in the helper's session (@todos/helper-call-modes.md@ §4.5).
      -}
      HostHelperReportDropped !SessionId !SessionId !Text
    | -- | A narrowed helper session lost its secret narrowing and was failed (§4.6).
      HostNarrowingLost !SessionId
    | -- | @watch-session@ registrations re-registered at boot, by watch id
      -- (G11, @todos/os-as-standalone-server.md@; see 'Runner.recoverWatches').
      HostRecoveredWatches ![Text]
    | -- | Sessions whose run another process stopped renewing, taken over
      -- by this one (see 'Runner.takeOverExpired').
      HostTookOverSessions ![SessionId]
    | -- | A run stopped here because another process took the session over.
      HostRunLeaseLost !SessionId
    | -- | A heartbeat that failed (e.g. the database is unreachable), and why.
      HostCoordinationFailed !Text
    | -- | A runner event, by kind (e.g. @run.started@), for a session.
      HostRunnerTrace !Text !SessionId
    | {- | A session's run failed (the @session.failed@ event), with the
      reason the session's @status_detail@ holds and its cause. The reason is
      unbounded here: whoever logs it decides how much to keep.
      -}
      HostSessionFailed !SessionId !Text !FailureCause
    | -- | A stored agent that was not loaded, and why.
      HostStoredAgentSkipped !Text !Text
    | -- | Session sandboxes reconciled at start (@todos/session-sandbox.md@ §8).
      HostSandboxReconciled !Text
    | {- | Containers and snapshots of session sandboxes that were left as they
      are, since they may be another server's: which, why, and the commands
      that remove them.
      -}
      HostSandboxKept ![Text] ![Text] !Text ![Text]
    | {- | @todos/session-sandbox.md@ §5, decision 6: a tail call or a
      continue into an agent whose @sessionSandbox@ differs; the session
      keeps its sandbox (the session, the agent, the image kept, the image
      declared).
      -}
      HostSandboxDeclarationIgnored !SessionId !Text !Text !Text
    | {- | An operator recovered a session's sandbox
      (@POST \/v1\/sessions\/:id\/sandbox\/recover@): the session, the
      choice (@keep@ or @discard@), and where it started from (a snapshot
      id or @image@), or why it failed.
      -}
      HostSandboxRecovered !SessionId !Text !(Either Text Text)
    | -- | The agent files were read again ('reloadAgentFiles').
      HostAgentsReloaded !ReloadReport
    | -- | The list of agent files could not be made, so nothing was read again: why.
      HostAgentsNotReloaded !Text
    | -- | An agent file left out at the start for breaking 'hcSessionValues', and why.
      HostAgentFileRefused !FilePath !Text
    deriving (Show)

data HostError
    = AgentLoadFailed FilePath String
    | DuplicateAgentSlug Text
    | -- | The API keys file ('hcApiKeysFile') and what is wrong with it.
      ApiKeysFailed FilePath String
    | -- | An owner's API keys file ('hcOwnerApiKeysFiles') and what is wrong with it.
      OwnerApiKeysFailed Text FilePath String
    | -- | 'hcToolIsolation' names something that cannot run tool calls.
      ToolIsolationRefused Text
    | -- | 'hcSessionSandbox' cannot be used as configured.
      SessionSandboxRefused Text
    | -- | 'hcSessionValues' cannot be used as configured.
      SessionValuesRefused Text
    deriving (Show)

instance Exception HostError where
    displayException = \case
        AgentLoadFailed file err -> "cannot load the agent " <> file <> ": " <> err
        ApiKeysFailed file err -> "cannot read the API keys file " <> file <> ": " <> err
        SessionValuesRefused why -> Text.unpack why
        err -> show err

-- | Where a host keeps sessions, continuations, and stored agents.
data HostStores = HostStores
    { hsSessions :: SessionBackend
    , hsContinuations :: ContinuationStore
    , hsMail :: MailStore
    , hsWatches :: WatchStore
    , hsAgents :: Maybe AgentStore
    -- ^ 'Nothing': agents come from files only.
    , hsCoordination :: Coordination
    -- ^ 'noCoordination' unless other processes share the stores.
    , hsSandboxes :: SandboxStore
    -- ^ Session sandbox records and snapshots (@todos/session-sandbox.md@ §7).
    }

{- | Load the agents, open and migrate the SQLite database, and run the action.

The database gets WAL journaling and a busy timeout, so that the CLI (or a
second process) can read it while the host writes. Agent trees, and the MCP
servers they start, live as long as the action.
-}
withHost :: HostConfig -> Tracer IO HostTrace -> (Host -> IO a) -> IO a
withHost cfg tracer action =
    withConnection cfg.hcDatabasePath $ \conn -> do
        _ <- query_ conn "PRAGMA journal_mode = WAL" :: IO [Only Text]
        _ <- query_ conn "PRAGMA busy_timeout = 5000" :: IO [Only Int]
        backend <- mkSqliteSessionStore conn
        store <- mkSqliteContinuationStore conn
        mail <- mkSqliteMailStore conn
        watches <- mkSqliteWatchStore conn
        agents <- mkSqliteAgentStore conn
        sandboxes <- mkSqliteSandboxStore conn
        withHostStores cfg (HostStores backend store mail watches (Just agents) noCoordination sandboxes) tracer action

{- | Like 'withHost', with stores the caller opened (e.g. on Postgres, with
@agents-postgres@).
-}
withHostStores :: HostConfig -> HostStores -> Tracer IO HostTrace -> (Host -> IO a) -> IO a
withHostStores cfg stores tracer action = bracket (traverse openSessionBudgets cfg.hcSessionBudgetUrl) (mapM_ closeSessionBudgets) $ \sessionBudgets -> do
    let backend = case cfg.hcLegacySessionDirs of
            [] -> stores.hsSessions
            dirs -> mkCompositeSessionStore (stores.hsSessions : map (fileSessionBackend . FileSessionStore) dirs)
        store = stores.hsContinuations
    keys <- case cfg.hcApiKeysFile of
        Nothing -> pure NoApiKeysFile
        Just file -> readOpenApiKeysFileStrict file >>= either (throwIO . ApiKeysFailed file) pure
    ownerKeys <- loadOwnerApiKeys cfg.hcOwnerApiKeysFiles
    isolation <- case traverse toolIsolationFromSpec cfg.hcToolIsolation of
        Left err -> throwIO $ ToolIsolationRefused err
        Right iso -> pure iso
    forM_ cfg.hcSessionSandbox $ \setup ->
        when (maybe False (.svrImages) cfg.hcSessionValues && null setup.sssConfig.scImages) $
            throwIO $ SessionValuesRefused "--session-typed-images needs --session-sandbox-images, the images a session may type: give patterns, or '*' for any image"
    sandboxManager <- case (cfg.hcSessionSandbox, cfg.hcToolIsolation) of
        (Nothing, _) -> pure Nothing
        (Just _, Just _) -> throwIO $ SessionSandboxRefused "--session-sandbox and --isolate-tools cannot be used together: both claim bash tool calls"
        (Just setup, Nothing) -> do
            opened <- openSandboxBackend setup
            case opened of
                Left why -> throwIO $ SessionSandboxRefused why
                Right sbBackend -> do
                    mgr <- newSandboxManager setup.sssConfig (singleHost sbBackend) stores.hsSandboxes
                    -- §9.2: per-session MCP servers list their tools from a probe instance
                    setMcpProbe (McpProbe (withProbeInstance mgr))
                    pure (Just mgr)
    toolRuntime <- getToolRuntimeConfig
    let sandboxRefusals :: OSAgentNode -> IO [Text]
        sandboxRefusals node = (<>) <$> checkSandboxNeeds sandboxManager toolRuntime node <*> checkBudgetNeeds node
    let rootDeps =
            (defaultAgentDeps keys)
                { adContinuationStore = Just store
                , adCompletion = cfg.hcCompletion
                , adToolIsolation = isolation
                }
        -- These dependencies are fixed when the agents load, before any
        -- owner is known: they only serve a helper that could not be run
        -- as a session of its own (the runner builds those per owner).
        -- With per-owner keys, such a call has no keys to use, rather than
        -- the shared ones: it fails if the helper names one.
        subDeps =
            rootDeps
                { adSessionSink = SinkBackend backend
                , adApiKeys = if Map.null ownerKeys then keys else ApiKeysFile []
                }
        -- What a loaded agent's key id is checked against: it is missing
        -- only if no owner has it either (an owner whose own file lacks it
        -- gets the error when its session calls the model). Nothing is
        -- missing when 'hcCompletion' replaces the LLM.
        knownKeys
            | isJust cfg.hcCompletion = NoApiKeysFile
            | otherwise = foldl addApiKeys keys (Map.elems ownerKeys)
        props file =
            Props
                { apiKeys = knownKeys
                , apiKeysFile = fromMaybe "" cfg.hcApiKeysFile
                , rootAgentFile = file
                , interactiveTracer = contramap HostTreeTrace tracer
                , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool (contramap HostSubAgentTrace tracer) subDeps
                , sessionCatalog = backendCatalog backend
                , processParams = cfg.hcProcessParams
                , templateLibraries = cfg.hcTemplateLibraries
                , sessionValues = Nothing
                }
        -- One agent file, at the start and when the files are read again:
        -- the same checks, against the same limits.
        loadFile :: FilePath -> IO (Either LoadRefusal FileAgent)
        loadFile file =
            templateOf file >>= \case
                Left err -> pure (Left err)
                Right (Just ta) -> pure $ Right $ FileAgent file (Left ta) Nothing
                Right Nothing -> do
                    started <- getPOSIXTime
                    loadAgentTree (props file) >>= \case
                        Errors errs -> pure $ Left $ DoesNotLoad $ formatLoadingErrors errs
                        Initialized tree ->
                            sandboxRefusals tree.osTreeRoot >>= \case
                                [] -> Right . FileAgent file (Right tree.osTreeRoot) <$> treeMark started tree.osTreeRoot
                                errs -> releaseAgentNode tree.osTreeRoot >> pure (Left (DoesNotLoad (Text.intercalate "; " errs)))
        -- A template that reads parameters the operator did not supply
        -- waits for a session to supply them; anything else loads now.
        templateOf file
            | not (Template.isTemplateFile file) = pure (Right Nothing)
            | otherwise = do
                src <- try (Text.IO.readFile file)
                case src of
                    -- Loading it reports the error, as for any file.
                    Left (_ :: IOException) -> pure (Right Nothing)
                    Right txt -> case Template.probeTemplate (Template.TemplateEnv cfg.hcTemplateLibraries cfg.hcProcessParams) txt of
                        Left err -> pure $ Left $ DoesNotLoad $ Text.pack $ Template.renderTemplateError err
                        Right Nothing -> pure (Right Nothing)
                        Right (Just probe) -> lookAtValues file txt probe >>= \case
                          Left why -> pure (Left (BreaksValueRules (Base.slug probe.tprAgent) why))
                          Right params -> do
                            instances <- newTVarIO Map.empty
                            lock <- newMVar ()
                            pure $
                                Right . Just $
                                    TemplateAgent
                                        { taSlug = Base.slug probe.tprAgent
                                        , taFile = file
                                        , taSource = txt
                                        , taAgent = probe.tprAgent
                                        , taParams = params
                                        , taLoad = loadTemplate file txt params
                                        , taLook = lookAtTemplate file txt params
                                        , taAddresses = templateAddresses file txt probe
                                        , taInstances = instances
                                        , taLock = lock
                                        }
        -- The template's tree with a session's values, passed as process
        -- parameters (what --set-json would do), under the operator's.
        loadTemplate file txt params' values = case readTemplate file txt params' values of
            Left err -> pure (Left err)
            Right (templateProps, description) ->
                loadAgentTreeOf templateProps (Just description) >>= \case
                    Errors errs -> pure $ Left $ formatLoadingErrors errs
                    Initialized tree -> do
                        sandboxErrs <- sandboxRefusals tree.osTreeRoot
                        case sandboxErrs <> keyErrors txt params' values (map (.osNodeConfig) (allNodes tree.osTreeRoot)) of
                            [] -> pure (Right tree.osTreeRoot)
                            errs -> releaseAgentNode tree.osTreeRoot >> pure (Left (Text.intercalate "; " errs))
        -- The same up to where tools are started.
        lookAtTemplate file txt params' values = case readTemplate file txt params' values of
            Left err -> pure (Left err)
            Right (templateProps, description) ->
                discoverAgentConfigsOf templateProps{interactiveTracer = Tracer (const (pure ()))} (Just description) >>= \case
                    Left errs -> pure $ Left $ formatLoadingErrors errs
                    Right graph
                        | Left errs <- validateGraph templateProps graph -> pure $ Left $ formatLoadingErrors errs
                        | otherwise -> pure $ case keyErrors txt params' values (map (.nodeConfig) (Map.elems graph.graphNodes)) of
                            [] -> maybe (Left "the template describes no agent") Right (rootAndBelow graph)
                            errs -> Left (Text.intercalate "; " errs)
        readTemplate file txt params' values =
            either (Left . Text.pack . Template.renderTemplateError) (\(_, description) -> Right ((props file){processParams = params, sessionValues = underRules False txt params' values}, description)) $
                -- The template as it was read: an edit counts from the next
                -- reload on, and one that does not evaluate never does.
                Template.evalAgentTemplate (Template.TemplateEnv cfg.hcTemplateLibraries params) txt
          where
            params = Map.union cfg.hcProcessParams (Map.map (\v -> ProcessValue v False) values)
        keyErrors :: Text -> [TemplateParam] -> Map ParamName Aeson.Value -> [Base.Agent] -> [Text]
        keyErrors txt params' values agents
            -- The rules look at every address themselves.
            | isJust cfg.hcSessionValues = []
            | otherwise = keyEndpointErrors txt (Map.restrictKeys values (Set.fromList [p.tpName | p <- params', p.tpClosed])) agents
        rootAndBelow :: AgentConfigGraph -> Maybe (Base.Agent, [Base.Agent])
        rootAndBelow graph = do
            root <- Map.lookup graph.graphRootSlug graph.graphNodes
            pure (root.nodeConfig, [n.nodeConfig | (slug, n) <- Map.toList graph.graphNodes, slug /= graph.graphRootSlug])
        -- The agents are those a session gets with the values the template was
        -- listed with, and what other values may change is found by following
        -- each file with unknown ones.
        templateAddresses :: FilePath -> Text -> Template.TemplateProbe -> IO AgentAddresses
        templateAddresses file txt probe = do
            found <- try $ do
                graph <- discoverWith file txt probe probe.tprValues >>= either (const (discoverWith file txt probe (notEmpty probe.tprValues))) (pure . Right)
                case graph of
                    Left _ -> pure Nothing
                    Right g -> do
                        sources <- forM (Map.toList g.graphNodes) $ \(slug, n) ->
                            (,) (n.nodeConfig, slug == g.graphRootSlug) <$> if slug == g.graphRootSlug then pure (Just txt) else if Template.isTemplateFile n.nodeFile then Just <$> Text.IO.readFile n.nodeFile else pure Nothing
                        pure $ either (const Nothing) Just $ do
                            parts <- forM sources $ \((agent, isRoot), source) -> (\part -> (isRoot, (agent, part))) <$> traverse follow source
                            case partition fst parts of
                                ([(_, root)], below) -> openAddressesOf root (map snd below)
                                _ -> Left (Unsure "there is no one root")
            case found of
                Right (Just addresses) -> pure addresses
                Right Nothing -> pure unknown
                Left (e :: SomeException)
                    | Just (async :: SomeAsyncException) <- fromException e -> throwIO async
                    | otherwise -> pure unknown
          where
            unknown = unknownAddresses [p.tpName | p <- probe.tprParams]
            follow source = do
                program <- either (Left . Unsure . Text.pack) Right (Template.parseLibrary source)
                templateParts cfg.hcTemplateLibraries (Map.map (.pvRawValue) cfg.hcProcessParams) program
        notEmpty = Map.map (\v -> if v == Aeson.String "" then Aeson.String "placeholder" else v)
        discoverWith :: FilePath -> Text -> Template.TemplateProbe -> Map ParamName Aeson.Value -> IO (Either (NonEmpty.NonEmpty LoadingError) AgentConfigGraph)
        discoverWith file txt probe with =
            discoverAgentConfigsOf
                (props file){processParams = Map.union cfg.hcProcessParams (Map.map (`ProcessValue` False) with), interactiveTracer = Tracer (const (pure ())), sessionValues = underRules True txt probe.tprParams with}
                (Just (Base.AgentDescription probe.tprAgent))
        underRules placeholders txt params values =
            (\rules -> SessionValues rules allowed chosen typed txt placeholders) <$> cfg.hcSessionValues
          where
            (chosen, typed) = splitValues params values
            allowed = maybe (const True) (\m -> imageAllowed m.smConfig) sandboxManager
        -- What the values still to supply are used for, in the template and
        -- its helpers' files, and whether that breaks the rules already:
        -- with the values the template was listed with. What a helper's file
        -- has wrong otherwise is said when a session loads it.
        lookAtValues :: FilePath -> Text -> Template.TemplateProbe -> IO (Either Text [TemplateParam])
        lookAtValues file txt probe = do
            found <- discovered values >>= \case
                -- A helper's file may want a text that is not empty, which the root did not mind.
                Right (Left errs) | null [() | SessionValueRefused{} <- NonEmpty.toList errs] -> discovered (notEmpty values)
                result -> pure result
            case found of
                Right (Left errs) | refused@(_ : _) <- [e | e@SessionValueRefused{} <- NonEmpty.toList errs] -> pure $ Left $ Text.intercalate "; " [formatLoadingError e Map.empty | e <- refused]
                Right (Right graph) -> do
                    helpers <- mapM helperFile (helperFiles graph)
                    pure $ Right $ described (root <> concat helpers)
                Right (Left _) -> pure $ Right $ described root
                Left (e :: SomeException)
                    | Just (async :: SomeAsyncException) <- fromException e -> throwIO async
                    | otherwise -> pure $ Right $ described root
          where
            -- A directory of tools that a value names is not known yet: with a
            -- placeholder it can hold agents that have nothing to do with this one.
            helperFiles :: AgentConfigGraph -> [FilePath]
            helperFiles graph =
                [ n.nodeFile
                | (slug, n) <- Map.toList graph.graphNodes
                , slug /= graph.graphRootSlug
                , isJust cfg.hcSessionValues || slug `Set.member` referenced graph (Set.singleton graph.graphRootSlug)
                ]
            referenced :: AgentConfigGraph -> Set.Set Text -> Set.Set Text
            referenced graph seen =
                let more = Set.union seen (Set.fromList (concat [n.nodeExtraRefs | (slug, n) <- Map.toList graph.graphNodes, slug `Set.member` seen]))
                 in if more == seen then seen else referenced graph more
            values = probe.tprValues
            discovered :: Map ParamName Aeson.Value -> IO (Either SomeException (Either (NonEmpty.NonEmpty LoadingError) AgentConfigGraph))
            discovered = try . discoverWith file txt probe
            evaluateOf = templateEvaluate (Template.TemplateEnv cfg.hcTemplateLibraries cfg.hcProcessParams)
            atThese evaluate = [(evaluate, value) | Right value <- [evaluate values]]
            root = atThese (evaluateOf txt)
            helperFile path
                | not (Template.isTemplateFile path) = pure []
                | otherwise = either (\(_ :: IOException) -> []) (atThese . evaluateOf) <$> try (Text.IO.readFile path)
            described files = [p{tpUsedFor = map kindName (valueUses files values p)} | p <- probe.tprParams]
        -- An agent that asks a person for their LLM key ('Base.apiKeyParam')
        -- may not take the endpoint that key goes to from text typed for a
        -- session: only from the operator's values and from a closed list
        -- (@one-of@). So the endpoint has to be the one the template gives
        -- without the open values, for the root and every such helper.
        keyEndpointErrors txt closedValues agents =
            [ "agent '" <> Base.slug agent <> "' asks for an LLM key (apiKeyParam), so its modelUrl may only depend on the operator's values or on a parameter with a one-of list"
            | agent <- agents
            , isJust (Base.apiKeyParam agent)
            , Just (Base.modelUrl agent) /= operatorEndpoint
            ]
          where
            env = Template.TemplateEnv cfg.hcTemplateLibraries (Map.union cfg.hcProcessParams (Map.map (\v -> ProcessValue v False) closedValues))
            operatorEndpoint = case Template.probeTemplate env txt of
                Right (Just probe) -> Just (Base.modelUrl probe.tprAgent)
                Right Nothing -> either (const Nothing) (\(_, Base.AgentDescription a) -> Just (Base.modelUrl a)) (Template.evalAgentTemplate env txt)
                Left _ -> Nothing
        -- Each load of a stored agent gets a directory of its own under
        -- 'filesRoot', holding the tool files of the agent and its helpers;
        -- it goes away with the node ('releaseAgentNode').
        -- A stored agent's endpoint is whatever was sent to the API, so it
        -- may not ask people for their LLM key ('Base.apiKeyParam').
        loadStored _ _ sa helpers
            | (keyed : _) <- [a.saConfig | a <- sa : helpers, isJust (Base.apiKeyParam a.saConfig)] =
                pure $ Left $ "agent '" <> Base.slug keyed <> "': apiKeyParam is only for agents loaded from files, whose endpoint the operator chose"
        loadStored filesRoot counter sa helpers = do
            n <- atomicModifyIORef' counter (\i -> (i + 1, i)) :: IO Int
            let dir = filesRoot </> show n
                discard = removePathForcibly dir
                place :: Int -> StoredAgent -> IO (FilePath, Base.Agent)
                place i agent = let agentDir = dir </> show i in (,) agentDir <$> materializeToolFiles agentDir agent
                file = "<database>" </> Text.unpack (Base.slug sa.saConfig) <> ".json"
            result <- try $ do
                root <- place 0 sa
                others <- zipWithM place [1 ..] helpers
                loadAgentTreeFromConfigs (props file) root others
            case result of
                Left err -> discard >> pure (Left $ Text.pack $ show (err :: IOException))
                Right (Errors errs) -> discard >> pure (Left $ formatLoadingErrors errs)
                Right (Initialized tree) -> do
                    atomically $ modifyTVar' tree.osTreeRoot.osNodeRelease (++ [discard])
                    refusals <- sandboxRefusals tree.osTreeRoot
                    case refusals of
                        [] -> pure $ Right tree.osTreeRoot
                        errs -> releaseAgentNode tree.osTreeRoot >> pure (Left (Text.intercalate "; " errs))
    leftOut <- newTVarIO Map.empty
    let noted file = do
            loaded <- loadFile file
            atomically $ modifyTVar' leftOut $ case loaded of
                Left (BreaksValueRules slug why) -> Map.insert file (slug, why)
                _ -> Map.delete file
            pure loaded
    fileAgents <- fmap concat $ forM cfg.hcAgentFiles $ \file ->
        noted file >>= \case
            Right agent -> pure [agent]
            Left (DoesNotLoad why) -> throwIO (AgentLoadFailed file (Text.unpack why))
            -- It is no reason for the other agents not to be there.
            Left (BreaksValueRules _ why) -> [] <$ runTracer tracer (HostAgentFileRefused file why)
    withSystemTempDirectory "agents-stored" $ \filesRoot -> do
        forM_ sandboxManager $ \mgr -> atomically $ writeTVar mgr.smOwnDirs [filesRoot]
        agents <- indexBySlug fileAgents
        files <- FileAgents <$> newTVarIO agents <*> pure (fmap (either (Left . refusalText) Right) . noted) <*> newMVar () <*> pure leftOut
        loaded <- newTVarIO Map.empty
        lock <- newMVar ()
        retire <- newTVarIO releaseAgentNode
        counter <- newIORef 0
        let storedAgents = StoredAgents stores.hsAgents loaded (loadStored filesRoot counter) lock retire
        forM_ stores.hsAgents $ \agentStore -> do
            saved <- agentStore.asList
            let (hidden, usable) = partition (\sa -> Map.member (Base.slug sa.saConfig) agents) saved
                available = Map.fromList [(Base.slug sa.saConfig, sa) | sa <- usable]
                skip sa = runTracer tracer . HostStoredAgentSkipped (storedSlug sa)
            forM_ hidden $ \sa -> skip sa "an agent file has the same slug"
            forM_ usable $ \sa ->
                case resolveHelpers available sa.saConfig of
                    Left err -> skip sa (formatHelperError err)
                    Right helpers ->
                        loadStored filesRoot counter sa helpers >>= \case
                            Left err -> skip sa err
                            Right node -> atomically $ modifyTVar' loaded (Map.insert (Base.slug sa.saConfig) (sa, node))
        action
            Host
                { hostFiles = files
                , hostStoredAgents = storedAgents
                , hostDeps = rootDeps
                , hostOwnerApiKeys = ownerKeys
                , hostSubAgentDeps = subDeps
                , hostBackend = backend
                , hostContinuations = store
                , hostMail = stores.hsMail
                , hostWatches = stores.hsWatches
                , hostCoordination = stores.hsCoordination
                , hostTracer = tracer
                , hostStreamTokens = cfg.hcStreamTokens
                , hostLiveSessionTtl = cfg.hcLiveSessionTtl
                , hostProcessParams = cfg.hcProcessParams
                , hostSessionValues = cfg.hcSessionValues
                , hostSessionBudgets = sessionBudgets
                , hostSandbox = sandboxManager
                }
  where
    loadOwnerApiKeys :: [(Text, FilePath)] -> IO (Map Text LoadedApiKeys)
    loadOwnerApiKeys = go Map.empty
      where
        go acc [] = pure acc
        go acc ((owner, file) : rest)
            | Text.null owner = throwIO $ OwnerApiKeysFailed owner file "empty owner"
            | Map.member owner acc = throwIO $ OwnerApiKeysFailed owner file "owner listed twice"
            | otherwise =
                try (readOpenApiKeysFileStrict file) >>= \case
                    Left (e :: IOException) -> throwIO $ OwnerApiKeysFailed owner file (show e)
                    Right (Left err) -> throwIO $ OwnerApiKeysFailed owner file err
                    Right (Right loaded) -> go (Map.insert owner loaded acc) rest

    indexBySlug :: [FileAgent] -> IO (Map Text FileAgent)
    indexBySlug = go Map.empty
      where
        go :: Map Text FileAgent -> [FileAgent] -> IO (Map Text FileAgent)
        go acc [] = pure acc
        go acc (agent : rest)
            | Map.member (fileAgentSlug agent) acc = throwIO $ DuplicateAgentSlug (fileAgentSlug agent)
            | otherwise = go (Map.insert (fileAgentSlug agent) agent acc) rest

-------------------------------------------------------------------------------
-- Agents from files
-------------------------------------------------------------------------------

-- | Why an agent file is not loaded.
data LoadRefusal
    = DoesNotLoad Text
    | -- | It would, without 'hcSessionValues': the agent's slug, and why.
      BreaksValueRules Text Text

refusalText :: LoadRefusal -> Text
refusalText = \case
    DoesNotLoad why -> why
    BreaksValueRules _ why -> why

-- | The root agents from files, which can be read again while the host runs.
data FileAgents = FileAgents
    { faLoaded :: TVar (Map Text FileAgent)
    , faLoad :: FilePath -> IO (Either Text FileAgent)
    , faLock :: MVar ()
    -- ^ Serialises reloads.
    , faLeftOut :: TVar (Map FilePath (Text, Text))
    -- ^ The files that broke 'hcSessionValues' when they were read last: the slug, and why.
    }

{- | Why there is no agent with this slug, when a file has it and was left out
for breaking 'hcSessionValues'.
-}
whyLeftOut :: Host -> Text -> IO (Maybe Text)
whyLeftOut host slug = listToMaybe . (\files -> [why | (s, why) <- Map.elems files, s == slug]) <$> readTVarIO host.hostFiles.faLeftOut

-- | A root agent file as it was loaded.
data FileAgent = FileAgent
    { fgFile :: FilePath
    , fgAgent :: Either TemplateAgent OSAgentNode
    , fgMark :: Maybe Text
    -- ^ Its 'treeFingerprint', for an agent that is no template.
    }

fileAgentSlug :: FileAgent -> Text
fileAgentSlug a = either (.taSlug) (Base.slug . (.osNodeConfig)) a.fgAgent

-- | The trees loaded for a file: several for a template, one for each set of values.
fileAgentRoots :: FileAgent -> STM [OSAgentNode]
fileAgentRoots a = case a.fgAgent of
    Left ta -> map fst . Map.elems <$> readTVar ta.taInstances
    Right node -> pure [node]

-- | These agents as if from files, which nothing reads again (for tests).
fixedFileAgents :: [OSAgentNode] -> IO FileAgents
fixedFileAgents nodes = do
    loaded <- newTVarIO (Map.fromList [(Base.slug n.osNodeConfig, FileAgent n.osNodeFile (Right n) Nothing) | n <- nodes])
    FileAgents loaded (\_ -> pure (Left "this host loads no agent files")) <$> newMVar () <*> newTVarIO Map.empty

-- | The root agents from files, without the templates a session has to fill in.
hostFileAgents :: Host -> IO (Map Text OSAgentNode)
hostFileAgents host = Map.mapMaybe (either (const Nothing) Just . (.fgAgent)) <$> readTVarIO host.hostFiles.faLoaded

{- | The root agent files that are @.tramaj@ templates reading parameters the
operator did not supply, by slug: each session supplies them, and gets an
agent of its own ('instantiateTemplateAgent'). Not in 'hostFileAgents'.
-}
hostFileTemplates :: Host -> IO (Map Text TemplateAgent)
hostFileTemplates host = Map.mapMaybe (either Just (const Nothing) . (.fgAgent)) <$> readTVarIO host.hostFiles.faLoaded

-- | Every tree loaded from the agent files that are in service.
hostFileRoots :: Host -> STM [OSAgentNode]
hostFileRoots host = fmap concat . mapM fileAgentRoots . Map.elems =<< readTVar host.hostFiles.faLoaded

-- | Whether a file defines an agent with this slug.
definedByFile :: Host -> Text -> IO Bool
definedByFile host slug = Map.member slug <$> readTVarIO host.hostFiles.faLoaded

-- | What 'reloadAgentFiles' did: slugs, and the files that did not load with the reason.
data ReloadReport = ReloadReport
    { rrAdded :: [Text]
    , rrChanged :: [Text]
    , rrRemoved :: [Text]
    , rrUnchanged :: [Text]
    , rrFailed :: [(FilePath, Text, Maybe Text)]
    -- ^ The file, why, and the slug of the agent it had and keeps, if it had one.
    , rrReplaced :: [OSAgentNode]
    -- ^ The trees taken out of service: to be released once no session uses them.
    }

instance Show ReloadReport where
    showsPrec d r = showsPrec d (r.rrAdded, r.rrChanged, r.rrRemoved, r.rrUnchanged, r.rrFailed)

{- | Read the agent files again, for new sessions: the given files are all
there are from now on.

* A file that does not load leaves the agent it had as it was, and the other
  files are not concerned.
* An agent whose file is gone, or not in the list any more, is no longer
  there for a new session.
* An agent for which nothing has changed on disk ('treeFingerprint') is kept,
  so its MCP servers are not started again.
* Two files with one slug: the one that has it keeps it.

The caller is given the trees taken out of service, in the transaction that
does it, and releases them once no session uses them. One reload at a time.
-}
reloadAgentFiles :: Host -> ([OSAgentNode] -> STM ()) -> [FilePath] -> IO ReloadReport
reloadAgentFiles host onReplaced listed = withMVar files.faLock $ \_ -> do
    before <- readTVarIO files.faLoaded
    let had = Map.fromList [(a.fgFile, a) | a <- Map.elems before]
    outcomes <- concat <$> mapM (mapConcurrently (\file -> (,) file <$> outcomeOf (Map.lookup file had) file)) (chunks (nub listed))
    let held = [(file, a, fresh) | (file, outcome) <- outcomes, Just (a, fresh) <- [inService (Map.lookup file had) outcome]]
        -- Who has a slug already goes first.
        (holders, others) = partition (\(file, a, _) -> fmap fileAgentSlug (Map.lookup file had) == Just (fileAgentSlug a)) held
        (claimed, losers) = foldl claim (Map.empty, []) (holders <> others)
        -- A file that lost to another keeps what it had, if that is free.
        after = foldl (\acc (_, _, _, old) -> maybe acc (\a -> Map.insertWith (\_ kept -> kept) (fileAgentSlug a) (a, False) acc) old) claimed losers
        claim (acc, lost) (file, a, fresh) = case Map.lookup (fileAgentSlug a) acc of
            Nothing -> (Map.insert (fileAgentSlug a) (a, fresh) acc, lost)
            Just (winner, _) -> (acc, lost <> [(file, a, winner.fgFile, if fresh then Map.lookup file had else Nothing)])
        keptFiles = Set.fromList [a.fgFile | (a, False) <- Map.elems after]
    replaced <- atomically $ do
        writeTVar files.faLoaded (Map.map fst after)
        modifyTVar' files.faLeftOut (`Map.restrictKeys` Set.fromList listed)
        gone <- concat <$> mapM fileAgentRoots [a | a <- Map.elems before, a.fgFile `Set.notMember` keptFiles]
        gone <$ onReplaced gone
    forM_ [a | (_, a, fresh) <- held, fresh, (file', a', _, _) <- losers, file' == a.fgFile, file' == a'.fgFile] $ \a ->
        atomically (fileAgentRoots a) >>= mapM_ releaseAgentNode
    let keptSlug file = fileAgentSlug <$> (Map.lookup file had >>= \a -> if file `Set.member` keptFiles then Just a else Nothing)
        freshSlugs = [slug | (slug, (_, True)) <- Map.toList after]
    pure
        ReloadReport
            { rrAdded = filter (`Map.notMember` before) freshSlugs
            , rrChanged = filter (`Map.member` before) freshSlugs
            , rrRemoved = [slug | slug <- Map.keys before, Map.notMember slug after]
            , rrUnchanged = [slug | (slug, (a, False)) <- Map.toList after, a.fgFile `notElem` ([file | (file, Failed _) <- outcomes] <> [file | (file, _, _, _) <- losers])]
            , rrFailed =
                [(file, why, keptSlug file) | (file, Failed why) <- outcomes]
                    <> [(file, "the slug " <> fileAgentSlug a <> " is also that of " <> Text.pack other, keptSlug file) | (file, a, other, _) <- losers]
            , rrReplaced = replaced
            }
  where
    files = host.hostFiles

    -- A few at a time: a slow MCP server should not hold up every other file.
    chunks [] = []
    chunks xs = take 4 xs : chunks (drop 4 xs)

    inService old = \case
        Loaded a -> Just (a, True)
        Same a -> Just (a, False)
        Failed _ -> (\a -> (a, False)) <$> old
        Gone -> Nothing

    outcomeOf :: Maybe FileAgent -> FilePath -> IO Outcome
    outcomeOf old file = do
        there <- doesFileExist file
        same <- maybe (pure False) isSame old
        case old of
            Just _ | not there -> pure Gone
            Nothing | not there -> pure (Failed "there is no such file")
            Just a | same -> pure (Same a)
            _ ->
                try (files.faLoad file) >>= \case
                    Right (Right a) -> pure (Loaded a)
                    Right (Left why) -> pure (Failed why)
                    Left e
                        | Just (async :: SomeAsyncException) <- fromException e -> throwIO async
                        | otherwise -> pure (Failed (Text.pack (displayException (e :: SomeException))))

    isSame :: FileAgent -> IO Bool
    isSame a = case a.fgAgent of
        Right node -> isMarked (node, a.fgMark)
        Left ta ->
            try (Text.IO.readFile a.fgFile) >>= \case
                Right now | now == ta.taSource -> readTVarIO ta.taInstances >>= fmap and . mapM isMarked . Map.elems
                Right _ -> pure False
                Left (_ :: IOException) -> pure False

    isMarked :: (OSAgentNode, Maybe Text) -> IO Bool
    isMarked (_, Nothing) = pure False
    isMarked (node, mark) = (== mark) <$> treeFingerprint node

-- | What became of one file in a reload.
data Outcome = Loaded FileAgent | Same FileAgent | Failed Text | Gone

-------------------------------------------------------------------------------
-- Stored agents
-------------------------------------------------------------------------------

-- | Agents kept in the database, loaded next to the agents from files.
data StoredAgents = StoredAgents
    { stStore :: Maybe AgentStore
    , stLoaded :: TVar (Map Text (StoredAgent, OSAgentNode))
    , stLoad :: StoredAgent -> [StoredAgent] -> IO (Either Text OSAgentNode)
    -- ^ Load an agent with the stored agents it reaches ('resolveHelpers').
    , stLock :: MVar ()
    -- ^ Serialises edits.
    , stRetire :: TVar (OSAgentNode -> IO ())
    {- ^ What to do with a node an edit took out of service. Stops its MCP
    servers right away, until a session runner replaces it with one that
    waits for the sessions still using the node ('retireStoredNode').
    -}
    }

-- | No stored agents, and no way to store any (e.g. for tests).
noStoredAgents :: IO StoredAgents
noStoredAgents = do
    loaded <- newTVarIO Map.empty
    lock <- newMVar ()
    retire <- newTVarIO releaseAgentNode
    pure $ StoredAgents Nothing loaded (\_ _ -> pure (Left "this host stores no agents")) lock retire

data AgentSource = FromFile | FromDatabase StoredAgent

-- | Every root agent, by slug. A file agent hides a stored one with its slug.
hostAllAgents :: Host -> IO (Map Text (AgentSource, OSAgentNode))
hostAllAgents host = do
    fromFiles <- hostFileAgents host
    stored <- readTVarIO host.hostStoredAgents.stLoaded
    pure $
        Map.union
            (Map.map (\node -> (FromFile, node)) fromFiles)
            (Map.map (\(sa, node) -> (FromDatabase sa, node)) stored)

lookupAgent :: Host -> Text -> IO (Maybe OSAgentNode)
lookupAgent host slug = fmap snd . Map.lookup slug <$> hostAllAgents host

data AgentEditError
    = -- | The host has no agent store.
      EditsUnsupported
    | AgentDefinedByFile Text
    | -- | The configuration uses these file-based fields.
      AgentUsesFiles [Text]
    | -- | A tool path or a file path leaves the agent's directory, or a
      -- helper is named with a path: one message per problem.
      AgentInvalidPaths [Text]
    | -- | An @extraAgents@ entry names no stored agent, or closes a cycle.
      AgentHelperError HelperError
    | AgentFailedToLoad Text
    | NoStoredAgent Text
    | -- | The agent cannot be deleted: these stored agents name it as a helper.
      AgentInUse Text [Text]
    deriving (Show, Eq)

formatHelperError :: HelperError -> Text
formatHelperError = \case
    UnknownHelper from slug -> from <> " names " <> slug <> " in extraAgents, which is not a stored agent"
    HelperCycle slugs -> "extraAgents of stored agents form a cycle: " <> Text.intercalate " -> " slugs

{- | Choose what happens to a stored agent's node once an edit replaces or
deletes it (see 'stRetire'). A session runner uses this to wait for the
sessions that still use the node.
-}
setStoredNodeRetirement :: Host -> (OSAgentNode -> IO ()) -> IO ()
setStoredNodeRetirement host retire = atomically $ writeTVar host.hostStoredAgents.stRetire retire

-- | Hand a node an edit took out of service to 'stRetire'.
retireStoredNode :: StoredAgents -> OSAgentNode -> IO ()
retireStoredNode st node = readTVarIO st.stRetire >>= \retire -> retire node

{- | Store an agent and load it, replacing a stored agent with its slug.
Sessions that already built the previous version keep it until the runner
drops them from memory; its MCP servers are stopped then, and not before
('stRetire'). Returns whether the agent is new.
-}
putStoredAgent :: Host -> Maybe Text -> Base.Agent -> IO (Either AgentEditError (StoredAgent, Bool))
putStoredAgent host by agent = putStoredAgentWithFiles host by agent Map.empty

{- | 'putStoredAgent', with the files of the agent's bash tools: its
@toolDirectory@ and @bashToolboxes@ paths are relative to the directory
these files are written to when the agent is loaded.

The agent's @extraAgents@ name stored agents that exist already, and may
not lead back to it. Stored agents that reach this one as a helper are
loaded again, so that they call the new version.
-}
putStoredAgentWithFiles :: Host -> Maybe Text -> Base.Agent -> ToolFiles -> IO (Either AgentEditError (StoredAgent, Bool))
putStoredAgentWithFiles host by agent files = case st.stStore of
    Nothing -> pure $ Left EditsUnsupported
    Just agentStore -> withMVar st.stLock $ \_ -> do
        now <- getCurrentTime
        loaded <- readTVarIO st.stLoaded
        inFile <- definedByFile host (Base.slug agent)
        let slug = Base.slug agent
            candidate = StoredAgent agent files now by
            available = Map.insert slug candidate (Map.map fst loaded)
            checked
                | inFile = Left $ AgentDefinedByFile slug
                | fields@(_ : _) <- fileBasedFields agent = Left $ AgentUsesFiles fields
                | errs@(_ : _) <- storedPathErrors agent files = Left $ AgentInvalidPaths errs
                | otherwise = either (Left . AgentHelperError) Right (resolveHelpers available agent)
        case checked of
            Left err -> pure $ Left err
            Right helpers ->
                st.stLoad candidate helpers >>= \case
                    Left err -> pure $ Left $ AgentFailedToLoad err
                    Right node -> do
                        sa <- agentStore.asPut by agent files
                        let previous = Map.lookup slug loaded
                        atomically $ modifyTVar' st.stLoaded (Map.insert slug (sa, node))
                        mapM_ (retireStoredNode st . snd) previous
                        reloadDependents (Map.insert slug sa (Map.map fst loaded)) slug
                        pure $ Right (sa, isNothing previous)
  where
    st = host.hostStoredAgents
    -- A dependent that does not load again keeps its previous version.
    reloadDependents available slug =
        forM_ (Map.toList available) $ \(other, sa) ->
            case resolveHelpers available sa.saConfig of
                Right helpers | other /= slug, slug `elem` map storedSlug helpers -> do
                    st.stLoad sa helpers >>= \case
                        Left err -> runTracer host.hostTracer $ HostStoredAgentSkipped other ("not reloaded after " <> slug <> " changed: " <> err)
                        Right node -> do
                            previous <- Map.lookup other <$> readTVarIO st.stLoaded
                            atomically $ modifyTVar' st.stLoaded (Map.insert other (sa, node))
                            mapM_ (retireStoredNode st . snd) previous
                _ -> pure ()

{- | Remove a stored agent. Its sessions stay; runs on them fail until an
agent with the slug exists again. An agent that other stored agents name as
a helper is not removed.
-}
deleteStoredAgent :: Host -> Text -> IO (Either AgentEditError ())
deleteStoredAgent host slug = case st.stStore of
    Nothing -> pure $ Left EditsUnsupported
    Just agentStore -> withMVar st.stLock $ \_ -> do
        loaded <- readTVarIO st.stLoaded
        inFile <- definedByFile host slug
        let referrers = [other | (other, (sa, _)) <- Map.toList loaded, other /= slug, slug `elem` referencedSlugs sa.saConfig]
        if inFile
            then pure $ Left $ AgentDefinedByFile slug
            else
                if not (null referrers)
                    then pure $ Left $ AgentInUse slug referrers
                    else do
                        removed <- agentStore.asDelete slug
                        atomically $ modifyTVar' st.stLoaded (Map.delete slug)
                        mapM_ (retireStoredNode st . snd) (Map.lookup slug loaded)
                        pure $ if removed then Right () else Left (NoStoredAgent slug)
  where
    st = host.hostStoredAgents

storedSlug :: StoredAgent -> Text
storedSlug sa = Base.slug sa.saConfig

-------------------------------------------------------------------------------
-- Session sandboxes
-------------------------------------------------------------------------------

-- | How the operator enables session sandboxes (@--session-sandbox@ and its options).
data SessionSandboxSetup = SessionSandboxSetup
    { sssBackend :: SandboxHostId -> SandboxBackend
    -- ^ The backend, for this host's id.
    , sssHostId :: Maybe Text
    -- ^ @--session-sandbox-host-id@; the hostname when not given.
    , sssConfig :: SandboxConfig
    }

{- | The backend of a setup on this host, under its host id (the hostname
unless @--session-sandbox-host-id@ says otherwise), once its probe says it
can run here.
-}
openSandboxBackend :: SessionSandboxSetup -> IO (Either Text SandboxBackend)
openSandboxBackend setup = do
    hostId <- maybe (SandboxHostId . Text.strip . Text.pack . nodeName <$> getSystemID) (pure . SandboxHostId) setup.sssHostId
    let sbBackend = setup.sssBackend hostId
    support <- sbBackend.sbProbe
    badMounts <- allowedMountsProblem setup.sssConfig.scHostMounts
    pure $ case (support.bsAvailable, badMounts) of
        (Left why, _) -> Left ("--session-sandbox " <> sbBackend.sbName <> ": " <> why)
        (_, Just why) -> Left why
        (Right (), Nothing) -> Right sbBackend

-- | Rootless podman, the only backend built (@--session-sandbox podman@).
podmanSandboxSetup :: Maybe Text -> SandboxConfig -> SessionSandboxSetup
podmanSandboxSetup hostId cfg =
    SessionSandboxSetup
        { sssBackend = \h -> podmanBackend (defaultPodmanConfig h){pcDiskMeasured = isJust cfg.scDiskMb}
        , sssHostId = hostId
        , sssConfig = cfg
        }

-- | @--session-sandbox@ and its options (@todos/session-sandbox.md@ §3).
data SessionSandboxFlags = SessionSandboxFlags
    { ssfBackend :: Text
    , ssfImages :: [Text]
    , ssfIdleSeconds :: Int
    , ssfKeep :: Int
    , ssfSnapshotMaxAge :: Maybe Int
    , ssfMaxRunning :: Int
    , ssfDiskQuotaMb :: Maybe Int
    , ssfHostId :: Maybe Text
    , ssfFileMaxMb :: Int
    -- ^ The largest file the serve UI's file browser reads, in MiB.
    , ssfAllowedCaps :: [Text]
    -- ^ @--session-sandbox-allow-cap@, normalized: what an agent's @capAdd@ may name.
    , ssfNoHostMounts :: Bool
    -- ^ @--session-sandbox-no-host-mounts@.
    , ssfAllowedMounts :: [AllowedMount]
    -- ^ @--session-sandbox-allow-mount@: when any is given, only these are allowed.
    , ssfNoHostNetwork :: Bool
    -- ^ @--session-sandbox-no-host-network@.
    , ssfDiskMb :: Maybe Int
    -- ^ @--session-sandbox-disk-mb@.
    , ssfExport :: Bool
    -- ^ @--session-sandbox-export@.
    , ssfExportMaxMb :: Int
    -- ^ @--session-sandbox-export-max-mb@.
    , ssfExports :: Int
    -- ^ @--session-sandbox-exports@.
    }
    deriving (Show, Eq)


-- | The host's setup for 'SessionSandboxFlags'.
sessionSandboxSetup :: SessionSandboxFlags -> SessionSandboxSetup
sessionSandboxSetup f =
    podmanSandboxSetup
        f.ssfHostId
        defaultSandboxConfig
            { scImages = f.ssfImages
            , scIdleSeconds = f.ssfIdleSeconds
            , scKeep = f.ssfKeep
            , scSnapshotMaxAge = f.ssfSnapshotMaxAge
            , scMaxRunning = f.ssfMaxRunning
            , scDiskQuotaMb = f.ssfDiskQuotaMb
            , scFileMaxBytes = f.ssfFileMaxMb * 1024 * 1024
            , scAllowedCaps = f.ssfAllowedCaps
            , scHostMounts = if f.ssfNoHostMounts || not (null f.ssfAllowedMounts) then OnlyHostMounts f.ssfAllowedMounts else AnyHostMounts
            , scHostNetwork = not f.ssfNoHostNetwork
            , scDiskMb = f.ssfDiskMb
            , scExport = if f.ssfExport then Just (ExportLimits (fromIntegral f.ssfExportMaxMb * 1024 * 1024) f.ssfExports) else Nothing
            }

-- | What a session of an agent tree needs inside its sandbox.
data SandboxNeeds = SandboxNeeds
    { snToolDirs :: [FilePath]
    -- ^ Directories of bash tools, and of skills that have scripts, mounted read-only at the same path.
    , snBwrap :: Bool
    -- ^ A tool asks for @runtime.sandbox@: bwrap runs inside (§9.1).
    }
    deriving (Show, Eq)

-- | The needs of a node and its helpers.
nodeSandboxNeeds :: OSAgentNode -> IO SandboxNeeds
nodeSandboxNeeds node = do
    regs <- concat <$> mapM (readTVarIO . (.osNodeTools)) (allNodes node)
    hostRuns <- concat <$> mapM hostRunPaths (allNodes node)
    -- tools marked @"runs": "host"@ (§9) need neither a mount nor bwrap inside
    let onHost :: ScriptDescription -> Bool
        onHost sd = any (\p -> sd.scriptPath == p || takeDirectory sd.scriptPath == p) hostRuns
        scripts = [d | r <- regs, BashTool d <- [r.innerTool.toolDef], not (onHost d)]
        dirs = nub [takeDirectory sd.scriptPath | sd <- scripts]
        skillScripts = [d | r <- regs, SkillScriptTool d <- [r.innerTool.toolDef]]
        bwrap = or [isJust rt.runtimeSandbox | sd <- scripts, Just rt <- [scriptRuntimeOf sd.scriptInfo]]
    canon <- mapM (\d -> either (const d) id <$> (try (canonicalizePath d) :: IO (Either IOException FilePath))) dirs
    skillDirs <- mapM skillDirectoryOfScript skillScripts
    pure (SandboxNeeds (nub (canon <> skillDirs)) bwrap)


{- | The bash tool sources of an agent that run on the host
(@"runs": "host"@): directories and single tools, as absolute paths.
-}
hostRunPaths :: OSAgentNode -> IO [FilePath]
hostRunPaths node = do
    paths <- ToolPaths.resolveToolPaths (takeDirectory node.osNodeFile) node.osNodeConfig
    pure (concatMap onHost (concat [s.tspDescription : maybeToList s.tspAlso | s <- paths.tpSources]))
  where
    onHost d = case d of
        Base.FileSystemDirectory fd | fd.fsDirRuns == Just RunsHost -> [fd.fsDirPath]
        Base.SingleTool sd | sd.singleToolRuns == Just RunsHost -> [sd.singleToolPath]
        _ -> []

-- | A node and every node below it.
allNodes :: OSAgentNode -> [OSAgentNode]
allNodes n = n : concatMap allNodes n.osNodeChildren

{- | Why an agent tree cannot load on this host, for its session sandbox
(§3, §9.1): a @sessionSandbox@ with no backend here, an image the operator
does not allow, a tool that needs Landlock inside an instance.
-}
checkSandboxNeeds :: Maybe SandboxManager -> ToolRuntimeConfig -> OSAgentNode -> IO [Text]
checkSandboxNeeds mgr toolRuntime root = do
    own <- concat <$> mapM check (allNodes root)
    nones <- if any (isJust . Base.sessionSandbox . (.osNodeConfig)) (allNodes root) then concat <$> mapM helperNone (allNodes root) else pure []
    pure (own <> nones)
  where
    -- §5.2: @sandbox: none@ only for a helper with no tool that needs one
    helperNone :: OSAgentNode -> IO [Text]
    helperNone node = do
        let refs = [r | r <- fromMaybe [] (Base.extraAgents node.osNodeConfig), Base.extraAgentSandbox r == Just HelperNone]
        fmap concat $ forM refs $ \r -> case [n | n <- allNodes root, Base.slug n.osNodeConfig == Base.extraAgentSlug r] of
            (h : _) -> do
                needs <- nodeSandboxNeeds h
                pure
                    [ "agent " <> Base.slug node.osNodeConfig <> ": extraAgents " <> Base.extraAgentSlug r <> ": sandbox: none is only for a helper with no tool that needs a sandbox, and this one has bash tools, skills with scripts or a sessionSandbox"
                    | not (null needs.snToolDirs) || isJust (Base.sessionSandbox h.osNodeConfig)
                    ]
            [] -> pure []
    check node = case Base.sessionSandbox node.osNodeConfig of
        Nothing -> pure []
        Just spec -> do
            needs <- nodeSandboxNeeds node
            let slug = Base.slug node.osNodeConfig
            refusals <- case mgr of
                Nothing -> pure []
                Just m -> do
                    asked <- either id (const []) <$> operatorRefusals m.smConfig [] spec
                    -- its bash tools' and skills' directories are mounted too, read-only
                    own <- readTVarIO m.smOwnDirs
                    tools <- resolveMounts m.smConfig.scHostMounts own [SandboxMount d d False | d <- needs.snToolDirs]
                    pure (asked <> either (map (<> ". It holds bash tools or a skill of this agent, and is mounted for them")) (const []) tools)
            pure $ case mgr of
                Nothing -> ["agent " <> slug <> ": sessionSandbox: this host has no session sandbox backend (start it with --session-sandbox podman)"]
                Just m ->
                    [ "agent " <> slug <> ": sessionSandbox.image: " <> spec.specImage <> " is not allowed by --session-sandbox-images"
                    | not (imageAllowed m.smConfig spec.specImage)
                    ]
                        <> [ "agent " <> slug <> ": " <> why
                           | why <- refusals
                           ]
                        <> [ "agent " <> slug <> ": a tool declares runtime.sandbox and runs inside a session sandbox, where --sandbox landlock cannot confine it (use --sandbox bwrap or auto)"
                           | needs.snBwrap
                           , toolRuntime.sandboxMechanism == Just SandboxLandlock
                           ]
