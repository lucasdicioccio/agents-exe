{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | Run durable agent sessions inside a long-lived process.

A 'SessionRunner' owns, per session:

* a lock that serialises every change to the session;
* at most one run: a background thread stepping the session until it
  stops, is blocked on deferred calls, or (in 'StepOnce' mode) took a step;
* the session's agent, kept between runs so that background tool calls
  started by one run are picked up by the next.

External results for deferred calls (@completeCall@) are delivered as
'ContinuationResult' mail on the session's durable mailbox
(@todos/session-mailbox.md@, a Phase 3 follow-up) rather than a
runner-private queue; 'Session.Step.applyContinuationMail' is what a run
actually applies them with, at the same point it processes every other
kind of mail.

Every write goes through 'sbCompareAndStore', so a second process writing
the same session is detected rather than silently overwritten.
-}
module System.Agents.Host.Runner (
    -- * Runner
    SessionRunner,
    newSessionRunner,
    shutdownSessionRunner,
    withSessionRunner,
    RunnerStats (..),
    SandboxTotals (..),
    runnerStats,

    -- * Operations
    RunMode (..),
    NewMessage (..),
    RunnerError (..),
    RunnerConfig (..),
    defaultRunnerConfig,
    newSessionRunnerWith,
    sessionBudgetJSON,
    bringBudget,
    createSession,
    createSessionAs,
    createSessionAsWithParent,
    createSessionSecured,
    createSessionWithTools,
    createSessionWithTemplate,
    createSessionWithNarrow,
    createSessionOnSandboxOf,
    createSessionExpecting,
    createSessionBringing,
    sessionSandboxOrigin,
    rereadAgentFiles,
    updateSessionSecurity,
    spawnSession,
    sessionOwner,
    postMessage,
    cancelAttachedCalls,
    pauseSession,
    sendMail,
    sendControlMail,
    listMail,
    dropMail,
    forkSession,
    forkSessionWithParams,
    forkSessionBringing,
    continueSession,
    decideBudget,
    settleBudget,
    setSessionParams,
    sessionLlmKey,
    resume,
    resumeExpecting,
    completeCall,
    cancelRun,
    serverMailRouter,
    serverSpawnSession,
    serverRunSubagent,
    wakeOnMail,
    reportRunStopped,
    serverWatchSession,
    serverUnwatchSession,
    getSession,
    renameSession,
    listSessions,
    listAgents,
    modelAddressesFor,
    getAgent,
    awaitRun,
    recoverOnStartup,

    -- * Several processes on one database
    heartbeat,
    takeOverExpired,

    -- * Session sandboxes (@todos/session-sandbox.md@)
    sessionSandboxStatus,
    stopSessionSandbox,
    snapshotSessionSandbox,
    sandboxRecoveryPlan,
    recoverSessionSandbox,
    sandboxIdleTick,
    knownCallCount,
    dropExcess,
    listSandboxFiles,
    readSandboxFileOf,

    -- * Tool lists ("System.Agents.Host.ToolList")
    SessionToolSetup (..),
    sessionToolSetup,

    -- * Deletion
    DeleteMode (..),
    DeletionPlan (..),
    deleteSession,

    -- * Agent descriptors (G6)
    AgentDescriptor (..),
    ToolDescriptor (..),
    AgentParameter (..),
    LlmKeyRequest (..),

    -- * Events
    Event (..),
    EventBody (..),
    EventSeq (..),
    SubscribeScope (..),
    ReplayUnavailable (..),
    eventKind,
    subscribe,
    subscribeSTM,
    subscribeSession,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, asyncWithUnmask, cancel, poll, waitCatch, withAsync)
import Control.Concurrent.MVar (MVar, isEmptyMVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (Exception, SomeAsyncException, SomeException, bracket, displayException, finally, fromException, mask_, onException, throwIO, try)
import Control.Monad (filterM, forM, forM_, forever, join, unless, void, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import Control.Applicative ((<|>))
import Data.Dynamic (fromDynamic)
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.Traversable (for)
import Data.Unique (Unique, newUnique)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import Data.List (nub, sortOn)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.ByteString.Lazy as LByteString
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Prod.Tracer (contramap, runTracer)
import System.Timeout (timeout)

import System.Agents.AgentFactory (AgentDeps (..), AgentRole (..), budgetSessionKey, buildAgent)
import System.Agents.Budget.Run (BudgetRefused (..))
import qualified System.Agents.Budget.Run as Budget
import qualified System.Agents.Budget.RunLimits as RunLimits
import qualified System.Agents.Budget.Container as Container
import System.Agents.Budget.Session (SessionBudgets (..), accountView, getBudgetEnvFor, giveBudgetKey, hasBudgetKey, joinBudget, leaveBudget)
import System.Agents.Budget.Ledger (etaSeconds)
import qualified System.Agents.Budget.Delegation as Delegation
import System.Agents.Budget.Trace (BudgetTrace (..), budgetTraceEvent)
import System.Agents.Budget.Types (RefusalAction (..), refusalActionText)
import System.Agents.AgentTree (OSAgentNode (..), releaseAgentNode)
import qualified System.Agents.Tools.Bindings as Bindings
import qualified System.Agents.Tools.Helpers as Helpers
import System.Agents.Tools.Bindings.Types (Binding (..), BindingValue (..), ScopedBinding (..), WhenUnbound (..))
import qualified System.Agents.Base as Base
import System.Agents.AgentStore (StoredAgent (..))
import System.Agents.ExpectedAddress (AddressRefusal (..), Expected (..), addressRefusal, expectAddress, handedDown, noExpected)
import System.Agents.FailureCause (FailureCause, FailureCode (..), causeOfException, causeOfText, failureCause, failureCausePairs)
import System.Agents.AgentAddresses (AgentAddresses)
import System.Agents.Host
import System.Agents.ModelAddress (ModelAddress)
import System.Agents.Host.Coordination (Coordination (..), LeaseResult (..), SessionSignal (..))
import System.Agents.OS.Events (OSEmission (..))
import System.Agents.Protocol (
    AgentDescriptor (..),
    AgentParameter (..),
    ContinueParams (..),
    DeleteMode (..),
    DeletionPlan (..),
    Event (..),
    EventBody (..),
    EventSeq (..),
    LlmKeyRequest (..),
    NewMessage (..),
    RunMode (..),
    RunnerError (..),
    RunnerStats (..),
    SandboxTotals (..),
    SubscribeScope (..),
    ToolDescriptor (..),
    ToolSourceInfo (..),
    eventKind,
    nextEventSeq,
    runnerErrorCode,
    runnerErrorMessage,
 )
import qualified System.Agents.OS.Conversation.Types as OSConv
import System.Agents.OS.Core.Types (EntityId)
import System.Agents.OS.Core.World (World, getComponent)
import System.Agents.Session.Async (ContinuationStore (..))
import System.Agents.Session.Async.Engine (exceptionText, runsInThisProcess, shutdownAsyncEngine)
import System.Agents.Session.AgentConfig (matchGlob)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.ClientCalls (closeLostScripts, closeScripts, keepAnswered, scriptOver)
import System.Agents.Session.Continue
import System.Agents.Session.Narrow
import System.Agents.Session.OpenAI (RefusedWithImages (..))
import System.Agents.Session.Step (
    amendHeadTurnWithMail,
    calculateUserTurnByteUsage,
    mergeUserQueries,
    applyContinuationMail,
    applyControlMail,
    mailQuery,
    receiveMailAfterCalls,
    receiveMailForTurn,
    buildContext,
    cancelAttachedCall,
    refreshHeadPartialTurn,
    runningToolCallIds,
    runStepM,
 )
import System.Agents.Session.Wake (WakeOutcome (..), findSessionForToken, wakeSessionWith)
import System.Agents.Session.WatchStore (PersistedWatch (..), WatchStore (..))
import System.Agents.SessionBudget (BudgetAsk (..), SessionBudget (..))
import System.Agents.SessionStore (
    SessionMeta (..),
    SessionQuery (..),
    SessionSecurity (..),
    HelperCallInfo (..),
    StoredNarrow (..),
    smNarrow,
    storedNarrow,
    effectiveRelation,
    VersionConflict,
    allSessionsQuery,
    freshSessionMeta,
    noSecurity,
    sessionIdToConversationId,
 )
import System.Agents.Host.ToolSource (toolSource)
import System.Agents.ToolRegistration (ToolRegistration (..), mcp2LLMName, registerDeclaredTool)
import System.Agents.Tools.Base (Tool (..))
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.Tools.Secrets (SecretSource (..))
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.ScriptService (globalProcessRegistry, handleStatus, isFinal, sessionHandles, stopSessionProcesses)
import qualified System.Agents.SessionSandbox.Manager as Sandbox
import qualified System.Agents.SessionSandbox.Metering as Metering
import System.Agents.SessionSandbox.Backend (SandboxError (..), SandboxHosts (..), hostIdText, sandboxErrorText)
import System.Agents.SessionSandbox.Ownership (KeptSandboxes (..), keptCommands)
import System.Agents.SessionSandbox.Spec (HelperSandbox (..), SandboxMount (..), SandboxSpec (..), StartPolicy (..))
import System.Agents.SessionSandbox.Store (SandboxOrigin (..), SandboxRecord (..), SandboxState (..), SandboxStore (..), SnapshotReason (..), SnapshotRow (..), sandboxStateText)
import qualified System.Agents.SessionSandbox.Files as SandboxFiles
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.TypedKey (KeySlot (..), TypedKeySource (..), agentKeySlot, parseTypedKey)
import System.Agents.Tools.Params.Types (
    ParamName,
    ParamScope (..),
    ParameterDecl (..),
    ParamValue (..),
    Params,
    ProcessValue (..),
    TemplateParam (..),
 )

-------------------------------------------------------------------------------
-- Types
-------------------------------------------------------------------------------

{- | 'RunMode', 'NewMessage', 'RunnerError', 'DeleteMode', 'DeletionPlan',
'Event', 'EventBody', 'EventSeq' and 'SubscribeScope' now live in
"System.Agents.Protocol", the one module owning the wire types and their
JSON. Re-exported here unchanged so nothing outside this module (and
"System.Agents.Protocol" itself) needs to know that split.
-}

-- | Tunables for a 'SessionRunner', beyond the 'Host' it runs.
data RunnerConfig = RunnerConfig
    { rcEventRingSize :: Int
    -- ^ How many past events 'subscribe'\/'subscribeSTM' can replay from,
    -- per server (not per session). Default 4096.
    , rcLeaseTtl :: NominalDiffTime
    {- ^ How long a run lease lasts without being renewed, when several
    processes share the database ('hostCoordination'). The runner renews
    every third of it, so a process that dies loses its runs to another one
    within this time, plus a third. Default 30 seconds; at least one.
    -}
    }
    deriving (Show, Eq)

defaultRunnerConfig :: RunnerConfig
defaultRunnerConfig = RunnerConfig{rcEventRingSize = 4096, rcLeaseTtl = 30}

-- | A subscription's @after@ is older than every event still in the ring:
-- the caller missed some, and should fall back to a fresh snapshot.
data ReplayUnavailable = ReplayUnavailable
    deriving (Show, Eq)

type RunnerAgent = Agent (LlmTurnContent, Session)

data SessionRunner = SessionRunner
    { srHost :: Host
    , srLive :: TVar (Map SessionId LiveSession)
    , srEvents :: TChan Event
    -- ^ Broadcast; subscribers filter by scope, so eviction loses nothing.
    , srReaper :: Async ()
    , srWatches :: TVar (Map Text WatchHandle)
    -- ^ Active @watch-session@ registrations (@todos/session-mailbox.md@ §7), keyed by watch id.
    , srSeq :: TVar EventSeq
    -- ^ The last 'EventSeq' stamped; monotonically increasing.
    , srRing :: TVar (Seq Event)
    -- ^ Bounded history of recent events (oldest first), for replay.
    , srRingSize :: Int
    , srLeaseTtl :: NominalDiffTime
    -- ^ See 'rcLeaseTtl'.
    , srSignals :: TVar (Set.Set (SessionId, SessionSignal))
    -- ^ Signals from other processes, waiting for 'signalWorker'.
    , srRemoteRunning :: TVar (Set.Set SessionId)
    -- ^ Sessions last seen running on another process (see 'forwardStored').
    , srRemoteEvents :: TVar (Set.Set EventSeq)
    {- ^ The events still in the ring that report what another process did
    ('forwardStored'). A watch skips them: the process that runs the
    session forwards its own.
    -}
    , srBackground :: [Async ()]
    -- ^ The heartbeat and the signal worker; none without coordination.
    , srTasks :: TVar (Map Unique (Async ()))
    {- ^ Every run thread, and every report sent after a run, still going
    ('spawnTracked'). A run clears 'lsRun' before its last steps (the
    report to a detached helper's parent reads the database), so
    'shutdownSessionRunner' waits for these too: otherwise the host's
    database could close under them.
    -}
    , srStopListening :: IO ()
    , srKnownCalls :: TVar (Map SessionId (Set.Set StartedCall))
    {- ^ The calls shown as running that no other server runs: those that this
    runner started, and those lost with a server that died ('recoverSession').
    Not in the 'LiveSession', since it is still so after an eviction. Only kept
    with coordination, see 'callsMayRun' and 'noteKnownCalls'.
    -}
    , srPinned :: TVar (Map SessionId (Map Text OSAgentNode))
    {- ^ The version of its agent each session has that ran in this process, by
    the agent's slug ('pinNode'). Two for a moment while it goes on with
    another agent.
    -}
    , srReplaced :: TVar [OSAgentNode]
    -- ^ Trees taken out of service by 'rereadAgentFiles' that some session still has.
    , srReleased :: TVar [TVar [IO ()]]
    -- ^ The nodes of those released since, by their 'osNodeRelease'.
    }

{- | One start of a call. A call that is run again after a restart keeps its id
and gets another entity ('System.Agents.Session.Step.relaunchLostCalls'), so
this tells the start made here from a later one on another server.
-}
type StartedCall = (ToolCallId, Maybe EntityId)

-- | One active watch: who is watching, and the thread forwarding matches.
data WatchHandle = WatchHandle
    { whWatcher :: SessionId
    , whAsync :: Async ()
    }

-- | In-memory state of a session this process has touched.
data LiveSession = LiveSession
    { lsSessionId :: SessionId
    , lsLock :: MVar ()
    , lsRun :: TVar (Maybe (Async ()))
    , lsAgent :: TVar (Maybe RunnerAgent)
    , lsLatest :: TVar (Maybe (Session, SessionMeta))
    -- ^ The last version this process stored or loaded.
    , lsLastTouched :: TVar UTCTime
    , lsEvicted :: TVar Bool
    , lsParams :: TVar Params
    {- ^ Session-scope parameter values, secret and non-secret, kept in this
    process's memory. The non-secret ones are also persisted
    ('SessionMeta.smParams') and seeded back by 'hydrateParams' after a
    restart or an eviction; the secret ones are lost then, and a client
    must resupply them, or the next run that needs one fails with
    'MissingRequiredParams' (@todos/tool-partial-application.md@, Phase 4).
    -}
    , lsParamsHydrated :: TVar Bool
    -- ^ Whether 'hydrateParams' has run for this 'LiveSession'.
    , lsNarrowed :: TVar Bool
    {- ^ Whether 'lsAgent' is a narrowed helper (bindings or @with@ from a
    @prompt_agent_*@ call, 'serverRunSubagent'). The narrowing lives only in
    that agent, so an eviction, which would rebuild the agent from the
    session's slug alone, is refused while this is set.
    -}
    , lsNode :: TVar (Maybe OSAgentNode)
    {- ^ The root node 'lsAgent' was built from, so that a replaced or deleted
    stored agent's node is only released once no session uses it
    ('retireWhenUnused').
    -}
    , lsPendingContinue :: TVar (Map Text PendingContinue)
    {- ^ The part of each pending 'ContinueAs' request that cannot travel in
    its control mail (@todos/helper-call-modes.md@ §5.2): the call's
    narrowing, which holds a node and possibly secret values, and a client's
    parameter values. Keyed by the request's id; gone after a restart.
    -}
    , lsMessageParams :: TVar (Map MessageId (Map ParamName Aeson.Value))
    {- ^ The parameter values given with a message that a run accepted as
    mail, for the run the message starts if this one does not read it
    ('wakeOnMail'). Here and not with the mail, since a value may be secret;
    gone after a restart or an eviction.
    -}
    , lsAwaited :: TVar Bool
    {- ^ A helper's run whose answer its caller waits for ('waitForChild'):
    the run that an unread message starts comes after the caller has it.
    -}
    , lsCompactFloor :: TVar Int
    {- ^ After a compaction that failed: the size the session must reach
    before the runner tries again (§6).
    -}
    , lsLlmKeys :: TVar (Map KeySlot OpenAI.ApiKey)
    {- ^ The LLM keys typed for this session (an agent's @apiKeyParam@,
    "System.Agents.TypedKey"), apart from 'lsParams' on purpose: parameters
    reach tools, helpers and the store, and a key may reach none of them.
    Only 'findLlmKey' reads this. Gone with this 'LiveSession': after a
    restart or an eviction the person types the key again.
    -}
    }

-- | What a pending 'ContinueAs' request keeps in memory.
data PendingContinue = PendingContinue
    { pcNarrowing :: SubagentNarrowing
    , pcOverlay :: Params
    }

-- | A versioned write lost to a writer outside this runner.
newtype ConcurrentModification = ConcurrentModification VersionConflict
    deriving (Show)

instance Exception ConcurrentModification

-------------------------------------------------------------------------------
-- Lifecycle
-------------------------------------------------------------------------------

newSessionRunner :: Host -> IO SessionRunner
newSessionRunner = newSessionRunnerWith defaultRunnerConfig

-- | Like 'newSessionRunner', with the event ring size configurable.
newSessionRunnerWith :: RunnerConfig -> Host -> IO SessionRunner
newSessionRunnerWith config host = do
    live <- newTVarIO Map.empty
    events <- newBroadcastTChanIO
    watches <- newTVarIO Map.empty
    seqVar <- newTVarIO (EventSeq 0)
    ring <- newTVarIO Seq.empty
    let ttl = host.hostLiveSessionTtl
        ringSize = max 1 config.rcEventRingSize
        coordination = host.hostCoordination
        leaseTtl = max 1 config.rcLeaseTtl
    signals <- newTVarIO Set.empty
    remoteRunning <- newTVarIO Set.empty
    remoteEvents <- newTVarIO Set.empty
    tasks <- newTVarIO Map.empty
    knownCalls <- newTVarIO Map.empty
    self <- newEmptyTMVarIO
    reaper <- async $ do
        runner <- atomically $ readTMVar self
        forever $ do
            threadDelay (reaperInterval ttl)
            evictIdle runner
    background <-
        if not coordination.coEnabled
            then pure []
            else do
                beat <- async $ do
                    runner <- atomically $ readTMVar self
                    forever $ do
                        threadDelay (heartbeatInterval leaseTtl)
                        heartbeat runner
                worker <- async $ do
                    runner <- atomically $ readTMVar self
                    forever $ signalWorker runner
                pure [beat, worker]
    stopListening <-
        if coordination.coEnabled
            then coordination.coListen $ \sid signal -> atomically $ modifyTVar' signals (Set.insert (sid, signal))
            else pure (pure ())
    sandboxLoop <- case host.hostSandbox of
        Nothing -> pure []
        Just _ -> fmap pure $ async $ do
            runner <- atomically $ readTMVar self
            forever $ do
                threadDelay 2_000_000
                guarded runner (void (sandboxIdleTick runner))
    sweepLoop <- case host.hostSandbox of
        Nothing -> pure []
        Just mgr -> fmap pure $ async $ do
            runner <- atomically $ readTMVar self
            forever $ do
                threadDelay (round (Sandbox.orphanAge * 1_000_000))
                guarded runner $ do
                    swept <- Sandbox.sweepOrphans mgr
                    unless (null swept.swRemoved && null swept.swDropped) $
                        runTracer host.hostTracer (HostSandboxReconciled (Text.pack (show swept)))
    -- What the containers cost the sessions' budgets: sent when something asked
    -- for it, tried again each minute, and looked at now and then.
    meterLoops <- case host.hostSandbox of
        Nothing -> pure []
        Just mgr ->
            mapM
                (\act -> async $ atomically (readTMVar self) >>= \runner -> forever (guarded runner act))
                [ Metering.flushAsked mgr.smMetering
                , do
                    forM_ [1 :: Int .. 9] $ \_ -> threadDelay 60_000_000 >> Metering.sendAgain mgr.smMetering
                    threadDelay 60_000_000
                    Metering.tick mgr.smMetering
                ]
    scriptLoop <- async $ do
        runner <- atomically $ readTMVar self
        forever $ do
            threadDelay 1_000_000
            guarded runner (scriptTick runner)
    diskLoop <- case host.hostSandbox of
        Just mgr | isJust mgr.smConfig.scDiskMb -> pure <$> async (Sandbox.watchDisk mgr (forever (threadDelay maxBound)))
        _ -> pure []
    -- @todos/buckette-integration.md@ §9 (slice 13): the budget's traces of
    -- this runner's sessions are their budget.* events too.
    unsink <- Budget.registerBudgetSink $ \t -> do
        mRunner <- atomically (tryReadTMVar self)
        for_ mRunner (`budgetEventOf` t)
    pinned <- newTVarIO Map.empty
    replacedTrees <- newTVarIO []
    releasedNodes <- newTVarIO []
    let runner = SessionRunner host live events reaper watches seqVar ring ringSize leaseTtl signals remoteRunning remoteEvents (scriptLoop : background <> sandboxLoop <> meterLoops <> sweepLoop <> diskLoop) tasks (stopListening >> unsink) knownCalls pinned replacedTrees releasedNodes
    atomically $ putTMVar self runner
    for_ host.hostSandbox $ \mgr -> do
        Sandbox.setKeptReporter mgr (runTracer host.hostTracer . keptTrace)
        Sandbox.setSandboxEmitter mgr $ \ev -> emit runner ev.sevSession (SandboxChanged ev.sevKind ev.sevFields)
    setStoredNodeRetirement host (retireWhenUnused runner)
    pure runner

{- | A budget trace about one of this runner's live sessions, as its
@budget.*@ event (§9). A refusal that stops a run is already its
@budget.refused@ event ('budgetStopRun'); other traces carry their own
name and fields.
-}
budgetEventOf :: SessionRunner -> BudgetTrace -> IO ()
budgetEventOf runner t = case Aeson.toJSON t of
    Aeson.Object o
        | not (isRunRefusal t)
        , Just (Aeson.String s) <- KeyMap.lookup "session" o
        , Just u <- UUID.fromText s -> do
            let sid = SessionId u
            alive <- lookupLive runner sid
            for_ alive $ \_ ->
                emit runner sid $
                    BudgetEvent
                        (fromMaybe (budgetTraceEvent t) (Text.stripPrefix "budget." (budgetTraceEvent t)))
                        (KeyMap.filterWithKey (\k _ -> k `notElem` ["event", "session"]) o)
    _ -> pure ()
  where
    isRunRefusal = \case
        BudgetRefusal{} -> True
        _ -> False

{- | Release a node an edit took out of service (its MCP servers stop) once no
live session runs an agent built from it. A session that has not been evicted
keeps its agent, so this waits for eviction, like the "keep the previous
version" rule of 'putStoredAgent'.
-}
retireWhenUnused :: SessionRunner -> OSAgentNode -> IO ()
retireWhenUnused runner node = void $ async $ do
    atomically $ do
        lives <- readTVar runner.srLive
        used <- traverse (readTVar . (.lsNode)) (Map.elems lives)
        when (any (maybe False (\n -> osNodeTools n == osNodeTools node)) used) retry
    releaseAgentNode node

{- | A script that waits for the client may end while no run of its session is
active: the client took too long (@MaxClientWaitSeconds@), or the call's own
time limit passed. Its pending call is then closed, and the session goes on
with the script's error, unless it is paused.
-}
scriptTick :: SessionRunner -> IO ()
scriptTick runner = do
    lives <- Map.elems <$> readTVarIO runner.srLive
    forM_ lives $ \live -> do
        over <- scriptsOver live
        when over $ guarded runner $ withLive runner live.lsSessionId $ \locked -> do
            still <- scriptsOver locked
            when still $ closeOver locked
  where
    scriptsOver :: LiveSession -> IO Bool
    scriptsOver live = do
        active <- readTVarIO live.lsRun
        mAgent <- readTVarIO live.lsAgent
        latest <- readTVarIO live.lsLatest
        case (active, mAgent >>= (.ctxWorld), latest) of
            (Nothing, Just world, Just (sess, _)) -> or <$> mapM (atomically . scriptOver world) (waitingScripts sess)
            _ -> pure False

    closeOver live = do
        mAgent <- readTVarIO live.lsAgent
        loaded <- loadLatest runner live
        for_ ((,) <$> mAgent <*> loaded) $ \(agent, (sess, meta)) -> do
            refreshed <- refreshHeadPartialTurn (buildContext agent sess (sessionIdToConversationId live.lsSessionId)) sess
            let waiting = meta.smStatus == StatusWaitingExternal
                status = if waiting then sessionStatusOf refreshed else meta.smStatus
            when (refreshed /= sess) $
                store runner live meta refreshed status meta.smStatusDetail >>= \case
                    Right meta' | waiting && status == StatusReady -> do
                        mNode <- sessionNodeFor runner live meta'
                        for_ mNode $ \node ->
                            prepareParams runner live node Map.empty >>= mapM_ (\overlay -> startRunUnasked runner live overlay refreshed meta')
                    _ -> pure ()

-- | The entities of the head turn's scripts that wait for the client, as stored.
waitingScripts :: Session -> [EntityId]
waitingScripts sess =
    [eid | PartialUserTurn partial _ <- take 1 sess.turns, tc <- partial.pTrackedToolCalls, isJust (pendingScriptCall tc), Just eid <- [tc.tcEntityId]]

{- | Answers stored with the session stop the clocks of the scripts that wait
for them ('keepAnswered').
-}
keepScripts :: LiveSession -> Session -> IO ()
keepScripts live sess = do
    mAgent <- readTVarIO live.lsAgent
    for_ (mAgent >>= (.ctxWorld)) $ \world -> atomically (keepAnswered world sess)

-- | How often idle sessions are looked for: half the idle time, within bounds.
reaperInterval :: NominalDiffTime -> Int
reaperInterval ttl = max 50_000 (min 60_000_000 (round (realToFrac ttl * 500_000 :: Double)))

{- | Cancel active runs (storing their sessions), and stop every engine.

A run whose stored session holds background calls to run again after a
restart (see 'rerunnableCalls') is stopped without storing anything
instead: the session stays stored as running, exactly as a process that
died would leave it, so the next process's 'recoverOnStartup' picks it up
and starts those calls again. Cancelling such a run would report the calls
of its current turn as cancelled, and leave the session waiting for a
client to resume it.
-}
shutdownSessionRunner :: SessionRunner -> IO ()
shutdownSessionRunner runner = do
    cancel runner.srReaper
    runner.srStopListening
    mapM_ cancel runner.srBackground
    watches <- Map.elems <$> readTVarIO runner.srWatches
    forM_ watches $ \wh -> cancel wh.whAsync
    lives <- Map.elems <$> readTVarIO runner.srLive
    forM_ lives $ \live -> do
        active <- readTVarIO live.lsRun
        for_ active $ \handle -> do
            reruns <- maybe False (not . null . rerunnableCalls . fst) <$> readTVarIO live.lsLatest
            if reruns
                then leaveRunning live handle
                else -- Unreported: a report to the parent of a detached helper
                -- would start a run on it while the runner shuts down.
                    void $ cancelRunWith False runner live.lsSessionId
        mAgent <- readTVarIO live.lsAgent
        forM_ (mAgent >>= (.ctxAsyncEngine)) shutdownAsyncEngine
    -- A run that stopped by itself before the shutdown may still be in its
    -- last steps, outside 'lsRun' (see 'srTasks'): stop what is left and
    -- wait for it, so nothing uses the stores once this returns.
    cancelTracked runner
    -- @todos/session-sandbox.md@ §5: each running instance is treated as
    -- idle, within a bound; what is left is found again at the next start.
    -- One that another server uses is that server's to stop. This server's
    -- own notes go first: of two that shut down together, one stops it.
    for_ runner.srHost.hostSandbox $ \mgr -> do
        when runner.srHost.hostCoordination.coEnabled $
            guarded runner (Sandbox.endUses mgr runner.srHost.hostCoordination.coInstance)
        Sandbox.shutdownSandboxes mgr (\owner _ -> sandboxUsedElsewhere runner mgr owner) 30
        -- before the keys of the sessions' budgets go
        Metering.flushSeconds mgr.smMetering 10
  where
    -- Not under the lock while cancelling: the run takes it to store its steps.
    leaveRunning :: LiveSession -> Async () -> IO ()
    leaveRunning live handle = do
        cancel handle
        withMVar live.lsLock $ \_ -> do
            mAgent <- readTVarIO live.lsAgent
            forM_ (mAgent >>= (.ctxAsyncEngine)) shutdownAsyncEngine
            atomically $ do
                writeTVar live.lsAgent (fmap (\a -> a{ctxAsyncEngine = Nothing}) mAgent)
                writeTVar live.lsRun Nothing
            releaseRun runner live.lsSessionId

{- | Start a thread that 'shutdownSessionRunner' waits for (see 'srTasks').
The thread removes itself from 'srTasks' when it ends; it waits until it is
listed first, so a thread that ends at once leaves nothing behind.
-}
spawnTracked :: SessionRunner -> IO () -> IO (Async ())
spawnTracked runner action = do
    key <- newUnique
    let unlist = atomically $ do
            tasks <- readTVar runner.srTasks
            unless (Map.member key tasks) retry
            writeTVar runner.srTasks (Map.delete key tasks)
    mask_ $ do
        handle <- asyncWithUnmask $ \unmask -> unmask action `finally` unlist
        atomically $ modifyTVar' runner.srTasks (Map.insert key handle)
        pure handle

{- | Cancel every thread in 'srTasks', and wait for each, until none is left
(a thread cancelled while it starts another leaves that one listed).
-}
cancelTracked :: SessionRunner -> IO ()
cancelTracked runner = do
    tasks <- readTVarIO runner.srTasks
    unless (Map.null tasks) $ do
        mapM_ cancel (Map.elems tasks)
        atomically $ modifyTVar' runner.srTasks (`Map.difference` tasks)
        cancelTracked runner

withSessionRunner :: Host -> (SessionRunner -> IO a) -> IO a
withSessionRunner host = bracket (newSessionRunner host) shutdownSessionRunner

runnerStats :: SessionRunner -> IO RunnerStats
runnerStats runner = do
    lives <- Map.elems <$> readTVarIO runner.srLive
    active <- filterM (fmap isJust . readTVarIO . (.lsRun)) lives
    sandboxes <- for runner.srHost.hostSandbox $ \mgr -> do
        -- @todos/session-sandbox.md@ §6.4: totals next to the limits in force
        recs <- mgr.smStore.sstList
        rows <- mgr.smStore.sstSnapshots
        let here = mgr.smHosts.shLocal
            cfg = mgr.smConfig
            mine = [s | s <- rows, s.snapHost == here]
        quotaUsed <- traverse (const (Sandbox.totalQuotaBytes mgr)) cfg.scDiskQuotaMb
        pure
            SandboxTotals
                { sbtHost = hostIdText here
                , sbtRunning = length [() | (_, r) <- recs, isNothing r.recSharedFrom, r.recState == SbRunning, r.recHost == here]
                , sbtMaxRunning = cfg.scMaxRunning
                , sbtSnapshots = length mine
                , sbtSnapshotBytes = sum [fromMaybe 0 s.snapSizeBytes | s <- mine]
                , sbtDiskQuotaMb = cfg.scDiskQuotaMb
                , sbtDiskQuotaUsedBytes = quotaUsed
                , sbtDiskMb = cfg.scDiskMb
                , sbtKeep = cfg.scKeep
                , sbtSnapshotMaxAgeSeconds = cfg.scSnapshotMaxAge
                , sbtIdleSeconds = cfg.scIdleSeconds
                }
    pure $ RunnerStats (length lives) (length active) sandboxes

-------------------------------------------------------------------------------
-- Live sessions
-------------------------------------------------------------------------------

getLive :: SessionRunner -> SessionId -> IO LiveSession
getLive runner sid = do
    now <- getCurrentTime
    fresh <- newLive now
    atomically $ do
        lives <- readTVar runner.srLive
        case Map.lookup sid lives of
            Just live -> pure live
            Nothing -> do
                writeTVar runner.srLive (Map.insert sid fresh lives)
                pure fresh
  where
    newLive now =
        LiveSession sid
            <$> newMVar ()
            <*> newTVarIO Nothing
            <*> newTVarIO Nothing
            <*> newTVarIO Nothing
            <*> newTVarIO now
            <*> newTVarIO False
            <*> newTVarIO Map.empty
            <*> newTVarIO False
            <*> newTVarIO False
            <*> newTVarIO Nothing
            <*> newTVarIO Map.empty
            <*> newTVarIO Map.empty
            <*> newTVarIO False
            <*> newTVarIO 0
            <*> newTVarIO Map.empty

lookupLive :: SessionRunner -> SessionId -> IO (Maybe LiveSession)
lookupLive runner sid = Map.lookup sid <$> readTVarIO runner.srLive

{- | Run an action on a session under its lock. Retries if the session was
evicted while waiting for the lock, so the action never works on a detached
'LiveSession'.
-}
withLive :: SessionRunner -> SessionId -> (LiveSession -> IO a) -> IO a
withLive runner sid action = do
    live <- getLive runner sid
    result <- withMVar live.lsLock $ \_ -> do
        evicted <- readTVarIO live.lsEvicted
        if evicted
            then pure Nothing
            else do
                now <- getCurrentTime
                atomically $ writeTVar live.lsLastTouched now
                hydrateParams runner live
                Just <$> action live
    maybe (withLive runner sid action) pure result

{- | Once per 'LiveSession', under its lock: seed 'lsParams' with the
session's persisted, non-secret session-scope values, so they survive a
restart or an eviction as documented. Secret values are never persisted and
stay lost. Values already set in memory win (a fresh session has none).
-}
hydrateParams :: SessionRunner -> LiveSession -> IO ()
hydrateParams runner live = do
    hydrated <- readTVarIO live.lsParamsHydrated
    unless hydrated $ do
        stored <- fmap snd <$> runner.srHost.hostBackend.sbLoadMeta live.lsSessionId
        let persisted = maybe Map.empty (.smParams) stored
        -- Its use goes to its own budget from the start, with or without a key.
        for_ (stored >>= (.smBudget)) $ joinBudget runner.srHost.hostSessionBudgets (budgetKey live.lsSessionId)
        atomically $ do
            modifyTVar' live.lsParams (\m -> Map.union m (Map.map (\v -> ParamValue v False) persisted))
            writeTVar live.lsParamsHydrated True

-- | Forget a session's in-memory state (under its lock).
dropLive :: SessionRunner -> LiveSession -> IO ()
dropLive runner live = do
    mAgent <- readTVarIO live.lsAgent
    forM_ (mAgent >>= (.ctxAsyncEngine)) shutdownAsyncEngine
    atomically $ do
        writeTVar live.lsEvicted True
        writeTVar live.lsLlmKeys Map.empty
        modifyTVar' runner.srLive (Map.delete live.lsSessionId)
    leaveBudget (budgetKey live.lsSessionId)
    Container.forgetAgent (budgetKey live.lsSessionId)

{- | Evict sessions idle for longer than the host's TTL. One with a call that
may still run stays ('callsMayRun'): dropping it would cancel the call.
-}
evictIdle :: SessionRunner -> IO ()
evictIdle runner = do
    lives <- Map.elems <$> readTVarIO runner.srLive
    forM_ lives $ \live -> withMVar live.lsLock $ \_ -> do
        now <- getCurrentTime
        touched <- readTVarIO live.lsLastTouched
        active <- readTVarIO live.lsRun
        let idle = diffUTCTime now touched > runner.srHost.hostLiveSessionTtl
        evicted <- readTVarIO live.lsEvicted
        narrowed <- readTVarIO live.lsNarrowed
        -- asked last: it may read the database
        when (idle && not (isJust active) && not evicted && not narrowed) $ do
            running <- callsMayRun runner live
            unless running $ dropLive runner live

-------------------------------------------------------------------------------
-- Events and storage
-------------------------------------------------------------------------------

{- | Stamp and broadcast an event of one session: a fresh, strictly
increasing 'EventSeq', the owner looked up from that session's cached
'SessionMeta' (best effort; 'Nothing' if the session has no live, cached
meta -- e.g. a freshly deleted session, which 'emitOwned' covers instead),
appended to the ring and written to the broadcast channel in one
transaction (so a concurrent 'subscribeSTM' never sees a torn view: either
before this event, ring and channel both including it, or after).
-}
emit :: SessionRunner -> SessionId -> EventBody -> IO ()
emit runner sid body = do
    owner <- ownerOfLive runner sid
    emitOwned runner sid owner body

-- | Like 'emit', with the owner supplied by the caller rather than looked
-- up live (needed once a session's 'LiveSession' is already gone, e.g.
-- 'SessionDeleted').
emitOwned :: SessionRunner -> SessionId -> Maybe Text -> EventBody -> IO ()
emitOwned = emitFrom False

-- | Like 'emitOwned', for something another process did ('srRemoteEvents').
emitRemote :: SessionRunner -> SessionId -> Maybe Text -> EventBody -> IO ()
emitRemote = emitFrom True

emitFrom :: Bool -> SessionRunner -> SessionId -> Maybe Text -> EventBody -> IO ()
emitFrom remote runner sid owner body = do
    atomically $ do
        n <- nextEventSeq <$> readTVar runner.srSeq
        writeTVar runner.srSeq n
        let ev = Event n (Just sid) owner body
            EventSeq latest = n
            oldestKept = EventSeq (latest - fromIntegral runner.srRingSize)
        modifyTVar' runner.srRing (pushRing runner.srRingSize ev)
        when remote $ modifyTVar' runner.srRemoteEvents (Set.insert n . Set.filter (> oldestKept))
        writeTChan runner.srEvents ev
    case body of
        -- One per token: too many, and too revealing, for the logs.
        TextDelta{} -> pure ()
        SessionFailed reason cause -> runTracer runner.srHost.hostTracer $ HostSessionFailed sid reason (fromMaybe (causeOfText reason) cause)
        _ -> runTracer runner.srHost.hostTracer $ HostRunnerTrace (eventKind body) sid

-- | A session's owner, from this process's cached copy of its 'SessionMeta'
-- (never hits the backend); 'Nothing' if this process has no live copy.
ownerOfLive :: SessionRunner -> SessionId -> IO (Maybe Text)
ownerOfLive runner sid = do
    mLive <- lookupLive runner sid
    case mLive of
        Nothing -> pure Nothing
        Just live -> do
            cached <- readTVarIO live.lsLatest
            pure (cached >>= (smOwner . snd))

-- | Append to a bounded ring, dropping the oldest entries past 'cap'.
pushRing :: Int -> Event -> Seq Event -> Seq Event
pushRing cap ev s =
    let s' = s Seq.|> ev
     in if Seq.length s' > cap then Seq.drop (Seq.length s' - cap) s' else s'

{- | Next events of one session. Each call to 'subscribe' gets its own
stream, starting now (or, with @after@, replayed from the ring first); the
returned action blocks until the next matching event. 'Left
ReplayUnavailable' when @after@ names an event older than everything the
ring still holds: the caller should fall back to a fresh snapshot and
subscribe again with @after = Nothing@.
-}
subscribe :: SessionRunner -> SubscribeScope -> Maybe EventSeq -> IO (Either ReplayUnavailable (IO Event))
subscribe runner scope after = do
    result <- subscribeSTM runner scope after
    pure $ case result of
        Left e -> Left e
        Right next ->
            -- One transaction per event: after a 'readTChan', 'retry' would
            -- roll the read back and block on the same event forever.
            Right (let loop = atomically next >>= maybe loop pure in loop)

{- | Like 'subscribe', to combine with others (timers, shutdown flags) as a
transaction. Each run consumes one event, and yields 'Nothing' for one that
does not match 'scope'.

The ring snapshot and the broadcast channel's duplicate are taken in one
STM transaction: any event committed by 'emit' either lands in both (and
this call's replay list sees it) or in neither (and the live stream, taken
over from exactly this point, sees it) -- never a gap, never a duplicate.
-}
subscribeSTM :: SessionRunner -> SubscribeScope -> Maybe EventSeq -> IO (Either ReplayUnavailable (STM (Maybe Event)))
subscribeSTM runner scope after = atomically $ do
    ring <- readTVar runner.srRing
    chan <- dupTChan runner.srEvents
    current <- readTVar runner.srSeq
    case after of
        Nothing -> pure $ Right (liveOnly chan)
        Just n
            | n > current ->
                -- A client carrying an id from a previous server process
                -- (or a bogus one): nothing this server ever stamped is
                -- past 'current', so replaying "from" it would silently
                -- skip straight to live events instead of reporting the
                -- gap. Answer unavailable, same as an id too old for the
                -- ring, so the caller falls back to a fresh snapshot.
                pure (Left ReplayUnavailable)
            | replayAvailable ring n -> do
                replayBuf <- newTVar (filter (matchesScope scope) (toList (Seq.filter ((> n) . evSeq) ring)))
                pure $ Right (replayThenLive replayBuf chan)
            | otherwise -> pure (Left ReplayUnavailable)
  where
    liveOnly chan = do
        ev <- readTChan chan
        pure $ if matchesScope scope ev then Just ev else Nothing
    replayThenLive replayBuf chan = do
        buf <- readTVar replayBuf
        case buf of
            (ev : rest) -> writeTVar replayBuf rest >> pure (Just ev)
            [] -> liveOnly chan

-- | Whether @after@ is recent enough that nothing between it and the
-- ring's oldest kept event was evicted (an empty ring never lost anything).
replayAvailable :: Seq Event -> EventSeq -> Bool
replayAvailable ring n = case Seq.viewl ring of
    Seq.EmptyL -> True
    ev Seq.:< _ -> n >= EventSeq (let EventSeq k = evSeq ev in k - 1)

matchesScope :: SubscribeScope -> Event -> Bool
matchesScope (OneSession sid) ev = ev.evSession == Just sid
matchesScope (Owner o) ev = ev.evOwner == o
matchesScope AllSessions _ = True

-- | Like 'subscribe' for one session, never replaying: always available.
subscribeSession :: SessionRunner -> SessionId -> IO (IO Event)
subscribeSession runner sid =
    subscribe runner (OneSession sid) Nothing >>= \case
        Right next -> pure next
        Left ReplayUnavailable -> error "subscribeSession: unreachable, after = Nothing is always available"

{- | Store a new version of a session (call under its lock). A write that
keeps the status and has a detail keeps the cause ('smCause') as well; any
other clears it. 'storeStopped' sets one.
-}
store :: SessionRunner -> LiveSession -> SessionMeta -> Session -> SessionStatus -> Maybe Text -> IO (Either VersionConflict SessionMeta)
store runner live meta sess status detail = storeStopped runner live meta sess status detail cause
  where
    cause = if isJust detail && status == meta.smStatus then meta.smCause else Nothing

-- | 'store', with why the session's run failed or was paused.
storeStopped :: SessionRunner -> LiveSession -> SessionMeta -> Session -> SessionStatus -> Maybe Text -> Maybe FailureCause -> IO (Either VersionConflict SessionMeta)
storeStopped runner live meta sess status detail cause = do
    nonSecretParams <- nonSecretSessionParams live
    result <-
        runner.srHost.hostBackend.sbCompareAndStore
            meta{smStatus = status, smStatusDetail = detail, smCause = cause, smParams = nonSecretParams}
            sess
    for_ result $ \meta' -> do
        atomically $ writeTVar live.lsLatest (Just (sess, meta'))
        -- What the session has read no longer counts against its
        -- mailbox's bound ('mbMarkRead').
        mAgent <- readTVarIO live.lsAgent
        forM_ (mAgent >>= (.ctxMailbox)) $ \mb -> mb.mbMarkRead sess.mailCursor
        when runner.srHost.hostCoordination.coEnabled $ atomically $ noteKnownCalls runner (mAgent >>= (.ctxWorld)) sess
        emit runner live.lsSessionId $ SessionUpdated meta' (headTurn sess)
    pure result

-- | The session's session-scope parameters that may be persisted (never secret ones).
nonSecretSessionParams :: LiveSession -> IO (Map ParamName Aeson.Value)
nonSecretSessionParams live = do
    ps <- readTVarIO live.lsParams
    pure $ Map.map (.pvValue) (Map.filter (not . (.pvSecret)) ps)

-- | Like 'store', throwing 'ConcurrentModification' on a conflict.
storeOrThrow :: SessionRunner -> LiveSession -> SessionMeta -> Session -> SessionStatus -> IO SessionMeta
storeOrThrow runner live meta sess status =
    store runner live meta sess status Nothing >>= either (throwIO . ConcurrentModification) pure

headTurn :: Session -> Maybe Turn
headTurn sess = case sess.turns of
    (turn : _) -> Just turn
    [] -> Nothing

-- | The latest stored version of a session (call under its lock).
loadLatest :: SessionRunner -> LiveSession -> IO (Maybe (Session, SessionMeta))
loadLatest runner live = do
    loaded <- runner.srHost.hostBackend.sbLoadMeta live.lsSessionId
    for_ loaded $ atomically . writeTVar live.lsLatest . Just
    pure loaded

-------------------------------------------------------------------------------
-- Agents
-------------------------------------------------------------------------------

-- | The session's agent: the kept one, or a new one for the session's agent slug.
sessionAgent :: SessionRunner -> LiveSession -> SessionMeta -> IO (Either RunnerError RunnerAgent)
sessionAgent runner live meta =
    readTVarIO live.lsAgent >>= \case
        Just agent -> pure (Right agent)
        Nothing ->
            pinnedAgentNode >>= \case
                Left err -> pure (Left err)
                Right declared -> case meta.smHelperCall of
                    -- @todos/helper-call-modes.md@ §4.6: the secret part of
                    -- this helper's narrowing lived in the agent that is
                    -- gone. Fail closed, never wider.
                    Just call | call.hciSecretPart -> do
                        failNarrowingLost runner live
                        pure $ Left $ NarrowingLost meta.smSessionId
                    mCall -> do
                        owner <- rootOwner runner meta.smOwner meta.smParent
                        let narrowing = maybe noNarrowing persistedNarrowing mCall
                        node <- narrowedNode declared narrowing.snHere
                        built <- newAgent runner live owner meta.smTools meta.smRelation narrowing.snSession meta.smExpected node
                        let agent = if isNarrowed narrowing then applyNarrowing narrowing built else built
                        atomically $ writeTVar live.lsAgent (Just agent)
                        -- Mail stored since 'newAgent' read the mailbox, by a
                        -- sender that did not find the agent yet ('serverMailRouter').
                        syncMail live
                        pure $ Right agent
  where
    pinnedAgentNode =
        agentNodeFor runner meta >>= \case
            Left err -> pure (Left err)
            Right node -> do
                kept <- pinNode runner meta.smSessionId (fromMaybe "" meta.smAgent) node
                if kept then pure (Right node) else pinnedAgentNode

{- | Mark a helper session whose secret narrowing is gone as failed
(@narrowing_lost@), once, and tell its parent when it is a detached helper
(call under the session's lock).
-}
failNarrowingLost :: SessionRunner -> LiveSession -> IO ()
failNarrowingLost runner live =
    loadLatest runner live >>= \case
        Just (sess, meta)
            | not (meta.smStatus == StatusFailed && meta.smStatusDetail == Just narrowingLostDetail) -> do
                stored <- storeStopped runner live meta sess StatusFailed (Just narrowingLostDetail) (Just narrowingLostCause)
                for_ stored $ \_ -> do
                    runTracer runner.srHost.hostTracer $ HostNarrowingLost meta.smSessionId
                    emit runner live.lsSessionId $ SessionFailed narrowingLostDetail (Just narrowingLostCause)
                    -- Not under this session's lock: the report takes the parent's.
                    void $ spawnTracked runner $ reportRunStopped runner live.lsSessionId False
        _ -> pure ()

-- | The status detail of a helper session that lost its secret narrowing.
narrowingLostDetail :: Text
narrowingLostDetail = "narrowing_lost"

narrowingLostCause :: FailureCause
narrowingLostCause = failureCause NarrowingLostCause

-- | Whether a call narrows its helper at all.
isNarrowed :: SubagentNarrowing -> Bool
isNarrowed narrowing = not (null narrowing.snHere && null narrowing.snRest && Map.null narrowing.snWith)

-- | The part of a call's narrowing that is stored with the session (§4.6).
helperCallInfo :: SubagentNarrowing -> HelperCallInfo
helperCallInfo narrowing =
    HelperCallInfo
        { hciHere = filter (not . sbSecret) narrowing.snHere
        , hciRest = filter (not . sbSecret) narrowing.snRest
        , hciWith = Map.map (.pvValue) (Map.filter (not . (.pvSecret)) narrowing.snWith)
        , hciSecretPart =
            any sbSecret (narrowing.snHere <> narrowing.snRest) || any (.pvSecret) (Map.elems narrowing.snWith)
        , hciReport = narrowing.snReport
        , hciSandbox = narrowing.snSandbox
        , hciNarrow = storedNarrow narrowing.snSession
        }

{- | A session's narrowing by its creator, from what is stored: 'Nothing'
when that cannot be read, and the session must not run.
-}
sessionNarrowOf :: SessionMeta -> Maybe SessionNarrow
sessionNarrowOf meta = case smNarrow meta of
    NoNarrow -> Just noSessionNarrow
    Narrowed n -> Just n
    NarrowUnreadable _ -> Nothing

-- | What an archive or a fork of a session is stored with: its narrowing, not its helper call.
narrowingOnly :: SessionMeta -> Maybe HelperCallInfo
narrowingOnly meta = case smNarrow meta of
    NoNarrow -> Nothing
    Narrowed n -> Just (helperCallInfo noNarrowing{snSession = n})
    NarrowUnreadable _ -> meta.smHelperCall

-- | The narrowing a stored 'HelperCallInfo' gives back: its non-secret part.
persistedNarrowing :: HelperCallInfo -> SubagentNarrowing
persistedNarrowing call =
    noNarrowing
        { snHere = call.hciHere
        , snRest = call.hciRest
        , snWith = Map.map (\v -> ParamValue v False) call.hciWith
        , snReport = call.hciReport
        , snSandbox = call.hciSandbox
        , snSession = case call.hciNarrow of
            Narrowed n -> n
            -- Read back as having a secret part, so 'sessionAgent' never gets here.
            NarrowUnreadable _ -> noSessionNarrow
            NoNarrow -> noSessionNarrow
        }

{- | The helper's node with the bindings addressed at it wrapping a copy of
its tools: the shared, loaded toolboxes are never mutated.
-}
narrowedNode :: OSAgentNode -> [ScopedBinding] -> IO OSAgentNode
narrowedNode declared [] = pure declared
narrowedNode declared here = do
    rawTools <- readTVarIO declared.osNodeTools
    let toolBindings = [Binding (sbTool sb) (sbArg sb) (Literal (sbValue sb)) Omit | sb <- here]
    wrapped <- newTVarIO (map (Bindings.applyBindings toolBindings) rawTools)
    pure declared{osNodeTools = wrapped}

-- | A call's @with@ values and deeper bindings, on the helper's built agent.
applyNarrowing :: SubagentNarrowing -> RunnerAgent -> RunnerAgent
applyNarrowing narrowing agent =
    agent
        { ctxParams = Map.union narrowing.snWith agent.ctxParams
        , ctxInheritedBindings = narrowing.snRest
        }

{- | The owner a session's agent is built for: the session's own, else the
owner of its root session (see 'sessionOwner'). Works before the session is
stored, from what its metadata will say.
-}
rootOwner :: SessionRunner -> Maybe Text -> Maybe SessionId -> IO (Maybe Text)
rootOwner _ (Just owner) _ = pure (Just owner)
rootOwner _ Nothing Nothing = pure Nothing
rootOwner runner Nothing (Just parent) = join <$> sessionOwner runner parent

{- | The toolbox name the tools a session declares for itself
('smTools') are registered under.
-}
sessionToolboxName :: Text
sessionToolboxName = "session"

{- | The names among a session's own declared tools that its agent's tools
already have, or that are declared more than once: what 'ToolNameClash'
refuses. Empty when the tools can be added.
-}
sessionToolClashes :: OSAgentNode -> [Base.DeclaredToolSpec] -> IO [Text]
sessionToolClashes _ [] = pure []
sessionToolClashes node tools = do
    regs <- readTVarIO node.osNodeTools
    let agentNames = Set.fromList [getToolName r.declareTool.toolDescriptionName | r <- regs]
        names = map (.declaredToolName) tools
        twice = [n | (n, i) <- zip names [0 :: Int ..], n `elem` take i names]
    pure $ nub ([n | n <- names, n `Set.member` agentNames] <> twice)

{- | The API keys an owner's agents call the LLM with: the owner's own when
the host has some for it ('hostOwnerApiKeys'), else the host's shared ones.
-}
ownerApiKeys :: Host -> Maybe Text -> AgentDeps -> AgentDeps
ownerApiKeys host owner deps =
    case owner >>= (`Map.lookup` host.hostOwnerApiKeys) of
        Just keys -> deps{adApiKeys = keys}
        Nothing -> deps

{- | A root agent for a session, always asynchronous: runs can pause and
resume. Its tool list re-reads 'LiveSession.lsParams' fresh on every turn
(via 'adLiveParams'), so an @whenUnbound: "expose"@ argument (§7) hides or
reappears as the session's own parameters are set, without ever rebuilding
the agent. So is the address the session expects ('adExpected'), which a
resume may change: what is given here is for a session not stored yet.
-}
newAgent :: SessionRunner -> LiveSession -> Maybe Text -> [Base.DeclaredToolSpec] -> Maybe SessionRelation -> SessionNarrow -> Expected -> OSAgentNode -> IO RunnerAgent
newAgent runner live owner sessionTools relation narrow expected node = do
    atomically $ writeTVar live.lsNode (Just node)
    let host = runner.srHost
        sid = live.lsSessionId
    parent <- (>>= (.smParent) . snd) <$> host.hostBackend.sbLoadMeta sid
    let deps0
            | host.hostStreamTokens = host.hostDeps{adOnTextDelta = Just (emit runner sid . TextDelta)}
            | otherwise = host.hostDeps
        deps =
            ownerApiKeys
                host
                owner
                deps0
                    { adLiveParams = readTVarIO live.lsParams
                    , adBudgetOwner = owner
                    , adHelperSession = isJust relation || isJust parent
                    , adRemovedTools = removedTools narrow
                    , adInstructions = instructionsFor (Base.slug node.osNodeConfig) (Base.sessionNarrowing node.osNodeConfig == Just True) narrow
                    , adExpected = maybe expected ((.smExpected) . snd) <$> readTVarIO live.lsLatest
                    , adTypedKey = sessionKeySource runner live <$> agentKeySlot node.osNodeConfig
                    , adSessionTools =
                        map (registerDeclaredTool sessionToolboxName) sessionTools
                            -- @todos/helper-call-modes.md@ §4.3: a detached
                            -- helper may always write to its parent.
                            <> [Helpers.messageParentTool | relation == Just RelationDetached]
                    }
    agent <- buildAgent (contramap HostAgentTrace host.hostTracer) deps RootAgent (sessionIdToConversationId sid) node
    -- Phase 3 (@todos/session-mailbox.md@): every server-run session has a
    -- durable mailbox, hydrated from 'hostMail', so 'postMessage' can always
    -- accept mail (G2) and R1/R2 fold it into the session's turns.
    mailbox <- newDurableMailbox host.hostMail sid
    readTVarIO live.lsLatest >>= mapM_ (\(sess, _) -> mailbox.mbMarkRead sess.mailCursor)
    let turnCount = maybe 0 (length . (.turns) . fst) <$> getSession runner sid
        sandboxed a = a{ctxSessionSandbox = (\mgr -> Sandbox.hookFor mgr turnCount sid) <$> host.hostSandbox}
        -- A script that waits for the client lives in this process; with other
        -- servers on the database, the answer may come to one of them.
        clientCalls a =
            a
                { ctxClientCalls =
                    if host.hostCoordination.coEnabled
                        then Left "it runs outside the agent, and a script cannot wait for it while the server keeps its sessions in Postgres. Call the tool yourself instead of from a script."
                        else Right ()
                }
    pure $
        (sandboxed . clientCalls) $
        withEmit (emit runner sid . toEventBody) $
            withWatchSession (serverWatchSession runner sid) (serverUnwatchSession runner) $
                withSpawnSession (serverSpawnSession runner node sid) $
                    withRunSubagent (serverRunSubagent runner node) $
                      withContinueAs (serverContinueAs runner live) $
                        withMailRouter (serverMailRouter runner) $
                            withMailbox mailbox $
                                withExecutionMode Asynchronous agent{ctxHeldKeys = handedDown node.osNodeConfig expected}

{- | Turn a Phase 2c 'OSEmission' (subcall lifecycle, tool-call activity)
into the matching 'EventBody', for 'newAgent''s 'ctxEmit' hook. See
'OSEmission' for why this conversion lives here rather than in
"System.Agents.OS.Events" or "System.Agents.Protocol" directly: it is the
one module that already depends on both.
-}
toEventBody :: OSEmission -> EventBody
toEventBody = \case
    EmitSubcallStarted parent child slug depth -> SubcallStarted parent child slug depth
    EmitSubcallCompleted child result -> SubcallCompleted child result
    EmitSubcallFailed child msg -> SubcallFailed child msg
    EmitToolCallActivity activity -> ToolCallProgressed activity
    EmitError msg -> HookFailed msg

{- | The server's @spawn-session@ hook (§5), on the path of a detached
helper call (@todos/helper-call-modes.md@ §4.1): the helper is resolved in
the caller's own tree, then among the host's agents; it gets the header,
reports its run ends, and is narrowed by what the caller inherited.
-}
serverSpawnSession :: SessionRunner -> OSAgentNode -> SessionId -> Text -> SubagentNarrowing -> Text -> IO (Either Text SessionId)
serverSpawnSession runner rootNode sid slug narrowing text =
    fmap fst <$> serverRunSubagent runner rootNode sid slug narrowing{snMode = CallDetached} text

-- | Render a 'RunnerError' as text, for hooks that report to the LLM rather than the HTTP API.
runnerErrorText :: RunnerError -> Text
runnerErrorText = Text.pack . show

{- | The server's @prompt_agent_\<slug\>@-as-a-session hook (Phase 5,
@todos/os-as-standalone-server.md@ G10). 'rootNode' is the calling
session's own root agent (fixed at 'newAgent' time and forwarded unchanged
to nested sub-calls, the same as every other per-session hook); the target
helper is resolved against its whole declared tree, at any depth, by slug.
'parentSid' is the *immediate* caller's session (the root for a top-level
call, an already-real child session for a nested one), so lineage
('smParent') is correct at every depth.

Reports the same failures an in-tool call would: an unknown helper, or the
child's own run failing. The helper is the node the calling tool passed in
'snNode' (so a helper wired into the tool but not declared under the root
also runs as a session), else the one found by slug in the root's tree.

A call's narrowing is applied the way the in-tool path applies it: bindings
addressed at the helper wrap a copy of its tools, @with@ values join its
parameters, and deeper bindings become its 'ctxInheritedBindings'. That
agent is pinned to the session ('lsNarrowed'): it is never evicted, since a
rebuild from the slug would drop the narrowing. After a process restart the
narrowing is gone (only non-secret values could be persisted, and bindings
may be secret), so a narrowed child resumed later runs un-narrowed.
-}
serverRunSubagent :: SessionRunner -> OSAgentNode -> SessionId -> Text -> SubagentNarrowing -> Text -> IO (Either Text (SessionId, IO (Either Text Text)))
serverRunSubagent runner rootNode parentSid slug asked prompt = do
    -- A detached helper may also be one of the host's own agents (what
    -- @spawn-session@ always resolved against).
    fromRegistry <- if detached then lookupAgent runner.srHost slug else pure Nothing
    case (asked.snNode >>= fromDynamic) <|> findHelperNode rootNode slug <|> fromRegistry of
        Nothing -> pure $ Left ("no such helper: " <> slug)
        Just declared -> do
            mParent <- runner.srHost.hostBackend.sbLoadMeta parentSid
            let mOwner = mParent >>= (.smOwner) . snd
                -- What the calling session goes without, its helper does too:
                -- what the call says (its caller may run in-tool), and what
                -- is stored with the session.
                inherited = maybe (Just noSessionNarrow) (sessionNarrowOf . snd) mParent
                narrowing = asked{snSession = onlyRemovals (asked.snSession <> fromMaybe noSessionNarrow inherited)}
                parentAgent = mParent >>= (.smAgent) . snd
                narrowed = isNarrowed narrowing
                call = helperCallInfo narrowing
                -- The same for the addresses its caller's keys may go to.
                expected = Expected Nothing (nub (asked.snHeld <> maybe [] (handedDown rootNode.osNodeConfig . (.smExpected) . snd) mParent))
            refused <- if isNothing inherited then pure (Just (runnerErrorText (NarrowingLost parentSid))) else if ("io_prompt_agent_" <> slug) `elem` narrowing.snSession.narrowWithoutTools then pure (Just ("no such helper: " <> slug)) else if detached then detachedLimitReached runner parentSid (snd <$> mParent) else pure Nothing
            case refused <|> either (Just . runnerErrorMessage) (const Nothing) (atExpected expected declared) of
                Just err -> pure (Left err)
                Nothing -> do
                    -- Bindings addressed at the helper wrap its tools for this
                    -- session only.
                    node <- narrowedNode declared narrowing.snHere
                    sid <- newSessionId
                    -- The un-narrowed helper: what it is narrowed by is stored.
                    _ <- pinNode runner sid slug declared
                    -- @todos/buckette-integration.md@ §7: the share the call
                    -- took is the child's, before the child runs.
                    -- A budget the caller's session brought is the child's too.
                    let brought = mParent >>= (.smBudget) . snd
                    for_ brought $ joinBudget runner.srHost.hostSessionBudgets (budgetKey sid)
                    Delegation.claimToken narrowing.snBudget (budgetKey sid)
                    counted <- getBudgetEnvFor (budgetKey sid) >>= maybe (pure Nothing) (\env -> fmap (.shReport) <$> Budget.lookupShare env (budgetKey sid))
                    live <- getLive runner sid
                    let awaited = atomically . writeTVar live.lsAwaited
                    unless detached $ awaited True
                    let text
                            | detached = Helpers.detachedHelperHeader sid parentSid parentAgent <> prompt
                            | otherwise = prompt
                        origin =
                            SessionOrigin
                                { soRelation = Just (if detached then RelationDetached else RelationCall)
                                , soHelperCall = if detached || narrowed || isJust narrowing.snSandbox || not (isNoNarrow narrowing.snSession) then Just call else Nothing
                                , soAdjust = if narrowed then Just (applyNarrowing narrowing) else Nothing
                                , soTemplateParams = Map.empty
                                , soSandboxFrom = Nothing
                                , soExpected = expected
                                , soBudget = (\b -> b{sbReport = counted}) <$> brought
                                }
                    result <-
                        createSessionForNodeAt
                            runner
                            sid
                            (Just parentSid)
                            mOwner
                            slug
                            node
                            origin
                            noSecurity
                            []
                            (Just (NewMessage text [] False))
                            (Just UntilBlocked)
                            Map.empty
                    -- A message somebody wrote to the helper while it gave its
                    -- answer is read once the caller has that answer.
                    let answered = do
                            awaited False
                            void $ spawnTracked runner $ wakeOnMail runner [UserMessages 0] sid
                    case result of
                        -- the model cannot resume a helper whose run did not start: it calls it again
                        Left err -> awaited False >> unpinExcept runner sid Nothing >> leaveUnlessThere err sid >> pure (Left (runnerErrorText (case err of CreatedNotRunning _ why -> why; _ -> err)))
                        Right meta -> pure $ Right (meta.smSessionId, (waitForChild runner meta.smSessionId `onException` awaited False) <* answered)
  where
    detached = asked.snMode == CallDetached
    leaveUnlessThere err sid = when (notCreated (Left err :: Either RunnerError ())) $ leaveBudget (budgetKey sid)

{- | 'Just' the refusal when a session already has as many live detached
helpers as its agent allows (@maxDetachedHelpers@, default 8;
@todos/helper-call-modes.md@ §4.6).
-}
detachedLimitReached :: SessionRunner -> SessionId -> Maybe SessionMeta -> IO (Maybe Text)
detachedLimitReached runner parentSid mParent = do
    mNode <- maybe (pure Nothing) (fmap (either (const Nothing) Just) . agentNodeFor runner) mParent
    let limit = fromMaybe Base.defaultMaxDetachedHelpers (mNode >>= Base.maxDetachedHelpers . osNodeConfig)
    existing <- runner.srHost.hostBackend.sbQuery allSessionsQuery{sqParent = Just parentSid, sqRelation = Just RelationDetached}
    pure $
        if length existing >= limit
            then
                Just $
                    "this session already has "
                        <> Text.pack (show (length existing))
                        <> " detached helper sessions, the most it may have ("
                        <> Text.pack (show limit)
                        <> "): reuse one (io_helpers {\"op\": \"list\"}), or have one deleted first"
            else Nothing

-- | Find a helper reachable from 'node''s own declared children, at any depth, by slug.
findHelperNode :: OSAgentNode -> Text -> Maybe OSAgentNode
findHelperNode node slug = go node.osNodeChildren
  where
    go :: [OSAgentNode] -> Maybe OSAgentNode
    go [] = Nothing
    go (c : cs)
        | Base.slug c.osNodeConfig == slug = Just c
        | otherwise = case go c.osNodeChildren of
            Just found -> Just found
            Nothing -> go cs

{- | Wait for a sub-agent's own child session to stop running, and report
its final answer the same way an in-tool call would: the last 'LlmTurn''s
text, or an error if the run ended 'StatusFailed'. Cancels the child (the
same 'cancelRun' a client could call on it directly) if this wait is itself
interrupted -- the parent tool call's own timeout\/cancellation.
-}
waitForChild :: SessionRunner -> SessionId -> IO (Either Text Text)
waitForChild runner sid = go `onException` void (cancelRun runner sid)
  where
    go = do
        result <- awaitRun runner sid 5
        case result of
            Left err -> pure $ Left (runnerErrorText err)
            Right (meta, active)
                | active -> go
                | meta.smStatus == StatusFailed -> pure $ Left (fromMaybe "sub-agent failed" meta.smStatusDetail)
                -- @todos/buckette-integration.md@ §7.1: stopped by its share
                -- (or its own budget), it answers with what it produced.
                | meta.smStatus == StatusPaused
                , Just detail <- meta.smStatusDetail
                , "budget_" `Text.isPrefixOf` detail ->
                    Right . (\produced -> "sub-agent stopped: " <> detail <> (if Text.null (Text.strip produced) then "" else "\n\n" <> produced)) <$> finalText runner sid
                | otherwise -> Right <$> finalText runner sid

-- | The text of a session's most recent 'LlmTurn', or empty if it has none yet.
finalText :: SessionRunner -> SessionId -> IO Text
finalText runner sid = do
    mSess <- getSession runner sid
    pure $ case mSess of
        Just (sess, _) -> case sess.turns of
            (LlmTurn llm _ : _) -> fromMaybe "" llm.llmResponse.responseText
            _ -> ""
        Nothing -> ""

{- | The server's 'MailRouter' (@todos/session-mailbox.md@, Phase 4, §5,
D12). Every session on the server is durable, so unlike the TUI or @run@
there is nothing to register: any session id can be looked up on demand by
loading its 'SessionMeta' and opening its durable mailbox, per the spec's
own routing table ("durable mail; unknown-but-stored sessions are loaded
on demand").
-}
serverMailRouter :: SessionRunner -> MailRouter
serverMailRouter runner =
    MailRouter
        { mrRegister = \_sid _info _mb -> pure (pure ())
        , mrLookup = \sid -> do
            mLive <- lookupLiveMailbox sid
            fmap (fmap (wakingMailbox sid)) <$> case mLive of
                Just found -> pure (Just found)
                Nothing ->
                    sbLoadMeta runner.srHost.hostBackend sid >>= \case
                        Nothing -> pure Nothing
                        -- An archive takes no mail (§5.4 of
                        -- @todos/helper-call-modes.md@).
                        Just (_sess, meta) | meta.smRelation == Just RelationArchive -> pure Nothing
                        Just (sess, meta) -> do
                            mb <- newDurableMailbox runner.srHost.hostMail sid
                            mb.mbMarkRead sess.mailCursor
                            info <- mailboxInfoFor meta
                            pure $ Just (info, reachingLive sid mb)
        , mrList = do
            metas <- sbQuery runner.srHost.hostBackend allSessionsQuery
            mapM (\meta -> (,) meta.smSessionId <$> mailboxInfoFor meta) metas
        , mrSummary = \sid ->
            fmap
                ( \(sess, meta) ->
                    SessionSummary
                        { ssumStatus = sessionStatusText meta.smStatus
                        , ssumTurnCount = length sess.turns
                        , ssumLastAnswer = lastAnswer sess
                        }
                )
                <$> getSession runner sid
        , mrStop = \sid ->
            cancelRun runner sid >>= \case
                Right meta -> pure $ Right (sessionStatusText meta.smStatus)
                Left (NoActiveRun _) ->
                    maybe (Left "unknown session") (Right . sessionStatusText . (.smStatus) . snd) <$> getSession runner sid
                Left err -> pure $ Left (runnerErrorMessage err)
        }
  where
    {- @todos/helper-call-modes.md@ §4.4: mail from another session, or a
    helper's report, accepted for a session with no run starts one when
    the recipient's @wakeOn@ says so ('wakeOnMail'). The envelope is
    accepted and durable first.
    -}
    wakingMailbox :: SessionId -> Mailbox -> Mailbox
    wakingMailbox sid mb =
        mb
            { mbSend = \outgoing -> do
                sent <- mb.mbSend outgoing
                case sent of
                    Right receipt
                        | not receipt.rcptDuplicate
                        , isWakingMail outgoing.outFrom outgoing.outBody ->
                            wakeOnMail runner [AgentMail] sid
                    _ -> pure ()
                pure sent
            }

    {- | The store's mailbox of a session that was not live when it was looked
    up. The session may have become live since, with a mailbox read before this
    mail was stored: that one is told to read the store again. 'sessionAgent'
    does the other half, so one of the two sees the mail whatever the order.
    -}
    reachingLive :: SessionId -> Mailbox -> Mailbox
    reachingLive sid mb =
        mb
            { mbSend = \outgoing -> do
                sent <- mb.mbSend outgoing
                when (isRight sent) $ guarded runner $ lookupLive runner sid >>= mapM_ syncMail
                pure sent
            }

    {- | If this session already has a live agent in this process, its
    'ctxMailbox' is the one whose in-memory 'TVar' any active run actually
    reads. Opening a *second* 'newDurableMailbox' for the same session
    (what this function used to do unconditionally) hydrates its own,
    separate 'TVar' from the store, so mail sent through it would sit in
    the database until the session's next run re-hydrates -- invisible to
    the run reading mail right now. Fall back to a fresh durable mailbox
    only for a session with no live agent (idle, evicted, or on another
    process, where the store is the only shared state).
    -}
    lookupLiveMailbox :: SessionId -> IO (Maybe (MailboxInfo, Mailbox))
    lookupLiveMailbox sid = do
        mLive <- lookupLive runner sid
        case mLive of
            Nothing -> pure Nothing
            Just live -> do
                mAgent <- readTVarIO live.lsAgent
                mLatest <- readTVarIO live.lsLatest
                case (mAgent, mLatest) of
                    (Just agent, Just (_, meta)) -> case agent.ctxMailbox of
                        Just mb -> do
                            info <- mailboxInfoFor meta
                            pure $ Just (info, mb)
                        Nothing -> pure Nothing
                    _ -> pure Nothing

    mailboxInfoFor :: SessionMeta -> IO MailboxInfo
    mailboxInfoFor meta = do
        (scope, iscope) <- agentMailScopes meta
        pure
            MailboxInfo
                { miAgentSlug = meta.smAgent
                , miParent = meta.smParent
                , miStatus = sessionStatusText meta.smStatus
                , miMailScope = scope
                , miInterruptScope = iscope
                , miRelation = effectiveRelation meta
                }

    {- | A session's own @mailScope@\/@interruptScope@ (§5 Permissions),
    read from its agent's JSON config, defaulting to the spec's own
    'MailScopeSubtree'\/'MailScopeChildren' when unset or the agent is
    unknown.
    -}
    agentMailScopes :: SessionMeta -> IO (MailScope, MailScope)
    agentMailScopes meta = do
        -- The host's own agents first: no store read, and listing every
        -- session asks this once per session.
        registered <- maybe (pure Nothing) (lookupAgent runner.srHost) meta.smAgent
        mNode <- case registered of
            Just node -> pure (Just node)
            Nothing -> either (const Nothing) Just <$> agentNodeFor runner meta
        let mCfg = osNodeConfig <$> mNode
        pure
            ( fromMaybe MailScopeSubtree (mCfg >>= Base.mailScope)
            , fromMaybe MailScopeChildren (mCfg >>= Base.interruptScope)
            )

-------------------------------------------------------------------------------
-- Watches (todos/session-mailbox.md, Phase 6, §7)
-------------------------------------------------------------------------------

-- | Hard cap on concurrently active watches per watching session.
maxWatchesPerSession :: Int
maxWatchesPerSession = 32

-- | Default TTL for a watch that did not specify one.
defaultWatchTtlSeconds :: Int
defaultWatchTtlSeconds = 600

{- | The server's @watch-session@ hook (§7): scoped like mail (the watcher
must be the target or one of its descendants, mirroring @send-message@'s
own @mailScope: subtree@ default), capped per watcher, and forwarding
matching events as 'WatchedEvent' mail until its TTL elapses or
'serverUnwatchSession' is called. Persisted to 'hostWatches' first, so a
restart's 'recoverOnStartup' can bring it back (G11,
@todos/os-as-standalone-server.md@); a 'WatchRequest' holds no secret, so
unlike session parameters (D7) it needs no client resupply step.
-}
serverWatchSession :: SessionRunner -> SessionId -> WatchRequest -> IO (Either Text Text)
serverWatchSession runner watcherSid req = do
    mOwnInfo <- fmap fst <$> (serverMailRouter runner).mrLookup watcherSid
    let ownScope = maybe MailScopeSubtree miMailScope mOwnInfo
    withinSubtree <- isWithinScope runner ownScope watcherSid req.wrTarget
    if not withinSubtree
        then pure $ Left "not permitted to watch this session"
        else do
            activeForWatcher <- length . filter ((== watcherSid) . whWatcher) . Map.elems <$> readTVarIO runner.srWatches
            if activeForWatcher >= maxWatchesPerSession
                then pure $ Left "too many active watches for this session"
                else do
                    watchId <- Text.pack . show <$> newContinuationToken
                    deadline <- addUTCTime (fromIntegral (fromMaybe defaultWatchTtlSeconds req.wrTtlSeconds)) <$> getCurrentTime
                    runner.srHost.hostWatches.wsSave (PersistedWatch watchId watcherSid req deadline)
                    startWatch runner watchId watcherSid req deadline
                    pure $ Right watchId

{- | Subscribe and spawn the forwarding thread for one watch, and register it
in 'srWatches'. Shared by 'serverWatchSession' (a fresh registration, its row
already saved by the caller) and 'recoverWatches' (a row loaded back from
'hostWatches' after a restart): both just need a running 'WatchHandle' from
here on.
-}
startWatch :: SessionRunner -> Text -> SessionId -> WatchRequest -> UTCTime -> IO ()
startWatch runner watchId watcherSid req deadline = do
    next <- subscribeSession runner req.wrTarget
    handle <- async $ forwardLoop next deadline
    atomically $ modifyTVar' runner.srWatches (Map.insert watchId (WatchHandle watcherSid handle))
  where
    forwardLoop :: IO Event -> UTCTime -> IO ()
    forwardLoop next currentDeadline = do
        now <- getCurrentTime
        let remainingMicros = round (max 0 (diffUTCTime currentDeadline now)) * 1_000_000
        if remainingMicros <= 0
            then dropWatch runner watchId
            else do
                result <- timeout remainingMicros next
                case result of
                    Nothing -> dropWatch runner watchId
                    Just event -> do
                        -- With several processes on the database, the one
                        -- that runs the target forwards; a copy of its
                        -- events seen here would be forwarded twice.
                        remote <- Set.member event.evSeq <$> readTVarIO runner.srRemoteEvents
                        -- A failure is traced: the watch goes on with the next event.
                        when (eventMatches req event && not remote) $ guarded runner $ forwardEvent runner watcherSid req.wrTarget event
                        forwardLoop next currentDeadline

-- | Forget a watch, in memory and in 'hostWatches' (its TTL elapsed, or
-- its forwarding loop otherwise stopped by itself).
dropWatch :: SessionRunner -> Text -> IO ()
dropWatch runner watchId = do
    atomically $ modifyTVar' runner.srWatches (Map.delete watchId)
    runner.srHost.hostWatches.wsDelete watchId

forwardEvent :: SessionRunner -> SessionId -> SessionId -> Event -> IO ()
forwardEvent runner watcher target event = do
    mTarget <- (serverMailRouter runner).mrLookup watcher
    forM_ mTarget $ \(_, mb) ->
        void $
            mb.mbSend
                Outgoing
                    { outId = Nothing
                    , outStartsRun = False
                    , outFrom = FromSystem "watch-session"
                    , outPriority = Normal
                    , outHops = 0
                    , outBody = WatchedEvent target (eventKind event.evBody) (watchedEventPayload event.evBody)
                    }

-- | Stop a previously registered watch (§7).
serverUnwatchSession :: SessionRunner -> Text -> IO Bool
serverUnwatchSession runner watchId = do
    mHandle <- atomically $ do
        table <- readTVar runner.srWatches
        writeTVar runner.srWatches (Map.delete watchId table)
        pure (Map.lookup watchId table)
    runner.srHost.hostWatches.wsDelete watchId
    case mHandle of
        Nothing -> pure False
        Just wh -> cancel wh.whAsync >> pure True

{- | Re-register every watch a previous process left active (G11,
@todos/os-as-standalone-server.md@): loaded from 'hostWatches', one whose
deadline has already passed is simply dropped (as if its own forwarding
loop had timed it out), everything else gets a fresh subscription and
forwarding thread via 'startWatch'. Events raised while no process was
watching are not replayed -- like any other subscriber, a re-registered
watch only sees what happens from here on.
-}
recoverWatches :: SessionRunner -> IO [Text]
recoverWatches runner = do
    persisted <- runner.srHost.hostWatches.wsLoadAll :: IO [PersistedWatch]
    now <- getCurrentTime
    fmap concat $ forM persisted $ \pw ->
        if pw.pwDeadline <= now
            then runner.srHost.hostWatches.wsDelete pw.pwWatchId >> pure []
            else do
                startWatch runner pw.pwWatchId pw.pwWatcher pw.pwRequest pw.pwDeadline
                pure [pw.pwWatchId]

{- | Whether an 'Event' matches a watch request's @events@\/@tool@ filter.
'Nothing' for @wrEvents@ matches every kind; @wrTool@ only applies to the
two @tool.*@ events (per §7, other events always match it).
-}
eventMatches :: WatchRequest -> Event -> Bool
eventMatches req event = kindMatches && toolMatches
  where
    kindMatches = maybe True (eventKind event.evBody `elem`) req.wrEvents
    toolMatches = case (req.wrTool, event.evBody) of
        (Nothing, _) -> True
        (Just pat, ToolCallStarted _ toolName) -> matchGlob pat toolName
        (Just pat, ToolCallCompleted _ toolName _) -> matchGlob pat toolName
        (Just _, _) -> True

-- | A small JSON view of an 'EventBody', for 'WatchedEvent' mail.
watchedEventPayload :: EventBody -> Aeson.Value
watchedEventPayload event = case event of
    RunStarted mode -> Aeson.object ["mode" .= Text.pack (show mode)]
    SessionUpdated meta _turn -> Aeson.object ["session_id" .= meta.smSessionId, "status" .= sessionStatusText meta.smStatus]
    CallsDeferred calls -> Aeson.object ["deferred_count" .= length calls]
    RunStopped status -> Aeson.object ["status" .= sessionStatusText status]
    SessionFailed msg cause -> Aeson.object (["message" .= msg] <> failureCausePairs cause)
    TextDelta _ -> Aeson.object []
    ToolCallStarted callId toolName -> Aeson.object ["tool_call_id" .= callId, "tool" .= toolName]
    ToolCallCompleted callId toolName succeeded ->
        Aeson.object ["tool_call_id" .= callId, "tool" .= toolName, "succeeded" .= succeeded]
    SubcallStarted parent child slug depth ->
        Aeson.object ["parent_session_id" .= parent, "child_session_id" .= child, "agent" .= slug, "depth" .= depth]
    SubcallCompleted child result -> Aeson.object ["child_session_id" .= child, "result" .= result]
    SubcallFailed child msg -> Aeson.object ["child_session_id" .= child, "message" .= msg]
    ToolCallProgressed activity -> Aeson.toJSON activity
    SessionCreated meta -> Aeson.object ["session_id" .= meta.smSessionId]
    SessionDeleted sid -> Aeson.object ["session_id" .= sid]
    HookFailed msg -> Aeson.object ["message" .= msg]
    SessionContinued archive fromAgent toAgent reason ->
        Aeson.object ["archive" .= archive, "from_agent" .= fromAgent, "to_agent" .= toAgent, "reason" .= reason]
    CompactionSkipped msg -> Aeson.object ["message" .= msg]
    SandboxChanged _ fields -> Aeson.Object fields
    BudgetEvent _ fields -> Aeson.Object fields
    MailDropped to mid n from reason by ->
        Aeson.object ["to_session_id" .= to, "mail_id" .= mid, "mail_seq" .= n, "from" .= from, "reason" .= reason, "by" .= by]

{- | Whether 'targetSid' is reachable from 'ownSid' under the given
'MailScope', walking each session's recorded parent up from the target for
'MailScopeSubtree' (bounded depth so a corrupt or cyclic parent chain
cannot hang). Mirrors
"System.Agents.Tools.SystemToolbox.Mail"'s @isWithinScope@, which is not
reusable here without threading a 'MailRouter' value through -- both read
the same 'MailboxInfo.miParent' shape via 'mrLookup'.
-}
isWithinScope :: SessionRunner -> MailScope -> SessionId -> SessionId -> IO Bool
isWithinScope _runner MailScopeAll _ownSid _targetSid = pure True
isWithinScope _runner _scope ownSid targetSid
    | ownSid == targetSid = pure True
isWithinScope _runner MailScopeOwn _ownSid _targetSid = pure False
isWithinScope runner MailScopeChildren ownSid targetSid = do
    mTarget <- (serverMailRouter runner).mrLookup targetSid
    pure $ maybe False ((== Just ownSid) . miParent . fst) mTarget
isWithinScope runner MailScopeSubtree ownSid targetSid = go targetSid (32 :: Int)
  where
    router = serverMailRouter runner
    go _ 0 = pure False
    go sid depthLeft = do
        mInfo <- router.mrLookup sid
        case mInfo of
            Nothing -> pure False
            Just (info, _) -> case info.miParent of
                Nothing -> pure False
                Just parentSid
                    | parentSid == ownSid -> pure True
                    | otherwise -> go parentSid (depthLeft - 1)

-------------------------------------------------------------------------------
-- Session-level parameters (todos/tool-partial-application.md, Phase 4)
-------------------------------------------------------------------------------

-- | Overlay parameter values on top of an agent's process-level 'ctxParams'.
withParams :: Params -> RunnerAgent -> RunnerAgent
withParams overlay agent = agent{ctxParams = Map.union overlay agent.ctxParams}

{- | The node a live session's agent was built from, when it has one, else
the one its recorded slug resolves to ('agentNodeFor'). A helper wired into
its caller's tool without being declared below it is only known this way.
-}
sessionNodeFor :: SessionRunner -> LiveSession -> SessionMeta -> IO (Either RunnerError OSAgentNode)
sessionNodeFor runner live meta = do
    hasAgent <- isJust <$> readTVarIO live.lsAgent
    mNode <- readTVarIO live.lsNode
    case mNode of
        Just node | hasAgent -> pure (Right node)
        _ -> agentNodeFor runner meta

-- | The loaded node for a session's agent, by its recorded slug.
agentNodeFor :: SessionRunner -> SessionMeta -> IO (Either RunnerError OSAgentNode)
agentNodeFor runner meta = case meta.smAgent of
    Nothing -> pure $ Left $ UnknownAgent ""
    Just slug ->
        pinnedNode runner meta.smSessionId slug >>= \case
            Just node -> pure (Right node)
            Nothing -> resolve (16 :: Int) meta slug >>= maybe (Left <$> whyNot slug) (pure . Right)
  where
    -- The values the session has kept may break rules the server got since:
    -- that is worth saying, not that there is no such agent.
    whyNot :: Text -> IO RunnerError
    whyNot slug
        | isNothing runner.srHost.hostSessionValues = pure (UnknownAgent slug)
        | otherwise = do
            template <- lookupTemplateAgent runner.srHost slug
            leftOut <- whyLeftOut runner.srHost slug
            if isNothing template && isNothing leftOut
                then pure (UnknownAgent slug)
                else either id (const (UnknownAgent slug)) <$> rootNodeFor runner slug meta.smTemplateParams

    -- A session with a parent runs one of that parent's helpers, which the
    -- host's own registry may not know: look in the parent agent's tree
    -- first (as the call that created the session did), then among the
    -- host's agents.
    resolve :: Int -> SessionMeta -> Text -> IO (Maybe OSAgentNode)
    resolve depth m slug = do
        -- An archive stands where its live session stood (§5.4 of
        -- @todos/helper-call-modes.md@): its lineage is that session's.
        lineageParent <- case (m.smRelation, m.smParent) of
            (Just RelationArchive, Just liveSid) -> (>>= (.smParent) . snd) <$> backend.sbLoadMeta liveSid
            (_, parent) -> pure parent
        viaParent <- case lineageParent of
            Just parent | depth > 0 ->
                backend.sbLoadMeta parent >>= \case
                    Just (_, parentMeta) | Just parentSlug <- parentMeta.smAgent -> do
                        mParentNode <- resolve (depth - 1) parentMeta parentSlug
                        pure (mParentNode >>= \parentNode -> findHelperNode parentNode slug)
                    _ -> pure Nothing
            _ -> pure Nothing
        case viaParent of
            Just node -> pure (Just node)
            Nothing ->
                sessionRootNode runner m slug >>= \case
                    Just node -> pure (Just node)
                    Nothing | depth > 0 -> viaArchive depth m slug
                    Nothing -> pure Nothing

    -- A session a tail call continued runs a helper of the agent it had
    -- before, which neither its parent nor the host may know: look in the
    -- tree of the agent its archive records.
    viaArchive :: Int -> SessionMeta -> Text -> IO (Maybe OSAgentNode)
    viaArchive depth m slug =
        backend.sbLoadMeta m.smSessionId >>= \case
            Just (sess, _) | Just archiveId <- sess.continuedFrom ->
                backend.sbLoadMeta archiveId >>= \case
                    Just (_, archiveMeta) | Just archiveSlug <- archiveMeta.smAgent -> do
                        mNode <- resolve (depth - 1) archiveMeta archiveSlug
                        pure $ mNode >>= \node ->
                            if Base.slug node.osNodeConfig == slug then Just node else findHelperNode node slug
                    _ -> pure Nothing
            _ -> pure Nothing

    backend = runner.srHost.hostBackend

{- | The root agent a new session runs, by slug, with the values its
@.tramaj@ template needs when it is a 'TemplateAgent' (@template_params@).
Values for any other agent are refused, as are values a template does not
ask for, and a template without all of its values.
-}
rootNodeFor :: SessionRunner -> Text -> Map ParamName Aeson.Value -> IO (Either RunnerError OSAgentNode)
rootNodeFor = rootAgentWith instantiateTemplateAgent id

{- | What 'rootNodeFor' does, where a template agent and its values come to
something else than its node.
-}
rootAgentWith :: (TemplateAgent -> Map ParamName Aeson.Value -> IO (Either Text a)) -> (OSAgentNode -> a) -> SessionRunner -> Text -> Map ParamName Aeson.Value -> IO (Either RunnerError a)
rootAgentWith fromTemplate fromNode runner slug values = lookupTemplateAgent runner.srHost slug >>= \case
    Just ta -> case checkTemplateValues ta values of
        Left err -> pure (Left err)
        Right () -> either (Left . TemplateFailed) Right <$> fromTemplate ta values
    Nothing -> whyLeftOut runner.srHost slug >>= \case
      Just why -> maybe (Left (TemplateFailed why)) (Right . fromNode) <$> lookupAgent runner.srHost slug
      Nothing
        | not (Map.null values) -> pure $ Left $ UnknownTemplateParams (Map.keys values)
        | otherwise -> maybe (Left (UnknownAgent slug)) (Right . fromNode) <$> lookupAgent runner.srHost slug

{- | Where a session of this agent with these values would call its model, and
its helpers theirs, without one: the answer to what 'createSession' would
run, under the same checks of the values.
-}
modelAddressesFor :: SessionRunner -> Text -> Map ParamName Aeson.Value -> IO (Either RunnerError AgentAddresses)
modelAddressesFor runner slug values =
    checkClosedTemplateValues runner slug values >>= \case
        Left err -> pure (Left err)
        Right () -> rootAgentWith templateAgentAddresses nodeAddresses runner slug values

-- | Whether the values are exactly what a template agent asks for.
checkTemplateValues :: TemplateAgent -> Map ParamName Aeson.Value -> Either RunnerError ()
checkTemplateValues ta values
    | not (null unknown) = Left (UnknownTemplateParams unknown)
    | not (null missing) = Left (TemplateParamsRequired missing)
    | otherwise = Right ()
  where
    names = map (.tpName) ta.taParams
    unknown = [n | n <- Map.keys values, n `notElem` names]
    missing = [n | n <- names, not (Map.member n values)]

{- | A new session's values for a template's closed parameters (a @one-of@
annotation, 'tpClosed') must be among the proposed ones. Checked when a
session is created only: a session keeps the values it was created with
when the template's list changes later.
-}
checkClosedTemplateValues :: SessionRunner -> Text -> Map ParamName Aeson.Value -> IO (Either RunnerError ())
checkClosedTemplateValues runner slug values = (<$> lookupTemplateAgent runner.srHost slug) $ \case
    Nothing -> Right ()
    Just ta -> case [p | p <- ta.taParams, p.tpClosed, Just v <- [Map.lookup p.tpName values], v `notElem` p.tpProposed] of
        [] -> Right ()
        bad ->
            Left $
                TemplateFailed $
                    Text.intercalate
                        "; "
                        [ "the value of " <> p.tpName <> " must be one of: " <> Text.intercalate ", " (map shown p.tpProposed)
                        | p <- bad
                        ]
  where
    shown (Aeson.String t) = t
    shown v = TextEnc.decodeUtf8 (LByteString.toStrict (Aeson.encode v))

{- | The root agent of a stored session, by slug: a template agent with the
values pinned on the session ('smTemplateParams'), any other agent from the
host's registry.
-}
sessionRootNode :: SessionRunner -> SessionMeta -> Text -> IO (Maybe OSAgentNode)
sessionRootNode runner meta slug =
    pinnedNode runner meta.smSessionId slug >>= \case
        Just node -> pure (Just node)
        Nothing ->
            lookupTemplateAgent runner.srHost slug >>= \case
                Just _ -> either (const Nothing) Just <$> rootNodeFor runner slug meta.smTemplateParams
                Nothing -> lookupAgent runner.srHost slug

-------------------------------------------------------------------------------
-- Agent files read again while the runner runs
-------------------------------------------------------------------------------

-- | The version of an agent a session has, if it ran (or was made) in this process.
pinnedNode :: SessionRunner -> SessionId -> Text -> IO (Maybe OSAgentNode)
pinnedNode runner sid slug = (>>= Map.lookup slug) . Map.lookup sid <$> readTVarIO runner.srPinned

{- | Keep a session on the version of its agent it has now, for as long as
this process runs: an eviction drops its agent, and the agent's file may be
read again before the session's next run. Only for the agents of files and
their helpers; an edit of a stored agent reaches its sessions as they are
evicted, as before.

'False': the version was taken out of service meanwhile, and its MCP servers
may be stopped: look the agent up again.
-}
pinNode :: SessionRunner -> SessionId -> Text -> OSAgentNode -> IO Bool
pinNode runner sid slug node =
    atomically $ do
        roots <- hostFileRoots runner.srHost
        released <- readTVar runner.srReleased
        replaced <- readTVar runner.srReplaced
        if osNodeRelease node `elem` released
            then pure False
            else do
                when (any (node `isBelow`) (roots <> replaced)) $
                    modifyTVar' runner.srPinned (Map.insertWith Map.union sid (Map.singleton slug node))
                pure True

-- | Forget the versions a session had, but the one of this agent, if any.
unpinExcept :: SessionRunner -> SessionId -> Maybe Text -> IO ()
unpinExcept runner sid keep =
    atomically $ modifyTVar' runner.srPinned (Map.update (kept . Map.filterWithKey (\slug _ -> Just slug == keep)) sid)
  where
    kept m = if Map.null m then Nothing else Just m

-- | Whether a node is this tree's root or one of its helpers, also as a copy with other tools.
isBelow :: OSAgentNode -> OSAgentNode -> Bool
isBelow node root = osNodeRelease node == osNodeRelease root || any (isBelow node) root.osNodeChildren

{- | Read the agent files again ('reloadAgentFiles'), given the files there
are, or why they cannot be told. New sessions get what is there now. A
session that ran in this process keeps the version it has, also after an
eviction, until it is deleted or goes on with another agent; a replaced
version is released (its MCP servers stop) once no session has it.
-}
rereadAgentFiles :: SessionRunner -> Either Text [FilePath] -> IO (Maybe ReloadReport)
rereadAgentFiles runner = \case
    Left why -> do
        runTracer host.hostTracer (HostAgentsNotReloaded why)
        pure Nothing
    Right files -> do
        report <- reloadAgentFiles host (\gone -> modifyTVar' runner.srReplaced (gone <>)) files
        runTracer host.hostTracer (HostAgentsReloaded report)
        forM_ report.rrReplaced $ \root ->
            void $ async $ do
                atomically $ do
                    lives <- readTVar runner.srLive
                    live <- traverse (readTVar . (.lsNode)) (Map.elems lives)
                    pinned <- concatMap Map.elems . Map.elems <$> readTVar runner.srPinned
                    when (any (`isBelow` root) (catMaybes live <> pinned)) retry
                    modifyTVar' runner.srReplaced (filter (not . isBelow root))
                    modifyTVar' runner.srReleased (map osNodeRelease (treeNodes root) <>)
                releaseAgentNode root
        pure (Just report)
  where
    host = runner.srHost
    treeNodes :: OSAgentNode -> [OSAgentNode]
    treeNodes n = n : concatMap treeNodes n.osNodeChildren

-- | The parameters an agent declares.
nodeParameterDecls :: OSAgentNode -> [ParameterDecl]
nodeParameterDecls node = fromMaybe [] (Base.parameters (osNodeConfig node))

{- | Validate caller-supplied parameter values against an agent's
declarations, splitting them by scope. A @null@ value removes a session-scope
value rather than setting one.
-}
resolveSuppliedParams ::
    Set.Set ParamName ->
    [ParameterDecl] ->
    Map ParamName Aeson.Value ->
    Either RunnerError (Map ParamName ParamValue, Map ParamName ParamValue, [ParamName])
resolveSuppliedParams forbidden decls supplied
    | not (null unknown) = Left $ UnknownParams unknown
    | not (null forbiddenNames) = Left $ ForbiddenParams forbiddenNames
    | not (null invalid) = Left $ InvalidParams invalid
    | otherwise = Right (sessionPs, messagePs, removals)
  where
    byName = Map.fromList [(d.paramName, d) | d <- decls]
    supplied' = Map.toList supplied
    unknown = [n | (n, _) <- supplied', not (Map.member n byName)]
    forbiddenNames = [n | (n, _) <- supplied', n `Set.member` forbidden]
    isString (Aeson.String _) = True
    isString _ = False
    invalid =
        [ n
        | (n, v) <- supplied'
        , v /= Aeson.Null
        , maybe False (.paramSecret) (Map.lookup n byName)
        , not (isString v)
        ]
    removals = [n | (n, Aeson.Null) <- supplied', maybe False ((== ScopeSession) . (.paramScope)) (Map.lookup n byName)]
    toValue :: Text -> Aeson.Value -> ParamValue
    toValue n v = ParamValue v (maybe False (.paramSecret) (Map.lookup n byName))
    withScope s =
        Map.fromList
            [ (n, toValue n v)
            | (n, v) <- supplied'
            , v /= Aeson.Null
            , maybe False ((== s) . (.paramScope)) (Map.lookup n byName)
            ]
    sessionPs = withScope ScopeSession
    messagePs = withScope ScopeMessage

{- | Validate the caller-supplied parameters of one request, update the
session's persisted session-scope values, and return the overlay to apply
for the run this request may start (session-scope values plus this
request's message-scope ones).
-}
prepareParams :: SessionRunner -> LiveSession -> OSAgentNode -> Map ParamName Aeson.Value -> IO (Either RunnerError Params)
prepareParams runner live node supplied = do
    let decls = nodeParameterDecls node
        pinned = Set.fromList [n | (n, pv) <- Map.toList runner.srHost.hostProcessParams, pv.pvPinned]
        forbidden = Set.fromList [d.paramName | d <- decls, d.paramScope == ScopeProcess] <> pinned
    case resolveSuppliedParams forbidden decls supplied of
        Left err -> pure (Left err)
        Right (suppliedPs, messagePs, removals) -> case takeKey suppliedPs of
            Left err -> pure (Left err)
            Right (sessionPs, setKey) -> do
                sessionSnapshot <- atomically $ do
                    modifyTVar' live.lsParams (\m -> Map.union sessionPs (foldr Map.delete m removals))
                    modifyTVar' live.lsLlmKeys (setKey . Map.filterWithKey (\s _ -> s.ksParam `notElem` removals))
                    readTVar live.lsParams
                pure $ Right (Map.union messagePs sessionSnapshot)
  where
    -- The agent's LLM key goes to 'lsLlmKeys' and never among the
    -- parameters: the overlay this answers is what tools can read.
    takeKey :: Params -> Either RunnerError (Params, Map KeySlot OpenAI.ApiKey -> Map KeySlot OpenAI.ApiKey)
    takeKey sessionPs = case agentKeySlot node.osNodeConfig of
        Just slot | Just pv <- Map.lookup slot.ksParam sessionPs -> case parseTypedKey pv.pvValue of
            Nothing -> Left $ InvalidParams [slot.ksParam]
            Just key -> Right (Map.delete slot.ksParam sessionPs, Map.insert slot key)
        _ -> Right (sessionPs, id)

{- | The LLM key a session's agent calls its model with, and the session it
was typed for: the session itself, else, for a helper call, the sessions
above it. Only the exact parameter and endpoint match ('KeySlot'), so a
helper that talks to another server does not get it. A session a client
created under a parent, and a fork, are sessions of their own: they ask.
-}
findLlmKey :: SessionRunner -> SessionMeta -> KeySlot -> IO (Maybe (LiveSession, OpenAI.ApiKey))
findLlmKey runner meta0 slot = go [] meta0
  where
    go seen meta
        | meta.smSessionId `elem` seen = pure Nothing
        | otherwise = do
            mLive <- lookupLive runner meta.smSessionId
            mine <- maybe (pure Nothing) (\live -> fmap ((,) live) . Map.lookup slot <$> readTVarIO live.lsLlmKeys) mLive
            case (mine, callerOf meta) of
                (Just found, _) -> pure (Just found)
                (Nothing, Just parent) -> runner.srHost.hostBackend.sbLoadMeta parent >>= maybe (pure Nothing) (go (meta.smSessionId : seen) . snd)
                (Nothing, Nothing) -> pure Nothing
    -- 'ReportNone' is what marks a child a client created ('createSessionWithTemplate').
    callerOf :: SessionMeta -> Maybe SessionId
    callerOf meta = case meta.smRelation of
        Just RelationCall -> meta.smParent
        Just RelationDetached | Just call <- meta.smHelperCall, call.hciReport /= ReportNone -> meta.smParent
        _ -> Nothing

-- | How a session's agent gets its key at each call to the model ('adTypedKey').
sessionKeySource :: SessionRunner -> LiveSession -> KeySlot -> TypedKeySource
sessionKeySource runner live slot =
    TypedKeySource
        { tksLookup =
            find >>= traverse (\(holder, key) -> do
                -- A helper at work keeps the session holding its key in memory.
                now <- getCurrentTime
                atomically $ writeTVar holder.lsLastTouched now
                pure key)
        , tksRefused = \key ->
            find >>= mapM_ (\(holder, _) ->
                atomically $ modifyTVar' holder.lsLlmKeys (Map.filter ((/= OpenAI.revealApiKey key) . OpenAI.revealApiKey)))
        }
  where
    find = do
        cached <- readTVarIO live.lsLatest
        mMeta <- maybe (runner.srHost.hostBackend.sbLoadMeta live.lsSessionId) (pure . Just) cached
        maybe (pure Nothing) (\(_, meta) -> findLlmKey runner meta slot) mMeta

-- | The parameter to type an LLM key for, when the session's agent asks for one and has none.
missingLlmKey :: SessionRunner -> SessionMeta -> OSAgentNode -> IO [ParamName]
missingLlmKey runner meta node = case agentKeySlot node.osNodeConfig of
    Nothing -> pure []
    Just slot -> maybe [slot.ksParam] (const []) <$> findLlmKey runner meta slot

{- | What a session's agent asks for ('LlmKeyRequest') and whether the
session has it now. 'Nothing' for an agent that asks for none, an unknown
session, and an archive, which never runs. Never the key.
-}
sessionLlmKey :: SessionRunner -> SessionMeta -> IO (Maybe (LlmKeyRequest, Bool))
sessionLlmKey runner meta
    | meta.smRelation == Just RelationArchive = pure Nothing
    | otherwise =
        agentNodeFor runner meta >>= \case
            Right node | Just slot <- agentKeySlot node.osNodeConfig -> do
                found <- findLlmKey runner meta slot
                pure $ Just (LlmKeyRequest slot.ksParam slot.ksEndpoint, isJust found)
            _ -> pure Nothing

-- | A session that was not created keeps no key.
forgetKeysOnFailure :: LiveSession -> IO (Either RunnerError a) -> IO (Either RunnerError a)
forgetKeysOnFailure live action = do
    result <- action `onException` forget
    result <$ when (notCreated result) forget
  where
    forget = atomically (writeTVar live.lsLlmKeys Map.empty) >> leaveBudget (budgetKey live.lsSessionId)

-- | Whether there is no session: one that was created may still have its run refused.
notCreated :: Either RunnerError a -> Bool
notCreated = \case
    Right _ -> False
    Left CreatedNotRunning{} -> False
    Left _ -> True

-- | 'missingRequiredParams', and the LLM key ('missingLlmKey').
missingRequired :: SessionRunner -> SessionMeta -> OSAgentNode -> RunnerAgent -> Params -> IO [ParamName]
missingRequired runner meta node agent overlay = (<> missingRequiredParams node agent overlay) <$> missingLlmKey runner meta node

-- | Required parameters still unbound once 'prepareParams' overlay is merged in.
missingRequiredParams :: OSAgentNode -> RunnerAgent -> Params -> [ParamName]
missingRequiredParams node agent overlay = unboundRequiredParams node (Map.union overlay agent.ctxParams)

-- | Required parameters of an agent with no value among the given ones.
unboundRequiredParams :: OSAgentNode -> Params -> [ParamName]
unboundRequiredParams node bound =
    [ d.paramName
    | d <- nodeParameterDecls node
    , d.paramRequired
    , not (Map.member d.paramName bound)
    , -- The LLM key is no parameter value: see 'missingLlmKey'.
    Just d.paramName /= Base.apiKeyParam node.osNodeConfig
    ]

{- | Required parameters of a session's agent with no value left after a
restart: neither a process value or default ('osNodeParams'), nor a
session value still in memory (the persisted, non-secret ones are seeded
back by 'hydrateParams'; the secret ones are gone). Empty when the agent
is unknown: the next run reports that instead.
-}
lostRequiredParams :: SessionRunner -> LiveSession -> SessionMeta -> IO [ParamName]
lostRequiredParams runner live meta =
    sessionNodeFor runner live meta >>= \case
        Left _ -> pure []
        Right node -> do
            resolved <- readTVarIO node.osNodeParams
            overlay <- readTVarIO live.lsParams
            noKey <- missingLlmKey runner meta node
            pure $ noKey <> unboundRequiredParams node (Map.union overlay resolved)

-------------------------------------------------------------------------------
-- Runs
-------------------------------------------------------------------------------

{- | Refuse a session whose agent would call its model at another address than
it expects ("System.Agents.ExpectedAddress"). Asked where a client waits for
the answer, before anything is kept or stored; 'startRun' asks for every run,
and the agent itself before each call to its model ('adExpected').
-}
atExpected :: Expected -> OSAgentNode -> Either RunnerError ()
atExpected expected node =
    maybe (Right ()) (\r -> Left (ModelAddressMismatch r.arExpected r.arActual)) (addressRefusal node.osNodeConfig expected)

{- | 'startRun' for a run nobody waits for: when the agent would call another
address than the session expects, the session's detail says so.
-}
startRunUnasked :: SessionRunner -> LiveSession -> Params -> Session -> SessionMeta -> IO ()
startRunUnasked runner live overlay sess meta =
    startRun runner live UntilBlocked overlay sess meta >>= either (noteMismatch runner live sess meta) (const (pure ()))

noteMismatch :: SessionRunner -> LiveSession -> Session -> SessionMeta -> RunnerError -> IO ()
noteMismatch runner live sess meta = \case
    err@ModelAddressMismatch{}
        | meta.smStatusDetail /= Just (why err) -> void $ store runner live meta sess meta.smStatus (Just (why err))
    _ -> pure ()
  where
    why err = runnerErrorCode err <> ": " <> runnerErrorMessage err

-- | Start a run from the given version (call under the session's lock).
startRun :: SessionRunner -> LiveSession -> RunMode -> Params -> Session -> SessionMeta -> IO (Either RunnerError SessionMeta)
startRun runner live mode overlay sess0 meta =
    sessionAgent runner live meta >>= \case
        Left err -> pure (Left err)
        Right agent0 -> sessionNodeFor runner live meta >>= \found -> case found >>= \node -> node <$ atExpected meta.smExpected node of
         Left err -> pure (Left err)
         Right node0 ->
          -- The lease first: it keeps the other servers from stopping the
          -- sandbox from here on.
          acquireRun runner live.lsSessionId >>= \case
           False -> pure (Left (RunInProgress live.lsSessionId))
           True ->
            (keepingLease (sandboxBeforeRun runner live.lsSessionId) `onException` giveBack) >>= \case
             Left err -> giveBack >> pure (Left err)
             Right notice -> stillHoldsRun runner live.lsSessionId >>= \case
                False -> pure (Left (RunInProgress live.lsSessionId))
                True -> do
                    sess <- withNotice notice
                    let agent = (withParams overlay agent0){ctxAfterFailure = meta.smStatus == StatusFailed, ctxHeldKeys = handedDown node0.osNodeConfig meta.smExpected}
                    -- A run that ended does not count towards the next one's
                    -- @runLimits@; one that waited, or was paused, goes on.
                    when (lastRunEnded meta) $ RunLimits.beginRun (budgetKey live.lsSessionId)
                    -- Mail another process accepted while the session was not
                    -- running here.
                    when runner.srHost.hostCoordination.coEnabled $ syncMail live
                    store runner live meta sess StatusRunning Nothing >>= \case
                        Left conflict -> do
                            releaseRun runner live.lsSessionId
                            pure (Left (Conflict conflict))
                        Right meta' -> do
                            emit runner live.lsSessionId $ RunStarted mode
                            -- The run's first step waits for this lock, so lsRun is set
                            -- before the run can finish and clear it.
                            handle <- spawnTracked runner $ runLoop runner live mode agent
                            atomically $ writeTVar live.lsRun (Just handle)
                            pure (Right meta')

  where
    coordination = runner.srHost.hostCoordination
    giveBack = when coordination.coEnabled $ guarded runner (coordination.coRelease live.lsSessionId)

    -- The heartbeat renews the leases of runs, and this is not one yet, while
    -- a pull or another server's snapshot of the sandbox may take minutes.
    keepingLease :: IO a -> IO a
    keepingLease act
        | coordination.coEnabled && isJust runner.srHost.hostSandbox =
            withAsync (forever (threadDelay (heartbeatInterval runner.srLeaseTtl) >> guarded runner (void (coordination.coRenew [live.lsSessionId] runner.srLeaseTtl)))) (const act)
        | otherwise = act

    -- §6.3: the model is told on the run where the instance changed. A
    -- pending user turn carries the line ahead of its text; otherwise it is
    -- mail, read at the run's next receive point.
    withNotice :: Maybe Text -> IO Session
    withNotice = \case
        Nothing -> pure sess0
        Just line -> case sess0.turns of
            UserTurn content usage : rest
                | null content.userToolResponses ->
                    let q = case content.userQuery of
                            Nothing -> UserQuery line []
                            Just (UserQuery t media) -> UserQuery (line <> "\n\n" <> t) media
                     in pure sess0{turns = UserTurn content{userQuery = Just q} usage : rest}
            _ -> sess0 <$ sandboxMail runner live.lsSessionId line

{- | Step a session until it should stop.

Each iteration, under the session's lock, applies queued external results
and decides whether to stop; the step itself runs without the lock.
-}
runLoop :: SessionRunner -> LiveSession -> RunMode -> RunnerAgent -> IO ()
runLoop runner live mode agent0 = do
    -- The 'ContinueAs' requests this run already acted on: one that sits in
    -- a batch of mixed mail is read again until a receive point moves the
    -- cursor past it.
    handledRef <- newIORef Set.empty
    outcome <- try (go handledRef agent0 0 False [])
    case outcome of
        Right () -> pure ()
        Left (e :: SomeException)
            | isJust (fromException e :: Maybe SomeAsyncException) -> settleBudget sid "cancelled" >> throwIO e
            -- @todos/buckette-integration.md@ §4.4: the budget stopped the run
            -- before a completion, or its agent's @runLimits@ did; the session
            -- pauses as it was.
            | Just (BudgetRefused refusal) <- fromException e -> budgetStopRun runner live refusal
            | otherwise -> failRun runner live (causeOfException e) (exceptionText e <> maybe "" imagesHint (fromException e)) >> settleBudget sid "failed"
  where
    sid = live.lsSessionId
    convId = sessionIdToConversationId sid

    imagesHint :: RefusedWithImages -> Text
    imagesHint (RefusedWithImages images files _) =
        ". The message holds "
            <> Text.intercalate " and " (counted images "an image" " images" <> counted files "a file" " files")
            <> ", which this model may not take. Resume the session to go on: if refused again, "
            <> case (images, files) of
                (1, 0) -> "the image is"
                (_, 0) -> "the images are"
                (0, 1) -> "the file is"
                (0, _) -> "the files are"
                _ -> "what it doesn't take is"
            <> " left out of what the model gets, and the answer says so."

    counted :: Int -> Text -> Text -> [Text]
    counted n one many = [if n == 1 then one else Text.pack (show n) <> many | n > 0]

    -- The last argument: requests to pause or stop that the step before read
    -- past ('stopsReadPast').
    go handledRef agent steps finished readPast = do
        next <- withMVar live.lsLock $ \_ -> do
            (sess0, meta0) <- applyInbox runner agent live
            -- Phase 3/6 (@todos/session-mailbox.md@ §4): unread 'Control'
            -- mail this run reacts to without waiting for the next receive
            -- point. When every envelope currently unread is a 'Control'
            -- one, the cursor is committed past them here ("consumed...
            -- but render nothing", §2) so a 'Pause'/'StopRun' that stops
            -- the run before it ever steps doesn't leave that same
            -- envelope to immediately re-trigger on the next run. A batch
            -- that mixes in other mail is left alone: the next real R1
            -- (once this run, or a later one, actually steps) is what
            -- renders it, and advancing the cursor here would silently
            -- drop it unread.
            --
            -- 'lookedAt' is read first, so that all control mail in it is acted
            -- on below; what comes in between the two stays for the next look.
            lookedAt <- maybe (pure []) (\mb -> atomically (mb.mbUnread sess0.mailCursor)) agent.ctxMailbox
            (sess1, unreadControls) <- applyControlMail agent sess0
            let controls = readPast <> unreadControls
            forM_ [ids | CancelCalls ids <- controls] $ mapM_ (cancelAttachedCall agent)
            when (CancelAllAttached `elem` controls) $ mapM_ (cancelAttachedCall agent) (runningToolCallIds sess1)
            -- @todos/helper-call-modes.md@ §5.2: a 'ContinueAs' request
            -- replaces the frame here, between two steps, so the step that
            -- made a tail call has returned and no completion was asked
            -- since. A request with its prompt is applied at once; one that
            -- needs a summary first is handed out of the lock.
            handled <- readIORef handledRef
            let requests = [req | ContinueAs req <- controls, req.crId `Set.notMember` handled]
            modifyIORef' handledRef (Set.union (Set.fromList (map (.crId) requests)))
            (agent1, sess, meta, swapped, toSummarise) <- case requests of
                (req : _)
                    | Just prompt <- req.crPrompt ->
                        continueLocked runner live agent sess1 meta0 req (req.crReason == ContinueApi) prompt >>= \case
                            Right (agent', sess', meta') -> pure (agent', sess', meta', True, Nothing)
                            Left why -> do
                                emit runner sid $ CompactionSkipped why
                                let kept
                                        | req.crReason == ContinueTailCall = markTailCallLost req.crId why sess1
                                        | otherwise = sess1
                                pure (agent, kept, meta0, False, Nothing)
                    | otherwise -> pure (agent, sess1, meta0, False, Just req)
                [] -> do
                    auto <- thresholdCompaction meta0 sess1
                    pure (agent, sess1, meta0, False, auto)
            let stopRequested = StopRun `elem` controls
                pauseRequested = Pause `elem` controls
                stop =
                    (finished && not swapped && isNothing (toSummarise >>= userAsked))
                        || stopRequested
                        || pauseRequested
                        || (mode == StepOnce && steps >= 1)
                        || isBlockedOnDeferredCalls sess
            if stop
                then do
                    when pauseRequested $ do
                        cancelsCalls <- agentBoolOption runner meta Base.pauseCancelsCalls
                        when cancelsCalls $ mapM_ (cancelAttachedCall agent1) (runningToolCallIds sess)
                    -- A request to stop or pause beside mail that is still
                    -- unread is not behind the cursor: it is taken out here,
                    -- else it would stop every later run before that one
                    -- reads the mail. Messages from before a request to
                    -- stop start no run ('lastStopIn').
                    beside <- maybe (pure []) (\mb -> atomically (mb.mbUnread sess.mailCursor)) agent1.ctxMailbox
                    for_ agent1.ctxMailbox $ \mb ->
                        mb.mbForgetControls [e.envId | (stopRequested || pauseRequested), e <- beside, asksToStop e]
                    -- A run a @degrade@ wrap-up ended pauses with the reason (§4.4).
                    wrappedUp <- budgetRunRefusal sid
                    let status
                            | pauseRequested || isJust wrappedUp = StatusPaused
                            | otherwise = sessionStatusOf sess
                    _ <- storeStopped runner live meta sess status (Budget.refusalMessage <$> wrappedUp) (failureCause BudgetRefusedCause <$ wrappedUp) >>= either (throwIO . ConcurrentModification) pure
                    when (status == StatusIdle || isJust wrappedUp) $ void $ RunLimits.endRun (budgetKey sid)
                    atomically $ writeTVar live.lsRun Nothing
                    releaseRun runner sid
                    when (status == StatusWaitingExternal) $
                        emit runner sid $
                            CallsDeferred (pendingDeferredCalls sess)
                    for_ wrappedUp $ emit runner sid . budgetRefusedEvent
                    emit runner sid $ RunStopped status
                    pure (Left (status, lastStopIn beside))
                else do
                    sess' <- if steps == 0 && isNothing toSummarise then readWaiting agent1 meta [e.envId | e <- lookedAt, actedOn e] sess else pure sess
                    pure (Right (agent1, sess', toSummarise))
        case next of
            -- The run is over and its lock released: tell the parent of a
            -- detached helper, and pick up mail that arrived too late for
            -- the run's last receive point.
            Left (status, lastStop) -> do
                settleBudget sid (sessionStatusText status)
                afterRunStopped runner sid False (if mode == UntilBlocked && status == StatusIdle then [AgentMail, UserMessages lastStop] else [])
            Right (agent1, sess, Nothing) -> stepWith handledRef agent1 steps sess
            Right (agent1, sess, Just req) ->
                compact agent1 sess req >>= \case
                    -- The session is stored in its new frame: go on from it.
                    Right agent2 -> go handledRef agent2 steps False []
                    Left why -> do
                        -- §6: the run goes on uncompacted, an event says so,
                        -- and the next attempt waits until the session has
                        -- grown by a tenth again.
                        atomically $ writeTVar live.lsCompactFloor (nextCompactionFloor (sessionTotalBytes sess))
                        emit runner sid $ CompactionSkipped why
                        stepWith handledRef agent1 steps sess

    -- Mail that waited for a run is read with the user turn this one starts
    -- on, which the model is asked about next: the step itself reads mail
    -- only when it builds a turn. Called under the lock. Control mail that
    -- this run acted on already is taken out: left beside the other mail, it
    -- would keep all of it from the model until a later request.
    readWaiting :: RunnerAgent -> SessionMeta -> [MessageId] -> Session -> IO Session
    readWaiting agent meta done sess = case sess.turns of
        UserTurn{} : _ -> do
            for_ agent.ctxMailbox $ \mb -> mb.mbForgetControls done
            (past, envelopes) <- receiveMailAfterCalls agent sess
            if past.mailCursor == sess.mailCursor
                then pure sess
                else do
                    let sess' = amendHeadTurnWithMail envelopes past
                    sess' <$ storeOrThrow runner live meta sess' StatusRunning
        _ -> pure sess

    -- A request for a new frame is left out: 'handledRef' keeps it from being
    -- acted on twice, and only a run that did what it asks moves past it.
    actedOn :: Envelope -> Bool
    actedOn e = case e.envBody of
        Control ContinueAs{} -> False
        Control _ -> True
        _ -> False

    stepWith handledRef agent steps sess = do
        (agent', result) <- runStepM convId agent sess
        atomically $ writeTVar live.lsAgent (Just agent')
        let (sess', done) = case result of
                Left (_, final) -> (final, True)
                Right s -> (s, False)
        emitToolCallEvents runner sid sess sess'
        readPast <- stopsReadPast agent' sess.mailCursor sess'.mailCursor
        withMVar live.lsLock $ \_ -> do
            (_, meta) <- latestOrThrow live
            void $ storeOrThrow runner live meta sess' StatusRunning
        go handledRef agent' (steps + 1 :: Int) done readPast

    -- A step that waits for a background call, or builds a turn, reads all the
    -- mail there is then, and renders no control mail. A request to pause or
    -- stop that came during the step is behind the cursor after it, where
    -- 'applyControlMail' doesn't look.
    stopsReadPast :: RunnerAgent -> Int -> Int -> IO [ControlMsg]
    stopsReadPast agent before after = case agent.ctxMailbox of
        Just mb | after > before -> do
            envelopes <- atomically (mb.mbUnread before)
            pure [msg | e <- envelopes, e.envSeq <= after, asksToStop e, Control msg <- [e.envBody]]
        _ -> pure []

    -- A compaction somebody asked for (the user, or the model), as opposed
    -- to the runner's own threshold: it is done even on a run that has
    -- nothing else left to do.
    userAsked :: ContinueRequest -> Maybe ContinueRequest
    userAsked req = if "auto-" `Text.isPrefixOf` req.crId then Nothing else Just req

    -- §6, trigger 2: before an LLM completion over a finished user turn,
    -- with nothing running, when the session is over its agent's threshold.
    thresholdCompaction :: SessionMeta -> Session -> IO (Maybe ContinueRequest)
    thresholdCompaction meta sess
        | not (nextIsCompletion sess) || not (null (runningToolCallIds sess)) = pure Nothing
        | otherwise = do
            mNode <- either (const Nothing) Just <$> sessionNodeFor runner live meta
            floorBytes <- readTVarIO live.lsCompactFloor
            case mNode >>= Base.compaction . osNodeConfig >>= (.compactionContextBytes) of
                Just threshold | compactionDue threshold floorBytes (sessionTotalBytes sess) -> do
                    rid <- newRequestId
                    pure $ Just $ ContinueRequest ("auto-" <> rid) Nothing Nothing ContinueCompaction False
                _ -> pure Nothing

    -- Obtain the summary outside the lock (it is an LLM call), then swap.
    compact :: RunnerAgent -> Session -> ContinueRequest -> IO (Either Text RunnerAgent)
    compact agent sess req = do
        summary <- try (summarise runner live agent sess)
        case summary of
            Left (e :: SomeException)
                | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
                | otherwise -> pure $ Left ("the summary failed: " <> Text.pack (displayException e))
            Right (Left err) -> pure $ Left ("the summary failed: " <> err)
            Right (Right txt)
                | Text.null (Text.strip txt) -> pure $ Left "the summary came back empty"
                | otherwise ->
                    withMVar live.lsLock $ \_ -> do
                        (_, meta) <- latestOrThrow live
                        fmap (\(agent', _, _) -> agent')
                            <$> continueLocked runner live agent sess meta req True (compactionPrompt txt (unansweredUserMessage sess))

-------------------------------------------------------------------------------
-- Continuing a session in a new frame (todos/helper-call-modes.md §5, §6)
-------------------------------------------------------------------------------

-- | A fresh id for a 'ContinueAs' request.
newRequestId :: IO Text
newRequestId = UUID.toText <$> UUIDv4.nextRandom

{- | The agent a session continues with: its slug, its node, and whether it
is the agent the session already has. 'Nothing' as target is that agent. A
named one is the node a tail call hands over, else a helper in the tree of
the session's agent, else one of the host's agents.
-}
resolveContinueTarget :: SessionRunner -> LiveSession -> SessionMeta -> Maybe Text -> Maybe SubagentNarrowing -> IO (Either Text (Text, OSAgentNode, Bool))
resolveContinueTarget runner live meta target mNarrowing = do
    current <- either (const Nothing) Just <$> sessionNodeFor runner live meta
    case target of
        Nothing ->
            pure $ case current of
                Just node -> Right (Base.slug node.osNodeConfig, node, True)
                Nothing -> Left "the session's agent is not known to this host any more"
        Just slug -> do
            fromRegistry <- lookupAgent runner.srHost slug
            template <- lookupTemplateAgent runner.srHost slug
            let handed = mNarrowing >>= (.snNode) >>= fromDynamic
                helper = current >>= \node -> findHelperNode node slug
                itself = current >>= \node -> if Base.slug node.osNodeConfig == slug then Just node else Nothing
            pure $ case handed <|> helper <|> fromRegistry <|> itself of
                Just node -> Right (slug, node, False)
                Nothing
                    | isJust template ->
                        Left (slug <> " is an agent template whose parameters a new session supplies: start a new session with it instead")
                    | otherwise -> Left ("no such agent: " <> slug)

{- | Post a 'ContinueAs' request to a session's own mailbox, keeping what
cannot travel with it in memory.
-}
postContinue :: SessionRunner -> LiveSession -> ContinueRequest -> PendingContinue -> IO (Either Text ())
postContinue runner live req pending =
    sessionMailbox runner live.lsSessionId >>= \case
        Nothing -> pure (Left "the session has no mailbox")
        Just mb -> do
            atomically $ modifyTVar' live.lsPendingContinue (Map.insert req.crId pending)
            sent <-
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromSystem "continue"
                        , outPriority = Normal
                        , outHops = 0
                        , outBody = Control (ContinueAs req)
                        }
            case sent of
                Right _ -> pure (Right ())
                Left err -> do
                    atomically $ modifyTVar' live.lsPendingContinue (Map.delete req.crId)
                    pure (Left ("the session's mailbox refused the request: " <> Text.pack (show err)))

{- | The hook behind a tail call and the @compact@ capability
('ctxContinueAs'), for a session the runner runs: the target and the
session's own tools are checked, then the request is posted as control mail
to the session itself. 'runLoop' does the swap between two steps. Called
from inside a tool call, so not under the session's lock.
-}
serverContinueAs :: SessionRunner -> LiveSession -> ContinueCall -> IO (Either Text Text)
serverContinueAs runner live call =
    readTVarIO live.lsLatest >>= \case
        Nothing -> pure (Left "the session's state is not loaded")
        Just (_, meta) ->
            resolveContinueTarget runner live meta call.ccTarget (Just call.ccNarrowing) >>= \case
                Left err -> pure (Left err)
                Right (slug, node, same) -> do
                    clashes <- if same then pure [] else sessionToolClashes node meta.smTools
                    noKey <- if same then pure [] else missingLlmKey runner meta node
                    case clashes of
                        _ | Left err <- atExpected meta.smExpected node -> pure $ Left (runnerErrorMessage err)
                        (_ : _) -> pure $ Left (toolClashText slug clashes)
                        [] | (p : _) <- noKey -> pure $ Left $ "agent '" <> slug <> "' needs an LLM key ('" <> p <> "') that only the person can type for this session"
                        [] -> do
                            rid <- newRequestId
                            let req =
                                    ContinueRequest
                                        { crId = rid
                                        , crTarget = if same then Nothing else Just slug
                                        , crPrompt = Just call.ccPrompt
                                        , crReason = call.ccReason
                                        , crLive = isNarrowed call.ccNarrowing
                                        }
                            fmap (const rid) <$> postContinue runner live req (PendingContinue call.ccNarrowing Map.empty)

toolClashText :: Text -> [Text] -> Text
toolClashText slug clashes =
    "the session's own tools clash with the tools of agent '" <> slug <> "': " <> Text.intercalate ", " clashes

{- | Replace a session's frame (§5.2), under its lock, during its run:

1. the turns so far go to an archive, under an id derived from the request's
   (writing it twice is harmless);
2. the session is stored with one user turn (the header, the prompt, the
   mail that was unread), the called agent, and the mail cursor past
   everything read, in one versioned write;
3. the live agent is rebuilt for the called agent, with the call's
   narrowing, keeping the mailbox; the old async engine is shut down. A
   session that continues with the agent it has (a compaction) keeps its
   agent as it is;
4. @session.continued@ is emitted.

'Left' says why nothing was done: the session is as it was. With @strict@
(a client's request, or the runner's own compaction), a tool call still
running in the background refuses the swap; a tail call or @compact@ checked
that itself, and what is still running then is cancelled.
-}
continueLocked :: SessionRunner -> LiveSession -> RunnerAgent -> Session -> SessionMeta -> ContinueRequest -> Bool -> Text -> IO (Either Text (RunnerAgent, Session, SessionMeta))
continueLocked runner live agent sess meta req strict prompt = do
    pending <- atomically $ stateTVar live.lsPendingContinue $ \m -> (Map.lookup req.crId m, Map.delete req.crId m)
    let narrowing = maybe noNarrowing (.pcNarrowing) pending
        overlay = maybe Map.empty (.pcOverlay) pending
        running = runningToolCallIds sess
    target <- resolveContinueTarget runner live meta req.crTarget (Just narrowing)
    case target of
        _ | req.crLive && isNothing pending -> pure $ Left "it was lost in a restart (its narrowing was held in memory): call again"
        _ | strict && not (null running) -> pure $ Left "tool calls are still running in the background"
        Left err -> pure (Left err)
        Right (slug, declared, same) -> do
            clashes <- if same then pure [] else sessionToolClashes declared meta.smTools
            case clashes of
                _ | Left err <- atExpected meta.smExpected declared -> pure $ Left (runnerErrorMessage err)
                (_ : _) -> pure $ Left (toolClashText slug clashes)
                [] | isNothing (sessionNarrowOf meta) -> pure $ Left (runnerErrorMessage (NarrowingLost sid))
                [] -> do
                    mapM_ (cancelAttachedCall agent) running
                    writeArchive
                    (agent', call) <-
                        if same
                            then pure (agent, meta.smHelperCall)
                            else rebuild slug declared narrowing overlay
                    (sess1, envelopes) <- receiveMailForTurn agent' False sess
                    sPrompt <- agent'.sysPrompt
                    sTools <- agent'.sysTools
                    helpers <- backend.sbQuery allSessionsQuery{sqParent = Just sid, sqRelation = Just RelationDetached}
                    tid <- newTurnId
                    let kept = carriedMail (headTurnMail sess <> envelopes)
                        header =
                            continuationHeader
                                archiveId
                                meta.smAgent
                                (length sess.turns)
                                [HelperLine h.smSessionId h.smAgent (sessionStatusText h.smStatus) | h <- helpers]
                        query = mergeUserQueries (Just (UserQuery (header <> "\n\n" <> prompt) [])) (mailQuery kept)
                        turn =
                            UserTurn
                                (UserTurnContent sPrompt sTools query [] kept)
                                (Just (calculateUserTurnByteUsage sPrompt sTools query []))
                        sess' = continuedSession archiveId tid turn sess1
                    meta' <- storeOrThrow runner live meta{smAgent = Just slug, smHelperCall = call} sess' StatusRunning
                    atomically $ do
                        writeTVar live.lsAgent (Just agent')
                        writeTVar live.lsCompactFloor 0
                    unpinExcept runner sid (Just slug)
                    emit runner sid $ SessionContinued archiveId meta.smAgent (Just slug) req.crReason
                    pure $ Right (agent', sess', meta')
  where
    sid = live.lsSessionId
    backend = runner.srHost.hostBackend
    archiveId = archiveSessionId sid req.crId

    writeArchive :: IO ()
    writeArchive = do
        existing <- backend.sbLoadMeta archiveId
        when (isNothing existing) $ do
            now <- getCurrentTime
            let archiveMeta =
                    (freshSessionMeta archiveId now)
                        { smAgent = meta.smAgent
                        , smOwner = meta.smOwner
                        , smParent = Just sid
                        , smRelation = Just RelationArchive
                        , smStatus = StatusIdle
                        , smTools = meta.smTools
                        , smSecurity = meta.smSecurity
                        , -- A fork of the archive goes without the same tools.
                          smHelperCall = narrowingOnly meta
                        , smExpected = meta.smExpected
                        , smBudget = meta.smBudget
                        }
            void $ backend.sbCompareAndStore archiveMeta (archiveOf archiveId sess)
            -- @todos/session-sandbox.md@ §5, §7: the instance is carried
            -- over; a snapshot taken at the swap is recorded on the archive.
            for_ runner.srHost.hostSandbox $ \mgr -> guarded runner (Sandbox.archiveSnapshot mgr sid archiveId (length sess.turns))

    -- The agent of the new frame, and what is stored of the call that made it.
    rebuild :: Text -> OSAgentNode -> SubagentNarrowing -> Params -> IO (RunnerAgent, Maybe HelperCallInfo)
    rebuild toSlug declared narrowing overlay = do
        sandboxOnSwap runner sid toSlug declared
        _ <- pinNode runner sid toSlug declared
        node <- narrowedNode declared narrowing.snHere
        owner <- rootOwner runner meta.smOwner meta.smParent
        -- §5.3: the session keeps the values the called agent declares.
        atomically $
            modifyTVar' live.lsParams (carryOverParams [d.paramName | d <- nodeParameterDecls declared] Map.empty)
                -- A key typed for another agent or endpoint is of no use any more.
                >> modifyTVar' live.lsLlmKeys (Map.filterWithKey (\slot _ -> Just slot == agentKeySlot declared.osNodeConfig))
        -- What the session goes without, it goes without in every frame.
        let sessionNarrow = fromMaybe noSessionNarrow (sessionNarrowOf meta) <> narrowing.snSession
        built <- newAgent runner live owner meta.smTools meta.smRelation sessionNarrow meta.smExpected node
        forM_ agent.ctxAsyncEngine shutdownAsyncEngine
        let narrowed = isNarrowed narrowing
            report = maybe ReportFinal (.hciReport) meta.smHelperCall
            stored = (helperCallInfo narrowing{snSession = sessionNarrow}){hciReport = report}
            call
                | narrowed || isJust meta.smHelperCall = Just stored
                | otherwise = Nothing
            adjusted = if narrowed then applyNarrowing narrowing built else built
        atomically $ writeTVar live.lsNarrowed (narrowed && stored.hciSecretPart)
        pure (withParams overlay adjusted{ctxMailbox = agent.ctxMailbox}, call)

{- | A summary of a session's conversation, for a compaction (§6): by the
helper the agent's @compaction.summarizer@ names, called for its answer, or
by the agent itself, in one completion with no tools.
-}
summarise :: SessionRunner -> LiveSession -> RunnerAgent -> Session -> IO (Either Text Text)
summarise runner live agent sess = do
    mMeta <- fmap snd <$> readTVarIO live.lsLatest
    mNode <- case mMeta of
        Nothing -> pure Nothing
        Just meta -> either (const Nothing) Just <$> sessionNodeFor runner live meta
    let cfg = mNode >>= Base.compaction . osNodeConfig
        request = summaryRequest (cfg >>= (.compactionInstructions)) sess
    case (Base.compactionSummarizerSlug cfg, mNode) of
        (Just slug, Just node) ->
            serverRunSubagent runner node live.lsSessionId slug noNarrowing request >>= \case
                Left err -> pure (Left err)
                Right (_, waiter) -> waiter
        _ -> do
            sPrompt <- agent.sysPrompt
            (response, _) <- agent.complete (LlmCompletion sPrompt [] (Just (UserQuery request [])) [] [] [] Nothing False)
            pure $ maybe (Left "the summary came back empty") Right response.responseText

{- | Continue a session in a new frame on a client's request
(@POST /v1/sessions/:id/continue@, §5.6 and §6): with another agent from a
prompt, or compacted. The request is posted as control mail; a session with
no run gets one started, whose first act is the swap, and a running one
applies it between two steps.
-}
continueSession :: SessionRunner -> SessionId -> ContinueParams -> IO (Either RunnerError SessionMeta)
continueSession runner sid params =
    unlessArchive runner sid $ withBudgetKey runner True sid $ withLive runner sid $ \live ->
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (sess, meta)
                | not params.cnCompact && maybe True (Text.null . Text.strip) params.cnPrompt ->
                    pure $ Left $ ContinueRefused "a \"prompt\" is required, unless \"compact\" is set"
                | otherwise ->
                    resolveContinueTarget runner live meta (if params.cnCompact then Nothing else params.cnAgent) Nothing >>= \case
                        Left err -> do
                            let asked = if params.cnCompact then Nothing else params.cnAgent
                            template <- maybe (pure Nothing) (lookupTemplateAgent runner.srHost) asked
                            pure $ Left $ case asked of
                                Just slug | isNothing template -> UnknownAgent slug
                                _ -> ContinueRefused err
                        Right (_, node, _) | Left err <- atExpected meta.smExpected node -> pure (Left err)
                        Right (slug, node, same) ->
                            (if same then pure [] else sessionToolClashes node meta.smTools) >>= \case
                                clashes@(_ : _) -> pure $ Left $ ToolNameClash clashes
                                [] ->
                                    withPreparedKey (prepareParams runner live node params.cnParams) meta node >>= \case
                                        Left err -> pure (Left err)
                                        Right overlay -> do
                                            rid <- newRequestId
                                            let req =
                                                    ContinueRequest
                                                        { crId = rid
                                                        , crTarget = if same then Nothing else Just slug
                                                        , crPrompt = if params.cnCompact then Nothing else params.cnPrompt
                                                        , crReason = if params.cnCompact then ContinueCompaction else ContinueApi
                                                        , crLive = False
                                                        }
                                            active <- readTVarIO live.lsRun
                                            elsewhere <- if isJust active then pure False else heldElsewhere runner sid
                                            let idle = not (isJust active || elsewhere)
                                            -- An idle session needs its agent to start the run that swaps.
                                            ready <- if idle then fmap (const ()) <$> sessionAgent runner live meta else pure (Right ())
                                            case ready of
                                                Left err -> pure (Left err)
                                                Right () ->
                                                    postContinue runner live req (PendingContinue noNarrowing overlay) >>= \case
                                                        Left _ -> pure $ Left $ MailboxRejected sid
                                                        Right ()
                                                            | idle -> startRun runner live UntilBlocked Map.empty sess meta
                                                            | otherwise -> pure (Right meta)
  where
    withPreparedKey prepare meta node =
        prepare >>= \case
            Left err -> pure (Left err)
            Right overlay ->
                missingLlmKey runner meta node >>= \case
                    [] -> pure (Right overlay)
                    missing -> pure (Left (MissingRequiredParams missing))

-- | Whether an agent's JSON config enables a given boolean option, looked
-- up by the session's recorded agent slug.
agentBoolOption :: SessionRunner -> SessionMeta -> (Base.Agent -> Maybe Bool) -> IO Bool
agentBoolOption runner meta field = do
    mNode <- either (const Nothing) Just <$> agentNodeFor runner meta
    pure $ fromMaybe False (mNode >>= field . osNodeConfig)

{- | Whether the given 'WakeOnKind' is in an agent's configured @wakeOn@
list (§5 "Scheduling rule"), defaulting to 'defaultWakeOn' when unset.
-}
agentWakesOn :: SessionRunner -> SessionMeta -> WakeOnKind -> IO Bool
agentWakesOn runner meta kind = do
    mNode <- either (const Nothing) Just <$> agentNodeFor runner meta
    let kinds = fromMaybe defaultWakeOn (mNode >>= Base.wakeOn . osNodeConfig)
    pure (kind `elem` kinds)

-------------------------------------------------------------------------------
-- Detached helpers: waking on mail, reporting back (todos/helper-call-modes.md §4)
-------------------------------------------------------------------------------

{- | Mail that may start a run on a session that has none (§4.4): a message
from another session, or a helper's report. A user's message starts one
when it is posted, and only what a run accepted and left unread comes here
('startingMessages'). Mail from a tool call or the system starts none.
-}
isWakingMail :: Sender -> MailBody -> Bool
isWakingMail from body = case (from, body) of
    (FromSession{}, AgentMessage{}) -> True
    (_, HelperReport{}) -> True
    _ -> False

{- | The user messages among unread mail that start a run on an idle session:
those posted for a run ('envStartsRun') that came too late for the last
receive point of the one that was going. Not those from before a request to
pause or stop, which was about them too.
-}
startingMessages :: [Envelope] -> [Envelope]
startingMessages unread = [e | e <- unread, e.envStartsRun, UserMessage{} <- [e.envBody], e.envSeq > lastStopIn unread]

-- | The sequence number of the last request to pause or stop in this mail, or 0.
lastStopIn :: [Envelope] -> Int
lastStopIn unread = maximum (0 : [e.envSeq | e <- unread, asksToStop e])

-- | Whether this mail asks the run to pause or to stop.
asksToStop :: Envelope -> Bool
asksToStop e = case e.envBody of
    Control msg -> msg `elem` [Pause, StopRun]
    _ -> False

-- | The mail 'wakeOnMail' is to look at.
data Waker
    = -- | 'isWakingMail', under the recipient's @wakeOn@.
      AgentMail
    | -- | 'startingMessages' with a higher sequence number than this one: that
      -- of the request to stop that the last run acted on, or 0.
      UserMessages Int

{- | Start a run on a session that has none and has unread mail that wakes
it (§4.4, the scheduling rule of @todos/session-mailbox.md@ §5). For
'AgentMail', the sender's kind, with the lineage ('senderWakeKindIn'), must
be in the recipient agent's @wakeOn@. An idle session gets its unread mail
as a new user turn, which is what its run then answers; a paused one also
needs @resumeOnAnyMail@. A session waiting on deferred calls, a failed one,
or one whose run another process holds, is left alone: the mail is queued.

'UserMessages' start a run on an idle session only, and whatever @wakeOn@
says: it is the run that the message would have started had it come a moment
later ('postMessage'), with the parameter values given with it. When that run
cannot start, the session's detail says why, as nobody waits for an answer.

One call starts at most one run, and a run folds in everything unread, so
a burst of mail costs one completion. Failures are traced, never thrown:
the mail was accepted, which is all its sender is owed.
-}
wakeOnMail :: SessionRunner -> [Waker] -> SessionId -> IO ()
wakeOnMail runner wakers sid = guarded runner $ withLive runner sid $ \live -> do
    active <- readTVarIO live.lsRun
    elsewhere <- if isJust active then pure False else heldElsewhere runner sid
    unless (isJust active || elsewhere) $
        loadLatest runner live >>= \case
            Just (sess, meta)
                | meta.smStatus `elem` [StatusIdle, StatusReady, StatusPaused] ->
                    sessionAgent runner live meta >>= \case
                        Left _ -> pure ()
                        Right agent -> for_ agent.ctxMailbox $ \mb -> do
                            when runner.srHost.hostCoordination.coEnabled mb.mbSync
                            unread <- atomically (mb.mbUnread sess.mailCursor)
                            agentMail <- filterM (wakes meta) [e | AgentMail <- wakers, e <- unread, isWakingMail e.envFrom e.envBody]
                            let messages = [e | UserMessages after <- wakers, meta.smStatus == StatusIdle, e <- startingMessages unread, e.envSeq > after]
                            -- What was given with mail that was read since is of no use any more.
                            given <- atomically $ stateTVar live.lsMessageParams $ \given ->
                                ( Map.unions [ps | e <- reverse messages, Just ps <- [Map.lookup e.envId given]]
                                , Map.restrictKeys given (Set.fromList (map (.envId) unread))
                                )
                            resumeOk <-
                                if meta.smStatus == StatusPaused
                                    then agentBoolOption runner meta Base.resumeOnAnyMail
                                    else pure True
                            when (not (null messages) || (not (null agentMail) && resumeOk)) $
                                start live agent sess meta given (not (null messages))
            _ -> pure ()
  where
    wakes :: SessionMeta -> Envelope -> IO Bool
    wakes meta e = do
        senderParent <- case e.envFrom of
            FromSession from _ -> (>>= (.smParent) . snd) <$> runner.srHost.hostBackend.sbLoadMeta from
            _ -> pure Nothing
        agentWakesOn runner meta (senderWakeKindIn (MailLineage meta.smSessionId meta.smParent senderParent) e.envFrom)

    start :: LiveSession -> RunnerAgent -> Session -> SessionMeta -> Map ParamName Aeson.Value -> Bool -> IO ()
    start live agent sess meta given forUser =
        sessionNodeFor runner live meta >>= \case
            Left err -> cannot live sess meta (runnerErrorMessage err)
            Right node | Left err <- atExpected meta.smExpected node -> noteMismatch runner live sess meta err
            Right node ->
                prepared live node given >>= \case
                    Left err -> cannot live sess meta (runnerErrorMessage err)
                    Right overlay -> missingRequired runner meta node agent overlay >>= \missing -> case () of
                      _
                        | not (null missing) -> cannot live sess meta ("params_required: " <> Text.intercalate ", " missing)
                        | meta.smStatus == StatusIdle || null sess.turns ->
                            -- Nothing is pending: the mail is the next user turn.
                            mailTurn agent sess >>= \case
                                Nothing -> pure ()
                                Just sess' ->
                                    store runner live meta sess' StatusReady Nothing >>= \case
                                        Left _ -> pure ()
                                        Right meta' ->
                                            startRun runner live UntilBlocked overlay sess' meta' >>= \case
                                                Left err | refused err -> cannot live sess' meta' (runnerErrorMessage err)
                                                _ -> pure ()
                        -- A turn is pending already: the run's own receive
                        -- points fold the mail in.
                        | otherwise -> void $ startRun runner live UntilBlocked overlay sess meta
      where
        -- Values the session's agent does not take were never looked at while
        -- the session was busy: the message does without them.
        prepared l node ps =
            prepareParams runner l node ps >>= \case
                Left _ | not (Map.null ps) -> prepareParams runner l node Map.empty
                result -> pure result

        -- Another process, or another writer, has the session: it is going.
        refused = \case
            RunInProgress{} -> False
            Conflict{} -> False
            _ -> True

        cannot l s m why = when (forUser && m.smStatusDetail /= Just why) $ void $ store runner l m s m.smStatus (Just why)

    mailTurn :: RunnerAgent -> Session -> IO (Maybe Session)
    mailTurn agent sess = do
        (sess1, envelopes) <- receiveMailForTurn agent False sess
        case mailQuery envelopes of
            Nothing -> pure Nothing
            Just query -> do
                sPrompt <- agent.sysPrompt
                sTools <- agent.sysTools
                tid <- newTurnId
                let turn = UserTurn (UserTurnContent sPrompt sTools (Just query) [] envelopes) Nothing
                pure $ Just sess1{turns = turn : sess1.turns, turnId = tid}

{- | Tell the parent of a detached helper that one of its runs stopped
(§4.5): 'HelperReport' mail with the status and, when the run ended on a
final answer, that answer (or the failure's detail). Nothing is sent for a
session that is not a detached helper, for a reference with @"report":
"none"@, or for a run that stopped paused, on deferred calls, or with more
to do (a client stepping it one step at a time) unless it was cancelled:
then the parent is told it stopped. The report
counts as @child@ mail for the parent's @wakeOn@. When the parent's mailbox
refuses it (full, or the hop limit is reached) the report is dropped and
traced: the answer stays in the helper's session.

Not to be called under the helper's lock holder's parent lock: it sends
through 'serverMailRouter', which may start a run on the parent.
-}
reportRunStopped :: SessionRunner -> SessionId -> Bool -> IO ()
reportRunStopped runner sid cancelled = guarded runner $
    getSession runner sid >>= \case
        Just (sess, meta)
            | meta.smRelation == Just RelationDetached
            , Just parent <- meta.smParent
            , maybe ReportFinal (.hciReport) meta.smHelperCall == ReportFinal
            , meta.smStatus `elem` ([StatusIdle, StatusFailed] <> [StatusReady | cancelled]) -> do
                let answer = case meta.smStatus of
                        StatusIdle -> truncateHelperAnswer sid <$> lastAnswer sess
                        StatusFailed -> meta.smStatusDetail
                        _ -> Nothing
                    outgoing =
                        Outgoing
                            { outId = Nothing
                            , outStartsRun = False
                            , outFrom = FromSession sid meta.smAgent
                            , outPriority = Normal
                            , outHops = runMailHops sess
                            , outBody = HelperReport sid meta.smStatus answer
                            }
                (serverMailRouter runner).mrLookup parent >>= \case
                    Nothing -> dropped parent "the parent session is gone"
                    Just (_, mb) ->
                        mb.mbSend outgoing >>= \case
                            Right _ -> pure ()
                            Left err -> dropped parent (Text.pack (show err))
        _ -> pure ()
  where
    dropped parent reason = runTracer runner.srHost.hostTracer $ HostHelperReportDropped sid parent reason

-- | The text of a session's most recent answer: its newest 'LlmTurn' that has some.
lastAnswer :: Session -> Maybe Text
lastAnswer sess =
    case [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText], not (Text.null txt)] of
        (txt : _) -> Just txt
        [] -> Nothing

{- | What follows a run's end, outside the session's lock: the report to the
parent of a detached helper, and a look at the mail of these kinds that
arrived after the run's last receive point. That is mail from other
sessions, and a user's messages: they were accepted for the run, which did
not read them.
-}
afterRunStopped :: SessionRunner -> SessionId -> Bool -> [Waker] -> IO ()
afterRunStopped runner sid cancelled wakers = do
    -- @todos/session-sandbox.md@ §5: the idle timer starts again.
    for_ runner.srHost.hostSandbox $ \mgr -> guarded runner $ do
        Sandbox.armIdle mgr sid
        Metering.askFlush mgr.smMetering sid
    reportRunStopped runner sid cancelled
    unless (null wakers) $ do
        awaited <- lookupLive runner sid >>= maybe (pure False) (readTVarIO . (.lsAwaited))
        wakeOnMail runner (if awaited then [w | w@AgentMail <- wakers] else wakers) sid

{- | Every tracked call visible in the head turn, if it is a
'PartialUserTurn' -- the only turn shape that still carries per-call state
(a finalized 'UserTurn' has already folded each call into a plain
@userToolResponses@ pair, with no 'ToolCallState' left to diff against).
-}
headTrackedCalls :: Session -> Map.Map ToolCallId (Text, ToolCallState)
headTrackedCalls sess = case take 1 sess.turns of
    [PartialUserTurn partial _] ->
        Map.fromList [(tc.tcId, (llmToolCallName tc.tcCall, tc.tcState)) | tc <- partial.pTrackedToolCalls]
    _ -> Map.empty

{- | Emit 'ToolCallStarted' \/ 'ToolCallCompleted' for whatever changed
between the turn the step started with and the turn it produced (§7).

Only observes calls while the head turn stays a 'PartialUserTurn': a call
that starts and reaches a final state within the same step, ending in a
finalized 'UserTurn', is not caught here (its 'ToolCallState' is gone by
the time this compares 'before'\/'after') -- an accepted gap, since such a
call was never visible to anything waiting on 'tool.started' either. A call
still 'Running' before this step whose turn is fully finalized after it is
reported 'ToolCallCompleted' with @succeeded = True@: the exact
success\/failure only survives in @userToolResponses@, keyed by
'LlmToolCall' rather than 'ToolCallId', which is not worth walking for an
event that is informational rather than authoritative (the stored session
and 'get-tool-call-status' remain the source of truth).
-}
emitToolCallEvents :: SessionRunner -> SessionId -> Session -> Session -> IO ()
emitToolCallEvents runner sid before after = do
    forM_ (Map.toList afterCalls) $ \(callId, (toolName, state)) ->
        when (state == Running && not (wasRunning callId)) $
            emit runner sid (ToolCallStarted callId toolName)
    forM_ (Map.toList beforeCalls) $ \(callId, (toolName, state)) ->
        when (state == Running) $ case Map.lookup callId afterCalls of
            Just (_, Completed) -> emit runner sid (ToolCallCompleted callId toolName True)
            Just (_, Failed) -> emit runner sid (ToolCallCompleted callId toolName False)
            Just (_, Running) -> pure ()
            Just (_, Ready) -> pure ()
            Just (_, Deferred) -> pure ()
            Nothing -> emit runner sid (ToolCallCompleted callId toolName True)
  where
    beforeCalls = headTrackedCalls before
    afterCalls = headTrackedCalls after
    wasRunning callId = case Map.lookup callId beforeCalls of
        Just (_, Running) -> True
        _ -> False

{- | Apply unread 'ContinuationResult' mail to the latest version, before this
iteration's blocked-on-deferred-calls check (under the lock).

@completeCall@ posts a deferred call's external result as mail rather than
writing it to a runner-private queue (a Phase 3 follow-up to
@todos/session-mailbox.md@: "'autoResume' becomes 'post
`ContinuationResult`'", 'lsInbox' is gone). This still has to run here,
ahead of 'runStepM', rather than only relying on the ordinary R1 receive
point inside the step: a session blocked on deferred calls never reaches R1
at all if 'isBlockedOnDeferredCalls' below still sees it as blocked, so the
result would sit applied-but-invisible in the mailbox forever. Mirrors
'applyControlMail': the cursor only advances when the whole unread batch is
'ContinuationResult' mail, so mail mixed in with something else is left for
the step's own R1 to render\/consume\/advance past as usual.
-}
applyInbox :: SessionRunner -> RunnerAgent -> LiveSession -> IO (Session, SessionMeta)
applyInbox runner agent live = do
    (sess, meta) <- latestOrThrow live
    case agent.ctxMailbox of
        Nothing -> pure (sess, meta)
        Just mb -> do
            envelopes <- atomically (mbUnread mb sess.mailCursor)
            let results = [e | e <- envelopes, ContinuationResult{} <- [e.envBody]]
            if null results
                then pure (sess, meta)
                else do
                    woken <- applyContinuationMail agent results sess
                    -- A result whose script ended meanwhile is no call's any more: the
                    -- cursor stays before it, so that the model reads it as mail.
                    let wanted = [token | v <- pendingDeferredCalls sess, Just token <- [v.dcvToken]]
                        allResults = length results == length envelopes && and [token `elem` wanted | e <- results, ContinuationResult token _ <- [e.envBody]]
                        woken' = if allResults then woken{mailCursor = maximum (map (.envSeq) results)} else woken
                    meta' <- storeOrThrow runner live meta woken' StatusRunning
                    keepScripts live woken'
                    pure (woken', meta')

latestOrThrow :: LiveSession -> IO (Session, SessionMeta)
latestOrThrow live =
    readTVarIO live.lsLatest >>= maybe (throwIO $ userError "runner: session state missing") pure

{- | The mailbox to post to for a given session: the live agent's own
'ctxMailbox' when this process is actively running or holding it (so a
post lands in the same in-memory 'TVar' an active run reads, not a second,
separately-hydrated durable mailbox -- the same live-vs-durable distinction
'serverMailRouter' has to get right), otherwise a fresh durable mailbox
opened directly from the store, or 'Nothing' for a session this host
doesn't know about at all.
-}
sessionMailbox :: SessionRunner -> SessionId -> IO (Maybe Mailbox)
sessionMailbox runner sid = do
    mLive <- lookupLive runner sid
    mAgentMailbox <- case mLive of
        Nothing -> pure Nothing
        Just live -> do
            mAgent <- readTVarIO live.lsAgent
            pure (mAgent >>= \a -> a.ctxMailbox)
    case mAgentMailbox of
        Just mb -> pure (Just mb)
        Nothing ->
            runner.srHost.hostBackend.sbLoadMeta sid >>= \case
                Nothing -> pure Nothing
                Just (sess, _) -> do
                    mb <- newDurableMailbox runner.srHost.hostMail sid
                    mb.mbMarkRead sess.mailCursor
                    pure (Just mb)

-- | Record a failed run: the last stored version, marked failed.
failRun :: SessionRunner -> LiveSession -> FailureCause -> Text -> IO ()
failRun runner live cause reason = do
    ours <- withMVar live.lsLock $ \_ -> do
        ours <- stillHoldsRun runner live.lsSessionId
        if ours
            then do
                loaded <- loadLatest runner live
                for_ loaded $ \(sess, meta) ->
                    void $ storeStopped runner live meta sess StatusFailed (Just reason) (Just cause)
                atomically $ writeTVar live.lsRun Nothing
                releaseRun runner live.lsSessionId
                emit runner live.lsSessionId $ SessionFailed reason (Just cause)
                emit runner live.lsSessionId $ RunStopped StatusFailed
            else -- Another process took the session over: what failed here is its
            -- write meeting ours. The session is theirs, so nothing is stored.
                stopLocally runner live
        pure ours
    -- A detached helper's failure is reported to its parent with its detail.
    when ours $ afterRunStopped runner live.lsSessionId False []

-------------------------------------------------------------------------------
-- Budgets (todos/buckette-integration.md)
-------------------------------------------------------------------------------

-- | The key of a session's run in the budget's table of open runs.
budgetKey :: SessionId -> Text
budgetKey = budgetSessionKey . sessionIdToConversationId

{- | A session's @budget@ object for its JSON (@todos/buckette-integration.md@
§9): class, held and used per dimension, the share its caller gave it, the
last refusal. 'Nothing' without buckette or when it has none of those.

On a server that takes the budgets of sessions it always is there, and
@counted@ says whether the use of the session's own runs is reported; if not,
@reason@ says why.
-}
sessionBudgetJSON :: SessionRunner -> SessionMeta -> IO (Maybe Aeson.Value)
sessionBudgetJSON runner meta = do
    -- One that is not in memory is not known by its id.
    env <- if isJust meta.smBudget then memberEnv else getBudgetEnvFor key
    amounts <- maybe (pure Nothing) (\e -> Budget.sessionBudgetView e True key) env
    shared <- maybe (pure False) (\e -> isJust <$> Budget.lookupShare e key) env
    agentBudget <- either (const False) (isJust . Base.budget . osNodeConfig) <$> agentNodeFor runner meta
    container <- maybe (pure Nothing) (\mgr -> Metering.waiting mgr.smMetering meta.smSessionId) runner.srHost.hostSandbox
    let fields = containerField <> case amounts of
            Just (Aeson.Object o) -> o
            _ -> KeyMap.empty
        containerField = maybe KeyMap.empty (\(secs, gbHours) -> KeyMap.singleton "container_waiting" (Aeson.object ["seconds" Aeson..= secs, "disk_gb_hours" Aeson..= gbHours])) container
        byAgent = agentBudget || shared
        whether counts = if counts then ["counted" .= True] else ["counted" .= False, "reason" .= ("agent_without_budget" :: Text)]
        answer pairs = Just (Aeson.Object (KeyMap.fromList pairs <> fields))
    case meta.smBudget of
        Just b -> answer . (whether (byAgent || isJust b.sbReport) <>) <$> accountView key b
        Nothing
            | isNothing runner.srHost.hostSessionBudgets -> pure (if KeyMap.null containerField then amounts else Just (Aeson.Object fields))
            | isNothing env -> pure (answer ["counted" .= False, "reason" .= ("no_budget" :: Text)])
            | otherwise -> pure (answer (("source" .= ("server" :: Text)) : whether byAgent))
  where
    key = budgetKey meta.smSessionId
    memberEnv = do
        live <- lookupLive runner meta.smSessionId
        if isJust live then getBudgetEnvFor key else pure Nothing

-- | The code and the message of a refused budget.
budgetRefusal :: Text -> Text -> Either RunnerError a
budgetRefusal code msg = Left (SessionBudgetRefused code msg)

{- | The budget a request asks for, next to the one the session has. Only the
key of a session's budget changes. The address is the server's owner's choice:
nothing is sent to another one.
-}
askedBudget :: Maybe SessionBudgets -> Text -> Maybe SessionBudget -> BudgetAsk -> Either RunnerError SessionBudget
askedBudget server sid current asked = case server of
    Nothing -> budgetRefusal "budget_not_accepted" "this server takes no budget from a session (it was started without --session-budget-url)"
    Just s
        | Just url <- asked.baUrl, url /= s.sbsUrl -> budgetRefusal "budget_address_refused" ("this server reports the budgets of sessions to " <> s.sbsUrl <> " only, not to " <> url <> "; nothing was sent there")
        | Just b <- current, b.sbUrl == s.sbsUrl ->
            if maybe True (== b.sbBucket) asked.baBucket && maybe True (== b.sbLabels) asked.baLabels
                then Right b
                else budgetRefusal "budget_fixed" "the session's bucket and labels stay as they were first given; only the key may change"
        | isNothing asked.baBucket -> budgetRefusal "invalid_budget" "budget: bucket is needed, the session has none yet"
        | isNothing asked.baKey -> budgetRefusal "invalid_budget" "budget: key is needed with a new bucket"
        | otherwise -> Right (SessionBudget s.sbsUrl (fromMaybe "" asked.baBucket) (fromMaybe Map.empty asked.baLabels) sid Nothing)

{- | Give a session its budget, or its budget a new key, whether or not it
runs. The first time, or where its old address is not this server's any more,
it has to be idle: a run has one budget.
-}
bringBudget :: SessionRunner -> SessionId -> BudgetAsk -> IO (Either RunnerError SessionMeta)
bringBudget runner sid asked =
    unlessArchive runner sid $ withLive runner sid $ \live ->
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (_, meta) -> case askedBudget server key meta.smBudget asked of
                Left err -> pure (Left err)
                Right b
                    | meta.smBudget == Just b -> Right meta <$ give b
                    | otherwise -> withIdle runner live $ \sess now ->
                        store runner live now{smBudget = Just b} sess now.smStatus now.smStatusDetail >>= \case
                            Left conflict -> pure (Left (Conflict conflict))
                            Right meta' -> Right meta' <$ give b
  where
    server = runner.srHost.hostSessionBudgets
    key = budgetKey sid
    give b = do
        joinBudget server key b
        for_ asked.baKey (giveBudgetKey key)
        for_ runner.srHost.hostSandbox $ \mgr -> Metering.askFlush mgr.smMetering sid

{- | Refuse what would start a run of a session whose budget has no key here,
before anything is kept of it. The key went with a restart or a long idle time.
-}
withBudgetKey :: SessionRunner -> Bool -> SessionId -> IO (Either RunnerError a) -> IO (Either RunnerError a)
withBudgetKey runner starts sid act
    | not starts = act
    | otherwise =
        runner.srHost.hostBackend.sbLoadMeta sid >>= \case
            Just (_, meta) | Just b <- meta.smBudget -> do
                -- In memory first: a helper's account may be there with its key.
                withLive runner sid $ \_ -> pure ()
                budgetReady runner sid b >>= either (pure . Left) (const act)
            _ -> act

budgetReady :: SessionRunner -> SessionId -> SessionBudget -> IO (Either RunnerError ())
budgetReady runner sid b = case runner.srHost.hostSessionBudgets of
    Nothing -> pure $ budgetRefusal "budget_not_accepted" "the session has a budget of its own, and this server takes none (it was started without --session-budget-url)"
    Just s
        | s.sbsUrl /= b.sbUrl -> pure $ budgetRefusal "budget_address_refused" ("the session's budget is at an address this server does not report to any more (now: " <> s.sbsUrl <> "): bring one with a bucket and a key")
        | otherwise -> do
            held <- hasBudgetKey (budgetKey sid)
            pure $ if held then Right () else budgetRefusal "budget_key_required" "the session's budget has no key here (it is in the server's memory only: after a restart, a long idle time or a fork, send it again in \"budget\")"

{- | Settle the session's run hold, however the run ended (§4.3). Nothing
happens without buckette, or for a session that holds nothing.
-}
settleBudget :: SessionId -> Text -> IO ()
settleBudget sid why = getBudgetEnvFor (budgetKey sid) >>= mapM_ (\env -> void (Budget.endRun env (budgetKey sid) why))

-- | The refusal a @degrade@ wrap-up ended the session's run with, if any.
budgetRunRefusal :: SessionId -> IO (Maybe Budget.Refusal)
budgetRunRefusal sid = do
    limited <- RunLimits.runRefusal (budgetKey sid)
    refused <- getBudgetEnvFor (budgetKey sid) >>= maybe (pure Nothing) (\env -> Budget.runRefusal env (budgetKey sid))
    pure (limited <|> refused)

{- | Whether a session's last run is over, from its stored status: it gave its
answer, failed, or was stopped by the budget or by a limit of its agent.
-}
lastRunEnded :: SessionMeta -> Bool
lastRunEnded meta = case meta.smStatus of
    StatusIdle -> True
    StatusFailed -> True
    StatusPaused -> maybe False ("budget_" `Text.isPrefixOf`) meta.smStatusDetail
    _ -> False

-- | The @budget.refused@ event (§4.4): why, what was short, when it could work.
budgetRefusedEvent :: Budget.Refusal -> EventBody
budgetRefusedEvent r =
    BudgetEvent "refused" $
        KeyMap.fromList $
            [ "reason" .= Budget.refusalCode r
            , "message" .= Budget.refusalMessage r
            , "action" .= refusalActionText r.rfAction
            , "stage" .= (if r.rfStage == Budget.AtStart then "at_start" else "mid_run" :: Text)
            , "shortfall" .= r.rfShort
            , "needs_decision" .= (r.rfAction == ActAsk)
            ]
                <> ["eta_seconds" .= secs | Just secs <- [r.rfEta >>= etaSeconds]]

{- | The budget refused the run before a completion (§4.4): the session is
stored 'StatusPaused' with the reason, exactly as it was, and its hold
settled. A later resume asks again; under @ask@, the event says a decision
is needed ('decideBudget').
-}
budgetStopRun :: SessionRunner -> LiveSession -> Budget.Refusal -> IO ()
budgetStopRun runner live refusal = do
    ours <- withMVar live.lsLock $ \_ -> do
        ours <- stillHoldsRun runner live.lsSessionId
        if ours
            then do
                loaded <- loadLatest runner live
                for_ loaded $ \(sess, meta) ->
                    void $ storeStopped runner live meta sess StatusPaused (Just (Budget.refusalMessage refusal)) (Just (failureCause BudgetRefusedCause))
                void $ RunLimits.endRun (budgetKey live.lsSessionId)
                atomically $ writeTVar live.lsRun Nothing
                releaseRun runner live.lsSessionId
                emit runner live.lsSessionId $ budgetRefusedEvent refusal
                emit runner live.lsSessionId $ RunStopped StatusPaused
            else stopLocally runner live
        pure ours
    settleBudget live.lsSessionId (Budget.refusalCode refusal)
    when ours $ afterRunStopped runner live.lsSessionId False []

{- | A decision about a run the budget paused under @ask@ (§4.4): retry
(resume), run unreserved for N turns (recorded, then resume), or stop
(stay paused). The author is the client's owner, when there is one.
-}
decideBudget :: SessionRunner -> SessionId -> Maybe Text -> Budget.Decision -> IO (Either RunnerError SessionMeta)
decideBudget runner sid author decision = withBudgetKey runner (decision /= Budget.DecideStop) sid $
    getBudgetEnvFor (budgetKey sid) >>= \case
        Nothing -> pure (Left (BudgetNotConfigured sid))
        Just env -> do
            Budget.decide env (budgetKey sid) author decision
            emit runner sid $
                BudgetEvent "decision" $
                    KeyMap.fromList $
                        ["decision" .= decisionText decision]
                            <> ["author" .= a | Just a <- [author]]
            case decision of
                Budget.DecideStop -> maybe (Left (UnknownSession sid)) (Right . snd) <$> getSession runner sid
                _ -> resume runner sid UntilBlocked Map.empty
  where
    decisionText = \case
        Budget.DecideRetry -> "retry" :: Text
        Budget.DecideUnreserved n -> "unreserved:" <> Text.pack (show n)
        Budget.DecideStop -> "stop"

-------------------------------------------------------------------------------
-- Operations
-------------------------------------------------------------------------------

-- | Create a session for an agent with a first message, and start a run
-- unless the mode is 'Nothing'. A convenience over 'createSessionAs' for
-- the common case; see it (and 'createSessionAsWithParent') for a session
-- with no first message (G2).
createSession :: SessionRunner -> Text -> NewMessage -> Maybe RunMode -> IO (Either RunnerError SessionMeta)
createSession runner slug message mode = createSessionAs runner Nothing slug (Just message) mode Map.empty

{- | Like 'createSession', for an owner, with caller-supplied parameter
values. 'Nothing' for the message (G2, @todos/os-as-standalone-server.md@
Design §1) creates an idle session with no turn at all: no LLM call, no
'RunMode' honoured (a run needs something to step), just a fresh
'SessionMeta' at 'StatusReady', ready for a later 'postMessage' or 'resume'.
-}
createSessionAs :: SessionRunner -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
createSessionAs runner owner slug message mode supplied =
    createSessionAsWithParent runner Nothing owner slug message mode supplied

{- | Create a session as a child (in lineage only, not call\/return -- see
'spawnSession') of another one (@todos/session-mailbox.md@, Phase 4, §5).
Shared by 'createSessionAs' (no parent) and 'spawnSession' (a parent, and
never a run mode -- a spawned session always starts running and answers by
mail, not by handing its final result back to the caller).
-}
createSessionAsWithParent :: SessionRunner -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
createSessionAsWithParent runner parent owner slug message mode supplied =
    createSessionSecured runner parent owner slug message mode supplied noSecurity

{- | 'createSessionAsWithParent' with the delegation controls of
@todos/tool-partial-application.md@ §5.1: whether the session is sealed, and
the digest of the session token minted for it (the token itself is never
seen here). Recorded with the session from its very first version.
-}
createSessionSecured :: SessionRunner -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> IO (Either RunnerError SessionMeta)
createSessionSecured runner parent owner slug message mode supplied security =
    createSessionWithTools runner parent owner slug message mode supplied security []

{- | 'createSessionSecured' with tools declared for this one session, on top
of the agent's own (@POST \/v1\/sessions@ @tools@): schema-only tools
('Base.DeclaredToolSpec') whose calls are always deferred, like a
@DeclaredToolbox@'s. They are recorded with the session ('smTools'), so a
host that rebuilds its agent (after a restart, an eviction, an agent
update) adds them again, and a fork inherits them. A name the agent's
tools already have, or one declared twice, is refused ('ToolNameClash').
-}
createSessionWithTools :: SessionRunner -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> IO (Either RunnerError SessionMeta)
createSessionWithTools runner parent owner slug message mode supplied security tools =
    createSessionWithTemplate runner parent owner slug message mode supplied security tools Map.empty

{- | 'createSessionWithTools' with the values of the parameters the agent's
@.tramaj@ template reads and the operator did not supply
(@POST \/v1\/sessions@ @template_params@, see 'TemplateAgent'): the
template is evaluated with them, as @--set-json@ would pass them, and they
are pinned on the session ('smTemplateParams'), so that a restart, an
eviction or a fork rebuilds the same agent. Refused for an agent that is
not such a template (@unknown_template_params@), and for a template
without all of them (@template_params_required@).
-}
createSessionWithTemplate :: SessionRunner -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
createSessionWithTemplate runner parent owner slug message mode supplied security tools templateValues =
    createSessionWithNarrow runner parent owner slug message mode supplied security tools templateValues Nothing

{- | 'createSessionWithTemplate' for a session that goes without some of its
agent's tools, and whose agent is told something more (@narrow@ on
@POST \/v1\/sessions@, "System.Agents.Session.Narrow"). Only for an agent
whose file sets @sessionNarrowing@ (@narrowing_not_allowed@). A name that is
no tool of the agent, its helpers or the session is refused
(@unknown_tools@), see 'unknownToolNames'. Fixed for the session's life. A
session created under a parent also goes without what the parent does.
-}
createSessionWithNarrow :: SessionRunner -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> Map ParamName Aeson.Value -> Maybe SessionNarrow -> IO (Either RunnerError SessionMeta)
createSessionWithNarrow runner parent owner slug message mode supplied security tools templateValues requested =
    createSessionOnSandboxOf runner Nothing parent owner slug message mode supplied security tools templateValues requested

{- | 'createSessionWithNarrow' for a session whose sandbox starts with a copy
of the files of the given one's, as they are now (@sandbox_from@ on
@POST \/v1\/sessions@, 'Sandbox.startRecordFrom'). Nothing else comes from that
session: not its conversation, its parameters, its keys or its tools. It is no
parent of the new one, either may be deleted without the other, and any number
of sessions may start from it.

The caller checks that the one who asks may see that session. One that is
unknown is 'UnknownSession'. Under a parent, which would share its sandbox, the
session still gets its own.
-}
createSessionOnSandboxOf :: SessionRunner -> Maybe SessionId -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> Map ParamName Aeson.Value -> Maybe SessionNarrow -> IO (Either RunnerError SessionMeta)
createSessionOnSandboxOf runner = createSessionExpecting runner Nothing

{- | 'createSessionOnSandboxOf', for a session that is to call its model at
this address and no other ("System.Agents.ExpectedAddress"): with an agent
that would call another one, nothing is created.
-}
createSessionExpecting :: SessionRunner -> Maybe ModelAddress -> Maybe SessionId -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> Map ParamName Aeson.Value -> Maybe SessionNarrow -> IO (Either RunnerError SessionMeta)
createSessionExpecting runner = createSessionBringing runner Nothing

{- | 'createSessionExpecting', for a session that brings its budget
("System.Agents.SessionBudget"). Under a parent that has one, and without one
of its own, it spends from the parent's.
-}
createSessionBringing :: SessionRunner -> Maybe BudgetAsk -> Maybe ModelAddress -> Maybe SessionId -> Maybe SessionId -> Maybe Text -> Text -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> SessionSecurity -> [Base.DeclaredToolSpec] -> Map ParamName Aeson.Value -> Maybe SessionNarrow -> IO (Either RunnerError SessionMeta)
createSessionBringing runner brings address sandboxFrom parent owner slug message mode supplied security tools templateValues requested = do
  sid <- newSessionId
  inheritedBudget <- maybe (pure Nothing) (fmap (>>= (.smBudget) . snd) . runner.srHost.hostBackend.sbLoadMeta) parent
  let resolveRoot =
        checkClosedTemplateValues runner slug templateValues >>= \case
            Left err -> pure (Left err)
            Right () ->
                rootNodeFor runner slug templateValues >>= \case
                    Left err -> pure (Left err)
                    -- Its version, before anything can take it out of service.
                    Right node -> pinNode runner sid slug node >>= \kept -> if kept then pure (Right node) else resolveRoot
      orUnpin act = (act `onException` unpinExcept runner sid Nothing) >>= \result -> do
        when (notCreated result) $ unpinExcept runner sid Nothing
        pure result
      expected = maybe id expectAddress address noExpected
      parentBudget = (\b -> b{sbReport = Nothing}) <$> inheritedBudget
      -- The parent's, unless what is brought is another one.
      fromParent :: BudgetAsk -> Maybe SessionBudget
      fromParent asked = parentBudget >>= \b -> if maybe True (== b.sbBucket) asked.baBucket && maybe True (== b.sbLabels) asked.baLabels then Just b else Nothing
      budget = maybe (Right parentBudget) (\asked -> Just <$> askedBudget runner.srHost.hostSessionBudgets (budgetKey sid) (fromParent asked) asked) brings
      withBudget act = case budget of
        Left err -> pure (Left err)
        Right Nothing -> act
        Right (Just b) -> do
            joinBudget runner.srHost.hostSessionBudgets (budgetKey sid) b
            for_ (brings >>= (.baKey)) $ giveBudgetKey (budgetKey sid)
            ready <- if isJust message && isJust mode then budgetReady runner sid b else pure (Right ())
            result <- either (pure . Left) (const act) ready `onException` leaveBudget (budgetKey sid)
            result <$ when (notCreated result) (leaveBudget (budgetKey sid))
  withBudget $ orUnpin $ resolveRoot >>= \case
        Left err -> pure $ Left err
        Right node | Left err <- atExpected expected node -> pure (Left err)
        Right node ->
            sessionToolClashes node tools >>= \case
                clashes@(_ : _) -> pure $ Left $ ToolNameClash clashes
                [] -> narrowFor node >>= \case
                  Left err -> pure $ Left err
                  Right narrow -> do
                    -- A session a client creates under a parent is a session
                    -- of its own next to it (@todos/helper-call-modes.md@
                    -- §7.1): detached, and silent, since nothing asked for
                    -- its answers.
                    let base = plainOrigin{soTemplateParams = templateValues, soSandboxFrom = sandboxFrom, soExpected = expected, soBudget = either (const Nothing) id budget}
                        origin = case parent of
                            Nothing | isNoNarrow narrow -> base
                            Nothing -> base{soHelperCall = Just (helperCallInfo noNarrowing{snSession = narrow})}
                            Just _ ->
                                base
                                    { soRelation = Just RelationDetached
                                    , soHelperCall = Just (helperCallInfo noNarrowing{snReport = ReportNone, snSession = narrow})
                                    }
                    createSessionForNodeAt runner sid parent owner slug node origin security tools message mode supplied
  where
    narrowFor :: OSAgentNode -> IO (Either RunnerError SessionNarrow)
    narrowFor node = do
        inherited <- case parent of
            Nothing -> pure (Right noSessionNarrow)
            Just parentSid ->
                runner.srHost.hostBackend.sbLoadMeta parentSid >>= \case
                    Nothing -> pure (Right noSessionNarrow)
                    Just (_, meta) -> pure $ maybe (Left (NarrowingLost parentSid)) (Right . onlyRemovals) (sessionNarrowOf meta)
        case (inherited, requested) of
            (Left err, _) -> pure (Left err)
            (Right above, Nothing) -> pure (Right above)
            (Right above, Just asked)
                | Base.sessionNarrowing node.osNodeConfig /= Just True -> pure $ Left $ NarrowingNotAllowed slug
                | Just why <- narrowRequestProblem asked -> pure $ Left $ InvalidNarrow why
                | otherwise ->
                    unknownToolNames node tools asked.narrowWithoutTools >>= \case
                        unknown@(_ : _) -> pure $ Left $ UnknownTools unknown
                        [] -> pure $ Right (asked{narrowAgent = slug <$ asked.narrowInstructions} <> above)

{- | The names that are no tool a session of the agent could have: not one of
the agent's own, of a helper's at any depth, of the session's own, or one
that is made for a session (the toolgroup tools, @io_message_parent@).

An MCP server lists its tools when the agent is loaded. A name with the
prefix of one of these agents' servers is no mistake when the server lists it
by now, or cannot say (it is down, or has listed nothing): it is accepted,
and the tool stays removed when the agent gets it later.
-}
unknownToolNames :: OSAgentNode -> [Base.DeclaredToolSpec] -> [Text] -> IO [Text]
unknownToolNames _ _ [] = pure []
unknownToolNames root tools names = do
    let nodes = Map.elems (below Map.empty root)
    registered <- concat <$> mapM (readTVarIO . osNodeTools) nodes
    servers <- concat <$> mapM (readTVarIO . osNodeMcpServers) nodes
    later <- forM servers $ \box -> do
        listed <- readTVarIO box.toolsList
        -- A server run in each session's sandbox has no connection here to be up.
        ended <- if isJust box.sessionResolver then pure False else isJust <$> poll box.job
        pure $ \wanted -> ("mcp_" <> box.name <> "_") `Text.isPrefixOf` wanted && (ended || null listed || wanted `elem` map (getToolName . mcp2LLMName box) listed)
    let known =
            Set.fromList $
                [getToolName r.declareTool.toolDescriptionName | r <- Helpers.messageParentTool : registered]
                    <> map (.declaredToolName) tools
                    <> [n | any (isJust . (.toolActivation)) registered, n <- ["meta_activate_tool", "meta_deactivate_tool", "meta_discover_tools"]]
    pure [n | n <- names, n `Set.notMember` known, not (any ($ n) later)]
  where
    -- Helpers may call each other in a circle.
    below :: Map Text OSAgentNode -> OSAgentNode -> Map Text OSAgentNode
    below seen node
        | Map.member (Base.slug node.osNodeConfig) seen = seen
        | otherwise = foldl below (Map.insert (Base.slug node.osNodeConfig) node seen) node.osNodeChildren

{- | Change a session's delegation controls (e.g. revoke its session token)
at any time, also while a run is active: the new value is stored with a
compare-and-store on the session's current version (retried a few times when
the run stores in between), and the run's own next store carries it on, since
it starts from the latest stored version.
-}
updateSessionSecurity :: SessionRunner -> SessionId -> (SessionSecurity -> SessionSecurity) -> IO (Either RunnerError SessionMeta)
updateSessionSecurity runner sid change =
    withLive runner sid $ \live -> attempt live (3 :: Int)
  where
    attempt live n =
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (sess, meta) ->
                store runner live meta{smSecurity = change meta.smSecurity} sess meta.smStatus meta.smStatusDetail >>= \case
                    Right meta' -> pure (Right meta')
                    Left conflict
                        | n > 1 -> attempt live (n - 1)
                        | otherwise -> pure (Left (Conflict conflict))

{- | How a new session comes to be, beyond its agent and its parent
(@todos/helper-call-modes.md@ §4.6, §7.1).
-}
data SessionOrigin = SessionOrigin
    { soRelation :: Maybe SessionRelation
    -- ^ Its relation to its parent, recorded with it.
    , soHelperCall :: Maybe HelperCallInfo
    -- ^ What the helper call that creates it adds, as stored with the session.
    , soAdjust :: Maybe (RunnerAgent -> RunnerAgent)
    -- ^ The call's narrowing, applied to the built agent.
    , soTemplateParams :: Map ParamName Aeson.Value
    -- ^ The values its agent's template was evaluated with ('smTemplateParams').
    , soSandboxFrom :: Maybe SessionId
    -- ^ The session whose sandbox's files its own starts with.
    , soExpected :: Expected
    -- ^ The address it is to call its model at ('smExpected').
    , soBudget :: Maybe SessionBudget
    -- ^ The budget it or its caller brought ('smBudget').
    }

-- | A session nothing narrows and with no recorded relation.
plainOrigin :: SessionOrigin
plainOrigin = SessionOrigin Nothing Nothing Nothing Map.empty Nothing noExpected Nothing

{- | Like 'createSessionSecured', given an already-resolved 'OSAgentNode'
instead of a slug to look up on the host's root registry, a session id
chosen by the caller (a detached helper's first message names its own
session), and the session's origin. A @prompt_agent_\<slug\>@ call already
has the exact (possibly narrowed) node it wants to run in hand, and must not
go through 'lookupAgent', which only knows about root-registered agents, not
a caller's own declared helpers (@todos/os-as-standalone-server.md@ G10).

The agent built for a narrowed helper stays in memory for as long as the
narrowing has a secret part ('lsNarrowed'): that part is stored nowhere, so
an eviction would lose it. A narrowing without one is rebuilt from what is
stored ('sessionAgent').
-}
createSessionForNodeAt :: SessionRunner -> SessionId -> Maybe SessionId -> Maybe Text -> Text -> OSAgentNode -> SessionOrigin -> SessionSecurity -> [Base.DeclaredToolSpec] -> Maybe NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
createSessionForNodeAt runner sid parent owner slug node origin security tools message mode supplied = do
    let adjust = origin.soAdjust
    withLive runner sid $ \live -> forgetKeysOnFailure live $ do
      -- Always from the node in hand: a helper that is not also a root
      -- agent is unknown to 'lookupAgent', and 'sessionAgent' below would
      -- refuse it (sending the call back to the in-tool path, which knows
      -- neither the session's owner nor its keys).
      agentOwner <- rootOwner runner owner parent
      let narrow = maybe noSessionNarrow ((.snSession) . persistedNarrowing) origin.soHelperCall
      built <- newAgent runner live agentOwner tools origin.soRelation narrow origin.soExpected node
      for_ origin.soBudget $ joinBudget runner.srHost.hostSessionBudgets (budgetKey sid)
      atomically $ do
          writeTVar live.lsAgent (Just (maybe built ($ built) adjust))
          when (isJust adjust && maybe True (.hciSecretPart) origin.soHelperCall) $ writeTVar live.lsNarrowed True
      prepareParams runner live node supplied >>= \case
            Left err -> pure (Left err)
            Right overlay -> do
                now <- getCurrentTime
                let meta0 =
                        (freshSessionMeta sid now)
                            { smAgent = Just slug
                            , smOwner = owner
                            , smParent = parent
                            , smSecurity = security
                            , smTools = tools
                            , smRelation = origin.soRelation
                            , smHelperCall = origin.soHelperCall
                            , smTemplateParams = origin.soTemplateParams
                            , smExpected = origin.soExpected
                            , smBudget = origin.soBudget
                            }
                withSandbox <- case origin.soSandboxFrom of
                    Nothing -> Right () <$ sandboxOnCreate runner sid parent origin.soRelation (origin.soHelperCall >>= (.hciSandbox)) node
                    Just source -> sandboxFromSession runner sid source node
                case withSandbox of
                 Left err -> pure (Left err)
                 Right () -> dropSandboxUnlessStored runner sid $ sessionAgent runner live meta0 >>= \case
                    Left err -> pure (Left err)
                    Right agent -> missingRequired runner meta0 node agent overlay >>= \case
                        missing@(_ : _) -> pure $ Left $ MissingRequiredParams missing
                        [] -> case message of
                            Nothing -> do
                                -- G2: no first message, no turn, no run --
                                -- regardless of 'mode'. 'sessionStatusOf'
                                -- would already say 'StatusReady' for an
                                -- empty turn list; 'store' is given it
                                -- explicitly like every other branch here.
                                tid <- newTurnId
                                let sess = Session [] sid Nothing tid (Just 2) (Just Asynchronous) 0 Nothing
                                store runner live meta0 sess StatusReady Nothing >>= \case
                                    Left conflict -> pure (Left (Conflict conflict))
                                    Right meta -> do
                                        emit runner sid (SessionCreated meta)
                                        pure (Right meta)
                            Just msg -> do
                                sPrompt <- agent.sysPrompt
                                sTools <- agent.sysTools
                                sess <- newSessionFromPrompt sid sPrompt sTools (UserQuery msg.nmText msg.nmMedia)
                                store runner live meta0 sess StatusReady Nothing >>= \case
                                    Left conflict -> pure (Left (Conflict conflict))
                                    Right meta -> do
                                        emit runner sid (SessionCreated meta)
                                        case mode of
                                            Nothing -> pure (Right meta)
                                            Just m ->
                                                startRun runner live m overlay sess meta >>= \case
                                                    Left why@SandboxUnavailable{} -> pure (Left (CreatedNotRunning sid why))
                                                    other -> pure other

{- | @spawn-session@ (§5): start a new, durable, detached child session
running a caller's helper agent, recorded with 'parentSid' as parent in
lineage, and return as soon as it exists -- unlike 'createSessionAs' with a
run mode, this never waits for or returns the child's answer; the caller
gets it later by mail (a 'ToolCallFinished'-shaped reply is not produced,
since there is no call to complete -- the child answers with @send-message@
whenever it has something to say).
-}
spawnSession :: SessionRunner -> SessionId -> Text -> NewMessage -> IO (Either RunnerError SessionMeta)
spawnSession runner parentSid slug message =
    createSessionAsWithParent runner (Just parentSid) Nothing slug (Just message) (Just UntilBlocked) Map.empty

-- | Add a user message to an idle session, and start a run unless the mode is 'Nothing'.
{- | Add a user message to a session.

Per @todos/session-mailbox.md@ (Phase 3, closing G2), a message is always
accepted: an idle session gets it as a new turn (unchanged from before) and
starts a run unless the mode is 'Nothing'; a busy session gets it posted as
'UserMessage' mail on its durable mailbox instead of being refused — the
run already in progress folds it in at its next R1\/R2 receive point (see
"System.Agents.Session.Step"). A run that is writing its last answer has no
such point left: when the mode is 'UntilBlocked', the message then starts the
next run ('startingMessages'). With another mode it waits for one.
-}
postMessage :: SessionRunner -> SessionId -> NewMessage -> Maybe RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
postMessage runner sid message mode supplied =
    unlessArchive runner sid $ withBudgetKey runner (isJust mode) sid $ do
        (elsewhere, result) <- withLive runner sid $ \live -> do
            active <- readTVarIO live.lsRun
            elsewhere <- if isJust active then pure False else heldElsewhere runner sid
            (,) elsewhere <$> if isJust active || elsewhere then acceptForRun live else postIdle live
        -- The other process looks at the mail once its run is over, and may
        -- have done so before this message was there.
        when elsewhere $ for_ result $ \_ -> wakeOnMail runner [UserMessages 0] sid
        pure result
  where
    postIdle live =
                withIdle runner live $ \sess meta -> expectedSoFar live meta $
                    -- Phase 6 (@todos/session-mailbox.md@ §4): a paused
                    -- session (no active run, so it fell to this branch)
                    -- has a persisted status -- not derivable from turns,
                    -- so 'sessionStatusOf' can't see it -- of
                    -- 'StatusPaused'. Its turns are exactly as they were
                    -- when it paused (e.g. a 'PartialUserTurn' with a
                    -- background call still going), so it is not safe to
                    -- append a plain new 'UserTurn' as the ordinary idle
                    -- path below does; treat the message as mail instead
                    -- (like the "busy" case above) and, since nothing is
                    -- running to fold it in, start a run so something does.
                    -- Only when 'resumeOnAnyMail' says so, and only when
                    -- 'WakeOnUser' mail (this is always a 'postMessage',
                    -- hence 'FromUser') is in the agent's 'wakeOn' list
                    -- (§5 "Scheduling rule": mail outside 'wakeOn' does not
                    -- wake a session by itself). An explicit 'resume' call
                    -- always works regardless ('resume' only checks for an
                    -- active run, not status or 'wakeOn').
                    if meta.smStatus == StatusPaused
                        then do
                            resumeOk <- agentBoolOption runner meta Base.resumeOnAnyMail
                            wakesOnUser <- agentWakesOn runner meta WakeOnUser
                            if not resumeOk || not wakesOnUser
                                then pure $ Left $ NotAcceptingMessages sid meta.smStatus
                                else
                                    acceptAsMail live >>= \case
                                        Left err -> pure (Left err)
                                        Right _ ->
                                            -- Start a run directly (not via 'resume', which
                                            -- would re-take 'live.lsLock' this callback
                                            -- already holds): the new run's own first
                                            -- receive point folds in the mail just posted.
                                            case mode of
                                                Nothing -> pure (Right meta)
                                                Just m ->
                                                    sessionNodeFor runner live meta >>= \case
                                                        Left err -> pure (Left err)
                                                        Right node ->
                                                            prepareParams runner live node supplied >>= \case
                                                                Left err -> pure (Left err)
                                                                Right overlay ->
                                                                    missingLlmKey runner meta node >>= \case
                                                                        [] -> startRun runner live m overlay sess meta
                                                                        missing -> pure $ Left $ MissingRequiredParams missing
                        else
                            let status = sessionStatusOf sess
                                {- G2 (@todos/os-as-standalone-server.md@ Phase 3b):
                                a session 'createSessionAs'\/'createSessionAsWithParent'
                                made with no first message ('Nothing') has no turns at
                                all, so 'sessionStatusOf' reports it 'StatusReady' (the
                                same status a pending, unanswered 'UserTurn' or a
                                not-yet-finished background call also reports) rather
                                than 'StatusIdle' -- it never had an answer to be idle
                                after. Accepting a message here as a fresh turn is only
                                safe in that specific case (an *empty* session): for
                                every other 'StatusReady' cause, there is already a turn
                                this new one would follow incoherently, so those still
                                fall through to 'NotAcceptingMessages' below.
                                -}
                                acceptable = status == StatusIdle || (status == StatusReady && null sess.turns)
                             in if not acceptable
                                    then pure $ Left $ NotAcceptingMessages sid (if meta.smStatus == StatusFailed && status == StatusReady then StatusFailed else status)
                                    else
                                        sessionNodeFor runner live meta >>= \case
                                            Left err -> pure (Left err)
                                            Right node ->
                                                prepareParams runner live node supplied >>= \case
                                                    Left err -> pure (Left err)
                                                    Right overlay ->
                                                        sessionAgent runner live meta >>= \case
                                                            Left err -> pure (Left err)
                                                            Right agent -> missingRequired runner meta node agent overlay >>= \case
                                                                missing@(_ : _) -> pure $ Left $ MissingRequiredParams missing
                                                                [] -> do
                                                                    sPrompt <- agent.sysPrompt
                                                                    sTools <- agent.sysTools
                                                                    tid <- newTurnId
                                                                    let turn = UserTurn (UserTurnContent sPrompt sTools (Just (UserQuery message.nmText message.nmMedia)) [] []) Nothing
                                                                        sess' = sess{turns = turn : sess.turns, turnId = tid}
                                                                    store runner live meta sess' StatusReady Nothing >>= \case
                                                                        Left conflict -> pure (Left (Conflict conflict))
                                                                        Right meta' -> maybe (pure (Right meta')) (\m -> startRun runner live m overlay sess' meta') mode

    -- Before the message, or a key that came with it, is kept.
    expectedSoFar live meta act =
        sessionNodeFor runner live meta >>= \case
            Right node | Left err <- atExpected meta.smExpected node -> pure (Left err)
            _ -> act

    -- A run is going: it may read the message, or end without having read it.
    acceptForRun live =
        acceptAsMail live >>= \case
            Left err -> pure (Left err)
            Right (meta, receipt) -> do
                when (mode == Just UntilBlocked && not (Map.null supplied)) $
                    atomically $ modifyTVar' live.lsMessageParams (Map.insert receipt.rcptId supplied)
                pure (Right meta)

    acceptAsMail live =
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (_, meta) ->
                sessionAgent runner live meta >>= \case
                    Left err -> pure (Left err)
                    Right agent -> case agent.ctxMailbox of
                        -- Every runner agent gets one in 'newAgent'; this
                        -- would only trip if that invariant broke.
                        Nothing -> pure $ Left $ MailboxRejected sid
                        Just mb -> do
                            sent <-
                                mb.mbSend
                                    Outgoing
                                        { outId = Nothing
                                        , outStartsRun = mode == Just UntilBlocked
                                        , outFrom = FromUser Nothing
                                        , outPriority = if message.nmInterrupt then Interrupt else Normal
                                        , outHops = 0
                                        , outBody = UserMessage (UserQuery message.nmText message.nmMedia)
                                        }
                            pure $ either (const (Left (MailboxRejected sid))) (Right . (,) meta) sent

{- | Refuse an operation on an archive (@todos/helper-call-modes.md@ §5.4):
it is read-only, and forking it is how to go on from it.
-}
unlessArchive :: SessionRunner -> SessionId -> IO (Either RunnerError a) -> IO (Either RunnerError a)
unlessArchive runner sid action =
    runner.srHost.hostBackend.sbLoadMeta sid >>= \case
        Just (_, meta) | meta.smRelation == Just RelationArchive -> pure $ Left $ SessionArchived sid
        _ -> action

{- | Start a run on a session that has none.

A request to pause from before this call is over with it, whether a run
acted on it or not: left in the mailbox, it would stop the new run before
its first step. It goes once the run is started, so a refused resume leaves
it. One that comes after this call still pauses: it waits for the session's
lock here, and on another server it is not among those read here.
-}
resume :: SessionRunner -> SessionId -> RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
resume runner = resumeExpecting runner Nothing

{- | 'resume', for a client that says which address it expects the session to
call its model at. It is what the session expects from then on, and it has to
be where its agent calls now: an expectation that is refused changes nothing,
nor does one given with a resume that is refused for another reason.
-}
resumeExpecting :: SessionRunner -> Maybe ModelAddress -> SessionId -> RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
resumeExpecting = resumeDropping [Pause]

{- | 'resume', which takes out the control mail of these kinds from before it:
none for a run that nobody asked for.
-}
resumeDropping :: [ControlMsg] -> SessionRunner -> Maybe ModelAddress -> SessionId -> RunMode -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
resumeDropping over runner address sid mode supplied =
    -- A run nobody asked for goes on without the key: its use waits for it.
    unlessArchive runner sid $ withBudgetKey runner (not (null over)) sid $ withLive runner sid $ \live ->
        withIdle runner live $ \sess stored -> let meta = maybe id (\a m -> m{smExpected = expectAddress a m.smExpected}) address stored in
            sessionNodeFor runner live meta >>= \case
                Left err -> pure (Left err)
                Right node | Left err <- atExpected meta.smExpected node -> do
                    when (null over) $ noteMismatch runner live sess stored err
                    pure (Left err)
                Right node ->
                    prepareParams runner live node supplied >>= \case
                        Left err -> pure (Left err)
                        Right overlay ->
                            sessionAgent runner live meta >>= \case
                                Left err -> pure (Left err)
                                Right agent -> missingRequired runner meta node agent overlay >>= \case
                                    missing@(_ : _) -> pure $ Left $ MissingRequiredParams missing
                                    [] -> do
                                        when runner.srHost.hostCoordination.coEnabled $ syncMail live
                                        unread <- maybe (pure []) (\mb -> atomically (mb.mbUnread sess.mailCursor)) agent.ctxMailbox
                                        started <- startRun runner live mode overlay sess meta
                                        -- The run's first look at its mail waits for the lock held here.
                                        for_ started $ \_ -> for_ agent.ctxMailbox $ \mb ->
                                            mb.mbForgetControls [e.envId | e <- unread, Control msg <- [e.envBody], msg `elem` over]
                                        pure started

-- | Load a session without an active run (call under its lock).
withIdle ::
    SessionRunner ->
    LiveSession ->
    (Session -> SessionMeta -> IO (Either RunnerError a)) ->
    IO (Either RunnerError a)
withIdle runner live action = do
    active <- readTVarIO live.lsRun
    elsewhere <- if isJust active then pure False else heldElsewhere runner live.lsSessionId
    if isJust active || elsewhere
        then pure $ Left $ RunInProgress live.lsSessionId
        else
            loadLatest runner live >>= \case
                Nothing -> pure $ Left $ UnknownSession live.lsSessionId
                Just (sess, meta) -> action sess meta

{- | Give a deferred call its result.

Without an active run, the result is applied and stored at once, and with
auto-resume a run starts when the session can progress. During a run the
result is checked and queued; the run applies it before its next step.
-}
completeCall :: SessionRunner -> ContinuationToken -> UserToolResponse -> Bool -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
completeCall runner token result autoResume supplied = do
    let host = runner.srHost
    findSessionForToken (Just host.hostContinuations) host.hostBackend token >>= \case
        Nothing -> pure $ Left $ UnknownToken token
        Just sid -> withBudgetKey runner autoResume sid $ withLive runner sid $ \live ->
            host.hostBackend.sbLoadMeta sid >>= \case
                Nothing -> pure $ Left $ UnknownSession sid
                Just (_, meta) ->
                    sessionNodeFor runner live meta >>= \case
                        Left err -> pure (Left err)
                        Right node ->
                            prepareParams runner live node supplied >>= \case
                                Left err -> pure (Left err)
                                Right overlay -> do
                                    active <- readTVarIO live.lsRun
                                    elsewhere <- if isJust active then pure False else heldElsewhere runner sid
                                    if isJust active
                                        then latestOrThrow live >>= enqueue live
                                        else
                                            if elsewhere
                                                then -- Another process runs it: its run applies the result.
                                                    loadLatest runner live >>= maybe (pure (Left (UnknownSession sid))) (enqueue live)
                                                else applyNow live overlay node
  where
    enqueue :: LiveSession -> (Session, SessionMeta) -> IO (Either RunnerError SessionMeta)
    enqueue live (sess, meta) = do
        outcome <- wakeSessionWith Nothing Nothing sess [(token, result)]
        mMailbox <- sessionMailbox runner live.lsSessionId
        alreadyQueued <- case mMailbox of
            Nothing -> pure False
            Just mb -> do
                when runner.srHost.hostCoordination.coEnabled mb.mbSync
                unread <- atomically (mbUnread mb sess.mailCursor)
                pure $ any isSameToken unread
        classify outcome alreadyQueued $ do
            forM_ mMailbox $ \mb ->
                void $
                    mb.mbSend
                        Outgoing
                            { outId = Nothing
                            , outStartsRun = False
                            , outFrom = FromSystem "completeCall"
                            , outPriority = Normal
                            , outHops = 0
                            , outBody = ContinuationResult token result
                            }
            pure (Right meta)
      where
        isSameToken :: Envelope -> Bool
        isSameToken e = case e.envBody of
            ContinuationResult t _ -> t == token
            _ -> False

    applyNow live overlay node =
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession live.lsSessionId
            Just (sess, meta) -> do
                outcome <- wakeSessionWith (Just runner.srHost.hostContinuations) Nothing sess [(token, result)]
                classify outcome False $ do
                    let woken = outcome.woSession
                        status = sessionStatusOf woken
                    store runner live meta woken status Nothing >>= \case
                        Left conflict -> pure (Left (Conflict conflict))
                        Right meta' -> do
                            keepScripts live woken
                            if autoResume && status == StatusReady
                                then
                                    sessionAgent runner live meta' >>= \case
                                        Left err -> pure (Left err)
                                        Right agent -> missingRequired runner meta' node agent overlay >>= \case
                                            missing@(_ : _) -> pure $ Left $ MissingRequiredParams missing
                                            [] -> startRun runner live UntilBlocked overlay woken meta'
                                else pure (Right meta')

    classify :: WakeOutcome -> Bool -> IO (Either RunnerError SessionMeta) -> IO (Either RunnerError SessionMeta)
    classify outcome alreadyQueued accept
        | alreadyQueued || token `elem` outcome.woAlreadyCompleted = pure $ Left $ TokenAlreadyCompleted token
        | token `elem` outcome.woApplied = accept
        -- This session issued it (that is how it was found), and nothing waits
        -- for it any more.
        | otherwise = pure $ Left $ TokenAlreadyCompleted token

{- | Stop a session's active run.

Its background calls are cancelled (and recorded as such), queued external
results are applied, and the session is stored with the status its turns
imply. The session keeps its agent, with a fresh engine on the next run.
-}
cancelRun :: SessionRunner -> SessionId -> IO (Either RunnerError SessionMeta)
cancelRun runner sid = cancelRunWith True runner sid

{- | 'cancelRun', saying whether the stop is reported to the parent of a
detached helper (@todos/helper-call-modes.md@ §4.5). A delete that cancels
the runs below a session does not report them: the report would start a run
on the very session being deleted.
-}
cancelRunWith :: Bool -> SessionRunner -> SessionId -> IO (Either RunnerError SessionMeta)
cancelRunWith report runner sid = do
    mRun <- maybe (pure Nothing) (readTVarIO . (.lsRun)) =<< lookupLive runner sid
    case mRun of
        Nothing -> noRun
        Just handle -> do
            -- Not under the lock: the run takes it to store its steps.
            cancel handle
            (tornDown, result) <- withLive runner sid $ \live -> do
                owned <- readTVarIO live.lsRun
                if owned /= Just handle then (,) False <$> current live else (,) True <$> tearDown live
            when (report && tornDown) $ afterRunStopped runner sid True []
            pure result
  where
    -- The cancelled run had already stopped (and maybe another started).
    current live =
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (_, meta) -> pure $ Right meta

    tearDown live = do
        mAgent <- readTVarIO live.lsAgent
        forM_ (mAgent >>= (.ctxAsyncEngine)) shutdownAsyncEngine
        atomically $ writeTVar live.lsAgent (fmap (\a -> a{ctxAsyncEngine = Nothing}) mAgent)
        loadLatest runner live >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just (sess0, meta0) -> do
                atomically $ writeTVar live.lsLatest (Just (sess0, meta0))
                (sess1, meta1) <- case mAgent of
                    Just agent -> applyInbox runner agent live
                    Nothing -> pure (sess0, meta0)
                refreshed <- case mAgent of
                    Just agent -> refreshHeadPartialTurn (buildContext agent sess1 (sessionIdToConversationId sid)) sess1
                    Nothing -> pure sess1
                -- The run's calls were cancelled on purpose: none of them is
                -- to start again once this process is gone.
                -- A script that still counts as waiting was lost with an earlier process.
                let sess2 = withoutReruns (closeLostScripts "the script was cancelled. It had been lost when the server restarted" refreshed)
                atomically $ writeTVar live.lsRun Nothing
                let status = sessionStatusOf sess2
                result <- store runner live meta1 sess2 status Nothing
                releaseRun runner sid
                emit runner sid $ RunStopped status
                pure $ either (Left . Conflict) Right result

    noRun =
        runner.srHost.hostBackend.sbLoadMeta sid >>= \case
            Nothing -> pure $ Left $ UnknownSession sid
            Just _ -> do
                elsewhere <- heldElsewhere runner sid
                if elsewhere
                    then -- The run is another process's: ask it to stop.
                        sendControlMail runner sid StopRun
                    else
                        withLive runner sid cancelWaiting >>= \case
                            Just result -> do
                                when report $ afterRunStopped runner sid True []
                                pure result
                            Nothing -> pure $ Left $ NoActiveRun sid

    -- No run, but a script that waits for the client: that is stopped, and
    -- its call closed.
    cancelWaiting live = do
        active <- readTVarIO live.lsRun
        loaded <- loadLatest runner live
        case loaded of
            Just (sess, _) | isNothing active && any (isJust . (.dcvScript)) (pendingDeferredCalls sess) -> Just <$> tearDown live
            _ -> pure Nothing

{- | Hard-cancel every tool call currently attached to a session: posts
'CancelAllAttached' 'Control' mail, which the runner loop reacts to on its
next iteration by killing each call still tracked as 'Running' through the
agent's async engine (see 'runningToolCallIds', 'cancelAttachedCall').

Unlike 'cancelRun' (which tears down the whole run and its async engine),
this only targets attached calls; the run itself keeps going and the LLM
is asked again once the calls are gone. Unlike an 'Interrupt'-priority
'UserMessage' (a soft interrupt, only detaches), a cancelled call's result
never arrives -- there is nothing left to deliver. Works whether or not
the session currently has an active run, since 'Control' mail is picked
up the next time one does.
-}
cancelAttachedCalls :: SessionRunner -> SessionId -> IO (Either RunnerError SessionMeta)
cancelAttachedCalls runner sid = sendControlMail runner sid CancelAllAttached

{- | Pause a session: posts 'Pause' 'Control' mail, which the runner loop
reacts to at its next iteration by stopping the run (persisting
'StatusPaused') without cancelling any attached calls, unless the agent's
config sets 'pauseCancelsCalls'. Reached the same way as
'cancelAttachedCalls': works whether or not a run is currently active,
since 'Control' mail is picked up the next time one starts, unless that is
by 'resume', which is over with this mail.
-}
pauseSession :: SessionRunner -> SessionId -> IO (Either RunnerError SessionMeta)
pauseSession runner sid = sendControlMail runner sid Pause

{- | Post 'Control' mail to a session at 'Normal' priority, from no owner --
a thin wrapper over 'sendMail' (G6) kept for 'cancelAttachedCalls' and
'pauseSession', and for existing callers that only want the up to date
'SessionMeta' rather than a mail 'Receipt'.
-}
sendControlMail :: SessionRunner -> SessionId -> ControlMsg -> IO (Either RunnerError SessionMeta)
sendControlMail runner sid msg =
    sendMail runner sid Nothing Normal (Control msg) >>= \case
        Left err -> pure (Left err)
        Right _receipt -> maybe (Left (UnknownSession sid)) (Right . snd) <$> getSession runner sid

{- | Post mail to a session (G6, @todos/os-as-standalone-server.md@),
generalizing 'sendControlMail': any 'MailBody' -- 'UserMessage',
'AgentMessage', 'ToolCallFinished', 'ContinuationResult', 'WatchedEvent',
or 'Control' (of 'Pause', 'Resume', 'CancelCalls', 'CancelAllAttached',
'StopRun') -- from a given owner (or none), at a given 'Priority'. This is
how a client posts 'StopRun' on quit, or sends 'AgentMessage' mail on
behalf of another session, over the same mailbox 'postMessage' and
'serverMailRouter' already share.

Reuses 'sessionMailbox' (the live-vs-durable lookup 'postMessage' and
'serverMailRouter' use), so a stored-but-not-live session gets its durable
mailbox, not a fresh, disconnected one. Waking mirrors 'postMessage''s own
paused branch exactly: a session with an active run, or one that is
otherwise idle\/ready, is left alone (mail just queues, folded in at the
next R1\/R2, or whenever something else starts a run); a 'StatusPaused'
session is woken -- a run started with 'UntilBlocked' -- only when the
agent's @resumeOnAnyMail@ option is set and this mail's sender classifies
(via 'senderWakeKind') into one of its @wakeOn@ kinds, exactly the test
'postMessage' applies to a message arriving while paused.
-}
sendMail :: SessionRunner -> SessionId -> Maybe Text -> Priority -> MailBody -> IO (Either RunnerError Receipt)
sendMail runner sid owner priority body =
    unlessArchive runner sid $ withLive runner sid $ \live -> do
        mMailbox <- sessionMailbox runner sid
        case mMailbox of
            Nothing -> pure $ Left $ UnknownSession sid
            Just mb -> do
                sent <-
                    mb.mbSend
                        Outgoing
                            { outId = Nothing
                            , outStartsRun = False
                            , outFrom = FromUser owner
                            , outPriority = priority
                            , outHops = 0
                            , outBody = body
                            }
                case sent of
                    Left _sendErr -> pure $ Left $ MailboxRejected sid
                    Right receipt -> do
                        wakeIfPaused live
                        pure $ Right receipt
  where
    wakeIfPaused live = do
        active <- readTVarIO live.lsRun
        unless (isJust active) $
            loadLatest runner live >>= \case
                Nothing -> pure ()
                Just (sess, meta) ->
                    when (meta.smStatus == StatusPaused) $ do
                        resumeOk <- agentBoolOption runner meta Base.resumeOnAnyMail
                        wakes <- agentWakesOn runner meta (senderWakeKind (FromUser owner))
                        when (resumeOk && wakes) $
                            sessionNodeFor runner live meta >>= \case
                                Left _ -> pure ()
                                Right node ->
                                    prepareParams runner live node Map.empty >>= \case
                                        Left _ -> pure ()
                                        Right overlay -> do
                                            -- Without its key the session stays paused, asking for it.
                                            noKey <- missingLlmKey runner meta node
                                            when (null noKey) $ startRunUnasked runner live overlay sess meta

{- | A session's mail, oldest first: every envelope ever accepted, or only
those unread past the session's stored 'mailCursor' (G6). Uses 'getSession'
for the cursor -- the last-stored one, which is what the session's next run
will fold in from -- not any in-flight cursor a run in progress has not
stored yet.
-}
listMail :: SessionRunner -> SessionId -> Bool -> IO (Either RunnerError [Envelope])
listMail runner sid unreadOnly = do
    mMailbox <- sessionMailbox runner sid
    case mMailbox of
        Nothing -> pure $ Left $ UnknownSession sid
        Just mb -> do
            cursor <-
                if unreadOnly
                    then maybe 0 ((.mailCursor) . fst) <$> getSession runner sid
                    else pure 0
            Right <$> atomically (mb.mbUnread cursor)

{- | Drop a session's pending mail unread: the envelope with this id, or
every unread one ('Nothing'), on an operator's request (@DELETE
\/v1\/sessions\/:id\/mail[\/:mail]@). "Pending" is past the session's
stored 'mailCursor', as 'listMail' with @unread@ shows it; mail a run in
progress is reading at that very moment may still be delivered. Each
dropped envelope is reported as a 'MailDropped' event on the session's
stream, and on the sender's when another session sent it, so neither takes
it for delivered. Answers the dropped envelopes; 'UnknownMail' for an id
that is not pending.

The mailbox is this process's live one or the store's; a run another
process holds keeps its own in-memory copy until it reloads.
-}
dropMail :: SessionRunner -> SessionId -> Maybe Text -> Maybe MessageId -> IO (Either RunnerError [Envelope])
dropMail runner sid by target =
    sessionMailbox runner sid >>= \case
        Nothing -> pure $ Left $ UnknownSession sid
        Just mb -> do
            cursor <- maybe 0 ((.mailCursor) . fst) <$> getSession runner sid
            dropped <- mb.mbDrop cursor (fmap pure target)
            case (target, dropped) of
                (Just mid, []) -> pure $ Left $ UnknownMail sid mid
                _ -> do
                    let reason = maybe "purged" (const "cancelled") target
                    forM_ dropped $ \e -> do
                        let ev = MailDropped sid e.envId e.envSeq e.envFrom reason by
                        emit runner sid ev
                        case e.envFrom of
                            FromSession from _ | from /= sid -> emit runner from ev
                            _ -> pure ()
                    pure (Right dropped)

{- | Fork a session (G6): copy it, or a prefix of it up to and including
one turn, into a fresh session with its own id, recording 'forkedFromSessionId'
and starting no run.

'atTurn', when given, is a 0-based index into the source session's 'turns'
(newest first, matching the TUI's own @navSelectedTurnIndex@\/
@handleForkAtTurn@): the fork keeps that turn and every older one,
dropping anything newer, the same truncation the TUI performs today.
'Nothing' copies the whole session. See 'RunnerError.UnknownTurn' for why
this is an index rather than the @TurnId@ the design sketch shows -- 'Turn'
carries no id of its own to fork at.

The fork keeps the source's agent unless @newAgentSlug@ names another one
(validated to exist, 'UnknownAgent' otherwise -- this also covers
"continue with another agent": a fork at the head, i.e. @atTurn = Just 0@
or 'Nothing', with a new slug). It also keeps the source's parent link and
its non-secret session parameters (as the initial live overlay, so a
resumed fork does not immediately hit 'MissingRequiredParams' for values
the source already had bound), but never its status: a fork's status is
whatever 'sessionStatusOf' derives from the turns it kept, so it never
shares a later status change with the session it was forked from (a
paused or failed source forks into a session that is simply ready or idle
per its copied turns).
-}
forkSession :: SessionRunner -> Maybe Text -> SessionId -> Maybe Int -> Maybe Text -> IO (Either RunnerError SessionMeta)
forkSession runner owner sourceSid atTurn newAgentSlug = forkSessionWithParams runner owner sourceSid atTurn newAgentSlug Map.empty

{- | 'forkSession' with new parameter values (@todos/tool-partial-application.md@
§5.2): @supplied@ is overlaid on the source's persisted non-secret values and
validated like any request's @params@ (@unknown_params@, @forbidden_params@,
@invalid_params@). Secrets are never inherited, so they have to be given
again. Required parameters are not enforced here: a fork starts no run, and
the next message or resume reports what is still missing.
-}
forkSessionWithParams :: SessionRunner -> Maybe Text -> SessionId -> Maybe Int -> Maybe Text -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
forkSessionWithParams runner = forkSessionBringing runner Nothing

{- | 'forkSessionWithParams' with a budget for the fork. What is left out is
the source's; the key is never taken from there. Without one at all, the fork
has the source's bucket and labels, and needs the key before it runs.
-}
forkSessionBringing :: SessionRunner -> Maybe BudgetAsk -> Maybe Text -> SessionId -> Maybe Int -> Maybe Text -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
forkSessionBringing runner asked owner sourceSid atTurn newAgentSlug supplied =
    runner.srHost.hostBackend.sbLoadMeta sourceSid >>= \case
        Nothing -> pure $ Left $ UnknownSession sourceSid
        Just (sourceSess, sourceMeta) -> case atTurn of
            Just idx
                | idx < 0 || idx >= length sourceSess.turns -> pure $ Left $ UnknownTurn sourceSid idx
            _ | isNothing (sessionNarrowOf sourceMeta) -> pure $ Left $ NarrowingLost sourceSid
            _ -> resolveAgent sourceSess sourceMeta
  where
    resolveAgent :: Session -> SessionMeta -> IO (Either RunnerError SessionMeta)
    resolveAgent sourceSess sourceMeta = case newAgentSlug of
        Just slug ->
            rootNodeFor runner slug (keptTemplateParams sourceMeta slug) >>= \case
                Left err -> pure $ Left err
                Right node ->
                    -- The fork keeps the source's own tools: they must not
                    -- clash with the new agent's either.
                    sessionToolClashes node sourceMeta.smTools >>= \case
                        clashes@(_ : _) -> pure $ Left $ ToolNameClash clashes
                        [] -> doFork sourceSess sourceMeta slug
        Nothing -> case sourceMeta.smAgent of
            Nothing -> pure $ Left $ UnknownAgent ""
            Just slug -> doFork sourceSess sourceMeta slug

    -- A fork that keeps the agent keeps the values its template was
    -- evaluated with; another agent starts without any.
    keptTemplateParams :: SessionMeta -> Text -> Map ParamName Aeson.Value
    keptTemplateParams sourceMeta slug
        | sourceMeta.smAgent == Just slug = sourceMeta.smTemplateParams
        | otherwise = Map.empty

    doFork :: Session -> SessionMeta -> Text -> IO (Either RunnerError SessionMeta)
    doFork sourceSess sourceMeta slug = do
        newSid <- newSessionId
        let own = (\b -> b{sbRoot = budgetKey newSid, sbReport = Nothing}) <$> sourceMeta.smBudget
            -- With another bucket, nothing of the source's budget is left.
            kept = own >>= \b -> if maybe True (== b.sbBucket) (asked >>= (.baBucket)) then Just b{sbLabels = fromMaybe b.sbLabels (asked >>= (.baLabels))} else Nothing
        case maybe (Right own) (fmap Just . askedBudget runner.srHost.hostSessionBudgets (budgetKey newSid) kept) asked of
            Left err -> pure (Left err)
            Right budget -> forkAs newSid sourceSess sourceMeta slug budget

    forkAs :: SessionId -> Session -> SessionMeta -> Text -> Maybe SessionBudget -> IO (Either RunnerError SessionMeta)
    forkAs newSid sourceSess sourceMeta slug budget = do
        newTid <- newTurnId
        now <- getCurrentTime
        -- A fork of an archive stands where the archived session stood: it
        -- has that session's parent, not the session itself.
        forkParent <- case (sourceMeta.smRelation, sourceMeta.smParent) of
            (Just RelationArchive, Just liveSid) -> (>>= (.smParent) . snd) <$> runner.srHost.hostBackend.sbLoadMeta liveSid
            (_, parent) -> pure parent
        -- A script goes on in the source only: the fork gets none of its answers.
        let keptTurns = (closeLostScripts "the script goes on in the session this one was forked from, not here" source).turns
            source = sourceSess{turns = maybe sourceSess.turns (`drop` sourceSess.turns) atTurn}
            forked =
                Session
                    { turns = keptTurns
                    , sessionId = newSid
                    , forkedFromSessionId = Just sourceSid
                    , turnId = newTid
                    , sessionVersion = Just 2
                    , sessionExecutionMode = sourceSess.sessionExecutionMode
                    , mailCursor = 0
                    , continuedFrom = sourceSess.continuedFrom
                    }
            status = sessionStatusOf forked
            meta0 =
                (freshSessionMeta newSid now)
                    { smAgent = Just slug
                    , smOwner = owner
                    , smParent = forkParent
                    , smParams = sourceMeta.smParams
                    , smTools = sourceMeta.smTools
                    , smHelperCall = narrowingOnly sourceMeta
                    , smTemplateParams = keptTemplateParams sourceMeta slug
                    , smExpected = sourceMeta.smExpected
                    , smBudget = budget
                    }
        withLive runner newSid $ \live -> forgetKeysOnFailure live $ do
            for_ budget $ joinBudget runner.srHost.hostSessionBudgets (budgetKey newSid)
            for_ (asked >>= (.baKey)) $ giveBudgetKey (budgetKey newSid)
            atomically $ writeTVar live.lsParams (Map.map (\v -> ParamValue v False) sourceMeta.smParams)
            validated <-
                if Map.null supplied
                    then pure (Right ())
                    else
                        agentNodeFor runner meta0 >>= \case
                            Left err -> pure (Left err)
                            Right node -> fmap (const ()) <$> prepareParams runner live node supplied
            case validated of
                Left err -> pure (Left err)
                Right () ->
                    store runner live meta0 forked status Nothing >>= \case
                        Left conflict -> pure (Left (Conflict conflict))
                        Right meta -> do
                            -- @todos/session-sandbox.md@ §5, §7: the fork starts
                            -- from a snapshot of the source's files.
                            for_ runner.srHost.hostSandbox $ \mgr -> do
                                let prefix = (\_ -> length keptTurns) <$> atTurn
                                forked' <- Sandbox.forkRecord mgr sourceSid newSid prefix (length sourceSess.turns) ReasonFork
                                for_ (forked' >>= snd) $ \note -> sandboxMail runner newSid note
                            emit runner newSid (SessionCreated meta)
                            pure (Right meta)

{- | Set session-scope parameter values without starting a run
(@PUT /v1/sessions/:id/params@). Validated like the @params@ of a message;
message-scope names are refused as invalid since nothing here would use
them. A @null@ value clears a session-scope value. The non-secret values
are persisted with the session; secrets live in memory only. Refused while a
run is active, like other edits that need an idle session.
-}
setSessionParams :: SessionRunner -> SessionId -> Map ParamName Aeson.Value -> IO (Either RunnerError SessionMeta)
setSessionParams runner sid supplied =
    withLive runner sid $ \live ->
        withIdle runner live $ \sess meta ->
            sessionNodeFor runner live meta >>= \case
                Left err -> pure (Left err)
                -- No key is kept for an address the session may not call.
                Right node | Left err <- atExpected meta.smExpected node -> pure (Left err)
                Right node -> do
                    let messageScoped =
                            [ d.paramName
                            | d <- nodeParameterDecls node
                            , d.paramScope == ScopeMessage
                            , Map.member d.paramName supplied
                            ]
                    if not (null messageScoped)
                        then pure $ Left $ InvalidParams messageScoped
                        else
                            prepareParams runner live node supplied >>= \case
                                Left err -> pure (Left err)
                                Right _ ->
                                    store runner live meta sess meta.smStatus meta.smStatusDetail >>= \case
                                        Left conflict -> pure (Left (Conflict conflict))
                                        Right meta' -> pure (Right meta')

{- | Who a session belongs to: the owner of its root session, since
sub-sessions record none. 'Nothing' when the session does not exist.
-}
sessionOwner :: SessionRunner -> SessionId -> IO (Maybe (Maybe Text))
sessionOwner runner = go []
  where
    go seen sid =
        runner.srHost.hostBackend.sbLoadMeta sid >>= \case
            Nothing -> pure Nothing
            Just (_, meta) -> case meta.smParent of
                Just parent | parent `notElem` seen -> go (sid : seen) parent
                _ -> pure (Just meta.smOwner)

-- | The latest stored version of a session.
getSession :: SessionRunner -> SessionId -> IO (Maybe (Session, SessionMeta))
getSession runner sid = runner.srHost.hostBackend.sbLoadMeta sid

{- | Name a session, or clear its name with 'Nothing' (the caller normalizes
it, see 'System.Agents.SessionStore.normalizeSessionName'). Works while a
run is active: the name is no part of the session's version. Refused on an
archive, which is read-only. Subscribers get a 'SessionUpdated' with the new
name; answers the session's metadata.
-}
renameSession :: SessionRunner -> SessionId -> Maybe Text -> IO (Either RunnerError SessionMeta)
renameSession runner sid newName =
    getSession runner sid >>= \case
        Nothing -> pure $ Left $ UnknownSession sid
        Just (_, meta) | meta.smRelation == Just RelationArchive -> pure $ Left $ SessionArchived sid
        Just _ -> do
            renamed <- runner.srHost.hostBackend.sbRename sid newName
            loaded <- if renamed then getSession runner sid else pure Nothing
            case loaded of
                Nothing -> pure $ Left $ UnknownSession sid
                Just (sess, meta) -> do
                    -- A live session's cached copy carries the name too.
                    mLive <- lookupLive runner sid
                    for_ mLive $ \live -> atomically $ modifyTVar' live.lsLatest (fmap (fmap (\m -> m{smName = meta.smName})))
                    owner <- fromMaybe meta.smOwner <$> sessionOwner runner sid
                    emitOwned runner sid owner $ SessionUpdated meta (headTurn sess)
                    pure $ Right meta

{- | Metadata of matching sessions, most recently updated first (G6,
@todos/os-as-standalone-server.md@): 'sbQuery' on the runner's backend,
with each result's metadata replaced by this process's own live, cached
copy when the session is live here, so a caller sees a status this process
just set (e.g. 'StatusRunning') without waiting for the next store to
land. A session live in another process is unaffected: only this
process's 'srLive' is consulted, and only for sessions it is running.
-}
listSessions :: SessionRunner -> SessionQuery -> IO [SessionMeta]
listSessions runner query = do
    stored <- runner.srHost.hostBackend.sbQuery query
    mapM preferLive stored
  where
    preferLive :: SessionMeta -> IO SessionMeta
    preferLive meta = do
        mLive <- lookupLive runner meta.smSessionId
        case mLive of
            Nothing -> pure meta
            Just live -> do
                -- Only while it runs here: an idle session's cached copy may
                -- be behind what another process stored since.
                active <- readTVarIO live.lsRun
                -- The name is the stored one: a rename does not go through the cache.
                if isJust active then maybe meta ((\m -> m{smName = meta.smName}) . snd) <$> readTVarIO live.lsLatest else pure meta

{- | Every root agent this host knows, as an 'AgentDescriptor' (G6, the
"agent details" gap row: model, system prompt, tool activation, helpers --
a superset of what @GET \/v1\/agents@ used to answer with).
-}
listAgents :: SessionRunner -> IO [AgentDescriptor]
listAgents runner = do
    agents <- hostAllAgents runner.srHost
    loaded <- mapM (uncurry (agentDescriptor runner)) (Map.toList agents)
    templates <- mapM (templateDescriptor runner) . Map.elems =<< hostFileTemplates runner.srHost
    pure $ sortOn (.adSlug) (loaded <> templates)

-- | One root agent's descriptor, by slug; 'Nothing' if there is none.
getAgent :: SessionRunner -> Text -> IO (Maybe AgentDescriptor)
getAgent runner slug = do
    agents <- hostAllAgents runner.srHost
    case Map.lookup slug agents of
        Just found -> Just <$> agentDescriptor runner slug found
        Nothing -> mapM (templateDescriptor runner) =<< lookupTemplateAgent runner.srHost slug

{- | A template agent's descriptor ('TemplateAgent'): what its template
describes with placeholder values, the parameters a session supplies under
@template_parameters@, and its other parameters. No tools or helpers: they
are loaded per session.
-}
templateDescriptor :: SessionRunner -> TemplateAgent -> IO AgentDescriptor
templateDescriptor runner ta = do
  addresses <- ta.taAddresses
  pure AgentDescriptor
        { adSlug = ta.taSlug
        , adDescription = Base.announce cfg
        , adModel = Base.modelName cfg
        , adSystemPrompt = Base.systemPrompt cfg
        , adSource = "file"
        , adTools = []
        , adParameters = map toParam decls
        , adHelpers = []
        , adUpdatedAt = Nothing
        , adUpdatedBy = Nothing
        , adConfig = Nothing
        , adTemplateParams = ta.taParams
        , adLlmKey = llmKeyRequest cfg
        , adModelAddress = Just addresses
        }
  where
    cfg = ta.taAgent
    host = runner.srHost
    pinnedNames = Set.fromList [n | (n, pv) <- Map.toList host.hostProcessParams, pv.pvPinned]
    templateNames = map (.tpName) ta.taParams
    decls = [d | d <- fromMaybe [] (Base.parameters cfg), d.paramName `notElem` templateNames]
    toParam :: ParameterDecl -> AgentParameter
    toParam d =
        AgentParameter
            { apName = d.paramName
            , apDescription = d.paramDescription
            , apSecret = d.paramSecret
            , apScope = d.paramScope
            , apRequired = d.paramRequired
            , apBound = Map.member d.paramName host.hostProcessParams || isJust d.paramDefault
            , apType = Just (parameterType d)
            , apDefault = shownDefault d
            , apPinned = d.paramScope == ScopeProcess || d.paramName `Set.member` pinnedNames
            }

{- | What a client may send for a parameter. A declaration has no type: a
secret is refused unless it is a string, and every default is text; for any
other parameter any JSON value is taken.
-}
parameterType :: ParameterDecl -> Text
parameterType d
    | d.paramSecret || isJust d.paramDefault = "string"
    | otherwise = "any"

{- | A parameter's default, when it is written in the agent's file and the
parameter is not secret. One read from a file, an environment variable, a
command, a key or another parameter is never shown, nor its place.
-}
shownDefault :: ParameterDecl -> Maybe Text
shownDefault d = case d.paramDefault of
    Just (Given t) | not d.paramSecret -> Just t
    _ -> Nothing

llmKeyRequest :: Base.Agent -> Maybe LlmKeyRequest
llmKeyRequest agent = (\slot -> LlmKeyRequest slot.ksParam slot.ksEndpoint) <$> agentKeySlot agent

-- | Build one agent's 'AgentDescriptor' from its live 'OSAgentNode'.
agentDescriptor :: SessionRunner -> Text -> (AgentSource, OSAgentNode) -> IO AgentDescriptor
agentDescriptor runner slug (source, node) = do
    tools <- readTVarIO node.osNodeTools
    resolved <- readTVarIO node.osNodeParams
    servers <- readTVarIO node.osNodeMcpServers
    let host = runner.srHost
        cfg = node.osNodeConfig
        pinnedNames = Set.fromList [n | (n, pv) <- Map.toList host.hostProcessParams, pv.pvPinned]
        decls = fromMaybe [] (Base.parameters cfg)
        toParam :: ParameterDecl -> AgentParameter
        toParam d =
            AgentParameter
                { apName = d.paramName
                , apDescription = d.paramDescription
                , apSecret = d.paramSecret
                , apScope = d.paramScope
                , apRequired = d.paramRequired
                , apBound = Map.member d.paramName resolved
                , apType = Just (parameterType d)
                , apDefault = shownDefault d
                , apPinned = d.paramScope == ScopeProcess || d.paramName `Set.member` pinnedNames
                }
        toTool :: ToolRegistration -> ToolDescriptor
        toTool tr =
            ToolDescriptor
                { tdName = tr.declareTool.toolDescriptionName.getToolName
                , tdDescription = tr.declareTool.toolDescriptionText
                , tdActivation = tr.toolActivation
                , tdSource = Just (uncurry ToolSourceInfo (toolSource (map (.name) servers) tr.declareTool.toolDescriptionName.getToolName tr.innerTool.toolDef))
                }
        (src, updatedAt, updatedBy, config) = case source of
            FromFile -> ("file", Nothing, Nothing, Nothing)
            FromDatabase sa -> ("database", Just sa.saUpdatedAt, sa.saUpdatedBy, Just (storedConfig sa))
        -- What was stored, in the shape it is stored in: the configuration,
        -- with the files of its bash tools under @files@ when it has any.
        storedConfig :: StoredAgent -> Aeson.Value
        storedConfig sa = case Aeson.toJSON sa.saConfig of
            Aeson.Object o | not (Map.null sa.saFiles) -> Aeson.Object (KeyMap.insert "files" (Aeson.toJSON sa.saFiles) o)
            value -> value
    pure
        AgentDescriptor
            { adSlug = slug
            , adDescription = Base.announce cfg
            , adModel = Base.modelName cfg
            , adSystemPrompt = Base.systemPrompt cfg
            , adSource = src
            , adTools = map toTool tools
            , adParameters = map toParam decls
            , adHelpers = [Base.slug c.osNodeConfig | c <- node.osNodeChildren]
            , adUpdatedAt = updatedAt
            , adUpdatedBy = updatedBy
            , adConfig = config
            , adTemplateParams = []
            , adLlmKey = llmKeyRequest cfg
            , adModelAddress = Just (nodeAddresses node)
            }

{- | Wait until the session's active run stops, or the timeout expires.

Returns the latest metadata and whether a run is still active. Never takes
the session's lock, and never affects the run.
-}
awaitRun :: SessionRunner -> SessionId -> NominalDiffTime -> IO (Either RunnerError (SessionMeta, Bool))
awaitRun runner sid limit = do
    deadline <- addUTCTime limit <$> getCurrentTime
    mLive <- lookupLive runner sid
    mRun <- maybe (pure Nothing) (readTVarIO . (.lsRun)) mLive
    for_ mLive $ \live -> mapM_ (awaitHere live limit) mRun
    active <- maybe (pure False) (fmap isJust . readTVarIO . (.lsRun)) mLive
    elsewhere <- if active || isJust mRun then pure False else heldElsewhere runner sid
    when elsewhere $ awaitElsewhere deadline
    stillElsewhere <- if elsewhere then heldElsewhere runner sid else pure False
    getSession runner sid >>= \case
        Nothing -> pure $ Left $ UnknownSession sid
        Just (_, meta) -> pure $ Right (meta, active || (stillElsewhere && meta.smStatus == StatusRunning))
  where
    micros t = max 0 (round (realToFrac t * 1_000_000 :: Double))

    -- A run that ended may have started the next one, for mail it did not read.
    awaitHere :: LiveSession -> NominalDiffTime -> Async () -> IO ()
    awaitHere live left handle = do
        started <- getCurrentTime
        ended <- timeout (micros left) (waitCatch handle)
        next <- readTVarIO live.lsRun
        now <- getCurrentTime
        case next of
            Just other | isJust ended, other /= handle -> awaitHere live (left - diffUTCTime now started) other
            _ -> pure ()

    -- The run is another process's: wait for a version it stores that is
    -- not running any more ('forwardStored' turns its writes into events
    -- here), looking at the store every second in case a signal was lost.
    awaitElsewhere :: UTCTime -> IO ()
    awaitElsewhere deadline = do
        next <- subscribeSession runner sid
        let loop dueUntil = do
                now <- getCurrentTime
                seen <- fmap snd <$> getSession runner sid
                let running = maybe False ((== StatusRunning) . (.smStatus)) seen
                due <- if running then pure False else maybe (pure False) (nextRunDue (isJust dueUntil)) seen
                -- It starts at once when it can: two seconds are plenty.
                let end = if due then Just (fromMaybe (addUTCTime 2 now) dueUntil) else Nothing
                    left = diffUTCTime deadline now
                if running || maybe False (now <) end
                    then when (left > 0) $ do
                        _ <- timeout (micros (min (if due then 0.05 else 1) left)) (waitStopped next)
                        loop end
                    else do
                        -- What was looked at may be of two moments.
                        again <- fmap snd <$> getSession runner sid
                        when (fmap (.smVersion) again /= fmap (.smVersion) seen && left > 0) $ loop dueUntil
        loop Nothing

    -- Between two runs of the other process: a message its run did not read
    -- is about to start the next one, or is a turn already ('StatusReady'),
    -- whose run begins.
    nextRunDue :: Bool -> SessionMeta -> IO Bool
    nextRunDue wasDue meta
        | isJust meta.smStatusDetail = pure False
        | meta.smStatus == StatusReady = if wasDue then pure True else heldElsewhere runner sid
        | meta.smStatus == StatusIdle =
            either (const False) (not . null . startingMessages) <$> listMail runner sid True
        | otherwise = pure False

    waitStopped :: IO Event -> IO ()
    waitStopped next =
        next >>= \ev -> case ev.evBody of
            SessionUpdated meta _ | meta.smStatus /= StatusRunning -> pure ()
            SessionDeleted _ -> pure ()
            _ -> waitStopped next

{- | Mark sessions left running by a previous process as they are.

Their interrupted step is lost. Background calls they were running are
resolved as orphaned on the next run, except when the session's required
parameters are no longer all bound (secret values live only in memory, so
a restart loses them): those calls are failed right away with a
@params_required@ message naming the parameters, and the session's status
detail says the same, so a client resupplies them through @params@ on its
next message or resume instead of retrying blind
(@todos/tool-partial-application.md@ §5).

Nothing is resumed, with two exceptions: a session whose running calls
belong to tools marked as safe to run again
('System.Agents.Session.Types.WithRerunOnRestart') gets a run, which starts
those calls again instead of orphaning them ('resumeForReruns'); and one that
had given its answer gets the run that an unread user message asked for
('wakeRecovered').

Also re-registers every watch a previous process left active
('recoverWatches', G11); unlike the run handle and secret params above, a
watch carries no state that must be resupplied, so this needs no detail on
the session and is not reflected in the returned list of recovered
sessions.
-}
recoverOnStartup :: SessionRunner -> IO [SessionId]
recoverOnStartup runner = do
    -- @todos/session-sandbox.md@ §8: records against what the backend has.
    for_ runner.srHost.hostSandbox $ \mgr -> do
        report <- Sandbox.reconcile mgr
        runTracer runner.srHost.hostTracer $ HostSandboxReconciled (Text.pack (show report))
        mapM_ (runTracer runner.srHost.hostTracer . keptTrace) report.rrKept
    recoveredWatches <- recoverWatches runner
    unless (null recoveredWatches) $ runTracer runner.srHost.hostTracer $ HostRecoveredWatches recoveredWatches
    let backend = runner.srHost.hostBackend
        coordination = runner.srHost.hostCoordination
    -- With other processes on the database, a running session may well be
    -- running: only those nobody holds a lease on were left behind.
    stale <-
        if coordination.coEnabled
            then coordination.coAbandoned
            else map (.smSessionId) <$> backend.sbQuery allSessionsQuery{sqStatuses = Just [StatusRunning]}
    sids <- catMaybes <$> mapM (recoverSession runner) stale
    unless (null sids) $ runTracer runner.srHost.hostTracer $ HostRecoveredSessions sids
    rerun <- filterM (resumeForReruns runner) sids
    unless (null rerun) $ runTracer runner.srHost.hostTracer $ HostResumedForReruns rerun
    mapM_ (wakeRecovered runner) sids
    pure sids

{- | The process that ran this session died after storing its last answer, and
before it looked at the mail: start the run that a message it accepted asked
for, if one is unread. A session that was interrupted earlier is not idle, and
is not resumed here; its next run reads the message. Not waited for, since
starting a run may bring up a sandbox.
-}
wakeRecovered :: SessionRunner -> SessionId -> IO ()
wakeRecovered runner sid = void $ spawnTracked runner $ wakeOnMail runner [UserMessages 0] sid

{- | Start a run on a recovered session that holds background calls to run
again (see 'rerunnableCalls'), so that they carry on without a client asking
for it; the run's first step starts them
('System.Agents.Session.Step.relaunchLostCalls'). 'False' when the session
has no such call, or when the run could not start (e.g. a required parameter
is missing): the session then stays as 'recoverSession' stored it, and the
calls are started again by whichever run comes next.
-}
resumeForReruns :: SessionRunner -> SessionId -> IO Bool
resumeForReruns runner sid =
    getSession runner sid >>= \case
        Just (sess, _)
            | not (null (rerunnableCalls sess)) ->
                -- A request to pause from before the restart is still to be acted on.
                either (const False) (const True) <$> resumeDropping [] runner Nothing sid UntilBlocked Map.empty
        _ -> pure False

{- | Store a session left running by a process that is gone with the status
its turns imply, as 'recoverOnStartup' describes. 'Nothing' when there was
nothing to recover: the session runs here, another process holds its lease,
or it is not stored as running any more.

The session's lease is held while this stores, and released afterwards:
nothing is resumed, so the session is free for whichever process is asked to
run it next.
-}
recoverSession :: SessionRunner -> SessionId -> IO (Maybe SessionId)
recoverSession runner sid = withLive runner sid $ \live -> do
    active <- readTVarIO live.lsRun
    if isJust active
        then pure Nothing
        else
            acquireRun runner sid >>= \case
                False -> pure Nothing
                True -> attempt live (3 :: Int) `finally` releaseRun runner sid
  where
    attempt live n =
        loadLatest runner live >>= \case
            Just (sess, meta) | meta.smStatus == StatusRunning -> do
                lost <- lostRequiredParams runner live meta
                -- A narrowed helper whose secret bindings died with the
                -- process does not run again (§4.6 of
                -- @todos/helper-call-modes.md@): fail closed.
                noAgent <- (== Nothing) . fmap (const ()) <$> readTVarIO live.lsAgent
                let narrowingLost = noAgent && maybe False (.hciSecretPart) meta.smHelperCall
                    (failedSess, failedIds) = failRunningCalls (\callId -> TextResponse (lostParamsMessage lost <> " " <> lostCallMark callId)) sess
                    (stored, detail)
                        | narrowingLost = (sess, Just narrowingLostDetail)
                        | null lost || null failedIds = (sess, Nothing)
                        | otherwise = (closeScripts failedSess, Just ("params_required: " <> Text.intercalate ", " lost))
                    status
                        | narrowingLost = StatusFailed
                        | otherwise = sessionStatusOf stored
                storeStopped runner live meta stored status detail (if narrowingLost then Just narrowingLostCause else Nothing) >>= \case
                    Right _ -> do
                        -- whoever ran them is gone
                        when runner.srHost.hostCoordination.coEnabled $
                            atomically $ setKnownCalls runner meta.smSessionId (startedCalls stored)
                        if narrowingLost
                            then do
                                runTracer runner.srHost.hostTracer $ HostNarrowingLost meta.smSessionId
                                void $ spawnTracked runner $ reportRunStopped runner meta.smSessionId False
                            else for_ detail $ \_ ->
                                runTracer runner.srHost.hostTracer $ HostRecoveredParamsRequired meta.smSessionId lost
                        pure (Just meta.smSessionId)
                    -- The previous owner may still be writing its last step.
                    Left _ | n > 1 -> attempt live (n - 1)
                    Left _ -> pure Nothing
            _ -> pure Nothing

    lostParamsMessage lost =
        "tool call orphaned by a restart: its result is lost, and the session's required parameter(s) "
            <> Text.intercalate ", " lost
            <> " are no longer bound (secret values are never persisted). Supply them again in \"params\" with the next message or resume before retrying."

-------------------------------------------------------------------------------
-- Several processes on one database
-------------------------------------------------------------------------------

{- | Take the session's run lease, or keep it. 'False' when another process
holds it (or the session is gone). Always 'True' without coordination.
-}
acquireRun :: SessionRunner -> SessionId -> IO Bool
acquireRun runner sid
    | not coordination.coEnabled = pure True
    | otherwise = (== LeaseAcquired) <$> coordination.coAcquire sid runner.srLeaseTtl
  where
    coordination = runner.srHost.hostCoordination

{- | Give the session's run lease back. A failure (the database is
unreachable) is traced and otherwise ignored: the lease expires by itself.

The lease held the session's sandbox up for the other servers. What the run
leaves behind in it does from here, so that is noted first.
-}
releaseRun :: SessionRunner -> SessionId -> IO ()
releaseRun runner sid =
    -- given back whatever comes in between, a shutdown that cancels this included
    when coordination.coEnabled $ flip finally (guarded runner (coordination.coRelease sid)) $
        for_ runner.srHost.hostSandbox $ \mgr -> guarded runner $ do
            owned <- Sandbox.ownerOf mgr sid
            for_ owned $ \(owner, r) -> do
                used <- usesSandboxHere runner mgr r sid
                when used $ Sandbox.addUse mgr coordination.coInstance runner.srLeaseTtl owner
                -- the timer still tells of an earlier run; a snapshot somebody
                -- asked for is not waited for here ('afterRunStopped' does)
                void $ timeout 5_000_000 (Sandbox.armIdle mgr sid)
  where
    coordination = runner.srHost.hostCoordination

-- | Whether another process holds the session's run lease.
heldElsewhere :: SessionRunner -> SessionId -> IO Bool
heldElsewhere runner sid
    | not coordination.coEnabled = pure False
    | otherwise = isJust <$> coordination.coHolder sid
  where
    coordination = runner.srHost.hostCoordination

{- | Whether this process still holds the session's run lease (renewing it).
When the database cannot say, it does: the caller's own write then fails the
same way.
-}
stillHoldsRun :: SessionRunner -> SessionId -> IO Bool
stillHoldsRun runner sid
    | not coordination.coEnabled = pure True
    | otherwise =
        try (coordination.coRenew [sid] runner.srLeaseTtl) >>= \case
            Right held -> pure (sid `elem` held)
            Left (e :: SomeException)
                | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
                | otherwise -> pure True
  where
    coordination = runner.srHost.hostCoordination

-- | Run an action, tracing a failure instead of throwing it.
guarded :: SessionRunner -> IO () -> IO ()
guarded runner action =
    try action >>= \case
        Right () -> pure ()
        Left (e :: SomeException)
            | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
            | otherwise -> runTracer runner.srHost.hostTracer $ HostCoordinationFailed (Text.pack (displayException e))

-- | How often leases are renewed: a third of their duration.
heartbeatInterval :: NominalDiffTime -> Int
heartbeatInterval ttl = max 50_000 (round (realToFrac ttl * 1_000_000 / 3 :: Double))

{- | One round of what a runner does periodically when other processes share
its database: renew the leases of the runs it has and the notes of the
sandboxes it uses ('noteSandboxUses'), stop the runs whose lease
another process took, pick up their mail, and take over the sessions whose
owner stopped renewing ('takeOverExpired'). Runs every third of
'rcLeaseTtl'; exported so that tests need not wait for it.
-}
heartbeat :: SessionRunner -> IO ()
heartbeat runner = noteSandboxUses runner >> guarded runner (do
    lives <- Map.elems <$> readTVarIO runner.srLive
    running <- fmap catMaybes $ forM lives $ \live -> fmap ((,) live) <$> readTVarIO live.lsRun
    unless (null running) $ do
        held <- coordination.coRenew (map ((.lsSessionId) . fst) running) runner.srLeaseTtl
        forM_ running $ \(live, handle) ->
            if live.lsSessionId `elem` held
                then syncMail live
                else abandonRun runner live handle
    void $ takeOverExpired runner)
  where
    coordination = runner.srHost.hostCoordination

{- | Recover the sessions stored as running whose owner stopped renewing its
lease: each is stored with the status its turns imply, exactly as
'recoverOnStartup' does for the sessions a restart interrupted, and is then
free to be resumed on any process. Answers with the sessions taken over.
-}
takeOverExpired :: SessionRunner -> IO [SessionId]
takeOverExpired runner = do
    expired <- runner.srHost.hostCoordination.coExpired
    taken <- catMaybes <$> mapM (recoverSession runner) expired
    unless (null taken) $ runTracer runner.srHost.hostTracer $ HostTookOverSessions taken
    -- Their runs ended with the server that had them, which did not say so.
    for_ runner.srHost.hostSandbox $ \mgr -> forM_ taken $ guarded runner . Sandbox.armIdle mgr
    mapM_ (wakeRecovered runner) taken
    pure taken

{- | Stop a run whose lease another process took, without storing anything:
the session is the other process's now.
-}
abandonRun :: SessionRunner -> LiveSession -> Async () -> IO ()
abandonRun runner live handle = do
    -- A run that finished and released its lease since the heartbeat looked
    -- is not one that lost it.
    current <- readTVarIO live.lsRun
    when (current == Just handle) $ do
        -- Not under the lock: the run takes it to store its steps.
        cancel handle
        withMVar live.lsLock $ \_ -> do
            owned <- readTVarIO live.lsRun
            when (owned == Just handle) $ stopLocally runner live

{- | Forget a run this process no longer owns (call under the session's
lock, with the run's thread stopped or stopping): its engine is shut down,
and nothing is stored.
-}
stopLocally :: SessionRunner -> LiveSession -> IO ()
stopLocally runner live = do
    mAgent <- readTVarIO live.lsAgent
    forM_ (mAgent >>= (.ctxAsyncEngine)) shutdownAsyncEngine
    atomically $ do
        writeTVar live.lsAgent (fmap (\a -> a{ctxAsyncEngine = Nothing}) mAgent)
        writeTVar live.lsRun Nothing
    runTracer runner.srHost.hostTracer $ HostRunLeaseLost live.lsSessionId
    loaded <- loadLatest runner live
    emit runner live.lsSessionId $ RunStopped (maybe StatusFailed ((.smStatus) . snd) loaded)

{- | Pick up the mail stored for a session held here that its mailbox in
memory has not seen: accepted by another process, or while it was being loaded.
-}
syncMail :: LiveSession -> IO ()
syncMail live = do
    mAgent <- readTVarIO live.lsAgent
    forM_ (mAgent >>= (.ctxMailbox)) (.mbSync)

{- | Handle the signals received from other processes since the last time.
Blocks until there is one. Signals about the same session collapse, so a
burst of writes costs one load.
-}
signalWorker :: SessionRunner -> IO ()
signalWorker runner = do
    batch <- atomically $ do
        pending <- readTVar runner.srSignals
        when (Set.null pending) retry
        writeTVar runner.srSignals Set.empty
        pure pending
    forM_ (Set.toList batch) $ \(sid, signal) -> guarded runner $ case signal of
        MailAccepted -> lookupLive runner sid >>= mapM_ syncMail
        SessionStored -> forwardStored runner sid

{- | Tell this process's subscribers about a version another process stored:
a 'SessionUpdated' with it, and a 'RunStopped' when the session was last seen
running and is not any more. A session that is gone was deleted there: it is
dropped from memory here and reported as 'SessionDeleted'.

The other events of a run (text deltas, tool calls) stay on the process that
runs it.
-}
forwardStored :: SessionRunner -> SessionId -> IO ()
forwardStored runner sid =
    runner.srHost.hostBackend.sbLoadMeta sid >>= \case
        Just (sess, meta) -> do
            emitRemote runner sid meta.smOwner $ SessionUpdated meta (headTurn sess)
            wasRunning <- atomically $ do
                seen <- readTVar runner.srRemoteRunning
                writeTVar runner.srRemoteRunning $
                    if meta.smStatus == StatusRunning then Set.insert sid seen else Set.delete sid seen
                pure (Set.member sid seen)
            when (wasRunning && meta.smStatus /= StatusRunning) $
                emitRemote runner sid meta.smOwner $
                    RunStopped meta.smStatus
        Nothing -> do
            owner <- ownerOfLive runner sid
            atomically $ do
                modifyTVar' runner.srRemoteRunning (Set.delete sid)
                setKnownCalls runner sid Set.empty
            mLive <- lookupLive runner sid
            forM_ mLive $ \live -> withMVar live.lsLock $ \_ -> do
                active <- readTVarIO live.lsRun
                evicted <- readTVarIO live.lsEvicted
                unless (isJust active || evicted) $ dropLive runner live
            emitRemote runner sid owner (SessionDeleted sid)

{- | Delete a session with all its sub-sessions and their continuations.

Refused while a run is active on any session of the tree or on an ancestor
(whose sub-agent calls write into the tree), in both modes. Deepest sessions
go first, so an interrupted delete never leaves a sub-session without its
parent; deleting again finishes the job.
-}
deleteSession :: SessionRunner -> SessionId -> DeleteMode -> IO (Either RunnerError DeletionPlan)
deleteSession runner sid mode =
    host.hostBackend.sbLoadMeta sid >>= \case
        Nothing -> pure $ Left $ UnknownSession sid
        Just (_, meta) -> do
            tree <- descendantsFirst [sid]
            ancestors <- ancestorsOf meta
            -- @cancel_running@: the runs below the session are cancelled
            -- first, when the session itself and what is above it are free.
            when (mode == DeleteCancellingRuns) $ do
                above <- filterM hasActiveRun (sid : ancestors)
                when (null above) $ cancelBelow (filter (/= sid) tree)
            busy <- filterM hasActiveRun (tree <> ancestors)
            case busy of
                (owner : _) -> pure $ Left $ RunInProgress owner
                [] -> case mode of
                    DryRun -> do
                        counts <- mapM host.hostContinuations.csCountSession tree
                        (instances, snaps) <- maybe (pure (0, 0)) (\mgr -> Sandbox.deleteSandboxes mgr True tree) host.hostSandbox
                        pure $ Right $ DeletionPlan tree (sum counts) True instances snaps
                    DeleteForReal -> deleteAll tree 0 >>= withSandboxes tree
                    DeleteCancellingRuns -> deleteAll tree 0 >>= withSandboxes tree
  where
    host = runner.srHost

    -- Cancel the runs of these sessions, unreported, and give the calls
    -- they were waiting on (cancelled with them) a moment to wind down.
    cancelBelow :: [SessionId] -> IO ()
    cancelBelow sessions = do
        running <- filterM hasActiveRun sessions
        forM_ running $ \s -> void $ cancelRunWith False runner s
        let settle :: Int -> IO ()
            settle n = do
                still <- filterM hasActiveRun sessions
                unless (null still || n <= 0) $ do
                    forM_ still $ \s -> void $ cancelRunWith False runner s
                    threadDelay 50_000
                    settle (n - 1)
        unless (null running) $ settle 100

    -- @todos/session-sandbox.md@ §5: the instance and the snapshots of each
    -- deleted session go with it.
    withSandboxes tree = \case
        Left err -> pure (Left err)
        Right plan -> case host.hostSandbox of
            Nothing -> pure (Right plan)
            Just mgr -> do
                (instances, snaps) <- Sandbox.deleteSandboxes mgr False tree
                pure (Right plan{dpSandboxInstances = instances, dpSandboxSnapshots = snaps})

    deleteAll [] removed = pure $ Right $ DeletionPlan [] removed False 0 0
    deleteAll (s : rest) removed = do
        deleted <- withLive runner s $ \live -> do
            active <- readTVarIO live.lsRun
            elsewhere <- if isJust active then pure False else heldElsewhere runner s
            if isJust active || elsewhere
                then pure $ Left $ RunInProgress s
                else do
                    mOwner <- ownerOfLive runner s
                    n <- host.hostContinuations.csDeleteSession s
                    -- its service processes are stopped with their declared cancel
                    -- (todos/bash-tools-v2.md §3)
                    stopSessionProcesses globalProcessRegistry s
                    host.hostBackend.sbDelete s
                    -- what its container used is reported once that is gone, below
                    for_ host.hostSandbox $ \mgr -> do
                        metered <- isJust <$> Metering.waiting mgr.smMetering s
                        when metered $ Container.holdBudget (budgetKey s)
                    dropLive runner live
                    atomically $ setKnownCalls runner s Set.empty
                    unpinExcept runner s Nothing
                    emitOwned runner s mOwner (SessionDeleted s)
                    pure $ Right n
        case deleted of
            Left err -> pure (Left err)
            Right n -> fmap (\plan -> plan{dpSessions = s : plan.dpSessions}) <$> deleteAll rest (removed + n)

    -- Post-order over children, guarding against cycles.
    descendantsFirst :: [SessionId] -> IO [SessionId]
    descendantsFirst = go []
      where
        go _ [] = pure []
        go seen (s : rest)
            | s `elem` seen = go seen rest
            | otherwise = do
                children <- map (.smSessionId) <$> host.hostBackend.sbQuery allSessionsQuery{sqParent = Just s}
                below <- go (s : seen) children
                others <- go (s : seen <> below) rest
                pure $ nub (below <> [s] <> others)

    -- The sessions above whose calls write into this one: the chain of
    -- call\/return parents. A detached helper is not written by its
    -- parent's calls, so the chain stops at one, and such a helper (or
    -- anything below it) can be deleted while its parent runs.
    ancestorsOf :: SessionMeta -> IO [SessionId]
    ancestorsOf = go []
      where
        go seen m = case m.smParent of
            Just p | p `notElem` seen, m.smRelation `notElem` [Just RelationDetached, Just RelationArchive] -> do
                loaded <- host.hostBackend.sbLoadMeta p
                case loaded of
                    Just (_, pm) -> (p :) <$> go (p : seen) pm
                    Nothing -> pure [p]
            _ -> pure []

    hasActiveRun :: SessionId -> IO Bool
    hasActiveRun s = do
        here <- lookupLive runner s >>= maybe (pure False) (fmap isJust . readTVarIO . (.lsRun))
        if here then pure True else heldElsewhere runner s

-------------------------------------------------------------------------------
-- Session sandboxes (@todos/session-sandbox.md@)
-------------------------------------------------------------------------------

{- | §5, create: the record of a new session. A helper session of a caller
with a sandbox gets one by its reference's @sandbox@ (§5.2): @share@ (the
default) uses the caller's instance, @fork@ starts from a snapshot of the
caller taken now, @fresh@ from the helper's own @sessionSandbox@ (the
caller's image when it has none), @none@ gets no sandbox. A session of an
agent with a @sessionSandbox@ and no such caller gets a record of its own,
with the agent's tool directories mounted read-only at the same paths;
@start: create@ starts it now.
-}
sandboxOnCreate :: SessionRunner -> SessionId -> Maybe SessionId -> Maybe SessionRelation -> Maybe HelperSandbox -> OSAgentNode -> IO ()
sandboxOnCreate runner sid parent relation helperMode node = for_ runner.srHost.hostSandbox $ \mgr -> guarded runner $ do
    caller <- case (parent, relation) of
        (Just p, rel) | rel /= Just RelationArchive -> fmap (\o -> (p, o)) <$> Sandbox.ownerOf mgr p
        _ -> pure Nothing
    case (caller, fromMaybe HelperShare helperMode) of
        (Just (p, _), HelperShare) -> void (Sandbox.createSharedRecord mgr sid p)
        (Just (p, _), HelperFork) -> do
            callerTurns <- maybe 0 (length . (.turns) . fst) <$> getSession runner p
            forked <- Sandbox.forkRecord mgr p sid Nothing callerTurns ReasonFork
            for_ (forked >>= snd) (sandboxMail runner sid)
        (Just (_, (_, callerRec)), HelperFresh) ->
            ownRecord mgr (Just (fromMaybe callerRec.recSpec (Base.sessionSandbox node.osNodeConfig)))
        (Just _, HelperNone) -> pure ()
        (Nothing, _) -> ownRecord mgr (Base.sessionSandbox node.osNodeConfig)
  where
    ownRecord mgr = \case
        Nothing -> pure ()
        Just spec0 -> do
            (spec, bwrap) <- specWithTools node spec0
            _ <- Sandbox.createRecord mgr sid spec bwrap
            when (spec.specStart == StartCreate) $ void (Sandbox.ensureRunning mgr sid)

-- | An agent's spec with its tools' directories mounted, and whether one of its tools needs bwrap.
specWithTools :: OSAgentNode -> SandboxSpec -> IO (SandboxSpec, Bool)
specWithTools node spec = do
    needs <- nodeSandboxNeeds node
    let mounts = [SandboxMount d d False | d <- needs.snToolDirs, d `notElem` map (.mountHost) spec.specMounts]
    pure (spec{specMounts = spec.specMounts <> mounts}, needs.snBwrap)

{- | The sandbox of a new session that starts with the files of another one's
('createSessionOnSandboxOf'), or why it cannot: then nothing is created.
-}
sandboxFromSession :: SessionRunner -> SessionId -> SessionId -> OSAgentNode -> IO (Either RunnerError ())
sandboxFromSession runner sid source node =
    getSession runner source >>= \case
        Nothing -> pure (Left (UnknownSession source))
        Just (sourceSess, _) -> case (runner.srHost.hostSandbox, Base.sessionSandbox node.osNodeConfig) of
            (Just mgr, Just spec0) -> do
                (spec, bwrap) <- specWithTools node spec0
                Sandbox.startRecordFrom mgr source sid spec bwrap (length sourceSess.turns) >>= \case
                    Right _ -> do
                        when (spec.specStart == StartCreate) $ guarded runner $ void (Sandbox.ensureRunning mgr sid)
                        pure (Right ())
                    Left why -> do
                        -- deleted meanwhile, it is as unknown as any other
                        there <- isJust <$> getSession runner source
                        pure (Left (if there then refusal why else UnknownSession source))
            _ -> pure (Left (SandboxUnavailable "agent_without_sandbox" ("the agent " <> Base.slug node.osNodeConfig <> " has no sessionSandbox, so its sessions cannot start from another one's sandbox")))
  where
    refusal = \case
        Sandbox.SourceWithoutSandbox -> SandboxUnavailable "source_without_sandbox" "the earlier session has no sandbox"
        Sandbox.SourceNotStarted -> SandboxUnavailable "source_without_sandbox" "the earlier session's sandbox was never started, so it has no files to start from: create the session without sandbox_from"
        Sandbox.SourceFilesGone why -> SandboxUnavailable "source_sandbox_gone" ("the files of the earlier session's sandbox are gone: " <> why)
        Sandbox.SandboxMismatch why -> SandboxUnavailable "sandbox_mismatch" why
        Sandbox.StartFailed e -> sandboxRunnerError e

{- | Create a session whose sandbox record is written: when it does not come to
be (a missing parameter, a failed write), its sandbox goes, and with it the hold
on another session's snapshot.
-}
dropSandboxUnlessStored :: SessionRunner -> SessionId -> IO (Either e a) -> IO (Either e a)
dropSandboxUnlessStored runner sid create = do
    result <- create `onException` clean
    result <$ either (const clean) (const (pure ())) result
  where
    clean = for_ runner.srHost.hostSandbox $ \mgr ->
        guarded runner $
            getSession runner sid >>= \case
                Nothing -> void (Sandbox.deleteSandboxes mgr False [sid])
                Just _ -> pure ()

-- | The session whose files this one's sandbox started with, when its creation named one.
sessionSandboxOrigin :: SessionRunner -> SessionId -> IO (Maybe SandboxOrigin)
sessionSandboxOrigin runner sid = case runner.srHost.hostSandbox of
    Nothing -> pure Nothing
    Just mgr -> (>>= (.recOrigin)) <$> Sandbox.recordOf mgr sid

{- | §5, a tail call or a continue into another agent (decision 6): the
session keeps its sandbox, and the called agent's @sessionSandbox@ is
ignored, which a trace says when it differs. A session that had none gets
the called agent's.
-}
sandboxOnSwap :: SessionRunner -> SessionId -> Text -> OSAgentNode -> IO ()
sandboxOnSwap runner sid slug node = for_ runner.srHost.hostSandbox $ \mgr -> guarded runner $
    case Base.sessionSandbox node.osNodeConfig of
        Nothing -> pure ()
        Just spec ->
            Sandbox.ownerOf mgr sid >>= \case
                Just (_, r)
                    | r.recSpec.specImage /= spec.specImage || r.recSpec.specWorkdir /= spec.specWorkdir ->
                        runTracer runner.srHost.hostTracer $ HostSandboxDeclarationIgnored sid slug r.recSpec.specImage spec.specImage
                    | otherwise -> pure ()
                Nothing -> sandboxOnCreate runner sid Nothing Nothing Nothing node

{- | §5, a run starts: make the instance run before the first step (unless
the agent starts it at its first tool call), and tell the model when the
run starts on an instance other than the one its last run ended on (§6.3).
Fails closed (§8).
-}
sandboxBeforeRun :: SessionRunner -> SessionId -> IO (Either RunnerError (Maybe Text))
sandboxBeforeRun runner sid = case runner.srHost.hostSandbox of
    Nothing -> pure (Right Nothing)
    Just mgr ->
        Sandbox.ownerOf mgr sid >>= \case
            Nothing -> pure (Right Nothing)
            Just (_, r)
                -- it starts after the model's first step, which is to know by
                -- then whose files it gets
                | r.recSpec.specStart == StartFirstCall -> Right <$> Sandbox.takeOriginNotice mgr sid
                | otherwise ->
                    Sandbox.ensureRunning mgr sid >>= \case
                        Left e -> pure (Left (sandboxRunnerError e))
                        Right _ -> Right <$> Sandbox.takeNotice mgr sid

sandboxRunnerError :: SandboxError -> RunnerError
sandboxRunnerError e = case e of
    SandboxElsewhere _ -> SandboxUnavailable "sandbox_elsewhere" (sandboxErrorText e)
    _ -> SandboxUnavailable "sandbox_failed" (sandboxErrorText e)

-- | A generated line for the model, as mail from @sandbox@ (§6.3).
sandboxMail :: SessionRunner -> SessionId -> Text -> IO ()
sandboxMail runner sid line =
    (serverMailRouter runner).mrLookup sid >>= \case
        Nothing -> pure ()
        Just (_, mb) ->
            void $
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromSystem "sandbox"
                        , outPriority = Normal
                        , outHops = 0
                        , outBody = AgentMessage line Nothing False
                        }

keptTrace :: KeptSandboxes -> HostTrace
keptTrace k = HostSandboxKept k.ksContainers k.ksSnapshots k.ksWhy (keptCommands k)

-- | The sessions that use the sandbox this session owns: itself, and those that share it.
sandboxUsers :: Sandbox.SandboxManager -> SessionId -> IO [SessionId]
sandboxUsers mgr owner = do
    recs <- mgr.smStore.sstList
    pure (owner : [s | (s, r) <- recs, r.recSharedFrom == Just owner])

{- | One pass of the idle step (§5.1): a sandbox is idle when no session
using it runs, has a background call running, or (unless the agent says
@idle.ignoreServices@) a live service process. The other servers of the
database count too: by the lease of a run, and by the notes of the rest
('noteSandboxUses').
-}
sandboxIdleTick :: SessionRunner -> IO [SessionId]
sandboxIdleTick runner = case runner.srHost.hostSandbox of
    Nothing -> pure []
    Just mgr -> Sandbox.idleTick mgr $ \owner r -> do
        users <- sandboxUsers mgr owner
        -- The turns are asked last: what another server started since is in
        -- them once its run has given its lease back.
        held <-
            anyM
                [ or <$> mapM (holds mgr r) users
                , sandboxUsedElsewhere runner mgr owner
                , mapM (lookupLive runner) users >>= fmap or . mapM (mayRunCalls mgr r owner) . catMaybes
                ]
        if held
            then pure Nothing
            else Just . maybe 0 (length . (.turns) . fst) <$> getSession runner owner
  where
    anyM :: [IO Bool] -> IO Bool
    anyM = foldr (\test rest -> test >>= \yes -> if yes then pure True else rest) (pure False)
    holds :: Sandbox.SandboxManager -> SandboxRecord -> SessionId -> IO Bool
    holds mgr r s = do
        live <- lookupLive runner s
        -- its lock is held while a run starts, which is before it has one
        active <- maybe (pure False) (\l -> (||) <$> (isJust <$> readTVarIO l.lsRun) <*> isEmptyMVar l.lsLock) live
        if active then pure True else usesSandboxHere runner mgr r s
    -- Not when the server that may run them is known to have died.
    mayRunCalls :: Sandbox.SandboxManager -> SandboxRecord -> SessionId -> LiveSession -> IO Bool
    mayRunCalls mgr r owner live = do
        may <- callsMayRun runner live
        if may && coordination.coEnabled
            then not <$> Sandbox.deadServerSince mgr coordination.coInstance owner r
            else pure may
    coordination = runner.srHost.hostCoordination

{- | Whether a call that the session shows as running may really run.

The turns alone do not say: a call that was cut off by a restart is stored as
running until the session's next run reports it as lost (or starts it again).
A call that this process runs does. For another one, it depends on who else
could run it:

* without coordination, this process is the only one on the database: nobody
  does. The call was lost with an earlier process, or it ended here and the
  session has not run since to take its result;
* with coordination, another server may, one of an earlier version that notes
  nothing included ('noteSandboxUses'). Only the calls in 'srKnownCalls' are
  known not to. They are looked up in the session as it is stored now, since
  another server may have run one of them again since this one last read it.

When in doubt, or when the database does not answer, a call may run.
-}
callsMayRun :: SessionRunner -> LiveSession -> IO Bool
callsMayRun runner live = do
    calls <- liveRunningCalls live
    here <- or <$> mapM runsInThisProcess calls
    if here || null calls || not runner.srHost.hostCoordination.coEnabled
        then pure here
        else do
            latest <- maybe Set.empty (startedCalls . fst) <$> readTVarIO live.lsLatest
            known <- isKnown latest
            if not known
                then pure True
                else
                    try (not <$> storedKnown) >>= \case
                        Right may -> pure may
                        Left (e :: SomeException)
                            | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
                            | otherwise -> True <$ runTracer runner.srHost.hostTracer (HostCoordinationFailed (Text.pack (displayException e)))
  where
    sid = live.lsSessionId
    isKnown :: Set.Set StartedCall -> IO Bool
    isKnown calls = Set.isSubsetOf calls . Map.findWithDefault Set.empty sid <$> readTVarIO runner.srKnownCalls

    -- The lease before the session: a run on another server stores what it
    -- started before it gives its lease back.
    storedKnown :: IO Bool
    storedKnown = do
        elsewhere <- heldElsewhere runner sid
        if elsewhere
            then pure False
            else runner.srHost.hostBackend.sbLoadMeta sid >>= maybe (pure True) (isKnown . startedCalls . fst)

-- | The calls that the session shows as running.
startedCalls :: Session -> Set.Set StartedCall
startedCalls sess = Set.fromList [(tc.tcId, tc.tcEntityId) | PartialUserTurn partial _ <- sess.turns, tc <- partial.pTrackedToolCalls, tc.tcState == Running]

{- | Note which of the calls that this version of the session shows as running no
other server runs ('srKnownCalls'), and forget its other ones. A call started
by this runner has its entity in the world of the session's agent, from before
it runs until after it ended. A call that was known stays so, and a fork knows
those of its source.
-}
noteKnownCalls :: SessionRunner -> Maybe World -> Session -> STM ()
noteKnownCalls runner mWorld sess = do
    known <- readTVar runner.srKnownCalls
    let before = Set.unions [Map.findWithDefault Set.empty s known | s <- sess.sessionId : toList sess.forkedFromSessionId]
        startedHere (_, mEntity) = case (mWorld, mEntity) of
            (Just world, Just eid) -> isJust <$> getComponent @OSConv.ToolCallState world eid
            _ -> pure False
    now <- filterM (\call -> if Set.member call before then pure True else startedHere call) (Set.toList (startedCalls sess))
    setKnownCalls runner sess.sessionId (Set.fromList now)

{- | Replace what 'srKnownCalls' has for a session. Of the sessions that are not
in memory it keeps at most 'maxKnownSessions': the calls of one left out may
run elsewhere, as far as this server knows.
-}
setKnownCalls :: SessionRunner -> SessionId -> Set.Set StartedCall -> STM ()
setKnownCalls runner sid calls = do
    known <- readTVar runner.srKnownCalls
    unless (Set.null calls && Map.notMember sid known) $ do
        live <- readTVar runner.srLive
        writeTVar runner.srKnownCalls $
            if Set.null calls
                then Map.delete sid known
                else dropExcess maxKnownSessions (`Map.member` live) (Map.insert sid calls known)

-- | How many calls 'srKnownCalls' holds, for the tests.
knownCallCount :: SessionRunner -> IO Int
knownCallCount runner = sum . map Set.size . Map.elems <$> readTVarIO runner.srKnownCalls

maxKnownSessions :: Int
maxKnownSessions = 10_000

{- | Bring a map that is over the limit back to it, by dropping entries that are
not to be kept; those to keep stay, however many there are.
-}
dropExcess :: (Ord k) => Int -> (k -> Bool) -> Map k v -> Map k v
dropExcess limit keep m
    | excess <= 0 = m
    | otherwise = Map.withoutKeys m (Set.fromList (take excess (filter (not . keep) (Map.keys m))))
  where
    excess = Map.size m - limit

-- | The calls that a session's latest version shows as running.
liveRunningCalls :: LiveSession -> IO [ToolCallId]
liveRunningCalls live =
    maybe [] (\(sess, _) -> [tc.tcId | PartialUserTurn partial _ <- sess.turns, tc <- partial.pTrackedToolCalls, tc.tcState == Running])
        <$> readTVarIO live.lsLatest

{- | Whether this process runs something in the session's sandbox that may
outlive its run: a background call, or a live service process unless the
agent says @idle.ignoreServices@. The record is the owner's.
-}
usesSandboxHere :: SessionRunner -> Sandbox.SandboxManager -> SandboxRecord -> SessionId -> IO Bool
usesSandboxHere runner mgr r s = do
    calls <- lookupLive runner s >>= maybe (pure []) liveRunningCalls
    called <- or <$> mapM runsInThisProcess calls
    if called
        then pure True
        else
            if r.recSpec.specIdleIgnoreServices
                then pure False
                else sessionHandles mgr.smProcesses s >>= fmap (any (not . isFinal)) . mapM handleStatus

{- | Whether another server uses this owner's sandbox: it runs a session in it,
or noted that something it started there still runs.
-}
sandboxUsedElsewhere :: SessionRunner -> Sandbox.SandboxManager -> SessionId -> IO Bool
sandboxUsedElsewhere runner mgr owner
    | not coordination.coEnabled = pure False
    | otherwise = do
        running <- sandboxUsers mgr owner >>= fmap or . mapM (heldElsewhere runner)
        if running then pure True else Sandbox.usedElsewhere mgr coordination.coInstance owner
  where
    coordination = runner.srHost.hostCoordination

{- | Tell the other servers of the database which sandboxes this one uses
outside its runs, for as long as a run lease lasts: only this process knows of
its background calls and service processes.
-}
noteSandboxUses :: SessionRunner -> IO ()
noteSandboxUses runner =
    when coordination.coEnabled $ for_ runner.srHost.hostSandbox $ \mgr ->
        guarded runner $ Sandbox.noteUses mgr coordination.coInstance runner.srLeaseTtl $ do
            recs <- mgr.smStore.sstList
            let owners = Map.fromList [(s, r) | (s, r) <- recs, isNothing r.recSharedFrom, isJust r.recInstance, r.recHost == mgr.smHosts.shLocal]
                users = [(owner, r, s) | (s, own) <- recs, let owner = fromMaybe s own.recSharedFrom, Just r <- [Map.lookup owner owners]]
            Set.toList . Set.fromList . map (\(owner, _, _) -> owner) <$> filterM (\(_, r, s) -> usesSandboxHere runner mgr r s) users
  where
    coordination = runner.srHost.hostCoordination

-- | @GET /v1/sessions/:id/sandbox@.
sessionSandboxStatus :: SessionRunner -> SessionId -> IO (Either RunnerError (Maybe Aeson.Value))
sessionSandboxStatus runner sid =
    runner.srHost.hostBackend.sbLoadMeta sid >>= \case
        Nothing -> pure (Left (UnknownSession sid))
        Just _ -> case runner.srHost.hostSandbox of
            Nothing -> pure (Right Nothing)
            Just mgr -> Right . fmap Aeson.toJSON <$> Sandbox.sandboxStatus mgr sid

-- | @POST /v1/sessions/:id/sandbox/stop@: the idle step now.
stopSessionSandbox :: SessionRunner -> SessionId -> IO (Either RunnerError Aeson.Value)
stopSessionSandbox runner sid = withSandboxOf runner sid $ \mgr -> do
    turnCount <- fmap (length . (.turns) . fst) <$> getSession runner sid
    Sandbox.stopNow mgr sid turnCount >>= \case
        Left why -> pure (Left (SandboxUnavailable "sandbox_failed" why))
        Right _ -> maybe (Right Aeson.Null) (Right . Aeson.toJSON) <$> Sandbox.sandboxStatus mgr sid

-- | @POST /v1/sessions/:id/sandbox/snapshot@ (@reason: manual@).
snapshotSessionSandbox :: SessionRunner -> SessionId -> Maybe Text -> IO (Either RunnerError Aeson.Value)
snapshotSessionSandbox runner sid label = withSandboxOf runner sid $ \mgr -> do
    turnCount <- maybe 0 (length . (.turns) . fst) <$> getSession runner sid
    Sandbox.snapshotNow mgr sid ReasonManual label turnCount >>= \case
        Left e -> pure (Left (sandboxRunnerError e))
        Right row -> pure (Right (Aeson.toJSON row))

{- | @GET /v1/sessions/:id/sandbox/recover@: what a recovery of the
session's sandbox would do, for the operator to read before choosing
(@todos/session-sandbox.md@ §8): the session's status, the sandbox's state
and last error, the last good snapshot, and what @keep@ and @discard@ each
keep and lose. @busy@ says a run uses the sandbox now, which a recovery
refuses.
-}
sandboxRecoveryPlan :: SessionRunner -> SessionId -> IO (Either RunnerError Aeson.Value)
sandboxRecoveryPlan runner sid = withSandboxOf runner sid $ \mgr ->
    Sandbox.recoveryPlan mgr sid >>= \case
        Left e -> pure (Left (sandboxRunnerError e))
        Right plan -> do
            meta <- fmap snd <$> runner.srHost.hostBackend.sbLoadMeta sid
            busy <- sandboxBusy runner mgr plan.rpOwner
            let stuck =
                    not busy
                        && ( maybe False ((`elem` [StatusFailed, StatusReady]) . (.smStatus)) meta
                                || plan.rpRecord.recState `elem` [SbFailed, SbLost]
                           )
                extra =
                    KeyMap.fromList
                        [ ("session_status", Aeson.toJSON ((.smStatus) <$> meta))
                        , ("session_status_detail", Aeson.toJSON (meta >>= (.smStatusDetail)))
                        , ("busy", Aeson.toJSON busy)
                        , ("stuck", Aeson.toJSON stuck)
                        ]
            pure $ Right $ case Aeson.toJSON plan of
                Aeson.Object o -> Aeson.Object (KeyMap.union extra o)
                other -> other

{- | @POST /v1/sessions/:id/sandbox/recover {choice, resume?}@: recover the
session's sandbox as the operator chose ('Sandbox.recoverSandbox'), under
the session's lock and only when no run uses the sandbox (409
@run_in_progress@ otherwise), then, with a run mode, resume the session.
Answers the outcome, with @resumed@ (the metadata) or @resume_error@.
-}
recoverSessionSandbox :: SessionRunner -> SessionId -> Sandbox.RecoverChoice -> Maybe RunMode -> IO (Either RunnerError Aeson.Value)
recoverSessionSandbox runner sid choice resumeMode = withSandboxOf runner sid $ \mgr -> do
    recovered <- unlessArchive runner sid $ withLive runner sid $ \live -> withIdle runner live $ \sess _ -> do
        owner <- maybe sid fst <$> Sandbox.ownerOf mgr sid
        busy <- sandboxBusy runner mgr owner
        if busy
            then pure (Left (RunInProgress owner))
            else do
                res <- Sandbox.recoverSandbox mgr sid choice (length sess.turns)
                runTracer runner.srHost.hostTracer $
                    HostSandboxRecovered sid (Sandbox.recoverChoiceText choice) (either (Left . sandboxErrorText) (Right . (.roStartedFrom)) res)
                pure (either (Left . recoverError) Right res)
    case recovered of
        Left e -> pure (Left e)
        Right outcome -> do
            resumed <- for resumeMode $ \mode -> resume runner sid mode Map.empty
            pure $ Right $ case Aeson.toJSON outcome of
                Aeson.Object o ->
                    Aeson.Object $
                        KeyMap.union
                            ( KeyMap.fromList
                                [ ("resumed", maybe Aeson.Null (either (const Aeson.Null) Aeson.toJSON) resumed)
                                , ("resume_error", maybe Aeson.Null (either (Aeson.toJSON . runnerErrorMessage) (const Aeson.Null)) resumed)
                                ]
                            )
                            o
                other -> other

{- | @GET /v1/sessions/:id/sandbox/files?path=@: a directory's listing in
the session's running instance (the workdir when no path is given). It
never starts the instance: 409 @sandbox_not_running@ with the state
otherwise.
-}
listSandboxFiles :: SessionRunner -> SessionId -> FilePath -> IO (Either RunnerError SandboxFiles.DirListing)
listSandboxFiles runner sid path = withSandboxOf runner sid $ \mgr ->
    sandboxFileAccess <$> Sandbox.withRunningInstance mgr sid (\workdir exec -> SandboxFiles.listDirectory exec workdir path)

{- | @GET /v1/sessions/:id/sandbox/file?path=@: one file of the session's
running instance, refused past @--session-sandbox-file-max-mb@ (413
@sandbox_file_too_large@).
-}
readSandboxFileOf :: SessionRunner -> SessionId -> FilePath -> IO (Either RunnerError SandboxFiles.FileContent)
readSandboxFileOf runner sid path = withSandboxOf runner sid $ \mgr ->
    sandboxFileAccess <$> Sandbox.withRunningInstance mgr sid (\workdir exec -> SandboxFiles.readSandboxFile exec workdir mgr.smConfig.scFileMaxBytes path)

sandboxFileAccess :: Either Sandbox.InstanceAccess (Either SandboxFiles.FileError a) -> Either RunnerError a
sandboxFileAccess = \case
    Left Sandbox.NoSandbox -> Left (SandboxUnavailable "no_sandbox" "this session has no sandbox")
    Left (Sandbox.NotRunning st) -> Left (SandboxUnavailable "sandbox_not_running" ("the sandbox is " <> sandboxStateText st <> ", not running; its files are readable while it runs"))
    Left (Sandbox.AccessFailed e) -> Left (sandboxRunnerError e)
    Right (Left e) -> Left (SandboxUnavailable (fileCode e) (SandboxFiles.fileErrorText e))
    Right (Right a) -> Right a
  where
    fileCode = \case
        SandboxFiles.FileNotFound -> "sandbox_file_not_found"
        SandboxFiles.FileWrongKind _ -> "sandbox_file_wrong_kind"
        SandboxFiles.FileDenied -> "sandbox_file_denied"
        SandboxFiles.FileTooLarge _ _ -> "sandbox_file_too_large"
        SandboxFiles.FileCommandFailed _ -> "sandbox_failed"

-- | A choice the sandbox cannot take now is a conflict, not a failure.
recoverError :: SandboxError -> RunnerError
recoverError = \case
    SandboxFailed "recover" why -> SandboxUnavailable "sandbox_recover_refused" why
    e -> sandboxRunnerError e

{- | Whether a session using this owner's instance (the owner, or a @share@
helper of it) runs now, here or in another process.
-}
sandboxBusy :: SessionRunner -> Sandbox.SandboxManager -> SessionId -> IO Bool
sandboxBusy runner mgr owner = do
    recs <- mgr.smStore.sstList
    let users = owner : [s | (s, r) <- recs, r.recSharedFrom == Just owner]
    or <$> mapM running users
  where
    running s = do
        live <- lookupLive runner s
        active <- maybe (pure False) (fmap isJust . readTVarIO . (.lsRun)) live
        if active then pure True else heldElsewhere runner s

withSandboxOf :: SessionRunner -> SessionId -> (Sandbox.SandboxManager -> IO (Either RunnerError a)) -> IO (Either RunnerError a)
withSandboxOf runner sid k =
    runner.srHost.hostBackend.sbLoadMeta sid >>= \case
        Nothing -> pure (Left (UnknownSession sid))
        Just _ -> case runner.srHost.hostSandbox of
            Nothing -> pure (Left (SandboxUnavailable "sandbox_failed" "this host has no session sandbox backend"))
            Just mgr -> k mgr

-------------------------------------------------------------------------------
-- Tool lists
-------------------------------------------------------------------------------

{- | What a session's tool list is made of, read now
("System.Agents.Host.ToolList" turns it into the list): the node its agent
is built from, the tools the session adds on top of the node's (in
'newAgent''s order), the session as stored, and its parameter values over
the node's.
-}
data SessionToolSetup = SessionToolSetup
    { stsNode :: OSAgentNode
    , stsSessionTools :: [ToolRegistration]
    , stsSession :: Session
    , stsMeta :: SessionMeta
    , stsParams :: Params
    , stsLive :: Bool
    -- ^ Whether this process holds the session's built agent now.
    }

{- | 'SessionToolSetup' for one session. Takes no lock and builds no agent:
an idle session that is not in memory is read from its stored metadata,
as 'sessionAgent' would rebuild it (its non-secret narrowing, its declared
tools, its persisted parameter values).
-}
sessionToolSetup :: SessionRunner -> SessionId -> IO (Either RunnerError SessionToolSetup)
sessionToolSetup runner sid =
    getSession runner sid >>= \case
        Nothing -> pure (Left (UnknownSession sid))
        Just (_, meta) | isNothing (sessionNarrowOf meta) -> pure (Left (NarrowingLost sid))
        Just (sess, meta) -> do
            mLive <- lookupLive runner sid
            liveNode <- case mLive of
                Nothing -> pure Nothing
                Just live -> do
                    hasAgent <- isJust <$> readTVarIO live.lsAgent
                    if hasAgent then readTVarIO live.lsNode else pure Nothing
            eNode <- case liveNode of
                Just node -> pure (Right node)
                Nothing ->
                    agentNodeFor runner meta >>= \case
                        Left err -> pure (Left err)
                        Right declared -> Right <$> narrowedNode declared (maybe [] ((.snHere) . persistedNarrowing) meta.smHelperCall)
            case eNode of
                Left err -> pure (Left err)
                Right node -> do
                    nodeParams <- readTVarIO node.osNodeParams
                    liveParams <- maybe (pure Map.empty) (readTVarIO . (.lsParams)) mLive
                    let persisted = Map.map (\v -> ParamValue v False) meta.smParams
                        params = liveParams `Map.union` persisted `Map.union` nodeParams
                        declared =
                            map (registerDeclaredTool sessionToolboxName) meta.smTools
                                <> [Helpers.messageParentTool | meta.smRelation == Just RelationDetached]
                    pure $
                        Right
                            SessionToolSetup
                                { stsNode = node
                                , stsSessionTools = declared
                                , stsSession = sess
                                , stsMeta = meta
                                , stsParams = params
                                , stsLive = isJust liveNode
                                }
