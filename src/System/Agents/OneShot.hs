{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | One-shot execution of agents with OS compatibility layer.

This module provides single-conversation execution (batch mode) with support
for both the legacy Runtime interface and the new OS model via RuntimeBridge.

The primary functions ('mainOneShotText', 'runtimeToAgent') have been updated
to use OS-native types. 'mainOneShotText' now works directly with 'OSAgentTree'.
-}
module System.Agents.OneShot (
    -- * Types
    Trace (..),
    ThinkingOutput (..),
    OneShotConfig (..),
    OneShotResult (..),
    NothingToSend (..),

    -- * Main functions (OS-native)
    nodeToAgent,
    fileStoringCallback,
    mainPrintAgent,
    mainOneShotText,
    mainOneShotTextWithThinking,
    fileStoringConfig,
    runOneShotWithConfig,

    -- * Re-export from StoreSessionProgress
    agentStoreSession,
    agentWithSessionProgress,

    -- * Utility functions
    budgetExit,
    tellingImagesLeftOut,
    mapProgressiveDisclosureTrace,
    parseModelFlavor,

    -- * Agent-to-agent (session-mailbox Phase 4), exposed for testing
    oneShotSpawnSession,
    SpawnEnv (..),
    newSpawnEnv,

    -- * Tail calls and compaction of the root session
    RunFrame,
    newRunFrame,
    FrameEnv (..),
    runRootSession,
    agentSetQuery,

    -- * The root session's sandbox (todos/session-sandbox.md §10)
    runSandboxBefore,
    runSandboxAfter,
) where

import Control.Concurrent.Async (Async, async, cancel)
import qualified Control.Applicative as Applicative
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry)
import Control.Exception (Exception, SomeAsyncException, SomeException, catch, finally, fromException, onException, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import Control.Monad (unless, when)
import Data.Dynamic (fromDynamic)
import Data.Foldable (for_)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (traverse_)
import qualified Data.Maybe as Maybe
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Prod.Tracer (Tracer (..))
import System.IO (stderr)

import System.Agents.AgentFactory (
    AgentDeps (..),
    AgentRole (..),
    Trace (..),
    buildAgent,
    fileAgentDeps,
    mapProgressiveDisclosureTrace,
 )
import System.Agents.AgentTree (
    LoadAgentResult (..),
    LoadedApiKeys,
    formatLoadingErrors,
    OSAgentNode (..),
    OSAgentTree (..),
    Props (..),
    withAgentTree,
 )
import qualified System.Agents.Base as Base
import System.Agents.Base (ConversationId, newConversationId)
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Media.Types (MediaAttachment)
import System.Agents.Session.Base
import System.Agents.Session.Loop
import qualified System.Agents.Tools.Bindings as Bindings
import System.Agents.Tools.Bindings.Types (Binding (..), BindingValue (..), ScopedBinding (..), WhenUnbound (..))
import qualified System.Agents.Tools.Helpers as Helpers
import qualified System.Agents.Tools.TailCall as TailCall
import System.Agents.Session.Continue
import System.Agents.Session.NewPrompt
import System.Agents.Session.Async.Engine (exceptionText, shutdownAsyncEngine)
import System.Agents.SessionStore (SessionStore)
import qualified System.Agents.SessionStore as SessionStore
import System.Agents.Budget.Agents (checkBudgetNeeds)
import System.Agents.AgentFactory (budgetSessionKey)
import System.Agents.Budget.Run (BudgetRefused (..), getBudgetEnv)
import qualified System.Agents.Budget.Delegation as Delegation
import qualified System.Agents.Budget.Run as Budget
import qualified System.Agents.Budget.RunLimits as RunLimits
import System.Agents.Host (SandboxNeeds (..), checkSandboxNeeds, nodeSandboxNeeds)
import System.Agents.SessionSandbox.Backend (sandboxErrorText)
import qualified System.Agents.Budget.Container as Container
import System.Agents.SessionSandbox.Manager (SandboxManager (..))
import qualified System.Agents.SessionSandbox.Metering as Metering
import qualified System.Agents.SessionSandbox.Manager as Sandbox
import System.Agents.SessionSandbox.RunFile (writeSessionWithSandbox)
import System.Agents.SessionSandbox.Spec (SandboxMount (..), SandboxSpec (..), StartPolicy (..))
import System.Agents.SessionSandbox.Store (SandboxRecord (..), SandboxState (..), SandboxStore (..))
import System.Agents.Tools.ScriptRuntime (getToolRuntimeConfig)
import Control.Monad (void)
import System.Exit (ExitCode (..), exitFailure, exitWith)

-- Re-export session storage combinators
import System.Agents.Combinators.StoreSessionProgress (
    agentStoreSession,
    agentWithSessionProgress,
    filepathStoreCallback,
 )

-- | Controls where thinking content should be output.
data ThinkingOutput
    = -- | Suppress thinking output (default)
      ThinkingNone
    | -- | Output thinking to stdout
      ThinkingStdout
    | -- | Output thinking to stderr
      ThinkingStderr
    deriving (Show, Eq, Ord)

mainPrintAgent :: Props -> IO ()
mainPrintAgent props = do
    withAgentTree props $ \x -> do
        case x of
            Errors errs -> do
                Text.hPutStrLn stderr ("cannot load the agent " <> Text.pack props.rootAgentFile <> ": " <> formatLoadingErrors errs)
                exitFailure
            Initialized _ -> pure ()

-- | Configuration for one-shot execution with optional session persistence.
data OneShotConfig = OneShotConfig
    { onSessionProgress :: ConversationId -> OnSessionProgress
    -- ^ Callback for session progress updates (defaults to 'ignoreSessionProgress')
    , initialSession :: Maybe Session
    -- ^ Optional initial session to resume from
    , extraSavePath :: Maybe FilePath
    -- ^ Optional final session store path
    , thinkingOutput :: ThinkingOutput
    -- ^ Where to output thinking content (defaults to 'ThinkingNone')
    , mediaAttachments :: [MediaAttachment]
    -- ^ Files attached to the prompt. The session keeps them with it.
    , runSandbox :: Maybe SandboxManager
    {- ^ @--session-sandbox@ (@todos/session-sandbox.md@ §10): the root
    session's sandbox, its records in memory and in the session file.
    -}
    }

-- | Creates a configuration that optionally persists sessions to a file on top of the SessionStore.
fileStoringConfig :: SessionStore -> Maybe Session -> Maybe FilePath -> OneShotConfig
fileStoringConfig store mSession mPath =
    OneShotConfig
        { onSessionProgress = fileStoringCallback store
        , initialSession = mSession
        , extraSavePath = mPath
        , thinkingOutput = ThinkingNone
        , mediaAttachments = []
        , runSandbox = Nothing
        }

{- | Run a one-shot agent with the given configuration.

An 'initialSession' goes on with the prompt: as the next user turn when its
last one was answered, else as "System.Agents.Session.NewPrompt" says, with a
line about it on stderr. Without a prompt an unfinished session goes on by
itself, and a finished one throws 'NothingToSend'.
-}
runOneShotWithConfig ::
    SessionStore ->
    OneShotConfig ->
    ConversationId ->
    -- | The tracer for logging
    Tracer IO Trace ->
    -- | API keys for creating HTTP runtime
    LoadedApiKeys ->
    -- | The agent node to execute
    OSAgentNode ->
    Text ->
    IO OneShotResult
runOneShotWithConfig store config convId tracer loadedApiKeys node query = do
    -- Create or use initial session with media support (version 1)
    stored <- case config.initialSession of
        Just s -> completedSince store s
        Nothing -> Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
    let sid = stored.sessionId
        place = promptPlace stored
        -- A new session is always asked, even with an empty prompt.
        hasPrompt = place == PlaceFirst || not (Text.null (Text.strip query)) || not (null config.mediaAttachments)
        prompt = UserQuery query config.mediaAttachments
        asked = hasPrompt && alreadyAsked prompt stored
        toContinue = if asked then withPromptMedia config.mediaAttachments stored else stored
    when (place == PlaceNext && not hasPrompt) $ throwIO NothingToSend
    for_ (placeNotice place hasPrompt asked) (Text.hPutStrLn stderr)
    when (toContinue /= stored) $ Text.hPutStrLn stderr "the files attached to it are now those of this command."

    -- @todos/session-sandbox.md@ §10: the root session's sandbox. Its file
    -- carries the records, so it is written here rather than by the agent.
    latest <- newIORef stored
    notice <- maybe (pure Nothing) (\mgr -> runSandboxBefore mgr sid node) config.runSandbox
    let sandboxFile = (,) <$> config.runSandbox <*> config.extraSavePath
        agentPath = maybe config.extraSavePath (const Nothing) sandboxFile
        track progress = do
            for_ (progressSession progress) (writeIORef latest)
            for_ sandboxFile $ \(mgr, path) -> for_ (progressSession progress) (writeSessionWithSandbox mgr.smStore path)
        hook = (\mgr -> Sandbox.hookFor mgr (length . (.turns) <$> readIORef latest) sid) <$> config.runSandbox
        build node' = do
            built <- nodeToAgentWithThinking store agentPath config.thinkingOutput convId tracer loadedApiKeys node'
            -- An image or a PDF attached by this command and refused is an error. One of
            -- an earlier command that failed is left out instead: see
            -- 'completeAfterFailure'.
            pure (agentWithSessionProgress track built){ctxSessionSandbox = hook, ctxAfterFailure = null config.mediaAttachments}
    agent1 <- build node
    -- The agent's budget is known from here on; its container was started above.
    for_ config.runSandbox $ \mgr -> do
        Container.noteSameAgent (budgetSessionKey convId) (budgetSessionKey (SessionStore.sessionIdToConversationId sid))
        Sandbox.recordOf mgr sid >>= mapM_ (\r -> when (r.recState == SbRunning) (Metering.observeStart mgr.smMetering sid r))

    -- Phase 4 (@todos/session-mailbox.md@, D12): one 'MailRouter' for this
    -- run, so a spawned session (and, through it, further descendants) can
    -- be addressed by 'send-message'/'watch-session'. Spawned sessions run
    -- as threads with their own in-memory mailbox, tracked here so they can
    -- be cancelled together with the root, the same way background calls
    -- already are via 'withEngineShutdown' inside 'runUntilBlocked'.
    spawnEnv <- newSpawnEnv store tracer loadedApiKeys
    let message = case (notice, hasPrompt && not asked) of
            (Just line, True) -> Just (FromUser Nothing, prompt{queryText = line <> "\n\n" <> query})
            (Just line, False) -> Just (FromSystem "sandbox", UserQuery line [])
            (Nothing, True) -> Just (FromUser Nothing, prompt)
            (Nothing, False) -> Nothing
    agentWithQuery <-
        agentWithMessage stored.mailCursor message $
            agentWithSessionProgress (config.onSessionProgress convId) $
                agent1
    session0 <- placeNewPrompt agentWithQuery toContinue
    -- @todos/helper-call-modes.md@ §7.6: the root session of a run can be
    -- tail-called and compacted; 'runUntilBlockedWith' does the swap.
    frame <- newRunFrame node
    let frameEnv =
            FrameEnv
                { feStore = store
                , feBuildAgent = build
                , feBuildHelper = \helperConv helperNode -> nodeToAgent store Nothing helperConv tracer loadedApiKeys helperNode
                , feProgress = config.onSessionProgress convId
                , feConvId = convId
                , feSpawn = spawnEnv
                , feFrame = frame
                , feMedia = config.mediaAttachments
                , feOnArchive = \archiveId n -> for_ config.runSandbox $ \mgr -> Sandbox.archiveSnapshot mgr sid archiveId n
                }

    config.onSessionProgress convId (SessionStarted session0)
    -- The agent returns the final session as part of its stop result.
    -- @todos/buckette-integration.md@ §4.3: the run's hold is settled
    -- however the run ends; a refusal that stopped it is rethrown after.
    -- The agent's own @runLimits@ end the run the same way, without buckette.
    RunLimits.beginRun (budgetSessionKey convId)
    let settleBudget why = do
            limited <- RunLimits.endRun (budgetSessionKey convId)
            refused <- getBudgetEnv >>= maybe (pure Nothing) (\env -> Budget.endRun env (budgetSessionKey convId) why)
            pure (limited Applicative.<|> refused)
        -- No step follows a pause, so none stores the turn that waits: without
        -- it in the file, the next run would defer its calls anew.
        keepPaused outcome = do
            for_ outcome $ \paused -> do
                track (SessionUpdated paused)
                filepathStoreCallback agentPath (SessionUpdated paused)
            pure outcome
    result <-
        ( maybe id Sandbox.watchDisk config.runSandbox (runRootSession frameEnv agentWithQuery session0 >>= keepPaused) `finally` for_ config.runSandbox (\mgr -> runSandboxAfter mgr sid latest config.extraSavePath)
        )
            `catch` (\(e :: BudgetRefused) -> settleBudget "refused" >> throwIO e)
            `onException` settleBudget "failed"
    stopped <- settleBudget "idle"
    case result of
        Left (llmTurn, finalSession) -> do
            config.onSessionProgress convId (SessionCompleted finalSession)
            pure $ OneShotResult (extractResponseText llmTurn.llmResponse) stopped
        Right pausedSession -> do
            config.onSessionProgress convId (SessionUpdated pausedSession)
            -- Also store under the session id, which the durable 'session'
            -- commands use to find it.
            SessionStore.storeSession store (SessionStore.sessionIdToConversationId pausedSession.sessionId) pausedSession
            pure $ OneShotResult (pausedReport pausedSession) stopped

{- | A session file whose turn waits for deferred calls, as the @session@
commands left it since: they store results, and the answers after them, in the
session store, where the paused run put a copy. The copy is taken only when it
goes on from the file's own turns.
-}
completedSince :: SessionStore -> Session -> IO Session
completedSince store sess
    | not (isBlockedOnDeferredCalls sess) = pure sess
    | otherwise =
        SessionStore.readSession store (SessionStore.sessionIdToConversationId sess.sessionId) >>= \case
            Just copy
                | copy.sessionId == sess.sessionId
                , length copy.turns >= length sess.turns
                , drop 1 sess.turns `List.isSuffixOf` copy.turns ->
                    pure copy
            _ -> pure sess

-- | The session a progress report carries.
progressSession :: SessionProgress -> Maybe Session
progressSession = \case
    SessionStarted s -> Just s
    SessionUpdated s -> Just s
    SessionCompleted s -> Just s
    SessionFailed s _ -> Just s

{- | A run without a prompt on a session whose last prompt was answered: there
is nothing to ask the model, and its last answer is not repeated as if it had
been asked.
-}
data NothingToSend = NothingToSend
    deriving (Show, Eq)

instance Exception NothingToSend

-- | A sandbox that cannot start fails the run (@todos/session-sandbox.md@ §8, fail closed).
newtype RunSandboxFailed = RunSandboxFailed Text
    deriving (Show)

instance Exception RunSandboxFailed

{- | Before the run (§5, §10): the root session gets a record when its agent
declares a @sessionSandbox@ and it has none (a resumed session keeps the
one its file carries), its instance starts unless the agent starts it at
its first tool call, and the line telling the model that the run starts on
another instance (§6.3) is returned. Helpers run in-tool under @run@ and
share the root's instance.
-}
runSandboxBefore :: SandboxManager -> SessionId -> OSAgentNode -> IO (Maybe Text)
runSandboxBefore mgr sid node = do
    existing <- Sandbox.recordOf mgr sid
    case (existing, Base.sessionSandbox node.osNodeConfig) of
        (Nothing, Just spec) -> do
            needs <- nodeSandboxNeeds node
            let mounts = [SandboxMount d d False | d <- needs.snToolDirs, d `notElem` map (.mountHost) spec.specMounts]
            void (Sandbox.createRecord mgr sid spec{specMounts = spec.specMounts <> mounts} needs.snBwrap)
        _ -> pure ()
    Sandbox.recordOf mgr sid >>= \case
        Nothing -> pure Nothing
        Just r
            | r.recSpec.specStart == StartFirstCall -> pure Nothing
            | otherwise ->
                Sandbox.ensureRunning mgr sid >>= \case
                    Left e -> throwIO (RunSandboxFailed (sandboxErrorText e))
                    Right _ -> Sandbox.takeNotice mgr sid

{- | At the end of a run (§10): with a session file, the agent's
@idle.then@ now (a snapshot and the instance removed, by default; @keep@
stops it), and the records written into the file for the next @run
--session-file@; without one, nothing can resume the session, so its
instance and snapshots are removed.
-}
runSandboxAfter :: SandboxManager -> SessionId -> IORef Session -> Maybe FilePath -> IO ()
runSandboxAfter mgr sid latest mPath = do
    -- a sandbox stopped meanwhile (--session-sandbox-disk-mb) says why
    ended <- Sandbox.recordOf mgr sid
    for_ ended $ \r -> when (r.recState == SbFailed) $ for_ r.recDetail (Text.hPutStrLn stderr)
    case mPath of
      Just path -> do
        sess <- readIORef latest
        _ <- Sandbox.stopNow mgr sid (Just (length sess.turns))
        -- what the container cost, before the file says what is still to be reported
        Metering.flushSeconds mgr.smMetering 10
        writeSessionWithSandbox mgr.smStore path sess
      Nothing -> do
        recs <- mgr.smStore.sstList
        void (Sandbox.deleteSandboxes mgr False (map fst recs))
        Metering.flushSeconds mgr.smMetering 10

-------------------------------------------------------------------------------
-- Tail calls and compaction of the root session (todos/helper-call-modes.md §7.6)
-------------------------------------------------------------------------------

-- | What changes when the root session of a run continues in a new frame.
data RunFrame = RunFrame
    { rfNode :: IORef OSAgentNode
    -- ^ The node of the agent the session has now.
    , rfPending :: IORef (Map.Map Text SubagentNarrowing)
    -- ^ The narrowing of each pending tail call, by the request's id.
    , rfFloor :: IORef Int
    -- ^ After a compaction that failed: the size to reach before trying again.
    }

-- | A 'RunFrame' for a run that starts with the given agent.
newRunFrame :: OSAgentNode -> IO RunFrame
newRunFrame node = RunFrame <$> newIORef node <*> newIORef Map.empty <*> newIORef 0

-- | What a run's root session needs to continue in a new frame.
data FrameEnv = FrameEnv
    { feStore :: SessionStore
    -- ^ Where the archives are stored, next to the session.
    , feBuildAgent :: OSAgentNode -> IO (Agent (LlmTurnContent, Session))
    -- ^ The agent of a tail-called node, built as the root's was.
    , feBuildHelper :: ConversationId -> OSAgentNode -> IO (Agent (LlmTurnContent, Session))
    -- ^ The agent of a summariser helper, run for its answer.
    , feProgress :: OnSessionProgress
    , feConvId :: ConversationId
    , feSpawn :: SpawnEnv
    , feFrame :: RunFrame
    , feMedia :: [MediaAttachment]
    {- ^ The files of this run's prompt: each new frame, and the summary a
    compaction asks for, gets them again.
    -}
    , feOnArchive :: SessionId -> Int -> IO ()
    {- ^ An archive was stored (its id, and how many turns it has): the
    session's sandbox records a snapshot on it (@todos/session-sandbox.md@ §7).
    -}
    }

{- | Run the root session of @agents-exe run@: the agent gets the hooks of
its front-end (detached helpers in memory, the mail router, tail calls and
compaction), and 'runUntilBlockedWith' replaces its frame on 'ContinueAs'
mail and at its compaction threshold. The detached helpers die with it.
-}
runRootSession :: FrameEnv -> Agent (LlmTurnContent, Session) -> Session -> IO (Either (LlmTurnContent, Session) Session)
runRootSession env agent0 session0 = do
    node <- readIORef env.feFrame.rfNode
    let router = env.feSpawn.seRouter
        agent =
            withContinueAs (oneShotContinueAs env.feFrame agent0.ctxMailbox) $
                withSpawnSession (oneShotSpawnSession env.feSpawn session0.sessionId node) $
                    withMailRouter router $
                        agent0
    registerOwnMailbox router session0.sessionId Nothing agent
    runUntilBlockedWith (Just (oneShotFrameSwitch env)) env.feConvId agent session0
        `finally` cancelSpawnedSessions env.feSpawn.seSpawned

{- | The 'ctxContinueAs' hook of a run's root session: the request is posted
as control mail to the session's own mailbox, and the loop does the swap.
-}
oneShotContinueAs :: RunFrame -> Maybe Mailbox -> ContinueAs
oneShotContinueAs frame mMailbox call = case mMailbox of
    Nothing -> pure (Left TailCall.noSessionToContinue)
    Just mb -> do
        current <- readIORef frame.rfNode
        let known = case call.ccTarget of
                Nothing -> True
                Just slug -> Maybe.isJust ((call.ccNarrowing.snNode >>= fromDynamic) Applicative.<|> findHelperBelow current slug)
        if not known
            then pure $ Left ("no such helper: " <> Maybe.fromMaybe "" call.ccTarget)
            else do
                rid <- UUID.toText <$> UUIDv4.nextRandom
                atomicModifyIORef' frame.rfPending (\m -> (Map.insert rid call.ccNarrowing m, ()))
                let req = ContinueRequest rid call.ccTarget (Just call.ccPrompt) call.ccReason True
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
                pure $ either (Left . Text.pack . show) (const (Right rid)) sent

-- | A helper below a node, at any depth, by slug.
findHelperBelow :: OSAgentNode -> Text -> Maybe OSAgentNode
findHelperBelow node slug = go node.osNodeChildren
  where
    go :: [OSAgentNode] -> Maybe OSAgentNode
    go [] = Nothing
    go (c : cs)
        | Base.slug c.osNodeConfig == slug = Just c
        | otherwise = go c.osNodeChildren Applicative.<|> go cs

{- | How the root session of a run continues in a new frame: the old turns
are stored as an archive session next to it, and the session goes on with
one user turn, for the called agent (a tail call) or the same one (a
compaction).
-}
oneShotFrameSwitch :: FrameEnv -> FrameSwitch (LlmTurnContent, Session)
oneShotFrameSwitch env = FrameSwitch{fsContinue = continue, fsCompact = compact}
  where
    frame = env.feFrame

    continue :: Agent (LlmTurnContent, Session) -> Session -> ContinueRequest -> IO (Either Text (Agent (LlmTurnContent, Session), Session))
    continue agent sess req = do
        pending <- atomicModifyIORef' frame.rfPending (\m -> (Map.delete req.crId m, Map.lookup req.crId m))
        current <- readIORef frame.rfNode
        case (req.crPrompt, pending) of
            (Nothing, _) -> pure (Left "the request has no prompt")
            (_, Nothing) -> pure (Left "the request is unknown to this process")
            (Just prompt, Just narrowing) -> case req.crTarget of
                Nothing -> Right <$> newFrame agent current sess req prompt
                Just slug -> case (narrowing.snNode >>= fromDynamic) Applicative.<|> findHelperBelow current slug of
                    Nothing -> pure (Left ("no such helper: " <> slug))
                    Just declared -> do
                        -- Bindings addressed at the helper wrap a copy of its tools.
                        calledNode <-
                            if null narrowing.snHere
                                then pure declared
                                else do
                                    rawTools <- readTVarIO declared.osNodeTools
                                    let toolBindings = [Binding (sbTool sb) (sbArg sb) (Literal (sbValue sb)) Omit | sb <- narrowing.snHere]
                                    wrapped <- newTVarIO (map (Bindings.applyBindings toolBindings) rawTools)
                                    pure declared{osNodeTools = wrapped}
                        built <- env.feBuildAgent calledNode
                        let called =
                                withContinueAs (oneShotContinueAs frame agent.ctxMailbox) $
                                    withSpawnSession (oneShotSpawnSession env.feSpawn sess.sessionId calledNode) $
                                        withMailRouter env.feSpawn.seRouter $
                                            agentWithSessionProgress env.feProgress $
                                                built
                                                    { ctxParams = Map.union narrowing.snWith built.ctxParams
                                                    , ctxInheritedBindings = narrowing.snRest
                                                    , ctxMailbox = agent.ctxMailbox
                                                    }
                        traverse_ shutdownAsyncEngine agent.ctxAsyncEngine
                        frame' <- newFrame called current sess req prompt
                        writeIORef frame.rfNode calledNode
                        pure (Right frame')

    -- Archive the turns and build the session's new first turn.
    newFrame :: Agent (LlmTurnContent, Session) -> OSAgentNode -> Session -> ContinueRequest -> Text -> IO (Agent (LlmTurnContent, Session), Session)
    newFrame agent' fromNode sess req prompt = do
        let archiveId = archiveSessionId sess.sessionId req.crId
        SessionStore.storeSession env.feStore (SessionStore.sessionIdToConversationId archiveId) (archiveOf archiveId sess)
        env.feOnArchive archiveId (length sess.turns)
        (sess1, envelopes) <- receiveMailForTurn agent' False sess
        sPrompt <- agent'.sysPrompt
        sTools <- agent'.sysTools
        registered <- env.feSpawn.seRouter.mrList
        tid <- newTurnId
        let kept = carriedMail (headTurnMail sess <> envelopes)
            helpers =
                [ HelperLine sid info.miAgentSlug info.miStatus
                | (sid, info) <- registered
                , info.miParent == Just sess.sessionId
                , info.miRelation == Just RelationDetached
                ]
            header = continuationHeader archiveId (Just (Base.slug fromNode.osNodeConfig)) (length sess.turns) helpers
            carried = mailQuery kept
            files = filter (`notElem` maybe [] (.queryMedia) carried) env.feMedia
            query = mergeUserQueries (Just (UserQuery (header <> "\n\n" <> prompt) files)) carried
            turn =
                UserTurn
                    (UserTurnContent sPrompt sTools query [] kept)
                    (Just (calculateUserTurnByteUsage sPrompt sTools query []))
        writeIORef frame.rfFloor 0
        pure (agent', continuedSession archiveId tid turn sess1)

    -- §6, trigger 2: before a completion, over the agent's threshold.
    compact :: Agent (LlmTurnContent, Session) -> Session -> IO (Maybe (Agent (LlmTurnContent, Session), Session))
    compact agent sess = do
        node <- readIORef frame.rfNode
        floorBytes <- readIORef frame.rfFloor
        let cfg = Base.compaction node.osNodeConfig
            total = sessionTotalBytes sess
        case cfg >>= (.compactionContextBytes) of
            Just threshold
                | nextIsCompletion sess
                , null (runningToolCallIds sess)
                , compactionDue threshold floorBytes total -> do
                    summary <- try (summarise agent node cfg sess)
                    case summary of
                        Left (e :: SomeException)
                            | Maybe.isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
                        Right txt | not (Text.null (Text.strip txt)) -> do
                            rid <- UUID.toText <$> UUIDv4.nextRandom
                            let req = ContinueRequest ("auto-" <> rid) Nothing Nothing ContinueCompaction False
                            Just <$> newFrame agent node sess req (compactionPrompt txt (unansweredUserMessage sess))
                        _ -> do
                            -- The run goes on uncompacted; try again a tenth later.
                            writeIORef frame.rfFloor (nextCompactionFloor total)
                            Text.hPutStrLn stderr "compaction skipped: the summary failed or came back empty"
                            pure Nothing
            _ -> pure Nothing

    -- By the helper @compaction.summarizer@ names, run for its answer, or
    -- by the agent itself in one completion with no tools.
    summarise :: Agent (LlmTurnContent, Session) -> OSAgentNode -> Maybe Base.CompactionConfig -> Session -> IO Text
    summarise agent node cfg sess = do
        let request = summaryRequest (cfg >>= (.compactionInstructions)) sess
        case Base.compactionSummarizerSlug cfg >>= findHelperBelow node of
            Just helperNode -> do
                helperConv <- newConversationId
                helper <- env.feBuildHelper helperConv helperNode >>= agentSetQuery (UserQuery request [])
                helperSession <- Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
                (llmTurn, _) <- run helperConv helper helperSession
                pure (extractResponseText llmTurn.llmResponse)
            Nothing -> do
                sPrompt <- agent.sysPrompt
                (response, _) <- agent.complete (LlmCompletion sPrompt [] (Just (UserQuery request env.feMedia)) [] [] [] Nothing False)
                pure (extractResponseText response)

{- | JSON report printed when a one-shot run stops on deferred tool calls.

Lists the session id and each deferred call with its continuation token, so
the calls can be completed with @session complete@ and the run continued with
@session resume@.
-}
pausedReport :: Session -> Text
pausedReport sess =
    Text.decodeUtf8 $
        LByteString.toStrict $
            Aeson.encode $
                Aeson.object
                    [ "status" .= ("paused" :: Text)
                    , "reason" .= ("waiting for deferred tool calls" :: Text)
                    , "session_id" .= sess.sessionId
                    , "deferred_calls"
                        .= [ Aeson.object
                                    [ "tool" .= llmToolCallName tc.tcCall
                                    , "tool_call_id" .= providerToolCallId tc.tcCall
                                    , "continuation_token" .= tc.tcContinuation
                                    ]
                                 | PartialUserTurn partial _ <- take 1 sess.turns
                                 , tc <- partial.pTrackedToolCalls
                                 , tc.tcState == Deferred
                                 ]
                    ]

{- | Run a one-shot agent with optional file-based session storage.

This function uses OS-native types for agent execution.
-}
mainOneShotText ::
    Tracer IO Trace ->
    SessionStore ->
    Maybe FilePath ->
    Maybe Session ->
    Props ->
    Text ->
    IO ()
mainOneShotText tracer store mPath mSession props query = do
    mainOneShotTextWithThinking tracer store mPath mSession ThinkingNone [] Nothing props query

-- | Run a one-shot agent with configurable thinking output and media attachments.
mainOneShotTextWithThinking ::
    Tracer IO Trace ->
    SessionStore ->
    Maybe FilePath ->
    Maybe Session ->
    ThinkingOutput ->
    -- | Media attachments for multi-modal queries
    [MediaAttachment] ->
    -- | @--session-sandbox@: the root session's sandbox
    Maybe SandboxManager ->
    Props ->
    Text ->
    IO ()
mainOneShotTextWithThinking tracer store mPath mSession thinkingOut mediaAttachs mSandbox props query = do
    convId <- newConversationId
    withAgentTree props $ \x -> do
        case x of
            Errors errs -> do
                Text.hPutStrLn stderr ("cannot load the agent " <> Text.pack props.rootAgentFile <> ": " <> formatLoadingErrors errs)
                exitFailure
            Initialized tree -> do
                let config =
                        (fileStoringConfig store mSession mPath)
                            { thinkingOutput = thinkingOut
                            , mediaAttachments = mediaAttachs
                            , runSandbox = mSandbox
                            }
                let node = osTreeRoot tree
                -- @todos/session-sandbox.md@ §3: an agent with a sessionSandbox
                -- needs --session-sandbox, and an image the operator allows
                toolRuntime <- getToolRuntimeConfig
                refusals <- (<>) <$> checkSandboxNeeds mSandbox toolRuntime node <*> checkBudgetNeeds node
                if not (null refusals)
                    then do
                        mapM_ (Text.hPutStrLn stderr) refusals
                        exitFailure
                    else do
                        outcome <- try (try (try (runOneShotWithConfig store config convId tracer (apiKeys props) node query)))
                        case outcome of
                            Right (Right (Left NothingToSend)) -> do
                                let file = maybe "SESSIONFILE" Text.pack mPath
                                Text.hPutStrLn stderr $ "no prompt was given, and the last one of the session was answered: nothing was sent to the model. Give a prompt with -p, -f or on standard input. To read the session: agents-exe session-print " <> file
                                exitFailure
                            Left (RunSandboxFailed why) -> Text.hPutStrLn stderr why >> exitFailure
                            -- §4.4: a run the budget refused exits 75
                            -- (EX_TEMPFAIL) with the reason and the ETA, so a
                            -- cron job or a workflow engine can reschedule.
                            Right (Left (BudgetRefused refusal)) -> budgetExit refusal
                            Right (Right (Right (OneShotResult result stopped))) -> do
                                Text.putStrLn result
                                for_ stopped budgetExit

data SessionLoadingFailed = SessionLoadingFailed FilePath
    deriving (Show)
instance Exception SessionLoadingFailed

-- | Stopping result type that carries the final response text.
data OneShotResult = OneShotResult Text (Maybe Budget.Refusal)
    -- ^ The answer, and the budget refusal that ended the run, if one did (a @degrade@ wrap-up).

{- | The end of a one-shot run the budget stopped
(@todos/buckette-integration.md@ §4.4, Q7): the reason on stderr, exit 75.
-}
budgetExit :: Budget.Refusal -> IO a
budgetExit refusal = do
    Text.hPutStrLn stderr (Budget.refusalMessage refusal)
    exitWith (ExitFailure 75)

-- | Extract text from an LLM response.
extractResponseText :: LlmResponse -> Text
extractResponseText (LlmResponse txt _thinking _ _) = Maybe.fromMaybe "" txt

-- | Parse flavor from text, defaulting to OpenAIv1 if not recognized.
parseModelFlavor :: Text -> OpenAI.ModelFlavor
parseModelFlavor txt = Maybe.fromMaybe OpenAI.OpenAIv1 $ OpenAI.parseFlavor txt

{- | Converts an OSAgentNode into an Agent that stops when no tool calls are present.

The agent is built by 'buildAgent' with file-based storage keyed by the given
conversation ID; the optional path receives an extra copy of the session.
-}
nodeToAgent ::
    SessionStore ->
    Maybe FilePath ->
    ConversationId ->
    -- | The tracer for logging
    Tracer IO Trace ->
    -- | API keys for creating HTTP runtime
    LoadedApiKeys ->
    OSAgentNode ->
    IO (Agent (LlmTurnContent, Session))
nodeToAgent store mPath convId tracer loadedApiKeys node =
    nodeToAgentWithThinking store mPath ThinkingNone convId tracer loadedApiKeys node

-- | Converts an OSAgentNode into an Agent with configurable thinking output.
nodeToAgentWithThinking ::
    SessionStore ->
    Maybe FilePath ->
    ThinkingOutput ->
    ConversationId ->
    -- | The tracer for logging
    Tracer IO Trace ->
    -- | API keys for creating HTTP runtime
    LoadedApiKeys ->
    OSAgentNode ->
    IO (Agent (LlmTurnContent, Session))
nodeToAgentWithThinking store mPath thinkingOut convId tracer loadedApiKeys node = do
    agent <- buildAgent tracer (fileAgentDeps store loadedApiKeys) RootAgent convId node
    pure $
        agentWithSessionProgress (filepathStoreCallback mPath) $
            (tellingImagesLeftOut agent)
                { step = \sess -> do
                    action <- agent.step sess
                    -- Output thinking if present and configured
                    case action of
                        Stop (llmTurn, _) ->
                            case (thinkingOut, llmTurn.llmResponse.responseThinking) of
                                (ThinkingStdout, Just t) -> Text.putStrLn t
                                (ThinkingStderr, Just t) -> Text.hPutStrLn stderr t
                                _ -> pure ()
                        _ -> pure ()
                    pure action
                }

-- | Say on stderr when the model answered without an image or a file, because its provider refused it.
tellingImagesLeftOut :: Agent r -> Agent r
tellingImagesLeftOut agent =
    agent
        { complete = \completion -> do
            answer <- agent.complete completion
            for_ (imagesLeftOut (fst answer)) $ Text.hPutStrLn stderr . imagesLeftOutText
            pure answer
        }

{- | Creates a callback that stores session progress to a file.
This is useful for creating an 'OnSessionProgress' handler that persists to disk.
-}
fileStoringCallback :: SessionStore -> ConversationId -> OnSessionProgress
fileStoringCallback store convId progress =
    case progress of
        SessionUpdated sess -> SessionStore.storeSession store convId sess
        SessionCompleted sess -> SessionStore.storeSession store convId sess
        SessionStarted sess -> SessionStore.storeSession store convId sess
        SessionFailed sess _ -> SessionStore.storeSession store convId sess

{- | Set a one-shot agent's query.

Per @todos/session-mailbox.md@ (Phase 1, "TUI and one-shot post
'UserMessage'"), the query is pre-loaded as one 'UserMessage' envelope on a
fresh in-memory mailbox rather than answered through 'usrQuery': the first
receive point (R1) folds it into the run's first user turn. 'usrQuery' is
left untouched for embedders that still rely on it with
@ctxMailbox = Nothing@.
-}
agentSetQuery :: forall r. UserQuery -> Agent r -> IO (Agent r)
agentSetQuery query = agentWithMessage 0 (Just (FromUser Nothing, query))

{- | 'agentSetQuery' for a session that has read mail up to this cursor in an
earlier run, or with no message at all. The mailbox is there either way: the
run's own mail (tail calls, helpers' reports) goes through it.
-}
agentWithMessage :: forall r. Cursor -> Maybe (Sender, UserQuery) -> Agent r -> IO (Agent r)
agentWithMessage cursor mMessage agent = do
    mb <- newInMemoryMailboxFrom cursor
    for_ mMessage $ \(sender, query) ->
        mb.mbSend Outgoing{outId = Nothing, outStartsRun = False, outFrom = sender, outPriority = Normal, outHops = 0, outBody = UserMessage query}
    pure agent{ctxMailbox = Just mb}

{- | Register an agent's own mailbox on the router under its session id
(Phase 4, D12), so a spawned descendant -- or a sibling, if one is ever
addressable in this process -- can 'send-message' back to it. A no-op if
the agent has no mailbox (e.g. 'ctxInterruptCompletions'-style embedding
without one).
-}
registerOwnMailbox :: MailRouter -> SessionId -> Maybe SessionId -> Agent r -> IO ()
registerOwnMailbox router sid mParent agent = case agent.ctxMailbox of
    Nothing -> pure ()
    Just mb -> do
        _ <- router.mrRegister sid (MailboxInfo Nothing mParent "running" MailScopeSubtree MailScopeChildren Nothing) mb
        pure ()

-- | Cancel every session thread started by 'oneShotSpawnSession' for this run.
cancelSpawnedSessions :: TVar [Async ()] -> IO ()
cancelSpawnedSessions spawnedVar = readTVarIO spawnedVar >>= mapM_ cancel

{- | What the @run@ front-end keeps for its detached helper sessions
(@todos/helper-call-modes.md@ §7.6): they live in this process's memory and
die with the root.
-}
data SpawnEnv = SpawnEnv
    { seStore :: SessionStore
    , seTracer :: Tracer IO Trace
    , seApiKeys :: LoadedApiKeys
    , seRouter :: MailRouter
    , seSpawned :: TVar [Async ()]
    -- ^ Every helper thread, cancelled with the root ('cancelSpawnedSessions').
    , seHelpers :: TVar (Map.Map SessionId (Async (), SessionSummary))
    -- ^ Each helper's thread and what @helpers {"op": "status"}@ says of it.
    }

-- | A fresh 'SpawnEnv', with its own 'MailRouter' and no helper yet.
newSpawnEnv :: SessionStore -> Tracer IO Trace -> LoadedApiKeys -> IO SpawnEnv
newSpawnEnv store tracer loadedApiKeys = do
    spawnedVar <- newTVarIO []
    helpersVar <- newTVarIO Map.empty
    router <- helperRouter helpersVar <$> newMailRouter
    pure $ SpawnEnv store tracer loadedApiKeys router spawnedVar helpersVar

{- | The run's 'MailRouter' with what the @helpers@ tool asks of it: a
helper's summary as its thread last reported it, and stopping one by
cancelling its thread (in @run@ a stopped helper is over: there is no
stored session to start again).
-}
helperRouter :: TVar (Map.Map SessionId (Async (), SessionSummary)) -> MailRouter -> MailRouter
helperRouter helpersVar router =
    router
        { mrSummary = \sid -> fmap snd . Map.lookup sid <$> readTVarIO helpersVar
        , mrStop = \sid ->
            (Map.lookup sid <$> readTVarIO helpersVar) >>= \case
                Nothing -> pure (Left "unknown helper session")
                Just (thread, summary) -> do
                    cancel thread
                    pure $ Right $ if summary.ssumStatus == "running" then "stopped" else summary.ssumStatus
        }

{- | The @run@ front-end's hook for a detached helper
(@todos/helper-call-modes.md@ §4.1, §7.6): @prompt_agent_\<slug\> {"mode":
"detached"}@ and the @spawn-session@ capability both come here. The helper
is the node the calling tool hands over, else one found by slug below the
caller, at any depth. It is narrowed as the call says, the same way an
in-tool call narrows its helper.

The child runs as its own thread with its own in-memory mailbox, tracked so
that it is cancelled with the root. This returns as soon as the child
exists. The child gets the header and the @message_parent@ tool; each time
its run ends, its answer is mailed to its parent as a 'HelperReport', and it
then waits for mail (its parent's @helpers {"op": "send"}@) to run again. A
root that wants the answers waits for them (@helpers {"op": "wait"}@): the
process ends with the root's run.
-}
oneShotSpawnSession ::
    SpawnEnv ->
    SessionId ->
    OSAgentNode ->
    Text ->
    SubagentNarrowing ->
    Text ->
    IO (Either Text SessionId)
oneShotSpawnSession env ownSid node slug narrowing text =
    case (narrowing.snNode >>= fromDynamic) Applicative.<|> findHelper node.osNodeChildren of
        Nothing -> pure $ Left ("no such helper: " <> slug)
        Just declared -> do
            registered <- env.seRouter.mrList
            let existing = [() | (_, info) <- registered, info.miParent == Just ownSid, info.miRelation == Just RelationDetached]
                limit = Maybe.fromMaybe Base.defaultMaxDetachedHelpers (Base.maxDetachedHelpers node.osNodeConfig)
            if length existing >= limit
                then
                    pure . Left $
                        "this session already has "
                            <> Text.pack (show (length existing))
                            <> " detached helper sessions, the most it may have ("
                            <> Text.pack (show limit)
                            <> ")"
                else start declared
  where
    findHelper :: [OSAgentNode] -> Maybe OSAgentNode
    findHelper [] = Nothing
    findHelper (c : cs)
        | Base.slug c.osNodeConfig == slug = Just c
        | otherwise = findHelper c.osNodeChildren Applicative.<|> findHelper cs

    start :: OSAgentNode -> IO (Either Text SessionId)
    start declared = do
        childSession <- Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
        let childSid = childSession.sessionId
            -- Stored under the id its parent's model knows it by.
            childConvId = SessionStore.sessionIdToConversationId childSid
        -- Bindings addressed at the helper wrap a copy of its tools.
        childNode <-
            if null narrowing.snHere
                then pure declared
                else do
                    rawTools <- readTVarIO declared.osNodeTools
                    let toolBindings = [Binding (sbTool sb) (sbArg sb) (Literal (sbValue sb)) Omit | sb <- narrowing.snHere]
                    wrapped <- newTVarIO (map (Bindings.applyBindings toolBindings) rawTools)
                    pure declared{osNodeTools = wrapped}
        let deps = (fileAgentDeps env.seStore env.seApiKeys){adSessionTools = [Helpers.messageParentTool], adHelperSession = True, adParentSession = Just ownSid}
        -- @todos/buckette-integration.md@ §7, D7: the share its caller took
        -- is the detached helper's, for each of its runs.
        Delegation.claimToken narrowing.snBudget (budgetSessionKey childConvId)
        built <- buildAgent env.seTracer deps RootAgent childConvId childNode
        let narrowedAgent =
                built
                    { ctxParams = Map.union narrowing.snWith built.ctxParams
                    , ctxInheritedBindings = narrowing.snRest
                    }
            header = Helpers.detachedHelperHeader childSid ownSid (Just (Base.slug node.osNodeConfig))
        childAgentWithQuery <- agentSetQuery (UserQuery (header <> text) []) narrowedAgent
        let childAgent =
                withSpawnSession (oneShotSpawnSession env childSid childNode) $
                    withMailRouter env.seRouter $
                        childAgentWithQuery
            childSlug = Base.slug declared.osNodeConfig
            info status =
                MailboxInfo
                    { miAgentSlug = Just childSlug
                    , miParent = Just ownSid
                    , miStatus = status
                    , miMailScope = Maybe.fromMaybe MailScopeSubtree (Base.mailScope declared.osNodeConfig)
                    , miInterruptScope = Maybe.fromMaybe MailScopeChildren (Base.interruptScope declared.osNodeConfig)
                    , miRelation = Just RelationDetached
                    }
            setStatus :: Text -> Session -> IO ()
            setStatus status sess = do
                for_ childAgent.ctxMailbox $ \mb -> env.seRouter.mrRegister childSid (info status) mb
                atomically $
                    modifyTVar' env.seHelpers $
                        Map.adjust (fmap (const (SessionSummary status (length sess.turns) (lastAnswer sess)))) childSid
            report :: SessionStatus -> Maybe Text -> Session -> IO ()
            report status answer sess =
                when (narrowing.snReport == ReportFinal) $ do
                    parent <- env.seRouter.mrLookup ownSid
                    for_ parent $ \(_, mb) ->
                        mb.mbSend
                            Outgoing
                                { outId = Nothing
                                , outStartsRun = False
                                , outFrom = FromSession childSid (Just childSlug)
                                , outPriority = Normal
                                , outHops = runMailHops sess
                                , outBody = HelperReport childSid status answer
                                }
            -- One run, its report, then the wait for the parent's next mail.
            loop :: Session -> IO ()
            loop sess = do
                setStatus "running" sess
                outcome <- try (runUntilBlocked childConvId childAgent sess)
                -- §4.3: each run of the helper settles what it holds.
                getBudgetEnv >>= mapM_ (\benv -> Budget.endRun benv (budgetSessionKey childConvId) (either (const "failed") (const "idle") outcome))
                case outcome of
                    Left (e :: SomeException)
                        | Maybe.isJust (fromException e :: Maybe SomeAsyncException) -> do
                            setStatus "stopped" sess
                            throwIO e
                        | otherwise -> do
                            setStatus "failed" sess
                            report StatusFailed (Just (exceptionText e)) sess
                    Right (Right paused) -> setStatus "waiting_external" paused
                    Right (Left (_, finalSession)) -> do
                        setStatus "idle" finalSession
                        report StatusIdle (truncateHelperAnswer childSid <$> lastAnswer finalSession) finalSession
                        next <- awaitMailTurn finalSession
                        loop next
            awaitMailTurn :: Session -> IO Session
            awaitMailTurn sess = do
                (sess1, envelopes) <- receiveMailForTurn childAgent True sess
                case mailQuery envelopes of
                    Nothing -> awaitMailTurn sess1
                    Just query -> do
                        sPrompt <- childAgent.sysPrompt
                        sTools <- childAgent.sysTools
                        tid <- newTurnId
                        let turn = UserTurn (UserTurnContent sPrompt sTools (Just query) [] envelopes) Nothing
                        pure sess1{turns = turn : sess1.turns, turnId = tid}
        for_ childAgent.ctxMailbox $ \mb -> env.seRouter.mrRegister childSid (info "running") mb
        thread <- async $ do
            -- The thread's own entry exists before its first status update.
            atomically $ readTVar env.seHelpers >>= \m -> unless (Map.member childSid m) retry
            loop childSession
        atomically $ do
            modifyTVar' env.seSpawned (thread :)
            modifyTVar' env.seHelpers (Map.insert childSid (thread, SessionSummary "running" 0 Nothing))
        pure $ Right childSid

-- | The text of a session's most recent answer: its newest 'LlmTurn' that has some.
lastAnswer :: Session -> Maybe Text
lastAnswer sess =
    case [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText], not (Text.null txt)] of
        (txt : _) -> Just txt
        [] -> Nothing
