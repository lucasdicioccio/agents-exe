{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests for the session runner and the host.
module RunnerTests (
    tests,

    -- * Fixtures, reused by "HostClientTests"
    testHost,
    deferAll,
    backgroundAll,
    firstThen,
    onceThen,
    remoteCall,
    slowCall,
    gatedTool,
    singleToken,
    message,
    expectRight,
    currentSession,
    responseTexts,
    sessionTexts,
    hasBackgroundCall,
    sessionLeftRunning,
    waitUntil,
    withPausedCall,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, flushTQueue, newTVarIO, readTVarIO, writeTVar)
import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.List (group, sortOn)
import qualified Data.List as List
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as CByteString
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.IORef as IORef
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Database.SQLite.Simple (open)
import Prod.Tracer (Tracer (..), silent)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import System.Agents.AgentStore (HelperError (..), StoredAgent (..))
import System.Agents.AgentFactory
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Coordination (noCoordination)
import System.Agents.Host.Runner
import System.Agents.OS.Conversation (ToolCallConfig (..), registerToolCallComponents)
import System.Agents.OS.Core.World (allEntitiesWithComponent, getComponent, newWorld)
import System.Agents.OS.Events (OSEmission (..), newQueueEmitter)
import System.Agents.OneShot (oneShotSpawnSession, newSpawnEnv, SpawnEnv (..))
import System.Agents.Session.Async (ContinuationStore (..), mkSqliteContinuationStore)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Mailbox (MailStore (..), Mailbox (..), MailboxInfo (..), MailRouter (..), newDurableMailbox, newInMemoryMailbox, newMailRouter)
import System.Agents.Session.MailStore (mkSqliteMailStore)
import System.Agents.Session.WatchStore (mkSqliteWatchStore)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.ToolRegistration (ToolRegistration (..), registerIOScriptInLLM, registerSystemTools)
import System.Agents.Tools.Base (CallResult (..), toolRun)
import qualified System.Agents.Tools.SystemToolbox as SystemTools
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.Context (ToolExecutionContext (..), ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.Context as Ctx
import qualified System.Agents.Tools.SystemToolbox.Mail as Mail
import System.Agents.Tools.SystemToolbox.Types (
    QueryError (..),
    SendMessageParams (..),
    SendMessageResult (..),
    SpawnSessionParams (..),
    SpawnSessionResult (..),
 )

tests :: TestTree
tests =
    testGroup
        "Session runner"
        [ testCase "a deferred call completed with auto-resume leads to a final answer" deferredFlowTest
        , testCase "concurrent completions of one turn both land" concurrentCompletionsTest
        , testCase "messages are refused during a run and accepted after" postMessageTest
        , testCase "an interrupt message is posted as Interrupt-priority mail" postMessageInterruptTest
        , testCase "a background call started in one run is picked up by the next" engineKeptTest
        , testCase "cancelling stops the run and its background calls" cancelTest
        , testCase "sessions left running are recovered, their calls orphaned" recoveryTest
        , testCase "recovery fails running calls that lost a secret parameter with params_required" recoveryParamsRequiredTest
        , testCase "recovery keeps persisted non-secret session parameters" recoveryKeepsPersistedParamsTest
        , testCase "a tool result delivered before a restart is not sent again as mail after it" restartDeliversResultOnceTest
        , testCase "a call that ended just before the process died: the next request holds its result once" restartAdoptsMailedResultTest
        , testCase "a background call marked rerunOnRestart is run again after a restart in the middle" restartRerunsCallTest
        , testCase "recovery resumes a session left running with a rerunOnRestart call" recoveryRerunsCallTest
        , testCase "a pause asked for before the restart holds the re-run back until a resume" recoveryKeepsPauseTest
        , testCase "a cancelled run's rerunOnRestart calls are not run again" cancelledRunNotRerunTest
        , testCase "awaitRun waits for the run or the timeout" awaitRunTest
        , testCase "deleting cascades to sub-sessions and continuations; sub-sessions have their root's owner" deleteTest
        , testCase "idle sessions are evicted and come back on demand" evictionTest
        , testCase "withHost loads agents and serves sessions from a database file" withHostTest
        , testCase "a subscriber skips other sessions' events" subscribeFilterTest
        , testCase "stored agents survive a restart; a file agent hides a stored one" storedAgentsTest
        , testCase "a stored agent runs its stored bash tools and its stored helpers" storedAgentToolsTest
        , testCase "a stored agent's helpers must be stored and must not form a cycle" storedAgentHelperErrorsTest
        , testCase "the server's MailRouter resolves a stored session on demand" serverMailRouterTest
        , testCase "send-message delivers agent-to-agent mail the recipient can read" sendMessageTest
        , testCase "send-message refuses a recipient outside the sender's subtree" sendMessageScopeDenialTest
        , testCase "a send-message reply carries hops one past the mail it answers" sendMessageHopsTest
        , testCase "spawn-session starts a durable child session that answers by mail" spawnSessionTest
        , testCase "Control Pause stops a run and leaves calls running by default" controlPauseTest
        , testCase "pauseCancelsCalls makes Control Pause cancel attached calls" controlPauseCancelsCallsTest
        , testCase "a paused session refuses ordinary messages by default" controlPauseRefusesMessagesByDefaultTest
        , testCase "resumeOnAnyMail lets postMessage wake a paused session" controlResumeOnAnyMailTest
        , testCase "wakeOn excluding \"user\" still refuses an ordinary message" wakeOnExcludesUserTest
        , testCase "Control (CancelCalls ids) cancels one attached call" controlCancelCallsTest
        , testCase "cancelAttachedCalls cancels the running call without needing its id" cancelAllAttachedTest
        , testCase "cancelAttachedCalls cancels a call while the loop is blocked waiting on it" cancelAllAttachedDuringWaitTest
        , testCase "pauseSession stops a run and leaves calls running by default" pauseSessionTest
        , testCase "a background call reports tool.started and tool.completed events" toolCallEventsTest
        , testCase "a background call reports tool.progressed events through ctxEmit" toolCallProgressedEventsTest
        , testCase "a sub-agent call reports subcall.started and subcall.completed on the parent's stream" subcallEventsTest
        , testCase "in-tool helpers under an OS World: both levels are reported, and a call's entity names its child" (nestedInToolHelpersTest False)
        , testCase "in-tool helpers under an OS World: a failing helper is a failed call, reported once per level" (nestedInToolHelpersTest True)
        , testCase "a sub-agent call to a declared helper runs it as a real session (smParent, tool result)" subcallAsSessionTest
        , testCase "send-to-tool-call reaches a helper that still works on its call" sendToToolCallTest
        , testCase "cancelling the parent's run cancels the child session it started" subcallCancelChildTest
        , testCase "a narrowed sub-agent call ('with') runs as a real session and binds the value" subcallNarrowedAsSessionTest
        , testCase "watch-session forwards a matching tool.completed event as mail" watchSessionTest
        , testCase "watch-session does not forward a non-matching event" watchSessionFilterTest
        , testCase "unwatch-session stops forwarding" unwatchSessionTest
        , testCase "watch-session refuses a target outside the watcher's subtree" watchSessionScopeDenialTest
        , testCase "a watch survives a restart via recoverOnStartup" watchSurvivesRestartTest
        , testCase "a watch forwards all that happens after it is registered, once and in order" watchForwardsAllTest
        , testCase "a watched event reaches a watcher that is being loaded" watchForwardsToLoadingWatcherTest
        , testCase "a watch goes on after an event that could not be stored" watchOutlivesFailureTest
        , testCase "a watch whose deadline passed is not recovered" expiredWatchNotRecoveredTest
        , testCase "run's spawn-session resolves a helper slug into a registered child session" oneShotSpawnSessionTest
        , testCase "run's spawn-session refuses an unknown helper slug" oneShotSpawnSessionUnknownSlugTest
        , testCase "event sequence numbers are strictly increasing" eventSeqIncreasingTest
        , testCase "replay after N returns exactly the events after N, from the ring" replayAfterNTest
        , testCase "replay across the boundary into live events has no gap or duplicate" replayLiveBoundaryTest
        , testCase "a ring smaller than the run's events reports replay unavailable" replayUnavailableTest
        , testCase "replay after a sequence number ahead of the server's own is unavailable" replayFutureSeqTest
        , testCase "an owner-scoped subscription only sees that owner's events" ownerScopeTest
        , testCase "session.created and session.deleted are emitted" sessionCreatedDeletedTest
        , testCase "createSessionAs with no message creates an idle session with no turn and starts no run" createNoMessageTest
        , testCase "listSessions filters by owner and reflects a live session's current status" listSessionsRunnerTest
        , testCase "sendMail with Control StopRun stops a run" sendMailStopRunTest
        , testCase "sendMail with AgentMessage wakes a paused session when wakeOn/resumeOnAnyMail allow it" sendMailAgentMessageWakesPausedTest
        , testCase "listMail lists all mail, or only what is still unread" listMailTest
        , testCase "forkSession with no at_turn copies the whole session" forkWholeTest
        , testCase "forkSession with at_turn keeps that turn and every older one" forkAtTurnTest
        , testCase "forkSession with a new agent slug rebinds the fork" forkWithNewAgentTest
        , testCase "forkSession refuses a turn index out of range" forkUnknownTurnTest
        , testCase "forkSession refuses an unknown agent slug" forkUnknownAgentTest
        , testCase "forkSession's status is derived from its own turns, not shared with the source" forkDoesNotShareStatusTest
        ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

deferredFlowTest :: Assertion
deferredFlowTest = do
    node <- testNode deferAll
    host <- testHost [node] (\_ c -> firstThen [remoteCall "call_1"] c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "fetch it") (Just UntilBlocked)
        let sid = meta.smSessionId
        (blocked, active) <- expectRight =<< awaitRun runner sid 5
        (blocked.smStatus, active) @?= (StatusWaitingExternal, False)
        token <- singleToken runner sid
        next <- subscribeSession runner sid
        _ <- expectRight =<< completeCall runner token (TextResponse "42") True Map.empty
        kinds <- eventsUntilStopped next
        assertBool ("events: " <> show kinds) (take 1 kinds == ["session.updated"] && "run.started" `elem` kinds && last kinds == "run.stopped")
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sess <- currentSession runner sid
        assertBool "tool result delivered" ("42" `elem` responseTexts sess)
        again <- completeCall runner token (TextResponse "43") True Map.empty
        again @?= Left (TokenAlreadyCompleted token)

concurrentCompletionsTest :: Assertion
concurrentCompletionsTest = do
    node <- testNode deferAll
    host <- testHost [node] (\_ c -> firstThen [remoteCall "call_1", remoteCall "call_2"] c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "fetch both") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        sess0 <- currentSession runner sid
        [t1, t2] <- pure [t | v <- pendingDeferredCalls sess0, Just t <- [v.dcvToken]]
        (r1, r2) <-
            concurrently
                (completeCall runner t1 (TextResponse "first") True Map.empty)
                (completeCall runner t2 (TextResponse "second") True Map.empty)
        _ <- expectRight r1
        _ <- expectRight r2
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner sid 5)
        sess <- currentSession runner sid
        let texts = responseTexts sess
        assertBool ("both results: " <> show texts) ("first" `elem` texts && "second" `elem` texts)

postMessageTest :: Assertion
postMessageTest = do
    gate <- newEmptyMVar
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> readMVar gate >> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        -- Phase 3 (@todos/session-mailbox.md@, G2): a busy session now
        -- accepts mail instead of refusing it; it is folded in at the run's
        -- next receive point rather than added as a turn right away.
        accepted <- postMessage runner sid (message "too early") (Just UntilBlocked) Map.empty
        either (\e -> assertFailure ("expected mail to be accepted, got " <> show e)) (const (pure ())) accepted
        putMVar gate ()
        (idle, _) <- expectRight =<< awaitRun runner sid 5
        idle.smStatus @?= StatusIdle
        -- Too late for that run's receive points, it got one of its own
        -- ("MessageAfterAnswerTests").
        (map (.envBody) <$> (expectRight =<< listMail runner sid True)) >>= (@?= [])
        answered <- currentSession runner sid
        _ <- expectRight =<< postMessage runner sid (message "and again") (Just UntilBlocked) Map.empty
        (idle2, _) <- expectRight =<< awaitRun runner sid 5
        idle2.smStatus @?= StatusIdle
        sess <- currentSession runner sid
        let answers :: Session -> Int
            answers s = length [() | LlmTurn{} <- s.turns]
        answers sess @?= answers answered + 1
        stillIdle <- postMessage runner sid (message "fine") Nothing Map.empty
        fmap (.smStatus) stillIdle @?= Right StatusReady

{- | A message posted with @interrupt: true@ against a busy session is
delivered as 'Interrupt'-priority mail (R3a\/R4), not 'Normal' -- what
distinguishes it, per §4, is that it pre-empts attached calls\/an in-flight
completion instead of waiting behind them.
-}
postMessageInterruptTest :: Assertion
postMessageInterruptTest = do
    gate <- newEmptyMVar
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> readMVar gate >> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        accepted <- postMessage runner sid (NewMessage "urgent" [] True) (Just UntilBlocked) Map.empty
        either (\e -> assertFailure ("expected mail to be accepted, got " <> show e)) (const (pure ())) accepted
        let router = serverMailRouter runner
        mTarget <- router.mrLookup sid
        case mTarget of
            Nothing -> assertFailure "session has no mailbox"
            Just (_, mb) -> do
                envelopes <- atomically (mbUnread mb 0)
                let priorities = [e.envPriority | e <- envelopes, UserMessage q <- [e.envBody], q.queryText == "urgent"]
                priorities @?= [Interrupt]
        putMVar gate ()
        _ <- expectRight =<< awaitRun runner sid 5
        pure ()

engineKeptTest :: Assertion
engineKeptTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    host <- testHost [node] (\_ c -> firstThen [slowCall] c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        -- Second step: starts the background call, then yields while it runs.
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- expectRight =<< awaitRun runner sid 5
        running <- currentSession runner sid
        assertBool "a call runs in the background" (hasRunningCall running)
        putMVar gate ()
        threadDelay 100_000
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sess <- currentSession runner sid
        assertBool ("result of the background call: " <> show (responseTexts sess)) (any ("slow result" `Text.isInfixOf`) (responseTexts sess))

cancelTest :: Assertion
cancelTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    -- Late results reach the LLM as a message, not as tool responses, so the
    -- LLM must call the tool only once.
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
        let sid = meta.smSessionId
        -- The LLM answers with a placeholder for the call, then the run waits
        -- for the call's late result.
        waitUntil $ hasBackgroundCall <$> currentSession runner sid
        cancelled <- expectRight =<< cancelRun runner sid
        cancelled.smStatus @?= StatusReady
        (_, active) <- expectRight =<< awaitRun runner sid 1
        active @?= False
        again <- cancelRun runner sid
        again @?= Left (NoActiveRun sid)
        -- The next run delivers the cancellation to the LLM.
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sess <- currentSession runner sid
        assertBool ("call reported cancelled: " <> show (sessionTexts sess)) (any ("cancelled" `Text.isInfixOf`) (sessionTexts sess))

-- | A session a previous process left mid-turn, with one background call still 'Running'.
sessionLeftRunning :: SessionId -> IO Session
sessionLeftRunning sid = do
    sess0 <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    callId <- newToolCallId
    let running =
            TrackedToolCall callId slowCall Running Nothing Nothing (AppliedPolicy (RunAsync Nothing) Nothing) Nothing False Nothing Nothing Nothing Nothing
        llm = LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Aeson.Null Nothing) [slowCall]) Nothing
        partial = PartialUserTurn (PartialUserTurnContent (SystemPrompt "sys") [] Nothing [running] [] False) Nothing
    pure sess0{turns = partial : llm : sess0.turns}

recoveryTest :: Assertion
recoveryTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    sid <- newSessionId
    sess <- sessionLeftRunning sid
    now <- getCurrentTime
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        Just (_, meta) <- getSession runner sid
        meta.smStatus @?= StatusReady
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- expectRight =<< awaitRun runner sid 5
        resumed <- currentSession runner sid
        assertBool ("orphaned: " <> show (responseTexts resumed)) (any ("orphaned" `Text.isInfixOf`) (responseTexts resumed))

recoveryParamsRequiredTest :: Assertion
recoveryParamsRequiredTest = do
    node <- testNode "{\"parameters\": [{\"name\": \"api_token\", \"secret\": true, \"scope\": \"session\"}]}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    sid <- newSessionId
    sess <- sessionLeftRunning sid
    now <- getCurrentTime
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        Just (recoveredSess, meta) <- getSession runner sid
        meta.smStatus @?= StatusReady
        meta.smStatusDetail @?= Just "params_required: api_token"
        let calls = [tc | PartialUserTurn p _ <- recoveredSess.turns, tc <- p.pTrackedToolCalls]
        map (.tcState) calls @?= [Failed]
        assertBool ("names the parameter: " <> show calls) (any (maybe False (("api_token" `Text.isInfixOf`) . renderResponse) . (.tcResult)) calls)
        -- Resuming blind is refused; resupplying the secret lets the run go on.
        blind <- resume runner sid StepOnce Map.empty
        blind @?= Left (MissingRequiredParams ["api_token"])
        _ <- expectRight =<< resume runner sid StepOnce (Map.fromList [("api_token", Aeson.String "s3cret")])
        _ <- expectRight =<< awaitRun runner sid 5
        -- The run went on to the LLM, which was told why the call failed.
        Just (resumed, afterMeta) <- getSession runner sid
        afterMeta.smStatus @?= StatusIdle
        afterMeta.smStatusDetail @?= Nothing
        let told = [renderResponse r | PartialUserTurn p _ <- resumed.turns, (_, r) <- partialToolMessages p]
        assertBool ("told the LLM: " <> show told) (any ("api_token" `Text.isInfixOf`) told)
  where
    renderResponse (TextResponse t) = t
    renderResponse other = Text.pack (show other)

recoveryKeepsPersistedParamsTest :: Assertion
recoveryKeepsPersistedParamsTest = do
    node <- testNode "{\"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\"}]}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    sid <- newSessionId
    sess <- sessionLeftRunning sid
    now <- getCurrentTime
    let tenant = Map.fromList [("tenant", Aeson.String "acme")]
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning, smParams = tenant} sess
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        Just (_, meta) <- getSession runner sid
        meta.smStatusDetail @?= Nothing
        meta.smParams @?= tenant
        -- The persisted value is back in memory: no resupply needed, and it is kept across the store.
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- expectRight =<< awaitRun runner sid 5
        Just (_, after) <- getSession runner sid
        after.smParams @?= tenant

{- | The engine announces every finished call as (durable) mail, which nothing
reads until the next receive point: the next round of tool calls. After a
restart that mail used to be sent to the model with that round, on top of the
tool's result it already had.
-}
restartDeliversResultOnceTest :: Assertion
restartDeliversResultOnceTest = do
    gate <- newEmptyMVar
    putMVar gate ()
    node <- testNode backgroundAllRunSync
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    asked <- newIORef ([] :: [LlmCompletion])
    host <- testHost [node] (\_ c -> modifyIORef' asked (c :) >> firstThen [slowCall] c)
    sid <- withSessionRunner host $ \runner1 -> do
        meta <- expectRight =<< createSession runner1 "test-agent" (message "go") (Just UntilBlocked)
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner1 meta.smSessionId 5)
        sess <- currentSession runner1 meta.smSessionId
        slowResults (sessionTexts sess) @?= 1
        pure meta.smSessionId
    withSessionRunner host $ \runner2 -> do
        _ <- recoverOnStartup runner2
        _ <- expectRight =<< postMessage runner2 sid (message "and now?") (Just UntilBlocked) Map.empty
        waitUntil $ (== 2) . length . answersOf <$> currentSession runner2 sid
        sess <- currentSession runner2 sid
        -- One result per round, and the request that ends the second round
        -- holds that round's result alone.
        slowResults (sessionTexts sess) @?= 2
        (latest : _) <- readIORef asked
        fmap (.queryText) latest.completeQuery @?= Nothing
        map snd latest.completeToolResponses @?= [TextResponse "slow result"]
  where
    slowResults :: [Text] -> Int
    slowResults = sum . map (Text.count "slow result")
    answersOf :: Session -> [()]
    answersOf sess = [() | LlmTurn c _ <- sess.turns, null c.llmToolCalls]

{- | The process died after the call's result was recorded as mail and before
the session was stored with it: the call is still 'Running' in the store. The
result is taken from the mail, as the call's tool message.
-}
restartAdoptsMailedResultTest :: Assertion
restartAdoptsMailedResultTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    sid <- newSessionId
    sess <- sessionLeftRunning sid
    now <- getCurrentTime
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess
    [callId] <- pure [tc.tcId | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls]
    mb <- newDurableMailbox host.hostMail sid
    sent <- mb.mbSend (Outgoing Nothing False (FromToolCall callId) Normal 0 (ToolCallFinished callId Completed (TextResponse "real result")))
    either (assertFailure . show) (const (pure ())) sent
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner sid 5)
        _ <- expectRight =<< postMessage runner sid (message "and now?") (Just UntilBlocked) Map.empty
        waitUntil $ any (("and now?" `Text.isInfixOf`)) . sessionTexts <$> currentSession runner sid
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner sid 5)
        after <- currentSession runner sid
        responseTexts after @?= ["real result"]
        sum (map (Text.count "real result") (sessionTexts after)) @?= 1

{- | A restart in the middle of a background call: the first runner stops
while the call runs, and a second runner on the same store starts the call
again by itself and delivers its result. The tool is marked as safe to run
twice; 'recoveryTest' shows what happens to one that is not.
-}
restartRerunsCallTest :: Assertion
restartRerunsCallTest = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    node <- testNode backgroundAllRerun
    atomically $ writeTVar node.osNodeTools [countedGatedTool runs gate]
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    sid <- withSessionRunner host $ \runner1 -> do
        meta <- expectRight =<< createSession runner1 "test-agent" (message "go") (Just UntilBlocked)
        waitUntil $ hasBackgroundCall <$> currentSession runner1 meta.smSessionId
        pure meta.smSessionId
    -- The first process is gone, with the thread of the call: the store
    -- holds a session that was running, and a call that never ended.
    readIORef runs >>= (@?= 1)
    Just (left, leftMeta) <- host.hostBackend.sbLoadMeta sid
    leftMeta.smStatus @?= StatusRunning
    assertBool "the call is stored as running" (hasBackgroundCall left)
    withSessionRunner host $ \runner2 -> do
        recovered <- recoverOnStartup runner2
        recovered @?= [sid]
        -- Nobody resumes the session: recovery itself starts the call again.
        waitUntil $ (== 2) <$> readIORef runs
        putMVar gate ()
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner2 sid 5)
        sess <- currentSession runner2 sid
        let texts = sessionTexts sess
        assertBool ("result of the second run: " <> show texts) (any ("slow result" `Text.isInfixOf`) texts)
        assertBool ("not orphaned: " <> show texts) (not (any ("orphaned" `Text.isInfixOf`) texts))
        assertBool ("not cancelled: " <> show texts) (not (any ("cancelled" `Text.isInfixOf`) texts))
        readIORef runs >>= (@?= 2)

{- | The same from a session a dead process left behind (nothing of that
process is in memory here): one re-run is in the call's policy, so recovery
starts a run that executes the call.
-}
recoveryRerunsCallTest :: Assertion
recoveryRerunsCallTest = recoveredWithRerun False

recoveryKeepsPauseTest :: Assertion
recoveryKeepsPauseTest = recoveredWithRerun True

recoveredWithRerun :: Bool -> Assertion
recoveredWithRerun pausedBefore = do
    gate <- newEmptyMVar
    putMVar gate ()
    runs <- newIORef (0 :: Int)
    node <- testNode backgroundAllRerun
    atomically $ writeTVar node.osNodeTools [countedGatedTool runs gate]
    host <- testHost [node] (\_ c -> mockCompletion c)
    sid <- newSessionId
    sess <- rerunnable <$> sessionLeftRunning sid
    now <- getCurrentTime
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess
    when pausedBefore $ do
        mb <- newDurableMailbox host.hostMail sid
        void $ expectRight =<< mb.mbSend (Outgoing Nothing False (FromUser Nothing) Normal 0 (Control Pause))
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        when pausedBefore $ do
            (paused, _) <- expectRight =<< awaitRun runner sid 5
            paused.smStatus @?= StatusPaused
            readIORef runs >>= (@?= 0)
            void $ expectRight =<< resume runner sid UntilBlocked Map.empty
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner sid 5)
        readIORef runs >>= (@?= 1)
        resumed <- currentSession runner sid
        -- As the call's tool message, or late, depending on how fast it ran.
        assertBool ("result delivered: " <> show (sessionTexts resumed)) (any ("slow result" `Text.isInfixOf`) (sessionTexts resumed))
        assertBool ("not orphaned: " <> show (sessionTexts resumed)) (not (any ("orphaned" `Text.isInfixOf`) (sessionTexts resumed)))
  where
    rerunnable sess = sess{turns = map turn sess.turns}
    turn (PartialUserTurn p u) = PartialUserTurn p{pTrackedToolCalls = map call p.pTrackedToolCalls} u
    turn t = t
    call tc = tc{tcPolicy = AppliedPolicy (Decorate [WithRerunOnRestart 1] (RunAsync Nothing)) Nothing}

{- | Cancelling a run cancels its calls on purpose. A later process must not
start them again: the next run reports them, as it does for any tool.
-}
cancelledRunNotRerunTest :: Assertion
cancelledRunNotRerunTest = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    node <- testNode backgroundAllRerun
    atomically $ writeTVar node.osNodeTools [countedGatedTool runs gate]
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    sid <- withSessionRunner host $ \runner1 -> do
        meta <- expectRight =<< createSession runner1 "test-agent" (message "go") (Just UntilBlocked)
        let sid = meta.smSessionId
        -- The LLM got a placeholder; the run waits for the late result.
        waitUntil $ (not . null . backgroundCalls) <$> currentSession runner1 sid
        _ <- expectRight =<< cancelRun runner1 sid
        pure sid
    putMVar gate ()
    withSessionRunner host $ \runner2 -> do
        recovered <- recoverOnStartup runner2
        recovered @?= []
        _ <- expectRight =<< resume runner2 sid UntilBlocked Map.empty
        waitUntil $ (== StatusIdle) . (.smStatus) . fst <$> (expectRight =<< awaitRun runner2 sid 5)
        readIORef runs >>= (@?= 1)
        sess <- currentSession runner2 sid
        assertBool ("reported lost: " <> show (sessionTexts sess)) (any ("orphaned" `Text.isInfixOf`) (sessionTexts sess))

awaitRunTest :: Assertion
awaitRunTest = do
    gate <- newEmptyMVar
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> readMVar gate >> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        (waiting, active) <- expectRight =<< awaitRun runner sid 0.1
        (waiting.smStatus, active) @?= (StatusRunning, True)
        putMVar gate ()
        (done, stillActive) <- expectRight =<< awaitRun runner sid 5
        (done.smStatus, stillActive) @?= (StatusIdle, False)
        missing <- newSessionId
        unknown <- awaitRun runner missing 0.1
        fmap fst unknown @?= Left (UnknownSession missing)

-------------------------------------------------------------------------------
-- forkSession (G6)
-------------------------------------------------------------------------------

-- | With no @at_turn@, a fork copies every turn, records
-- 'forkedFromSessionId', keeps the source's agent, and starts no run.
forkWholeTest :: Assertion
forkWholeTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        (sourceSess, _) <- maybe (assertFailure "source session missing") pure =<< getSession runner sid

        forked <- expectRight =<< forkSession runner (Just "alice") sid Nothing Nothing
        (forked.smSessionId /= sid) @? "the fork has a fresh session id"
        forked.smAgent @?= Just "test-agent"
        forked.smOwner @?= Just "alice"
        (active, _) <- expectRight =<< awaitRun runner forked.smSessionId 0.2
        active.smSessionId @?= forked.smSessionId -- no run started

        (forkedSess, _) <- maybe (assertFailure "forked session missing") pure =<< getSession runner forked.smSessionId
        forkedSess.forkedFromSessionId @?= Just sid
        forkedSess.turns @?= sourceSess.turns

-- | @at_turn@ (a 0-based index into 'turns', newest first, matching the
-- TUI's own turn navigation) keeps that turn and every older one, the
-- same truncation @handleForkAtTurn@ performs in the TUI.
forkAtTurnTest :: Assertion
forkAtTurnTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        (sourceSess, _) <- maybe (assertFailure "source session missing") pure =<< getSession runner sid
        assertBool "at least two turns to fork a prefix of" (length sourceSess.turns >= 2)

        forked <- expectRight =<< forkSession runner Nothing sid (Just 1) Nothing
        (forkedSess, _) <- maybe (assertFailure "forked session missing") pure =<< getSession runner forked.smSessionId
        forkedSess.turns @?= drop 1 sourceSess.turns

-- | An @agent@ slug rebinds the fork to another agent instead of the
-- source's own (also how "continue with another agent" is done: a fork at
-- the head with a new agent).
forkWithNewAgentTest :: Assertion
forkWithNewAgentTest = do
    node1 <- testNode "{}"
    node2 <- testNode "{\"slug\": \"other-agent\"}"
    host <- testHost [node1, node2] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5

        forked <- expectRight =<< forkSession runner Nothing sid Nothing (Just "other-agent")
        forked.smAgent @?= Just "other-agent"

-- | A turn index outside @[0, length turns)@ is refused with 'UnknownTurn'.
forkUnknownTurnTest :: Assertion
forkUnknownTurnTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        result <- forkSession runner Nothing sid (Just 999) Nothing
        result @?= Left (UnknownTurn sid 999)

-- | An unknown @agent@ slug is refused with 'UnknownAgent', same as
-- 'createSessionAs'.
forkUnknownAgentTest :: Assertion
forkUnknownAgentTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        result <- forkSession runner Nothing sid Nothing (Just "no-such-agent")
        result @?= Left (UnknownAgent "no-such-agent")

-- | A fork's status is derived from the turns it copied, independently of
-- whatever happens to the source afterwards (pausing the source here does
-- not pause its fork).
forkDoesNotShareStatusTest :: Assertion
forkDoesNotShareStatusTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5

        forked <- expectRight =<< forkSession runner Nothing sid Nothing Nothing
        forked.smStatus @?= StatusIdle
        let forkedSid = forked.smSessionId

        _ <- expectRight =<< pauseSession runner sid
        -- The mailbox is checked before any step, so this stops at once.
        _ <- expectRight =<< postMessage runner sid (message "more") (Just UntilBlocked) Map.empty
        (paused, _) <- expectRight =<< awaitRun runner sid 5
        paused.smStatus @?= StatusPaused

        (_, forkedMeta) <- maybe (assertFailure "forked session missing") pure =<< getSession runner forkedSid
        forkedMeta.smStatus @?= StatusIdle

deleteTest :: Assertion
deleteTest = do
    gate <- newEmptyMVar
    child <- testNode "{\"slug\": \"child\"}"
    parent <-
        testNode
            "{\"slug\": \"parent\", \"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"defer\", \"reason\": \"external\"}, \"rules\": [{\"tool\": \"io_prompt_agent_child\", \"disposition\": {\"tag\": \"runSync\"}}]}}"
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child"
                then readMVar gate >> mockCompletion c
                else firstThen [childCall, remoteCall "call_2"] c
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar parent.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child "parent" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSessionAs runner (Just "alice") "parent" (Just (message "delegate")) (Just UntilBlocked) Map.empty
        let sid = meta.smSessionId
            children = map (.smSessionId) <$> host.hostBackend.sbQuery allSessionsQuery{sqParent = Just sid}
        waitUntil $ not . null <$> children
        [childSid] <- children
        owners <- mapM (sessionOwner runner) [sid, childSid]
        owners @?= [Just (Just "alice"), Just (Just "alice")]
        busyParent <- deleteSession runner sid DryRun
        -- The child runs as a session of its own: its run is the first busy one found.
        busyParent @?= Left (RunInProgress childSid)
        busyChild <- deleteSession runner childSid DeleteForReal
        busyChild @?= Left (RunInProgress childSid)
        putMVar gate ()
        (blocked, _) <- expectRight =<< awaitRun runner sid 5
        blocked.smStatus @?= StatusWaitingExternal
        plan <- expectRight =<< deleteSession runner sid DryRun
        plan @?= DeletionPlan [childSid, sid] 1 True 0 0
        stillThere <- mapM (getSession runner) [childSid, sid]
        length [() | Just _ <- stillThere] @?= 2
        rows <- host.hostContinuations.csCountSession sid
        rows @?= 1
        done <- expectRight =<< deleteSession runner sid DeleteForReal
        done @?= DeletionPlan [childSid, sid] 1 False 0 0
        gone <- mapM (getSession runner) [childSid, sid]
        length [() | Just _ <- gone] @?= 0
        host.hostContinuations.csCountSession sid >>= (@?= 0)
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\"}"

evictionTest :: Assertion
evictionTest = do
    node <- testNode "{}"
    host0 <- testHost [node] (\_ c -> mockCompletion c)
    let host = host0{hostLiveSessionTtl = 0.1}
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") Nothing
        let sid = meta.smSessionId
        (.rsLiveSessions) <$> runnerStats runner >>= (@?= 1)
        waitUntil $ (== 0) . (.rsLiveSessions) <$> runnerStats runner
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (idle, _) <- expectRight =<< awaitRun runner sid 5
        idle.smStatus @?= StatusIdle

withHostTest :: Assertion
withHostTest =
    withSystemTempDirectory "agents-host" $ \dir -> do
        let agentFile = dir </> "smoke.json"
            keysFile = dir </> "keys.json"
            dbFile = dir </> "agents.db"
        writeFile agentFile $
            "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {\"slug\": \"smoke\", \"apiKeyId\": \"none\", \"flavor\": \"OpenAIv1\", "
                <> "\"modelUrl\": \"http://127.0.0.1:1\", \"modelName\": \"mock\", \"announce\": \"smoke test\", "
                <> "\"systemPrompt\": [\"You are a test\"], \"builtinToolboxes\": [], \"mcpServers\": []}}"
        writeFile keysFile "{\"keys\": []}"
        let cfg = (defaultHostConfig [agentFile] (Just keysFile) dbFile){hcCompletion = Just (const mockCompletion)}
        withHost cfg silent $ \host -> do
            hostFileAgents host >>= \agents -> Map.keys agents @?= ["smoke"]
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "smoke" (message "hello") (Just UntilBlocked)
                (idle, _) <- expectRight =<< awaitRun runner meta.smSessionId 5
                idle.smStatus @?= StatusIdle
                unknown <- createSession runner "nobody" (message "hello") Nothing
                fmap (.smSessionId) unknown @?= Left (UnknownAgent "nobody")
        doesFileExist dbFile >>= assertBool "database file created"

subscribeFilterTest :: Assertion
subscribeFilterTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        a <- expectRight =<< createSession runner "test-agent" (message "first") Nothing
        b <- expectRight =<< createSession runner "test-agent" (message "second") Nothing
        next <- subscribeSession runner b.smSessionId
        -- Session a's events come first in the stream.
        _ <- expectRight =<< resume runner a.smSessionId UntilBlocked Map.empty
        _ <- expectRight =<< awaitRun runner a.smSessionId 5
        _ <- expectRight =<< resume runner b.smSessionId UntilBlocked Map.empty
        kinds <- eventsUntilStopped next
        assertBool ("events of b: " <> show kinds) ("run.started" `elem` kinds)

storedAgentsTest :: Assertion
storedAgentsTest =
    withSystemTempDirectory "agents-stored" $ \dir -> do
        let keysFile = dir </> "keys.json"
            dbFile = dir </> "agents.db"
            agentFile slug = dir </> (slug <> ".json")
            config slug extra =
                "{\"slug\": \""
                    <> slug
                    <> "\", \"apiKeyId\": \"none\", \"flavor\": \"OpenAIv1\", "
                    <> "\"modelUrl\": \"http://127.0.0.1:1\", \"modelName\": \"mock\", \"announce\": \"test\", "
                    <> "\"systemPrompt\": [\"You are a test\"]"
                    <> extra
                    <> "}"
            writeAgentFile slug = writeFile (agentFile slug) ("{\"tag\": \"OpenAIAgentDescription\", \"contents\": " <> config slug "" <> "}")
            decodeAgent txt = either (assertFailure . ("bad config: " <>)) pure (Aeson.eitherDecode (LBS8.pack txt))
            cfg files = (defaultHostConfig (map agentFile files) (Just keysFile) dbFile){hcCompletion = Just (const mockCompletion)}
        writeFile keysFile "{\"keys\": []}"
        writeAgentFile "smoke"
        helper <- decodeAgent (config "helper" "")
        withHost (cfg ["smoke"]) silent $ \host -> do
            first <- putStoredAgent host (Just "alice") helper
            fmap snd first @?= Right True
            second <- putStoredAgent host (Just "alice") helper
            fmap snd second @?= Right False
            withFiles <- decodeAgent (config "files" ", \"autoEnableSkills\": [\"some-skill\"]")
            fmap snd <$> putStoredAgent host Nothing withFiles >>= (@?= Left (AgentUsesFiles ["autoEnableSkills"]))
            smoke <- decodeAgent (config "smoke" "")
            fmap snd <$> putStoredAgent host Nothing smoke >>= (@?= Left (AgentDefinedByFile "smoke"))
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "helper" (message "hello") (Just UntilBlocked)
                (idle, _) <- expectRight =<< awaitRun runner meta.smSessionId 5
                idle.smStatus @?= StatusIdle
        -- After a restart the stored agent is back.
        withHost (cfg ["smoke"]) silent $ \host ->
            Map.keys <$> hostAllAgents host >>= (@?= ["helper", "smoke"])
        -- A file agent with the same slug hides it, and the skip is traced.
        writeAgentFile "helper"
        traces <- newIORef []
        let tracer = Tracer $ \t -> atomicModifyIORef' traces (\ts -> (t : ts, ()))
        withHost (cfg ["smoke", "helper"]) tracer $ \host -> do
            agents <- hostAllAgents host
            [slug | (slug, (FromFile, _)) <- Map.toList agents] @?= ["helper", "smoke"]
            deleteStoredAgent host "helper" >>= (@?= Left (AgentDefinedByFile "helper"))
        skipped <- readIORef traces
        [slug | HostStoredAgentSkipped slug _ <- skipped] @?= ["helper"]
        -- Deleted agents stay deleted.
        withHost (cfg ["smoke"]) silent $ \host -> do
            deleteStoredAgent host "helper" >>= (@?= Right ())
            deleteStoredAgent host "helper" >>= (@?= Left (NoStoredAgent "helper"))
        withHost (cfg ["smoke"]) silent $ \host ->
            Map.keys <$> hostAllAgents host >>= (@?= ["smoke"])

-- | A stored agent's configuration, as JSON, with extra fields.
storedAgentJson :: String -> String -> IO Base.Agent
storedAgentJson slug extra =
    either (assertFailure . ("bad config: " <>)) pure $
        Aeson.eitherDecode $
            LBS8.pack $
                "{\"slug\": \""
                    <> slug
                    <> "\", \"apiKeyId\": \"none\", \"flavor\": \"OpenAIv1\", "
                    <> "\"modelUrl\": \"http://127.0.0.1:1\", \"modelName\": \"mock\", \"announce\": \"test\", "
                    <> "\"systemPrompt\": [\"You are a test\"], "
                    <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}"
                    <> extra
                    <> "}"

-- | A bash tool that prints a line, and appends it to a file when given one.
storedTool :: String -> String -> Maybe FilePath -> Text
storedTool slug line marker =
    Text.pack $
        unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "  describe) echo '{\"slug\": \"" <> slug <> "\", \"description\": \"a stored tool\", \"args\": []}' ;;"
            , "  run) echo '" <> line <> "'" <> maybe "" (\f -> "; echo '" <> line <> "' >> '" <> f <> "'") marker <> " ;;"
            , "esac"
            ]

{- | The acceptance case of stored tool directories and helpers: a stored
agent whose bash tool comes from its stored files, and whose helper is
another stored agent with a stored bash tool of its own. Both survive a
restart, and replacing the helper reaches the agent that calls it.
-}
storedAgentToolsTest :: Assertion
storedAgentToolsTest =
    withSystemTempDirectory "agents-stored-tools" $ \dir -> do
        let keysFile = dir </> "keys.json"
            marker = dir </> "helper-ran"
            complete :: OSAgentNode -> Completion
            complete node c
                | not (null c.completeToolResponses) = mockCompletion c
                | Base.slug node.osNodeConfig == "boss" =
                    pure
                        ( LlmResponse Nothing Nothing Aeson.Null Nothing
                        , [openAICall "call_1" "bash_greet" "{}", openAICall "call_2" "io_prompt_agent_helper" "{\"what\": \"help\"}"]
                        )
                | otherwise = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [openAICall "call_3" "bash_shout" "{}"])
            cfg = (defaultHostConfig [] (Just keysFile) (dir </> "agents.db")){hcCompletion = Just complete}
            runBoss host = withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "boss" (message "go") (Just UntilBlocked)
                (idle, _) <- expectRight =<< awaitRun runner meta.smSessionId 10
                idle.smStatus @?= StatusIdle
                responseTexts <$> currentSession runner meta.smSessionId
            helperRuns = lines <$> readFile marker
        writeFile keysFile "{\"keys\": []}"
        helper <- storedAgentJson "helper" ", \"bashToolboxes\": [{\"tag\": \"SingleTool\", \"contents\": {\"Path\": \"bin/shout.sh\"}}]"
        boss <- storedAgentJson "boss" ", \"toolDirectory\": \"tools\", \"extraAgents\": [{\"slug\": \"helper\"}]"
        let bossFiles = Map.fromList [("tools/greet.sh", storedTool "greet" "hello from a stored tool" Nothing)]
            helperFiles line = Map.fromList [("bin/shout.sh", storedTool "shout" line (Just marker))]
        withHost cfg silent $ \host -> do
            -- The helper has to exist before the agent that names it.
            fmap snd <$> putStoredAgentWithFiles host Nothing boss bossFiles
                >>= (@?= Left (AgentHelperError (UnknownHelper "boss" "helper")))
            fmap snd <$> putStoredAgentWithFiles host Nothing helper (helperFiles "first") >>= (@?= Right True)
            fmap snd <$> putStoredAgentWithFiles host Nothing boss bossFiles >>= (@?= Right True)
            texts <- runBoss host
            assertBool ("the stored bash tool ran: " <> show texts) (any ("hello from a stored tool" `Text.isInfixOf`) texts)
            helperRuns >>= (@?= ["first"])
            -- Replacing the helper reloads the agent that calls it.
            fmap snd <$> putStoredAgentWithFiles host Nothing helper (helperFiles "second") >>= (@?= Right False)
            _ <- runBoss host
            helperRuns >>= (@?= ["first", "second"])
            deleteStoredAgent host "helper" >>= (@?= Left (AgentInUse "helper" ["boss"]))
        -- After a restart both are back, files included.
        withHost cfg silent $ \host -> do
            agents <- hostAllAgents host
            Map.keys agents @?= ["boss", "helper"]
            [Map.keys sa.saFiles | (FromDatabase sa, _) <- Map.elems agents] @?= [["tools/greet.sh"], ["bin/shout.sh"]]
            texts <- runBoss host
            assertBool ("the stored bash tool ran: " <> show texts) (any ("hello from a stored tool" `Text.isInfixOf`) texts)
            helperRuns >>= (@?= ["first", "second", "second"])
            deleteStoredAgent host "boss" >>= (@?= Right ())
            deleteStoredAgent host "helper" >>= (@?= Right ())

storedAgentHelperErrorsTest :: Assertion
storedAgentHelperErrorsTest =
    withSystemTempDirectory "agents-stored-helpers" $ \dir -> do
        let keysFile = dir </> "keys.json"
            cfg = (defaultHostConfig [] (Just keysFile) (dir </> "agents.db")){hcCompletion = Just (const mockCompletion)}
            refs slugs = ", \"extraAgents\": [" <> List.intercalate ", " ["{\"slug\": \"" <> s <> "\"}" | s <- slugs] <> "]"
            put host slug extra files = do
                agent <- storedAgentJson slug extra
                fmap snd <$> putStoredAgentWithFiles host Nothing agent (Map.fromList files)
        writeFile keysFile "{\"keys\": []}"
        withHost cfg silent $ \host -> do
            put host "a" (refs ["nobody"]) [] >>= (@?= Left (AgentHelperError (UnknownHelper "a" "nobody")))
            put host "a" (refs ["a"]) [] >>= (@?= Left (AgentHelperError (HelperCycle ["a", "a"])))
            put host "c" "" [] >>= (@?= Right True)
            put host "b" (refs ["c"]) [] >>= (@?= Right True)
            put host "a" (refs ["b", "c"]) [] >>= (@?= Right True)
            -- c -> a would close the cycle c -> a -> b -> c.
            put host "c" (refs ["a"]) [] >>= (@?= Left (AgentHelperError (HelperCycle ["c", "a", "b", "c"])))
            -- The refused edit left the stored agents as they were.
            agents <- hostAllAgents host
            [(slug, map (Base.slug . (.osNodeConfig)) node.osNodeChildren) | (slug, (_, node)) <- Map.toList agents]
                @?= [("a", ["b", "c"]), ("b", ["c"]), ("c", [])]
            -- Paths stay inside the agent's own directory, and a helper takes no path.
            put host "d" ", \"toolDirectory\": \"../tools\"" []
                >>= (@?= Left (AgentInvalidPaths ["toolDirectory '../tools' must be a relative path without '..'"]))
            put host "d" "" [("/etc/tool.sh", "")]
                >>= (@?= Left (AgentInvalidPaths ["file '/etc/tool.sh' must be a relative path without '..'"]))
            put host "d" ", \"extraAgents\": [{\"slug\": \"c\", \"path\": \"c.json\"}]" []
                >>= (@?= Left (AgentInvalidPaths ["extraAgents entry 'c' names a stored agent by slug and takes no path"]))

-- | 'serverMailRouter' (@todos/session-mailbox.md@, Phase 4) resolves any
-- stored session on demand, without needing prior registration.
serverMailRouterTest :: Assertion
serverMailRouterTest = do
    node <- testNode "{}"
    host <- testHost [node] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner meta.smSessionId 5
        let router = serverMailRouter runner
        found <- router.mrLookup meta.smSessionId
        case found of
            Nothing -> assertFailure "expected the just-created session to be found"
            Just (info, _mb) -> info.miAgentSlug @?= Just "test-agent"
        listed <- router.mrList
        meta.smSessionId `elem` map fst listed @?= True
        unknownSid <- SessionId <$> nextRandom
        unknownFound <- router.mrLookup unknownSid
        isJust unknownFound @?= False

-- | @send-message@ posts an 'AgentMessage' envelope the recipient's own
-- durable mailbox (hence its own R1/R2) will see.
sendMessageTest :: Assertion
sendMessageTest = do
    senderNode <- testNode "{}"
    recipientNode <- testNode "{}"
    host <- testHost [senderNode, recipientNode] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        senderMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner senderMeta.smSessionId 5
        -- §5's "Permissions": mailScope defaults to subtree, so the
        -- recipient must be the sender itself or a descendant. Spawn it as
        -- a child, exercising 'spawnSession' at the same time.
        recipientMeta <- expectRight =<< spawnSession runner senderMeta.smSessionId "test-agent" (message "hi")
        _ <- expectRight =<< awaitRun runner recipientMeta.smSessionId 5

        let router = serverMailRouter runner
            senderSid = senderMeta.smSessionId
            recipientSid = recipientMeta.smSessionId
            recipientText = case recipientSid of SessionId uuid -> UUID.toText uuid
        turnId <- newTurnId
        let ctx =
                (mkMinimalContext senderSid (sessionIdToConversationId senderSid) turnId dummyPortal)
                    { Ctx.ctxMailRouter = Just router
                    }
            params =
                SendMessageParams
                    { smpTo = recipientText
                    , smpText = "how's it going?"
                    , smpInReplyTo = Nothing
                    , smpExpectsReply = True
                    , smpInterrupt = False
                    }
        result <- Mail.sendMessageToSession ctx params
        sendResult <- expectRight result
        smrRecipientStatus sendResult @?= "idle"

        mb <- newDurableMailbox host.hostMail recipientSid
        unread <- atomically (mbUnread mb 0)
        case [e | e <- unread, matchesAgentMessage e] of
            [e] -> do
                e.envFrom @?= FromSession senderSid (Just "test-agent")
                case e.envBody of
                    AgentMessage txt _ expectsReply -> do
                        txt @?= "how's it going?"
                        expectsReply @?= True
                    other -> assertFailure ("expected AgentMessage, got " <> show other)
            other -> assertFailure ("expected exactly one AgentMessage envelope, got " <> show (length other))

-- | An unrelated session (no parent\/child relationship) is outside the
-- sender's default @mailScope: subtree@, so @send-message@ refuses it.
sendMessageScopeDenialTest :: Assertion
sendMessageScopeDenialTest = do
    senderNode <- testNode "{}"
    recipientNode <- testNode "{}"
    host <- testHost [senderNode, recipientNode] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        senderMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner senderMeta.smSessionId 5
        recipientMeta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner recipientMeta.smSessionId 5

        let router = serverMailRouter runner
            senderSid = senderMeta.smSessionId
            recipientText = case recipientMeta.smSessionId of SessionId uuid -> UUID.toText uuid
        turnId <- newTurnId
        let ctx =
                (mkMinimalContext senderSid (sessionIdToConversationId senderSid) turnId dummyPortal)
                    { Ctx.ctxMailRouter = Just router
                    }
            params =
                SendMessageParams
                    { smpTo = recipientText
                    , smpText = "hi there"
                    , smpInReplyTo = Nothing
                    , smpExpectsReply = False
                    , smpInterrupt = False
                    }
        result <- Mail.sendMessageToSession ctx params
        result @?= Left (SystemInfoError "not permitted to send to this session")

{- | A message that answers one already received (@in_reply_to@ set)
carries 'envHops' one past it; fresh mail (no @in_reply_to@) carries 0.

Relays root -> child -> grandchild, rather than a reply back up the tree,
because the default @mailScope: subtree@ only allows a sender to reach its
own descendants (see 'sendMessageScopeDenialTest'): a child cannot mail its
parent by default, so a literal "reply" can't be exercised here without
also changing scope. The hop-increment logic is identical either way --
what matters is that a message's own 'outHops' is computed from the mail
named by 'smpInReplyTo' in the *sender's own* received mail.
-}
sendMessageHopsTest :: Assertion
sendMessageHopsTest = do
    rootNode <- testNode "{}"
    childNode <- testNode "{}"
    grandchildNode <- testNode "{}"
    host <- testHost [rootNode, childNode, grandchildNode] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        rootMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let rootSid = rootMeta.smSessionId
        _ <- expectRight =<< awaitRun runner rootSid 5
        childMeta <- expectRight =<< spawnSession runner rootSid "test-agent" (message "hi")
        let childSid = childMeta.smSessionId
        _ <- expectRight =<< awaitRun runner childSid 5
        grandchildMeta <- expectRight =<< spawnSession runner childSid "test-agent" (message "hi")
        let grandchildSid = grandchildMeta.smSessionId
        _ <- expectRight =<< awaitRun runner grandchildSid 5

        let router = serverMailRouter runner
        turnId <- newTurnId
        let rootCtx =
                (mkMinimalContext rootSid (sessionIdToConversationId rootSid) turnId dummyPortal)
                    { Ctx.ctxMailRouter = Just router
                    }
        -- Fresh mail, root -> child: hops 0.
        firstResult <-
            expectRight
                =<< Mail.sendMessageToSession
                    rootCtx
                    SendMessageParams
                        { smpTo = sessionIdText childSid
                        , smpText = "ping"
                        , smpInReplyTo = Nothing
                        , smpExpectsReply = True
                        , smpInterrupt = False
                        }
        childMb <- newDurableMailbox host.hostMail childSid
        childUnread <- atomically (mbUnread childMb 0)
        firstEnvelope <- case [e | e <- childUnread, matchesAgentMessage e] of
            [e] -> pure e
            other -> assertFailure ("expected exactly one AgentMessage envelope, got " <> show (length other)) >> error "unreachable"
        firstEnvelope.envHops @?= 0

        -- Relayed, child -> grandchild, in reply to the mail child just
        -- received from root: hops 1.
        let childCtx =
                (mkMinimalContext childSid (sessionIdToConversationId childSid) turnId dummyPortal)
                    { Ctx.ctxMailRouter = Just router
                    }
        _ <-
            expectRight
                =<< Mail.sendMessageToSession
                    childCtx
                    SendMessageParams
                        { smpTo = sessionIdText grandchildSid
                        , smpText = "fyi"
                        , smpInReplyTo = Just (smrMessageId firstResult)
                        , smpExpectsReply = False
                        , smpInterrupt = False
                        }
        grandchildMb <- newDurableMailbox host.hostMail grandchildSid
        grandchildUnread <- atomically (mbUnread grandchildMb 0)
        case [e | e <- grandchildUnread, matchesAgentMessage e] of
            [e] -> e.envHops @?= 1
            other -> assertFailure ("expected exactly one AgentMessage envelope, got " <> show (length other))
  where
    sessionIdText :: SessionId -> Text
    sessionIdText (SessionId uuid) = UUID.toText uuid

-- | @spawn-session@ starts a durable child session recorded with the
-- caller as parent, which can then be reached by @send-message@.
spawnSessionTest :: Assertion
spawnSessionTest = do
    callerNode <- testNode "{}"
    helperNode <- testNode "{}"
    host <- testHost [callerNode, helperNode] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        callerMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let callerSid = callerMeta.smSessionId
        _ <- expectRight =<< awaitRun runner callerSid 5

        let router = serverMailRouter runner
        turnId <- newTurnId
        let ctx =
                (mkMinimalContext callerSid (sessionIdToConversationId callerSid) turnId dummyPortal)
                    { Ctx.ctxSpawnSession = Just (serverSpawnSession runner callerNode callerSid)
                    }
        result <- expectRight =<< Mail.spawnSession ctx SpawnSessionParams{sspAgent = "test-agent", sspMessage = "get started"}
        childSid <- case UUID.fromText (ssrSessionId result) of
            Just uuid -> pure (SessionId uuid)
            Nothing -> assertFailure "spawn-session did not return a valid session id" >> error "unreachable"

        (childMeta, _) <- expectRight =<< awaitRun runner childSid 5
        childMeta.smParent @?= Just callerSid

        childInfo <- router.mrLookup childSid
        case childInfo of
            Just (info, _) -> info.miParent @?= Just callerSid
            Nothing -> assertFailure "spawned session is not reachable via the MailRouter"

{- | 'System.Agents.OneShot.oneShotSpawnSession' (@todos/session-mailbox.md@,
Phase 4, §5) resolves @<slug>@ against the caller's own declared helpers and
returns immediately with a registered child session id, without waiting for
(or requiring) the child to actually answer -- so this only exercises the
resolution/registration/bookkeeping, not a real LLM round trip (there is no
fake-completion seam in @run@'s current design to drive one in a test).
-}
oneShotSpawnSessionTest :: Assertion
oneShotSpawnSessionTest = withSystemTempDirectory "oneshot-spawn-session" $ \dir -> do
    let store = mkSimpleSessionStore dir
    env <- newSpawnEnv store silent NoApiKeysFile
    let router = env.seRouter
        spawnedVar = env.seSpawned
    ownSid <- SessionId <$> nextRandom
    helperNode <- testNode "{}"
    callerNode <- testNode "{}"
    let callerWithHelper = callerNode{osNodeChildren = [helperNode]}
    result <- oneShotSpawnSession env ownSid callerWithHelper "test-agent" noNarrowing{snMode = CallDetached} "get started"
    childSid <- case result of
        Right sid -> pure sid
        Left err -> assertFailure ("expected spawn-session to succeed, got " <> Text.unpack err) >> error "unreachable"
    info <- router.mrLookup childSid
    case info of
        Just (mailboxInfo, _) -> mailboxInfo.miParent @?= Just ownSid
        Nothing -> assertFailure "spawned session is not reachable via the MailRouter"
    spawned <- readTVarIO spawnedVar
    length spawned @?= 1

-- | An unknown helper slug is refused rather than crashing or hanging.
oneShotSpawnSessionUnknownSlugTest :: Assertion
oneShotSpawnSessionUnknownSlugTest = withSystemTempDirectory "oneshot-spawn-session-unknown" $ \dir -> do
    let store = mkSimpleSessionStore dir
    env <- newSpawnEnv store silent NoApiKeysFile
    ownSid <- SessionId <$> nextRandom
    callerNode <- testNode "{}"
    result <- oneShotSpawnSession env ownSid callerNode "no-such-helper" noNarrowing{snMode = CallDetached} "hi"
    case result of
        Left _ -> pure ()
        Right sid -> assertFailure ("expected an unknown slug to be refused, got session " <> show sid)

-------------------------------------------------------------------------------
-- Sequence numbers, ring and replay (Phase 2a, G5)
-------------------------------------------------------------------------------

-- | Every event of one run, in order, replayed from the ring from the very
-- start (@after = EventSeq 0@, older than any real event).
runEventsFromRing :: SessionRunner -> SessionId -> IO [Event]
runEventsFromRing runner sid = do
    next <- expectSubscribed runner (OneSession sid) (Just (EventSeq 0))
    collectUntilStopped next

eventSeqIncreasingTest :: Assertion
eventSeqIncreasingTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        events <- runEventsFromRing runner sid
        assertBool "at least a few events" (length events >= 3)
        let seqs = map (.evSeq) events
        assertBool ("strictly increasing: " <> show seqs) (and (zipWith (<) seqs (drop 1 seqs)))

replayAfterNTest :: Assertion
replayAfterNTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        allEvents <- runEventsFromRing runner sid
        assertBool "at least two events to split" (length allEvents >= 2)
        let cut = head allEvents
        next <- expectSubscribed runner (OneSession sid) (Just cut.evSeq)
        replayed <- collectUntilStopped next
        replayed @?= drop 1 allEvents

-- | Subscribing with an @after@ still inside the ring, then generating more
-- events live, sees each event exactly once across the replay/live
-- boundary -- the point of taking the ring snapshot and the channel
-- duplicate in one STM transaction.
replayLiveBoundaryTest :: Assertion
replayLiveBoundaryTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        first <- expectRight =<< createSession runner "test-agent" (message "first") (Just UntilBlocked)
        let sid = first.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        before <- runEventsFromRing runner sid
        let cut = head before
        -- Subscribe for the replay + live boundary: 'before's own events
        -- past 'cut' replay first, then a second run's events come live.
        next <- expectSubscribed runner (OneSession sid) (Just cut.evSeq)
        got <- collectUntilStopped next
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        after <- collectUntilStopped next
        let seqs = map (.evSeq) (got <> after)
        assertBool "no gap or duplicate across the boundary" (and (zipWith (<) seqs (drop 1 seqs)))
        (seqs == nubOrd seqs) @? "no duplicate sequence numbers"
  where
    nubOrd = map head . group . sortOn id

replayUnavailableTest :: Assertion
replayUnavailableTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner_ (newSessionRunnerWith defaultRunnerConfig{rcEventRingSize = 2} host) $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        subscribe runner (OneSession sid) (Just (EventSeq 0)) >>= \case
            Left ReplayUnavailable -> pure ()
            Right _ -> assertFailure "expected replay to be unavailable with a 2-event ring"

-- | @after@ naming a sequence number this server never stamped (e.g. a
-- client that remembers an id from a previous process) is unavailable,
-- not silently treated as "go live": there is no way to tell whether
-- events between it and now were missed.
replayFutureSeqTest :: Assertion
replayFutureSeqTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        allEvents <- runEventsFromRing runner sid
        assertBool "at least one event" (not (null allEvents))
        let EventSeq n = maximum (map (.evSeq) allEvents)
        subscribe runner (OneSession sid) (Just (EventSeq (n + 1000))) >>= \case
            Left ReplayUnavailable -> pure ()
            Right _ -> assertFailure "expected replay to be unavailable for a sequence number ahead of the server's own"

ownerScopeTest :: Assertion
ownerScopeTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        alice <- expectRight =<< createSessionAs runner (Just "alice") "test-agent" (Just (message "hi")) Nothing Map.empty
        bob <- expectRight =<< createSessionAs runner (Just "bob") "test-agent" (Just (message "hi")) Nothing Map.empty
        next <- expectSubscribed runner (Owner (Just "alice")) Nothing
        _ <- expectRight =<< resume runner alice.smSessionId UntilBlocked Map.empty
        aliceEvents <- collectUntilStopped next
        assertBool "only alice's session" (all ((== Just alice.smSessionId) . (.evSession)) aliceEvents)
        _ <- expectRight =<< resume runner bob.smSessionId UntilBlocked Map.empty
        _ <- expectRight =<< awaitRun runner bob.smSessionId 5
        -- No event of bob's ever showed up on alice's subscription.
        stray <- timeout 200_000 next
        stray @?= Nothing

sessionCreatedDeletedTest :: Assertion
sessionCreatedDeletedTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        next <- expectSubscribed runner AllSessions Nothing
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") Nothing
        untilKind next "session.created"
        _ <- expectRight =<< deleteSession runner meta.smSessionId DeleteForReal
        untilKind next "session.deleted"
  where
    -- 'createSession' also emits 'session.updated' (the initial store);
    -- skip past anything that is not the kind under test.
    untilKind :: IO Event -> Text -> IO ()
    untilKind next kind = do
        mEv <- timeout 5_000_000 next
        case mEv of
            Nothing -> assertFailure ("no " <> Text.unpack kind <> " within 5 seconds")
            Just ev
                | eventKind ev.evBody == kind -> pure ()
                | otherwise -> untilKind next kind

-- | G2: 'createSessionAs' with no message stores an idle session with no
-- turn, emits 'SessionCreated', and starts no run even when a 'RunMode' is
-- given (a run needs something to step).
createNoMessageTest :: Assertion
createNoMessageTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSessionAs runner (Just "alice") "test-agent" Nothing (Just UntilBlocked) Map.empty
        meta.smStatus @?= StatusReady
        (sess, meta') <- maybe (assertFailure "session missing") pure =<< getSession runner meta.smSessionId
        sess.turns @?= []
        meta'.smStatus @?= StatusReady
        (afterWait, running) <- expectRight =<< awaitRun runner meta.smSessionId 1
        afterWait.smStatus @?= StatusReady
        running @?= False

{- | 'listSessions' on the runner (G6): filters like 'sbQuery' (an
owner query only sees that owner's sessions), and reflects this process's
own live, cached status for a session it is running, rather than only what
was last stored.
-}
listSessionsRunnerTest :: Assertion
listSessionsRunnerTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        alice <- expectRight =<< createSessionAs runner (Just "alice") "test-agent" (Just (message "hi")) Nothing Map.empty
        bob <- expectRight =<< createSessionAs runner (Just "bob") "test-agent" (Just (message "hi")) Nothing Map.empty
        onlyAlice <- listSessions runner allSessionsQuery{sqOwner = Just "alice"}
        map (.smSessionId) onlyAlice @?= [alice.smSessionId]
        _ <- expectRight =<< resume runner bob.smSessionId UntilBlocked Map.empty
        _ <- expectRight =<< awaitRun runner bob.smSessionId 5
        got <- listSessions runner allSessionsQuery{sqParent = Nothing}
        let bobStatus = [m.smStatus | m <- got, m.smSessionId == bob.smSessionId]
        bobStatus @?= [StatusIdle]

-- | Like 'withSessionRunner', with the runner already built (so tests can
-- pick a config other than the default, e.g. a small event ring).
withSessionRunner_ :: IO SessionRunner -> (SessionRunner -> IO a) -> IO a
withSessionRunner_ mkRunner = bracket mkRunner shutdownSessionRunner

{- | Get a session to the point where one call runs in the background,
using the deterministic 'StepOnce'-driven flow 'engineKeptTest' also uses:
first step issues the call, second step yields while it runs. Driving the
run one step at a time (rather than 'UntilBlocked' plus polling) makes
exactly when a run is (not) active, and thus when it next checks its
mailbox, independent of the async engine's own yield/attach timing.
-}
setUpBackgroundCall :: SessionRunner -> OSAgentNode -> IO SessionId
setUpBackgroundCall runner node = do
    meta <- expectRight =<< createSession runner (Base.slug node.osNodeConfig) (message "go") (Just StepOnce)
    let sid = meta.smSessionId
    _ <- expectRight =<< awaitRun runner sid 5
    _ <- expectRight =<< resume runner sid StepOnce Map.empty
    _ <- expectRight =<< awaitRun runner sid 5
    running <- currentSession runner sid
    assertBool "a call runs in the background" (hasRunningCall running)
    pure sid

-- | 'Control' 'Pause' mail stops a run at its next iteration, sets the
-- session's persisted status to 'StatusPaused', and (by default) leaves an
-- attached background call running.
controlPauseTest :: Assertion
controlPauseTest =
    withPausedCall backgroundAll (firstThen [slowCall]) (\runner sid -> sendControl runner sid Pause) $ \gate runner sid -> do
        -- An explicit 'resume' works regardless of the persisted status.
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle

-- | 'pauseCancelsCalls' makes 'Control' 'Pause' also cancel attached calls.
controlPauseCancelsCallsTest :: Assertion
controlPauseCancelsCallsTest = do
    complete <- onceThen [slowCall]
    withPausedCall backgroundAllPauseCancelsCalls complete (\runner sid -> sendControl runner sid Pause) $ \_ runner sid -> do
        -- Cancellation of the background call's thread is asynchronous, so
        -- (per 'cancelTest's established pattern) it isn't asserted right
        -- here against the just-persisted turn; the next run re-polls the
        -- OS entity and delivers the cancellation to the LLM.
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sess <- currentSession runner sid
        assertBool ("call reported cancelled: " <> show (sessionTexts sess)) (any ("cancelled" `Text.isInfixOf`) (sessionTexts sess))

-- | Without 'resumeOnAnyMail' (the default), 'postMessage' refuses an
-- ordinary message sent to a paused session.
controlPauseRefusesMessagesByDefaultTest :: Assertion
controlPauseRefusesMessagesByDefaultTest =
    withPausedCall backgroundAll (firstThen [slowCall]) (\runner sid -> sendControl runner sid Pause) $ \gate runner sid -> do
        refused <- postMessage runner sid (message "are you there") Nothing Map.empty
        case refused of
            Left (NotAcceptingMessages _ StatusPaused) -> pure ()
            other -> assertFailure ("expected a paused refusal, got " <> show other)
        putMVar gate ()

-- | With 'resumeOnAnyMail', 'postMessage' accepts a message into a paused
-- session and starts a run again.
controlResumeOnAnyMailTest :: Assertion
controlResumeOnAnyMailTest =
    withPausedCall backgroundAllResumeOnAnyMail (firstThen [slowCall]) (\runner sid -> sendControl runner sid Pause) $ \gate runner sid -> do
        accepted <- expectRight =<< postMessage runner sid (message "are you there") (Just UntilBlocked) Map.empty
        accepted.smStatus @?= StatusRunning
        putMVar gate ()
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle

{- | Even with 'resumeOnAnyMail' on, a @wakeOn@ that excludes @\"user\"@
means an ordinary message does not wake a paused session by itself (§5
"Scheduling rule": mail outside 'wakeOn' is queued, not a wake trigger).
-}
wakeOnExcludesUserTest :: Assertion
wakeOnExcludesUserTest =
    withPausedCall backgroundAllResumeOnAnyMailNoUserWake (firstThen [slowCall]) (\runner sid -> sendControl runner sid Pause) $ \gate runner sid -> do
        refused <- postMessage runner sid (message "are you there") (Just UntilBlocked) Map.empty
        refused @?= Left (NotAcceptingMessages sid StatusPaused)

        -- An explicit resume still works regardless of wakeOn.
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle

-- | 'sendMail' (G6) posting 'Control' 'StopRun' mail stops a run at its
-- next iteration, the same as the internal 'sendControl' helper other
-- Control tests use.
sendMailStopRunTest :: Assertion
sendMailStopRunTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    host <- testHost [node] (\_ c -> firstThen [slowCall] c)
    withSessionRunner host $ \runner -> do
        sid <- setUpBackgroundCall runner node

        _ <- expectRight =<< sendMail runner sid (Just "alice") Normal (Control StopRun)
        -- A new run's very first iteration checks the mailbox before
        -- taking any step, so this stops immediately.
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        (_, active) <- expectRight =<< awaitRun runner sid 5
        active @?= False
        putMVar gate ()

-- | 'sendMail' (G6) posting 'AgentMessage' mail wakes a paused session the
-- same way 'postMessage' does (§5 "Scheduling rule"): only when the
-- agent's @resumeOnAnyMail@ is set and the mail's sender ('FromUser', for
-- 'sendMail') classifies into one of its @wakeOn@ kinds ('WakeOnUser' by
-- default).
sendMailAgentMessageWakesPausedTest :: Assertion
sendMailAgentMessageWakesPausedTest =
    withPausedCall backgroundAllResumeOnAnyMail (firstThen [slowCall]) (\runner sid -> sendControl runner sid Pause) $ \gate runner sid -> do
        _ <- expectRight =<< sendMail runner sid (Just "bob") Normal (AgentMessage "ping" Nothing False)
        -- 'startRun' stores 'StatusRunning' synchronously before returning.
        (_, afterSend) <- maybe (assertFailure "session missing") pure =<< getSession runner sid
        afterSend.smStatus @?= StatusRunning

        putMVar gate ()
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle

        -- 'listMail' (G6): every envelope, and, filtered, only what is
        -- still unread past the session's stored cursor. Waking the run
        -- above collects the background call's late result at R1, the
        -- same receive point that peeks and folds unread mail -- so the
        -- 'AgentMessage' sent to trigger the wake is folded in by the
        -- time the run goes idle, and no longer shows up as unread.
        allMail <- expectRight =<< listMail runner sid False
        let isPing :: Envelope -> Bool
            isPing e = case e.envBody of
                AgentMessage "ping" Nothing False -> True
                _ -> False
        assertBool "the AgentMessage that woke the session is in its mail" (any isPing allMail)
        unread <- expectRight =<< listMail runner sid True
        assertBool "the AgentMessage that woke the session was folded in, not left unread" (not (any isPing unread))

-- | 'listMail' (G6) lists every envelope ever accepted, unread or not, and
-- reports an unknown session like every other runner operation.
listMailTest :: Assertion
listMailTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ c -> mockCompletion c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hi") Nothing
        let sid = meta.smSessionId
        _ <- expectRight =<< sendMail runner sid (Just "alice") Normal (AgentMessage "one" Nothing False)
        _ <- expectRight =<< sendMail runner sid (Just "alice") Normal (AgentMessage "two" Nothing False)
        allMail <- expectRight =<< listMail runner sid False
        length allMail @?= 2
        -- Nothing has run yet, so nothing has folded this mail in: every
        -- envelope is still unread past the session's cursor (0).
        unread <- expectRight =<< listMail runner sid True
        map (.envSeq) unread @?= map (.envSeq) allMail

        missing <- SessionId <$> nextRandom
        got <- listMail runner missing False
        got @?= Left (UnknownSession missing)

-- | 'Control' ('CancelCalls' ids) cancels one specific attached call, which
-- the run then reports as failed, without stopping the run itself.
controlCancelCallsTest :: Assertion
controlCancelCallsTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    withSessionRunner host $ \runner -> do
        sid <- setUpBackgroundCall runner node
        sess <- currentSession runner sid
        let runningIds = [tc.tcId | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls, tc.tcState == Running]
        case runningIds of
            [callId] -> sendControl runner sid (CancelCalls [callId])
            other -> assertFailure ("expected exactly one running call, got " <> show (length other))

        -- The next run picks the cancellation up and delivers it to the LLM.
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sessF <- currentSession runner sid
        assertBool ("call reported cancelled: " <> show (sessionTexts sessF)) (any ("cancelled" `Text.isInfixOf`) (sessionTexts sessF))

{- | 'cancelAttachedCalls' (the agents-server "hard cancel" endpoint's
underlying call) posts 'CancelAllAttached' mail without the caller needing
to know the running call's id, and the next run kills it exactly like an
explicit 'CancelCalls'.
-}
cancelAllAttachedTest :: Assertion
cancelAllAttachedTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    withSessionRunner host $ \runner -> do
        sid <- setUpBackgroundCall runner node
        _ <- expectRight =<< cancelAttachedCalls runner sid

        -- The next run picks the cancellation up and delivers it to the LLM.
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sessF <- currentSession runner sid
        assertBool ("call reported cancelled: " <> show (sessionTexts sessF)) (any ("cancelled" `Text.isInfixOf`) (sessionTexts sessF))

{- | 'pauseSession' (the agents-server \"pause\" endpoint's underlying call,
and the TUI pause action's server-side counterpart) posts 'Pause' mail at
'Normal' priority -- unlike the test-only 'sendControl' helper, which sends
at 'Interrupt' priority and so would pass even if a caller only reacted to
interrupts. The next run picks it up and stops, leaving the attached call
running, exactly like 'controlPauseTest' (which drives the same mail
through 'sendControl' instead).
-}
pauseSessionTest :: Assertion
pauseSessionTest =
    withPausedCall backgroundAll (firstThen [slowCall]) (\runner sid -> void $ expectRight =<< pauseSession runner sid) $ \gate runner sid -> do
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle

{- | 'cancelAttachedCalls' must still work while the run loop is genuinely
blocked inside 'waitAttachedCalls' on a forever-attached ('RunSync') call
-- not just when sent between runs, while the loop is idle (as in
'cancelAllAttachedTest' above). It is sent at 'Normal' priority (unlike the
test-only 'sendControl' helper's 'Interrupt' priority), so it must not rely
on the interrupt arm to be noticed mid-wait.
-}
cancelAllAttachedDuringWaitTest :: Assertion
cancelAllAttachedDuringWaitTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAllRunSync
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    counter <- newIORef (0 :: Int)
    let complete c = do
            n <- atomicModifyIORef' counter (\k -> (k + 1, k))
            if n == 1
                then pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [slowCall])
                else mockCompletion c
    host <- testHost [node] (const complete)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner (Base.slug node.osNodeConfig) (message "hi") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5

        result <-
            timeout 5000000 $
                concurrently
                    (postMessage runner sid (message "go") (Just UntilBlocked) Map.empty)
                    (threadDelay 200000 >> cancelAttachedCalls runner sid)
        case result of
            Nothing -> assertFailure "resume did not return: Control mail sent mid-wait was not observed"
            Just (runResult, cancelResult) -> do
                _ <- expectRight runResult
                _ <- expectRight cancelResult
                pure ()

        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        sessF <- currentSession runner sid
        assertBool ("call reported cancelled: " <> show (sessionTexts sessF)) (any ("cancelled" `Text.isInfixOf`) (sessionTexts sessF))

-- | A background call reports 'ToolCallStarted' while it runs and
-- 'ToolCallCompleted' once it finishes (@todos/session-mailbox.md@ §7).
toolCallEventsTest :: Assertion
toolCallEventsTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    host <- testHost [node] (\_ c -> firstThen [slowCall] c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner (Base.slug node.osNodeConfig) (message "go") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        startEvents <- subscribeSession runner sid
        -- Second step: starts the background call, then yields while it runs.
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- expectRight =<< awaitRun runner sid 5
        startKinds <- eventsUntilStopped startEvents
        assertBool ("tool.started among " <> show startKinds) ("tool.started" `elem` startKinds)

        completeEvents <- subscribeSession runner sid
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        completeKinds <- eventsUntilStopped completeEvents
        assertBool ("tool.completed among " <> show completeKinds) ("tool.completed" `elem` completeKinds)

{- | Phase 2c (@todos/os-as-standalone-server.md@ G3): the async engine's
'System.Agents.Session.Async.Engine.emitActivity' reports through
'ctxEmit' -- which 'newAgent' always installs, the one emission mechanism
since 'OSEvent' and @ctxEventQueue@ were retired (Phase 3c) -- so
'tool.progressed' events (started, then completed) show up on a runner
subscription for a call that runs through the engine, independent of the
'tool.started'\/'tool.completed' events 'emitToolCallEvents' derives by
diffing sessions.
-}
toolCallProgressedEventsTest :: Assertion
toolCallProgressedEventsTest = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    host <- testHost [node] (\_ c -> firstThen [slowCall] c)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner (Base.slug node.osNodeConfig) (message "go") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun runner sid 5
        startEvents <- subscribeSession runner sid
        -- Second step: starts the background call, then yields while it runs.
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- expectRight =<< awaitRun runner sid 5
        startKinds <- eventsUntilStopped startEvents
        assertBool ("tool.progressed among " <> show startKinds) ("tool.progressed" `elem` startKinds)

        completeEvents <- subscribeSession runner sid
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        completeKinds <- eventsUntilStopped completeEvents
        assertBool ("tool.progressed among " <> show completeKinds) ("tool.progressed" `elem` completeKinds)

{- | Phase 2c (@todos/os-as-standalone-server.md@ G3/G10): a
@prompt_agent_\<slug\>@ call, run attached (sync) through
'System.Agents.AgentTree.OneShotTool', reports 'subcall.started' and
'subcall.completed' through the parent agent's 'ctxEmit' -- inherited by
the sub-agent's own context the same way 'ctxWorld' is -- so they show
up on the *parent*'s own event stream (its 'SessionId' is what 'newAgent'
closes 'ctxEmit' over; see 'toEventBody'\'s haddock on why the child is not
'evSession'). Modeled on 'deleteTest''s parent\/child fixture.
-}
subcallEventsTest :: Assertion
subcallEventsTest = do
    child <- testNode "{\"slug\": \"child\"}"
    parent <-
        testNode
            "{\"slug\": \"parent\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child"
                then mockCompletion c
                else firstThen [childCall] c
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar parent.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child "parent" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "parent" (message "delegate") Nothing
        let sid = meta.smSessionId
        next <- subscribeSession runner sid
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        kinds <- eventsUntilStopped next
        assertBool ("subcall.started among " <> show kinds) ("subcall.started" `elem` kinds)
        assertBool ("subcall.completed among " <> show kinds) ("subcall.completed" `elem` kinds)
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\"}"

{- | A helper that calls a helper, both run in-tool (no runner hook in the
context, as in the @session@ commands), under the caller's OS World. That
World has stores for tool calls only, as in every program, and
'System.Agents.OS.Core.World.setComponent' throws on any other type: so
this also holds helper runs to writing nothing that would be lost. Both runs
are reported through 'ctxEmit', and the entity of the child's call names the
grandchild's session.
-}
nestedInToolHelpersTest :: Bool -> Assertion
nestedInToolHelpersTest failing = do
    grandchild <- testNode "{\"slug\": \"grandchild\"}"
    child <- testNode "{\"slug\": \"child\", \"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"
    host <- testHost [] $ \node c -> case Base.slug node.osNodeConfig of
        "child" -> firstThen [openAICall "call_1" "io_prompt_agent_grandchild" "{\"what\": \"help\"}"] c
        _ | failing -> ioError (userError "the model is gone")
        _ -> mockCompletion c
    agentId <- AgentId <$> nextRandom
    let helper node caller = OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps node caller agentId (Base.plainHelperRef Nothing True)
    atomically $ writeTVar child.osNodeTools [helper grandchild "child"]
    world <- atomically $ newWorld >>= registerToolCallComponents
    (queue, emitter) <- newQueueEmitter
    let ctx =
            (mkMinimalContext (SessionId UUID.nil) (Base.ConversationId UUID.nil) (TurnId UUID.nil) (\_ _ -> error "portal not used"))
                { Ctx.ctxWorld = Just world
                , Ctx.ctxEmit = Just emitter
                }
    result <- toolRun (innerTool (helper child "parent")) silent ctx (Aeson.object ["what" Aeson..= ("help" :: Text)])
    case result of
        BlobToolSuccess _ bs _ -> bs @?= "done"
        other -> assertFailure ("expected the child's answer, got: " <> show other)
    emissions <- atomically $ flushTQueue queue
    [(slug, depth) | EmitSubcallStarted _ _ slug depth <- emissions] @?= [("child", 0), ("grandchild", 1)]
    let started = [(parent, sid) | EmitSubcallStarted parent sid _ _ <- emissions]
        completed = [sid | EmitSubcallCompleted sid _ <- emissions]
        failed = [sid | EmitSubcallFailed sid _ <- emissions]
    case started of
        [(root, childSid), (parent, grandchildSid)] -> do
            root @?= SessionId UUID.nil
            parent @?= childSid
            (completed, failed) @?= if failing then ([childSid], [grandchildSid]) else ([grandchildSid, childSid], [])
            configs <- atomically $ allEntitiesWithComponent @ToolCallConfig world >>= traverse (getComponent @ToolCallConfig world)
            [(c.tcToolName, c.tcChildSessionId) | Just c <- configs] @?= [("io_prompt_agent_grandchild", Just grandchildSid)]
        other -> assertFailure ("expected two started helpers, got " <> show other)

{- | Phase 5 (@todos/os-as-standalone-server.md@ G10): with the helper
declared in the caller's own tree ('osNodeChildren', so
'Host.Runner.findHelperNode' can resolve it -- unlike 'subcallEventsTest',
which wires the tool without declaring the child, and so stays on the
in-tool fallback), a @prompt_agent_child@ call runs the child as a real,
durable session: it shows up in 'listSessions' with 'smParent' set to the
parent's own session id, and the parent's tool result is exactly the
child's own final answer.
-}
subcallAsSessionTest :: Assertion
subcallAsSessionTest = do
    child <- testNode "{\"slug\": \"child\"}"
    parent0 <-
        testNode
            "{\"slug\": \"parent\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"
    let parent = parent0{osNodeChildren = [child]}
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child"
                then mockCompletion c
                else firstThen [childCall] c
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar parent.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child "parent" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "parent" (message "delegate") Nothing
        let sid = meta.smSessionId
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        children <- listSessions runner allSessionsQuery{sqParent = Just sid}
        case children of
            [childMeta] -> do
                childMeta.smParent @?= Just sid
                childMeta.smAgent @?= Just "child"
            other -> assertFailure ("expected exactly one child session, got " <> show other)
        -- turns is newest-first: the head is the parent's own final LLM
        -- answer (a mock, unrelated to the child); the tool result the
        -- child actually produced is on the UserTurn just under it.
        Just (parentSess, _) <- getSession runner sid
        case parentSess.turns of
            (_ : UserTurn content _ : _) -> case map snd content.userToolResponses of
                [TextResponse resp] -> assertBool ("tool result is the child's own answer, got " <> show resp) ("done" `Text.isInfixOf` resp)
                other -> assertFailure ("expected one text tool response, got " <> show other)
            other -> assertFailure ("expected an LLM turn over a user turn, got " <> show other)
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\"}"

{- | @send-to-tool-call@, the way the TUI and the server run it: the parent's
@prompt_agent_child@ call is detached, the child being a session of its own
under the runner. The parent's model then calls @send-to-tool-call@ with the
id of that call. The runner path has to record the child session on the
call for that to resolve, and the child reads the mail before its next
completion.

The child's first completion is held until the mail was sent, then asks for
a tool, so that it has a later receive point: mail that arrives during the
last completion of a call\/return helper is not read.
-}
sendToToolCallTest :: Assertion
sendToToolCallTest = do
    childAsked <- newEmptyMVar
    mailSent <- newEmptyMVar
    openGate <- newEmptyMVar
    putMVar openGate ()
    parentCompletions <- newIORef (0 :: Int)
    sendResults <- newIORef []
    childSaw <- newIORef []
    child0 <- testNode "{\"slug\": \"child\"}"
    atomically $ writeTVar child0.osNodeTools [gatedTool openGate]
    parent0 <- testNode ("{\"slug\": \"parent\", " <> drop 1 backgroundAll)
    let parent = parent0{osNodeChildren = [child0]}
        told :: LlmCompletion -> Text
        told c = Text.pack (show (c.completeQuery, map snd c.completeToolResponses))
        childCompletion c
            | null c.completeToolResponses = do
                putMVar childAsked ()
                readMVar mailSent
                pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [slowCall])
            | otherwise = modifyIORef' childSaw (told c :) >> mockCompletion c
        parentCompletion c = do
            n <- atomicModifyIORef' parentCompletions (\k -> (k + 1, k + 1))
            case n of
                1 -> pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [childCall])
                2 -> do
                    -- The child session exists and asks its model.
                    readMVar childAsked
                    pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [sendCall])
                _ -> do
                    when (n == 3) $ modifyIORef' sendResults (told c :)
                    mockCompletion c
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child" then childCompletion c else parentCompletion c
    agentId <- AgentId <$> nextRandom
    box <-
        either fail pure
            =<< SystemTools.initializeToolbox
                silent
                Base.SystemToolboxDescription
                    { Base.systemToolboxName = "sys"
                    , Base.systemToolboxDescription = "mail"
                    , Base.systemToolboxCapabilities = [Base.SystemToolSendToToolCall]
                    , Base.systemToolboxEnvVarFilter = Nothing
                    , Base.systemToolboxActivation = Nothing
                    , Base.systemToolboxSessionIntrospectionScope = Nothing
                    , Base.systemToolboxSessionIntrospectionMaxResults = Nothing
                    , Base.systemToolboxSessionIntrospectionIncludeToolOutputs = Nothing
                    , Base.systemToolboxFileSandbox = Nothing
                    , Base.systemToolboxCommandFilter = Nothing
                    , Base.systemToolboxCommandTimeoutSeconds = Nothing
                    , Base.systemToolboxMaxCommandTimeoutSeconds = Nothing
                    , Base.systemToolboxShowFileToModel = Nothing
                    }
    systemTools <- either fail pure =<< registerSystemTools box
    atomically $
        writeTVar parent.osNodeTools $
            OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child0 "parent" agentId (Base.plainHelperRef Nothing True) : systemTools
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "parent" (message "delegate") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ not . null <$> readIORef sendResults
        [sent] <- readIORef sendResults
        [childMeta] <- listSessions runner allSessionsQuery{sqParent = Just sid}
        let childText = case childMeta.smSessionId of SessionId uuid -> UUID.toText uuid
        assertBool ("the call resolved to the child session, got " <> show sent) (childText `Text.isInfixOf` sent)
        assertBool ("the mail was accepted, got " <> show sent) ("recipient_status" `Text.isInfixOf` sent)
        putMVar mailSent ()
        (final, _) <- expectRight =<< awaitRun runner sid 10
        final.smStatus @?= StatusIdle
        saw <- readIORef childSaw
        case saw of
            [text] -> do
                assertBool ("the child was told, got " <> show text) ("also check staging" `Text.isInfixOf` text)
                assertBool ("as mail from its caller, got " <> show text) ("from session" `Text.isInfixOf` text)
            other -> assertFailure ("expected one later completion of the child, got " <> show (length other))
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\"}"
    sendCall =
        openAICall
            "call_2"
            "system_sys_system_info"
            "{\"capability\": \"send-to-tool-call\", \"tool_call_id\": \"call_1\", \"text\": \"also check staging\"}"

{- | A @prompt_agent_child@ call carrying @with@ (narrowing) used to fall back
to running in-tool, with no child session. The child here requires a
@tenant@ parameter that only the call's @with@ supplies: the call succeeds
only if the runner built the child's agent with the value, and the child is
a real session with 'smParent' set.
-}
subcallNarrowedAsSessionTest :: Assertion
subcallNarrowedAsSessionTest = do
    child <-
        testNode
            "{\"slug\": \"child\", \"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]}"
    parent0 <-
        testNode
            "{\"slug\": \"parent\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"
    let parent = parent0{osNodeChildren = [child]}
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child"
                then mockCompletion c
                else firstThen [childCall] c
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar parent.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child "parent" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "parent" (message "delegate") Nothing
        let sid = meta.smSessionId
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        children <- listSessions runner allSessionsQuery{sqParent = Just sid}
        case children of
            [childMeta] -> childMeta.smParent @?= Just sid
            other -> assertFailure ("expected exactly one child session, got " <> show other)
        Just (parentSess, _) <- getSession runner sid
        case parentSess.turns of
            (_ : UserTurn content _ : _) -> case map snd content.userToolResponses of
                [TextResponse resp] -> assertBool ("tool result is the child's own answer, got " <> show resp) ("done" `Text.isInfixOf` resp)
                other -> assertFailure ("expected one text tool response, got " <> show other)
            other -> assertFailure ("expected an LLM turn over a user turn, got " <> show other)
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\", \"with\": {\"tenant\": {\"tag\": \"Literal\", \"contents\": \"acme\"}}}"

{- | Phase 5 (@todos/os-as-standalone-server.md@ G10): cancelling the
parent's run cancels the child session it started -- the same 'cancelRun'
a client could call on the child directly.
-}
subcallCancelChildTest :: Assertion
subcallCancelChildTest = do
    gate <- newEmptyMVar
    child <- testNode "{\"slug\": \"child\"}"
    parent0 <-
        testNode
            "{\"slug\": \"parent\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"
    let parent = parent0{osNodeChildren = [child]}
    host <-
        testHost [parent] $ \node c ->
            if Base.slug node.osNodeConfig == "child"
                then readMVar gate >> mockCompletion c
                else firstThen [childCall] c
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar parent.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps child "parent" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "parent" (message "delegate") Nothing
        let sid = meta.smSessionId
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        -- Wait for the child session to exist (the child's completion is
        -- gated, so the parent's run stays active with the child running).
        childSid <- pollFor 50 $ do
            children <- listSessions runner allSessionsQuery{sqParent = Just sid}
            pure $ case children of
                [childMeta] -> Just childMeta.smSessionId
                _ -> Nothing
        _ <- expectRight =<< cancelRun runner sid
        (_parentFinal, parentActive) <- expectRight =<< awaitRun runner sid 5
        parentActive @?= False
        -- The child's own run was cancelled too (Runner.waitForChild's
        -- own 'cancelRun', triggered by the parent's tool call being
        -- interrupted while still waiting on it): no run left active on
        -- it, regardless of what its own turns settle its status to.
        (_childFinal, childActive) <- expectRight =<< awaitRun runner childSid 5
        childActive @?= False
        putMVar gate ()
  where
    childCall = openAICall "call_1" "io_prompt_agent_child" "{\"what\": \"help\"}"
    pollFor :: Int -> IO (Maybe a) -> IO a
    pollFor 0 _ = assertFailure "timed out waiting for the child session" >> fail "unreachable"
    pollFor n action =
        action >>= \case
            Just a -> pure a
            Nothing -> threadDelay 20_000 >> pollFor (n - 1) action

{- | A watch always permits watching one's own session ('isWithinSubtree's
own-id short-circuit), so a session watching itself is enough to exercise
the whole watch/forward/deliver mechanism deterministically, on the exact
same 'StepOnce'-driven background-call setup 'toolCallEventsTest' and
'setUpBackgroundCall' already use, rather than layering 'spawnSession's own
un-controllable 'UntilBlocked' auto-stepping (which raced unpredictably
under a parallel test run) on top of it.

Runs @before gate@ (watch setup, with the background call still running)
then, once the gate is open and the run has finished, @after run@ (mailbox
assertions), giving both access to the 'Host' (for 'hostMail') and the
common session id.
-}
watchSelfSetup :: (SessionRunner -> Host -> SessionId -> IO ()) -> (SessionRunner -> Host -> SessionId -> IO ()) -> Assertion
watchSelfSetup beforeGate afterRun = do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    host <- testHost [node] (\_ c -> firstThen [slowCall] c)
    withSessionRunner host $ \runner -> do
        sid <- setUpBackgroundCall runner node
        beforeGate runner host sid
        putMVar gate ()
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        (final, _) <- expectRight =<< awaitRun runner sid 5
        final.smStatus @?= StatusIdle
        afterRun runner host sid

-- | A watch forwards a matching event as 'WatchedEvent' mail to the watcher's own mailbox.
watchSessionTest :: Assertion
watchSessionTest =
    watchSelfSetup
        ( \runner _host sid ->
            void $
                expectRight
                    =<< serverWatchSession
                        runner
                        sid
                        WatchRequest{wrTarget = sid, wrEvents = Just ["tool.completed"], wrTool = Nothing, wrTtlSeconds = Nothing}
        )
        ( \runner _host sid -> do
            let watched = filter isWatchedEvent <$> (expectRight =<< listMail runner sid False)
            waitUntil (not . null <$> watched)
            forwarded <- watched
            case forwarded of
                (e : _) -> case e.envBody of
                    WatchedEvent watchedSid kind _ -> do
                        watchedSid @?= sid
                        kind @?= "tool.completed"
                    _ -> assertFailure "expected WatchedEvent"
                [] -> assertFailure "no WatchedEvent mail arrived"
        )

isWatchedEvent :: Envelope -> Bool
isWatchedEvent e = case e.envBody of
    WatchedEvent{} -> True
    _ -> False

-- | A watch's @events@ filter excludes non-matching kinds.
watchSessionFilterTest :: Assertion
watchSessionFilterTest =
    watchSelfSetup
        ( \runner _host sid ->
            void $
                expectRight
                    =<< serverWatchSession
                        runner
                        sid
                        WatchRequest{wrTarget = sid, wrEvents = Just ["run.started"], wrTool = Nothing, wrTtlSeconds = Nothing}
        )
        ( \_runner host sid -> do
            threadDelay 200_000
            mb <- newDurableMailbox host.hostMail sid
            unread <- atomically (mbUnread mb 0)
            let toolCompletedForwarded = or [True | e <- unread, WatchedEvent _ "tool.completed" _ <- [e.envBody]]
            assertBool "tool.completed was not requested and must not be forwarded" (not toolCompletedForwarded)
        )

-- | 'unwatch-session' immediately stops a watch from forwarding further events.
unwatchSessionTest :: Assertion
unwatchSessionTest =
    watchSelfSetup
        ( \runner _host sid -> do
            watchId <-
                expectRight
                    =<< serverWatchSession
                        runner
                        sid
                        WatchRequest{wrTarget = sid, wrEvents = Just ["tool.completed"], wrTool = Nothing, wrTtlSeconds = Nothing}
            stopped <- serverUnwatchSession runner watchId
            stopped @?= True
            stoppedAgain <- serverUnwatchSession runner watchId
            stoppedAgain @?= False
        )
        ( \_runner host sid -> do
            threadDelay 200_000
            mb <- newDurableMailbox host.hostMail sid
            unread <- atomically (mbUnread mb 0)
            let forwarded = or [True | e <- unread, WatchedEvent{} <- [e.envBody]]
            assertBool "an unwatched watch must not forward" (not forwarded)
        )

-- | @watch-session@ enforces the same subtree scope @send-message@ does.
watchSessionScopeDenialTest :: Assertion
watchSessionScopeDenialTest = do
    aNode <- testNode "{}"
    bNode <- testNode "{}"
    host <- testHost [aNode, bNode] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        aMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        bMeta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner aMeta.smSessionId 5
        _ <- expectRight =<< awaitRun runner bMeta.smSessionId 5
        result <-
            serverWatchSession
                runner
                aMeta.smSessionId
                WatchRequest{wrTarget = bMeta.smSessionId, wrEvents = Nothing, wrTool = Nothing, wrTtlSeconds = Nothing}
        case result of
            Left _ -> pure ()
            Right _ -> assertFailure "expected watching an unrelated session to be refused"

{- | A watch survives a restart (G11, @todos/os-as-standalone-server.md@): its
process's runner registers it, the process goes away (simulated by
'shutdownSessionRunner', which cancels the forwarding thread without ever
running 'dropWatch', leaving the row in 'hostWatches'), a fresh runner on
the same host recovers it via 'recoverOnStartup', and it goes on forwarding
matching events to the watcher's mailbox.
-}
watchSurvivesRestartTest :: Assertion
watchSurvivesRestartTest = do
    node <- testNode "{}"
    host <- testHost [node] (const mockCompletion)
    sid <- withSessionRunner host $ \runner1 -> do
        meta <- expectRight =<< createSession runner1 "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner1 meta.smSessionId 5
        _ <-
            expectRight
                =<< serverWatchSession
                    runner1
                    meta.smSessionId
                    WatchRequest{wrTarget = meta.smSessionId, wrEvents = Just ["run.started"], wrTool = Nothing, wrTtlSeconds = Just 300}
        pure meta.smSessionId
    -- runner1 (and its in-memory watch) is gone; only the persisted row is left.
    withSessionRunner host $ \runner2 -> do
        recovered <- recoverOnStartup runner2
        recovered @?= []
        _ <- expectRight =<< postMessage runner2 sid (message "again") (Just UntilBlocked) Map.empty
        _ <- expectRight =<< awaitRun runner2 sid 5
        waitUntil $ (== ["run.started"]) <$> watchedKinds runner2 sid

{- | What a client reads of a session's watched events: the kinds, oldest
first, through 'listMail' (the @mail@ route). Each call reads anew; a mailbox
of one's own ('newDurableMailbox') only shows what was stored when it was
opened, and a watch forwards on a thread of its own, after the event.
-}
watchedKinds :: SessionRunner -> SessionId -> IO [Text]
watchedKinds runner sid = do
    mail <- expectRight =<< listMail runner sid False
    pure [kind | WatchedEvent _ kind _ <- map (.envBody) mail]

-- | The host, with an action run before each watched event is stored as mail.
beforeForwarding :: IO () -> Host -> Host
beforeForwarding act host = host{hostMail = host.hostMail{msAppend = append}}
  where
    append sid e = do
        when (isWatchedEvent e) act
        host.hostMail.msAppend sid e

{- | Everything that happens to a session once the watch on it is registered
arrives, once and in order, however long the forwarding takes.
-}
watchForwardsAllTest :: Assertion
watchForwardsAllTest = do
    node <- testNode "{}"
    host <- beforeForwarding (threadDelay 30_000) <$> testHost [node] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        watcher <- (.smSessionId) <$> (expectRight =<< createSessionAs runner Nothing "test-agent" Nothing Nothing Map.empty)
        target <- (.smSessionId) <$> (expectRight =<< createSessionAsWithParent runner (Just watcher) Nothing "test-agent" Nothing Nothing Map.empty)
        next <- subscribeSession runner target
        _ <- expectRight =<< serverWatchSession runner watcher (WatchRequest target Nothing Nothing Nothing)
        _ <- expectRight =<< postMessage runner target (message "hello") (Just UntilBlocked) Map.empty
        _ <- expectRight =<< awaitRun runner target 5
        let untilStopped = next >>= \ev -> (eventKind ev.evBody :) <$> if eventKind ev.evBody == "run.stopped" then pure [] else untilStopped
        happened <- maybe (assertFailure "the run did not stop") pure =<< timeout 5_000_000 untilStopped
        assertBool "the run has several events" (length happened > 2)
        waitUntil $ (>= length happened) . length <$> watchedKinds runner watcher
        -- Time for one too many.
        threadDelay 100_000
        watchedKinds runner watcher >>= (@?= happened)

{- | An event that a recovered watch forwards while its watcher is being
loaded: the watcher's mailbox in memory was filled before the mail was stored,
and has it all the same.
-}
watchForwardsToLoadingWatcherTest :: Assertion
watchForwardsToLoadingWatcherTest = do
    node <- testNode "{}"
    storing <- newEmptyMVar
    gate <- newEmptyMVar
    host <- beforeForwarding (putMVar storing () >> readMVar gate) <$> testHost [node] (const mockCompletion)
    (watcher, target) <- withSessionRunner host $ \runner -> do
        watcher <- (.smSessionId) <$> (expectRight =<< createSessionAs runner Nothing "test-agent" Nothing Nothing Map.empty)
        target <- (.smSessionId) <$> (expectRight =<< createSessionAsWithParent runner (Just watcher) Nothing "test-agent" Nothing Nothing Map.empty)
        _ <- expectRight =<< serverWatchSession runner watcher (WatchRequest target (Just ["run.started"]) Nothing Nothing)
        pure (watcher, target)
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        _ <- expectRight =<< postMessage runner target (message "hello") (Just UntilBlocked) Map.empty
        timeout 5_000_000 (takeMVar storing) >>= maybe (assertFailure "nothing was forwarded") pure
        -- The mail is on its way to a watcher that is not in memory; now it is.
        _ <- expectRight =<< postMessage runner watcher (message "hello") (Just UntilBlocked) Map.empty
        _ <- expectRight =<< awaitRun runner watcher 5
        putMVar gate ()
        waitUntil $ (== ["run.started"]) <$> watchedKinds runner watcher

-- | An event that cannot be stored is lost, the watch is not.
watchOutlivesFailureTest :: Assertion
watchOutlivesFailureTest = do
    node <- testNode "{}"
    failures <- newIORef (1 :: Int)
    let failOnce = do
            failing <- atomicModifyIORef' failures (\n -> (n - 1, n > 0))
            when failing $ ioError (userError "database is locked")
    host <- beforeForwarding failOnce <$> testHost [node] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        watcher <- (.smSessionId) <$> (expectRight =<< createSessionAs runner Nothing "test-agent" Nothing Nothing Map.empty)
        target <- (.smSessionId) <$> (expectRight =<< createSessionAsWithParent runner (Just watcher) Nothing "test-agent" Nothing Nothing Map.empty)
        _ <- expectRight =<< serverWatchSession runner watcher (WatchRequest target (Just ["run.started", "run.stopped"]) Nothing Nothing)
        _ <- expectRight =<< postMessage runner target (message "hello") (Just UntilBlocked) Map.empty
        _ <- expectRight =<< awaitRun runner target 5
        waitUntil $ (== ["run.stopped"]) <$> watchedKinds runner watcher

{- | A watch whose deadline passed while no process was watching is dropped
on recovery rather than resurrected: 'recoverWatches' treats an expired row
exactly as an in-process watch's own TTL timeout would.
-}
expiredWatchNotRecoveredTest :: Assertion
expiredWatchNotRecoveredTest = do
    node <- testNode "{}"
    host <- testHost [node] (const mockCompletion)
    sid <- withSessionRunner host $ \runner1 -> do
        meta <- expectRight =<< createSession runner1 "test-agent" (message "hello") (Just UntilBlocked)
        _ <- expectRight =<< awaitRun runner1 meta.smSessionId 5
        _ <-
            expectRight
                =<< serverWatchSession
                    runner1
                    meta.smSessionId
                    WatchRequest{wrTarget = meta.smSessionId, wrEvents = Just ["run.started"], wrTool = Nothing, wrTtlSeconds = Just 0}
        threadDelay 50_000
        pure meta.smSessionId
    withSessionRunner host $ \runner2 -> do
        _ <- recoverOnStartup runner2
        _ <- expectRight =<< postMessage runner2 sid (message "again") (Just UntilBlocked) Map.empty
        _ <- expectRight =<< awaitRun runner2 sid 5
        threadDelay 200_000
        mb <- newDurableMailbox host.hostMail sid
        unread <- atomically (mbUnread mb 0)
        assertBool "an expired watch must not be recovered" (not (any isWatchedEvent unread))

-- | A dummy tool portal for tests that need a valid 'ToolExecutionContext'.
dummyPortal :: ToolPortal
dummyPortal _ _ =
    pure $
        ToolResult
            { resultData = Aeson.object []
            , resultDuration = 0
            , resultTraceId = "dummy"
            }

-- | Whether an envelope is an 'AgentMessage'.
matchesAgentMessage :: Envelope -> Bool
matchesAgentMessage e = case e.envBody of
    AgentMessage{} -> True
    _ -> False

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

-- | A host over in-memory SQLite, with the given agents and LLM.
testHost :: [OSAgentNode] -> (OSAgentNode -> Completion) -> IO Host
testHost nodes complete = do
    conn <- open ":memory:"
    backend <- mkSqliteSessionStore conn
    store <- mkSqliteContinuationStore conn
    mail <- mkSqliteMailStore conn
    watches <- mkSqliteWatchStore conn
    let deps = (defaultAgentDeps NoApiKeysFile){adContinuationStore = Just store, adCompletion = Just complete}
    stored <- noStoredAgents
    files <- fixedFileAgents nodes
    pure
        Host
            { hostFiles = files
            , hostStoredAgents = stored
            , hostDeps = deps
            , hostSubAgentDeps = deps{adSessionSink = SinkBackend backend}
            , hostOwnerApiKeys = mempty
            , hostBackend = backend
            , hostContinuations = store
            , hostMail = mail
            , hostWatches = watches
            , hostCoordination = noCoordination
            , hostTracer = silent
            , hostStreamTokens = False
            , hostProcessParams = mempty
            , hostSandbox = Nothing
            , hostSessionValues = Nothing
            , hostSessionBudgets = Nothing
            , hostLiveSessionTtl = 15 * 60
            }

-- | Agent config: asynchronous, every call deferred to an external worker.
deferAll :: String
deferAll = "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"defer\", \"reason\": \"external\"}, \"rules\": []}}"

-- | Agent config: every call runs in the background; steps yield after 20ms.
backgroundAll :: String
backgroundAll =
    "{\"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
        <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": []}}"

-- | Like 'backgroundAll', with @io_slow@ marked as safe to run again after a
-- restart.
backgroundAllRerun :: String
backgroundAllRerun =
    "{\"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
        <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": [], "
        <> "\"wrappers\": [{\"match\": {\"tool\": \"io_slow\"}, \"decorators\": [{\"tag\": \"rerunOnRestart\"}]}]}}"

-- | Like 'backgroundAll', but every call attaches forever (only an
-- interrupt or its own completion releases the wait) rather than yielding
-- on a timeout -- for exercising the run loop while it is genuinely
-- blocked inside 'waitAttachedCalls'.
backgroundAllRunSync :: String
backgroundAllRunSync =
    "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}}"

-- | Like 'backgroundAll', with 'pauseCancelsCalls' turned on (Phase 6).
backgroundAllPauseCancelsCalls :: String
backgroundAllPauseCancelsCalls =
    "{\"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
        <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": []}, \"pauseCancelsCalls\": true}"

-- | Like 'backgroundAll', with 'resumeOnAnyMail' turned on (Phase 6).
backgroundAllResumeOnAnyMail :: String
backgroundAllResumeOnAnyMail =
    "{\"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
        <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": []}, \"resumeOnAnyMail\": true}"

-- | Like 'backgroundAllResumeOnAnyMail', but with a @wakeOn@ that excludes
-- @\"user\"@ (Phase 4, §5 "Scheduling rule").
backgroundAllResumeOnAnyMailNoUserWake :: String
backgroundAllResumeOnAnyMailNoUserWake =
    "{\"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
        <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": []}, \"resumeOnAnyMail\": true, \"wakeOn\": [\"tool\"]}"

{- | A session paused while its call runs in the background, until the 'MVar'
is filled. The request to pause comes while the model answers the call's
placeholder, so the run acts on it with the call still going.
-}
withPausedCall :: String -> Completion -> (SessionRunner -> SessionId -> IO ()) -> (MVar () -> SessionRunner -> SessionId -> IO a) -> IO a
withPausedCall config complete request k = do
    gate <- newEmptyMVar
    asked <- newEmptyMVar
    answered <- newEmptyMVar
    node <- testNode config
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    let held completion = do
            first <- if null completion.completeToolResponses then pure False else tryPutMVar asked ()
            when first $ takeMVar answered
            complete completion
    host <- testHost [node] (const held)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner (Base.slug node.osNodeConfig) (message "go") (Just UntilBlocked)
        let sid = meta.smSessionId
        readMVar asked
        request runner sid
        putMVar answered ()
        (paused, active) <- expectRight =<< awaitRun runner sid 5
        (paused.smStatus, active) @?= (StatusPaused, False)
        hasBackgroundCall <$> currentSession runner sid >>= assertBool "the call still runs"
        k gate runner sid

{- | Post a 'Control' envelope directly to a session's mailbox, bypassing
any tool: the way something like a future admin endpoint would reach it.

Sent at 'Interrupt' priority: per §4, "the user and 'Control' may always
interrupt", and it is what lets R3a's interrupt arm detach an attached call
right away rather than waiting for the ordinary yield-strategy condition
(which, for calls with no explicit 'attachSeconds', can otherwise take
arbitrarily long to next hand control back to the outer run loop).
-}
sendControl :: SessionRunner -> SessionId -> ControlMsg -> IO ()
sendControl runner sid msg = do
    let router = serverMailRouter runner
    mTarget <- router.mrLookup sid
    case mTarget of
        Nothing -> assertFailure "session not reachable via the MailRouter"
        Just (_, mb) -> do
            sent <-
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromSystem "test"
                        , outPriority = Interrupt
                        , outHops = 0
                        , outBody = Control msg
                        }
            either (\e -> assertFailure ("control mail refused: " <> show e)) (const (pure ())) sent

-- | The first completion ever calls the tools; every other one answers.
onceThen :: [LlmToolCall] -> IO Completion
onceThen calls = do
    called <- newIORef False
    pure $ \completion -> do
        first <- atomicModifyIORef' called (\c -> (True, not c))
        if first
            then pure (LlmResponse Nothing Nothing Aeson.Null Nothing, calls)
            else mockCompletion completion

-- | The first completion of a turn calls the tools; the next one answers.
firstThen :: [LlmToolCall] -> Completion
firstThen calls completion
    | null completion.completeToolResponses = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, calls)
    | otherwise = mockCompletion completion

openAICall :: Text -> Text -> Text -> LlmToolCall
openAICall callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= args]
            ]

remoteCall :: Text -> LlmToolCall
remoteCall callId = openAICall callId "fetch_remote" "{}"

slowCall :: LlmToolCall
slowCall = openAICall "call_slow" "io_slow" "{}"

-- | A tool that answers once the gate is open.
gatedTool :: MVar () -> ToolRegistration
gatedTool gate =
    registerIOScriptInLLM
        (IOTools.IOScript (IOTools.IOScriptDescription "slow" "waits for the test") run)
        []
  where
    run _ctx (_ :: Aeson.Value) = do
        readMVar gate
        pure (CByteString.pack "slow result")

-- | 'gatedTool', counting how many times it was started.
countedGatedTool :: IORef.IORef Int -> MVar () -> ToolRegistration
countedGatedTool runs gate =
    registerIOScriptInLLM
        (IOTools.IOScript (IOTools.IOScriptDescription "slow" "waits for the test") run)
        []
  where
    run _ctx (_ :: Aeson.Value) = do
        atomicModifyIORef' runs (\n -> (n + 1, ()))
        readMVar gate
        pure (CByteString.pack "slow result")

message :: Text -> NewMessage
message txt = NewMessage txt [] False

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\e -> assertFailure ("unexpected error: " <> show e)) pure

currentSession :: SessionRunner -> SessionId -> IO Session
currentSession runner sid =
    getSession runner sid >>= maybe (assertFailure "session missing") (pure . fst)

singleToken :: SessionRunner -> SessionId -> IO ContinuationToken
singleToken runner sid = do
    sess <- currentSession runner sid
    case [t | v <- pendingDeferredCalls sess, Just t <- [v.dcvToken]] of
        [t] -> pure t
        other -> assertFailure ("expected one pending call, got " <> show (length other))

hasRunningCall :: Session -> Bool
hasRunningCall sess =
    or [tc.tcState == Running | PartialUserTurn p _ <- take 1 sess.turns, tc <- p.pTrackedToolCalls]

-- | Whether a call runs in the background in any turn of the session.
hasBackgroundCall :: Session -> Bool
hasBackgroundCall sess =
    or [tc.tcState == Running | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls]

-- | Tool results and user messages: everything the LLM was told.
sessionTexts :: Session -> [Text]
sessionTexts sess =
    responseTexts sess <> [q.queryText | UserTurn content _ <- sess.turns, Just q <- [content.userQuery]]

-- | The text of every tool result the session delivered to the LLM.
responseTexts :: Session -> [Text]
responseTexts sess =
    [render r | UserTurn content _ <- sess.turns, (_, r) <- content.userToolResponses]
  where
    render (TextResponse t) = t
    render other = Text.pack (show other)

-- | Event kinds until the run stops (or 5 seconds pass).
eventsUntilStopped :: IO Event -> IO [Text]
eventsUntilStopped next = go []
  where
    go acc = do
        mEvent <- timeout 5_000_000 next
        case mEvent of
            Nothing -> assertFailure ("no run.stopped after " <> show (reverse acc))
            Just event ->
                let acc' = eventKind event.evBody : acc
                 in case event.evBody of
                        RunStopped{} -> pure (reverse acc')
                        _ -> go acc'

-- | Full events (not just kinds) until the run stops (or 5 seconds pass).
collectUntilStopped :: IO Event -> IO [Event]
collectUntilStopped next = go []
  where
    go acc = do
        mEvent <- timeout 5_000_000 next
        case mEvent of
            Nothing -> assertFailure ("no run.stopped after " <> show (map (eventKind . (.evBody)) (reverse acc)))
            Just event ->
                let acc' = event : acc
                 in case event.evBody of
                        RunStopped{} -> pure (reverse acc')
                        _ -> go acc'

-- | 'subscribe', asserting the replay is available (never unavailable with
-- @after = Nothing@, or right after events the caller knows are still in
-- the ring).
expectSubscribed :: SessionRunner -> SubscribeScope -> Maybe EventSeq -> IO (IO Event)
expectSubscribed runner scope after =
    subscribe runner scope after >>= \case
        Right next -> pure next
        Left ReplayUnavailable -> assertFailure "replay unexpectedly unavailable"

-- | Poll a condition every 20ms for up to 5 seconds.
waitUntil :: IO Bool -> Assertion
waitUntil = waitUntilFor 250

-- | Poll a condition every 20ms for up to @n@ attempts.
waitUntilFor :: Int -> IO Bool -> Assertion
waitUntilFor attempts check = go attempts
  where
    go 0 = assertFailure "condition not reached in time"
    go n = do
        ok <- check
        if ok then pure () else threadDelay 20_000 >> go (n - 1)
