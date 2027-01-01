{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | End-to-end tests for asynchronous tool calls driven through the session
stepper: partial turns, placeholder responses, late result delivery,
cancellation, orphaned calls, and fallbacks.
-}
module AsyncToolCallsTests (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.STM (atomically, flushTQueue)
import Control.Exception (IOException, onException, throwIO, try)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import System.IO.Error (ioeGetErrorString)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Time (UTCTime, getCurrentTime)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Data.UUID (nil)
import Prod.Tracer (silent)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@=?), (@?=))

import qualified System.Agents.Base as Base
import System.Agents.OS.Conversation.ToolCalls (createToolCallEntity, recordChildSession, registerToolCallComponents)
import System.Agents.OS.Core.Types (EntityId (..))
import System.Agents.OS.Core.World (World, newWorld)
import System.Agents.OS.Events (OSEmission (..), ToolCallActivity (..), ToolCallPhase (..), newQueueEmitter)
import System.Agents.Session.Base
import System.Agents.SessionStore (readSessionFromFile, storeSessionToFile)
import System.Agents.SessionPrint (OrderPreference (..), PrintVisibility (..), SessionPrintOptions (..), formatSessionAsMarkdown)
import System.Agents.Session.Async.Engine (maxNoticesPerCall, shutdownAsyncEngine)
import System.Agents.Session.Loop (BlockedOnDeferredCalls (..), isBlockedOnDeferredCalls, run, runAsyncKeepingAgent, runUntilBlocked)
import System.Agents.Session.Step (buildContext, naiveTilNoToolCallStep, pollRunningCall, runStepMAsync, runStepMSync)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc)
import System.Timeout (timeout)
import System.Agents.Tools.Bash (runProcessReportingOutput)
import System.Agents.Tools.SystemToolbox.Mail (sendToToolCall)
import System.Agents.TUI.ToolCallActivity (
    ToolCallView (..),
    applyToolCallActivity,
    describeToolCallView,
    pruneToolCallViews,
    sessionToolCallViews,
    summarizeProgress,
 )
import System.Agents.Tools.Context (ToolExecutionContext, ToolPortal, ToolResult (..))
import qualified System.Agents.Tools.Context as Ctx
import System.Agents.Tools.SystemToolbox.ToolCallStatus (
    cancelToolCallById,
    clampWaitSeconds,
    getToolCallStatus,
    listRunningToolCalls,
    waitForCallsOrMail,
 )
import System.Agents.Tools.SystemToolbox.Types (
    CancelToolCallParams (..),
    CancelToolCallResult (..),
    GetToolCallStatusParams (..),
    ListRunningToolCallsResult (..),
    QueryError (..),
    RunningToolCallInfo (..),
    SendMessageResult (..),
    SendToToolCallParams (..),
    SendToToolCallResult (..),
    ToolCallStatusResult (..),
    WaitParams (..),
    WaitResult (..),
 )

tests :: TestTree
tests =
    testGroup
        "Async tool calls (end-to-end)"
        [ testCase "partial turn shows a placeholder and the late result is delivered once" partialTurnLateDelivery
        , testCase "cancel-tool-call interrupts a running background call" cancelInterruptsCall
        , testCase "running call without an OS entity resolves as orphaned" orphanedCallResolves
        , testCase "a call running at shutdown is orphaned after a reload" orphanedAcrossRestart
        , testCase "a rerunOnRestart call running at shutdown is run again after a reload" rerunAcrossRestart
        , testCase "a rerunOnRestart call is run again at most as many times as its budget" rerunBudgetIsSpent
        , testCase "a rerunOnRestart call whose thread still runs is not started twice" rerunSkipsLiveCall
        , testCase "a rerunOnRestart call whose result is in unread mail is not run again" rerunSkipsAnsweredCall
        , testCase "the rerunOnRestart decorator round-trips, with one re-run by default" rerunDecoratorJson
        , testCase "resuming a partial turn replaces it instead of stacking" resumeReplacesPartialTurn
        , testCase "RunAsync call that cannot be tracked runs inline" untrackableCallRunsInline
        , testCase "asynchronous agent without a World gets a private one" asyncWithoutWorld
        , testCase "ctxMaxConcurrency bounds concurrently running calls" maxConcurrencyBoundsCalls
        , testCase "engine publishes activity events on the event queue" engineEmitsActivity
        , testCase "a background call's completion is posted as ToolCallFinished mail" backgroundCompletionPostsMail
        , testCase "background results win the race against a pending user query" backgroundWinsUserQueryRace
        , testCase "a user query wins the race against running background calls" userQueryWinsRace
        , testGroup
            "TUI activity view"
            [ testCase "tracks latest phase and progress per call" activityViewTracksProgress
            , testCase "pruning keeps finished calls the session still shows running" activityViewPrune
            , testCase "summarizes progress payloads" activitySummaries
            ]
        , testCase "markdown export shows partial turn call status" markdownPartialTurn
        , testCase "runUntilBlocked returns a session blocked on deferred calls" runUntilBlockedOnDeferred
        , testCase "runUntilBlocked stops on a Control Pause sent mid-wait" runUntilBlockedStopsOnPauseMidWait
        , testCase "a failing run cancels background calls" runFailureCancelsBackgroundCalls
        , testCase "a call that outlives ctxAsyncCallTimeout fails" callTimesOut
        , testGroup
            "residual gaps"
            [ testCase "a result read with get-tool-call-status is not repeated by the late notice" statusReadNotRepeated
            , testCase "a result read in the turn that delivers it is not repeated" statusReadInSameTurnNotRepeated
            , testCase "with a mailbox, a late result reaches the LLM once" lateResultOnceWithMailbox
            , testCase "with a mailbox, a result read with get-tool-call-status is not repeated" statusReadNotRepeatedWithMailbox
            , testCase "with a mailbox, an attached call's result is not repeated as mail" attachedResultNotRepeatedAsMail
            , testCase "cancel-tool-call kills a call owned by another agent's engine" cancelReachesForeignEngine
            , testCase "run stops on a turn that only waits on deferred calls" runStopsOnDeferredOnly
            , testCase "a synchronous step does not repeat a result read with get-tool-call-status" statusReadNotRepeatedSyncStep
            , testCase "the real result of a call reported lost is still rendered when its mail comes" lostCallMailRendered
            , testCase "mail about a call the session has the result of is read past in a new process" answeredCallMailReadPast
            , testCase "runAsyncKeepingAgent hands back the engine that owns the running calls" runAsyncHandsBackEngine
            , testCase "mail reaches a session that idles on a background call" mailEndsIdleWait
            , testCase "the mail of a finished call does not end a wait for all calls" finishedMailKeepsWaitingForAll
            , testCase "Control mail does not end the idle wait with an empty turn" controlMailKeepsIdleWait
            ]
        , testGroup
            "Phase 2: attach / detach"
            [ testCase "attachSeconds detaches a call after its deadline" attachSecondsDetaches
            , testCase "an interrupt envelope detaches attached calls (R3a)" interruptDetachesAttachedCalls
            , testCase "a normal envelope does not detach an attached call" normalMailDoesNotDetach
            , testCase "wait wakes on a named call becoming final" waitWakesOnNamedCall
            , testCase "wait wakes on any-call" waitWakesOnAnyCall
            , testCase "wait wakes on mail without consuming it" waitWakesOnMail
            , testCase "wait times out when nothing happens" waitTimesOut
            , testCase "clampWaitSeconds caps at maxWaitSeconds" clampWaitSecondsCapsRequest
            ]
        , testGroup
            "Phase 4: detached sub-agent calls expose their child session id"
            [ testCase "pollRunningCall copies a recorded child session id onto the tracked call" pollRunningCallCopiesChildSessionId
            , testCase "pollRunningCall leaves tcChildSessionId absent for an ordinary call" pollRunningCallLeavesChildSessionIdAbsent
            , testCase "a running placeholder includes childSessionId when known" placeholderIncludesChildSessionId
            , testCase "a running placeholder omits childSessionId for an ordinary call" placeholderOmitsChildSessionIdByDefault
            ]
        , testGroup
            "notify progress level"
            [ testCase "a notify-level payload is posted as mail while the call runs" noticePostsMail
            , testCase "ordinary progress posts no mail" plainProgressPostsNoMail
            , testCase "a call posts at most maxNoticesPerCall notices" noticesAreCapped
            , testCase "a notice wakes an idle session and reaches the model, the call still running" noticeReachesModel
            , testCase "a notice wakes wait" noticeWakesWait
            , testCase "a ::notify:: line on stderr is reported at the notify level" stderrNotifyLine
            ]
        , testGroup
            "send-to-tool-call"
            [ testCase "mails the child session of a running sub-agent call" sendToToolCallReachesChild
            , testCase "refuses a call that has no child session" sendToToolCallNeedsChild
            , testCase "refuses a call that already finished" sendToToolCallNeedsRunningCall
            , testCase "refuses an unknown call" sendToToolCallUnknownCall
            , testCase "keeps the sender's mail scope" sendToToolCallKeepsScope
            ]
        , testGroup
            "subprocess output"
            [ testCase "reports output lines while the process runs" processReportsOutput
            , testCase "cancelling the call terminates the process" processKilledOnCancel
            , testCase "cancelling the call kills processes the script started" processGroupKilledOnCancel
            ]
        ]

-------------------------------------------------------------------------------
-- Scenarios
-------------------------------------------------------------------------------

{- | Two async calls, one fast and one gated. With 'YieldOnAnyProgress' the
step yields a partial turn, the LLM sees a placeholder for the slow call,
and when the LLM ends its turn without tool calls the stepper waits for the
slow call and delivers its result in a user message.
-}
partialTurnLateDelivery :: Assertion
partialTurnLateDelivery = do
    world <- mkWorld
    gate <- newEmptyMVar
    completions <- newIORef []
    script <-
        newIORef
            [ [mkCall "call_fast" "fast", mkCall "call_slow" "slow"]
            , []
            , []
            ]
    let agent =
            (mkAgent world YieldOnAnyProgress (gatedToolCall gate))
                { complete = scriptedComplete script completions
                }
    let s0 = initialSession

    -- LLM issues both calls.
    (a1, s1) <- stepOk agent s0
    -- Both start; the fast one finishes, the slow one is still running.
    (a2, s2) <- stepOk a1 s1
    case s2.turns of
        (PartialUserTurn partial _ : _) ->
            map (\tc -> (providerToolCallId tc.tcCall, tc.tcState)) partial.pTrackedToolCalls
                @?= [(Just "call_fast", Completed), (Just "call_slow", Running)]
        _ -> assertFailure "expected a partial user turn"
    assertBool "engine should be kept on the agent" (isJustEngine a2)

    -- The LLM is asked with a placeholder for the slow call.
    (a3, s3) <- stepOk a2 s2
    firstPartial <- lastCompletion completions
    map (providerToolCallId . fst) firstPartial.completeToolResponses @?= [Just "call_fast", Just "call_slow"]
    case map snd firstPartial.completeToolResponses of
        [TextResponse "fast-result", JsonResponse (Object placeholder)] ->
            KeyMap.lookup "status" placeholder @?= Just (String "running")
        other -> assertFailure $ "unexpected tool responses: " <> show other

    -- The LLM ended its turn without tool calls: the stepper waits for the
    -- slow call (released shortly) and delivers its result.
    void $ forkIO $ threadDelay 50000 >> putMVar gate ()
    (a4, s4) <- stepOk a3 s3
    case s4.turns of
        (UserTurn content _ : _) -> do
            content.userToolResponses @?= []
            case content.userQuery of
                Just q -> do
                    assertBool "notice mentions the call id" ("call_slow" `Text.isInfixOf` q.queryText)
                    assertBool "notice includes the result" ("slow-result" `Text.isInfixOf` q.queryText)
                Nothing -> assertFailure "expected a notice with the late result"
        _ -> assertFailure "expected a user turn with the late result"
    length [() | PartialUserTurn _ _ <- s4.turns] @?= 1

    -- The LLM sees the notice; the partial turn keeps its placeholder.
    (a5, s5) <- stepOk a4 s4
    final <- lastCompletion completions
    case final.completeQuery of
        Just q -> assertBool "query carries the late result" ("slow-result" `Text.isInfixOf` q.queryText)
        Nothing -> assertFailure "expected the late-result query"
    allCompletions <- readIORef completions
    mapM_ assertToolMessagesPaired allCompletions

    -- Nothing is left in the background, so the session stops.
    (_, res6) <- runStepMAsync convId a5 s5
    case res6 of
        Left _ -> pure ()
        Right _ -> assertFailure "expected the session to stop"

{- | A call cancelled through the capability, addressed by its provider id,
has its thread interrupted and resolves as failed on the next step.
-}
cancelInterruptsCall :: Assertion
cancelInterruptsCall = do
    world <- mkWorld
    interrupted <- newIORef False
    finished <- newIORef False
    let slowCall _ _ = do
            (threadDelay 10000000 >> writeIORef finished True) `onException` writeIORef interrupted True
            pure $ TextResponse "should not happen"
    let agent = mkAgent world (YieldOnTimeout 20) slowCall
    let s0 = sessionWithCalls [mkCall "call_slow" "slow"]

    (a1, s1) <- stepOk agent s0
    case s1.turns of
        (PartialUserTurn partial _ : _) -> map tcState partial.pTrackedToolCalls @?= [Running]
        _ -> assertFailure "expected a partial user turn"

    let ctx = buildContext a1 s1 convId
    Right (ListRunningToolCallsResult running) <- listRunningToolCalls ctx
    map rtciToolCallId running @?= ["call_slow"]
    Right status <- getToolCallStatus ctx (statusParams "call_slow")
    tcsrToolName status @?= Just "slow"
    tcsrIsFinal status @?= False

    Right cancelled <- cancelToolCallById ctx (CancelToolCallParams "call_slow" Nothing)
    ccrCancelled cancelled @?= True
    readIORef interrupted >>= (@?= True)
    readIORef finished >>= (@?= False)
    Right after <- getToolCallStatus ctx (statusParams "call_slow")
    tcsrStatus after @?= "cancelled"

    -- The next step resolves the partial turn, then asks the LLM.
    (_, s2) <- stepOk a1 s1
    case s2.turns of
        (LlmTurn _ _ : UserTurn content _ : _) ->
            map snd content.userToolResponses @?= [TextResponse "async tool call was cancelled"]
        _ -> assertFailure "expected the cancelled call to finalize the user turn"

-- | A running call whose entity is gone (e.g. after a restart) is failed.
orphanedCallResolves :: Assertion
orphanedCallResolves = do
    world <- mkWorld
    let tracked =
            TrackedToolCall
                { tcId = ToolCallId UUID.nil
                , tcCall = mkCall "call_lost" "lost"
                , tcState = Running
                , tcResult = Nothing
                , tcContinuation = Nothing
                , tcPolicy = AppliedPolicy (RunAsync Nothing) Nothing
                , tcEntityId = Just (EntityId UUID.nil)
                , tcDeliveredLate = False
                , tcScriptCalls = Nothing
                }
    let partial = PartialUserTurnContent (SystemPrompt "test") [] Nothing [tracked] [] False
    let s0 = (sessionWithCalls [tracked.tcCall]){turns = [PartialUserTurn partial Nothing, llmTurnWith [tracked.tcCall]]}
    let agent = mkAgent world YieldWhenAllDone (\_ _ -> pure $ TextResponse "unused")
    (_, s1) <- stepOk agent s0
    case s1.turns of
        [LlmTurn _ _, UserTurn content _, LlmTurn _ _] ->
            case map snd content.userToolResponses of
                [TextResponse txt] -> assertBool "response explains the orphan" ("orphaned" `Text.isInfixOf` txt)
                other -> assertFailure $ "unexpected responses: " <> show other
        other -> assertFailure $ "unexpected turns: " <> show (length other)

{- | Simulates a restart: a session with a call still running is written to
disk, reloaded in a fresh 'World' (as a new process would), and the call is
reported as orphaned instead of hanging.
-}
orphanedAcrossRestart :: Assertion
orphanedAcrossRestart =
    withSystemTempDirectory "async-restart" $ \dir -> do
        gate <- newEmptyMVar
        world <- mkWorld
        let agent = mkAgent world (YieldOnTimeout 20) (gatedToolCall gate)
        (_, running) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
        [Running] @=? [tc.tcState | p <- partialTurns running, tc <- p.pTrackedToolCalls]

        -- The process goes away: the session survives, the world does not.
        storeSessionToFile running (dir </> "session.json")
        Just reloaded <- readSessionFromFile (dir </> "session.json")

        freshWorld <- mkWorld
        let restarted = mkAgent freshWorld (YieldOnTimeout 20) (gatedToolCall gate)
        -- The capability reports the call as final and orphaned.
        Right status <- getToolCallStatus (buildContext restarted reloaded convId) (statusParams "call_slow")
        tcsrStatus status @?= "orphaned"
        tcsrIsFinal status @?= True
        -- And the stepper resolves the turn instead of waiting forever.
        (_, s2) <- stepOk restarted reloaded
        case [c | UserTurn c _ <- s2.turns] of
            (content : _) -> case map snd content.userToolResponses of
                [TextResponse txt] -> assertBool "response explains the orphan" ("orphaned" `Text.isInfixOf` txt)
                other -> assertFailure $ "unexpected responses: " <> show other
            _ -> assertFailure "expected a user turn"
        putMVar gate ()

{- | A restart in the middle of a background call of a tool marked as safe to
run twice. The session is written to disk with the call still running, the
process goes away with the call's thread, and a new process (a fresh world,
a new agent) reloads the session: the call is started again under the same
id instead of being reported as orphaned, and its result is delivered late,
saying that it was run again.
-}
rerunAcrossRestart :: Assertion
rerunAcrossRestart =
    withSystemTempDirectory "async-rerun" $ \dir -> do
        gate <- newEmptyMVar
        runs <- newIORef (0 :: Int)
        (a1, detached) <- startedThenDetached runs gate
        -- The LLM gets the placeholder and ends its turn: the call is now a
        -- background call of an earlier turn.
        (a2, waiting) <- stepOk a1 detached
        [Running] @=? [tc.tcState | tc <- backgroundCalls waiting]
        readIORef runs >>= (@?= 1)

        storeSessionToFile waiting (dir </> "session.json")
        processDies a2
        Just reloaded <- readSessionFromFile (dir </> "session.json")
        [1] @=? [rerunsLeft tc.tcPolicy.apDisposition | tc <- backgroundCalls reloaded]

        freshWorld <- mkWorld
        -- The step waits for the call it started again; let that one finish.
        void $ forkIO $ waitForRuns runs 2 >> putMVar gate ()
        (_, s3) <- stepOk (rerunAgent runs gate freshWorld) reloaded
        readIORef runs >>= (@?= 2)
        case s3.turns of
            (UserTurn content _ : _) -> case content.userQuery of
                Just q -> do
                    assertBool ("the result of the second run: " <> show q.queryText) ("slow-result" `Text.isInfixOf` q.queryText)
                    assertBool ("says it ran again: " <> show q.queryText) ("run again from the start after a restart" `Text.isInfixOf` q.queryText)
                    assertBool ("not orphaned: " <> show q.queryText) (not ("orphaned" `Text.isInfixOf` q.queryText))
                Nothing -> assertFailure "expected a notice with the late result"
            _ -> assertFailure "expected a user turn with the late result"
        -- The re-run is spent in the session, and the call is delivered.
        [(0, True)] @=? [(rerunsLeft tc.tcPolicy.apDisposition, tc.tcDeliveredLate) | p <- partialTurns s3, tc <- p.pTrackedToolCalls]

{- | The budget is what bounds a tool that takes its process down with it:
after the one re-run it allows, a second restart reports the call as
orphaned, like a call of any other tool.
-}
rerunBudgetIsSpent :: Assertion
rerunBudgetIsSpent = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    (a1, detached) <- startedThenDetached runs gate
    processDies a1

    secondWorld <- mkWorld
    (a2, again) <- stepOk (rerunAgent runs gate secondWorld) detached
    waitForRuns runs 2
    [(Running, 0)] @=? [(tc.tcState, rerunsLeft tc.tcPolicy.apDisposition) | p <- partialTurns again, tc <- p.pTrackedToolCalls]
    Right status <- getToolCallStatus (buildContext a2 again convId) (statusParams "call_slow")
    tcsrStatus status @?= "running"
    processDies a2

    thirdWorld <- mkWorld
    -- The LLM had its placeholder, so the loss is told in the late notice.
    (a3, s3) <- stepOk (rerunAgent runs gate thirdWorld) again
    case s3.turns of
        (UserTurn content _ : _) ->
            assertBool ("notice explains the orphan: " <> show content.userQuery) (maybe False (("orphaned" `Text.isInfixOf`) . (.queryText)) content.userQuery)
        _ -> assertFailure "expected a user turn"
    threadDelay 50000
    readIORef runs >>= (@?= 2)
    processDies a3

{- | A session reloaded by a new agent in the process that still runs the
call (nothing died) must not start a second copy of it: the call is handled
as before the re-run existed.
-}
rerunSkipsLiveCall :: Assertion
rerunSkipsLiveCall = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    (a1, detached) <- startedThenDetached runs gate
    freshWorld <- mkWorld
    (_, s2) <- stepOk (rerunAgent runs gate freshWorld) detached
    threadDelay 50000
    readIORef runs >>= (@?= 1)
    assertBool "resolved as before" (any ("orphaned" `Text.isInfixOf`) [txt | UserTurn c _ <- s2.turns, (_, TextResponse txt) <- c.userToolResponses])
    processDies a1

{- | A call that ended right before the restart left its result in the
(durable) mailbox. It is not run again: that mail delivers the result.
-}
rerunSkipsAnsweredCall :: Assertion
rerunSkipsAnsweredCall = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    (a1, detached) <- startedThenDetached runs gate
    processDies a1
    [callId] <- pure [tc.tcId | p <- partialTurns detached, tc <- p.pTrackedToolCalls]
    mb <- newInMemoryMailbox
    _ <-
        mb.mbSend
            Outgoing
                { outId = Nothing
                , outStartsRun = False
                , outFrom = FromToolCall callId
                , outPriority = Normal
                , outHops = 0
                , outBody = ToolCallFinished callId Completed (TextResponse "result-from-before")
                }
    freshWorld <- mkWorld
    (a2, s2) <- stepOk (rerunAgent runs gate freshWorld){ctxMailbox = Just mb} detached
    threadDelay 50000
    readIORef runs >>= (@?= 1)
    -- Its result is the call's tool message, and the mail is not rendered too.
    [TextResponse "result-from-before"] @=? take 1 [r | UserTurn c _ <- s2.turns, (_, r) <- c.userToolResponses]
    (_, s3) <- stepOk (askingUser "next" a2) s2
    occurrencesInUserTurns "result-from-before" s3 @?= 1

rerunDecoratorJson :: Assertion
rerunDecoratorJson = do
    Aeson.eitherDecode "{\"tag\": \"rerunOnRestart\"}" @?= Right (WithRerunOnRestart 1)
    Aeson.eitherDecode (Aeson.encode (WithRerunOnRestart 3)) @?= Right (WithRerunOnRestart 3)
    let disp = Decorate [WithTruncate 10, WithRerunOnRestart 2] (RunAsync Nothing)
    rerunsLeft disp @?= 2
    rerunsLeft (spendRerun disp) @?= 1
    rerunsLeft (spendRerun (spendRerun (spendRerun disp))) @?= 0
    rerunsLeft (RunAsync Nothing) @?= 0
    spendRerun (RunAsync Nothing) @?= RunAsync Nothing

-- | An agent whose @slow@ tool counts its runs, waits for the gate, and is
-- marked as safe to run again after a restart (once).
rerunAgent :: IORef Int -> MVar () -> World -> Agent (LlmTurnContent, Session)
rerunAgent runs gate world =
    (mkAgent world (YieldOnTimeout 20) tool)
        { ctxToolCallPolicy = \_ _ -> Decorate [WithRerunOnRestart 1] (RunAsync Nothing)
        }
  where
    tool ctx call = atomicModifyIORef' runs (\n -> (n + 1, ())) >> gatedToolCall gate ctx call

-- | A first process starts the @slow@ call and its step detaches it: the
-- session's head turn is partial, with the call running.
startedThenDetached :: IORef Int -> MVar () -> IO (Agent (LlmTurnContent, Session), Session)
startedThenDetached runs gate = do
    world <- mkWorld
    (agent, sess) <- stepOk (rerunAgent runs gate world) (sessionWithCalls [mkCall "call_slow" "slow"])
    [Running] @=? [tc.tcState | p <- partialTurns sess, tc <- p.pTrackedToolCalls]
    waitForRuns runs 1
    pure (agent, sess)

-- | What a process that goes away does to its background calls: their
-- threads stop, and nothing is written anywhere.
processDies :: Agent r -> IO ()
processDies agent = mapM_ shutdownAsyncEngine agent.ctxAsyncEngine

-- | Wait (up to 5 seconds) until the tool was started this many times.
waitForRuns :: IORef Int -> Int -> IO ()
waitForRuns runs n = go (250 :: Int)
  where
    go 0 = assertFailure ("the tool was not started " <> show n <> " times")
    go k = do
        started <- readIORef runs
        if started >= n then pure () else threadDelay 20000 >> go (k - 1)

{- | A partial turn holding a deferred call and a running call is resumed
twice; each resume replaces the head turn.
-}
resumeReplacesPartialTurn :: Assertion
resumeReplacesPartialTurn = do
    world <- mkWorld
    gate <- newEmptyMVar
    let policy _ call
            | callName call == "defer_me" = Defer (Reason "external")
            | otherwise = RunAsync Nothing
    let agent = (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate)){ctxToolCallPolicy = policy}
    let s0 = sessionWithCalls [mkCall "call_defer" "defer_me", mkCall "call_slow" "slow"]
    (a1, s1) <- stepOk agent s0
    (a2, s2) <- stepOk a1 s1
    putMVar gate ()
    (_, s3) <- stepOk a2 s2
    map (length . partialTurns) [s1, s2, s3] @?= [1, 1, 1]
    length s3.turns @?= 2
    case partialTurns s3 of
        [p] -> map tcState p.pTrackedToolCalls @?= [Deferred, Completed]
        _ -> assertFailure "expected one partial turn"

-- | A malformed call has no OS entity, so it runs inline instead of crashing.
untrackableCallRunsInline :: Assertion
untrackableCallRunsInline = do
    world <- mkWorld
    let agent = mkAgent world YieldWhenAllDone (\_ _ -> pure $ TextResponse "inline")
    let s0 = sessionWithCalls [LlmToolCall (String "not a tool call")]
    (_, s1) <- stepOk agent s0
    case s1.turns of
        (UserTurn content _ : _) -> map snd content.userToolResponses @?= [TextResponse "inline"]
        _ -> assertFailure "expected a full user turn"

-- | Async mode must not silently run inline just because no World was set.
asyncWithoutWorld :: Assertion
asyncWithoutWorld = do
    world <- mkWorld
    gate <- newEmptyMVar
    let agent = (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate)){ctxWorld = Nothing}
    (a1, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case s1.turns of
        (PartialUserTurn partial _ : _) -> map tcState partial.pTrackedToolCalls @?= [Running]
        _ -> assertFailure "expected a partial user turn"
    assertBool "world should be created" (isJust a1.ctxWorld)
    assertBool "engine should be created" (isJustEngine a1)
    putMVar gate ()
    Right done <- getToolCallStatus (buildContext a1 s1 convId) (GetToolCallStatusParams "call_slow" False True 5)
    tcsrStatus done @?= "completed"
    (_, s2) <- stepOk a1 s1
    case s2.turns of
        (LlmTurn _ _ : UserTurn content _ : _) ->
            map snd content.userToolResponses @?= [TextResponse "slow-result"]
        _ -> assertFailure "expected the call to complete"

-- | With a limit of one, calls issued together never overlap.
maxConcurrencyBoundsCalls :: Assertion
maxConcurrencyBoundsCalls = do
    world <- mkWorld
    active <- newIORef (0 :: Int)
    peak <- newIORef (0 :: Int)
    let tool _ _ = do
            n <- atomicModifyIORef' active (\x -> (x + 1, x + 1))
            atomicModifyIORef' peak (\p -> (max p n, ()))
            threadDelay 20000
            atomicModifyIORef' active (\x -> (x - 1, ()))
            pure $ TextResponse "done"
    let agent = (mkAgent world YieldWhenAllDone tool){ctxMaxConcurrency = Just 1}
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_a" "a", mkCall "call_b" "b", mkCall "call_c" "c"])
    case s1.turns of
        (UserTurn content _ : _) -> length content.userToolResponses @?= 3
        _ -> assertFailure "expected a full user turn"
    readIORef peak >>= (@?= 1)

-- | Start, progress, and completion reach the 'ctxEmit' queue emitter.
engineEmitsActivity :: Assertion
engineEmitsActivity = do
    world <- mkWorld
    (queue, emitter) <- newQueueEmitter
    let tool ctx _ = do
            mapM_ ($ String "halfway") (Ctx.ctxProgressCallback ctx)
            pure $ TextResponse "done"
    let agent = (mkAgent world YieldWhenAllDone tool){ctxEmit = Just emitter}
    _ <- stepOk agent (sessionWithCalls [mkCall "call_a" "a"])
    events <- atomically $ flushTQueue queue
    [(act.tcaProviderCallId, act.tcaToolName, act.tcaPhase) | EmitToolCallActivity act <- events]
        @?= [ (Just "call_a", "a", ToolCallStarted)
            , (Just "call_a", "a", ToolCallProgressed (String "halfway"))
            , (Just "call_a", "a", ToolCallCompleted)
            ]

{- | Per @todos/session-mailbox.md@ §3, the engine posts a background call's
final result to the owning session's mailbox as 'ToolCallFinished' mail.
-}
backgroundCompletionPostsMail :: Assertion
backgroundCompletionPostsMail = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    let tool _ call = pure $ TextResponse (callName call <> "-result")
    let agent = (mkAgent world YieldWhenAllDone tool){ctxMailbox = Just mb}
    _ <- stepOk agent (sessionWithCalls [mkCall "call_a" "a"])
    mEnvelopes <- timeout (5 * 1000 * 1000) $ atomically $ awaitMail mb 0 (const True)
    case mEnvelopes of
        Nothing -> assertFailure "expected ToolCallFinished mail after the background call completed"
        Just [e] -> case e.envBody of
            ToolCallFinished _tcid state response -> do
                state @?= Completed
                response @?= TextResponse "a-result"
            other -> assertFailure $ "expected ToolCallFinished mail, got " <> show other
        Just other -> assertFailure $ "expected exactly one envelope, got " <> show (length other)

{- | While waiting for user input, a background call finishing delivers its
result without a user query.
-}
backgroundWinsUserQueryRace :: Assertion
backgroundWinsUserQueryRace = do
    (_, gate, a1, s1) <- sessionWithBackgroundCall
    never <- newEmptyMVar :: IO (MVar ())
    let agent = a1{usrQuery = readMVar never >> pure (Just (UserQuery "too late" [])), step = askInputWhenIdle}
    void $ forkIO $ threadDelay 20000 >> putMVar gate ()
    (_, s2) <- stepOk agent s1
    case s2.turns of
        (UserTurn content _ : _) -> case content.userQuery of
            Just q -> do
                assertBool "notice includes the result" ("slow-result" `Text.isInfixOf` q.queryText)
                assertBool "no user text" (not ("too late" `Text.isInfixOf` q.queryText))
            Nothing -> assertFailure "expected the late-result notice"
        _ -> assertFailure "expected a user turn"

-- | A user query arriving first is sent right away; the call keeps running.
userQueryWinsRace :: Assertion
userQueryWinsRace = do
    (_, gate, a1, s1) <- sessionWithBackgroundCall
    let agent = a1{usrQuery = pure (Just (UserQuery "hello" [])), step = askInputWhenIdle}
    (_, s2) <- stepOk agent s1
    case s2.turns of
        (UserTurn content _ : _) -> fmap (.queryText) content.userQuery @?= Just "hello"
        _ -> assertFailure "expected a user turn"
    [tc.tcState | p <- partialTurns s2, tc <- p.pTrackedToolCalls] @?= [Running]
    putMVar gate ()

activityViewTracksProgress :: Assertion
activityViewTracksProgress = do
    t <- getCurrentTime
    let act phase = activity t phase
        views =
            foldr
                applyToolCallActivity
                Map.empty
                (reverse [act ToolCallStarted, act (ToolCallProgressed (String "line 1")), act ToolCallCompleted])
    case Map.elems (sessionToolCallViews (SessionId nil) views) of
        [v] -> do
            v.tcvLatest.tcaPhase @?= ToolCallCompleted
            v.tcvLastProgress @?= Just (String "line 1")
            describeToolCallView v @?= "finished, result pending delivery"
        other -> assertFailure $ "unexpected views: " <> show other

activityViewPrune :: Assertion
activityViewPrune = do
    t <- getCurrentTime
    let done = applyToolCallActivity (activity t ToolCallCompleted) Map.empty
        runningCall = trackedCall Running
        stillRunning = (sessionWithCalls []){turns = [PartialUserTurn (PartialUserTurnContent (SystemPrompt "p") [] Nothing [runningCall] [] False) Nothing]}
        caughtUp = (sessionWithCalls []){turns = [PartialUserTurn (PartialUserTurnContent (SystemPrompt "p") [] Nothing [trackedCall Completed] [] False) Nothing]}
    Map.size (pruneToolCallViews stillRunning done) @?= 1
    Map.size (pruneToolCallViews caughtUp done) @?= 0
    let started = applyToolCallActivity (activity t ToolCallStarted) Map.empty
    Map.size (pruneToolCallViews caughtUp started) @?= 1

activitySummaries :: Assertion
activitySummaries = do
    summarizeProgress (String "a\nb\n") @?= "b"
    summarizeProgress (object ["line" .= ("out" :: Text), "n" .= (3 :: Int)]) @?= "out"
    summarizeProgress (object ["n" .= (3 :: Int)]) @?= "{\"n\":3}"
    Text.length (summarizeProgress (String (Text.replicate 200 "x"))) @?= 100

{- | A deferred call next to a slow async call: the loop waits for the async
call, then returns instead of spinning on the deferred one.
-}
runUntilBlockedOnDeferred :: Assertion
runUntilBlockedOnDeferred = do
    world <- mkWorld
    gate <- newEmptyMVar
    let policy _ call
            | callName call == "defer_me" = Defer (Reason "external")
            | otherwise = RunAsync Nothing
    let agent = (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate)){ctxToolCallPolicy = policy}
    void $ forkIO $ threadDelay 50000 >> putMVar gate ()
    res <- timeout 5000000 $ runUntilBlocked convId agent (sessionWithCalls [mkCall "call_defer" "defer_me", mkCall "call_slow" "slow"])
    case res of
        Nothing -> assertFailure "runUntilBlocked did not return"
        Just (Left _) -> assertFailure "expected a blocked session"
        Just (Right sess) -> do
            assertBool "blocked on deferred calls" (isBlockedOnDeferredCalls sess)
            [map tcState p.pTrackedToolCalls | p <- take 1 (partialTurns sess)] @?= [[Deferred, Completed]]

-------------------------------------------------------------------------------
-- Residual gaps (todos/async-tool-calls-progress.md, "Known gaps")
-------------------------------------------------------------------------------

-- | Occurrences of the needle in what a completion sends the LLM for the
-- current turn: the user query and the tool messages.
occurrencesInCompletion :: Text -> LlmCompletion -> Int
occurrencesInCompletion needle completion =
    Text.count needle $
        maybe "" (.queryText) completion.completeQuery
            <> Text.pack (show (map snd completion.completeToolResponses))

-- | Occurrences over every user turn of a session, as the LLM was sent them.
occurrencesInUserTurns :: Text -> Session -> Int
occurrencesInUserTurns needle sess =
    sum
        [ Text.count needle (maybe "" (.queryText) q <> Text.pack (show (map snd rs)))
        | turn <- sess.turns
        , (q, rs) <- case turn of
            UserTurn c _ -> [(c.userQuery, c.userToolResponses)]
            PartialUserTurn c _ -> [(c.pUserQuery, partialToolMessages c)]
            LlmTurn _ _ -> []
        ]

waitForCompletionParams :: Text -> GetToolCallStatusParams
waitForCompletionParams tid = GetToolCallStatusParams tid True True 5

{- | The model fetched the final result with @get-tool-call-status@ before the
stepper delivered it: the late notice names the call but does not carry the
result a second time.
-}
statusReadNotRepeated :: Assertion
statusReadNotRepeated = do
    (_, gate, a1, s1) <- sessionWithBackgroundCall
    putMVar gate ()
    Right status <- getToolCallStatus (buildContext a1 s1 convId) (waitForCompletionParams "call_slow")
    tcsrIsFinal status @?= True
    (_, s2) <- stepOk a1 s1
    case s2.turns of
        (UserTurn content _ : _) -> case content.userQuery of
            Just q -> do
                assertBool "notice names the call" ("call_slow" `Text.isInfixOf` q.queryText)
                assertBool "notice does not repeat the result" (not ("slow-result" `Text.isInfixOf` q.queryText))
            Nothing -> assertFailure "expected a notice for the finished call"
        _ -> assertFailure "expected a user turn"
    -- Delivered: nothing is left in the background.
    hasBackgroundCalls s2 @?= False

{- | The model asks for the status in the very turn whose user message would
deliver the late result: the result is in the tool message only.
-}
statusReadInSameTurnNotRepeated :: Assertion
statusReadInSameTurnNotRepeated = do
    world <- mkWorld
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], [mkCall "call_check" "check"], []]
    completions <- newIORef []
    let tool ctx call = case callName call of
            "check" ->
                getToolCallStatus ctx (waitForCompletionParams "call_slow") >>= \case
                    Right status -> pure $ JsonResponse (toJSON status)
                    Left err -> pure $ TextResponse (Text.pack (show err))
            _ -> gatedToolCall gate ctx call
    let agent = (mkAgent world (YieldOnTimeout 20) tool){complete = scriptedComplete script completions}
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1 -- starts the slow call; partial turn
    (a3, s3) <- stepOk a2 s2 -- LLM sees the placeholder, asks for the status
    -- The call is final before the turn starts, so the stepper could deliver it.
    putMVar gate ()
    waitUntilNoneRunning (buildContext a3 s3 convId)
    (a4, s4) <- stepOk a3 s3 -- runs the status call
    (_, s5) <- stepOk a4 s4 -- LLM reads it and ends its turn
    occurrencesInUserTurns "slow-result" s5 @?= 1
    hasBackgroundCalls s5 @?= False
    lastCompletion completions >>= \c -> occurrencesInCompletion "slow-result" c @?= 1

-- | Poll 'listRunningToolCalls' until no call is running (bounded).
waitUntilNoneRunning :: ToolExecutionContext -> IO ()
waitUntilNoneRunning ctx = go (200 :: Int)
  where
    go n =
        listRunningToolCalls ctx >>= \case
            Right (ListRunningToolCallsResult []) -> pure ()
            _ | n > 0 -> threadDelay 10000 >> go (n - 1)
            _ -> assertFailure "calls are still running"

{- | The engine also posts a finished call as mail. The stepper delivers the
result itself, so the mail must not carry it a second time.
-}
lateResultOnceWithMailbox :: Assertion
lateResultOnceWithMailbox = do
    (sess, completion) <- lateDeliveryWithMailbox False
    occurrencesInUserTurns "slow-result" sess @?= 1
    occurrencesInCompletion "slow-result" completion @?= 1

statusReadNotRepeatedWithMailbox :: Assertion
statusReadNotRepeatedWithMailbox = do
    (sess, completion) <- lateDeliveryWithMailbox True
    occurrencesInUserTurns "slow-result" sess @?= 0
    occurrencesInCompletion "slow-result" completion @?= 0
    occurrencesInCompletion "call_slow" completion @?= 1

{- | A background call finishes after the LLM ended its turn, in a session
with a mailbox. Returns the session and the completion that delivers it.
-}
lateDeliveryWithMailbox :: Bool -> IO (Session, LlmCompletion)
lateDeliveryWithMailbox readFirst = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], [], []]
    completions <- newIORef []
    let agent =
            (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate))
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1
    (a3, s3) <- stepOk a2 s2
    putMVar gate ()
    if readFirst
        then do
            Right status <- getToolCallStatus (buildContext a3 s3 convId) (waitForCompletionParams "call_slow")
            tcsrIsFinal status @?= True
        else pure ()
    -- The engine posts the mail right after the entity is final.
    _ <- timeout 5000000 $ atomically $ awaitMail mb s3.mailCursor (const True)
    (a4, s4) <- stepOk a3 s3
    (_, s5) <- stepOk a4 s4
    completion <- lastCompletion completions
    hasBackgroundCalls s5 @?= False
    pure (s5, completion)

{- | An attached call that finishes within its turn answers through its tool
message; the mail the engine posted for it adds nothing to the next turn.
-}
attachedResultNotRepeatedAsMail :: Assertion
attachedResultNotRepeatedAsMail = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    script <- newIORef [[mkCall "call_a" "a"], [mkCall "call_b" "b"], []]
    completions <- newIORef []
    let tool _ call = pure $ TextResponse (callName call <> "-result")
    let agent =
            (mkAgent world YieldWhenAllDone tool)
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1 -- runs a
    _ <- timeout 5000000 $ atomically $ awaitMail mb s1.mailCursor (const True)
    (a3, s3) <- stepOk a2 s2 -- LLM asks for b
    (a4, s4) <- stepOk a3 s3 -- runs b: the mail about a is unread here
    (_, s5) <- stepOk a4 s4
    occurrencesInUserTurns "a-result" s5 @?= 1
    occurrencesInUserTurns "b-result" s5 @?= 1

{- | A call started by one agent's engine is cancelled through another agent
that shares the world but not the engine (a session resumed in the same
process with a freshly built agent): the thread is interrupted, not only the
entity marked.
-}
cancelReachesForeignEngine :: Assertion
cancelReachesForeignEngine = do
    world <- mkWorld
    interrupted <- newEmptyMVar
    let slowCall _ _ = do
            threadDelay 10000000 `onException` putMVar interrupted ()
            pure $ TextResponse "should not happen"
    let agent = mkAgent world (YieldOnTimeout 20) slowCall
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    [Running] @=? [tc.tcState | p <- partialTurns s1, tc <- p.pTrackedToolCalls]

    -- A fresh agent: same world, no engine.
    let resumed = mkAgent world (YieldOnTimeout 20) slowCall
    Right cancelled <- cancelToolCallById (buildContext resumed s1 convId) (CancelToolCallParams "call_slow" Nothing)
    ccrCancelled cancelled @?= True
    timeout 2000000 (readMVar interrupted) >>= \case
        Just () -> pure ()
        Nothing -> assertFailure "the call's thread kept running after cancel-tool-call"

{- | 'run' cannot return a session, so on a turn that only waits on deferred
calls it used to loop forever. It now stops with 'BlockedOnDeferredCalls'.
-}
runStopsOnDeferredOnly :: Assertion
runStopsOnDeferredOnly = do
    world <- mkWorld
    let agent =
            (mkAgent world YieldWhenAllDone (\_ _ -> pure $ TextResponse "unused"))
                { ctxToolCallPolicy = \_ _ -> Defer (Reason "external")
                }
    res <- timeout 3000000 $ try $ run convId agent (sessionWithCalls [mkCall "call_defer" "defer_me"])
    case res of
        Nothing -> assertFailure "run kept spinning on a deferred-only partial turn"
        Just (Right _) -> assertFailure "expected run to stop on the deferred calls"
        Just (Left (BlockedOnDeferredCalls sess)) -> do
            assertBool "the session is blocked on deferred calls" (isBlockedOnDeferredCalls sess)
            [map tcState p.pTrackedToolCalls | p <- partialTurns sess] @?= [[Deferred]]

{- | The synchronous stepper delivers late results too (a session that holds
background calls from an asynchronous run): same rule.
-}
statusReadNotRepeatedSyncStep :: Assertion
statusReadNotRepeatedSyncStep = do
    (_, gate, a1, s1) <- sessionWithBackgroundCall
    putMVar gate ()
    Right _ <- getToolCallStatus (buildContext a1 s1 convId) (waitForCompletionParams "call_slow")
    (_, res) <- runStepMSync convId a1{ctxExecutionMode = Synchronous} s1
    case res of
        Right s2 -> do
            occurrencesInUserTurns "slow-result" s2 @?= 0
            occurrencesInUserTurns "result already read" s2 @?= 1
            hasBackgroundCalls s2 @?= False
        Left _ -> assertFailure "expected the session to continue"

{- | A call told lost (its agent was rebuilt while another engine still ran
it) may end after all. Its mail is then the only carrier of the real result,
so it is rendered like any other mail.
-}
lostCallMailRendered :: Assertion
lostCallMailRendered = do
    gate <- newEmptyMVar
    runs <- newIORef (0 :: Int)
    (a1, detached) <- startedThenDetached runs gate
    [callId] <- pure [tc.tcId | p <- partialTurns detached, tc <- p.pTrackedToolCalls]
    mb <- newInMemoryMailbox
    freshWorld <- mkWorld
    let rebuilt = (mkAgent freshWorld YieldWhenAllDone (\_ _ -> pure $ TextResponse "unused")){ctxMailbox = Just mb}
    (a2, s2) <- stepOk rebuilt detached
    occurrencesInUserTurns "orphaned" s2 @?= 1
    finishedMail mb callId "survivor-result"
    (_, s3) <- stepOk (askingUser "hello" a2) s2
    occurrencesInUserTurns "survivor-result" s3 @?= 1
    processDies a1

{- | A session stored with a call's result, read by a process that never ran
the call: the call's mail is unread and says nothing new.
-}
answeredCallMailReadPast :: Assertion
answeredCallMailReadPast = do
    mb <- newInMemoryMailbox
    world <- mkWorld
    let agent w = (mkAgent w YieldWhenAllDone (\_ _ -> pure $ TextResponse "the-result")){ctxMailbox = Just mb}
    (a1, stepped) <- stepOk (agent world) (sessionWithCalls [mkCall "call_one" "one"])
    occurrencesInUserTurns "the-result" stepped @?= 1
    waitForMail mb
    processDies a1
    -- The step reads the mail itself when it is posted in time: here it was not.
    let s1 = stepped{mailCursor = 0}
    freshWorld <- mkWorld
    (_, s2) <- stepOk (askingUser "next" (agent freshWorld)) s1
    occurrencesInUserTurns "the-result" s2 @?= 1
    assertBool "the mail is read past" (s2.mailCursor > s1.mailCursor)
  where
    waitForMail mb = void $ atomically (awaitMail mb 0 (const True))

-- | The agent, its next step a user turn with this query.
askingUser :: Text -> Agent r -> Agent r
askingUser query agent =
    agent
        { usrQuery = pure (Just (UserQuery query []))
        , step = \_ -> pure (AskUserPrompt (MissingUserPrompt True []))
        }

finishedMail :: Mailbox -> ToolCallId -> Text -> IO ()
finishedMail mb callId result =
    void $
        mb.mbSend
            Outgoing
                { outId = Nothing
                , outStartsRun = False
                , outFrom = FromToolCall callId
                , outPriority = Normal
                , outHops = 0
                , outBody = ToolCallFinished callId Completed (TextResponse result)
                }

{- | 'runAsync' pauses with a call still running and used to drop the agent
that holds its engine. The agent handed back owns the call: shutting its
engine down stops the call's thread.
-}
runAsyncHandsBackEngine :: Assertion
runAsyncHandsBackEngine = do
    world <- mkWorld
    interrupted <- newEmptyMVar
    let slowCall _ _ = do
            threadDelay 10000000 `onException` putMVar interrupted ()
            pure $ TextResponse "should not happen"
    let agent = mkAgent world (YieldOnTimeout 20) slowCall
    assertBool "the agent starts without an engine" (not (isJustEngine agent))
    (agent', res) <- runAsyncKeepingAgent convId agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case res of
        Right sess -> [Running] @=? [tc.tcState | p <- partialTurns sess, tc <- p.pTrackedToolCalls]
        Left _ -> assertFailure "expected the run to pause"
    case agent'.ctxAsyncEngine of
        Nothing -> assertFailure "expected the returned agent to hold the engine"
        Just engine -> shutdownAsyncEngine engine
    timeout 2000000 (readMVar interrupted) >>= \case
        Just () -> pure ()
        Nothing -> assertFailure "the returned engine does not own the running call"

{- | When a run fails, background calls do not keep running: the engine is
shut down with the agent.
-}
runFailureCancelsBackgroundCalls :: Assertion
runFailureCancelsBackgroundCalls = do
    world <- mkWorld
    interrupted <- newIORef False
    let tool _ _ =
            (threadDelay 10000000 >> pure (TextResponse "should not happen"))
                `onException` writeIORef interrupted True
    let agent =
            (mkAgent world (YieldOnTimeout 20) tool)
                { complete = \_ -> throwIO (userError "llm exploded")
                }
    res <- try $ runUntilBlocked convId agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case res of
        Left (e :: IOException) -> ioeGetErrorString e @?= "llm exploded"
        Right _ -> assertFailure "expected the run to fail"
    readIORef interrupted >>= (@?= True)

-- | A hanging call is given up on and reported as failed.
callTimesOut :: Assertion
callTimesOut = do
    world <- mkWorld
    interrupted <- newIORef False
    let tool _ _ =
            (threadDelay 10000000 >> pure (TextResponse "should not happen"))
                `onException` writeIORef interrupted True
    let agent = (mkAgent world YieldWhenAllDone tool){ctxAsyncCallTimeout = Just 1}
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case s1.turns of
        (UserTurn content _ : _) -> case map snd content.userToolResponses of
            [TextResponse txt] -> assertBool ("timeout reported: " <> show txt) ("timed out after 1s: the limit for every call (asyncCallTimeoutSeconds in the agent file)" `Text.isInfixOf` txt)
            other -> assertFailure $ "unexpected responses: " <> show other
        _ -> assertFailure "expected the call to finish as failed"
    readIORef interrupted >>= (@?= True)

-------------------------------------------------------------------------------
-- Phase 2 (todos/session-mailbox.md): attach / detach, wait
-------------------------------------------------------------------------------

{- | A 'RunAsync' call with @attachSeconds = 0@ detaches at once: the step
yields a 'PartialUserTurn' with the call still 'Running', marked with a
'tcDetachedReason', instead of blocking on it.
-}
attachSecondsDetaches :: Assertion
attachSecondsDetaches = do
    world <- mkWorld
    gate <- newEmptyMVar -- never filled: the call would otherwise block forever
    let agent =
            (mkAgent world YieldWhenAllDone (gatedToolCall gate))
                { ctxToolCallPolicy = \_ _ -> RunAsync (Just 0)
                }
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case partialTurns s1 of
        [partial] -> case partial.pTrackedToolCalls of
            [tc] -> do
                tc.tcState @?= Running
                tc.tcDetachedReason @?= Just "still running after 0s"
            other -> assertFailure $ "expected one tracked call, got " <> show other
        other -> assertFailure $ "expected one partial turn, got " <> show (length other)

{- | An 'Interrupt'-priority envelope pre-empts R3a: an attached ('RunSync')
call is detached even though nothing made it finish, and the interrupt mail
is folded into the same turn.
-}
interruptDetachesAttachedCalls :: Assertion
interruptDetachesAttachedCalls = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar -- never filled: proves the call was detached, not completed
    let agent =
            (mkAgent world YieldWhenAllDone (gatedToolCall gate))
                { ctxToolCallPolicy = \_ _ -> RunSync
                , ctxMailbox = Just mb
                }
    _ <-
        forkIO $ do
            threadDelay 100000
            _ <-
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromUser Nothing
                        , outPriority = Interrupt
                        , outHops = 0
                        , outBody = Control Pause
                        }
            pure ()
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case partialTurns s1 of
        [partial] -> do
            case partial.pTrackedToolCalls of
                [tc] -> do
                    tc.tcState @?= Running
                    tc.tcDetachedReason @?= Just "interrupted"
                other -> assertFailure $ "expected one tracked call, got " <> show other
            assertBool "the interrupt mail was folded into the turn" (not (null partial.pUserMail))
        other -> assertFailure $ "expected one partial turn, got " <> show (length other)

{- | A 'Pause' 'Control' message sent to the mailbox while 'runUntilBlocked'
is genuinely blocked inside R3a's wait (on an attached, forever-running
'RunSync' call) stops the loop at its next iteration -- the same way
'System.Agents.Host.Runner''s run loop reacts to 'Control' mail, but here
through 'Loop.runUntilBlocked' itself, which has no 'SessionRunner' of its
own (this is what the TUI drives its conversations with). The attached
call is left running (unlike 'CancelAllAttached'/'CancelCalls'): its gate
is never filled, so a loop that never applied 'Control' mail at all -- as
'runUntilBlocked' used to, before it gained its own 'applyControlMail'
dispatch -- would hang here until the timeout below fires.
-}
runUntilBlockedStopsOnPauseMidWait :: Assertion
runUntilBlockedStopsOnPauseMidWait = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar -- never filled: proves the loop stopped, not that the call finished
    let agent =
            (mkAgent world YieldWhenAllDone (gatedToolCall gate))
                { ctxToolCallPolicy = \_ _ -> RunSync
                , ctxMailbox = Just mb
                }
    _ <-
        forkIO $ do
            threadDelay 100000
            _ <-
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromUser Nothing
                        , outPriority = Normal
                        , outHops = 0
                        , outBody = Control Pause
                        }
            pure ()
    result <- timeout 5000000 $ runUntilBlocked convId agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case result of
        Nothing -> assertFailure "runUntilBlocked did not return: Control Pause mail sent mid-wait was not observed"
        Just (Left _) -> assertFailure "expected the loop to pause with a session, not complete"
        Just (Right sess1) -> case partialTurns sess1 of
            [partial] -> case partial.pTrackedToolCalls of
                [tc] -> tc.tcState @?= Running
                other -> assertFailure $ "expected one tracked call, got " <> show other
            other -> assertFailure $ "expected one partial turn, got " <> show (length other)

{- | A non-'Interrupt' envelope must never detach an attached call: only
'Interrupt' priority pre-empts R3a.
-}
normalMailDoesNotDetach :: Assertion
normalMailDoesNotDetach = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar
    let agent =
            (mkAgent world YieldWhenAllDone (gatedToolCall gate))
                { ctxToolCallPolicy = \_ _ -> RunSync
                , ctxMailbox = Just mb
                }
    _ <-
        forkIO $ do
            threadDelay 100000
            _ <-
                mb.mbSend
                    Outgoing
                        { outId = Nothing
                        , outStartsRun = False
                        , outFrom = FromUser Nothing
                        , outPriority = Normal
                        , outHops = 0
                        , outBody = UserMessage (UserQuery "hello" [])
                        }
            pure ()
    _ <-
        forkIO $ do
            threadDelay 300000
            putMVar gate ()
    (_, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case s1.turns of
        (UserTurn content _ : _) -> map snd content.userToolResponses @?= [TextResponse "slow-result"]
        other -> assertFailure $ "expected the call to complete normally, got " <> show other

-- | Build a running background call and a context that can watch it, for
-- the @wait@ tests below.
mkWaitFixture :: IO (World, Base.ConversationId, Agent (LlmTurnContent, Session), Session, MVar (), Text)
mkWaitFixture = do
    world <- mkWorld
    gate <- newEmptyMVar
    let agent = (mkAgent world (YieldOnTimeout 0) (gatedToolCall gate))
    (agent', s1) <- stepOk agent (sessionWithCalls [mkCall "call_wait" "slow"])
    providerId <- case partialTurns s1 of
        [partial] -> case partial.pTrackedToolCalls of
            [tc] -> maybe (assertFailure "expected a provider call id" >> fail "unreachable") pure (providerToolCallId tc.tcCall)
            other -> assertFailure ("expected one tracked call, got " <> show other) >> fail "unreachable"
        other -> assertFailure ("expected one partial turn, got " <> show (length other)) >> fail "unreachable"
    pure (world, convId, agent', s1, gate, providerId)

-- | A context built the same way the stepper builds one for tool execution,
-- so @ctxAwaitMail@ is wired exactly as it is at runtime.
waitCtx :: Agent r -> Session -> ToolExecutionContext
waitCtx agent sess = buildContext agent sess convId

waitWakesOnNamedCall :: Assertion
waitWakesOnNamedCall = do
    (_world, _convId, agent, sess, gate, providerId) <- mkWaitFixture
    let ctx = waitCtx agent sess
    resultVar <- newEmptyMVar
    _ <- forkIO $ waitForCallsOrMail ctx (WaitParams providerId 5) >>= putMVar resultVar
    threadDelay 100000
    putMVar gate () -- lets the background call finish
    result <- timeout 3000000 (readMVar resultVar)
    result @?= Just (Right (WaitResult "call" (Just providerId)))

waitWakesOnAnyCall :: Assertion
waitWakesOnAnyCall = do
    (_world, _convId, agent, sess, gate, providerId) <- mkWaitFixture
    let ctx = waitCtx agent sess
    resultVar <- newEmptyMVar
    _ <- forkIO $ waitForCallsOrMail ctx (WaitParams "any-call" 5) >>= putMVar resultVar
    threadDelay 100000
    putMVar gate ()
    result <- timeout 3000000 (readMVar resultVar)
    result @?= Just (Right (WaitResult "call" (Just providerId)))

waitWakesOnMail :: Assertion
waitWakesOnMail = do
    (_world, _convId, agent0, sess, _gate, _providerId) <- mkWaitFixture
    mb <- newInMemoryMailbox
    let agent = agent0{ctxMailbox = Just mb}
    let ctx = waitCtx agent sess
    resultVar <- newEmptyMVar
    _ <- forkIO $ waitForCallsOrMail ctx (WaitParams "mail" 5) >>= putMVar resultVar
    threadDelay 100000
    _ <-
        mb.mbSend
            Outgoing
                { outId = Nothing
                , outStartsRun = False
                , outFrom = FromUser Nothing
                , outPriority = Normal
                , outHops = 0
                , outBody = UserMessage (UserQuery "hi" [])
                }
    result <- timeout 3000000 (readMVar resultVar)
    result @?= Just (Right (WaitResult "mail" Nothing))
    -- Peeked, not consumed: the mail is still unread on the session's cursor.
    unread <- atomically (mbUnread mb sess.mailCursor)
    assertBool "the mail wait peeked is still unread" (not (null unread))

waitTimesOut :: Assertion
waitTimesOut = do
    (_world, _convId, agent, sess, _gate, _providerId) <- mkWaitFixture
    let ctx = waitCtx agent sess
    result <- timeout 3000000 (waitForCallsOrMail ctx (WaitParams "mail" 0))
    result @?= Just (Right (WaitResult "timeout" Nothing))

clampWaitSecondsCapsRequest :: Assertion
clampWaitSecondsCapsRequest = do
    clampWaitSeconds 10000 @?= 300
    clampWaitSeconds (-5) @?= 0
    clampWaitSeconds 30 @?= 30

{- | 'pollRunningCall' copies a child session id from a call's OS entity onto
the tracked call while it is still 'Running', once
'System.Agents.OS.Conversation.ToolCalls.recordChildSession' has written it
(the async engine's 'ctxRecordChildSession' hook does this for a
@prompt_agent_\<slug\>@ call once its child session exists).
-}
pollRunningCallCopiesChildSessionId :: Assertion
pollRunningCallCopiesChildSessionId = do
    world <- mkWorld
    sid <- newSessionId
    tid <- newTurnId
    callId <- newToolCallId
    eid <- createToolCallEntity world sid convId tid Nothing "prompt_agent_helper" Null callId
    childSid <- newSessionId
    recordChildSession world eid childSid
    let agent = mkAgent world YieldWhenAllDone (\_ _ -> pure (TextResponse "unused"))
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hi" [])
    let ctx = buildContext agent sess convId
        tc = (trackedCall Running){tcId = callId, tcEntityId = Just eid}
    tc' <- pollRunningCall ctx tc
    tc'.tcChildSessionId @?= Just childSid
    tc'.tcState @?= Running

-- | An ordinary call's OS entity never has a recorded child session, so
-- 'pollRunningCall' leaves 'tcChildSessionId' absent.
pollRunningCallLeavesChildSessionIdAbsent :: Assertion
pollRunningCallLeavesChildSessionIdAbsent = do
    world <- mkWorld
    sid <- newSessionId
    tid <- newTurnId
    callId <- newToolCallId
    eid <- createToolCallEntity world sid convId tid Nothing "bash_command" Null callId
    let agent = mkAgent world YieldWhenAllDone (\_ _ -> pure (TextResponse "unused"))
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hi" [])
    let ctx = buildContext agent sess convId
        tc = (trackedCall Running){tcId = callId, tcEntityId = Just eid}
    tc' <- pollRunningCall ctx tc
    tc'.tcChildSessionId @?= Nothing

-- | A detached (@running@) placeholder includes @childSessionId@ when the
-- tracked call has one, so the caller can @send-message@ a helper that is
-- still working.
placeholderIncludesChildSessionId :: Assertion
placeholderIncludesChildSessionId = do
    childSid <- newSessionId
    let tc = (trackedCall Running){tcChildSessionId = Just childSid}
        content = PartialUserTurnContent (SystemPrompt "sys") [] Nothing [tc] [] False
    case partialToolMessages content of
        [(_, JsonResponse (Object obj))] ->
            KeyMap.lookup "childSessionId" obj @?= Just (toJSON childSid)
        other -> assertFailure $ "expected one JSON placeholder, got " <> show other

-- | An ordinary detached call's placeholder has no @childSessionId@ key.
placeholderOmitsChildSessionIdByDefault :: Assertion
placeholderOmitsChildSessionIdByDefault = do
    let tc = trackedCall Running
        content = PartialUserTurnContent (SystemPrompt "sys") [] Nothing [tc] [] False
    case partialToolMessages content of
        [(_, JsonResponse (Object obj))] ->
            assertBool "no childSessionId key" (not (KeyMap.member "childSessionId" obj))
        other -> assertFailure $ "expected one JSON placeholder, got " <> show other

processReportsOutput :: Assertion
processReportsOutput = do
    reports <- newIORef []
    let report v = modifyIORef' reports (v :)
    (code, out, err) <-
        runProcessReportingOutput report (proc "sh" ["-c", "cat; echo one; echo two >&2; echo three"]) "input\n"
    code @?= ExitSuccess
    out @?= "input\none\nthree\n"
    err @?= "two\n"
    payloads <- reverse <$> readIORef reports
    assertBool "some progress was reported" (not (null payloads))
    case payloads of
        (Object first : _) -> do
            assertBool "stream is named" (KeyMap.member "stream" first)
            assertBool "line is included" (KeyMap.member "line" first)
        other -> assertFailure $ "unexpected payloads: " <> show other

{- | A background call running a subprocess is cancelled; the process is
terminated before it can write its marker file.
-}
processKilledOnCancel :: Assertion
processKilledOnCancel =
    withSystemTempDirectory "async-cancel" $ \dir -> do
        world <- mkWorld
        let marker = dir </> "finished"
        let tool _ _ = do
                (_, out, _) <- runProcessReportingOutput (\_ -> pure ()) (proc "sh" ["-c", "sleep 1 && touch " <> marker]) ""
                pure $ TextResponse (Text.pack (show out))
        let agent = mkAgent world (YieldOnTimeout 20) tool
        (a1, s1) <- stepOk agent (sessionWithCalls [mkCall "call_proc" "proc"])
        Right cancelled <- cancelToolCallById (buildContext a1 s1 convId) (CancelToolCallParams "call_proc" Nothing)
        ccrCancelled cancelled @?= True
        threadDelay 1500000
        doesFileExist marker >>= assertBool "process should have been terminated" . not

{- | A script that spawns a child is cancelled: the child dies with the
script's process group, so neither marker file is written.
-}
processGroupKilledOnCancel :: Assertion
processGroupKilledOnCancel =
    withSystemTempDirectory "async-cancel-group" $ \dir -> do
        world <- mkWorld
        let parentMarker = dir </> "parent"
            childMarker = dir </> "child"
            script = "sh -c 'sleep 1; touch " <> childMarker <> "' & sleep 1; touch " <> parentMarker
        let tool _ _ = do
                _ <- runProcessReportingOutput (\_ -> pure ()) (proc "sh" ["-c", script]) ""
                pure $ TextResponse "done"
        let agent = mkAgent world (YieldOnTimeout 20) tool
        (a1, s1) <- stepOk agent (sessionWithCalls [mkCall "call_proc" "proc"])
        Right cancelled <- cancelToolCallById (buildContext a1 s1 convId) (CancelToolCallParams "call_proc" Nothing)
        ccrCancelled cancelled @?= True
        threadDelay 1500000
        doesFileExist parentMarker >>= assertBool "script should have been killed" . not
        doesFileExist childMarker >>= assertBool "child process should have been killed" . not

markdownPartialTurn :: Assertion
markdownPartialTurn = do
    let done = (trackedCall Completed){tcCall = mkCall "call_done" "done", tcResult = Just (TextResponse "done-output")}
        running = (trackedCall Running){tcCall = mkCall "call_run" "run"}
        partial = PartialUserTurnContent (SystemPrompt "p") [] Nothing [done, running] [] False
        sess = (sessionWithCalls []){turns = [PartialUserTurn partial Nothing]}
        opts =
            SessionPrintOptions
                { sessionPrintFile = ""
                , showToolCallResults = ShownFull
                , showToolCallArguments = Hidden
                , nTurns = Nothing
                , repeatSystemPrompt = False
                , repeatTools = False
                , orderPreference = Chronological
                , noFunnyStamp = True
                , withArchives = False
                }
        md = formatSessionAsMarkdown opts sess
    assertBool "running call listed" ("`run` (`call_run`): running" `Text.isInfixOf` md)
    assertBool "completed call listed" ("`done` (`call_done`): completed" `Text.isInfixOf` md)
    assertBool "finished result shown" ("done-output" `Text.isInfixOf` md)

{- | The LLM ended its turn while @slow@ runs in the background. A message
posted to the mailbox is delivered at once, the call still running, rather
than when the call ends.
-}
mailEndsIdleWait :: Assertion
mailEndsIdleWait = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], [], []]
    completions <- newIORef []
    let agent =
            (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate))
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1
    (a3, s3) <- stepOk a2 s2
    void $ forkIO $ do
        threadDelay 50000
        void $ mb.mbSend (Outgoing Nothing False (FromUser Nothing) Normal 0 (UserMessage (UserQuery "any news?" [])))
    mStep <- timeout 5000000 (stepOk a3 s3)
    (a4, s4) <- maybe (assertFailure "the message did not end the idle wait" >> fail "unreachable") pure mStep
    case s4.turns of
        (UserTurn content _ : _) -> length content.userMail @?= 1
        _ -> assertFailure "expected a user turn carrying the message"
    occurrencesInUserTurns "any news?" s4 @?= 1
    hasBackgroundCalls s4 @?= True
    putMVar gate ()
    mapM_ shutdownAsyncEngine a4.ctxAsyncEngine

{- | 'Control' mail renders nothing and is acted on by the driver of the loop,
between steps. Arriving during the idle wait, it must not make the step ask
the LLM with an empty turn.
-}
controlMailKeepsIdleWait :: Assertion
controlMailKeepsIdleWait = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], [], []]
    completions <- newIORef []
    let agent =
            (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate))
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1
    (a3, s3) <- stepOk a2 s2
    done <- newEmptyMVar
    void $ forkIO $ stepOk a3 s3 >>= putMVar done
    void $ mb.mbSend (Outgoing Nothing False (FromSystem "test") Normal 0 (Control (CancelCalls [])))
    early <- timeout 300000 (readMVar done)
    assertBool "the wait went on" (not (isJust early))
    putMVar gate ()
    mLate <- timeout 5000000 (readMVar done)
    (a4, s4) <- maybe (assertFailure "the wait did not end with the call" >> fail "unreachable") pure mLate
    occurrencesInUserTurns "slow-result" s4 @?= 1
    mapM_ shutdownAsyncEngine a4.ctxAsyncEngine

{- | Under 'YieldWhenAllDone' the idle wait is for every background call. The
engine posts mail when the first one ends; that mail must not end the wait.
-}
finishedMailKeepsWaitingForAll :: Assertion
finishedMailKeepsWaitingForAll = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    gateA <- newEmptyMVar
    gateB <- newEmptyMVar
    script <- newIORef [[mkCall "call_a" "a", mkCall "call_b" "b"], [], []]
    completions <- newIORef []
    let tool _ call = case callName call of
            "a" -> readMVar gateA >> pure (TextResponse "a-result")
            _ -> readMVar gateB >> pure (TextResponse "b-result")
        agent =
            (mkAgent world (YieldOnTimeout 20) tool)
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1
    (a3, s3) <- stepOk a2 s2
    done <- newEmptyMVar
    void $ forkIO $ stepOk a3{ctxAsyncYieldStrategy = YieldWhenAllDone} s3 >>= putMVar done
    putMVar gateA ()
    _ <- timeout 5000000 $ atomically $ awaitMail mb s3.mailCursor (const True)
    early <- timeout 300000 (readMVar done)
    assertBool "the wait went on after the first call ended" (not (isJust early))
    putMVar gateB ()
    mLate <- timeout 5000000 (readMVar done)
    (a4, s4) <- maybe (assertFailure "the wait did not end with the last call" >> fail "unreachable") pure mLate
    occurrencesInUserTurns "a-result" s4 @?= 1
    occurrencesInUserTurns "b-result" s4 @?= 1
    mapM_ shutdownAsyncEngine a4.ctxAsyncEngine

-------------------------------------------------------------------------------
-- Notify progress level (todos/session-mailbox.md, D9)
-------------------------------------------------------------------------------

{- | A tool whose @slow@ call reports the given payloads once 'say' is
filled, then blocks until 'gate' is.
-}
reportingToolCall :: MVar () -> MVar () -> [Value] -> ToolExecutionContext -> LlmToolCall -> IO UserToolResponse
reportingToolCall say gate payloads ctx call =
    case callName call of
        "slow" -> do
            readMVar say
            forM_ payloads $ \payload -> mapM_ ($ payload) (Ctx.ctxProgressCallback ctx)
            readMVar gate
            pure (TextResponse "slow-result")
        name -> pure $ TextResponse (name <> "-result")

-- | A session with a mailbox whose @slow@ call was started and still runs.
startReportingCall :: [Value] -> IO (Mailbox, MVar (), MVar (), Agent (LlmTurnContent, Session), Session)
startReportingCall payloads = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    say <- newEmptyMVar
    gate <- newEmptyMVar
    let agent = (mkAgent world (YieldOnTimeout 20) (reportingToolCall say gate payloads)){ctxMailbox = Just mb}
    (a1, s1) <- stepOk agent (sessionWithCalls [mkCall "call_slow" "slow"])
    case s1.turns of
        (PartialUserTurn partial _ : _) -> map tcState partial.pTrackedToolCalls @?= [Running]
        _ -> assertFailure "expected a partial user turn"
    pure (mb, say, gate, a1, s1)

noticePostsMail :: Assertion
noticePostsMail = do
    (mb, say, gate, a1, _) <- startReportingCall [notifyProgress "tests are red"]
    putMVar say ()
    mEnvelopes <- timeout 5000000 $ atomically $ awaitMail mb 0 (const True)
    case mEnvelopes of
        Just [e] -> do
            e.envPriority @?= Normal
            case (e.envFrom, e.envBody) of
                (FromToolCall from, ToolCallNotice tcid providerId toolName payload) -> do
                    from @?= tcid
                    providerId @?= Just "call_slow"
                    toolName @?= "slow"
                    payload @?= notifyProgress "tests are red"
                other -> assertFailure $ "expected a ToolCallNotice from the call, got " <> show other
        other -> assertFailure $ "expected exactly one envelope, got " <> show other
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

plainProgressPostsNoMail :: Assertion
plainProgressPostsNoMail = do
    (mb, say, gate, a1, _) <- startReportingCall [String "halfway", object ["level" .= ("info" :: Text), "message" .= ("fyi" :: Text)]]
    putMVar say ()
    putMVar gate ()
    -- The only mail is the one announcing the end of the call.
    mEnvelopes <- timeout 5000000 $ atomically $ awaitMail mb 0 (const True)
    case mEnvelopes of
        Just [e] -> case e.envBody of
            ToolCallFinished{} -> pure ()
            other -> assertFailure $ "expected only ToolCallFinished, got " <> show other
        other -> assertFailure $ "expected exactly one envelope, got " <> show other
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

noticesAreCapped :: Assertion
noticesAreCapped = do
    let payloads = [notifyProgress (Text.pack (show n)) | n <- [1 .. maxNoticesPerCall + 5]]
    (mb, say, gate, a1, s1) <- startReportingCall payloads
    putMVar say ()
    putMVar gate ()
    _ <- timeout 5000000 $ atomically $ awaitMail mb 0 isFinished
    unread <- atomically (mbUnread mb 0)
    length [() | ToolCallNotice{} <- map (.envBody) unread] @?= maxNoticesPerCall
    -- What was not posted is still in the progress of the call.
    Right status <- getToolCallStatus (buildContext a1 s1 convId) (GetToolCallStatusParams "call_slow" True False 0)
    assertBool "every payload is recorded as progress" (length (tcsrProgress status) > maxNoticesPerCall)
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine
  where
    isFinished :: Envelope -> Bool
    isFinished e = case e.envBody of
        ToolCallFinished{} -> True
        _ -> False

{- | The LLM ended its turn while @slow@ runs in the background. The session
is idle, the notice wakes it, and the model is asked with the notice while
the call still runs.
-}
noticeReachesModel :: Assertion
noticeReachesModel = do
    world <- mkWorld
    mb <- newInMemoryMailbox
    say <- newEmptyMVar
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], [], []]
    completions <- newIORef []
    let agent =
            (mkAgent world (YieldOnTimeout 20) (reportingToolCall say gate [notifyProgress "tests are red"]))
                { complete = scriptedComplete script completions
                , ctxMailbox = Just mb
                }
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1
    (a3, s3) <- stepOk a2 s2
    void $ forkIO $ threadDelay 50000 >> putMVar say ()
    mStep <- timeout 5000000 (stepOk a3 s3)
    (a4, s4) <- maybe (assertFailure "the notice did not wake the idle session" >> fail "unreachable") pure mStep
    case s4.turns of
        (UserTurn content _ : _) -> do
            case content.userQuery of
                Just q -> do
                    assertBool "names the call by the id the model knows" ("tool call call_slow (slow) notifies:" `Text.isInfixOf` q.queryText)
                    assertBool "carries the message" ("tests are red" `Text.isInfixOf` q.queryText)
                Nothing -> assertFailure "expected the notice as a user query"
            length [() | ToolCallNotice{} <- map (.envBody) content.userMail] @?= 1
        _ -> assertFailure "expected a user turn carrying the notice"
    hasBackgroundCalls s4 @?= True
    (a5, _) <- stepOk a4 s4
    completion <- lastCompletion completions
    case completion.completeQuery of
        Just q -> assertBool "the model is asked with the notice" ("tests are red" `Text.isInfixOf` q.queryText)
        Nothing -> assertFailure "expected the notice in the completion"
    putMVar gate ()
    mapM_ shutdownAsyncEngine a5.ctxAsyncEngine

noticeWakesWait :: Assertion
noticeWakesWait = do
    (_, say, gate, a1, s1) <- startReportingCall [notifyProgress "look"]
    let ctx = buildContext a1 s1 convId
    resultVar <- newEmptyMVar
    _ <- forkIO $ waitForCallsOrMail ctx (WaitParams "mail" 5) >>= putMVar resultVar
    threadDelay 50000
    putMVar say ()
    result <- timeout 3000000 (readMVar resultVar)
    result @?= Just (Right (WaitResult "mail" Nothing))
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

stderrNotifyLine :: Assertion
stderrNotifyLine = do
    reports <- newIORef []
    let report v = modifyIORef' reports (v :)
    (code, out, err) <-
        runProcessReportingOutput
            report
            (proc "sh" ["-c", "echo result; echo '::notify:: tests are red' >&2; echo '::notify:: on stdout'; echo plain >&2"])
            ""
    code @?= ExitSuccess
    out @?= "result\n::notify:: on stdout\n"
    err @?= "::notify:: tests are red\nplain\n"
    payloads <- readIORef reports
    [notifyProgressText p | p <- payloads, isNotifyProgress p] @?= ["tests are red"]
    case filter isNotifyProgress payloads of
        [Object obj] -> KeyMap.lookup "stream" obj @?= Just (String "stderr")
        other -> assertFailure $ "expected one notify payload, got " <> show other

-------------------------------------------------------------------------------
-- send-to-tool-call (todos/session-mailbox.md, §3)
-------------------------------------------------------------------------------

{- | A tool whose @prompt_agent_helper@ call records the given child session,
the way a sub-agent call does once its child exists, then blocks on the gate.
-}
subAgentLikeToolCall :: SessionId -> MVar () -> ToolExecutionContext -> LlmToolCall -> IO UserToolResponse
subAgentLikeToolCall childSid gate ctx call =
    case callName call of
        "prompt_agent_helper" -> do
            mapM_ ($ childSid) (Ctx.ctxRecordChildSession ctx)
            readMVar gate
            pure (TextResponse "helper-result")
        "slow" -> readMVar gate >> pure (TextResponse "slow-result")
        name -> pure $ TextResponse (name <> "-result")

{- | A session with two running calls, a sub-agent-like one whose child
session has a mailbox on the router, and an ordinary one. The child is
registered under the given parent.
-}
sendToToolCallFixture :: (SessionId -> Maybe SessionId) -> IO (Mailbox, SessionId, MVar (), Agent (LlmTurnContent, Session), ToolExecutionContext)
sendToToolCallFixture childParent = do
    world <- mkWorld
    router <- newMailRouter
    gate <- newEmptyMVar
    childMb <- newInMemoryMailbox
    ownMb <- newInMemoryMailbox
    let childSid = SessionId (UUID.fromWords 0 0 0 7)
        s0 = sessionWithCalls [mkCall "call_helper" "prompt_agent_helper", mkCall "call_slow" "slow"]
        info parent = MailboxInfo (Just "helper") parent "running" MailScopeSubtree MailScopeChildren Nothing
    _ <- router.mrRegister s0.sessionId (MailboxInfo (Just "caller") Nothing "running" MailScopeSubtree MailScopeChildren Nothing) ownMb
    _ <- router.mrRegister childSid (info (childParent s0.sessionId)) childMb
    let agent = (mkAgent world (YieldOnTimeout 20) (subAgentLikeToolCall childSid gate)){ctxMailRouter = Just router}
    (a1, s1) <- stepOk agent s0
    pure (childMb, childSid, gate, a1, buildContext a1 s1 convId)

sendToToolCallReachesChild :: Assertion
sendToToolCallReachesChild = do
    (childMb, childSid, gate, a1, ctx) <- sendToToolCallFixture Just
    Right sent <- sendToToolCall ctx (SendToToolCallParams "call_helper" "look at the staging logs too" True False)
    strToolCallId sent @?= "call_helper"
    strChildSessionId sent @?= (case childSid of SessionId uuid -> UUID.toText uuid)
    smrRecipientStatus (strSent sent) @?= "running"
    unread <- atomically (mbUnread childMb 0)
    case unread of
        [e] -> do
            e.envFrom @?= FromSession (SessionId nil) (Just "caller")
            e.envBody @?= AgentMessage "look at the staging logs too" Nothing True
        other -> assertFailure $ "expected one envelope in the child's mailbox, got " <> show other
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

sendToToolCallNeedsChild :: Assertion
sendToToolCallNeedsChild = do
    (childMb, _, gate, a1, ctx) <- sendToToolCallFixture Just
    result <- sendToToolCall ctx (SendToToolCallParams "call_slow" "hello" False False)
    result @?= Left (SystemInfoError "tool call call_slow (slow) has no child session: only a running sub-agent call can receive a message")
    unread <- atomically (mbUnread childMb 0)
    length unread @?= 0
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

sendToToolCallNeedsRunningCall :: Assertion
sendToToolCallNeedsRunningCall = do
    (childMb, _, gate, a1, ctx) <- sendToToolCallFixture Just
    putMVar gate ()
    Right status <- getToolCallStatus ctx (waitForCompletionParams "call_helper")
    tcsrIsFinal status @?= True
    result <- sendToToolCall ctx (SendToToolCallParams "call_helper" "too late" False False)
    result @?= Left (SystemInfoError "tool call is already completed: nothing is running to receive a message")
    unread <- atomically (mbUnread childMb 0)
    length unread @?= 0
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

sendToToolCallUnknownCall :: Assertion
sendToToolCallUnknownCall = do
    (_, _, gate, a1, ctx) <- sendToToolCallFixture Just
    result <- sendToToolCall ctx (SendToToolCallParams "call_nope" "hello" False False)
    result @?= Left (SystemInfoError "tool call not found")
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

-- | The child is not registered as a descendant of the caller: the default
-- @subtree@ mail scope refuses it, exactly as @send-message@ would.
sendToToolCallKeepsScope :: Assertion
sendToToolCallKeepsScope = do
    (childMb, _, gate, a1, ctx) <- sendToToolCallFixture (const Nothing)
    result <- sendToToolCall ctx (SendToToolCallParams "call_helper" "hello" False False)
    result @?= Left (SystemInfoError "not permitted to send to this session")
    unread <- atomically (mbUnread childMb 0)
    length unread @?= 0
    putMVar gate ()
    mapM_ shutdownAsyncEngine a1.ctxAsyncEngine

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

{- | A session whose LLM ended its turn while a gated @slow@ call runs in the
background (strategy 'YieldOnTimeout', so the step yields while it runs).
-}
sessionWithBackgroundCall :: IO (World, MVar (), Agent (LlmTurnContent, Session), Session)
sessionWithBackgroundCall = do
    world <- mkWorld
    gate <- newEmptyMVar
    script <- newIORef [[mkCall "call_slow" "slow"], []]
    completions <- newIORef []
    let agent = (mkAgent world (YieldOnTimeout 20) (gatedToolCall gate)){complete = scriptedComplete script completions}
    (a1, s1) <- stepOk agent initialSession
    (a2, s2) <- stepOk a1 s1 -- starts the call; partial turn
    (a3, s3) <- stepOk a2 s2 -- LLM sees the placeholder, ends its turn
    case s3.turns of
        (LlmTurn _ _ : PartialUserTurn _ _ : _) -> pure ()
        _ -> assertFailure "expected an LLM turn over a partial turn"
    pure (world, gate, a3, s3)

-- | Like the TUI: ask for user input whenever the stepper would wait.
askInputWhenIdle :: Session -> IO (Action (LlmTurnContent, Session))
askInputWhenIdle sess =
    naiveTilNoToolCallStep sess >>= \case
        AskUserPrompt (MissingUserPrompt False []) -> pure $ AskUserPrompt (MissingUserPrompt True [])
        other -> pure other

activity :: UTCTime -> ToolCallPhase -> ToolCallActivity
activity t phase =
    ToolCallActivity
        { tcaSessionId = SessionId nil
        , tcaConversationId = convId
        , tcaToolCallId = ToolCallId nil
        , tcaProviderCallId = Just "call_x"
        , tcaToolName = "x"
        , tcaPhase = phase
        , tcaAt = t
        }

trackedCall :: ToolCallState -> TrackedToolCall
trackedCall st =
    TrackedToolCall
        { tcId = ToolCallId nil
        , tcCall = mkCall "call_x" "x"
        , tcState = st
        , tcResult = Nothing
        , tcContinuation = Nothing
        , tcPolicy = AppliedPolicy (RunAsync Nothing) Nothing
        , tcEntityId = Nothing
        , tcDeliveredLate = False
        , tcAttachDeadline = Nothing
        , tcDetachedReason = Nothing
        , tcChildSessionId = Nothing
        , tcScriptCalls = Nothing
        }

partialTurns :: Session -> [PartialUserTurnContent]
partialTurns sess = [p | PartialUserTurn p _ <- sess.turns]

convId :: Base.ConversationId
convId = Base.ConversationId nil

mkWorld :: IO World
mkWorld = atomically $ newWorld >>= registerToolCallComponents

-- | Run one async step and expect a session back.
stepOk :: Agent r -> Session -> IO (Agent r, Session)
stepOk agent sess = do
    (agent', res) <- runStepMAsync convId agent sess
    case res of
        Right sess' -> pure (agent', sess')
        Left _ -> assertFailure "expected the session to continue" >> pure (agent', sess)

isJustEngine :: Agent r -> Bool
isJustEngine a = case a.ctxAsyncEngine of
    Just _ -> True
    Nothing -> False

-- | An OpenAI-style tool call with a provider id.
mkCall :: Text -> Text -> LlmToolCall
mkCall providerId name =
    LlmToolCall $
        object
            [ "id" .= providerId
            , "type" .= ("function" :: Text)
            , "function" .= object ["name" .= name, "arguments" .= ("{}" :: Text)]
            ]

callName :: LlmToolCall -> Text
callName (LlmToolCall (Object obj)) =
    case KeyMap.lookup "function" obj of
        Just (Object func) | Just (String n) <- KeyMap.lookup "name" func -> n
        _ -> "unknown"
callName _ = "unknown"

-- | Tool implementation where @slow@ blocks until the gate is filled.
gatedToolCall :: MVar () -> a -> LlmToolCall -> IO UserToolResponse
gatedToolCall gate _ call =
    case callName call of
        "slow" -> readMVar gate >> pure (TextResponse "slow-result")
        name -> pure $ TextResponse (name <> "-result")

-- | LLM stub returning scripted tool calls and recording each completion.
scriptedComplete :: IORef [[LlmToolCall]] -> IORef [LlmCompletion] -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
scriptedComplete script completions completion = do
    modifyIORef' completions (completion :)
    calls <- atomicModifyIORef' script $ \case
        (c : rest) -> (rest, c)
        [] -> ([], [])
    pure (LlmResponse (Just "ok") Nothing Null Nothing, calls)

lastCompletion :: IORef [LlmCompletion] -> IO LlmCompletion
lastCompletion ref =
    readIORef ref >>= \case
        (c : _) -> pure c
        [] -> assertFailure "expected a completion" >> fail "unreachable"

{- | Every assistant message with tool calls must be followed by exactly one
tool message per call, as OpenAI-compatible APIs require.
-}
assertToolMessagesPaired :: LlmCompletion -> Assertion
assertToolMessagesPaired completion =
    go (reverse completion.completeConversationHistory)
  where
    go (LlmTurn llm _ : next : rest) = do
        ids llm.llmToolCalls @?= responseIds next
        go (next : rest)
    go [LlmTurn llm _] = ids llm.llmToolCalls @?= ids (map fst completion.completeToolResponses)
    go (_ : rest) = go rest
    go [] = pure ()

    ids = mapMaybe providerToolCallId
    responseIds (UserTurn content _) = ids (map fst content.userToolResponses)
    responseIds (PartialUserTurn content _) = ids (map fst (partialToolMessages content))
    responseIds (LlmTurn _ _) = []

statusParams :: Text -> GetToolCallStatusParams
statusParams tid = GetToolCallStatusParams tid True False 0

initialSession :: Session
initialSession =
    (sessionWithCalls [])
        { turns =
            [ UserTurn (UserTurnContent (SystemPrompt "test") [] (Just (UserQuery "go" [])) [] []) Nothing
            ]
        }

llmTurnWith :: [LlmToolCall] -> Turn
llmTurnWith calls = LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Null Nothing) calls) Nothing

sessionWithCalls :: [LlmToolCall] -> Session
sessionWithCalls calls =
    Session
        { turns = [llmTurnWith calls]
        , sessionId = SessionId nil
        , forkedFromSessionId = Nothing
        , continuedFrom = Nothing
        , turnId = TurnId nil
        , sessionVersion = Just 2
        , sessionExecutionMode = Just Asynchronous
        , mailCursor = 0
        }

dummyPortal :: ToolPortal
dummyPortal _ _ = pure $ ToolResult (object []) 0 "dummy"

mkAgent ::
    World ->
    AsyncYieldStrategy ->
    (ToolExecutionContext -> LlmToolCall -> IO UserToolResponse) ->
    Agent (LlmTurnContent, Session)
mkAgent world strategy tool =
    Agent
        { step = naiveTilNoToolCallStep
        , sysPrompt = pure $ SystemPrompt "test"
        , sysTools = pure []
        , usrQuery = pure Nothing
        , toolCall = tool
        , toolPortal = dummyPortal
        , complete = \_ -> pure (LlmResponse Nothing Nothing Null Nothing, [])
        , contextConfig = defaultContextConfig
        , ctxWorld = Just world
        , ctxEmit = Nothing
        , ctxCallStack = []
        , ctxParentConversation = Nothing
        , ctxExecutionMode = Asynchronous
        , ctxAsyncYieldStrategy = strategy
        , ctxMaxConcurrency = Nothing
        , ctxAsyncCallTimeout = Nothing
        , ctxToolCache = Nothing
        , ctxToolCallPolicy = \_ _ -> RunAsync Nothing
        , ctxToolExecutor = Nothing
        , ctxContinuationStore = Nothing
        , ctxDeploymentRunner = Nothing
        , ctxSessionBackend = Nothing
        , ctxAsyncEngine = Nothing
        , ctxAsyncTracer = silent
        , ctxParams = mempty
        , ctxInheritedBindings = []
        , ctxRemovedTools = mempty
        , ctxHeldKeys = mempty
        , ctxMailbox = Nothing
        , ctxMailRouter = Nothing
        , ctxSpawnSession = Nothing
        , ctxRunSubagent = Nothing
        , ctxSessionSandbox = Nothing
        , ctxContinueAs = Nothing
        , ctxInterruptCompletions = False
        , ctxMailInToolResult = False
        , ctxRefuseCall = Nothing
        , ctxClientCalls = Left "no client"
        , ctxAfterFailure = False
        , ctxToolBudget = Nothing
        }
