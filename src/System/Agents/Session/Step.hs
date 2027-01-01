{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- TODO: propose some non-naive combinators
module System.Agents.Session.Step where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (STM, TVar, atomically, orElse, registerDelay, readTVar, retry)
import Control.Exception (SomeAsyncException, fromException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time
import qualified Data.UUID as UUID
import qualified System.Timeout

import Data.Void (Void)

import System.Agents.Base (ConversationId)
import System.Agents.Budget.Run (BudgetRefused)
import qualified System.Agents.OS.Conversation as OSConv
import qualified System.Agents.OS.Conversation.ToolCalls as TCT
import System.Agents.OS.Core.Types (EntityId)
import System.Agents.OS.Core.World (World, getComponent, newWorld)
import System.Agents.Session.Async (ContinuationStore (..), mkToolContinuationSnapshot, storeContinuation)
import System.Agents.Session.Async.Engine (
    mkAsyncEngine,
    startAsyncBatch,
 )
import qualified System.Agents.Session.Async.Engine as Engine
import System.Agents.Session.Base
import System.Agents.Session.ClientCalls (answerScriptCall, closeScript, markPending, putInBackground, scriptAsks, storedScript, syncScript)
import System.Agents.Session.Compat (parseToolCallFromLlmToolCall)
import System.Agents.Session.GivenAddresses (givenAddressRefusal)
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), presentedImageForModel, presentedModelText)
import qualified System.Agents.Tools.Bindings as Bindings
import System.Agents.Tools.Cache (CachedResult (..), ToolCache (..))
import qualified System.Agents.Tools.Cache as Cache
import System.Agents.Tools.Context (ToolExecutionContext, ToolCall (..), mkToolExecutionContext)
import qualified System.Agents.Tools.Context as Ctx

{- | Runs a single step of agent for a given session (synchronous mode).
Agent may be modified, may decide to return a session, or decide to stop.
-}
runStepM :: forall r. ConversationId -> Agent r -> Session -> IO (Agent r, Either r Session)
runStepM convId agent sess =
    case agent.ctxExecutionMode of
        Asynchronous -> runStepMAsync convId agent sess
        Synchronous -> runStepMSync convId agent sess

{- | Synchronous step execution - all tools execute immediately.

This is the traditional execution mode where all tool calls in a turn
are executed immediately and the session continues without pausing.

When the agent has an OS 'World', every tool call is promoted to an ECS
entity and its lifecycle state is updated as it starts and completes.

If the session holds background calls from an earlier asynchronous step,
their results are delivered with the next user turn (see
'collectLateResults').
-}
runStepMSync :: forall r. ConversationId -> Agent r -> Session -> IO (Agent r, Either r Session)
runStepMSync convId agent sess =
    go agent sess
  where
    addTurn :: Session -> Turn -> IO Session
    addTurn sess0 turn = do
        tId <- newTurnId
        pure $ sess0{turns = turn : sess0.turns, turnId = tId}

    go :: Agent r -> Session -> IO (Agent r, Either r Session)
    go agent0 sess0 = do
        agent0' <- prepareAgentWorld agent0
        next <- agent0'.step sess0
        case next of
            Stop r -> pure (agent0', Left r)
            Evolve agent1 -> pure (agent1{ctxWorld = agent0'.ctxWorld}, Right sess0)
            AskUserPrompt missing -> do
                sPrompt <- agent0'.sysPrompt
                sTools <- agent0'.sysTools
                -- Construct ToolExecutionContext for each tool call
                let ctx = buildContext agent0' sess0 convId
                (uQuery0, blockForLate) <- askUserQuery ctx agent0' missing sess0
                (sessLate0, lateBefore) <- collectLateResultsBefore ctx agent0'.ctxMailbox agent0'.ctxAsyncYieldStrategy blockForLate missing.missingToolCalls sess0
                let shouldBlockForMail = blockForLate && null lateBefore && null missing.missingToolCalls
                (sessMail0, mailBefore) <- receiveMailForTurn agent0' shouldBlockForMail sessLate0
                -- Execute tool calls with optional OS entity tracking
                tracked <- traverse (mkReadyTrackedCall ctx agent0') missing.missingToolCalls
                trackedWithEntities <- refuseCalls ctx agent0' sess0 =<< ensureTrackedCallEntities ctx tracked
                resultsWithTracked <- traverse (executeTrackedCallWithEntity agent0' ctx) trackedWithEntities
                let toolResponses0 = map fst resultsWithTracked
                (sessMail1, mailAfter) <- if null trackedWithEntities then pure (sessMail0, []) else receiveMailAfterCalls agent0' sessMail0
                let mailEnvelopes = mailBefore ++ mailAfter
                    mMailBlock = mailQuery mailEnvelopes
                -- Late results are collected once this round's calls ran, so a
                -- result the model just read with get-tool-call-status is
                -- known to be read (see 'collectLateResultsBefore').
                (sessMail, lateAfter) <- collectLateResults ctx agent0'.ctxAsyncYieldStrategy False sessMail1
                let uQueryBase = mergeUserQueries uQuery0 (lateResultsQuery (lateBefore ++ lateAfter))
                -- Design §5 "What the LLM sees" (@todos/os-as-standalone-
                -- server.md@): a provider that rejects a user message right
                -- after tool results opts in with 'ctxMailInToolResult'; R1
                -- then appends the folded mail to the last tool result of
                -- this round instead of a separate user message. Only
                -- applies when this round actually had (attached, sync)
                -- tool calls -- a plain user turn is unaffected.
                let (uQuery, toolResponses) = case (agent0'.ctxMailInToolResult && not (null toolResponses0), mMailBlock) of
                        (True, Just mailBlock) -> (uQueryBase, appendMailToLastToolResult mailBlock toolResponses0)
                        _ -> (mergeUserQueries uQueryBase mMailBlock, toolResponses0)
                let uToolResponses = zip missing.missingToolCalls toolResponses
                -- Calculate byte usage for this user turn
                let byteUsage = calculateUserTurnByteUsage sPrompt sTools uQuery toolResponses
                sess1 <- addTurn sessMail (UserTurn (UserTurnContent{userPrompt = sPrompt, userTools = sTools, userQuery = uQuery, userToolResponses = uToolResponses, userMail = mailEnvelopes}) (Just byteUsage))
                pure (agent0', Right sess1)
            AskLlmCompletion completion -> do
                outcome <- askForCompletionOrInterrupt agent0' sess0 completion
                case outcome of
                    Left (llmRsp, llmTool) -> do
                        -- Calculate byte usage for this LLM turn, including token usage
                        let byteUsage = calculateLlmTurnByteUsage llmRsp llmTool
                        sess1 <- addTurn sess0 (LlmTurn (LlmTurnContent llmRsp llmTool) (Just byteUsage))
                        pure (agent0', Right sess1)
                    Right envelopes ->
                        -- R4: the completion was cancelled by an 'Interrupt'
                        -- envelope; amend the head turn and ask again.
                        go agent0' (amendHeadTurnWithMail envelopes sess0)

-------------------------------------------------------------------------------
-- Asynchronous Step Execution
-------------------------------------------------------------------------------

{- | Asynchronous step execution - supports partial tool execution.

In async mode:
1. Tool calls are tracked individually through their lifecycle state.
2. The configured 'ToolCallPolicy' classifies each call as sync, async,
   isolated, or deferred.
3. 'RunAsync' calls are handed to the concurrent async engine first, then
   'RunSync' and 'RunIsolated' calls run inline while the async calls
   progress in the background.
4. Depending on the 'AsyncYieldStrategy', the step may yield a
   'PartialUserTurn' before all async calls finish. When the LLM is asked
   for a completion from such a turn, still-running calls get a placeholder
   tool message (see 'partialToolMessages').
5. 'Defer' calls are moved to the 'Deferred' state and a continuation token
   is generated.
6. If all calls reach a final state, the turn is finalized; otherwise a
   'PartialUserTurn' is yielded.
7. Results of calls that finish after the LLM saw their placeholder are
   delivered with the next user turn (see 'collectLateResults').

Before each step, the head partial turn (if any) is refreshed from the OS
world so calls that finished in the background, or whose entity no longer
exists, are resolved.

When the agent has an OS 'World', every tracked call is promoted to an ECS
entity and its lifecycle state is kept in sync. A single async engine is
installed on the agent and returned so later steps share it.
-}
runStepMAsync :: forall r. ConversationId -> Agent r -> Session -> IO (Agent r, Either r Session)
runStepMAsync convId agent sess =
    go agent sess
  where
    addTurn :: Session -> Turn -> IO Session
    addTurn sess0 turn = do
        tId <- newTurnId
        pure $ sess0{turns = turn : sess0.turns, turnId = tId}

    go :: Agent r -> Session -> IO (Agent r, Either r Session)
    go agent0 sess0 = do
        agent0' <- prepareAsyncEngine =<< prepareAgentWorld agent0
        sessL <- relaunchLostCalls (buildContext agent0' sess0 convId) agent0' sess0
        sessR <- refreshHeadPartialTurn (buildContext agent0' sessL convId) sessL
        next <- notWithoutScripts agent0' sessR =<< agent0'.step sessR
        case next of
            Stop r -> pure (agent0', Left r)
            Evolve agent1 ->
                pure
                    ( agent1
                        { ctxWorld = agent0'.ctxWorld
                        , ctxAsyncEngine = agent1.ctxAsyncEngine <|> agent0'.ctxAsyncEngine
                        }
                    , Right sessR
                    )
            AskUserPrompt missing -> do
                -- Check if there's a partial turn to continue
                case getPartialTurn sessR of
                    Just partial -> do
                        -- Continue execution of partial turn
                        continuePartialTurn convId agent0' sessR partial
                    Nothing -> do
                        -- Start new async execution
                        sPrompt <- agent0'.sysPrompt
                        sTools <- agent0'.sysTools
                        (uQuery, blockForLate) <- askUserQuery (buildContext agent0' sessR convId) agent0' missing sessR
                        startNewAsyncTurn convId agent0' sessR sPrompt sTools uQuery blockForLate missing.missingToolCalls
            AskLlmCompletion completion -> do
                outcome <- askForCompletionOrInterrupt agent0' sessR completion
                case outcome of
                    Left (llmRsp, llmTool) -> do
                        let byteUsage = calculateLlmTurnByteUsage llmRsp llmTool
                        sess1 <- addTurn sessR (LlmTurn (LlmTurnContent llmRsp llmTool) (Just byteUsage))
                        pure (agent0', Right sess1)
                    Right envelopes ->
                        -- R4: the completion was cancelled by an 'Interrupt'
                        -- envelope; amend the head turn and ask again.
                        go agent0' (amendHeadTurnWithMail envelopes sessR)

{- | Before the LLM is shown placeholders for the calls of the head turn that
still run, those are put in the background, so that a script among them can
ask the client nothing any more: the conversation does not wait for it. A
script that did ask meanwhile is waited for instead.
-}
notWithoutScripts :: Agent r -> Session -> Action r -> IO (Action r)
notWithoutScripts agent sess next = case (next, getPartialTurn sess, agent.ctxWorld) of
    (AskLlmCompletion _, Just partial, Just world) -> do
        gone <- forM [eid | tc <- partial.pTrackedToolCalls, tc.tcState == Running, Just eid <- [tc.tcEntityId]] $ \eid ->
            atomically (putInBackground world True eid)
        pure $ if and gone then next else AskUserPrompt (MissingUserPrompt False [])
    _ -> pure next

{- | Get the most recent partial turn from a session, if any.

Looks at the most recent turn and returns it if it's a PartialUserTurn.
-}
getPartialTurn :: Session -> Maybe PartialUserTurnContent
getPartialTurn session =
    case session.turns of
        (PartialUserTurn content _ : _) -> Just content
        _ -> Nothing

{- | Start a new async user turn.

Delivers the results of background calls from earlier turns, wraps all
pending tool calls as 'Ready' tracked calls, classifies them according to
the agent's policy, executes them, and yields any deferred or still-running
calls.
-}
startNewAsyncTurn ::
    forall r.
    ConversationId ->
    Agent r ->
    Session ->
    SystemPrompt ->
    [SystemTool] ->
    Maybe UserQuery ->
    Bool ->
    [LlmToolCall] ->
    IO (Agent r, Either r Session)
startNewAsyncTurn convId agent sess sPrompt sTools uQuery blockForLate calls = do
    let ctx = buildContext agent sess convId
    (sessLate, late) <- collectLateResultsBefore ctx agent.ctxMailbox agent.ctxAsyncYieldStrategy blockForLate calls sess
    let shouldBlockForMail = blockForLate && null late && null calls
    (sessMail, mailEnvelopes) <- receiveMailForTurn agent shouldBlockForMail sessLate
    tracked <- traverse (mkReadyTrackedCall ctx agent) calls
    trackedWithEntities <- refuseCalls ctx agent sess =<< ensureTrackedCallEntities ctx tracked
    -- Design §5 "What the LLM sees" (@todos/os-as-standalone-server.md@):
    -- mail is deliberately *not* merged into 'uQuery' here. Whether it
    -- ends up as a separate user-visible block or folded into the last
    -- tool result of this round is decided once, in 'executeTrackedCalls',
    -- at the point the round actually finalizes into a full 'UserTurn'
    -- (a still-partial round has no "last tool result" yet to fold into).
    let uQueryBase = mergeUserQueries uQuery (lateResultsQuery late)
    executeTrackedCalls ctx agent sessMail False sPrompt sTools uQueryBase mailEnvelopes trackedWithEntities

{- | Continue execution of a partial turn.

Takes the existing tracked calls, polls any calls that were previously
started by the async engine, re-runs the scheduler for remaining 'Ready'
calls, waits on in-flight calls according to the yield strategy, and
replaces the head partial turn with the result.
-}
continuePartialTurn ::
    forall r.
    ConversationId ->
    Agent r ->
    Session ->
    PartialUserTurnContent ->
    IO (Agent r, Either r Session)
continuePartialTurn convId agent sess partial = do
    let ctx = buildContext agent sess convId
    -- Poll running calls from a previous step so completed results are
    -- copied back into the tracked calls before re-scheduling.
    polled <- mapM (pollRunningCall ctx) partial.pTrackedToolCalls
    -- Mail already folded into this partial turn (see 'pUserMail') carries
    -- forward unchanged; a fresh receive happens once a new turn starts.
    executeTrackedCalls ctx agent sess True partial.pUserPrompt partial.pUserTools partial.pUserQuery partial.pUserMail polled

{- | Execute the scheduler over a list of tracked calls.

* 'Ready' calls classified as 'RunAsync' are started in the async engine
  first so they overlap with the inline calls.
* 'Ready' calls classified as 'RunSync' (or 'RunIsolated') are executed
  immediately, with an optional cache lookup first. Async calls that cannot
  be tracked (no OS world or no entity) also run inline.
* 'Ready' calls classified as 'Defer' are moved to the 'Deferred' state and
  a continuation snapshot is stored if a store is configured.
* Calls already in 'Running', 'Deferred', 'Completed', or 'Failed' are left
  untouched, but running calls are waited on together with the new async
  calls according to the 'AsyncYieldStrategy'.
* If every call ends up 'Completed' or 'Failed', a full 'UserTurn' is emitted.
* Otherwise a 'PartialUserTurn' is emitted, allowing the session to be
  resumed later.

When @replaceHead@ is set, the emitted turn replaces the head turn (the
partial turn being continued) instead of being pushed on top of it.
-}
executeTrackedCalls ::
    forall r.
    ToolExecutionContext ->
    Agent r ->
    Session ->
    Bool ->
    SystemPrompt ->
    [SystemTool] ->
    Maybe UserQuery ->
    [Envelope] ->
    [TrackedToolCall] ->
    IO (Agent r, Either r Session)
executeTrackedCalls ctx agent sess replaceHead sPrompt sTools uQuery mailEnvelopes tracked = do
    -- Ensure every call has an OS entity when a world is available.
    trackedWithEntities <- ensureTrackedCallEntities ctx tracked

    -- Classify each ready call and leave non-ready calls untouched.
    classified <- mapM (classifyTrackedCall ctx agent) trackedWithEntities

    let (readyItems, finalCalls) = partitionReady classified

    -- Every non-deferred ready call is handed to the engine (D4: the
    -- disposition controls how long the step stays attached, not where the
    -- call runs); only calls that couldn't be tracked with an OS entity
    -- fall back to inline execution.
    let (engineItems, deferItems) = partitionForExecution readyItems

    (engineStarted, engineFallback) <- startAsyncCalls ctx agent engineItems

    -- Execute the calls that could not be tracked with an OS entity.
    inlineProcessed <- mapM (executeInlineTrackedCall agent ctx) engineFallback

    -- Defer calls that asked to be paused.
    deferProcessed <- mapM (deferTrackedCall ctx agent) deferItems

    -- R3a: wait on everything in flight (including calls started in earlier
    -- steps), attached per each call's own disposition, detachable at once
    -- by an 'Interrupt' envelope.
    let inFlight = [tc | tc <- engineStarted ++ finalCalls, tcState tc == Running]
    waited <- waitAttachedCalls ctx agent.ctxMailbox sess.mailCursor agent.ctxAsyncYieldStrategy inFlight
    -- An interrupt does not detach a script that waits for the client: like a
    -- deferred call, it holds the turn until its answer is there.
    asking <-
        if waited.awoInterrupted
            then flip filterM inFlight $ \tc -> case (,) <$> ctx.ctxWorld <*> tc.tcEntityId of
                _ | isJust (pendingScriptCall tc) -> pure True
                Just (world, eid) -> not <$> atomically (putInBackground world False eid)
                Nothing -> pure False
            else pure []
    let attachOutcome = waited{awoAsking = map (.tcId) asking}
    -- What the scripts asked is stored with this turn, and then clients see it.
    handedOver <- getCurrentTime
    forM_ ctx.ctxWorld $ \world -> forM_ [eid | tc <- inFlight, Just eid <- [tc.tcEntityId]] $ atomically . markPending world handedOver

    -- Reassemble in the original order using a map keyed by call id.
    let processedMap =
            Map.fromList
                [ (tcId tc, tc)
                | tc <- inlineProcessed ++ engineStarted ++ deferProcessed ++ finalCalls
                ]
    processedPolled <-
        mapM
            (pollRunningCall ctx . (\tc -> Map.findWithDefault tc (tcId tc) processedMap))
            trackedWithEntities
    let processedOrdered = map (applyAttachOutcome attachOutcome) processedPolled

    -- An interrupt detaches every attached call at once and is folded into
    -- this same turn (R1's mail-rendering, reused rather than duplicated),
    -- so the LLM sees both the placeholders and why they appeared ("^Z then
    -- talk"). Otherwise, once a call of this round is over, the mail that came
    -- while it ran goes to the LLM together with its result: it is what a
    -- @wait@ woken by mail announces. Either way it is merged below, once.
    (sessMailed, moreMail) <-
        if attachOutcome.awoInterrupted
            then receiveMailForTurn agent False sess
            else
                if any (isFinalToolCallState . tcState) processedOrdered
                    then receiveMailAfterCalls agent sess
                    else pure (sess, [])
    let mailEnvelopes' = mailEnvelopes ++ moreMail

    -- Background calls from earlier turns that finished by now are delivered
    -- with this turn. Collected after this round's calls ran, so a result the
    -- model just read with get-tool-call-status is known to be read (see
    -- 'collectLateResultsBefore').
    (sess', uQuery') <- do
        (sessLate, late) <- collectLateResults ctx agent.ctxAsyncYieldStrategy False sessMailed
        pure (sessLate, mergeUserQueries uQuery (lateResultsQuery late))

    -- Decide whether we can emit a full user turn or need a partial one.
    let content = PartialUserTurnContent sPrompt sTools uQuery' processedOrdered mailEnvelopes' False
    if all (isFinalToolCallState . tcState) processedOrdered
        then do
            let responses0 = partialToolMessages content
            -- Design §5 "What the LLM sees" (@todos/os-as-standalone-
            -- server.md@, Phase 5): the same folding 'runStepMSync'
            -- implements at R1, now also on the async path (the server
            -- always runs asynchronously, so this is what makes
            -- 'ctxMailInToolResult' take effect for server sessions). Mail
            -- was deliberately left out of 'uQuery'' by every caller of
            -- 'executeTrackedCalls'; it is merged in here, or folded into
            -- the last tool result of this round, exactly once.
            let mMailBlock = mailQuery mailEnvelopes'
                (uQueryFinal, responses) = case (agent.ctxMailInToolResult && not (null responses0), mMailBlock) of
                    (True, Just mailBlock) ->
                        (uQuery', zip (map fst responses0) (appendMailToLastToolResult mailBlock (map snd responses0)))
                    _ -> (mergeUserQueries uQuery' mMailBlock, responses0)
            let byteUsage = calculateUserTurnByteUsage sPrompt sTools uQueryFinal (map snd responses)
            sess'' <- pushTurn sess' (UserTurn (UserTurnContent sPrompt sTools uQueryFinal responses mailEnvelopes') (Just byteUsage))
            pure (agent, Right sess'')
        else do
            -- With 'ctxMailInToolResult' the mail stays out of the query: it is
            -- rendered into the last placeholder when the turn is shown to the
            -- LLM ('partialTurnForLlm') and folded once when the round
            -- completes, so it is delivered exactly once either way.
            let foldsMail = agent.ctxMailInToolResult
                uQueryPartial
                    | foldsMail = uQuery'
                    | otherwise = mergeUserQueries uQuery' (mailQuery mailEnvelopes')
                contentMerged = content{pUserQuery = uQueryPartial, pMailInToolResult = foldsMail}
            let byteUsage = calculatePartialTurnByteUsage sPrompt sTools uQueryPartial processedOrdered
            sess'' <- pushTurn sess' (PartialUserTurn contentMerged (Just byteUsage))
            pure (agent, Right sess'')
  where
    pushTurn s t = do
        tId <- newTurnId
        let rest = if replaceHead then drop 1 s.turns else s.turns
        pure $ s{turns = t : rest, turnId = tId}

{- | Classify a single tracked call.

Non-'Ready' calls are returned as already-final, and so is a call refused by
its 'WithGivenAddresses'. Other 'Ready' calls are
classified using the agent's policy and tagged with their base disposition
and decorators.
-}
classifyTrackedCall ::
    forall r.
    ToolExecutionContext ->
    Agent r ->
    TrackedToolCall ->
    IO (Either TrackedToolCall ClassifiedCall)
classifyTrackedCall _ctx _agent tc
    | tcState tc /= Ready = pure $ Left tc
classifyTrackedCall ctx agent tc = do
    let disp = agent.ctxToolCallPolicy ctx tc.tcCall
    let (decorators, base) = flattenDisposition disp
    case givenAddressRefusal ctx decorators tc.tcCall of
        Just refusal -> Left <$> refuseTrackedCall ctx disp refusal tc
        Nothing -> pure $ Right $ ClassifiedCall tc base decorators (passedDeferral disp)
  where
    -- A deferral that passed its check is the plain one its workers know.
    passedDeferral disp = case disp of
        Decorate ds inner@(Defer _) | all isCheck ds -> inner
        _ -> disp
    isCheck d = case d of
        WithGivenAddresses _ -> True
        _ -> False

{- | End a call that may not run with the refusal as its result. Nothing of
the call happened: it was not deferred, cached, budgeted or isolated either.
-}
refuseTrackedCall :: ToolExecutionContext -> ToolCallDisposition -> UserToolResponse -> TrackedToolCall -> IO TrackedToolCall
refuseTrackedCall ctx disp refusal tc = do
    case (Ctx.ctxWorld ctx, tcEntityId tc) of
        (Just world, Just eid) -> TCT.startToolCall world eid >> TCT.completeToolCall world eid (Aeson.toJSON refusal)
        _ -> pure ()
    pure tc{tcState = Completed, tcResult = Just refusal, tcPolicy = AppliedPolicy disp Nothing}

{- | A ready call together with its classified disposition.
-}
data ClassifiedCall = ClassifiedCall
    { ccCall :: TrackedToolCall
    , ccBase :: ToolCallDisposition
    , ccDecorators :: [Decorator]
    , ccFullDisposition :: ToolCallDisposition
    }

partitionReady :: [Either TrackedToolCall ClassifiedCall] -> ([ClassifiedCall], [TrackedToolCall])
partitionReady = foldr go ([], [])
  where
    go (Left tc) (ready, final) = (ready, tc : final)
    go (Right c) (ready, final) = (c : ready, final)

{- | Split classified, ready calls into those to hand to the engine and
those to defer.

D4 (@todos/session-mailbox.md@): in asynchronous mode every disposition
except 'Defer' now goes through the engine — the disposition controls how
long the step stays *attached* to a call (see 'waitAttachedCalls'), not
*where* it runs. Only a call with no OS entity ends up running inline
('startAsyncCalls' falls it back), which preserves the pre-Phase-2 fallback
for calls that could not be tracked.
-}
partitionForExecution :: [ClassifiedCall] -> ([ClassifiedCall], [ClassifiedCall])
partitionForExecution = foldr go ([], [])
  where
    go c (engine, defer)
        | isDeferDisposition (ccBase c) = (engine, c : defer)
        | otherwise = (c : engine, defer)

isDeferDisposition :: ToolCallDisposition -> Bool
isDeferDisposition (Defer _) = True
isDeferDisposition _ = False

{- | Execute a classified inline call and mark it completed.
-}
executeInlineTrackedCall ::
    forall r.
    Agent r ->
    ToolExecutionContext ->
    ClassifiedCall ->
    IO TrackedToolCall
executeInlineTrackedCall agent ctx c = do
    let tc = ccCall c
    (result, tc') <- executeTrackedCallWithEntity agent ctx tc
    pure $ tc'{tcResult = Just result, tcPolicy = AppliedPolicy (ccFullDisposition c) Nothing}

{- | Start a batch of engine calls in the background (D4: every non-deferred
disposition, not only 'RunAsync').

Returns the calls that were started (in the 'Running' state) and the calls
that must run inline instead. Calls fall back to inline execution when the
agent has no OS 'World' or async engine, or when the call has no OS entity
(e.g. its payload could not be parsed), so that the step remains total.

A call classified @'RunAsync' ('Just' n)@ gets its 'tcAttachDeadline' fixed
here, at start time, so it survives across however many steps a
'PartialUserTurn' is resumed over (see 'waitAttachedCalls').
-}
startAsyncCalls ::
    forall r.
    ToolExecutionContext ->
    Agent r ->
    [ClassifiedCall] ->
    IO ([TrackedToolCall], [ClassifiedCall])
startAsyncCalls _ctx _agent [] = pure ([], [])
startAsyncCalls ctx agent engineItems =
    case (Ctx.ctxWorld ctx, agent.ctxAsyncEngine) of
        (Just _world, Just engine) -> do
            let (trackable, untrackable) = partition (isJust . tcEntityId . ccCall) engineItems
            unless (null trackable) $ do
                _batch <- startAsyncBatch engine ctx (map ccCall trackable)
                pure ()
            now <- getCurrentTime
            let running =
                    [ (ccCall c)
                        { tcState = Running
                        , tcPolicy = AppliedPolicy (ccFullDisposition c) Nothing
                        , tcAttachDeadline = attachDeadline now (ccBase c)
                        }
                    | c <- trackable
                    ]
            pure (running, untrackable)
        _ -> pure ([], engineItems)
  where
    attachDeadline now base = case base of
        RunAsync (Just secs) -> Just (Data.Time.addUTCTime (fromIntegral secs) now)
        _ -> Nothing

{- | Outcome of the R3a wait (see 'waitAttachedCalls'): which calls, if any,
should now be marked detached, and why.
-}
data AttachWaitOutcome = AttachWaitOutcome
    { awoDeadlineElapsed :: [ToolCallId]
    -- ^ Calls whose 'tcAttachDeadline' passed during this wait.
    , awoInterrupted :: Bool
    -- ^ An 'Interrupt' envelope pre-empted the wait: every call still
    -- attached (any bucket) should be detached at once ("^Z then talk").
    , awoAsking :: [ToolCallId]
    -- ^ Calls an interrupt does not detach: their scripts wait for the client.
    }

{- | R3a (@todos/session-mailbox.md@ §2, §4): "attached calls vs.
interrupts, one transaction". Blocks until the first of:

* an unread 'Interrupt'-priority envelope: every attached call detaches at
  once, in the same transaction (peeked, not consumed — the caller folds it
  into the turn being built via 'receiveMailForTurn'/R1, reused rather than
  duplicated);
* a call's 'tcAttachDeadline' elapses (one 'orElse' arm per distinct
  deadline, via 'registerDelay'): only that call detaches, the rest keep
  waiting;
* the ordinary 'AsyncYieldStrategy' condition holds for calls with no
  explicit deadline (unchanged pre-Phase-2 behaviour for those calls).

Calls attached "forever" ('RunSync', 'RunIsolated', i.e. no
'tcAttachDeadline' and not @'RunAsync' 'Nothing'@) are only released by
finishing or by an interrupt — never by the yield strategy or a deadline,
per D4.

No OS world, or nothing 'Running', returns immediately with an empty,
non-interrupted outcome.
-}
waitAttachedCalls ::
    ToolExecutionContext ->
    Maybe Mailbox ->
    Cursor ->
    AsyncYieldStrategy ->
    [TrackedToolCall] ->
    IO AttachWaitOutcome
waitAttachedCalls ctx mMailbox cursor strategy calls =
    case Ctx.ctxWorld ctx of
        Nothing -> pure noOutcome
        Just world
            | null running -> pure noOutcome
            | otherwise -> do
                now <- getCurrentTime
                deadlineVars <- forM deadlineCalls $ \tc -> do
                    let deadline = fromMaybe now tc.tcAttachDeadline
                        micros = max 0 (round (realToFrac (Data.Time.diffUTCTime deadline now) * 1000000 :: Double))
                    tvar <- registerDelay micros
                    pure (tc.tcId, tvar)
                mTimeoutVar <- case strategy of
                    YieldOnTimeout ms -> Just <$> registerDelay (max 0 ms * 1000)
                    _ -> pure Nothing
                atomically $
                    (noOutcome{awoInterrupted = True} <$ interruptArm)
                        `orElse` (noOutcome <$ controlArm)
                        `orElse` (noOutcome <$ answerArm)
                        `orElse` deadlineArm deadlineVars
                        `orElse` (noOutcome <$ mainCondition world mTimeoutVar)
  where
    noOutcome = AttachWaitOutcome [] False []
    -- A call that an interrupt detached does not keep a script waiting.
    running = [tc | tc <- calls, tc.tcState == Running, isNothing tc.tcDetachedReason || not (any attachedScript calls)]
    bucketOf :: TrackedToolCall -> AttachBucket
    bucketOf tc
        | isJust tc.tcAttachDeadline = BDeadline
        | otherwise = case snd (flattenDisposition tc.tcPolicy.apDisposition) of
            RunAsync Nothing -> BStrategy
            _ -> BForever
    foreverCalls = [tc | tc <- running, bucketOf tc == BForever]
    strategyCalls = [tc | tc <- running, bucketOf tc == BStrategy]
    deadlineCalls = [tc | tc <- running, bucketOf tc == BDeadline]
    foreverEids = [eid | tc <- foreverCalls, Just eid <- [tc.tcEntityId]]
    strategyEids = [eid | tc <- strategyCalls, Just eid <- [tc.tcEntityId]]

    interruptArm :: STM ()
    interruptArm = case mMailbox of
        Nothing -> retry
        Just mb -> void (awaitMail mb cursor isInterruptEnvelope)
    isInterruptEnvelope :: Envelope -> Bool
    isInterruptEnvelope e = e.envPriority == Interrupt

    {- 'Control' mail (e.g. 'CancelAllAttached', 'CancelCalls') is otherwise
    only checked between turns; without this arm, mail sent while genuinely
    attached and waiting here would sit unnoticed until this wait exits on
    its own -- i.e. until the call it was meant to cancel has already
    finished. Peeked, not consumed: the caller loop re-reads it and applies
    it via 'applyControlMail' once this wait returns.
    -}
    controlArm :: STM ()
    controlArm = case mMailbox of
        Nothing -> retry
        Just mb -> void (awaitMail mb cursor isControlEnvelope)
    isControlEnvelope :: Envelope -> Bool
    isControlEnvelope e = case e.envBody of
        Control _ -> True
        _ -> False

    {- The client answered the call of one script while another call still
    runs: the driver of the loop applies the answer, and the next step hands
    it over. Without this, that script would wait for the other call too. -}
    answerArm :: STM ()
    answerArm = case (mMailbox, [sc.scToken | tc <- running, Just sc <- [pendingScriptCall tc]]) of
        (Just mb, tokens@(_ : _)) -> void (awaitMail mb cursor (answers tokens))
        _ -> retry
    answers :: [ContinuationToken] -> Envelope -> Bool
    answers tokens e = case e.envBody of
        ContinuationResult token _ -> token `elem` tokens
        _ -> False

    deadlineArm :: [(ToolCallId, TVar Bool)] -> STM AttachWaitOutcome
    deadlineArm [] = retry
    deadlineArm vars = do
        fired <- filterM (readTVar . snd) vars
        if null fired then retry else pure $ AttachWaitOutcome (map fst fired) False []

    mainCondition :: World -> Maybe (TVar Bool) -> STM ()
    mainCondition world mTimeoutVar = do
        -- A script that waits for the client is waited for no longer.
        working <- filterM (fmap not . scriptAsks world) foreverEids
        awaitEntities world all working
        case strategy of
            YieldWhenAllDone -> awaitEntities world all strategyEids
            YieldOnAnyProgress -> unless (null strategyEids) $ awaitEntities world any strategyEids
            YieldOnTimeout _ ->
                unless (null strategyEids) $ case mTimeoutVar of
                    Just tvar -> awaitEntities world any strategyEids `orElse` (readTVar tvar >>= \fired -> unless fired retry)
                    Nothing -> awaitEntities world any strategyEids

data AttachBucket = BForever | BStrategy | BDeadline
    deriving (Eq)

{- | Apply an R3a outcome to a polled call: mark it detached (with a
human-readable reason for the placeholder, see 'partialToolMessages') when
it is still 'Running' and either an interrupt fired or its own deadline
was among those that elapsed. Calls governed by the yield strategy, or
still within their attach window, are left untouched — that is today's
ordinary "still running" placeholder, not a new detach.
-}
applyAttachOutcome :: AttachWaitOutcome -> TrackedToolCall -> TrackedToolCall
applyAttachOutcome outcome tc
    | tc.tcState /= Running = tc
    | tc.tcId `elem` outcome.awoAsking = tc
    | outcome.awoInterrupted = tc{tcDetachedReason = Just "interrupted"}
    | tc.tcId `elem` outcome.awoDeadlineElapsed = tc{tcDetachedReason = Just (deadlineReason tc)}
    | otherwise = tc
  where
    deadlineReason :: TrackedToolCall -> Text.Text
    deadlineReason t = case snd (flattenDisposition t.tcPolicy.apDisposition) of
        RunAsync (Just secs) -> "still running after " <> Text.pack (show secs) <> "s"
        _ -> "still running"

{- | Every tool-call id still tracked as 'Running' anywhere in a session
(the head turn's attached calls, and any left behind in earlier partial
turns).
-}
runningToolCallIds :: Session -> [ToolCallId]
runningToolCallIds sess =
    [tc.tcId | PartialUserTurn partial _ <- sess.turns, tc <- partial.pTrackedToolCalls, tc.tcState == Running]

-- | Cancel one attached call through the agent's async engine, or through
-- the engine of this process that started it when the agent was rebuilt
-- since (see 'Engine.cancelToolCallAnyEngine'). A no-op for an unknown or
-- already-final call id, so it is safe to call again for a 'Control'
-- envelope a caller has already reacted to on an earlier iteration.
cancelAttachedCall :: Agent r -> ToolCallId -> IO ()
cancelAttachedCall agent callId = void $ Engine.cancelToolCallAnyEngine agent.ctxAsyncEngine callId

{- | Read unread 'Control' mail (e.g. 'Pause', 'CancelAllAttached'); when
the whole unread batch is 'Control', commit the cursor past it
("consumed... but render nothing", per 'mailQuery') so it doesn't sit
there to re-trigger a caller reacting to it on every subsequent iteration.
A batch that mixes in other mail is left alone: the next ordinary receive
point is what renders it, and advancing the cursor here would silently
drop it unread.

Shared by every driver of a session's step loop -- both
'System.Agents.Host.Runner' (server-backed sessions) and
'System.Agents.Session.Loop' (in-process ones, e.g. the TUI) -- so
'Control' mail sent mid-run is acted on the same way regardless of which
one is stepping the session.
-}
applyControlMail :: Agent r -> Session -> IO (Session, [ControlMsg])
applyControlMail agent sess = case agent.ctxMailbox of
    Nothing -> pure (sess, [])
    Just mb -> do
        envelopes <- atomically (mbUnread mb sess.mailCursor)
        let controls = [msg | e <- envelopes, Control msg <- [e.envBody]]
            allControl = not (null envelopes) && length controls == length envelopes
            sess' =
                if allControl
                    then sess{mailCursor = maximum (map (.envSeq) envelopes)}
                    else sess
        pure (sess', controls)

{- | Retry until the predicate ('any' or 'all') holds over the entities'
finality.
-}
awaitEntities :: World -> ((Bool -> Bool) -> [Bool] -> Bool) -> [EntityId] -> STM ()
awaitEntities world quantifier eids = do
    finals <- mapM entityFinal eids
    unless (quantifier id finals) retry
  where
    entityFinal eid = do
        mState <- getComponent @OSConv.ToolCallState world eid
        pure $ maybe True OSConv.isToolCallCompleted mState

{- | Block on background calls from an earlier step according to the yield
strategy (used by 'collectLateResults' and 'askUserQuery' — R1's "late
results", not R3a's attach/detach wait over the calls the current turn just
started; see 'waitAttachedCalls' for that).

The wait watches the calls' OS entities, so it covers calls started in an
earlier step.

* 'YieldOnAnyProgress' blocks until at least one call is final.
* 'YieldWhenAllDone' blocks until every call is final.
* 'YieldOnTimeout' blocks until the timeout elapses or at least one call
  is final.

A call whose entity is missing counts as final (it is orphaned and will be
resolved by 'pollRunningCall'). Without an OS world there is nothing to
wait on and the function returns immediately.
-}
waitForRunningCalls :: ToolExecutionContext -> AsyncYieldStrategy -> [TrackedToolCall] -> IO ()
waitForRunningCalls _ _ [] = pure ()
waitForRunningCalls ctx strategy calls =
    case Ctx.ctxWorld ctx of
        Nothing -> pure ()
        Just world -> do
            let eids = [eid | tc <- calls, Just eid <- [tcEntityId tc]]
                -- Calls without an entity are orphaned, hence already final.
                hasOrphan = length eids /= length calls
            case strategy of
                YieldWhenAllDone -> atomically $ awaitEntities world all eids
                _ | hasOrphan -> pure ()
                YieldOnAnyProgress -> atomically $ awaitEntities world any eids
                YieldOnTimeout ms ->
                    void $ System.Timeout.timeout (max 0 ms * 1000) $ atomically $ awaitEntities world any eids

{- | Ensure the agent has an async engine when it runs asynchronously with
an OS world, creating one if necessary.

The engine is stored on the returned agent so every later step (and the
cancel hook in 'buildContext') shares it.
-}
prepareAsyncEngine :: Agent r -> IO (Agent r)
prepareAsyncEngine agent =
    case (agent.ctxExecutionMode, agent.ctxWorld, agent.ctxAsyncEngine) of
        (Asynchronous, Just world, Nothing) -> do
            let limit = maybe defaultMaxConcurrency (max 1) agent.ctxMaxConcurrency
            engine <- mkAsyncEngine agent.ctxAsyncTracer world (executeCall agent) limit agent.ctxAsyncCallTimeout agent.ctxMailbox
            pure agent{ctxAsyncEngine = Just engine}
        _ -> pure agent

{- | Default maximum number of concurrent async tool calls.
-}
defaultMaxConcurrency :: Int
defaultMaxConcurrency = 4

{- | Defer a classified call by generating a continuation token and storing
a snapshot when a continuation store is configured.
-}
deferTrackedCall ::
    forall r.
    ToolExecutionContext ->
    Agent r ->
    ClassifiedCall ->
    IO TrackedToolCall
deferTrackedCall ctx agent c = do
    let tc = ccCall c
    let disp = ccFullDisposition c
    token <- newContinuationToken
    now <- getCurrentTime
    let snapshot = mkToolContinuationSnapshot token now tc disp ctx
    case agent.ctxContinuationStore of
        Just store -> storeContinuation store snapshot
        Nothing -> pure ()
    pure $ tc{tcState = Deferred, tcContinuation = Just token, tcPolicy = AppliedPolicy disp Nothing}

{- | Poll a running call's OS entity and update its state if it has finished.

On resume, calls that were previously started by the async engine may have
finished in the background. This helper copies their final result from the
OS entity back into the 'TrackedToolCall'.

A running call whose entity no longer exists (e.g. after a process
restart), or that cannot be looked up at all, has either ended before that
process went away, and unread 'ToolCallFinished' mail holds its result (the
mailbox is durable, and is written as soon as the call ends), or it is
orphaned: it can never finish, so it is marked 'Failed' with an explanatory
response.
-}
pollRunningCall ::
    ToolExecutionContext ->
    TrackedToolCall ->
    IO TrackedToolCall
pollRunningCall ctx tc
    | tcState tc /= Running = pure tc
    | otherwise =
        case (Ctx.ctxWorld ctx, tcEntityId tc) of
            (Just world, Just eid) -> do
                (mState, mChildSessionId, mWait) <-
                    atomically $
                        (,,)
                            <$> getComponent @OSConv.ToolCallState world eid
                            <*> ((>>= OSConv.tcChildSessionId) <$> getComponent @OSConv.ToolCallConfig world eid)
                            <*> syncScript world eid tc.tcScriptCalls
                let tc0 = maybe tc (\sid -> tc{tcChildSessionId = Just sid}) mChildSessionId
                case mState of
                    Nothing -> lost
                    Just st -> do
                        polled <- updateFromState tc0 st
                        pure $
                            if isFinalToolCallState polled.tcState
                                then closeScript mWait polled
                                else polled{tcScriptCalls = storedScript mWait <|> tc.tcScriptCalls}
            _ -> lost
  where
    -- The client may still answer what a lost script asked: the turn waits
    -- for that before the LLM reads what became of the script.
    lost
        | isJust (pendingScriptCall tc) = pure tc
        | otherwise = closeScript Nothing <$> mailedOrOrphaned

    mailedOrOrphaned = do
        unread <- maybe (pure []) (\await -> atomically (await `orElse` pure [])) (Ctx.ctxAwaitMail ctx)
        pure $ case [(st, result) | e <- unread, ToolCallFinished callId st result <- [e.envBody], callId == tc.tcId] of
            ((st, result) : _) -> tc{tcState = st, tcResult = Just result}
            [] -> orphaned

    orphaned =
        tc
            { tcState = Failed
            , tcResult =
                Just $
                    TextResponse $
                        ( if isJust tc.tcScriptCalls
                            then "the script was lost when the server restarted, and will not be run again "
                            else "tool call orphaned: it was running in a process that no longer tracks it (e.g. after a restart), so its result is lost "
                        )
                            <> lostCallMark tc.tcId
            }

    updateFromState tc' st =
        case OSConv.tcStatus st of
            OSConv.TcCompleted val ->
                case Aeson.fromJSON val of
                    Aeson.Success response ->
                        pure $ tc'{tcState = Completed, tcResult = Just response}
                    Aeson.Error err ->
                        pure $ tc'{tcState = Failed, tcResult = Just $ TextResponse $ "failed to decode async result: " <> Text.pack err}
            OSConv.TcFailed err ->
                pure $ tc'{tcState = Failed, tcResult = Just $ TextResponse $ "async tool call failed: " <> err}
            OSConv.TcCancelled ->
                pure $ tc'{tcState = Failed, tcResult = Just $ TextResponse "async tool call was cancelled"}
            _ -> pure tc'

{- | Start again the background calls that a restart interrupted, for the
tools that opted in with 'WithRerunOnRestart'.

The stored session is the journal: a call the step had detached is kept in
its partial turn as 'Running', with its arguments and the policy applied to
it. When the process that ran it is gone, the next one finds the call there
with no OS entity and no thread. Such a call is reported as orphaned by
'pollRunningCall', unless its policy still has a re-run left (see
'rerunsLeft'): it is then given a new entity and handed to the async engine
again, under the same tool-call id, and one re-run is taken out of its
policy. From there it is an ordinary background call: it counts against
'ctxMaxConcurrency', it can be cancelled, and its result is delivered late.

The call runs again from the beginning, with the same arguments. Nothing of
the first run is kept, so this is at-least-once execution and only fits tools
that are safe to run twice, which is why it is opt-in.

A call is left alone (and so handled as before) when:

* it has an entity in this world, or a thread in this process
  ('Engine.runsInThisProcess'): it was not lost;
* unread 'ToolCallFinished' mail carries its result: it ended before the
  restart, and 'pollRunningCall' takes the result from that mail;
* there is no world or no engine, or its payload cannot be parsed.

The budget is spent in the session the step returns. A process that dies
again before that session is stored re-runs the call once more than the
budget says.
-}
relaunchLostCalls :: forall r. ToolExecutionContext -> Agent r -> Session -> IO Session
relaunchLostCalls ctx agent sess =
    case (Ctx.ctxWorld ctx, agent.ctxAsyncEngine) of
        (Just world, Just engine)
            | not (null (rerunnableCalls sess)) -> do
                answered <- answeredByMail
                turns' <- mapM (relaunchTurn world engine answered) sess.turns
                pure sess{turns = turns'}
        _ -> pure sess
  where
    answeredByMail :: IO [ToolCallId]
    answeredByMail = case agent.ctxMailbox of
        Nothing -> pure []
        Just mb -> do
            unread <- atomically (mbUnread mb sess.mailCursor)
            pure [callId | e <- unread, ToolCallFinished callId _ _ <- [e.envBody]]

    relaunchTurn :: World -> Engine.AsyncEngine -> [ToolCallId] -> Turn -> IO Turn
    relaunchTurn world engine answered (PartialUserTurn partial usage) = do
        calls <- mapM (relaunchCall world engine answered) partial.pTrackedToolCalls
        pure $ PartialUserTurn partial{pTrackedToolCalls = calls} usage
    relaunchTurn _ _ _ turn = pure turn

    relaunchCall :: World -> Engine.AsyncEngine -> [ToolCallId] -> TrackedToolCall -> IO TrackedToolCall
    relaunchCall world engine answered tc
        | tc.tcState /= Running || tc.tcDeliveredLate || isJust tc.tcScriptCalls = pure tc
        | rerunsLeft tc.tcPolicy.apDisposition <= 0 = pure tc
        | tc.tcId `elem` answered = pure tc
        | otherwise = do
            known <- case tc.tcEntityId of
                Nothing -> pure False
                Just eid -> isJust <$> atomically (getComponent @OSConv.ToolCallState world eid)
            alive <- Engine.runsInThisProcess tc.tcId
            if known || alive
                then pure tc
                else do
                    withEntity <- ensureTrackedCallEntities ctx [tc{tcEntityId = Nothing}]
                    case withEntity of
                        [fresh@TrackedToolCall{tcEntityId = Just eid}] -> do
                            let relaunched =
                                    fresh
                                        { tcPolicy =
                                            AppliedPolicy
                                                (spendRerun tc.tcPolicy.apDisposition)
                                                (Just rerunAfterRestartReason)
                                        }
                            now <- getCurrentTime
                            let payload = Aeson.object ["relaunched" Aeson..= True, "reason" Aeson..= rerunAfterRestartReason]
                            TCT.addToolCallProgress world eid $
                                OSConv.ToolCallProgress now (OSConv.ProgressPartial payload) payload
                            _batch <- startAsyncBatch engine ctx [relaunched]
                            pure relaunched
                        _ -> pure tc

{- | The 'apReason' of a call that 'relaunchLostCalls' started again. The
late-results notice says so to the model (see 'lateResultsQuery').
-}
rerunAfterRestartReason :: Text.Text
rerunAfterRestartReason = "run again from the start after a restart"

{- | Refresh the head partial turn from the OS world.

Running calls are polled without blocking. If every call is then final, the
partial turn is replaced by a full 'UserTurn'; otherwise the partial turn
is replaced with the refreshed calls. Sessions whose head is not a partial
turn with running calls are returned unchanged.
-}
refreshHeadPartialTurn :: ToolExecutionContext -> Session -> IO Session
refreshHeadPartialTurn ctx sess =
    case sess.turns of
        (PartialUserTurn partial _ : rest)
            | any ((== Running) . tcState) partial.pTrackedToolCalls -> do
                polled <- mapM (pollRunningCall ctx) partial.pTrackedToolCalls
                if polled == partial.pTrackedToolCalls
                    then pure sess
                    else do
                        let content = partial{pTrackedToolCalls = polled}
                            sPrompt = partial.pUserPrompt
                            sTools = partial.pUserTools
                            uQuery = partial.pUserQuery
                            turn
                                | all (isFinalToolCallState . tcState) polled =
                                    let responses = partialToolMessages content
                                     in UserTurn
                                            (UserTurnContent sPrompt sTools uQuery responses partial.pUserMail)
                                            (Just $ calculateUserTurnByteUsage sPrompt sTools uQuery (map snd responses))
                                | otherwise =
                                    PartialUserTurn content (Just $ calculatePartialTurnByteUsage sPrompt sTools uQuery polled)
                        pure sess{turns = turn : rest}
        _ -> pure sess


{- | Collect the results of background calls that finished since the LLM saw
their placeholder.

Finished calls are marked 'tcDeliveredLate' in the partial turn that holds
them, so they are delivered exactly once, and returned so the caller can
include them in the next user turn (see 'lateResultsQuery').

When @block@ is set (the step has no new tool calls to run) and background
calls exist, the function first waits for them: until all are done under
'YieldWhenAllDone', otherwise until at least one is done.
-}
collectLateResults :: ToolExecutionContext -> AsyncYieldStrategy -> Bool -> Session -> IO (Session, [LateResult])
collectLateResults ctx strategy block sess =
    case backgroundCalls sess of
        [] -> pure (sess, [])
        pending -> do
            if block then waitForRunningCalls ctx (lateWaitStrategy strategy) pending else pure ()
            polled <- mapM (pollRunningCall ctx) pending
            let delivered = [tc{tcDeliveredLate = True} | tc <- polled, isFinalToolCallState (tcState tc)]
                deliveredMap = Map.fromList [(tcId tc, tc) | tc <- delivered]
                updateCall tc = Map.findWithDefault tc (tcId tc) deliveredMap
                updateTurn (PartialUserTurn partial usage) =
                    PartialUserTurn partial{pTrackedToolCalls = map updateCall partial.pTrackedToolCalls} usage
                updateTurn t = t
            if null delivered
                then pure (sess, [])
                else do
                    late <- mapM (\tc -> LateResult tc <$> resultAlreadyRead ctx tc) delivered
                    pure (sess{turns = map updateTurn sess.turns}, late)

{- | 'collectLateResults' at the start of a turn, before its tool calls run.

Only a turn without tool calls collects here, because that is where the step
may have to wait for the results. A turn with tool calls collects after they
ran (see 'executeTrackedCalls' and 'runStepMSync'): one of them may be a
@get-tool-call-status@ on the very call whose result is ready, and collecting
first would put the result in the user message and in that tool message.

The wait is the idle receive point (R2 of @todos/session-mailbox.md@) of a
session whose background calls still run: with a mailbox, unread mail ends
it as well, and the turn is then built from that mail while the calls keep
running (see 'waitForRunningCallsOrMail').
-}
collectLateResultsBefore ::
    ToolExecutionContext ->
    Maybe Mailbox ->
    AsyncYieldStrategy ->
    Bool ->
    [LlmToolCall] ->
    Session ->
    IO (Session, [LateResult])
collectLateResultsBefore ctx mMailbox strategy block calls sess
    | null calls = do
        when block $
            waitForRunningCallsOrMail ctx mMailbox sess.mailCursor (lateWaitStrategy strategy) (backgroundCalls sess)
        collectLateResults ctx strategy False sess
    | otherwise = pure (sess, [])

{- | 'waitForRunningCalls', also ended by unread mail when there is a mailbox.

This is what lets something reach a session that idles on its background
calls: a message from the user or another session, or a notice from one of
those very calls ('ToolCallNotice'). Without it such mail would wait for a
call to end.

Two kinds of mail do not end the wait:

* 'ToolCallFinished'. The engine posts one for every call it ran, the calls
  being waited for included, and the strategy decides how many of them must
  be final ('YieldWhenAllDone' waits for all).
* 'Control'. It renders nothing, so ending the wait on it alone would ask
  the LLM with an empty turn, and the turn would consume it before the
  driver of the loop acted on it ('applyControlMail' runs between steps).
  It is left as it was: seen once the wait ends for another reason.
-}
waitForRunningCallsOrMail :: ToolExecutionContext -> Maybe Mailbox -> Cursor -> AsyncYieldStrategy -> [TrackedToolCall] -> IO ()
waitForRunningCallsOrMail _ _ _ _ [] = pure ()
waitForRunningCallsOrMail ctx Nothing _ strategy calls = waitForRunningCalls ctx strategy calls
waitForRunningCallsOrMail ctx (Just mb) cursor strategy calls =
    void $ race (waitForRunningCalls ctx strategy calls) (atomically (awaitMail mb cursor endsIdleWait))
  where
    endsIdleWait :: Envelope -> Bool
    endsIdleWait e = case e.envBody of
        ToolCallFinished{} -> False
        Control _ -> False
        _ -> True

-- | A background call's final result, on its way to the next user turn.
data LateResult = LateResult
    { lrCall :: TrackedToolCall
    , lrAlreadyRead :: Bool
    {- ^ The model already holds the result: it read it with
    @get-tool-call-status@ once the call was final. The notice then only
    says that the call ended.
    -}
    }

-- | Whether the call's OS entity records a read of its final result.
resultAlreadyRead :: ToolExecutionContext -> TrackedToolCall -> IO Bool
resultAlreadyRead ctx tc =
    case (Ctx.ctxWorld ctx, tcEntityId tc) of
        (Just world, Just eid) ->
            maybe False (isJust . OSConv.tcResultReadAt)
                <$> atomically (getComponent @OSConv.ToolCallState world eid)
        _ -> pure False

{- | How long to wait for background calls before delivering their results:
all of them under 'YieldWhenAllDone', otherwise the first one to finish.
-}
lateWaitStrategy :: AsyncYieldStrategy -> AsyncYieldStrategy
lateWaitStrategy = \case
    YieldWhenAllDone -> YieldWhenAllDone
    _ -> YieldOnAnyProgress

{- | Obtain the user query for an 'AskUserPrompt' action.

Returns the query and whether late results should be waited for (see
'collectLateResults'), which is only the case when the step has neither a
query to ask for nor tool calls to run.

When a query is needed while background calls are running, the agent's
'usrQuery' races the background calls (per 'lateWaitStrategy'). If the calls
finish first, 'usrQuery' is cancelled and no query is returned, so their
results reach the LLM without waiting for the user. 'usrQuery' must
therefore tolerate cancellation (e.g. read input with STM).
-}
askUserQuery :: ToolExecutionContext -> Agent r -> MissingUserPrompt -> Session -> IO (Maybe UserQuery, Bool)
askUserQuery ctx agent missing sess
    | not missing.missingQuery = pure (Nothing, null missing.missingToolCalls)
    | otherwise =
        case (Ctx.ctxWorld ctx, backgroundCalls sess) of
            (Just _, pending@(_ : _)) -> do
                winner <- race agent.usrQuery (waitForRunningCalls ctx (lateWaitStrategy agent.ctxAsyncYieldStrategy) pending)
                pure (either id (const Nothing) winner, False)
            _ -> do
                q <- agent.usrQuery
                pure (q, False)

{- | Render late results as a user message.

Each finished call is listed with its provider id, tool name, status, and
result. Media from the results is attached to the query. A result the model
already read with @get-tool-call-status@ is not repeated: its call gets one
line saying so.
-}
lateResultsQuery :: [LateResult] -> Maybe UserQuery
lateResultsQuery [] = Nothing
lateResultsQuery late =
    Just $
        UserQuery
            (Text.intercalate "\n\n" ("Background tool calls finished since their placeholder responses:" : map describe late))
            (concatMap media [lr.lrCall | lr <- late, not lr.lrAlreadyRead])
  where
    describe :: LateResult -> Text.Text
    describe lr =
        let tc = lr.lrCall
            callId = maybe "(unknown id)" id (providerToolCallId tc.tcCall)
            toolName = maybe "unknown tool" (\(ToolCall n _) -> n) (parseToolCallFromLlmToolCall tc.tcCall)
            status = if tcState tc == Completed then "completed" else "failed"
            rerun
                | tc.tcPolicy.apReason == Just rerunAfterRestartReason = " (" <> rerunAfterRestartReason <> ")"
                | otherwise = ""
            header = "tool_call_id " <> callId <> " (" <> toolName <> ") " <> status <> rerun
         in if lr.lrAlreadyRead
                then header <> ": result already read with get-tool-call-status"
                else header <> ":\n" <> maybe "" renderResult (tcResult tc)

    renderResult (TextResponse txt) = txt
    renderResult (JsonResponse val) = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode val))
    renderResult (MediaResponse m) = "[attached " <> m.mediaMimeType <> "]"
    renderResult (MixedResponse parts) = Text.intercalate "\n" (map renderPart parts)

    renderPart (TextPart txt) = txt
    renderPart (MediaPart m) = "[attached " <> m.mediaMimeType <> "]"
    renderPart (PresentedPart p) = presentedModelText p

    media tc = case tcResult tc of
        Just (MediaResponse m) -> [m]
        Just (MixedResponse parts) -> partsMedia parts
        _ -> []

-- | Combine two optional user queries, joining texts and media.
mergeUserQueries :: Maybe UserQuery -> Maybe UserQuery -> Maybe UserQuery
mergeUserQueries Nothing q = q
mergeUserQueries q Nothing = q
mergeUserQueries (Just (UserQuery t1 m1)) (Just (UserQuery t2 m2)) =
    Just $ UserQuery (t1 <> "\n\n" <> t2) (m1 <> m2)

{- | Receive points R1 and R2 (@todos/session-mailbox.md@ §2).

Always peeks unread mail without blocking (R1: "building a user turn,
before AskLlmCompletion"). When @shouldBlock@ is set — the step has nothing
else to do this turn (no tool calls to run, no late results, and the query
would otherwise be a plain idle wait) — and nothing was unread, blocks until
some mail arrives (R2: "idle").

Advances the returned session's 'mailCursor' to the highest 'envSeq' seen,
so a crash between this read and storing the session redelivers into a
session that does not contain the mail yet (D1: exactly-once effect via the
versioned session store).

A 'Nothing' 'ctxMailbox' (the default) leaves the session and its cursor
untouched, so every existing code path is unaffected.
-}
receiveMailForTurn :: Agent r -> Bool -> Session -> IO (Session, [Envelope])
receiveMailForTurn agent shouldBlock sess =
    case agent.ctxMailbox of
        Nothing -> pure (sess, [])
        Just mb -> go mb sess
  where
    go mb sess0 = do
        let cur = sess0.mailCursor
        unread <- atomically (mbUnread mb cur)
        received <-
            if null unread && shouldBlock
                then atomically (awaitMail mb cur (const True))
                else pure unread
        case received of
            [] -> pure (sess0, [])
            _ -> do
                (sess1, envelopes) <- readPast agent sess0 received
                case envelopes of
                    [] | shouldBlock -> go mb sess1
                    [] -> pure (sess1, [])
                    _ -> do
                        sess' <- applyContinuationMail agent envelopes sess1
                        pure (sess', envelopes)

{- | Move the session's cursor past this mail, and keep what is to be
rendered: a finished call the stepper delivers itself is not (see
'deliveredByStepper').
-}
readPast :: Agent r -> Session -> [Envelope] -> IO (Session, [Envelope])
readPast agent sess received = do
    envelopes <- filterM (fmap not . deliveredByStepper agent sess) received
    pure (sess{mailCursor = maximum (sess.mailCursor : map envSeq received)}, envelopes)

{- | The mail that came while a round's tool calls ran, for the same user turn
as their results. Without it a @wait@ woken by mail tells the LLM that there
is mail, and the mail itself comes one completion later.

Mail for the driver of the loop, which it reads between two steps, is left
alone, with all that is unread beside it: 'Control' mail (see
'applyControlMail'), and the result of a deferred call, which may be a call
of this very round that no turn holds yet.

The server's runner also reads with it the mail that waited for a run.
-}
receiveMailAfterCalls :: Agent r -> Session -> IO (Session, [Envelope])
receiveMailAfterCalls agent sess = case agent.ctxMailbox of
    Nothing -> pure (sess, [])
    Just mb -> do
        unread <- atomically (mbUnread mb sess.mailCursor)
        if any forDriver unread then pure (sess, []) else readPast agent sess unread
  where
    forDriver :: Envelope -> Bool
    forDriver e = case e.envBody of
        Control _ -> True
        ContinuationResult _ _ -> True
        _ -> False

{- | Whether an envelope only announces a tool call whose result the stepper
delivers by itself.

The engine posts 'ToolCallFinished' for every call it ran, so that a waiting
session wakes up. The result of such a call already reaches the LLM once, as
the call's tool message or in the late-results notice ('lateResultsQuery'),
both read from the call's OS entity. Rendering the mail too would send the
result a second time, under an id the model was never shown.

After a restart the mail is still there (a durable mailbox), unread when no
receive point came after the call, and this process has no entity for the
call. The session tells what the model got: the result, as the tool message
of a turn that was stored with it, or taken from this very mail by
'pollRunningCall'; or, when the process died before the step was stored,
nothing yet, and then the call is made again. Either way the mail has nothing
to add. It is kept only when the session was told that the call is lost
('lostCallMark'), or still waits for it: the mail is then the only place
where the real result survives.
-}
deliveredByStepper :: Agent r -> Session -> Envelope -> IO Bool
deliveredByStepper agent sess e = case e.envBody of
    ToolCallFinished tcid _ _ -> do
        known <- case agent.ctxWorld of
            Nothing -> pure False
            Just world -> isJust <$> TCT.findToolCallEntityByToolCallId world tcid
        pure (known || not (toldLost tcid || awaited tcid))
    _ -> pure False
  where
    toldLost :: ToolCallId -> Bool
    toldLost tcid = any (any (lostCallMark tcid `Text.isInfixOf`) . responseTexts) (concatMap turnResponses sess.turns)

    turnResponses :: Turn -> [UserToolResponse]
    turnResponses = \case
        UserTurn content _ -> map snd content.userToolResponses
        PartialUserTurn partial _ -> [result | tc <- partial.pTrackedToolCalls, Just result <- [tc.tcResult]]
        LlmTurn _ _ -> []

    responseTexts :: UserToolResponse -> [Text.Text]
    responseTexts = \case
        TextResponse txt -> [txt]
        MixedResponse parts -> [txt | TextPart txt <- parts]
        _ -> []

    -- The head turn's calls: those of earlier turns are polled, and so
    -- resolved, by the step that receives the mail.
    awaited :: ToolCallId -> Bool
    awaited tcid = or [tc.tcId == tcid && tc.tcState == Running | PartialUserTurn partial _ <- take 1 sess.turns, tc <- partial.pTrackedToolCalls]

{- | Apply unread 'ContinuationResult' mail to the session's deferred calls.

Replaces the old per-runner @lsInbox@\/@completeCall@ special case
(@todos/session-mailbox.md@, a Phase 3 follow-up: "'autoResume' becomes
'post `ContinuationResult`'"): instead of a side channel only 'Host.Runner'
understood, an external result now arrives as ordinary mail and is acted on
here, at the same receive point (R1) that already folds every other kind of
mail into the turn being built — so every front-end with a mailbox gets
this behaviour for free, not just the server.

A 'Deferred' call matching a token moves to 'Completed'; once every call in
the head partial turn is final, it is folded into a full 'UserTurn' exactly
as 'refreshHeadPartialTurn' already does for a background call finishing.
Structurally idempotent: a call whose state is no longer 'Deferred' is left
untouched, so mail delivered again before its cursor advances (mail is
never consumed by reading, only by the cursor committing, per §1) never
re-applies the same result twice.
-}
applyContinuationMail :: Agent r -> [Envelope] -> Session -> IO Session
applyContinuationMail agent envelopes sess =
    case results of
        [] -> pure sess
        _ -> case sess.turns of
            (PartialUserTurn partial _usage : rest) -> do
                updated <- mapM applyResult partial.pTrackedToolCalls
                if updated == partial.pTrackedToolCalls
                    then pure sess
                    else do
                        let content = partial{pTrackedToolCalls = updated}
                            sPrompt = partial.pUserPrompt
                            sTools = partial.pUserTools
                            uQuery = partial.pUserQuery
                            turn
                                | all (isFinalToolCallState . tcState) updated =
                                    let responses = partialToolMessages content
                                     in UserTurn
                                            (UserTurnContent sPrompt sTools uQuery responses partial.pUserMail)
                                            (Just $ calculateUserTurnByteUsage sPrompt sTools uQuery (map snd responses))
                                | otherwise =
                                    PartialUserTurn content (Just $ calculatePartialTurnByteUsage sPrompt sTools uQuery updated)
                        pure sess{turns = turn : rest}
            _ -> pure sess
  where
    results = [(token, result) | e <- envelopes, ContinuationResult token result <- [e.envBody]]

    applyResult :: TrackedToolCall -> IO TrackedToolCall
    applyResult tc
        | Just (token, answered) <- listToMaybe [(t, done) | (t, result) <- results, Just done <- [answerScriptCall t result tc]] = do
            forM_ agent.ctxContinuationStore $ \store -> forM_ (lookup token results) $ csComplete store token
            pure answered
        | tc.tcState /= Deferred = pure tc
        | otherwise = case tc.tcContinuation of
            Nothing -> pure tc
            Just token -> case lookup token results of
                Nothing -> pure tc
                Just result -> do
                    forM_ agent.ctxToolCache $ \cache ->
                        forM_ (Cache.computeScopedCacheKey (Cache.cacheScopeOf agent.ctxParams agent.ctxInheritedBindings) tc.tcCall) $ \key -> do
                            now <- Data.Time.getCurrentTime
                            cache.cacheStore key $ CachedResult result now Nothing
                    forM_ agent.ctxContinuationStore $ \store -> void $ csComplete store token result
                    pure tc{tcState = Completed, tcResult = Just result}

{- | A partial turn as the LLM sees it: its user query and one tool message per
call, with the round's mail rendered into the last placeholder or result when
the turn carries it that way ('pMailInToolResult'), else into the query.
-}
partialTurnForLlm :: PartialUserTurnContent -> (Maybe UserQuery, [(LlmToolCall, UserToolResponse)])
partialTurnForLlm content = case (content.pMailInToolResult, mailQuery content.pUserMail) of
    (True, Just block)
        | null messages -> (mergeUserQueries content.pUserQuery (Just block), messages)
        | otherwise -> (content.pUserQuery, zip (map fst messages) (appendMailToLastToolResult block (map snd messages)))
    _ -> (content.pUserQuery, messages)
  where
    messages = partialToolMessages content

{- | Render mail as a user message, one block per envelope with a header the
model can quote back (§2, "What the LLM sees"). 'Control' envelopes are
consumed (already reflected in the advanced cursor) but render nothing.
-}
mailQuery :: [Envelope] -> Maybe UserQuery
mailQuery envelopes =
    case filter (not . isControlEnvelope) envelopes of
        [] -> Nothing
        rendered -> Just $ UserQuery (Text.intercalate "\n\n" (map renderMailEnvelope rendered)) (concatMap mailMedia rendered)
  where
    isControlEnvelope :: Envelope -> Bool
    isControlEnvelope e = case e.envBody of
        Control _ -> True
        _ -> False

{- | @todos/os-as-standalone-server.md@ Design §5: append a folded-mail
'UserQuery' (its text, with the same @[mail ...]@ headers, and any media
it carries) to the last of a round's tool results, instead of it becoming
a separate user message. Empty lists pass through unchanged (nothing to
append to).
-}
appendMailToLastToolResult :: UserQuery -> [UserToolResponse] -> [UserToolResponse]
appendMailToLastToolResult _ [] = []
appendMailToLastToolResult (UserQuery mailText mailAttachments) responses =
    initRs ++ [appendMailBlock lastR]
  where
    initRs = init responses
    lastR = last responses
    appendMailBlock resp
        | null mailAttachments = case resp of
            TextResponse txt -> TextResponse (txt <> "\n\n" <> mailText)
            JsonResponse val -> MixedResponse [TextPart (renderJsonAsText val), TextPart mailText]
            MediaResponse m -> MixedResponse [MediaPart m, TextPart mailText]
            MixedResponse parts -> MixedResponse (parts ++ [TextPart mailText])
        | otherwise = case resp of
            TextResponse txt -> MixedResponse (TextPart txt : mailParts)
            JsonResponse val -> MixedResponse (TextPart (renderJsonAsText val) : mailParts)
            MediaResponse m -> MixedResponse (MediaPart m : mailParts)
            MixedResponse parts -> MixedResponse (parts ++ mailParts)
    mailParts = TextPart mailText : map MediaPart mailAttachments
    renderJsonAsText val = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode val))

-- | Render one non-'Control' envelope as a block of text.
renderMailEnvelope :: Envelope -> Text.Text
renderMailEnvelope e = case e.envBody of
    -- @todos/helper-call-modes.md@ §4.5: a detached helper's run stopped.
    HelperReport sid status _ ->
        "[helper "
            <> helperName
            <> "(session "
            <> (case sid of SessionId uuid -> UUID.toText uuid)
            <> ") stopped: "
            <> sessionStatusText status
            <> "]"
            <> (if Text.null bodyText then "" else "\n" <> bodyText)
    _ -> "[mail " <> messageIdText e.envId <> " " <> senderText e.envFrom <> replyHint <> interruptHint <> "]\n" <> bodyText
  where
    helperName = case e.envFrom of
        FromSession _ (Just slug) -> "\"" <> slug <> "\" "
        _ -> ""

    interruptHint = case (e.envPriority, e.envBody) of
        (Interrupt, AgentMessage{}) -> ", interrupt"
        _ -> ""

    replyHint = case e.envBody of
        AgentMessage _ _ True -> ", expects reply"
        _ -> ""

    senderText sender = case sender of
        FromUser owner -> "from user" <> maybe "" (\o -> " (" <> o <> ")") owner
        FromSession sid agentSlug ->
            "from session " <> Text.pack (show sid) <> maybe "" (\a -> " (agent \"" <> a <> "\")") agentSlug
        FromToolCall tcid -> "from tool call " <> Text.pack (show tcid)
        FromSystem source -> "from " <> source

    bodyText = case e.envBody of
        UserMessage q -> q.queryText
        AgentMessage txt _ _ -> txt
        ToolCallFinished tcid state result ->
            "tool call "
                <> Text.pack (show tcid)
                <> " "
                <> (if state == Completed then "completed" else "failed")
                <> ":\n"
                <> renderMailResult result
        ContinuationResult _token result -> renderMailResult result
        WatchedEvent _sid eventName payload ->
            eventName <> ":\n" <> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode payload))
        ToolCallNotice tcid providerCallId toolName payload ->
            "tool call "
                <> fromMaybe (Text.pack (show tcid)) providerCallId
                <> " ("
                <> toolName
                <> ") notifies:\n"
                <> notifyProgressText payload
        HelperReport _ _ answer -> fromMaybe "" answer
        Control _ -> ""

    renderMailResult (TextResponse txt) = txt
    renderMailResult (JsonResponse val) = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode val))
    renderMailResult (MediaResponse m) = "[attached " <> m.mediaMimeType <> "]"
    renderMailResult (MixedResponse parts) = Text.intercalate "\n" (map renderMailPart parts)

    renderMailPart (TextPart txt) = txt
    renderMailPart (MediaPart m) = "[attached " <> m.mediaMimeType <> "]"
    renderMailPart (PresentedPart p) = presentedModelText p

-- | Media attached to a mail envelope's body, if any.
mailMedia :: Envelope -> [MediaAttachment]
mailMedia e = case e.envBody of
    UserMessage q -> q.queryMedia
    ToolCallFinished _ _ (MediaResponse m) -> [m]
    ToolCallFinished _ _ (MixedResponse parts) -> partsMedia parts
    ContinuationResult _ (MediaResponse m) -> [m]
    ContinuationResult _ (MixedResponse parts) -> partsMedia parts
    _ -> []

{- | The media of a mixed response the model gets: its media parts, and the
image of a presented file only when the agent opted in
('presentedImageForModel'); otherwise a presented file is for the user.
-}
partsMedia :: [ContentPart] -> [MediaAttachment]
partsMedia parts = concatMap one parts
  where
    one (MediaPart m) = [m]
    one (PresentedPart p) = maybe [] pure (presentedImageForModel p)
    one (TextPart _) = []

{- | R4 (@todos/session-mailbox.md@ §2, D5): ask for a completion, or, when
'ctxInterruptCompletions' is set and the agent has a mailbox, let an
'Interrupt'-priority envelope arriving first cancel it instead.

A genuine 'race' (thread cancellation), per the spec's own note that this
is one of only two places that need one. On the mail side winning, nothing
about the completion is kept -- there is no partial 'LlmTurn' to record --
and the caller is expected to fold the returned envelopes into the head
turn ('amendHeadTurnWithMail') and ask again, rather than treat this as a
normal completion result.

With 'ctxInterruptCompletions' off (the default) or no mailbox, this is
exactly @'Left' \<$\> agent.complete completion@: no behaviour change.
-}
askForCompletionOrInterrupt ::
    Agent r ->
    Session ->
    LlmCompletion ->
    IO (Either (LlmResponse, [LlmToolCall]) [Envelope])
askForCompletionOrInterrupt agent sess completion =
    case (agent.ctxInterruptCompletions, agent.ctxMailbox) of
        (True, Just mb) -> do
            outcome <-
                race
                    (agent.complete asked)
                    (atomically (awaitMail mb sess.mailCursor isInterruptMail))
            pure outcome
        _ -> Left <$> agent.complete asked
  where
    asked = completion{completeAfterFailure = agent.ctxAfterFailure}

-- | Whether an envelope is 'Interrupt' priority (R3a\/R4's trigger).
isInterruptMail :: Envelope -> Bool
isInterruptMail e = e.envPriority == Interrupt

{- | Fold newly-arrived mail into the session's head turn in place (R4, D5):
the turn that was about to be answered is amended, not stacked under a
second 'UserTurn' or left behind a truncated 'LlmTurn'. Advances
'mailCursor' past the folded-in envelopes.

A no-op if there is no mail, or if the head turn is not a 'UserTurn' \/
'PartialUserTurn' (an 'LlmTurn' can't be the head at the point 'AskLlmCompletion'
is asked, so this is only a defensive fallback).
-}
amendHeadTurnWithMail :: [Envelope] -> Session -> Session
amendHeadTurnWithMail [] sess = sess
amendHeadTurnWithMail envelopes sess = case sess.turns of
    (UserTurn content byteUsage : rest) ->
        sess
            { turns =
                UserTurn
                    content
                        { userQuery = mergeUserQueries content.userQuery (mailQuery envelopes)
                        , userMail = content.userMail ++ envelopes
                        }
                    byteUsage
                    : rest
            , mailCursor = newCursor
            }
    (PartialUserTurn content byteUsage : rest) ->
        sess
            { turns =
                PartialUserTurn
                    content
                        { pUserQuery = mergeUserQueries content.pUserQuery (mailQuery envelopes)
                        , pUserMail = content.pUserMail ++ envelopes
                        }
                    byteUsage
                    : rest
            , mailCursor = newCursor
            }
    _ -> sess
  where
    newCursor = max sess.mailCursor (maximum (map (.envSeq) envelopes))

{- | Process a single tracked call according to the agent's policy.

This function is retained for backward compatibility with callers that
process calls individually. It now only handles inline ('RunSync' and
'RunIsolated') and 'Defer' dispositions; 'RunAsync' calls should be
processed in a batch via 'executeTrackedCalls'.
-}
processTrackedCall ::
    forall r.
    ToolExecutionContext ->
    Agent r ->
    TrackedToolCall ->
    IO TrackedToolCall
processTrackedCall _ctx _agent tc
    | tcState tc /= Ready = pure tc
processTrackedCall ctx agent tc = do
    let disp = agent.ctxToolCallPolicy ctx tc.tcCall
    case snd (flattenDisposition disp) of
        _ | Just refusal <- givenAddressRefusal ctx (fst (flattenDisposition disp)) tc.tcCall -> refuseTrackedCall ctx disp refusal tc
        RunSync -> executeAndComplete disp
        RunIsolated _spec -> executeAndComplete disp
        Defer _reason -> deferCall disp
        RunAsync _attachSeconds ->
            -- RunAsync is executed via the async engine in executeTrackedCalls.
            -- As a safe fallback for individual processing, degrade to sync.
            executeAndComplete disp
        Decorate _ _ -> executeAndComplete disp
  where
    executeAndComplete disp = do
        (result, tc') <- executeTrackedCallWithEntity agent ctx tc
        pure $ tc'{tcResult = Just result, tcPolicy = AppliedPolicy disp Nothing}

    deferCall disp = do
        token <- newContinuationToken
        now <- getCurrentTime
        let snapshot = mkToolContinuationSnapshot token now tc disp ctx
        case agent.ctxContinuationStore of
            Just store -> storeContinuation store snapshot
            Nothing -> pure ()
        pure $ tc{tcState = Deferred, tcContinuation = Just token, tcPolicy = AppliedPolicy disp Nothing}

getCurrentTime :: IO Data.Time.UTCTime
getCurrentTime = Data.Time.getCurrentTime

{- | Create a fresh 'TrackedToolCall' in the 'Ready' state.

The policy is recorded for observability but the call starts as 'Ready'
and is only classified when the scheduler processes it.
-}
mkReadyTrackedCall ::
    ToolExecutionContext ->
    Agent r ->
    LlmToolCall ->
    IO TrackedToolCall
mkReadyTrackedCall ctx agent call = do
    callId <- newToolCallId
    let policy = agent.ctxToolCallPolicy ctx call
    pure $
        TrackedToolCall
            { tcId = callId
            , tcCall = call
            , tcState = Ready
            , tcResult = Nothing
            , tcContinuation = Nothing
            , tcPolicy = AppliedPolicy policy Nothing
            , tcEntityId = Nothing
            , tcDeliveredLate = False
            , tcAttachDeadline = Nothing
            , tcDetachedReason = Nothing
            , tcChildSessionId = Nothing
            , tcScriptCalls = Nothing
            }

{- | Give the new calls that the agent refuses ('ctxRefuseCall') their
refusal as a result, so that they neither run nor get deferred.
-}
refuseCalls :: ToolExecutionContext -> Agent r -> Session -> [TrackedToolCall] -> IO [TrackedToolCall]
refuseCalls ctx agent sess tracked = case agent.ctxRefuseCall of
    Nothing -> pure tracked
    Just refusalOf -> forM tracked $ \tc ->
        refusalOf sess.turns tc.tcCall >>= \case
            Nothing -> pure tc
            Just why -> do
                let result = TextResponse why
                case (Ctx.ctxWorld ctx, tcEntityId tc) of
                    (Just world, Just eid) -> TCT.completeToolCall world eid (Aeson.toJSON result)
                    _ -> pure ()
                pure tc{tcState = Completed, tcResult = Just result}

{- | Ensure every tracked call has a corresponding OS entity when a world is
available.

Calls that already have an entity id are left unchanged. For calls without
an entity, an OS 'ToolCallConfig' and 'ToolCallState' are created in the
world and the 'tcEntityId' field is populated. The provider's tool-call id
is recorded on the entity so capabilities can resolve it.
-}
ensureTrackedCallEntities ::
    ToolExecutionContext ->
    [TrackedToolCall] ->
    IO [TrackedToolCall]
ensureTrackedCallEntities ctx =
    traverse ensureEntity
  where
    ensureEntity :: TrackedToolCall -> IO TrackedToolCall
    ensureEntity tc
        | isJust (tcEntityId tc) = pure tc
        | otherwise =
            case Ctx.ctxWorld ctx of
                Nothing -> pure tc
                Just world ->
                    case parseToolCallFromLlmToolCall tc.tcCall of
                        Just (ToolCall toolName args) -> do
                            eid <-
                                TCT.createToolCallEntityWithProviderId
                                    world
                                    (Ctx.ctxSessionId ctx)
                                    (Ctx.ctxConversationId ctx)
                                    (Ctx.ctxTurnId ctx)
                                    Nothing
                                    toolName
                                    args
                                    tc.tcId
                                    (providerToolCallId tc.tcCall)
                            pure tc{tcEntityId = Just eid}
                        Nothing -> pure tc

{- | Execute a tracked call, updating its OS entity lifecycle state when a
world is available.

The entity is moved to 'TcExecuting' before execution and to
'TcCompleted' afterwards. The returned tuple contains the tool response
and the updated tracked call (with state set to 'Completed' and the
result attached).
-}
executeTrackedCallWithEntity ::
    forall r.
    Agent r ->
    ToolExecutionContext ->
    TrackedToolCall ->
    IO (UserToolResponse, TrackedToolCall)
executeTrackedCallWithEntity _agent _ctx tc
    -- Refused before it ran ('refuseCalls').
    | tcState tc == Completed, Just result <- tcResult tc = pure (result, tc)
executeTrackedCallWithEntity agent ctx tc = do
    -- Start execution in the OS world
    onEntity TCT.startToolCall
    -- Execute the call (with optional cache lookup). A tool that throws fails
    -- its call and not the run, as with the async engine; only a budget's
    -- refusal, which is meant to stop the run, goes through.
    outcome <- try (executeTrackedCallWithCache agent ctx tc)
    case outcome of
        Right result -> do
            -- Mark completion in the OS world
            onEntity $ \world eid -> TCT.completeToolCall world eid (Aeson.toJSON result)
            pure (result, tc{tcState = Completed, tcResult = Just result})
        Left e
            | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
            | isJust (fromException e :: Maybe BudgetRefused) -> throwIO e
            | otherwise -> do
                let why = Engine.exceptionText e
                    result = TextResponse ("tool call failed: " <> why)
                onEntity $ \world eid -> TCT.failToolCall world eid why
                pure (result, tc{tcState = Failed, tcResult = Just result})
  where
    onEntity :: (World -> EntityId -> IO ()) -> IO ()
    onEntity act = case (Ctx.ctxWorld ctx, tcEntityId tc) of
        (Just world, Just eid) -> act world eid
        _ -> pure ()

{- | Execute a tracked call with optional cache lookup.

If a cache is configured, checks it first. If found, returns the cached
result. Otherwise executes the tool and optionally stores the result.
-}
executeTrackedCallWithCache :: Agent r -> ToolExecutionContext -> TrackedToolCall -> IO UserToolResponse
executeTrackedCallWithCache agent ctx tc
    -- Ahead of the cache, which would keep the refusal.
    | Just refusal <- givenAddressRefusal ctx (fst (flattenDisposition (agent.ctxToolCallPolicy ctx tc.tcCall))) tc.tcCall = pure refusal
    | otherwise = case agent.ctxToolCache of
        Just cache
            -- A call under a secret value is never cached (G8).
            | Just key <- Cache.computeScopedCacheKey (Cache.cacheScopeOf ctx.ctxParams ctx.ctxInheritedBindings) tc.tcCall -> do
                mCached <- cache.cacheLookup key
                case mCached of
                    Just cached -> pure cached.crResult
                    Nothing -> do
                        result <- executeCall agent ctx tc.tcCall
                        now <- getCurrentTime
                        cache.cacheStore key $ CachedResult result now Nothing
                        pure result
        _ -> executeCall agent ctx tc.tcCall

{- | Execute a single tool call using the agent's configured executor or toolCall.
When a 'DeploymentRunner' is configured but no explicit 'ToolExecutor' is set,
isolated calls are dispatched through the runner and non-isolated calls fall
back to the agent's 'toolCall'.

The decorators carried by the call's resolved 'ToolCallDisposition' (see
'flattenDisposition') wrap the selected execution path, so a 'wrappers' rule
in the agent's @toolCallPolicyConfig@ (timeout, retries, cache, truncate)
applies regardless of which branch below runs the call.
-}
executeCall :: Agent r -> ToolExecutionContext -> LlmToolCall -> IO UserToolResponse
executeCall agent ctx call = do
    response <- applyDecorators wrapperEnv decorators baseExec ctx call
    case response of
        ToolComplete result -> pure result
        ToolYield{} -> pure $ TextResponse "tool call yielded unexpectedly under a synchronous executor"
  where
    wrapperEnv = WrapperEnv{weCache = agent.ctxToolCache, weInvokeTool = Just (mkToolInvoker agent.toolCall ctx), weBudget = agent.ctxToolBudget}
    (decorators, _base) = flattenDisposition (agent.ctxToolCallPolicy ctx call)
    baseExec ctx' call' = ToolComplete <$> baseExecSync ctx' call'
    baseExecSync ctx' call' =
        case agent.ctxToolExecutor of
            Just executor -> executor.execSync ctx' call'
            Nothing ->
                case agent.ctxDeploymentRunner of
                    Just runner ->
                        let executor = isolatedExecutor agent.ctxToolCallPolicy runner (inProcessExecutor agent.toolCall)
                         in executor.execSync ctx' call'
                    Nothing -> agent.toolCall ctx' call'

{- | Build a ToolExecutionContext based on the agent's configuration.

The context is populated according to 'ContextConfig' settings:
* 'includeFullSession' controls whether 'ctxFullSession' is populated
* 'includeAgentId' controls whether 'ctxAgentId' is included (as Nothing or Just)

This uses the agent's 'ctxCallStack' to maintain the call chain for nested
agent invocations, supporting arbitrarily deep nesting of sub-conversations.

The context also includes the agent's 'ctxWorld' and 'ctxEmit' if present,
which enables subcall conversations to be visible in the TUI, and a cancel
hook backed by the agent's async engine.
-}
buildContext :: Agent r -> Session -> ConversationId -> ToolExecutionContext
buildContext agent sess convId =
    let config = agent.contextConfig
        baseCtx =
            mkToolExecutionContext
                sess.sessionId
                convId
                sess.turnId
                (if config.includeAgentId then Nothing else Nothing) -- AgentId not available in Session, use Nothing
                (if config.includeFullSession then Just sess else Nothing)
                agent.toolPortal
                agent.ctxCallStack
                Nothing -- No max recursion depth by default
     in baseCtx
            { Ctx.ctxWorld = agent.ctxWorld
            , Ctx.ctxEmit = agent.ctxEmit
            , -- Always present: a call started by an earlier agent of this
              -- process is still found through the engine that owns it.
              Ctx.ctxCancelToolCall = Just (Engine.cancelToolCallAnyEngine agent.ctxAsyncEngine)
            , -- Phase 2 (@todos/session-mailbox.md@ §3): built once per turn
              -- from this session's current cursor, so every tool call in
              -- the turn shares the same view of "what mail is new".
              Ctx.ctxAwaitMail = fmap (\mb -> awaitMail mb sess.mailCursor (const True)) agent.ctxMailbox
            , -- Phase 4 (@todos/session-mailbox.md@ §5): copied straight
              -- through so send-message/spawn-session can address other
              -- sessions.
              Ctx.ctxMailRouter = agent.ctxMailRouter
            , Ctx.ctxSpawnSession = agent.ctxSpawnSession
            , -- Phase 5 (@todos/os-as-standalone-server.md@ G10): copied the same way.
              Ctx.ctxRunSubagent = agent.ctxRunSubagent
            , Ctx.ctxSessionSoFar = Just sess
            , Ctx.ctxSessionSandbox = agent.ctxSessionSandbox
            , -- @todos/helper-call-modes.md@ §5.2, §5.5: the tail-call hook, and
              -- how many calls the turn being answered holds.
              Ctx.ctxContinueAs = agent.ctxContinueAs
            , Ctx.ctxTurnToolCalls = case [llm.llmToolCalls | LlmTurn llm _ <- sess.turns] of
                (calls : _) -> length calls
                [] -> 0
            , -- @todos/helper-call-modes.md@ §4.3: what the session's own
              -- mail to its parent or its helpers is stamped with.
              Ctx.ctxRunMailHops = runMailHops sess
            , -- Phase 6 (@todos/session-mailbox.md@ §7): copied the same way.
              Ctx.ctxWatchSession = agent.ctxWatchSession
            , Ctx.ctxUnwatchSession = agent.ctxUnwatchSession
            , -- Cheap view of the calls the capabilities may be asked about,
              -- including calls left behind by an earlier process.
              Ctx.ctxSessionToolCalls = sessionTrackedCalls sess
            , -- The session's derive_agent narrowings (§8.4), folded fresh
              -- from its own turns each time, the same as ctxSessionToolCalls.
              Ctx.ctxDerivedNarrowings = Bindings.deriveAgentTable sess
            , Ctx.ctxParams = agent.ctxParams
            , Ctx.ctxInheritedBindings = agent.ctxInheritedBindings
            , Ctx.ctxRemovedTools = agent.ctxRemovedTools
            , Ctx.ctxHeldKeys = agent.ctxHeldKeys
            , -- A script's call to the client is recorded as a deferred one is.
              Ctx.ctxClientCalls = (\() -> recordScriptCall agent.ctxContinuationStore) <$> agent.ctxClientCalls
            }
  where
    recordScriptCall :: Maybe ContinuationStore -> TrackedToolCall -> IO ()
    recordScriptCall mStore tc = forM_ mStore $ \store -> forM_ tc.tcContinuation $ \token -> do
        now <- getCurrentTime
        storeContinuation store $
            mkToolContinuationSnapshot token now tc tc.tcPolicy.apDisposition $
                mkToolExecutionContext sess.sessionId convId sess.turnId Nothing Nothing agent.toolPortal agent.ctxCallStack Nothing

-- | Tracked calls of every partial turn of a session, newest turn first.
sessionTrackedCalls :: Session -> [TrackedToolCall]
sessionTrackedCalls sess =
    [tc | PartialUserTurn partial _ <- sess.turns, tc <- partial.pTrackedToolCalls]

{- | Ensure the agent's OS world has tool-call component stores registered.

If the agent has a 'World', the tool-call component stores are registered
idempotently and the agent is returned with the registered world. This
should be called once per step so that any entities created during the
step are visible through the agent's context.

An asynchronous agent without a 'World' gets a private one: background
calls are tracked as entities, so without it async execution would
silently degrade to inline execution. The loops keep the returned agent,
so the world lives as long as the run.
-}
prepareAgentWorld :: Agent r -> IO (Agent r)
prepareAgentWorld agent =
    case (agent.ctxWorld, agent.ctxExecutionMode) of
        (Just world, _) -> register world
        (Nothing, Asynchronous) -> register =<< atomically newWorld
        (Nothing, Synchronous) -> pure agent
  where
    register world = do
        world' <- TCT.ensureToolCallComponentsIO world
        pure agent{ctxWorld = Just world'}

-------------------------------------------------------------------------------
-- Byte Usage Calculation
-------------------------------------------------------------------------------

{- | Calculate byte usage for a user turn.

This includes:
* Input bytes: system prompt + tools + user query
* Tool bytes: tool call responses
-}
calculateUserTurnByteUsage :: SystemPrompt -> [SystemTool] -> Maybe UserQuery -> [UserToolResponse] -> StepByteUsage
calculateUserTurnByteUsage sPrompt sTools uQuery toolResponses =
    let inputBytes =
            systemPromptBytes sPrompt
                + toolsBytes sTools
                + userQueryBytes uQuery
        toolBytes = sum (map userToolResponseBytes toolResponses)
        -- User turns have no output or reasoning from the LLM
        outputBytes = 0
        reasoningBytes = 0
     in calculateStepByteUsage inputBytes outputBytes reasoningBytes toolBytes Nothing

{- | Calculate byte usage for a partial turn.

Similar to user turn but accounts for partial completion.
-}
calculatePartialTurnByteUsage :: SystemPrompt -> [SystemTool] -> Maybe UserQuery -> [TrackedToolCall] -> StepByteUsage
calculatePartialTurnByteUsage sPrompt sTools uQuery tracked =
    let inputBytes =
            systemPromptBytes sPrompt
                + toolsBytes sTools
                + userQueryBytes uQuery
        toolBytes = sum [userToolResponseBytes result | tc <- tracked, Just result <- [tcResult tc]]
        outputBytes = 0
        reasoningBytes = 0
     in calculateStepByteUsage inputBytes outputBytes reasoningBytes toolBytes Nothing

{- | Calculate byte usage for an LLM turn.

This includes:
* Output bytes: LLM response text
* Reasoning bytes: thinking/reasoning content
* Tool bytes: tool call definitions (payload sent to LLM)
* Token usage: actual token counts from the LLM provider
-}
calculateLlmTurnByteUsage :: LlmResponse -> [LlmToolCall] -> StepByteUsage
calculateLlmTurnByteUsage llmRsp llmTools =
    let outputBytes = fromIntegral $ maybe 0 (LByteString.length . Aeson.encode . Aeson.String) llmRsp.responseText
        reasoningBytes = fromIntegral $ maybe 0 (LByteString.length . Aeson.encode . Aeson.String) llmRsp.responseThinking
        -- Tool call definitions are part of LLM output context
        toolBytes = sum (map toolCallBytes llmTools)
        -- LLM turns don't have input bytes (those are in the user turn)
        inputBytes = 0
        -- Extract token usage from the LLM response
        mTokenUsage = llmRsp.responseTokenUsage
     in calculateStepByteUsage inputBytes outputBytes reasoningBytes toolBytes mTokenUsage

-- | Calculate bytes for a tool call.
toolCallBytes :: LlmToolCall -> Int
toolCallBytes (LlmToolCall val) = fromIntegral (LByteString.length (Aeson.encode val))

{- | Whether the step has to go on with the calls of a partial turn before the
LLM is asked: one is to be run, waits for a result from outside, or runs a
script that asked for one ('attachedScript').
-}
goesOnWithCalls :: PartialUserTurnContent -> Bool
goesOnWithCalls partial = hasReady calls || hasDeferred calls || any attachedScript calls
  where
    calls = partial.pTrackedToolCalls

-- | Check whether any tracked call is in the 'Ready' state.
hasReady :: [TrackedToolCall] -> Bool
hasReady tcs = any (\tc -> tcState tc == Ready) tcs

-- | Check whether any tracked call is in the 'Deferred' state.
hasDeferred :: [TrackedToolCall] -> Bool
hasDeferred tcs = any (\tc -> tcState tc == Deferred) tcs


-------------------------------------------------------------------------------
-- Naive Step Functions
-------------------------------------------------------------------------------

-- Naive action selection function that merely parrots the least surprising
-- thing: it never evolves or stops the agent, always ask for a user query or a prompt.
naiveStep :: Session -> IO (Action Void)
naiveStep sess0 = do
    go sess0
  where
    -- Looks at what the latest Session turn was to decide what to ask.
    go :: Session -> IO (Action Void)
    go sess =
        case sess.turns of
            [] -> pure $ AskUserPrompt (MissingUserPrompt True [])
            (turn : hist) ->
                case turn of
                    (LlmTurn llmTurn _mUsage) -> do
                        pure $ AskUserPrompt (MissingUserPrompt True llmTurn.llmToolCalls)
                    (UserTurn userTurn _mUsage) -> do
                        let sPrompt0 = userTurn.userPrompt
                        let sTools0 = userTurn.userTools
                        let uQuery0 = userTurn.userQuery
                        let tAnswers0 = userTurn.userToolResponses
                        pure $ AskLlmCompletion (LlmCompletion sPrompt0 sTools0 uQuery0 tAnswers0 hist [] (Just sess.sessionId) False)
                    (PartialUserTurn partial _mUsage) ->
                        -- Partial turn: continue with remaining ready calls.
                        -- If only deferred calls remain, ask for a user prompt with
                        -- an empty missing-tool list so the async scheduler yields.
                        -- Calls still running get a placeholder tool message.
                        if goesOnWithCalls partial
                            then pure $ AskUserPrompt (MissingUserPrompt False (partialPendingCalls partial))
                            else do
                                let sPrompt0 = partial.pUserPrompt
                                let sTools0 = partial.pUserTools
                                let uQuery0 = partial.pUserQuery
                                let tAnswers0 = partialToolMessages partial
                                pure $ AskLlmCompletion (LlmCompletion sPrompt0 sTools0 uQuery0 tAnswers0 hist [] (Just sess.sessionId) False)

-- | Step function that stops when the LLM returns no tool calls.
naiveTilNoToolCallStep :: Session -> IO (Action (LlmTurnContent, Session))
naiveTilNoToolCallStep sess = do
    case sess.turns of
        [] ->
            -- Initial state: need to ask the LLM for completion
            pure $ AskUserPrompt $ MissingUserPrompt True []
        (turn : hist) -> do
            case turn of
                UserTurn userTurn _mUsage -> do
                    -- Last turn was user turn, ask LLM for completion
                    let sPrompt0 = userTurn.userPrompt
                    let sTools0 = userTurn.userTools
                    let uQuery0 = userTurn.userQuery
                    let tAnswers0 = userTurn.userToolResponses
                    pure $ AskLlmCompletion (LlmCompletion sPrompt0 sTools0 uQuery0 tAnswers0 hist [] (Just sess.sessionId) False)
                LlmTurn llmTurn _mUsage ->
                    -- Last turn was LLM turn
                    if null llmTurn.llmToolCalls
                        then
                            if hasBackgroundCalls sess
                                then
                                    -- No tool calls but background calls are still
                                    -- running: wait for their results.
                                    pure $ AskUserPrompt $ MissingUserPrompt False []
                                else
                                    -- No tool calls: stop
                                    pure $ Stop (llmTurn, sess)
                        else
                            -- Has tool calls: continue with user prompt for tool responses
                            pure $ AskUserPrompt $ MissingUserPrompt False llmTurn.llmToolCalls
                PartialUserTurn partial _mUsage ->
                    -- Last turn was partial - need to continue execution
                    if goesOnWithCalls partial
                        then
                            -- Still have ready or deferred calls: continue execution
                            pure $ AskUserPrompt $ MissingUserPrompt False (partialPendingCalls partial)
                        else
                            -- No ready or deferred calls: ask the LLM, with a
                            -- placeholder for calls still running in the background
                            let sPrompt0 = partial.pUserPrompt
                                sTools0 = partial.pUserTools
                                uQuery0 = partial.pUserQuery
                                tAnswers0 = partialToolMessages partial
                             in pure $ AskLlmCompletion (LlmCompletion sPrompt0 sTools0 uQuery0 tAnswers0 hist [] (Just sess.sessionId) False)

