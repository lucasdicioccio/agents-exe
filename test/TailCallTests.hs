{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Helper call modes, Delivery 2 (@todos/helper-call-modes.md@ §5, §6):
tail calls and compaction. Unit tests for the pure pieces, then runner tests
with a scripted LLM on SQLite.
-}
module TailCallTests (tests) where

import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.STM (atomically, orElse, writeTVar)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (silent)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import System.Agents.AgentFactory
import System.Agents.OneShot (FrameEnv (..), agentSetQuery, newRunFrame, newSpawnEnv, runRootSession)
import System.IO.Temp (withSystemTempDirectory)
import RunnerTests (expectRight, gatedTool, message, testHost, waitUntil)
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..), HelperRef (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (ContinueParams (..), Event (..), EventBody (..), runnerErrorCode)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Continue
import System.Agents.Session.Step (calculateLlmTurnByteUsage, calculateUserTurnByteUsage)
import System.Agents.Session.Mailbox (ContinueCall (..), Mailbox (..), newDurableMailbox, noNarrowing)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.ToolRegistration (ToolRegistration (..), registerSystemTools)
import System.Agents.ToolSchema (ParamProperty (..), ToolDescription (..))
import System.Agents.Tools.Context (ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.SystemToolbox as SystemTools
import qualified System.Agents.Tools.TailCall as TailCall

tests :: TestTree
tests =
    testGroup
        "Helper call modes: tail calls and compaction"
        [ testGroup
            "pieces"
            [ testCase "parameters: the called agent's declared names are kept, the call's with on top" carryOverTest
            , testCase "the header names the archive, the agent, the turns and the live helpers" headerTest
            , testCase "restrictions: alone in its turn, nothing running unless abandoned" restrictionsTest
            , testCase "the archive id is stable, and differs per request and per session" archiveIdTest
            , testCase "the compaction threshold, and the floor a failure leaves" thresholdTest
            , testCase "the session's bytes count the prompt and tool catalogue once, not once per tool round" sessionBytesTest
            , testCase "the session's bytes count a posted message, once, whether or not its turn recorded them" postedBytesTest
            , testCase "ContinueAs control mail and continuedFrom round-trip as JSON" jsonTest
            , testCase "a lost tail call's result becomes an error" tailCallLostTest
            , testCase "the last unanswered user message is found, and rendered in the summary request" unansweredTest
            , testCase "a tail call where there is no session to continue is refused" noSessionTest
            , testCase "the compaction option parses, and rejects a threshold that is not positive" compactionConfigTest
            ]
        , testGroup
            "runner"
            [ testCase "a tail call keeps the session id and its waiters; the archive is read-only and can be forked" tailCallTest
            , testCase "a call child that tail-calls still returns to its caller" callChildTailTest
            , testCase "mail and a detached helper's report arrive across the swap" mailAcrossSwapTest
            , testCase "a crash between the archive write and the session write is recovered" crashRecoveryTest
            , testCase "a tail call is refused with a background call running, and accepted with abandon_calls" backgroundCallTest
            , testCase "compaction by the model's compact capability" compactByModelTest
            , testCase "compaction by the threshold, summarised by the agent itself, keeps the last user message" compactByThresholdTest
            , testCase "compaction by the threshold, summarised by a helper" compactByHelperTest
            , testCase "posted messages reach the threshold by their own size, with short answers" compactByPostedMessagesTest
            , testCase "a failing summariser leaves the run untouched" compactFailureTest
            , testCase "compaction and continue-with-agent on a client's request" continueByClientTest
            ]
        , testGroup
            "agents-exe run"
            [ testCase "the root session is tail-called: same session, the archive stored next to it" runTailCallTest
            , testCase "the root session is compacted at its threshold" runCompactionTest
            , testCase "a tail call from a helper running in-tool is refused with a clear error" runInToolRefusedTest
            ]
        ]

-------------------------------------------------------------------------------
-- Pieces
-------------------------------------------------------------------------------

sidN :: Int -> SessionId
sidN n = SessionId (UUID.fromWords 0 0 0 (fromIntegral n))

carryOverTest :: Assertion
carryOverTest = do
    let current = Map.fromList [("tenant", 1 :: Int), ("token", 2), ("region", 3)]
    carryOverParams ["tenant" :: Text, "token", "other"] Map.empty current @?= Map.fromList [("tenant", 1), ("token", 2)]
    carryOverParams ["tenant"] (Map.fromList [("tenant", 9), ("extra", 7)]) current @?= Map.fromList [("tenant", 9), ("extra", 7)]
    carryOverParams ([] :: [Text]) Map.empty current @?= Map.empty

headerTest :: Assertion
headerTest = do
    let archive = sidN 7
        plain = continuationHeader archive (Just "lead") 42 []
    plain @?= "[continued from session " <> sidText archive <> " (agent \"lead\", 42 turns). The earlier conversation is not in your context.]"
    let withHelpers = continuationHeader archive (Just "lead") 1 [HelperLine (sidN 9) (Just "reviewer") "running"]
    assertBool (Text.unpack withHelpers) $
        "1 turn)" `Text.isInfixOf` withHelpers
            && ("Live helper sessions: " <> sidText (sidN 9) <> " (reviewer, running).]") `Text.isSuffixOf` withHelpers

sidText :: SessionId -> Text
sidText (SessionId uuid) = UUID.toText uuid

restrictionsTest :: Assertion
restrictionsTest = do
    tailCallRefusal (TailCallCheck 1 [] False) @?= Nothing
    tailCallRefusal (TailCallCheck 0 [] False) @?= Nothing
    assertBool "two calls in the turn" $ maybe False ("only tool call" `Text.isInfixOf`) (tailCallRefusal (TailCallCheck 2 [] True))
    let running = tailCallRefusal (TailCallCheck 1 ["io_slow"] False)
    assertBool "a running call is named" $ maybe False (\t -> "io_slow" `Text.isInfixOf` t && "abandon_calls" `Text.isInfixOf` t) running
    tailCallRefusal (TailCallCheck 1 ["io_slow"] True) @?= Nothing

archiveIdTest :: Assertion
archiveIdTest = do
    archiveSessionId (sidN 1) "req-a" @?= archiveSessionId (sidN 1) "req-a"
    assertBool "per request" (archiveSessionId (sidN 1) "req-a" /= archiveSessionId (sidN 1) "req-b")
    assertBool "per session" (archiveSessionId (sidN 1) "req-a" /= archiveSessionId (sidN 2) "req-a")
    assertBool "not the session" (archiveSessionId (sidN 1) "req-a" /= sidN 1)

thresholdTest :: Assertion
thresholdTest = do
    compactionDue 400 0 399 @?= False
    compactionDue 400 0 400 @?= True
    -- After a failure at 400 bytes, not before the session grew by a tenth.
    nextCompactionFloor 400 @?= 440
    compactionDue 400 440 439 @?= False
    compactionDue 400 440 440 @?= True
    nextCompactionFloor 5 @?= 6
    compactionDue 0 0 1000 @?= False

{- | Feature d0d5d3ab: every tool-response turn records the system prompt and
the whole tool catalogue in its byte usage, and 'sessionTotalBytes' summed
those records as they were. With a 65 KB catalogue a 400 KB trigger fired
after five tool rounds although the request was ~85 KB. A session built the
way 'System.Agents.Session.Step' records turns must count them once.
-}
sessionBytesTest :: Assertion
sessionBytesTest = do
    let sPrompt = SystemPrompt (Text.replicate 500 "p") -- 2000 bytes
        -- 25 tools of about 2.6 KB each, like projectz's toolbox.
        sTools =
            [ SystemTool (V0 (Aeson.object ["name" Aeson..= ("tool_" <> Text.pack (show n)), "description" Aeson..= Text.replicate 2600 "d"]))
            | n <- [1 .. 25 :: Int]
            ]
        overhead = promptAndToolsBytes sPrompt sTools
        query = Just (UserQuery (Text.replicate 50 "q") [])
        first = UserTurn (UserTurnContent sPrompt sTools query [] []) (Just (calculateUserTurnByteUsage sPrompt sTools query []))
        llmResp = LlmResponse Nothing Nothing Aeson.Null Nothing
        -- One tool round: the call, then its answer of `size` characters.
        round_ :: Int -> Int -> [Turn]
        round_ size n =
            let aCall = call ("c" <> Text.pack (show n)) "io_projectz_show" "{}"
                answer = TextResponse (Text.replicate size "r")
             in [ UserTurn (UserTurnContent sPrompt sTools Nothing [(aCall, answer)] []) (Just (calculateUserTurnByteUsage sPrompt sTools Nothing [answer]))
                , LlmTurn (LlmTurnContent llmResp [aCall]) (Just (calculateLlmTurnByteUsage llmResp [aCall]))
                ]
        -- The session after n rounds, newest turn first.
        after size n = Session (concatMap (round_ size) [n, n - 1 .. 1] ++ [first]) (sidN 1) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing
        -- What the turns hold beyond the prompt and catalogue.
        content size n = sum [stepTotalBytes u | t <- (after size n).turns, Just u <- [usageOf t]] - (n + 1) * overhead
        usageOf (UserTurn _ u) = u
        usageOf (LlmTurn _ u) = u
        usageOf (PartialUserTurn _ u) = u
        -- The first round at which a 400 KB trigger fires, checked before each completion.
        firesAt measure size = take 1 [n | n <- [0 .. 15], compactionDue 400_000 0 (measure (after size n))]
        oldSum :: Session -> Int
        oldSum s = sum [stepTotalBytes u | t <- s.turns, Just u <- [usageOf t]]
    assertBool ("the catalogue is about 65 KB: " <> show overhead) (overhead > 60_000 && overhead < 70_000)
    -- The prompt and the catalogue once, plus everything else.
    sessionTotalBytes (after 1000 0) @?= overhead + content 1000 0
    sessionTotalBytes (after 1000 15) @?= overhead + content 1000 15
    -- 15 rounds of 4 KB answers stay far under 400 KB: no compaction at all.
    assertBool (show (sessionTotalBytes (after 1000 15))) (sessionTotalBytes (after 1000 15) < 150_000)
    firesAt sessionTotalBytes 1000 @?= []
    -- The old sum fired at round 5, when the request was ~85 KB.
    firesAt oldSum 1000 @?= [5]
    -- With 40 KB answers the real request nears 400 KB at round 9, and it fires there.
    firesAt sessionTotalBytes 10_000 @?= [9]
    -- A newer user turn with a different catalogue is the one counted.
    let smaller = SystemPrompt "short"
        latest = UserTurn (UserTurnContent smaller [] Nothing [] []) (Just (calculateUserTurnByteUsage smaller [] Nothing []))
        grown = (after 1000 3){turns = latest : (after 1000 3).turns}
    sessionTotalBytes grown @?= sessionTotalBytes (after 1000 3) - overhead + promptAndToolsBytes smaller []

{- | Feature c6a4e262: a message posted to a session makes a user turn with no
byte record, and mail folded into a pending turn leaves that turn's record as
it was. Both are in the next request, so both are counted, once.
-}
postedBytesTest :: Assertion
postedBytesTest = do
    let sPrompt = SystemPrompt "You help."
        sTools = [SystemTool (V0 (Aeson.object ["name" Aeson..= ("tool" :: Text)]))]
        overhead = promptAndToolsBytes sPrompt sTools
        query txt = Just (UserQuery txt [])
        content txt = UserTurnContent sPrompt sTools (query txt) [] []
        recordOf txt = Just (calculateUserTurnByteUsage sPrompt sTools (query txt) [])
        posted txt = UserTurn (content txt) Nothing
        recorded txt = UserTurn (content txt) (recordOf txt)
        llmResp = LlmResponse (Just "ok") Nothing Aeson.Null Nothing
        llmTurn = LlmTurn (LlmTurnContent llmResp []) (Just (calculateLlmTurnByteUsage llmResp []))
        ok = 4 -- "ok" with its quotes, as an answer is counted
        total turns = sessionTotalBytes (Session turns (sidN 1) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing)
        long = Text.replicate 5000 "m"
    total [posted long] @?= overhead + 5000
    total [posted long, llmTurn, posted long] @?= overhead + 5000 + ok + 5000
    total [recorded long, llmTurn, recorded long] @?= total [posted long, llmTurn, posted long]
    -- The bytes sent, not the characters.
    total [posted (Text.replicate 1000 "\233")] @?= overhead + 2000
    -- A turn recorded before a message was folded into it.
    total [UserTurn (content ("first\n\n" <> long)) (recordOf "first")] @?= overhead + 5007

jsonTest :: Assertion
jsonTest = do
    let req = ContinueRequest "r1" (Just "writer") (Just "go") ContinueTailCall True
        bare = ContinueRequest "r2" Nothing Nothing ContinueCompaction False
    Aeson.decode (Aeson.encode (Control (ContinueAs req))) @?= Just (Control (ContinueAs req))
    Aeson.decode (Aeson.encode (ContinueAs bare)) @?= Just (ContinueAs bare)
    sess <- newSessionFromPrompt (sidN 1) (SystemPrompt "sys") [] (UserQuery "hello" [])
    (Aeson.decode (Aeson.encode sess) :: Maybe Session) @?= Just sess
    let continued = sess{continuedFrom = Just (sidN 2)}
    (Aeson.decode (Aeson.encode continued) :: Maybe Session) @?= Just continued
    -- A session stored before the field existed reads with none.
    fmap (.continuedFrom) (Aeson.decode (Aeson.encode sess) :: Maybe Session) @?= Just Nothing
    let archived = archiveOf (sidN 3) continued
    (archived.sessionId, archived.forkedFromSessionId, archived.continuedFrom, archived.turns)
        @?= (sidN 3, Just (sidN 1), Just (sidN 2), sess.turns)

tailCallLostTest :: Assertion
tailCallLostTest = do
    let aCall = call "c1" "io_prompt_agent_writer" "{}"
        plainResult = JsonResponse (tailCallResult "writer" "req-9")
        other = TextResponse "unrelated"
        turn responses = UserTurn (UserTurnContent (SystemPrompt "") [] Nothing responses []) Nothing
        sess responses = Session [turn responses] (sidN 1) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing
        fixedOf :: Session -> [UserToolResponse]
        fixedOf s = [r | UserTurn content _ <- s.turns, (_, r) <- content.userToolResponses]
    fixedOf (markTailCallLost "req-9" "gone" (sess [(aCall, plainResult), (aCall, other)]))
        @?= [TextResponse (tailCallLostMessage "gone"), other]
    -- Another request's result is left alone.
    fixedOf (markTailCallLost "req-1" "gone" (sess [(aCall, plainResult)])) @?= [plainResult]

unansweredTest :: Assertion
unansweredTest = do
    let user q = UserTurn (UserTurnContent (SystemPrompt "") [] (Just (UserQuery q [])) [] []) Nothing
        llm txt = LlmTurn (LlmTurnContent (LlmResponse (Just txt) Nothing Aeson.Null Nothing) []) Nothing
        sess turns = Session turns (sidN 1) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing
    unansweredUserMessage (sess [user "second", llm "one", user "first"]) @?= Just "second"
    unansweredUserMessage (sess [llm "one", user "first"]) @?= Nothing
    nextIsCompletion (sess [user "second", llm "one", user "first"]) @?= True
    nextIsCompletion (sess [user "first"]) @?= False
    nextIsCompletion (sess [llm "one", user "first"]) @?= False
    let request = summaryRequest (Just "KEEP-NAMES") (sess [user "second", llm "one", user "first"])
    assertBool (Text.unpack request) $
        all (`Text.isInfixOf` request) ["KEEP-NAMES", "USER: first\n\nASSISTANT: one\n\nUSER: second"]
    compactionPrompt " S " (Just "second") @?= "Summary of the conversation so far:\nS\n\nThe last message, still to answer:\nsecond"

noSessionTest :: Assertion
noSessionTest = do
    convId <- Base.newConversationId
    let ctx = mkMinimalContext (sidN 1) convId (TurnId UUID.nil) dummyPortal
    refused <- TailCall.requestContinue ctx False (ContinueCall (Just "writer") "go" ContinueTailCall noNarrowing)
    refused @?= Left TailCall.noSessionToContinue
    assertBool "the refusal says why" ("inside its caller's tool call" `Text.isInfixOf` TailCall.noSessionToContinue)

dummyPortal :: ToolPortal
dummyPortal _ _ = pure (ToolResult Aeson.Null 0 "dummy")

compactionConfigTest :: Assertion
compactionConfigTest = do
    let parse txt = Aeson.eitherDecode txt :: Either String Base.CompactionConfig
    parse "{\"trigger\": {\"contextBytes\": 400000}, \"summarizer\": \"self\", \"instructions\": \"Keep paths.\"}"
        @?= Right (Base.CompactionConfig (Just 400000) (Just "self") (Just "Keep paths."))
    parse "{}" @?= Right (Base.CompactionConfig Nothing Nothing Nothing)
    assertBool "zero is refused" (either (const True) (const False) (parse "{\"trigger\": {\"contextBytes\": 0}}"))
    Base.compactionSummarizerSlug (Just (Base.CompactionConfig Nothing (Just "self") Nothing)) @?= Nothing
    Base.compactionSummarizerSlug (Just (Base.CompactionConfig Nothing (Just "reviewer") Nothing)) @?= Just "reviewer"
    Base.compactionSummarizerSlug Nothing @?= Nothing
    node <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 10}}}"
    (Base.compaction node.osNodeConfig >>= (.compactionContextBytes)) @?= Just 10

-------------------------------------------------------------------------------
-- Runner fixtures
-------------------------------------------------------------------------------

slugOf :: OSAgentNode -> Text
slugOf node = Base.slug node.osNodeConfig

tailRef :: HelperRef
tailRef = HelperRef Nothing Base.NarrowingOffered [CallTail] ReportFinal Nothing

detachedRef :: HelperRef
detachedRef = HelperRef Nothing Base.NarrowingOffered [CallDetached] ReportFinal Nothing

-- | The @prompt_agent_\<helper\>@ tool of a caller, with the given reference.
helperTool :: Host -> Text -> OSAgentNode -> HelperRef -> IO ToolRegistration
helperTool host caller helper ref = do
    agentId <- AgentId <$> nextRandom
    pure $ OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps helper caller agentId ref

setTools :: OSAgentNode -> [ToolRegistration] -> IO ()
setTools node tools = atomically $ writeTVar node.osNodeTools tools

call :: Text -> Text -> Text -> LlmToolCall
call callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= args]
            ]

tailCall :: Text -> LlmToolCall
tailCall what = call "call_tail" "io_prompt_agent_writer" ("{\"what\": \"" <> what <> "\"}")

answer :: Text -> IO (LlmResponse, [LlmToolCall])
answer txt = pure (LlmResponse (Just txt) Nothing Aeson.Null Nothing, [])

calls :: [LlmToolCall] -> IO (LlmResponse, [LlmToolCall])
calls cs = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, cs)

promptText :: LlmCompletion -> Text
promptText completion = maybe "" (\(UserQuery q _) -> q) completion.completeQuery

toolResults :: LlmCompletion -> [Text]
toolResults completion = [responseAsText r | (_, r) <- completion.completeToolResponses]

responseAsText :: UserToolResponse -> Text
responseAsText r = case r of
    TextResponse t -> t
    other -> Text.pack (show other)

-- | The n-th completion of one agent (from 1).
nth :: IORef Int -> IO Int
nth ref = atomicModifyIORef' ref (\n -> (n + 1, n + 1))

userTexts :: Session -> [Text]
userTexts sess = [q | UserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.userQuery]]

answers :: Session -> [Text]
answers sess = [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText]]

loaded :: SessionRunner -> SessionId -> IO (Session, SessionMeta)
loaded runner sid = getSession runner sid >>= maybe (assertFailure "session missing") pure

idleWith :: SessionRunner -> SessionId -> (Session -> Bool) -> IO Bool
idleWith runner sid ok = do
    (sess, meta) <- loaded runner sid
    (_, active) <- expectRight =<< awaitRun runner sid 0
    pure (meta.smStatus == StatusIdle && not active && ok sess)

archivesOf :: SessionRunner -> SessionId -> IO [SessionMeta]
archivesOf runner sid = listSessions runner allSessionsQuery{sqParent = Just sid, sqRelation = Just RelationArchive}

{- | A session's events from now on: each run of the returned action gives all
those emitted so far, newest first. It takes them from the subscription itself,
not from what a thread of its own gathered, so an event emitted before the call
is always among them, whatever the load.
-}
collectEvents :: SessionRunner -> SessionId -> IO (IO [EventBody])
collectEvents runner sid = do
    next <- subscribeSTM runner (OneSession sid) Nothing >>= either (const $ assertFailure "no subscription") pure
    seen <- newIORef []
    let drain =
            atomically (fmap Just next `orElse` pure Nothing) >>= \case
                Nothing -> readIORef seen
                Just taken -> do
                    forM_ taken $ \e -> modifyIORef' seen (e.evBody :)
                    drain
    pure drain

continuedReasons :: [EventBody] -> [ContinueReason]
continuedReasons events = [reason | SessionContinued _ _ _ reason <- events]

errorCode :: Either RunnerError a -> Maybe Text
errorCode = either (Just . runnerErrorCode) (const Nothing)

-------------------------------------------------------------------------------
-- Runner tests
-------------------------------------------------------------------------------

tailCallTest :: Assertion
tailCallTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let lead = lead0{osNodeChildren = [writer]}
    gate <- newEmptyMVar
    writerPrompts <- newIORef []
    host <- testHost [lead] $ \node completion ->
        if slugOf node == "writer"
            then modifyIORef' writerPrompts (promptText completion :) >> answer "written"
            else
                if not (null completion.completeToolResponses)
                    then answer "lead-after-call"
                    else readMVar gate >> calls [tailCall "write the report"]
    tool <- helperTool host "lead" writer tailRef
    setTools lead [tool]
    -- A helper that may only be tail-called has no mode argument, and says what the call does.
    map (.propertyKey) tool.declareTool.toolDescriptionParamProperties @?= ["what", "bindings", "with", "as", "abandon_calls"]
    assertBool "says what the call does" ("fresh context" `Text.isInfixOf` tool.declareTool.toolDescriptionText)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "ship it") (Just UntilBlocked)
        let sid = meta.smSessionId
        eventsSoFar <- collectEvents runner sid
        -- Somebody waits on the session before the tail call is made.
        waiter <- async (awaitRun runner sid 30)
        putMVar gate ()
        (final, active) <- expectRight =<< wait waiter
        (final.smSessionId, final.smStatus, active, final.smAgent) @?= (sid, StatusIdle, False, Just "writer")
        (sess, _) <- loaded runner sid
        -- The called agent's answer is the session's answer, in a fresh context.
        answers sess @?= ["written"]
        length sess.turns @?= 2
        Just archiveId <- pure sess.continuedFrom
        [first] <- pure (userTexts sess)
        assertBool (Text.unpack first) $
            ("[continued from session " <> sidText archiveId <> " (agent \"lead\", 3 turns).") `Text.isPrefixOf` first
                && "write the report" `Text.isSuffixOf` first
        readIORef writerPrompts >>= (@?= [first])
        -- The run counts as over a moment before its last event.
        waitUntil $ (\events -> not (null [() | RunStopped _ <- events])) <$> eventsSoFar
        events <- eventsSoFar
        continuedReasons events @?= [ContinueTailCall]
        [(a, f, t) | SessionContinued a f t _ <- events] @?= [(archiveId, Just "lead", Just "writer")]
        assertBool "one run: no stop before the called agent's answer" $ length [() | RunStopped _ <- events] == 1

        -- The archive: the old turns, read-only, hidden from default listings.
        (archive, archiveMeta) <- loaded runner archiveId
        (archiveMeta.smRelation, archiveMeta.smParent, archiveMeta.smAgent) @?= (Just RelationArchive, Just sid, Just "lead")
        (length archive.turns, archive.forkedFromSessionId) @?= (3, Just sid)
        assertBool "the archived conversation ends with the call's result" $
            any ("continued_as" `Text.isInfixOf`) [responseAsText r | UserTurn content _ <- take 1 archive.turns, (_, r) <- content.userToolResponses]
        (errorCode <$> postMessage runner archiveId (message "hello?") (Just UntilBlocked) mempty) >>= (@?= Just "archived")
        (errorCode <$> resume runner archiveId UntilBlocked mempty) >>= (@?= Just "archived")
        (errorCode <$> sendMail runner archiveId Nothing Normal (AgentMessage "psst" Nothing False)) >>= (@?= Just "archived")
        (errorCode <$> continueSession runner archiveId (ContinueParams Nothing (Just "again") mempty False)) >>= (@?= Just "archived")
        hidden <- listSessions runner allSessionsQuery{sqHideArchives = True}
        map (.smSessionId) hidden @?= [sid]
        asked <- listSessions runner allSessionsQuery{sqHideArchives = True, sqRelation = Just RelationArchive}
        map (.smSessionId) asked @?= [archiveId]
        everything <- listSessions runner allSessionsQuery
        length everything @?= 2

        -- A later message goes to the called agent.
        _ <- expectRight =<< postMessage runner sid (message "one more thing") (Just UntilBlocked) mempty
        waitUntil $ idleWith runner sid (\s -> length (answers s) == 2)
        (length <$> readIORef writerPrompts) >>= (@?= 2)

        -- Forking the archive is the undo: a normal session of the first agent.
        fork <- expectRight =<< forkSession runner Nothing archiveId Nothing Nothing
        (fork.smRelation, fork.smParent, fork.smAgent) @?= (Nothing, Nothing, Just "lead")
        _ <- expectRight =<< resume runner fork.smSessionId UntilBlocked mempty
        waitUntil $ idleWith runner fork.smSessionId (\s -> take 1 (answers s) == ["lead-after-call"])
        (errorCode <$> postMessage runner fork.smSessionId (message "and now?") Nothing mempty) >>= (@?= Nothing)

        -- The archive goes with its session.
        _ <- expectRight =<< deleteSession runner sid DeleteForReal
        (isNothing <$> getSession runner archiveId) >>= assertBool "the archive is deleted with its session"

callChildTailTest :: Assertion
callChildTailTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    reviewer0 <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let reviewer = reviewer0{osNodeChildren = [writer]}
        lead = lead0{osNodeChildren = [reviewer]}
    host <- testHost [lead] $ \node completion -> case slugOf node of
        "writer" -> answer "from-writer"
        "reviewer"
            | null completion.completeToolResponses -> calls [tailCall "finish it"]
            | otherwise -> answer "reviewer-after-call"
        _
            | null completion.completeToolResponses -> calls [call "call_reviewer" "io_prompt_agent_reviewer" "{\"what\": \"review\"}"]
            | otherwise -> answer ("lead got: " <> Text.intercalate "|" (toolResults completion))
    setTools reviewer . pure =<< helperTool host "reviewer" writer tailRef
    setTools lead . pure =<< helperTool host "lead" reviewer (Base.plainHelperRef Nothing True)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "ship it") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid (not . null . answers)
        (sess, _) <- loaded runner sid
        -- The caller's tool result is the tail-called agent's answer.
        take 1 (answers sess) @?= ["lead got: from-writer"]
        [child] <- listSessions runner allSessionsQuery{sqParent = Just sid}
        (child.smRelation, child.smAgent) @?= (Just RelationCall, Just "writer")
        (childSess, _) <- loaded runner child.smSessionId
        assertBool "the child has an archive" (isJust childSess.continuedFrom)
        [archive] <- archivesOf runner child.smSessionId
        archive.smAgent @?= Just "reviewer"

mailAcrossSwapTest :: Assertion
mailAcrossSwapTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    reviewer <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let lead = lead0{osNodeChildren = [reviewer, writer]}
    gateLead <- newEmptyMVar
    gateReviewer <- newEmptyMVar
    gateWriter <- newEmptyMVar
    leadCount <- newIORef 0
    writerPrompts <- newIORef []
    host <- testHost [lead] $ \node completion -> case slugOf node of
        "reviewer" -> readMVar gateReviewer >> answer "review-done"
        "writer" -> do
            n <- atomicModifyIORef' writerPrompts (\ps -> (promptText completion : ps, length ps + 1))
            if n == 1 then readMVar gateWriter >> answer "written" else answer "noted"
        _ ->
            nth leadCount >>= \n -> case n of
                1 -> calls [call "call_detached" "io_prompt_agent_reviewer" "{\"what\": \"review it\"}"]
                _ -> readMVar gateLead >> calls [tailCall "take over"]
    reviewerTool <- helperTool host "lead" reviewer detachedRef
    writerTool <- helperTool host "lead" writer tailRef
    setTools lead [reviewerTool, writerTool]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "ship it") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ (== 2) <$> readIORef leadCount
        [helper] <- listSessions runner allSessionsQuery{sqParent = Just sid, sqRelation = Just RelationDetached}
        -- Mail accepted while the lead is about to tail-call: it reaches the new frame.
        _ <- expectRight =<< sendMail runner sid Nothing Normal (AgentMessage "in-flight note" Nothing False)
        putMVar gateLead ()
        waitUntil $ (== 1) . length <$> readIORef writerPrompts
        [first] <- readIORef writerPrompts
        assertBool (Text.unpack first) $
            all
                (`Text.isInfixOf` first)
                [ "take over"
                , "in-flight note"
                , "Live helper sessions: " <> sidText helper.smSessionId <> " (reviewer, running)."
                ]
        -- The helper keeps its parent: its report reaches the called agent.
        putMVar gateReviewer ()
        putMVar gateWriter ()
        waitUntil $ idleWith runner sid (\s -> take 1 (answers s) == ["noted"])
        (sess, final) <- loaded runner sid
        final.smAgent @?= Just "writer"
        assertBool "the report is in the new frame" $ any ("[helper \"reviewer\"" `Text.isInfixOf`) (userTexts sess)
        prompts <- readIORef writerPrompts
        assertBool "the called agent was asked about the report" $ any ("review-done" `Text.isInfixOf`) (take 1 prompts)

crashRecoveryTest :: Assertion
crashRecoveryTest = do
    lead <- testNode "{\"slug\": \"lead\"}"
    host <- testHost [lead] $ \_ completion -> answer ("answer to: " <> promptText completion)
    -- A session with a pending user turn, as a run would have it.
    sid <- withSessionRunner host $ \runner ->
        (.smSessionId) <$> (expectRight =<< createSession runner "lead" (message "first question") Nothing)
    -- The process died after writing the archive and before writing the
    -- session: the request is still unread mail, the session still says it runs.
    Just (sess, meta) <- host.hostBackend.sbLoadMeta sid
    now <- getCurrentTime
    let req = ContinueRequest "crash-1" Nothing (Just "resume here") ContinueApi False
        archiveId = archiveSessionId sid req.crId
        archiveMeta =
            (freshSessionMeta archiveId now)
                { smAgent = Just "lead"
                , smParent = Just sid
                , smRelation = Just RelationArchive
                , smStatus = StatusIdle
                }
    written <- expectRight =<< host.hostBackend.sbCompareAndStore archiveMeta (archiveOf archiveId sess)
    mb <- newDurableMailbox host.hostMail sid
    _ <- expectRight =<< mb.mbSend (Outgoing Nothing False (FromSystem "continue") Normal 0 (Control (ContinueAs req)))
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore meta{smStatus = StatusRunning} sess
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        _ <- expectRight =<< resume runner sid UntilBlocked mempty
        waitUntil $ idleWith runner sid (not . null . answers)
        (after, _) <- loaded runner sid
        -- The swap was redone, onto the archive already written.
        after.continuedFrom @?= Just archiveId
        length after.turns @?= 2
        [first] <- pure (userTexts after)
        assertBool (Text.unpack first) ("resume here" `Text.isSuffixOf` first)
        archives <- archivesOf runner sid
        map (\m -> (m.smSessionId, m.smVersion)) archives @?= [(archiveId, written.smVersion)]
        (archive, _) <- loaded runner archiveId
        userTexts archive @?= ["first question"]

backgroundCallTest :: Assertion
backgroundCallTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    lead0 <-
        testNode $
            "{\"slug\": \"lead\", \"executionMode\": \"asynchronous\", \"asyncYieldStrategy\": {\"tag\": \"yieldOnTimeout\", \"milliseconds\": 20}, "
                <> "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": [{\"tool\": \"io_slow\", \"disposition\": {\"tag\": \"runAsync\"}}]}}"
    let lead = lead0{osNodeChildren = [writer]}
    gate <- newEmptyMVar
    leadCount <- newIORef 0
    refusals <- newIORef []
    host <- testHost [lead] $ \node completion ->
        if slugOf node == "writer"
            then answer "written"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [call "call_slow" "io_slow" "{}"]
                    2 -> calls [tailCall "take over"]
                    3 -> do
                        modifyIORef' refusals (toolResults completion <>)
                        calls [call "call_tail_2" "io_prompt_agent_writer" "{\"what\": \"take over\", \"abandon_calls\": true}"]
                    _ -> answer "unexpected"
    tool <- helperTool host "lead" writer tailRef
    setTools lead [gatedTool gate, tool]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "ship it") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid (\s -> take 1 (answers s) == ["written"])
        (_, final) <- loaded runner sid
        final.smAgent @?= Just "writer"
        refused <- readIORef refusals
        assertBool ("the first tail call is refused, naming the running call: " <> show refused) $
            any (\r -> "still running" `Text.isInfixOf` r && "io_slow" `Text.isInfixOf` r) refused
        (length <$> archivesOf runner sid) >>= (@?= 1)
        readIORef leadCount >>= (@?= 3)

compactByModelTest :: Assertion
compactByModelTest = do
    lead <- testNode "{\"slug\": \"lead\"}"
    leadCount <- newIORef 0
    prompts <- newIORef []
    host <- testHost [lead] $ \_ completion ->
        nth leadCount >>= \n -> case n of
            1 -> calls [call "call_compact" "system_sys_system_info" "{\"capability\": \"compact\", \"summary\": \"S-MODEL: we chose plan B\"}"]
            _ -> modifyIORef' prompts (promptText completion :) >> answer "going on"
    box <-
        either (fail . show) pure
            =<< SystemTools.initializeToolbox
                silent
                Base.SystemToolboxDescription
                    { Base.systemToolboxName = "sys"
                    , Base.systemToolboxDescription = "system"
                    , Base.systemToolboxCapabilities = [Base.SystemToolCompact]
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
    setTools lead =<< either fail pure =<< registerSystemTools box
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "a long story") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid (\s -> take 1 (answers s) == ["going on"])
        (sess, final) <- loaded runner sid
        final.smAgent @?= Just "lead"
        length sess.turns @?= 2
        assertBool "an archive holds the old turns" (isJust sess.continuedFrom)
        [first] <- readIORef prompts
        assertBool (Text.unpack first) $
            "[continued from session " `Text.isPrefixOf` first
                && "Summary of the conversation so far:\nS-MODEL: we chose plan B" `Text.isInfixOf` first
        [archive] <- archivesOf runner sid
        (archiveSess, _) <- loaded runner archive.smSessionId
        userTexts archiveSess @?= ["a long story"]

-- | Whether a completion is a summariser's: no tools, and the conversation in the query.
isSummaryRequest :: LlmCompletion -> Bool
isSummaryRequest completion = "--- conversation ---" `Text.isInfixOf` promptText completion

compactByThresholdTest :: Assertion
compactByThresholdTest = do
    lead <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 1}, \"instructions\": \"KEEP-NAMES\"}}"
    summaryRequests <- newIORef []
    host <- testHost [lead] $ \_ completion ->
        if isSummaryRequest completion
            then modifyIORef' summaryRequests ((promptText completion, length completion.completeTools) :) >> answer "SUM-SELF"
            else answer ("answer to: " <> Text.takeEnd 15 (promptText completion))
    -- The agent has a tool: the summariser must still be asked with none.
    neverOpened <- newEmptyMVar
    setTools lead [gatedTool neverOpened]
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "first question") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid ((== 1) . length . answers)
        -- A session of one turn is never compacted.
        readIORef summaryRequests >>= (@?= []) . map snd
        eventsSoFar <- collectEvents runner sid
        _ <- expectRight =<< postMessage runner sid (message "second question") (Just UntilBlocked) mempty
        waitUntil $ idleWith runner sid (isJust . (.continuedFrom))
        (sess, _) <- loaded runner sid
        [(request, toolCount)] <- readIORef summaryRequests
        toolCount @?= 0
        assertBool (Text.unpack request) $
            all (`Text.isInfixOf` request) ["KEEP-NAMES", "USER: first question", "ASSISTANT: answer to: first question", "USER: second question"]
        length sess.turns @?= 2
        [first] <- pure (userTexts sess)
        assertBool (Text.unpack first) $
            "Summary of the conversation so far:\nSUM-SELF" `Text.isInfixOf` first
                && "The last message, still to answer:\nsecond question" `Text.isSuffixOf` first
        answers sess @?= ["answer to: second question"]
        (continuedReasons <$> eventsSoFar) >>= (@?= [ContinueCompaction])
        [archive] <- archivesOf runner sid
        (archiveSess, _) <- loaded runner archive.smSessionId
        length archiveSess.turns @?= 3

{- | Feature c6a4e262: 4000-byte messages with short answers against a 20000
byte trigger. The fifth message brings the request over it, not an earlier one
(a message counted twice would) nor none at all (messages not counted).
-}
compactByPostedMessagesTest :: Assertion
compactByPostedMessagesTest = do
    lead <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 20000}}}"
    summaries <- newIORef (0 :: Int)
    host <- testHost [lead] $ \_ completion ->
        if isSummaryRequest completion
            then modifyIORef' summaries (+ 1) >> answer "SUM"
            else answer "ok"
    let long n = Text.take 4000 ("message " <> Text.pack (show (n :: Int)) <> " " <> Text.replicate 4000 "m")
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message (long 1)) (Just UntilBlocked)
        let sid = meta.smSessionId
            answered n = waitUntil $ idleWith runner sid ((== n) . length . answers)
            post n = void . expectRight =<< postMessage runner sid (message (long n)) (Just UntilBlocked) mempty
        answered 1
        forM_ [2 .. 4] $ \n -> post n >> answered n
        (before, _) <- loaded runner sid
        readIORef summaries >>= (@?= 0)
        before.continuedFrom @?= Nothing
        post 5
        waitUntil $ idleWith runner sid (isJust . (.continuedFrom))
        readIORef summaries >>= (@?= 1)
        (after, _) <- loaded runner sid
        [first] <- pure (userTexts after)
        assertBool "the last message is kept" (long 5 `Text.isSuffixOf` first)
        -- The new frame is small again: the next message does not compact.
        post 6
        answered 2
        readIORef summaries >>= (@?= 1)

compactByHelperTest :: Assertion
compactByHelperTest = do
    reviewer <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 1}, \"summarizer\": \"reviewer\"}}"
    let lead = lead0{osNodeChildren = [reviewer]}
    host <- testHost [lead] $ \node completion ->
        if slugOf node == "reviewer"
            then answer (if isSummaryRequest completion then "SUM-HELPER" else "not a summary request")
            else answer ("answer to: " <> Text.takeEnd 15 (promptText completion))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "first question") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid ((== 1) . length . answers)
        _ <- expectRight =<< postMessage runner sid (message "second question") (Just UntilBlocked) mempty
        waitUntil $ idleWith runner sid (isJust . (.continuedFrom))
        (sess, _) <- loaded runner sid
        [first] <- pure (userTexts sess)
        assertBool (Text.unpack first) ("SUM-HELPER" `Text.isInfixOf` first && "second question" `Text.isSuffixOf` first)
        -- The summariser ran as a helper call of the session.
        [summariser] <- listSessions runner allSessionsQuery{sqParent = Just sid, sqRelation = Just RelationCall}
        summariser.smAgent @?= Just "reviewer"

compactFailureTest :: Assertion
compactFailureTest = do
    lead <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 1}}}"
    summaryCount <- newIORef 0
    host <- testHost [lead] $ \_ completion ->
        if isSummaryRequest completion
            then nth summaryCount >> answer "   "
            else answer ("answer to: " <> Text.takeEnd 15 (promptText completion))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "first question") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid ((== 1) . length . answers)
        eventsSoFar <- collectEvents runner sid
        _ <- expectRight =<< postMessage runner sid (message "second question") (Just UntilBlocked) mempty
        waitUntil $ idleWith runner sid ((== 2) . length . answers)
        (sess, _) <- loaded runner sid
        -- The run went on uncompacted: nothing archived, the question answered.
        sess.continuedFrom @?= Nothing
        length sess.turns @?= 4
        take 1 (answers sess) @?= ["answer to: second question"]
        (length <$> archivesOf runner sid) >>= (@?= 0)
        readIORef summaryCount >>= (@?= 1)
        events <- eventsSoFar
        assertBool "an event says the compaction was skipped" $ not (null [() | CompactionSkipped _ <- events])

continueByClientTest :: Assertion
continueByClientTest = do
    lead <- testNode "{\"slug\": \"lead\"}"
    writer <- testNode "{\"slug\": \"writer\"}"
    host <- testHost [lead, writer] $ \node completion ->
        if isSummaryRequest completion
            then answer "SUM-USER"
            else answer (slugOf node <> " answers: " <> Text.takeEnd 13 (promptText completion))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "lead" (message "first question") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil $ idleWith runner sid ((== 1) . length . answers)
        eventsSoFar <- collectEvents runner sid

        -- The user asks for a compaction of an idle session.
        _ <- expectRight =<< continueSession runner sid (ContinueParams Nothing Nothing mempty True)
        waitUntil $ idleWith runner sid (\s -> isJust s.continuedFrom && length (answers s) == 1)
        (compacted, compactedMeta) <- loaded runner sid
        compactedMeta.smAgent @?= Just "lead"
        Just firstArchive <- pure compacted.continuedFrom
        [first] <- pure (userTexts compacted)
        assertBool (Text.unpack first) ("Summary of the conversation so far:\nSUM-USER" `Text.isInfixOf` first)

        -- A prompt is required unless compact is set; an unknown agent is refused.
        (errorCode <$> continueSession runner sid (ContinueParams (Just "writer") Nothing mempty False)) >>= (@?= Just "continue_refused")
        (errorCode <$> continueSession runner sid (ContinueParams (Just "nobody") (Just "go") mempty False)) >>= (@?= Just "unknown_agent")

        -- Continue with another agent, in place.
        _ <- expectRight =<< continueSession runner sid (ContinueParams (Just "writer") (Just "take over now") mempty False)
        waitUntil $ idleWith runner sid (\s -> take 1 (answers s) == ["writer answers: take over now"])
        (continued, continuedMeta) <- loaded runner sid
        continuedMeta.smAgent @?= Just "writer"
        length continued.turns @?= 2
        -- Archives chain, newest first.
        Just secondArchive <- pure continued.continuedFrom
        assertBool "a second archive" (secondArchive /= firstArchive)
        (secondSess, _) <- loaded runner secondArchive
        secondSess.continuedFrom @?= Just firstArchive
        (length <$> archivesOf runner sid) >>= (@?= 2)
        (continuedReasons <$> eventsSoFar) >>= (@?= [ContinueApi, ContinueCompaction])

-------------------------------------------------------------------------------
-- agents-exe run (todos/helper-call-modes.md §7.6)
-------------------------------------------------------------------------------

{- | Run a root session the way @agents-exe run@ does ('runRootSession'), with
a scripted LLM and the sessions stored in a temporary directory.
-}
runRoot :: OSAgentNode -> AgentDeps -> Text -> (SessionStore -> SessionId -> Either (LlmTurnContent, Session) Session -> Assertion) -> Assertion
runRoot root deps query check = withSystemTempDirectory "agents-run-tail" $ \dir -> do
    let store = mkSessionStore (dir <> "/") [dir <> "/"]
    convId <- Base.newConversationId
    spawnEnv <- newSpawnEnv store silent NoApiKeysFile
    frame <- newRunFrame root
    let build = buildAgent silent deps RootAgent convId
        env =
            FrameEnv
                { feStore = store
                , feBuildAgent = build
                , feBuildHelper = \helperConv -> buildAgent silent deps RootAgent helperConv
                , feProgress = ignoreSessionProgress
                , feConvId = convId
                , feSpawn = spawnEnv
                , feFrame = frame
                , feMedia = []
                , feOnArchive = \_ _ -> pure ()
                }
    agent <- build root >>= agentSetQuery (UserQuery query [])
    session0 <- Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
    result <- runRootSession env agent session0
    check store session0.sessionId result

runTailCallTest :: Assertion
runTailCallTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let lead = lead0{osNodeChildren = [writer]}
        script node completion
            | slugOf node == "writer" = answer ("written by run: " <> Text.takeEnd 8 (promptText completion))
            | null completion.completeToolResponses = calls [tailCall "write it"]
            | otherwise = answer "lead-after-call"
        deps = (defaultAgentDeps NoApiKeysFile){adCompletion = Just script}
    agentId <- AgentId <$> nextRandom
    setTools lead [OneShotTool.turnAgentRuntimeIntoIOTool silent deps writer "lead" agentId tailRef]
    runRoot lead deps "ship it" $ \store sid result -> case result of
        Right _ -> assertFailure "the run stopped without an answer"
        Left (llmTurn, final) -> do
            -- The called agent's answer is the run's answer, in the same session.
            llmTurn.llmResponse.responseText @?= Just "written by run: write it"
            final.sessionId @?= sid
            length final.turns @?= 2
            Just archiveId <- pure final.continuedFrom
            [first] <- pure (userTexts final)
            assertBool (Text.unpack first) $
                ("[continued from session " <> sidText archiveId <> " (agent \"lead\", 3 turns).") `Text.isPrefixOf` first
            Just archive <- readSession store (sessionIdToConversationId archiveId)
            (length archive.turns, archive.forkedFromSessionId) @?= (3, Just sid)
            assertBool "the archive holds the first message" $ any ("ship it" `Text.isSuffixOf`) (userTexts archive)

runCompactionTest :: Assertion
runCompactionTest = do
    lead <- testNode "{\"slug\": \"lead\", \"compaction\": {\"trigger\": {\"contextBytes\": 1}}}"
    count <- newIORef 0
    let script _ completion
            | isSummaryRequest completion = answer "SUM-RUN"
            | otherwise =
                nth count >>= \n -> case n of
                    1 -> calls [call "call_slow" "io_slow" "{}"]
                    _ -> answer ("after: " <> promptText completion)
        deps = (defaultAgentDeps NoApiKeysFile){adCompletion = Just script}
    opened <- newEmptyMVar
    putMVar opened ()
    setTools lead [gatedTool opened]
    runRoot lead deps "do the slow thing" $ \store sid result -> case result of
        Right _ -> assertFailure "the run stopped without an answer"
        Left (llmTurn, final) -> do
            Just archiveId <- pure final.continuedFrom
            length final.turns @?= 2
            assertBool (show llmTurn.llmResponse.responseText) $
                maybe False ("Summary of the conversation so far:\nSUM-RUN" `Text.isInfixOf`) llmTurn.llmResponse.responseText
            Just archive <- readSession store (sessionIdToConversationId archiveId)
            (length archive.turns, archive.forkedFromSessionId) @?= (3, Just sid)

runInToolRefusedTest :: Assertion
runInToolRefusedTest = do
    writer <- testNode "{\"slug\": \"writer\"}"
    reviewer0 <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let reviewer = reviewer0{osNodeChildren = [writer]}
        lead = lead0{osNodeChildren = [reviewer]}
        script node completion = case slugOf node of
            "writer" -> answer "never asked"
            "reviewer"
                | null completion.completeToolResponses -> calls [tailCall "finish it"]
                | otherwise -> answer ("reviewer saw: " <> Text.intercalate "|" (toolResults completion))
            _
                | null completion.completeToolResponses -> calls [call "call_reviewer" "io_prompt_agent_reviewer" "{\"what\": \"review\"}"]
                | otherwise -> answer (Text.intercalate "|" (toolResults completion))
        deps = (defaultAgentDeps NoApiKeysFile){adCompletion = Just script}
    agentId <- AgentId <$> nextRandom
    setTools reviewer [OneShotTool.turnAgentRuntimeIntoIOTool silent deps writer "reviewer" agentId tailRef]
    setTools lead [OneShotTool.turnAgentRuntimeIntoIOTool silent deps reviewer "lead" agentId (Base.plainHelperRef Nothing True)]
    runRoot lead deps "ship it" $ \_ _ result -> case result of
        Right _ -> assertFailure "the run stopped without an answer"
        Left (llmTurn, final) -> do
            final.continuedFrom @?= Nothing
            assertBool (show llmTurn.llmResponse.responseText) $
                maybe False (\t -> "reviewer saw: " `Text.isPrefixOf` t && "inside its caller's tool call" `Text.isInfixOf` t) llmTurn.llmResponse.responseText
