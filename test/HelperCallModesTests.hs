{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Helper call modes, Delivery 1 (@todos/helper-call-modes.md@): detached
helpers end to end. Unit tests for the pieces, then runner tests with a
scripted LLM on SQLite.
-}
module HelperCallModesTests (tests) where

import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, writeTVar)
import Control.Monad (void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson (Pair)
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import Data.UUID.V4 (nextRandom)
import Database.SQLite.Simple (Only (..), execute, execute_, open, query_)
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import RunnerTests (expectRight, gatedTool, message, testHost, waitUntil)
import System.Agents.AgentFactory
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..), HelperRef (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (runnerErrorCode)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Mailbox (MailboxInfo (..), Mailbox (..), newInMemoryMailbox, newMailRouter)
import System.Agents.Session.Step (renderMailEnvelope)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.ToolRegistration (ToolRegistration (..), registerLuaTool)
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..))
import System.Agents.Tools.Context (ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.Context as Ctx
import qualified System.Agents.Tools.Helpers as Helpers
import qualified System.Agents.Tools.LuaToolbox as LuaTools
import System.Agents.Tools.SystemToolbox.ToolCallStatus (waitForCallsOrMail)
import qualified System.Agents.Tools.SystemToolbox.Mail as Mail
import System.Agents.Tools.SystemToolbox.Types (QueryError (..), SendMessageParams (..), WaitParams (..))

tests :: TestTree
tests =
    testGroup
        "Helper call modes (detached helpers)"
        [ testGroup
            "units"
            [ testCase "senderWakeKindIn tells a parent from a child from a peer" wakeKindLineageTest
            , testCase "call-modes parses, refuses an empty list and an unknown mode" callModesParserTest
            , testCase "a helper's call modes: reference, then helperCallModes, then return" resolveCallModesTest
            , testCase "the tool schema is unchanged for [return], and gains mode for a choice" toolSchemaTest
            , testCase "a HelperReport renders with its header and round-trips as JSON" helperReportRenderTest
            , testCase "a long answer is cut at 16 KiB with a pointer to the rest" helperReportTruncationTest
            , testCase "hops are one past the agent mail folded since the last user message" runMailHopsTest
            , testCase "a detached helper may write to and interrupt its parent only" messageParentPermissionTest
            , testCase "the relation is part of the session JSON; a parent with none reads as call" relationJsonTest
            , testCase "a database from before gets the relation columns; old rows read as before" sqliteMigrationTest
            ]
        , testGroup
            "runner"
            [ testCase "a detached call returns at once; the report wakes the idle parent; its answer wakes the child" detachedExchangeTest
            , testCase "a helper's interrupt reaches a parent inside wait, and a parent's reaches an idle helper" interruptBothWaysTest
            , testCase "helpers list, status and stop work on the caller's own detached helpers" helpersOpsTest
            , testCase "cancelling the parent's run leaves its detached helper running" parentCancelKeepsChildTest
            , testCase "deleting a parent is refused while a detached helper runs, unless cancel_running" deleteCancelRunningTest
            , testCase "a detached helper can be deleted while its parent runs" deleteDetachedUnderRunningParentTest
            , testCase "maxDetachedHelpers bounds the live detached helpers of a session" detachedLimitTest
            , testCase "report: none sends nothing to the parent" reportNoneTest
            , testCase "after a restart a narrowed helper is rebuilt with its stored narrowing" narrowingRestoredTest
            , testCase "after a restart a helper that lost a secret narrowing fails with narrowing_lost" narrowingLostTest
            , testCase "spawn-session takes the detached path: header, relation, report" spawnSessionDetachedTest
            , testCase "listing filters on the relation" relationFilterTest
            , testCase "agent files: call-modes gives the mode argument, helpers and message_parent" agentFilesTest
            ]
        , testGroup
            "from a Lua script (tools.call)"
            [ testCase "a script's wait refuses to outlast the script's deadline" luaWaitDeadlineUnitTest
            , testCase "detached prompt_agent, helpers list, wait and send; a tool off AllowedTools is refused" luaDetachedHelpersTest
            , testCase "a detached helper's script writes to its parent with io_message_parent" luaMessageParentTest
            ]
        ]

-------------------------------------------------------------------------------
-- Units
-------------------------------------------------------------------------------

sidN :: Int -> SessionId
sidN n = SessionId (UUID.fromWords 0 0 0 (fromIntegral n))

wakeKindLineageTest :: Assertion
wakeKindLineageTest = do
    let parent = sidN 1
        child = sidN 2
        grandchild = sidN 3
        other = sidN 9
        from s = FromSession s Nothing
    -- The parent writes to its child.
    senderWakeKindIn (MailLineage child (Just parent) Nothing) (from parent) @?= WakeOnParent
    -- The child writes to its parent.
    senderWakeKindIn (MailLineage parent Nothing (Just parent)) (from child) @?= WakeOnChild
    -- A grandchild is not a child, a sibling is a peer, a stranger too.
    senderWakeKindIn (MailLineage parent Nothing (Just child)) (from grandchild) @?= WakeOnPeer
    senderWakeKindIn (MailLineage child (Just parent) (Just parent)) (from other) @?= WakeOnPeer
    senderWakeKindIn (MailLineage child (Just parent) Nothing) (from other) @?= WakeOnPeer
    -- Other senders keep their kind, and the default wakeOn has parent and child, not peer.
    senderWakeKindIn (MailLineage child (Just parent) Nothing) (FromUser Nothing) @?= WakeOnUser
    senderWakeKindIn (MailLineage child (Just parent) Nothing) (FromSystem "timer") @?= WakeOnTool
    assertBool "default wakeOn" (WakeOnParent `elem` defaultWakeOn && WakeOnChild `elem` defaultWakeOn && WakeOnPeer `notElem` defaultWakeOn)

callModesParserTest :: Assertion
callModesParserTest = do
    let decodeRef :: LBS8.ByteString -> Either String Base.ExtraAgentRef
        decodeRef = Aeson.eitherDecode
    ref <- either assertFailure pure $ decodeRef "{\"slug\": \"reviewer\", \"path\": \"reviewer.json\", \"call-modes\": [\"return\", \"detached\"], \"report\": \"none\"}"
    ref.extraAgentCallModes @?= Just [CallReturn, CallDetached]
    ref.extraAgentReport @?= Just ReportNone
    -- Round trip, and the keys stay absent when unset.
    Aeson.decode (Aeson.encode ref) @?= Just ref
    plain <- either assertFailure pure $ decodeRef "{\"slug\": \"reviewer\", \"path\": \"reviewer.json\"}"
    plain.extraAgentCallModes @?= Nothing
    assertBool "no call-modes key" (not ("call-modes" `Text.isInfixOf` Text.pack (LBS8.unpack (Aeson.encode plain))))
    tailOnly <- either assertFailure pure $ decodeRef "{\"slug\": \"writer\", \"path\": \"w.json\", \"call-modes\": [\"tail\"]}"
    tailOnly.extraAgentCallModes @?= Just [CallTail]
    assertBool "an empty list is refused" (either (const True) (const False) (decodeRef "{\"slug\": \"r\", \"path\": \"r.json\", \"call-modes\": []}"))
    assertBool "an unknown mode is refused" (either (const True) (const False) (decodeRef "{\"slug\": \"r\", \"path\": \"r.json\", \"call-modes\": [\"fork\"]}"))

resolveCallModesTest :: Assertion
resolveCallModesTest = do
    Base.resolveCallModes Nothing Nothing @?= [CallReturn]
    Base.resolveCallModes Nothing (Just [CallDetached, CallReturn]) @?= [CallDetached, CallReturn]
    Base.resolveCallModes (Just [CallReturn]) (Just [CallDetached]) @?= [CallReturn]
    Base.resolveCallModes (Just []) (Just [CallDetached]) @?= [CallDetached]

toolSchemaTest :: Assertion
toolSchemaTest = do
    reviewer <- testNode "{\"slug\": \"reviewer\"}"
    agentId <- AgentId <$> nextRandom
    let tool ref = OneShotTool.turnAgentRuntimeIntoIOTool silent (defaultAgentDeps NoApiKeysFile) reviewer "lead" agentId ref
        keys :: ToolRegistration -> [Text]
        keys reg = map (.propertyKey) reg.declareTool.toolDescriptionParamProperties
        plain = tool (Base.plainHelperRef Nothing True)
        choice = tool (HelperRef Nothing Base.NarrowingOffered [CallReturn, CallDetached] ReportFinal Nothing)
        single = tool (HelperRef Nothing Base.NarrowingOffered [CallDetached] ReportFinal Nothing)
    -- Exactly the schema of before call modes.
    keys plain @?= ["what", "bindings", "with", "as"]
    -- The model knows what the helper is for, from its announce.
    plain.declareTool.toolDescriptionText @?= "asks a prompt to the expert agent: reviewer - a test agent"
    keys choice @?= ["what", "bindings", "with", "as", "mode"]
    [p.propertyType | p <- choice.declareTool.toolDescriptionParamProperties, p.propertyKey == "mode"] @?= [EnumParamType ["return", "detached"]]
    -- One allowed mode: nothing to choose, no argument.
    keys single @?= ["what", "bindings", "with", "as"]
    assertBool "says what the one mode does" ("detached" `Text.isInfixOf` single.declareTool.toolDescriptionText)

reportEnvelope :: SessionId -> SessionStatus -> Maybe Text -> Int -> IO Envelope
reportEnvelope child status answer hops = do
    now <- getCurrentTime
    mid <- newMessageId
    pure $ Envelope mid 1 False (FromSession child (Just "reviewer")) Normal hops now (HelperReport child status answer)

helperReportRenderTest :: Assertion
helperReportRenderTest = do
    let child = sidN 7
    e <- reportEnvelope child StatusIdle (Just "The migration drops an index.") 0
    renderMailEnvelope e
        @?= "[helper \"reviewer\" (session 00000000-0000-0000-0000-000000000007) stopped: idle]\nThe migration drops an index."
    failed <- reportEnvelope child StatusFailed (Just "narrowing_lost") 0
    assertBool "a failure carries its detail" ("stopped: failed]\nnarrowing_lost" `Text.isInfixOf` renderMailEnvelope failed)
    stopped <- reportEnvelope child StatusReady Nothing 0
    renderMailEnvelope stopped @?= "[helper \"reviewer\" (session 00000000-0000-0000-0000-000000000007) stopped: ready]"
    Aeson.decode (Aeson.encode e) @?= Just e
    Aeson.decode (Aeson.encode stopped.envBody) @?= Just stopped.envBody

helperReportTruncationTest :: Assertion
helperReportTruncationTest = do
    let child = sidN 7
        long = Text.replicate 20_000 "x"
        cut = truncateHelperAnswer child long
    truncateHelperAnswer child "short" @?= "short"
    assertBool "kept 16 KiB" (Text.replicate (16 * 1024) "x" `Text.isPrefixOf` cut)
    assertBool "not the whole answer" (Text.length cut < Text.length long)
    assertBool "says how to read the rest" ("00000000-0000-0000-0000-000000000007" `Text.isInfixOf` cut && "read the rest" `Text.isInfixOf` cut)

runMailHopsTest :: Assertion
runMailHopsTest = do
    let child = sidN 7
    report2 <- reportEnvelope child StatusIdle (Just "a") 2
    report5 <- reportEnvelope child StatusIdle (Just "b") 5
    now <- getCurrentTime
    mid <- newMessageId
    let userMail = Envelope mid 9 False (FromUser Nothing) Normal 0 now (UserMessage (UserQuery "hello" []))
        userTurn mail = UserTurn (UserTurnContent (SystemPrompt "") [] (Just (UserQuery "q" [])) [] mail) Nothing
        llmTurn = LlmTurn (LlmTurnContent (LlmResponse (Just "ok") Nothing Aeson.Null Nothing) []) Nothing
        session turns = Session turns (sidN 1) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing
    -- Newest first. A plain user message: fresh mail.
    runMailHops (session [userTurn []]) @?= 0
    runMailHops (session []) @?= 0
    -- Agent mail folded since: one more than the highest.
    runMailHops (session [llmTurn, userTurn [report2], llmTurn, userTurn []]) @?= 3
    runMailHops (session [userTurn [report5], llmTurn, userTurn [report2], llmTurn, userTurn []]) @?= 6
    -- A user message resets the count; older agent mail no longer matters.
    runMailHops (session [llmTurn, userTurn [], llmTurn, userTurn [report5]]) @?= 0
    runMailHops (session [llmTurn, userTurn [userMail], llmTurn, userTurn [report5]]) @?= 0

{- | The lineage grandparent <- parent <- {helper, sibling}; the helper's own
scopes are the narrowest there are.
-}
messageParentPermissionTest :: Assertion
messageParentPermissionTest = do
    router <- newMailRouter
    let grandparent = sidN 1
        parent = sidN 2
        helper = sidN 3
        sibling = sidN 4
        info up rel = MailboxInfo (Just "agent") up "running" MailScopeOwn MailScopeOwn rel
    boxes <- mapM (const newInMemoryMailbox) [grandparent, parent, helper, sibling]
    let [gpBox, parentBox, _, siblingBox] = boxes
    sequence_
        [ void (router.mrRegister s i b)
        | (s, i, b) <-
            zip3
                [grandparent, parent, helper, sibling]
                [info Nothing Nothing, info (Just grandparent) (Just RelationCall), info (Just parent) (Just RelationDetached), info (Just parent) (Just RelationDetached)]
                boxes
        ]
    turnId <- newTurnId
    let ctx = (mkMinimalContext helper (sessionIdToConversationId helper) turnId dummyPortal){Ctx.ctxMailRouter = Just router, Ctx.ctxRunMailHops = 4}
        send to = SendMessageParams (sessionIdText' to) "a question" Nothing True True
        unread :: Mailbox -> IO [Envelope]
        unread box = atomically (box.mbUnread 0)
    -- message_parent's policy: allowed whatever the scopes say, interrupt included,
    -- stamped with the hops of the helper's run.
    _ <- expectRight =<< Mail.sendMessageWith Mail.ToParentSend ctx (send parent)
    [toParent] <- unread parentBox
    toParent.envPriority @?= Interrupt
    toParent.envHops @?= 4
    toParent.envFrom @?= FromSession helper (Just "agent")
    -- send-message stays under the scopes: no grandparent, no sibling, and no
    -- way up to the parent either.
    mapM_
        ( \to -> do
            refused <- Mail.sendMessageToSession ctx (send to)
            assertBool ("refused for " <> show to) (either (const True) (const False) refused)
        )
        [grandparent, sibling, parent]
    unread gpBox >>= \es -> length es @?= 0
    unread siblingBox >>= \es -> length es @?= 0
    -- A parent's send to its helper is allowed; its interrupt follows its
    -- interruptScope ("own" here: sent as normal mail).
    let parentCtx = (mkMinimalContext parent (sessionIdToConversationId parent) turnId dummyPortal){Ctx.ctxMailRouter = Just router}
    _ <- expectRight =<< Mail.sendMessageWith Mail.ToHelperSend parentCtx (send sibling)
    [toHelper] <- unread siblingBox
    toHelper.envPriority @?= Normal
  where
    sessionIdText' (SessionId uuid) = UUID.toText uuid

dummyPortal :: ToolPortal
dummyPortal _ _ = pure (ToolResult Aeson.Null 0 "dummy")

relationJsonTest :: Assertion
relationJsonTest = do
    now <- getCurrentTime
    let root = freshSessionMeta (sidN 1) now
        legacyChild = root{smSessionId = sidN 2, smParent = Just (sidN 1)}
        detached = legacyChild{smRelation = Just RelationDetached, smHelperCall = Just (HelperCallInfo [] [] (Map.fromList [("tenant", Aeson.String "acme")]) False ReportFinal Nothing NoNarrow)}
        field key meta = case Aeson.toJSON meta of
            Aeson.Object o -> Aeson.decode (Aeson.encode o) >>= \(m :: Map.Map Text Aeson.Value) -> Map.lookup key m
            _ -> Nothing
    field "relation" root @?= Nothing
    field "relation" legacyChild @?= Just (Aeson.String "call")
    field "relation" detached @?= Just (Aeson.String "detached")
    -- What the helper call added is never serialized to a client.
    field "helper_call" detached @?= Nothing
    fmap (.smRelation) (Aeson.decode (Aeson.encode detached) :: Maybe SessionMeta) @?= Just (Just RelationDetached)
    Aeson.decode (Aeson.encode DeleteCancellingRuns) @?= Just DeleteCancellingRuns
    Aeson.encode DeleteCancellingRuns @?= "\"delete_cancel_running\""
    -- The listing filter travels in the query.
    Aeson.decode (Aeson.encode allSessionsQuery{sqRelation = Just RelationDetached}) @?= Just allSessionsQuery{sqRelation = Just RelationDetached}

{- | A @sessions@ table as migration 6 left it, with a root and a child
stored: the new migration adds the columns, the rows read back with no
relation, and a child with none is a @call@ child for the filter.
-}
sqliteMigrationTest :: Assertion
sqliteMigrationTest = do
    conn <- open ":memory:"
    execute_ conn "CREATE TABLE schema_migrations (component TEXT NOT NULL, version INTEGER NOT NULL, applied_at TIMESTAMP NOT NULL, PRIMARY KEY (component, version))"
    execute_
        conn
        "CREATE TABLE sessions (session_id TEXT PRIMARY KEY, created_at TIMESTAMP NOT NULL, updated_at TIMESTAMP NOT NULL, json TEXT NOT NULL, \
        \agent_slug TEXT, parent_session_id TEXT, owner TEXT, status TEXT NOT NULL DEFAULT 'ready', status_detail TEXT, version INTEGER NOT NULL DEFAULT 0, \
        \params TEXT NOT NULL DEFAULT '{}', security TEXT NOT NULL DEFAULT '{}', tools TEXT NOT NULL DEFAULT '[]')"
    now <- getCurrentTime
    mapM_ (\v -> execute conn "INSERT INTO schema_migrations (component, version, applied_at) VALUES ('sessions', ?, ?)" (v :: Int, now)) [1 .. 6]
    let rootSid = sidN 1
        childSid = sidN 2
    rootSess <- newSessionFromPrompt rootSid (SystemPrompt "sys") [] (UserQuery "hello" [])
    childSess <- newSessionFromPrompt childSid (SystemPrompt "sys") [] (UserQuery "help" [])
    let insert sid sess parent =
            execute
                conn
                "INSERT INTO sessions (session_id, created_at, updated_at, json, agent_slug, parent_session_id, status, version) VALUES (?, ?, ?, ?, 'test-agent', ?, 'ready', 1)"
                (UUID.toText (unSid sid), now, now, Text.pack (LBS8.unpack (Aeson.encode (sess :: Session))), fmap (UUID.toText . unSid) parent)
    insert rootSid rootSess Nothing
    insert childSid childSess (Just rootSid)
    backend <- mkSqliteSessionStore conn
    versions <- query_ conn "SELECT version FROM schema_migrations WHERE component = 'sessions' ORDER BY version" :: IO [Only Int]
    map fromOnly versions @?= [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]
    Just (_, rootMeta) <- backend.sbLoadMeta rootSid
    Just (_, childMeta) <- backend.sbLoadMeta childSid
    (rootMeta.smRelation, rootMeta.smHelperCall) @?= (Nothing, Nothing)
    (childMeta.smRelation, childMeta.smParent) @?= (Nothing, Just rootSid)
    effectiveRelation childMeta @?= Just RelationCall
    calls <- backend.sbQuery allSessionsQuery{sqRelation = Just RelationCall}
    map (.smSessionId) calls @?= [childSid]
    detached <- backend.sbQuery allSessionsQuery{sqRelation = Just RelationDetached}
    length detached @?= 0
    -- A new write records the relation and what the call added.
    let call = HelperCallInfo [] [] (Map.fromList [("tenant", Aeson.String "acme")]) True ReportNone Nothing NoNarrow
    _ <- expectRight =<< backend.sbCompareAndStore childMeta{smRelation = Just RelationDetached, smHelperCall = Just call} childSess
    Just (_, rewritten) <- backend.sbLoadMeta childSid
    (rewritten.smRelation, rewritten.smHelperCall) @?= (Just RelationDetached, Just call)
    backend.sbQuery allSessionsQuery{sqRelation = Just RelationDetached} >>= \ms -> map (.smSessionId) ms @?= [childSid]
  where
    unSid (SessionId uuid) = uuid

-------------------------------------------------------------------------------
-- Runner fixtures
-------------------------------------------------------------------------------

{- | A @lead@ agent with a @reviewer@ helper declared below it, wired the way
'System.Agents.AgentTree' wires a helper that may be called detached: its
@prompt_agent_reviewer@ tool with the given reference, and @helpers@.
-}
data Pair = Pair
    { pLead :: OSAgentNode
    , pReviewer :: OSAgentNode
    }

mkPair :: String -> String -> IO Pair
mkPair leadFields reviewerFields = do
    reviewer <- testNode ("{\"slug\": \"reviewer\"" <> reviewerFields <> "}")
    lead0 <- testNode ("{\"slug\": \"lead\"" <> leadFields <> "}")
    pure $ Pair lead0{osNodeChildren = [reviewer]} reviewer

wire :: Host -> Pair -> HelperRef -> [ToolRegistration] -> IO ()
wire host pair ref extra = do
    agentId <- AgentId <$> nextRandom
    atomically $
        writeTVar pair.pLead.osNodeTools $
            [ OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps pair.pReviewer "lead" agentId ref
            , Helpers.helpersTool
            ]
                <> extra

detachedRef :: HelperRef
detachedRef = HelperRef Nothing Base.NarrowingOffered [CallReturn, CallDetached] ReportFinal Nothing

isReviewer :: OSAgentNode -> Bool
isReviewer node = Base.slug node.osNodeConfig == "reviewer"

call :: Text -> Text -> Text -> LlmToolCall
call callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= args]
            ]

detachedCall :: LlmToolCall
detachedCall = call "call_detached" "io_prompt_agent_reviewer" "{\"what\": \"review the migration\", \"mode\": \"detached\"}"

answer :: Text -> IO (LlmResponse, [LlmToolCall])
answer txt = pure (LlmResponse (Just txt) Nothing Aeson.Null Nothing, [])

calls :: [LlmToolCall] -> IO (LlmResponse, [LlmToolCall])
calls cs = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, cs)

promptText :: LlmCompletion -> Text
promptText completion = maybe "" (\(UserQuery q _) -> q) completion.completeQuery

-- | The n-th completion of one agent (from 1).
nth :: IORef Int -> IO Int
nth ref = atomicModifyIORef' ref (\n -> (n + 1, n + 1))

-- | The session id a 'HelperReport' header, or a detached call's result, names.
sessionIn :: Text -> Maybe Text
sessionIn txt = case Text.breakOn "(session " txt of
    (_, rest) | not (Text.null rest) -> Just (Text.takeWhile (/= ')') (Text.drop 9 rest))
    _ -> Nothing

userTexts :: Session -> [Text]
userTexts sess =
    [q | UserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.userQuery]]
        <> [q | PartialUserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.pUserQuery]]

answers :: Session -> [Text]
answers sess = [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText]]

folded :: Session -> [Envelope]
folded sess =
    concat ([content.userMail | UserTurn content _ <- sess.turns] <> [content.pUserMail | PartialUserTurn content _ <- sess.turns])

childrenOf :: SessionRunner -> SessionId -> IO [SessionMeta]
childrenOf runner sid = listSessions runner allSessionsQuery{sqParent = Just sid}

loaded :: SessionRunner -> SessionId -> IO (Session, SessionMeta)
loaded runner sid = getSession runner sid >>= maybe (assertFailure "session missing") pure

idleWith :: SessionRunner -> SessionId -> (Session -> Bool) -> IO Bool
idleWith runner sid ok = do
    (sess, meta) <- loaded runner sid
    (_, active) <- expectRight =<< awaitRun runner sid 0
    pure (meta.smStatus == StatusIdle && not active && ok sess)

-------------------------------------------------------------------------------
-- Runner tests
-------------------------------------------------------------------------------

detachedExchangeTest :: Assertion
detachedExchangeTest = do
    pair <- mkPair "" ""
    gate1 <- newEmptyMVar
    gate2 <- newEmptyMVar
    reviewerCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then
                nth reviewerCount >>= \n -> case n of
                    1 -> readMVar gate1 >> answer "report-1: the migration drops an index"
                    _ -> readMVar gate2 >> answer "report-2: fixed"
            else
                if not (null completion.completeToolResponses)
                    then answer "ok"
                    else case promptText completion of
                        q
                            | "report-2" `Text.isInfixOf` q -> answer "all done"
                            | "[helper" `Text.isInfixOf` q
                            , Just child <- sessionIn q ->
                                calls [call "call_send" "io_helpers" ("{\"op\": \"send\", \"session\": \"" <> child <> "\", \"text\": \"thanks, please fix it\"}")]
                            | otherwise -> calls [detachedCall]
    wire host pair detachedRef []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "ship the migration") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        -- The call returned at once: the lead ends its turn while the helper
        -- has not answered anything yet.
        (afterCall, active) <- expectRight =<< awaitRun runner lead 5
        (afterCall.smStatus, active) @?= (StatusIdle, False)
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        childMeta.smRelation @?= Just RelationDetached
        childMeta.smAgent @?= Just "reviewer"
        (leadSess0, _) <- loaded runner lead
        [result] <- pure [r | UserTurn content _ <- leadSess0.turns, (_, TextResponse r) <- content.userToolResponses]
        assertBool ("the call's result names the mode and the session: " <> show result) $
            "\"mode\":\"detached\"" `Text.isInfixOf` result && UUID.toText (unSid child) `Text.isInfixOf` result
        (_, childRunning) <- expectRight =<< awaitRun runner child 0
        childRunning @?= True

        -- The helper answers: its report starts a run on the idle lead, which
        -- writes back with helpers send, which wakes the idle helper.
        putMVar gate1 ()
        waitUntil $ idleWith runner lead (\s -> any ("report-1" `Text.isInfixOf`) (userTexts s) && "ok" `elem` take 1 (answers s) && length (answers s) >= 2)
        (leadSess1, _) <- loaded runner lead
        assertBool "the report renders with the helper's header" $
            any (("[helper \"reviewer\" (session " <> UUID.toText (unSid child) <> ") stopped: idle]\nreport-1") `Text.isInfixOf`) (userTexts leadSess1)
        [report1] <- pure [e | e <- folded leadSess1, HelperReport{} <- [e.envBody]]
        report1.envFrom @?= FromSession child (Just "reviewer")
        report1.envHops @?= 0

        putMVar gate2 ()
        waitUntil $ idleWith runner lead (\s -> take 1 (answers s) == ["all done"])
        waitUntil $ idleWith runner child (\s -> take 1 (answers s) == ["report-2: fixed"])
        (childSess, _) <- loaded runner child
        let childTexts = userTexts childSess
        assertBool ("the helper's first message has the header: " <> show childTexts) $
            any (\t -> "[detached helper session " `Text.isPrefixOf` t && "review the migration" `Text.isSuffixOf` t && "io_message_parent" `Text.isInfixOf` t) childTexts
        assertBool "the lead's mail is the helper's next message" $ any ("thanks, please fix it" `Text.isInfixOf`) childTexts
        -- Hops grow along the exchange: the lead's answer to a report, then the report that follows.
        [fromLead] <- pure [e | e <- folded childSess, AgentMessage{} <- [e.envBody]]
        fromLead.envFrom @?= FromSession lead (Just "lead")
        fromLead.envHops @?= 1
        (leadSess2, _) <- loaded runner lead
        [e.envHops | e <- folded leadSess2, HelperReport{} <- [e.envBody]] @?= [2, 0]
  where
    unSid (SessionId uuid) = uuid

interruptBothWaysTest :: Assertion
interruptBothWaysTest = do
    pair <- mkPair "" ""
    gate <- newEmptyMVar
    childVar <- newEmptyMVar
    reviewerCount <- newIORef 0
    leadCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then
                if not (null completion.completeToolResponses)
                    then answer "asked"
                    else
                        nth reviewerCount >>= \n -> case n of
                            -- Its first completion waits until the lead is inside wait.
                            1 -> readMVar gate >> calls [call "call_ask" "io_message_parent" "{\"text\": \"which database?\", \"expects_reply\": true, \"interrupt\": true}"]
                            _ -> answer "noted"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [call "call_wait" "io_helpers" "{\"op\": \"wait\", \"timeout_seconds\": 20}"]
                    3 -> do
                        child <- readMVar childVar
                        calls [call "call_send" "io_helpers" ("{\"op\": \"send\", \"session\": \"" <> child <> "\", \"text\": \"postgres\", \"interrupt\": true}")]
                    _ -> answer "ok"
    wire host pair detachedRef []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        waitUntil $ not . null <$> childrenOf runner lead
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        putMVar childVar (case child of SessionId uuid -> UUID.toText uuid)
        -- The lead is inside wait when the helper's interrupt arrives: wait
        -- returns on it, and the lead reads the question.
        putMVar gate ()
        waitUntil $ idleWith runner lead (\s -> any ("which database?" `Text.isInfixOf`) (userTexts s <> waitResults s))
        (leadSess, _) <- loaded runner lead
        assertBool "wait was woken by mail" $ any ("\"woken_by\":\"mail\"" `Text.isInfixOf`) (waitResults leadSess)
        [question] <- pure [e | e <- folded leadSess, AgentMessage{} <- [e.envBody]]
        question.envPriority @?= Interrupt
        question.envFrom @?= FromSession child (Just "reviewer")
        assertBool "rendered as an interrupt that expects a reply" $
            any (\t -> ", expects reply, interrupt]" `Text.isInfixOf` t) (userTexts leadSess <> waitResults leadSess)
        -- The lead's interrupt reaches the helper: folded into the run it is
        -- in, or, when it is idle by then, starting one.
        waitUntil $ idleWith runner child (\s -> not (null [() | e <- folded s, AgentMessage{} <- [e.envBody]]))
        (childSess, _) <- loaded runner child
        [reply] <- pure [e | e <- folded childSess, AgentMessage{} <- [e.envBody]]
        reply.envPriority @?= Interrupt
        reply.envFrom @?= FromSession lead (Just "lead")
  where
    waitResults :: Session -> [Text]
    waitResults s = [r | UserTurn content _ <- s.turns, (_, TextResponse r) <- content.userToolResponses]

helpersOpsTest :: Assertion
helpersOpsTest = do
    pair <- mkPair "" ""
    reviewerGate <- newEmptyMVar :: IO (MVar ())
    leadCount <- newIORef 0
    let childIn :: LlmCompletion -> Text
        childIn completion = case concatMap (\(_, r) -> case r of TextResponse t -> [t]; _ -> []) completion.completeToolResponses of
            (t : _) | (_, rest) <- Text.breakOn "\"session_id\":\"" t, not (Text.null rest) -> Text.takeWhile (/= '"') (Text.drop 14 rest)
            _ -> "none"
        op name completion = calls [call ("call_" <> name) "io_helpers" ("{\"op\": \"" <> name <> "\", \"session\": \"" <> childIn completion <> "\"}")]
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then readMVar reviewerGate >> answer "reviewed"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [call "call_list" "io_helpers" "{\"op\": \"list\"}"]
                    3 -> op "status" completion
                    4 -> op "stop" completion
                    5 -> calls [call "call_other" "io_helpers" "{\"op\": \"stop\", \"session\": \"00000000-0000-0000-0000-000000000001\"}"]
                    _ -> answer "ok"
    wire host pair detachedRef []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        waitUntil $ idleWith runner lead (\s -> any ("stopped: ready]" `Text.isInfixOf`) (userTexts s))
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
            childText = case child of SessionId uuid -> UUID.toText uuid
        (sess, _) <- loaded runner lead
        let results = reverse [r | UserTurn content _ <- sess.turns, (_, TextResponse r) <- content.userToolResponses]
        case results of
            [_, listed, status, stopped, notMine] -> do
                assertBool ("list names the helper: " <> show listed) $
                    childText `Text.isInfixOf` listed && "\"agent\":\"reviewer\"" `Text.isInfixOf` listed && "\"unread_reports\":0" `Text.isInfixOf` listed
                assertBool ("status: " <> show status) $ "\"status\":\"running\"" `Text.isInfixOf` status && "\"turns\":1" `Text.isInfixOf` status
                assertBool ("stop: " <> show stopped) $ "\"status\":\"ready\"" `Text.isInfixOf` stopped
                assertBool ("a session that is not its helper is refused: " <> show notMine) $ "not one of your detached helpers" `Text.isInfixOf` notMine
            other -> assertFailure ("expected five tool results, got " <> show other)
        -- The helper's run was cancelled: it is stopped, not gone, and its parent was told.
        (stoppedMeta, active) <- expectRight =<< awaitRun runner child 0
        (stoppedMeta.smStatus, active) @?= (StatusReady, False)

parentCancelKeepsChildTest :: Assertion
parentCancelKeepsChildTest = do
    pair <- mkPair ", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}" ""
    slowGate <- newEmptyMVar
    reviewerGate <- newEmptyMVar
    leadCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node _completion ->
        if isReviewer node
            then readMVar reviewerGate >> answer "reviewed"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [call "call_slow" "io_slow" "{}"]
                    _ -> answer "ok"
    wire host pair detachedRef [gatedTool slowGate]
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        waitUntil $ not . null <$> childrenOf runner lead
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        -- The lead is in its slow call; the helper is in its completion.
        waitUntil $ (\(s, _) -> length (answers s) + length [() | LlmTurn _ _ <- s.turns] >= 2) <$> loaded runner lead
        _ <- expectRight =<< cancelRun runner lead
        (_, leadActive) <- expectRight =<< awaitRun runner lead 0
        leadActive @?= False
        (stillRunning, childActive) <- expectRight =<< awaitRun runner child 0.2
        (stillRunning.smStatus, childActive) @?= (StatusRunning, True)
        putMVar reviewerGate ()
        putMVar slowGate ()
        waitUntil $ idleWith runner child (\s -> take 1 (answers s) == ["reviewed"])

deleteCancelRunningTest :: Assertion
deleteCancelRunningTest = do
    pair <- mkPair "" ""
    reviewerGate <- newEmptyMVar :: IO (MVar ())
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then readMVar reviewerGate >> answer "reviewed"
            else if null completion.completeToolResponses && not ("[helper" `Text.isInfixOf` promptText completion) then calls [detachedCall] else answer "ok"
    wire host pair detachedRef []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        (idle, _) <- expectRight =<< awaitRun runner lead 5
        idle.smStatus @?= StatusIdle
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        refused <- deleteSession runner lead DeleteForReal
        refused @?= Left (RunInProgress child)
        dry <- deleteSession runner lead DryRun
        dry @?= Left (RunInProgress child)
        plan <- expectRight =<< deleteSession runner lead DeleteCancellingRuns
        plan.dpSessions @?= [child, lead]
        gone <- mapM (getSession runner) [child, lead]
        length [() | Just _ <- gone] @?= 0

deleteDetachedUnderRunningParentTest :: Assertion
deleteDetachedUnderRunningParentTest = do
    pair <- mkPair ", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": []}" ", \"wakeOn\": [\"user\"]"
    slowGate <- newEmptyMVar
    leadCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node _completion ->
        if isReviewer node
            then answer "reviewed"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [call "call_slow" "io_slow" "{}"]
                    _ -> answer "ok"
    wire host pair detachedRef{hrReport = ReportNone} [gatedTool slowGate]
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        waitUntil $ not . null <$> childrenOf runner lead
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        waitUntil $ idleWith runner child (const True)
        (_, leadActive) <- expectRight =<< awaitRun runner lead 0
        leadActive @?= True
        -- A call child could not be deleted under its running parent; a
        -- detached helper is not written by its parent's calls.
        plan <- expectRight =<< deleteSession runner child DeleteForReal
        plan.dpSessions @?= [child]
        putMVar slowGate ()
        (done, _) <- expectRight =<< awaitRun runner lead 5
        done.smStatus @?= StatusIdle

detachedLimitTest :: Assertion
detachedLimitTest = do
    pair <- mkPair ", \"maxDetachedHelpers\": 1" ""
    leadCount <- newIORef 0
    reviewerGate <- newEmptyMVar :: IO (MVar ())
    host <- testHost [pair.pLead] $ \node _completion ->
        if isReviewer node
            then readMVar reviewerGate >> answer "reviewed"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [detachedCall]
                    _ -> answer "ok"
    wire host pair detachedRef []
    -- The limit is the lead agent's: the host must be able to resolve it.
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        (idle, _) <- expectRight =<< awaitRun runner lead 5
        idle.smStatus @?= StatusIdle
        kids <- childrenOf runner lead
        length kids @?= 1
        (sess, _) <- loaded runner lead
        let results = [r | UserTurn content _ <- sess.turns, (_, TextResponse r) <- content.userToolResponses]
        assertBool ("the second call is refused with the limit: " <> show results) $
            any (\r -> "already has 1 detached helper sessions" `Text.isInfixOf` r && "\"error\"" `Text.isInfixOf` r) results
        putMVar reviewerGate ()
        waitUntil $ idleWith runner lead (const True)

reportNoneTest :: Assertion
reportNoneTest = do
    pair <- mkPair "" ""
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then answer "reviewed"
            else if null completion.completeToolResponses then calls [detachedCall] else answer "ok"
    wire host pair detachedRef{hrReport = ReportNone} []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        _ <- expectRight =<< awaitRun runner lead 5
        [childMeta] <- childrenOf runner lead
        waitUntil $ idleWith runner childMeta.smSessionId (const True)
        mail <- expectRight =<< listMail runner lead False
        length [() | e <- mail, HelperReport{} <- [e.envBody]] @?= 0
        (sess, _) <- loaded runner lead
        length (answers sess) @?= 1

narrowedCall :: Text -> LlmToolCall
narrowedCall with =
    call "call_detached" "io_prompt_agent_reviewer" ("{\"what\": \"review\", \"mode\": \"detached\", \"with\": {\"tenant\": " <> with <> "}}")

narrowingRestoredTest :: Assertion
narrowingRestoredTest = do
    pair <- mkPair "" ", \"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]"
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then answer "reviewed"
            else if null completion.completeToolResponses && not ("[helper" `Text.isInfixOf` promptText completion) then calls [narrowedCall "{\"tag\": \"Literal\", \"contents\": \"acme\"}"] else answer "ok"
    wire host pair detachedRef []
    child <- withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        waitUntil $ not . null <$> childrenOf runner leadMeta.smSessionId
        [childMeta] <- childrenOf runner leadMeta.smSessionId
        waitUntil $ idleWith runner childMeta.smSessionId (const True)
        waitUntil $ idleWith runner leadMeta.smSessionId (\s -> any ("[helper" `Text.isInfixOf`) (userTexts s))
        (_, stored) <- loaded runner childMeta.smSessionId
        fmap (.hciWith) stored.smHelperCall @?= Just (Map.fromList [("tenant", Aeson.String "acme")])
        fmap (.hciSecretPart) stored.smHelperCall @?= Just False
        pure childMeta.smSessionId
    -- A new runner on the same store: the process restarted. The helper's
    -- required parameter is only bound by the stored narrowing.
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        _ <- expectRight =<< postMessage runner child (message "once more") (Just UntilBlocked) Map.empty
        (again, _) <- expectRight =<< awaitRun runner child 5
        again.smStatus @?= StatusIdle
        (sess, _) <- loaded runner child
        length (answers sess) @?= 2

narrowingLostTest :: Assertion
narrowingLostTest = do
    pair <-
        mkPair
            ", \"parameters\": [{\"name\": \"api_token\", \"secret\": true, \"scope\": \"session\"}]"
            ", \"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]"
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then answer "reviewed"
            else if null completion.completeToolResponses && not ("[helper" `Text.isInfixOf` promptText completion) then calls [narrowedCall "{\"tag\": \"Param\", \"contents\": \"api_token\"}"] else answer "ok"
    wire host pair detachedRef []
    (lead, child) <- withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSessionAs runner Nothing "lead" (Just (message "go")) (Just UntilBlocked) (Map.fromList [("api_token", Aeson.String "s3cret")])
        waitUntil $ not . null <$> childrenOf runner leadMeta.smSessionId
        [childMeta] <- childrenOf runner leadMeta.smSessionId
        waitUntil $ idleWith runner childMeta.smSessionId (const True)
        waitUntil $ idleWith runner leadMeta.smSessionId (\s -> any ("[helper" `Text.isInfixOf`) (userTexts s))
        (_, stored) <- loaded runner childMeta.smSessionId
        -- The secret value is stored nowhere; that there was one is.
        fmap (.hciWith) stored.smHelperCall @?= Just Map.empty
        fmap (.hciSecretPart) stored.smHelperCall @?= Just True
        pure (leadMeta.smSessionId, childMeta.smSessionId)
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        before <- length . filter isReport <$> (expectRight =<< listMail runner lead False)
        refused <- postMessage runner child (message "once more") (Just UntilBlocked) Map.empty
        either runnerErrorCode (const "accepted") refused @?= "narrowing_lost"
        (sess, meta) <- loaded runner child
        (meta.smStatus, meta.smStatusDetail) @?= (StatusFailed, Just "narrowing_lost")
        -- It did not run: fail closed, never wider.
        length (answers sess) @?= 1
        -- Its parent is told.
        waitUntil $ (\mail -> length (filter isReport mail) == before + 1) <$> (expectRight =<< listMail runner lead False)
        mail <- expectRight =<< listMail runner lead False
        assertBool "the report says why" $
            any (\e -> case e.envBody of HelperReport _ StatusFailed (Just "narrowing_lost") -> True; _ -> False) mail
  where
    isReport :: Envelope -> Bool
    isReport e = case e.envBody of
        HelperReport{} -> True
        _ -> False

spawnSessionDetachedTest :: Assertion
spawnSessionDetachedTest = do
    pair <- mkPair "" ""
    host <- testHost [pair.pLead] $ \node _ -> if isReviewer node then answer "spawned and done" else answer "ok"
    wire host pair (Base.plainHelperRef Nothing True) []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        _ <- expectRight =<< awaitRun runner lead 5
        -- The capability's hook, as the lead's agent has it: the helper is
        -- found below the lead, though the host has no agent of that name.
        spawned <- serverSpawnSession runner pair.pLead lead "reviewer" noNarrowing "look at the logs"
        child <- either (\e -> assertFailure (Text.unpack e) >> error "unreachable") pure spawned
        waitUntil $ idleWith runner child (const True)
        (childSess, childMeta) <- loaded runner child
        (childMeta.smParent, childMeta.smRelation) @?= (Just lead, Just RelationDetached)
        assertBool "header" $ any (\t -> "[detached helper session " `Text.isPrefixOf` t && "look at the logs" `Text.isSuffixOf` t) (userTexts childSess)
        -- Its answer reaches the lead by itself, and wakes it.
        waitUntil $ idleWith runner lead (\s -> any ("spawned and done" `Text.isInfixOf`) (userTexts s) && length (answers s) == 2)
        unknown <- serverSpawnSession runner pair.pLead lead "nobody" noNarrowing "hi"
        assertBool "an unknown helper is refused" (either (const True) (const False) unknown)

relationFilterTest :: Assertion
relationFilterTest = do
    pair <- mkPair "" ""
    leadCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node _ ->
        if isReviewer node
            then answer "reviewed"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [detachedCall]
                    2 -> calls [call "call_return" "io_prompt_agent_reviewer" "{\"what\": \"review\", \"mode\": \"return\"}"]
                    _ -> answer "ok"
    wire host pair detachedRef{hrReport = ReportNone} []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        (idle, _) <- expectRight =<< awaitRun runner lead 5
        idle.smStatus @?= StatusIdle
        allKids <- childrenOf runner lead
        length allKids @?= 2
        detached <- listSessions runner allSessionsQuery{sqParent = Just lead, sqRelation = Just RelationDetached}
        returned <- listSessions runner allSessionsQuery{sqParent = Just lead, sqRelation = Just RelationCall}
        map (.smRelation) detached @?= [Just RelationDetached]
        map (.smRelation) returned @?= [Just RelationCall]
        assertBool "two different sessions" (map (.smSessionId) detached /= map (.smSessionId) returned)
        -- The returning call gave the helper's answer as its result, as always.
        (sess, _) <- loaded runner lead
        assertBool "return mode" $ "reviewed" `elem` [r | UserTurn content _ <- sess.turns, (_, TextResponse r) <- content.userToolResponses]
        roots <- listSessions runner allSessionsQuery{sqRelation = Just RelationDetached, sqParent = Nothing}
        assertBool "the filter alone finds it too" (isJust (lookup lead [(m.smSessionId, ()) | m <- [leadMeta]]) && length roots == 1 && all (isNothing . (.smOwner)) roots)

{- | The same exchange from agent files, through the tree loader: the
reference's @call-modes@ gives @prompt_agent_reviewer@ its @mode@ argument
and the lead its @helpers@ tool; the detached helper gets @message_parent@.
-}
agentFilesTest :: Assertion
agentFilesTest =
    withSystemTempDirectory "agents-helper-modes" $ \dir -> do
        let agentJson :: Text -> [Aeson.Pair] -> Aeson.Value
            agentJson slug extra =
                Aeson.object
                    [ "tag" Aeson..= ("OpenAIAgentDescription" :: Text)
                    , "contents"
                        Aeson..= Aeson.object
                            ( [ "slug" Aeson..= slug
                              , "apiKeyId" Aeson..= ("none" :: Text)
                              , "flavor" Aeson..= ("OpenAIv1" :: Text)
                              , "modelUrl" Aeson..= ("http://127.0.0.1:1" :: Text)
                              , "modelName" Aeson..= ("mock" :: Text)
                              , "announce" Aeson..= ("a test agent" :: Text)
                              , "systemPrompt" Aeson..= ["You are a test" :: Text]
                              , "builtinToolboxes" Aeson..= ([] :: [Text])
                              , "mcpServers" Aeson..= ([] :: [Text])
                              ]
                                <> extra
                            )
                    ]
            reference = Aeson.object ["slug" Aeson..= ("reviewer" :: Text), "path" Aeson..= ("reviewer.json" :: Text), "call-modes" Aeson..= (["return", "detached"] :: [Text])]
        LBS8.writeFile (dir </> "lead.json") (Aeson.encode (agentJson "lead" ["extraAgents" Aeson..= [reference]]))
        LBS8.writeFile (dir </> "reviewer.json") (Aeson.encode (agentJson "reviewer" []))
        writeFile (dir </> "keys.json") "{\"keys\": []}"
        let script node completion
                | isReviewer node = answer "from the files"
                | not (null completion.completeToolResponses) = answer "ok"
                | "[helper" `Text.isInfixOf` promptText completion = answer "all done"
                | otherwise = calls [detachedCall]
            cfg = (defaultHostConfig [dir </> "lead.json"] (Just (dir </> "keys.json")) (dir </> "agents.db")){hcCompletion = Just script}
        withHost cfg silent $ \host -> withSessionRunner host $ \runner -> do
            leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
            let lead = leadMeta.smSessionId
            waitUntil $ idleWith runner lead (\s -> take 1 (answers s) == ["all done"])
            [childMeta] <- childrenOf runner lead
            childMeta.smRelation @?= Just RelationDetached
            (leadSess, _) <- loaded runner lead
            (childSess, _) <- loaded runner childMeta.smSessionId
            let firstTools :: Session -> [SystemToolDefinitionV1]
                firstTools sess = concat (take 1 [[def | SystemTool (V1 def) <- content.userTools] | UserTurn content _ <- reverse sess.turns])
                toolNames sess = map (.llmName) (firstTools sess)
                modeArgs sess = [prop.propertyKey | def <- firstTools sess, def.llmName == "io_prompt_agent_reviewer", prop <- def.properties]
            assertBool ("the lead has helpers: " <> show (toolNames leadSess)) ("io_helpers" `elem` toolNames leadSess)
            assertBool "the lead does not get message_parent" ("io_message_parent" `notElem` toolNames leadSess)
            assertBool ("the call takes a mode: " <> show (modeArgs leadSess)) ("mode" `elem` modeArgs leadSess)
            assertBool ("the helper has message_parent: " <> show (toolNames childSess)) ("io_message_parent" `elem` toolNames childSess)
            assertBool "the lead read the helper's answer" $ any ("from the files" `Text.isInfixOf`) (userTexts leadSess)

_unused :: IO (MVar ())
_unused = newMVar ()

-------------------------------------------------------------------------------
-- From a Lua script
-------------------------------------------------------------------------------

{- | A Lua toolbox named @name@ whose scripts may call @allowed@ and run for
at most @seconds@: its one tool is @lua_\<name\>_execute@.
-}
luaToolbox :: Text -> [Text] -> Int -> IO ToolRegistration
luaToolbox name allowed seconds = do
    box <-
        either fail pure
            =<< LuaTools.initializeToolbox
                silent
                Base.LuaToolboxDescription
                    { Base.luaToolboxName = name
                    , Base.luaToolboxDescription = "orchestration"
                    , Base.luaToolboxMaxMemoryMB = 64
                    , Base.luaToolboxMaxExecutionTimeSeconds = seconds
                    , Base.luaToolboxMaxClientWaitSeconds = Nothing
                    , Base.luaToolboxAllowedTools = allowed
                    , Base.luaToolboxAllowedHosts = []
                    , Base.luaToolboxHttpMode = Nothing
                    , Base.luaToolboxDeniedHosts = Nothing
                    , Base.luaToolboxActivation = Nothing
                    , Base.luaToolboxFileSandbox = Nothing
                    }
    either fail pure (registerLuaTool box)

-- | A call of a Lua toolbox's tool with this script.
luaCall :: Text -> Text -> Text -> LlmToolCall
luaCall callId name script =
    call callId ("lua_" <> name <> "_execute") (decodeText (Aeson.encode (Aeson.object ["script" Aeson..= script])))
  where
    decodeText = Text.pack . LBS8.unpack

-- | A script that calls one tool and returns its status and its result.
callScript :: Text -> Text -> Text
callScript tool payload =
    "local r = tools.call(\"" <> tool <> "\", " <> payload <> ")\nreturn r.status .. \" \" .. r.result_txt"

-- | The tool results of a session, oldest first.
toolResults :: Session -> [Text]
toolResults sess =
    reverse [asText r | UserTurn content _ <- sess.turns, (_, r) <- content.userToolResponses]
  where
    asText (TextResponse t) = t
    asText (JsonResponse v) = Text.pack (LBS8.unpack (Aeson.encode v))
    asText other = Text.pack (show other)

luaWaitDeadlineUnitTest :: Assertion
luaWaitDeadlineUnitTest = do
    turnId <- newTurnId
    now <- getCurrentTime
    let base = mkMinimalContext (sidN 1) (sessionIdToConversationId (sidN 1)) turnId dummyPortal
        inFive = base{Ctx.ctxDeadline = Just (addUTCTime 5 now)}
    refused <- waitForCallsOrMail inFive (WaitParams "mail" 20)
    case refused of
        Left (SystemInfoError msg) ->
            assertBool ("names the limit and what to pass: " <> show msg) $
                "would outlast the Lua script" `Text.isInfixOf` msg && "MaxExecutionTimeSeconds" `Text.isInfixOf` msg && "at most 3" `Text.isInfixOf` msg
        other -> assertFailure ("expected a refusal, got " <> show (fmap (const ()) other))
    -- A wait that ends in time runs (and times out: no mail here).
    allowed <- waitForCallsOrMail inFive (WaitParams "mail" 0)
    assertBool "a short wait runs" (either (const False) (const True) allowed)
    -- Without a deadline, nothing changes.
    unbounded <- waitForCallsOrMail base (WaitParams "mail" 0)
    assertBool "no deadline, no refusal" (either (const False) (const True) unbounded)

{- | The lead's model drives everything through one Lua toolbox whose
AllowedTools are the reviewer's prompt_agent tool and io_helpers: (a) a
detached call starts a helper under the lead, (b) helpers list sees it and
helpers wait receives its report, (c) helpers send with interrupt reaches
it; (e) a tool off the whitelist is refused; and a wait longer than a
script may run is refused with the reason.
-}
luaDetachedHelpersTest :: Assertion
luaDetachedHelpersTest = do
    pair <- mkPair "" ""
    reviewerGate <- newEmptyMVar
    childVar <- newEmptyMVar
    reviewerCount <- newIORef 0
    leadCount <- newIORef 0
    lua <- luaToolbox "orch" ["io_prompt_agent_reviewer", "io_helpers"] 60
    short <- luaToolbox "short" ["io_helpers"] 5
    host <- testHost [pair.pLead] $ \node _completion ->
        if isReviewer node
            then
                nth reviewerCount >>= \n -> case n of
                    1 -> readMVar reviewerGate >> answer "report-1: the migration drops an index"
                    _ -> answer "noted"
            else
                nth leadCount >>= \n -> case n of
                    1 -> calls [luaCall "c1" "orch" (callScript "io_prompt_agent_reviewer" "{what = \"review the migration\", mode = \"detached\"}")]
                    2 -> calls [luaCall "c2" "orch" (callScript "io_helpers" "{op = \"list\"}")]
                    3 -> calls [luaCall "c3" "orch" (callScript "lua_short_execute" "{script = \"return 1\"}")]
                    4 -> calls [luaCall "c4" "short" (callScript "io_helpers" "{op = \"wait\", timeout_seconds = 20}")]
                    5 -> do
                        void (tryPutMVar reviewerGate ())
                        calls [luaCall "c5" "orch" (callScript "io_helpers" "{op = \"wait\", timeout_seconds = 20}")]
                    6 -> do
                        child <- readMVar childVar
                        calls [luaCall "c6" "orch" (callScript "io_helpers" ("{op = \"send\", session = \"" <> child <> "\", text = \"postgres\", interrupt = true}"))]
                    _ -> answer "ok"
    wire host pair detachedRef [lua, short]
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        -- (a) the helper is a detached child of the lead.
        waitUntil $ not . null <$> childrenOf runner lead
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
            childText = case child of SessionId uuid -> UUID.toText uuid
        (childMeta.smRelation, childMeta.smParent, childMeta.smAgent) @?= (Just RelationDetached, Just lead, Just "reviewer")
        putMVar childVar childText
        -- (c) the lead's interrupt reaches the helper.
        waitUntil $ idleWith runner child (\s -> not (null [() | e <- folded s, AgentMessage{} <- [e.envBody]]))
        (childSess, _) <- loaded runner child
        [fromLead] <- pure [e | e <- folded childSess, AgentMessage{} <- [e.envBody]]
        fromLead.envPriority @?= Interrupt
        fromLead.envFrom @?= FromSession lead (Just "lead")
        waitUntil $ idleWith runner lead (\s -> "ok" `elem` answers s)
        (leadSess, _) <- loaded runner lead
        case toolResults leadSess of
            [detached, listed, notAllowed, tooLong, waited, sent] -> do
                assertBool ("(a) the call returns the detached result: " <> show detached) $
                    "ok " `Text.isInfixOf` detached && "detached" `Text.isInfixOf` detached && childText `Text.isInfixOf` detached
                assertBool ("(b) list sees the helper: " <> show listed) $
                    childText `Text.isInfixOf` listed && "unread_reports" `Text.isInfixOf` listed
                assertBool ("(e) a tool off AllowedTools is refused: " <> show notAllowed) $
                    "not-allowed" `Text.isInfixOf` notAllowed
                assertBool ("a wait past the script's time is refused: " <> show tooLong) $
                    "would outlast the Lua script" `Text.isInfixOf` tooLong
                assertBool ("(b) wait receives the report: " <> show waited) $
                    "woken_by" `Text.isInfixOf` waited && "mail" `Text.isInfixOf` waited
                assertBool ("(c) send went out: " <> show sent) $
                    "ok " `Text.isInfixOf` sent && not ("error" `Text.isInfixOf` sent)
            other -> assertFailure ("expected six tool results, got " <> show other)
        -- The report reached the lead as its mail.
        assertBool "the helper's report is the lead's mail" $
            any (\e -> e.envFrom == FromSession child (Just "reviewer")) [e | e <- folded leadSess, HelperReport{} <- [e.envBody]]

{- | (d) The reviewer, started detached by the lead's model, calls its own Lua
toolbox, whose script calls io_message_parent (a session tool of a
detached helper): the lead gets the message as mail.
-}
luaMessageParentTest :: Assertion
luaMessageParentTest = do
    pair <- mkPair "" ""
    reviewerLua <- luaToolbox "rev" ["io_message_parent"] 60
    atomically $ writeTVar pair.pReviewer.osNodeTools [reviewerLua]
    leadCount <- newIORef 0
    host <- testHost [pair.pLead] $ \node completion ->
        if isReviewer node
            then
                if null completion.completeToolResponses
                    then calls [luaCall "c1" "rev" (callScript "io_message_parent" "{text = \"which database?\", expects_reply = true}")]
                    else answer "asked"
            else nth leadCount >>= \n -> if n == 1 then calls [detachedCall] else answer "ok"
    wire host pair detachedRef []
    withSessionRunner host $ \runner -> do
        leadMeta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        let lead = leadMeta.smSessionId
        waitUntil $ not . null <$> childrenOf runner lead
        [childMeta] <- childrenOf runner lead
        let child = childMeta.smSessionId
        waitUntil $ idleWith runner child (\s -> "asked" `elem` answers s)
        (childSess, _) <- loaded runner child
        case toolResults childSess of
            [sent] -> assertBool ("the script's call went out: " <> show sent) $ "ok " `Text.isInfixOf` sent && not ("error" `Text.isInfixOf` sent)
            other -> assertFailure ("expected one tool result, got " <> show other)
        waitUntil $ do
            mail <- expectRight =<< listMail runner lead False
            pure (not (null [() | e <- mail, AgentMessage{} <- [e.envBody]]))
        mail <- expectRight =<< listMail runner lead False
        [question] <- pure [e | e <- mail, AgentMessage{} <- [e.envBody]]
        question.envFrom @?= FromSession child (Just "reviewer")
