{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tests of the Postgres stores against a throwaway cluster.

The cluster is created with @initdb@ and started with @pg_ctl@ (found
through @pg_config --bindir@) in a temporary directory, listening on a free
local port. Set @AGENTS_TEST_POSTGRES_URL@ to use an existing server
instead; each test creates its own database there. Without either, the
tests are skipped.
-}
module Main (main) where

import System.Agents.SessionSandbox.Backend (InstanceRef (..), SandboxBackend (..), SandboxHostId (..), singleHost)
import System.Agents.SessionSandbox.Spec (HelperSandbox (..), IdleThen (..), SandboxSpec (..), SnapshotKind (..), defaultSandboxSpec)
import System.Agents.SessionSandbox.Store (ClaimState (..), Claimed (..), SandboxClaims (..), SandboxOrigin (..), SandboxRecord (..), SandboxState (..), SandboxStore (..), SnapshotReason (..), SnapshotRow (..), SandboxUse (..), StoreIdentity (..))
import System.Agents.Budget.Container (AgentNote (..), noteAgent)
import System.Agents.Budget.Ledger (ConsumeRequest (..))
import System.Agents.Budget.Memory (MemCall (..), MemoryLedger (..), addBucket, memBucket, newMemoryLedger)
import qualified System.Agents.Budget.Memory as Ledger (calls)
import System.Agents.Budget.Run (BudgetSetting (..), newBudgetEnv, setBudgetSetting)
import System.Agents.Budget.Types (BudgetFlags (..), mergeBucketteConfig)
import qualified System.Agents.SessionSandbox.Metering as Metering
import System.Agents.SessionSandbox.Fake (FakeBox (..), FakeSandbox (..), fakeFileOf, fakeSandbox, fakeWrite)
import System.Agents.SessionSandbox.Manager (SandboxManager (smClaimTtl, smMetering, smStore), armIdle, createRecord, defaultSandboxConfig, ensureRunning, idleTick, newSandboxManager, stopNow)
import System.Agents.Protocol (ContinueParams (..), runnerErrorCode)
import Control.Concurrent.STM (readTVarIO, writeTVar)
import qualified Data.Aeson.KeyMap as KeyMapA
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, bracket, bracket_, finally, throwIO, try)
import Control.Monad (forM_, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.String (fromString)
import Data.Text (Text)
import Data.Time (diffUTCTime, getCurrentTime)
import Database.PostgreSQL.Simple (Only (..), close, connectPostgreSQL, execute, execute_, query_)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Network.Socket (Family (AF_INET), SockAddr (..), SocketType (Stream), bind, defaultProtocol, getSocketName, socket, tupleToHostAddress)
import qualified Network.Socket as Socket
import Prod.Tracer (silent)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import System.Process (callProcess, readProcess)
import Test.Tasty
import Test.Tasty.HUnit

import qualified Data.Aeson.Types as Aeson
import System.Agents.AgentFactory (Completion)
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.AgentStore (AgentStore (..), StoredAgent (..))
import qualified System.Agents.Base as Base
import System.Agents.FailureCause (FailureCause (..), FailureCode (..), LlmCallFailed (..))
import System.Agents.Host
import System.Agents.ModelAddress (parseExpectedAddress)
import System.Agents.Host.Coordination
import System.Agents.Host.Runner
import System.Agents.OS.Core.Types (newEntityId)
import System.Agents.Postgres
import System.Agents.Session.Async (ContinuationStore (..))
import System.Agents.Session.Base (
    AppliedPolicy (..),
    DeferredCallView (..),
    Envelope (..),
    LlmCompletion (..),
    LlmResponse (..),
    HelperReportMode (..),
    LlmToolCall (..),
    LlmTurnContent (..),
    PartialUserTurnContent (..),
    Session (..),
    SessionId (..),
    newSessionId,
    newTurnId,
    SessionRelation (..),
    Turn (..),
    UserTurnContent (..),
    MailBody (..),
    Mailbox (..),
    Outgoing (..),
    Priority (..),
    Receipt (..),
    Sender (..),
    SendError (..),
    SessionStatus (..),
    SystemPrompt (..),
    ToolCallDisposition (..),
    ToolCallState (..),
    TrackedToolCall (..),
    UserQuery (..),
    UserToolResponse (..),
    awaitMail,
    newDurableMailbox,
    newSessionFromPrompt,
    newSessionId,
    newToolCallId,
    pendingDeferredCalls,
 )
import Control.Concurrent.STM (atomically)
import System.Agents.Base (DeclaredToolSpec (..))
import System.Agents.Session.Narrow (SessionNarrow (..))
import System.Agents.SessionBudget (SessionBudget (..))
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.ToolRegistration (registerIOScriptInLLM)
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.SystemToolbox.Session (conversationIdToText, getListSessionsInfo, getReadSessionInfo)
import System.Agents.Tools.SystemToolbox.Types (AskingSession (..), SessionIntrospectionConfig (..), defaultReadSessionParams, defaultSessionIntrospectionConfig)

main :: IO ()
main = do
    server <- findServer
    case server of
        Nothing ->
            defaultMain $
                testCase "Postgres tests skipped: no pg_config/initdb, and AGENTS_TEST_POSTGRES_URL unset" (pure ())
        Just withServer ->
            withServer $ \baseUrl ->
                defaultMain $
                    testGroup
                        "agents-postgres"
                        [ testCase "migrations run once" (migrationsTest baseUrl)
                        , testCase "compare-and-store, labels, and conflicts" (casTest baseUrl)
                        , testCase "queries filter, order, and limit" (queryTest baseUrl)
                        , testCase "a session's name is set by a rename only, kept by writes, and cleared" (renameTest baseUrl)
                        , testCase "a database from before gets the relation columns; old rows read as before" (relationMigrationTest baseUrl)
                        , testCase "the cause of a failed run: a database from before, an older server beside, another server, a good run" (causeTest baseUrl)
                        , testCase "a detached helper: its report wakes the idle parent, on Postgres" (detachedHelperTest baseUrl)
                        , testCase "session introspection: the sessions around the one that asks, of its owner only" (introspectionTest baseUrl)
                        , testCase "concurrent compare-and-stores: exactly one wins" (concurrentCasTest baseUrl)
                        , testCase "a runner flow: deferred call, completion, cascade delete" (runnerTest baseUrl)
                        , testCase "stored agents: put, replace, list, delete" (agentStoreTest baseUrl)
                        , testCase "the mail store round-trips envelopes across mailboxes" (mailStoreTest baseUrl)
                        , testCase "session sandbox records and snapshot rows round-trip" (sandboxStoreTest baseUrl)
                        , testCase "the sandbox store id: one per database, shared by its servers, not by a copy" (sandboxIdentityTest baseUrl)
                        , testCase "session sandboxes through the runner: run, idle stop, restart, fork of an archive, delete" (sandboxRunnerTest baseUrl)
                        , testCase "session sandboxes: a server with another host id fails the run with sandbox_elsewhere" (sandboxElsewhereTest baseUrl)
                        , testCase "session sandboxes: who uses one is noted, by the database's clock" (sandboxUsesTest baseUrl)
                        , testCase "session sandboxes: two servers leave running what a third uses, until its note expires" (sandboxSharedTest baseUrl)
                        , testCase "session sandboxes: a claim is one server's, until it is given back or expires" (sandboxClaimTest baseUrl)
                        , testCase "session sandboxes: of servers that find one idle at once, one snapshots it" (sandboxOneActsTest baseUrl)
                        , testCase "session sandboxes: two servers count and report one container's time once" (sandboxMeterTest baseUrl)
                        , testCase "session sandboxes: a run started while another server snapshots goes on from the snapshot" (sandboxResumeRaceTest baseUrl)
                        , testCase "session sandboxes: a call lost by a restart holds nothing up" (sandboxLostCallTest baseUrl)
                        , testCase "session sandboxes: a call that ended after its run holds nothing up on the server that ran it" (sandboxEndedCallTest baseUrl)
                        , testCase "a run lease is held by one process, renewed, and free once expired or released" (leaseTest baseUrl)
                        , testCase "two processes append mail to one session without reusing a sequence number" (sharedMailTest baseUrl)
                        , testCase "two servers: the run is on one, the other queues mail for it and follows it" (twoServersTest baseUrl)
                        , testCase "two servers: messages posted on both around the end of runs are answered once each" (messageRaceTest baseUrl)
                        , testCase "two servers: a narrowed session stays so on the other one; one that cannot be read does not run" (narrowedTest baseUrl)
                        , testCase "two servers: the address a session expects holds on the other one, whose agent calls another; what cannot be read does not run" (expectedAddressTest baseUrl)
                        , testCase "the budget a session brought is stored, and read by another server" (sessionBudgetTest baseUrl)
                        , testCase "two servers: a resume on one is over with the pause requests of both, and the next one from the other pauses" (resumeAfterPauseTest baseUrl)
                        , testCase "two servers: the other takes the session over once its owner stops renewing" (takeOverTest baseUrl)
                        ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

migrationsTest :: String -> Assertion
migrationsTest baseUrl = withDatabase baseUrl $ \url -> do
    withPostgresStores url $ \_ -> pure ()
    withPostgresStores url $ \_ -> pure ()
    bracket (connectPostgreSQL url) close $ \conn -> do
        rows <- query_ conn "SELECT component, version FROM schema_migrations ORDER BY component, version" :: IO [(Text, Int)]
        rows @?= [("agents", 1), ("agents", 2), ("continuations", 1), ("session_mail", 1), ("sessions", 1), ("sessions", 2), ("sessions", 3), ("sessions", 4), ("sessions", 5), ("sessions", 6), ("sessions", 7), ("sessions", 8), ("sessions", 9), ("sessions", 10), ("sessions", 11), ("session_sandboxes", 1), ("session_sandboxes", 2), ("session_sandboxes", 3), ("session_sandboxes", 4), ("session_sandboxes", 5), ("session_watches", 1)]

{- | The links and the owners as the Postgres store gives them: a caller, its
helper, a fork of that, an unrelated session, and a fork of the helper that
belongs to another owner.
-}
introspectionTest :: String -> Assertion
introspectionTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    let backend = stores.hsSessions
        put owner parent forked = do
            sid <- newSessionId
            sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
            backend.sbStoreLabelled noLabels{slOwner = owner, slParent = parent} sid sess{forkedFromSessionId = forked}
            pure sid
    caller <- put (Just "alice") Nothing Nothing
    helper <- put Nothing (Just caller) Nothing
    fork <- put (Just "alice") Nothing (Just helper)
    alone <- put (Just "alice") Nothing Nothing
    other <- put (Just "bob") Nothing (Just helper)
    let config scope asking =
            (defaultSessionIntrospectionConfig (backendCatalog backend))
                { introspectionScope = scope
                , introspectionAsking = Just (AskingSession (sessionIdToConversationId asking) asking Nothing True)
                }
        sees scope asking = do
            (_, listed) <- expectRight =<< getListSessionsInfo (Just (config scope asking))
            let text = TextEncoding.decodeUtf8 (LByteString.toStrict (Aeson.encode listed))
                shown sid = conversationIdToText (sessionIdToConversationId sid)
            reads' <- mapM (\sid -> either (const False) (const True) <$> getReadSessionInfo (Just (config scope asking)) (Just (shown sid)) defaultReadSessionParams) [caller, helper, fork, alone, other]
            let lists = [shown sid `Text.isInfixOf` text | sid <- [caller, helper, fork, alone, other]]
            reads' @?= lists
            pure lists
    sees Base.ScopeParentsOnly helper >>= (@?= [True, False, False, False, False])
    sees Base.ScopeChildrenOnly helper >>= (@?= [False, False, True, False, False])
    sees Base.ScopeSubtree helper >>= (@?= [True, True, True, False, False])
    sees Base.ScopeChildrenOnly caller >>= (@?= [False, True, True, False, False])
    sees Base.ScopeParentsOnly fork >>= (@?= [True, True, False, False, False])
    sees Base.ScopeSubtree other >>= (@?= [False, False, False, False, True])
    sees Base.ScopeAll helper >>= (@?= [True, True, True, True, True])

renameTest :: String -> Assertion
renameTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    let backend = stores.hsSessions
    sid <- newSessionId
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    now <- getCurrentTime
    m1 <- expectRight =<< backend.sbCompareAndStore (freshSessionMeta sid now) sess
    m1.smName @?= Nothing
    renamed <- backend.sbRename sid (Just "release notes")
    renamed @?= True
    Just (_, named) <- backend.sbLoadMeta sid
    (named.smName, named.smVersion, named.smUpdatedAt) @?= (Just "release notes", m1.smVersion, m1.smUpdatedAt)
    -- a writer holding a copy from before the rename keeps it, and reads it back
    m2 <- expectRight =<< backend.sbCompareAndStore m1{smStatus = StatusRunning} sess
    m2.smName @?= Just "release notes"
    backend.sbStore sid sess
    listed <- backend.sbQuery allSessionsQuery
    map (.smName) listed @?= [Just "release notes"]
    cleared <- backend.sbRename sid Nothing
    cleared @?= True
    Just (_, unnamed) <- backend.sbLoadMeta sid
    unnamed.smName @?= Nothing
    other <- newSessionId
    size <- backend.sbSize sid
    size @?= Just (fromIntegral (LByteString.length (Aeson.encode sess)))
    backend.sbSize other >>= (@?= Nothing)
    missing <- backend.sbRename other (Just "nobody")
    missing @?= False

casTest :: String -> Assertion
casTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    let backend = stores.hsSessions
    sid <- newSessionId
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    now <- getCurrentTime
    let tools = either error id (Aeson.eitherDecode "[{\"name\": \"lookup_stock\", \"inputSchema\": {\"type\": \"object\"}}]")
        meta0 = (freshSessionMeta sid now){smAgent = Just "agent", smOwner = Just "alice", smSecurity = SessionSecurity True (Just "digest-1"), smTools = tools}
    m1 <- expectRight =<< backend.sbCompareAndStore meta0 sess
    m1.smVersion @?= 1
    again <- backend.sbCompareAndStore meta0 sess
    again @?= Left (VersionConflict sid 0 1)
    m2 <- expectRight =<< backend.sbCompareAndStore m1{smStatus = StatusRunning} sess
    m2.smVersion @?= 2
    stale <- backend.sbCompareAndStore m1 sess
    stale @?= Left (VersionConflict sid 1 2)
    -- Unconditional stores keep a running status and the labels.
    backend.sbStore sid sess
    Just (_, loaded) <- backend.sbLoadMeta sid
    (loaded.smVersion, loaded.smStatus, loaded.smAgent, loaded.smOwner) @?= (3, StatusRunning, Just "agent", Just "alice")
    loaded.smCreatedAt @?= m1.smCreatedAt
    -- the session's security is stored with it and survives unconditional stores
    loaded.smSecurity @?= SessionSecurity True (Just "digest-1")
    -- and so are its own declared tools
    loaded.smTools @?= tools
    listed <- backend.sbList
    map fst listed @?= [sid]
    backend.sbDelete sid
    gone <- backend.sbLoad sid
    isJust gone @?= False

queryTest :: String -> Assertion
queryTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    let backend = stores.hsSessions
    parent <- store backend (\m -> m{smAgent = Just "a", smOwner = Just "alice"})
    child <- store backend (\m -> m{smAgent = Just "b", smParent = Just parent.smSessionId})
    other <- store backend (\m -> m{smAgent = Just "a", smOwner = Just "bob", smStatus = StatusIdle})
    let ids q = map (.smSessionId) <$> backend.sbQuery q
    ids allSessionsQuery >>= (@?= map (.smSessionId) [other, child, parent])
    ids allSessionsQuery{sqAgent = Just "a"} >>= (@?= map (.smSessionId) [other, parent])
    ids allSessionsQuery{sqOwner = Just "alice"} >>= (@?= [parent.smSessionId])
    ids allSessionsQuery{sqParent = Just parent.smSessionId} >>= (@?= [child.smSessionId])
    ids allSessionsQuery{sqStatuses = Just [StatusIdle]} >>= (@?= [other.smSessionId])
    ids allSessionsQuery{sqStatuses = Just []} >>= (@?= [])
    ids allSessionsQuery{sqLimit = Just 2} >>= (@?= map (.smSessionId) [other, child])
    ids allSessionsQuery{sqUpdatedBefore = Just child.smUpdatedAt} >>= (@?= [parent.smSessionId])
    -- The relation (todos/helper-call-modes.md §7.1): a child with none recorded is a call child.
    helper <- store backend (\m -> m{smAgent = Just "b", smParent = Just parent.smSessionId, smRelation = Just RelationDetached, smHelperCall = Just helperCall})
    ids allSessionsQuery{sqRelation = Just RelationDetached} >>= (@?= [helper.smSessionId])
    ids allSessionsQuery{sqRelation = Just RelationCall} >>= (@?= [child.smSessionId])
    ids allSessionsQuery{sqParent = Just parent.smSessionId, sqRelation = Just RelationDetached} >>= (@?= [helper.smSessionId])
    Just (_, reread) <- backend.sbLoadMeta helper.smSessionId
    (reread.smRelation, reread.smHelperCall) @?= (Just RelationDetached, Just helperCall)
    -- Archives (§5.4) are left out by a query that hides them, unless it asks for them.
    archive <- store backend (\m -> m{smAgent = Just "a", smParent = Just parent.smSessionId, smRelation = Just RelationArchive})
    ids allSessionsQuery{sqParent = Just parent.smSessionId} >>= (@?= map (.smSessionId) [archive, helper, child])
    ids allSessionsQuery{sqParent = Just parent.smSessionId, sqHideArchives = True} >>= (@?= map (.smSessionId) [helper, child])
    ids allSessionsQuery{sqHideArchives = True, sqRelation = Just RelationArchive} >>= (@?= [archive.smSessionId])
    ids allSessionsQuery{sqHideArchives = True, sqAgent = Just "a"} >>= (@?= map (.smSessionId) [other, parent])
  where
    helperCall = HelperCallInfo [] [] (Map.fromList [("tenant", Aeson.String "acme")]) True ReportNone (Just HelperFork) NoNarrow

    store :: SessionBackend -> (SessionMeta -> SessionMeta) -> IO SessionMeta
    store backend f = do
        sid <- newSessionId
        sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
        now <- getCurrentTime
        expectRight =<< backend.sbCompareAndStore (f (freshSessionMeta sid now)) sess

{- | The @sessions@ table as migration 5 left it, with a root and a child
stored: migration 6 adds the columns, and the old rows read back unchanged.
-}
relationMigrationTest :: String -> Assertion
relationMigrationTest baseUrl = withDatabase baseUrl $ \url -> do
    -- A current schema, taken back to what it was before migration 6.
    withPostgresStores url $ \_ -> pure ()
    rootSid <- newSessionId
    childSid <- newSessionId
    bracket (connectPostgreSQL url) close $ \conn -> do
        void $ execute_ conn "ALTER TABLE sessions DROP COLUMN relation, DROP COLUMN helper_call"
        void $ execute_ conn "DELETE FROM schema_migrations WHERE component = 'sessions' AND version = 6"
        now <- getCurrentTime
        rootSess <- newSessionFromPrompt rootSid (SystemPrompt "sys") [] (UserQuery "hello" [])
        childSess <- newSessionFromPrompt childSid (SystemPrompt "sys") [] (UserQuery "help" [])
        let insert :: SessionId -> Session -> Maybe SessionId -> IO ()
            insert sid sess parent =
                void $
                    execute
                        conn
                        "INSERT INTO sessions (session_id, created_at, updated_at, json, agent_slug, parent_session_id, status, version) VALUES (?, ?, ?, ?, 'pg-test', ?, 'ready', 1)"
                        (jsonText (Aeson.toJSON sid), now, now, lazyText (Aeson.encode sess), fmap (jsonText . Aeson.toJSON) parent)
        insert rootSid rootSess Nothing
        insert childSid childSess (Just rootSid)
    withPostgresStores url $ \stores -> do
        let backend = stores.hsSessions
        Just (_, rootMeta) <- backend.sbLoadMeta rootSid
        Just (_, childMeta) <- backend.sbLoadMeta childSid
        (rootMeta.smRelation, rootMeta.smHelperCall) @?= (Nothing, Nothing)
        (childMeta.smRelation, childMeta.smParent) @?= (Nothing, Just rootSid)
        effectiveRelation childMeta @?= Just RelationCall
        (map (.smSessionId) <$> backend.sbQuery allSessionsQuery{sqRelation = Just RelationCall}) >>= (@?= [childSid])
    bracket (connectPostgreSQL url) close $ \conn -> do
        rows <- query_ conn "SELECT version FROM schema_migrations WHERE component = 'sessions' ORDER BY version" :: IO [Only Int]
        map fromOnly rows @?= [1 .. 11]
  where
    jsonText :: Aeson.Value -> Text
    jsonText (Aeson.String t) = t
    jsonText other = lazyText (Aeson.encode other)
    lazyText = TextEncoding.decodeUtf8 . LByteString.toStrict

{- | The @cause@ column: added to a database that lacks it, whose failed
sessions have none; filled by a run that fails; read by another process;
not believed once a server that does not know it has written the session;
cleared by a run that works.
-}
causeTest :: String -> Assertion
causeTest baseUrl = withDatabase baseUrl $ \url -> do
    withPostgresStores url $ \_ -> pure ()
    sid <- newSessionId
    bracket (connectPostgreSQL url) close $ \conn -> do
        void $ execute_ conn "ALTER TABLE sessions DROP COLUMN cause"
        void $ execute_ conn "DELETE FROM schema_migrations WHERE component = 'sessions' AND version = 9"
        now <- getCurrentTime
        sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
        void $
            execute
                conn
                "INSERT INTO sessions (session_id, created_at, updated_at, json, agent_slug, status, status_detail, version) VALUES (?, ?, ?, ?, 'pg-test', 'failed', 'why', 1)"
                (conversationIdToText (sessionIdToConversationId sid), now, now, TextEncoding.decodeUtf8 (LByteString.toStrict (Aeson.encode sess)))
    withSystemTempDirectory "agents-postgres" $ \dir -> withTwoProcesses url $ \stores other -> do
        let agentFile = dir </> "agent.json"
            keysFile = dir </> "keys.json"
            seen :: HostStores -> IO (SessionStatus, Maybe Text, Maybe FailureCause)
            seen from = maybe (assertFailure "gone") (\(_, m) -> pure (m.smStatus, m.smStatusDetail, m.smCause)) =<< from.hsSessions.sbLoadMeta sid
            timedOut = Just (FailureCause LlmTimeout (Just 30))
        seen stores >>= (@?= (StatusFailed, Just "why", Nothing))
        LByteString.writeFile agentFile $ Aeson.encode $ Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= agentConfig]
        writeFile keysFile "{\"keys\": [{\"id\": \"none\", \"value\": \"unused\"}]}"
        answers <- newIORef False
        let model _ = readIORef answers >>= \ok -> if ok then pure (LlmResponse (Just "fine") Nothing Aeson.Null Nothing, []) else throwIO (LlmCallFailed (FailureCause LlmTimeout (Just 30)) "no answer in time")
            cfg = (defaultHostConfig [agentFile] (Just keysFile) "unused.db"){hcCompletion = Just (const model)}
        withHostStores cfg stores silent $ \host -> withSessionRunner host $ \runner -> do
            let again = expectRight =<< resume runner sid UntilBlocked Map.empty
            _ <- again
            _ <- expectRight =<< awaitRun runner sid 5
            seen other >>= (@?= (StatusFailed, Just "no answer in time", timedOut))
            [listed] <- other.hsSessions.sbQuery allSessionsQuery
            listed.smCause @?= timedOut
            bracket (connectPostgreSQL url) close $ \conn ->
                void $ execute_ conn "UPDATE sessions SET status_detail = 'an older server failed', version = version + 1"
            seen other >>= (@?= (StatusFailed, Just "an older server failed", Nothing))
            _ <- again
            _ <- expectRight =<< awaitRun runner sid 5
            seen other >>= (@?= (StatusFailed, Just "no answer in time", timedOut))
            writeIORef answers True
            _ <- again
            _ <- expectRight =<< awaitRun runner sid 5
            seen other >>= (@?= (StatusIdle, Nothing, Nothing))

{- | A lead agent calls its reviewer helper detached, from agent files, on
Postgres stores: the call returns at once, the helper's report starts a run
on the idle lead, and the relation is stored.
-}
detachedHelperTest :: String -> Assertion
detachedHelperTest baseUrl = withDatabase baseUrl $ \url -> withSystemTempDirectory "agents-pg-helpers" $ \dir -> do
    let agentFile slug extra =
            Aeson.object
                [ "tag" .= ("OpenAIAgentDescription" :: Text)
                , "contents"
                    .= Aeson.object
                        ( [ "slug" .= (slug :: Text)
                          , "apiKeyId" .= ("none" :: Text)
                          , "flavor" .= ("OpenAIv1" :: Text)
                          , "modelUrl" .= ("http://127.0.0.1:1" :: Text)
                          , "modelName" .= ("mock" :: Text)
                          , "announce" .= ("a test agent" :: Text)
                          , "systemPrompt" .= ["You are a test" :: Text]
                          , "builtinToolboxes" .= ([] :: [Text])
                          , "mcpServers" .= ([] :: [Text])
                          ]
                            <> extra
                        )
                ]
        reference = Aeson.object ["slug" .= ("reviewer" :: Text), "path" .= ("reviewer.json" :: Text), "call-modes" .= (["return", "detached"] :: [Text])]
        detachedCall =
            LlmToolCall $
                Aeson.object
                    [ "id" .= ("call_detached" :: Text)
                    , "type" .= ("function" :: Text)
                    , "function" .= Aeson.object ["name" .= ("io_prompt_agent_reviewer" :: Text), "arguments" .= ("{\"what\": \"review\", \"mode\": \"detached\"}" :: Text)]
                    ]
        say :: Text -> IO (LlmResponse, [LlmToolCall])
        say txt = pure (LlmResponse (Just txt) Nothing Aeson.Null Nothing, [])
        script :: OSAgentNode -> Completion
        script node completion
            | Base.slug node.osNodeConfig == "reviewer" = say "reviewed on postgres"
            | not (null completion.completeToolResponses) = say "ok"
            | maybe False (\(UserQuery q _) -> "[helper" `Text.isInfixOf` q) completion.completeQuery = say "all done"
            | otherwise = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [detachedCall])
    LByteString.writeFile (dir </> "lead.json") (Aeson.encode (agentFile "lead" ["extraAgents" .= [reference]]))
    LByteString.writeFile (dir </> "reviewer.json") (Aeson.encode (agentFile "reviewer" []))
    writeFile (dir </> "keys.json") "{\"keys\": []}"
    let cfg = (defaultHostConfig [dir </> "lead.json"] (Just (dir </> "keys.json")) "unused.db"){hcCompletion = Just script}
    withPostgresStores url $ \stores ->
        withHostStores cfg stores silent $ \host ->
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "lead" (NewMessage "go" [] False) (Just UntilBlocked)
                let lead = meta.smSessionId
                    lastAnswers sid =
                        getSession runner sid >>= \case
                            Just (sess, m) -> pure (m.smStatus, [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText]])
                            Nothing -> pure (StatusFailed, [])
                    waitFor :: IO Bool -> IO ()
                    waitFor check = go (250 :: Int)
                      where
                        go 0 = assertFailure "condition not reached in time"
                        go n = check >>= \ok -> if ok then pure () else threadDelay 20_000 >> go (n - 1)
                waitFor $ (\(status, texts) -> status == StatusIdle && take 1 texts == ["all done"]) <$> lastAnswers lead
                [child] <- listSessions runner allSessionsQuery{sqParent = Just lead, sqRelation = Just RelationDetached}
                child.smAgent @?= Just "reviewer"
                Just (leadSess, _) <- getSession runner lead
                let reports = [e | UserTurn content _ <- leadSess.turns, e <- content.userMail, HelperReport{} <- [e.envBody]]
                map (.envFrom) reports @?= [FromSession child.smSessionId (Just "reviewer")]
                -- The parent is deleted with its idle helper.
                plan <- expectRight =<< deleteSession runner lead DeleteCancellingRuns
                plan.dpSessions @?= [child.smSessionId, lead]

concurrentCasTest :: String -> Assertion
concurrentCasTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    let backend = stores.hsSessions
    sid <- newSessionId
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    now <- getCurrentTime
    m1 <- expectRight =<< backend.sbCompareAndStore (freshSessionMeta sid now) sess
    results <- forConcurrently [1 :: Int .. 16] $ \_ -> backend.sbCompareAndStore m1 sess
    length [() | Right _ <- results] @?= 1
    Just (_, final) <- backend.sbLoadMeta sid
    final.smVersion @?= 2

-- | The agent the runner test serves.
agentConfig :: Aeson.Value
agentConfig =
    Aeson.object
        [ "slug" .= ("pg-test" :: Text)
        , "apiKeyId" .= ("none" :: Text)
        , "flavor" .= ("OpenAIv1" :: Text)
        , "modelUrl" .= ("http://127.0.0.1:1" :: Text)
        , "modelName" .= ("mock" :: Text)
        , "announce" .= ("a test agent" :: Text)
        , "systemPrompt" .= ["You are a test" :: Text]
        , "builtinToolboxes" .= ([] :: [Text])
        , "mcpServers" .= ([] :: [Text])
        , "sessionNarrowing" .= True
        , "executionMode" .= ("asynchronous" :: Text)
        , "toolCallPolicyConfig" .= Aeson.object ["default" .= Aeson.object ["tag" .= ("defer" :: Text), "reason" .= ("external" :: Text)], "rules" .= ([] :: [Text])]
        ]

runnerTest :: String -> Assertion
runnerTest baseUrl = withDatabase baseUrl $ \url -> withSystemTempDirectory "agents-pg-host" $ \dir -> do
    let agentFile = dir </> "agent.json"
        keysFile = dir </> "keys.json"
    LByteString.writeFile agentFile $ Aeson.encode $ Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= agentConfig]
    writeFile keysFile "{\"keys\": []}"
    let cfg = (defaultHostConfig [agentFile] (Just keysFile) "unused.db"){hcCompletion = Just (const (firstThen [remoteCall "call_1"]))}
    withPostgresStores url $ \stores ->
        withHostStores cfg stores silent $ \host ->
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSessionAs runner (Just "alice") "pg-test" (Just (NewMessage "fetch it" [] False)) (Just UntilBlocked) Map.empty
                let sid = meta.smSessionId
                (blocked, _) <- expectRight =<< awaitRun runner sid 5
                blocked.smStatus @?= StatusWaitingExternal
                Just (sess, _) <- getSession runner sid
                token <- case [t | v <- pendingDeferredCalls sess, Just t <- [v.dcvToken]] of
                    [t] -> pure t
                    other -> assertFailure ("expected one token, got " <> show (length other))
                stores.hsContinuations.csFindSession token >>= (@?= Just sid)
                _ <- expectRight =<< completeCall runner token (TextResponse "42") True Map.empty
                (idle, _) <- expectRight =<< awaitRun runner sid 5
                idle.smStatus @?= StatusIdle
                again <- completeCall runner token (TextResponse "43") True Map.empty
                again @?= Left (TokenAlreadyCompleted token)
                plan <- expectRight =<< deleteSession runner sid DeleteForReal
                plan @?= DeletionPlan [sid] 1 False 0 0
                stores.hsContinuations.csCountSession sid >>= (@?= 0)
                getSession runner sid >>= \case
                    Nothing -> pure ()
                    Just _ -> assertFailure "the session survived its deletion"

agentStoreTest :: String -> Assertion
agentStoreTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    agentStore <- maybe (assertFailure "no agent store") pure stores.hsAgents
    agent <- either (assertFailure . ("bad config: " <>)) pure (Aeson.parseEither Aeson.parseJSON agentConfig)
    first <- agentStore.asPut (Just "alice") agent Map.empty
    first.saUpdatedBy @?= Just "alice"
    let files = Map.fromList [("tools/greet.sh", "#!/bin/sh\necho hello\n")]
    _ <- agentStore.asPut Nothing agent files
    listed <- agentStore.asList
    map (\sa -> (Base.slug sa.saConfig, sa.saUpdatedBy, sa.saFiles)) listed @?= [("pg-test", Nothing, files)]
    agentStore.asDelete "pg-test" >>= (@?= True)
    agentStore.asDelete "pg-test" >>= (@?= False)
    agentStore.asList >>= (@?= 0) . length

-- | 'System.Agents.Postgres.mkPostgresMailStore', hydrating a fresh
-- durable mailbox from what an earlier one wrote (mirrors how the runner
-- re-hydrates a session's mailbox on load).
sandboxStoreTest :: String -> Assertion
sandboxStoreTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    sid <- newSessionId
    now <- getCurrentTime
    let st = stores.hsSandboxes
        rec0 = SandboxRecord "podman" SbRunning Nothing (defaultSandboxSpec "debian:13") (Just (InstanceRef "podman" (SandboxHostId "h") "agents-x")) (SandboxHostId "h") Nothing Nothing True (Just now) Nothing ["web p_1"] Nothing Nothing
        origin = SandboxOrigin sid "snap_0" now (Just 4) False (Just "told")
        row = SnapshotRow "snap_1" sid "podman" (SandboxHostId "h") "local" "h" SnapshotFilesystem "localhost/agents-exe/x:1" Nothing 4 ReasonIdle (Just "l") now (Just 42)
    st.sstPut sid rec0
    st.sstGet sid >>= (@?= Just rec0)
    -- a session started from another one's files
    st.sstPut sid rec0{recOrigin = Just origin, recStoppedAs = Just "snap_0"}
    st.sstGet sid >>= (@?= Just rec0{recOrigin = Just origin, recStoppedAs = Just "snap_0"})
    st.sstPut sid rec0{recState = SbSnapshotted, recInstance = Nothing, recSnapshot = Just "snap_1"}
    fmap (.recState) <$> st.sstGet sid >>= (@?= Just SbSnapshotted)
    st.sstPutSnapshot row
    st.sstSnapshots >>= (@?= [row])
    map fst <$> st.sstList >>= (@?= [sid])
    st.sstDeleteSnapshot "snap_1"
    st.sstDelete sid
    st.sstSnapshots >>= (@?= [])
    st.sstGet sid >>= (@?= Nothing)

{- | A database made from another as a template is what a restored copy is: the
same rows, elsewhere. A renamed one is still itself.
-}
sandboxIdentityTest :: String -> Assertion
sandboxIdentityTest baseUrl = withDatabase baseUrl $ \url -> do
    let identityOf u = withPostgresStores u (pure . (.sstIdentity) . (.hsSandboxes))
        name = Char8.unpack (snd (Char8.breakEnd (== '/') url))
        other suffix = Char8.pack (baseUrl <> "/" <> name <> suffix)
        run q = bracket (connectPostgreSQL (Char8.pack (baseUrl <> "/postgres"))) close $ \c -> void $ execute_ c (fromString q)
    (first, second) <- withTwoProcesses url $ \a b -> do
        let sa = a.hsSandboxes
            sb = b.hsSandboxes
        now <- getCurrentTime
        sa.sstMade "instance:x" now
        sa.sstMade "instance:y" now
        sb.sstForget "instance:y"
        Map.keys <$> sb.sstMadeNames >>= (@?= ["instance:x"])
        pure (sa.sstIdentity, sb.sstIdentity)
    first.siId @?= second.siId
    run ("CREATE DATABASE " <> name <> "_copy TEMPLATE " <> name)
    copied <- identityOf (other "_copy")
    assertBool "an id of its own" (copied.siId /= first.siId)
    copied.siCopyOf @?= Just first.siId
    withPostgresStores (other "_copy") $ \c -> Map.null <$> c.hsSandboxes.sstMadeNames >>= (@?= True)
    (.siId) <$> identityOf (other "_copy") >>= (@?= copied.siId)
    run ("DROP DATABASE " <> name <> "_copy WITH (FORCE)")
    identityOf url >>= (@?= first)
    run ("ALTER DATABASE " <> name <> " RENAME TO " <> name <> "_moved")
    (.siId) <$> identityOf (other "_moved") >>= (@?= first.siId)
    run ("ALTER DATABASE " <> name <> "_moved RENAME TO " <> name)

-- | The agent of the sandbox tests: a sandbox stopped as soon as it is idle.
sandboxAgentFile :: FilePath -> IO FilePath
sandboxAgentFile dir = do
    let path = dir </> "sandboxed.json"
        contents = case agentConfig of
            Aeson.Object o ->
                Aeson.Object
                    ( KeyMapA.insert "slug" (Aeson.String "pg-sandboxed") $
                        KeyMapA.insert "asyncYieldStrategy" (Aeson.object ["tag" .= ("yieldOnTimeout" :: Text), "milliseconds" .= (20 :: Int)]) $
                        KeyMapA.insert "toolCallPolicyConfig" (Aeson.object ["default" .= Aeson.object ["tag" .= ("runAsync" :: Text)], "rules" .= ([] :: [Text])]) $
                        KeyMapA.insert "sessionSandbox" (Aeson.object ["image" .= ("img" :: Text), "idle" .= Aeson.object ["afterSeconds" .= (0 :: Int), "then" .= ("stop" :: Text)]]) o
                    )
            other -> other
    LByteString.writeFile path (Aeson.encode (Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= contents]))
    pure path

-- | A host on these stores whose sandboxes are the in-memory fake's, on this host id.
withSandboxServer :: HostStores -> FakeSandbox -> Text -> (SessionRunner -> IO a) -> IO a
withSandboxServer stores fs hostId = withSandboxServerOf stores fs hostId answer (const (pure ()))

-- | The same, with its own LLM, and a change to the host before it runs.
withSandboxServerOf :: HostStores -> FakeSandbox -> Text -> Completion -> (Host -> IO ()) -> (SessionRunner -> IO a) -> IO a
withSandboxServerOf stores fs hostId complete change k = withSystemTempDirectory "agents-pg-sandbox" $ \dir -> do
    agentFile <- sandboxAgentFile dir
    writeFile (dir </> "keys.json") "{\"keys\": []}"
    let setup = SessionSandboxSetup (const fs.fsBackend) (Just hostId) defaultSandboxConfig
        cfg = (defaultHostConfig [agentFile] (Just (dir </> "keys.json")) "unused.db"){hcCompletion = Just (const complete), hcSessionSandbox = Just setup}
    withHostStores cfg stores silent $ \host -> change host >> withSessionRunner host k

sandboxRunnerTest :: String -> Assertion
sandboxRunnerTest baseUrl = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    withPostgresStores url $ \stores -> withSandboxServer stores fs "here" $ \runner -> do
        let st = stores.hsSandboxes
            answered sid n = waitUntil $ do
                Just (sess, meta) <- getSession runner sid
                (_, active) <- expectRight =<< awaitRun runner sid 0
                pure (meta.smStatus == StatusIdle && not active && length [() | LlmTurn _ _ <- sess.turns] >= n)
            instanceOf sid = st.sstGet sid >>= \case
                Just r | Just i <- r.recInstance -> pure i.irName
                other -> assertFailure ("no instance: " <> show (fmap (.recState) other))
        meta <- expectRight =<< createSession runner "pg-sandboxed" (NewMessage "first" [] False) (Just UntilBlocked)
        let sid = meta.smSessionId
        answered sid 1
        -- the record is on Postgres, its instance runs
        fmap (.recState) <$> st.sstGet sid >>= (@?= Just SbRunning)
        inst <- instanceOf sid
        void (fakeWrite fs inst "/work/f" "first run")
        -- idle: stopped, the instance and its files kept
        waitUntil $ sandboxIdleTick runner >> ((== Just SbStopped) . fmap (.recState) <$> st.sstGet sid)
        _ <- expectRight =<< postMessage runner sid (NewMessage "again" [] False) (Just UntilBlocked) Map.empty
        answered sid 2
        fmap (.recState) <$> st.sstGet sid >>= (@?= Just SbRunning)
        instanceOf sid >>= (@?= inst)
        fakeFileOf fs inst "/work/f" >>= (@?= Just "first run")
        -- a compaction records the files of the swap on the archive
        _ <- expectRight =<< continueSession runner sid (ContinueParams Nothing Nothing mempty True)
        waitUntil $ maybe False (isJust . (.continuedFrom) . fst) <$> getSession runner sid
        Just archive <- (>>= (.continuedFrom) . fst) <$> getSession runner sid
        archiveRec <- st.sstGet archive
        (fmap (.recState) archiveRec, isJust (archiveRec >>= (.recSnapshot))) @?= (Just SbSnapshotted, True)
        void (fakeWrite fs inst "/work/f" "after the swap")
        -- its fork gets those files
        forked <- expectRight =<< forkSession runner Nothing archive Nothing Nothing
        let f = forked.smSessionId
        (sess, fmeta) <- maybe (assertFailure "no fork") pure =<< getSession runner f
        let before = length [() | LlmTurn _ _ <- sess.turns]
        _ <-
            expectRight
                =<< if fmeta.smStatus == StatusReady
                    then resume runner f UntilBlocked Map.empty
                    else postMessage runner f (NewMessage "from the archive" [] False) (Just UntilBlocked) Map.empty
        answered f (before + 1)
        finst <- instanceOf f
        fakeFileOf fs finst "/work/f" >>= (@?= Just "first run")
        -- delete: the fork's instance, and none of the snapshots the archive points at
        plan <- expectRight =<< deleteSession runner f DeleteForReal
        (plan.dpSandboxInstances, plan.dpSandboxSnapshots) @?= (1, 0)
        Map.member finst <$> readTVarIO fs.fsInstances >>= (@?= False)
        st.sstGet f >>= (@?= Nothing) . fmap (.recState)
        -- a session that starts from a copy of the first one's files outlives it
        started <- expectRight =<< createSessionOnSandboxOf runner (Just sid) Nothing Nothing "pg-sandboxed" (Just (NewMessage "go on" [] False)) (Just UntilBlocked) Map.empty noSecurity [] Map.empty Nothing
        let n = started.smSessionId
        answered n 1
        fmap (.orSession) <$> sessionSandboxOrigin runner n >>= (@?= Just sid)
        _ <- expectRight =<< deleteSession runner archive DeleteForReal
        whenM (isJust <$> getSession runner sid) $ void (expectRight =<< deleteSession runner sid DeleteForReal)
        ninst <- instanceOf n
        fakeFileOf fs ninst "/work/f" >>= (@?= Just "after the swap")
        _ <- expectRight =<< deleteSession runner n DeleteForReal
        st.sstSnapshots >>= (@?= [])
  where
    whenM c act = c >>= \b -> if b then act else pure ()

sandboxElsewhereTest :: String -> Assertion
sandboxElsewhereTest baseUrl = withDatabase baseUrl $ \url -> do
    here <- fakeSandbox (SandboxHostId "here") "default"
    there <- fakeSandbox (SandboxHostId "there") "default"
    withTwoProcesses url $ \a b -> do
        sid <- withSandboxServer a here "here" $ \runner -> do
            meta <- expectRight =<< createSession runner "pg-sandboxed" (NewMessage "first" [] False) (Just UntilBlocked)
            waitUntil $ maybe False ((== StatusIdle) . (.smStatus) . snd) <$> getSession runner meta.smSessionId
            pure meta.smSessionId
        withSandboxServer b there "there" $ \runner -> do
            r <- postMessage runner sid (NewMessage "from the other server" [] False) (Just UntilBlocked) Map.empty
            either (Just . runnerErrorCode) (const Nothing) r @?= Just "sandbox_elsewhere"
            -- and it touched nothing of the other host's
            Map.size <$> readTVarIO there.fsInstances >>= (@?= 0)
            Map.size <$> readTVarIO here.fsInstances >>= (@?= 1)

sandboxUsesTest :: String -> Assertion
sandboxUsesTest baseUrl = withDatabase baseUrl $ \url -> withTwoProcesses url $ \a b -> do
    [s1, s2] <- mapM (const newSessionId) [1 :: Int, 2]
    let sa = a.hsSandboxes
        sb = b.hsSandboxes
        uses sid = map (\u -> (u.useServer, u.useExpired)) <$> sb.sstUses sid
    sa.sstUse "a" 60 [s1, s2]
    sb.sstUse "b" 60 [s1]
    uses s1 >>= (@?= [("a", False), ("b", False)])
    sa.sstUnuse "a" [s1]
    (,) <$> uses s1 <*> uses s2 >>= (@?= ([("a", False), ("b", False)], []))
    sa.sstUse "a" 0.1 [s1]
    threadDelay 300_000
    uses s1 >>= (@?= [("a", True), ("b", False)])
    -- renewed, it holds again
    sa.sstUse "a" 60 [s1]
    uses s1 >>= (@?= [("a", False), ("b", False)])
    sb.sstUnuse "b" []
    uses s1 >>= (@?= [("a", False)])
    sb.sstDelete s1
    uses s1 >>= (@?= [])

sandboxClaimTest :: String -> Assertion
sandboxClaimTest baseUrl = withDatabase baseUrl $ \url -> withTwoProcesses url $ \a b -> do
    sid <- newSessionId
    ca <- maybe (assertFailure "claims") pure a.hsSandboxes.sstClaims
    cb <- maybe (assertFailure "claims") pure b.hsSandboxes.sstClaims
    let rec0 = SandboxRecord "podman" SbRunning Nothing (defaultSandboxSpec "img") Nothing (SandboxHostId "h") Nothing Nothing False Nothing Nothing [] Nothing Nothing
        stored = fmap (.recState) <$> b.hsSandboxes.sstGet sid
    cb.scLook sid >>= (@?= ClaimFree)
    ca.scTake sid "a1" 60 >>= (@?= Claimed)
    cb.scLook sid >>= (@?= ClaimHeld)
    cb.scTake sid "b1" 60 >>= (@?= NotClaimed)
    -- a record that was deleted is not made again
    ca.scPut sid "a1" Nothing rec0 >>= (@?= False)
    a.hsSandboxes.sstPut sid rec0
    cb.scPut sid "b1" Nothing rec0{recState = SbFailed} >>= (@?= False)
    ca.scPut sid "a1" (Just rec0) rec0{recState = SbStopped} >>= (@?= True)
    stored >>= (@?= Just SbStopped)
    -- not as it was read
    ca.scPut sid "a1" (Just rec0) rec0{recState = SbLost} >>= (@?= False)
    stored >>= (@?= Just SbStopped)
    -- expired: still a's as long as nobody takes it
    ca.scRenew sid "a1" 0.1 >>= (@?= True)
    threadDelay 300_000
    cb.scLook sid >>= (@?= ClaimLeft)
    ca.scRenew sid "a1" 0.1 >>= (@?= True)
    threadDelay 300_000
    cb.scTake sid "b1" 60 >>= (@?= ClaimedAfter)
    ca.scRenew sid "a1" 60 >>= (@?= False)
    ca.scPut sid "a1" Nothing rec0{recState = SbLost} >>= (@?= False)
    ca.scDrop sid "a1"
    ca.scLook sid >>= (@?= ClaimHeld)
    cb.scDrop sid "b1"
    ca.scTake sid "a2" 60 >>= (@?= Claimed)
    a.hsSandboxes.sstDelete sid
    cb.scLook sid >>= (@?= ClaimFree)
    -- many at once
    others <- newSessionId
    got <- forConcurrently [1 .. 16 :: Int] $ \n -> (if even n then ca else cb).scTake others (Text.pack (show n)) 60
    length (filter (== Claimed) got) @?= 1

-- | A sandbox with a file in it, idle, and two managers on the database.
withIdleSandbox :: String -> (FakeSandbox -> SandboxManager -> SandboxManager -> SessionId -> IO a) -> IO a
withIdleSandbox baseUrl k = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let slow = fs.fsBackend{sbSnapshot = \r kind n l -> threadDelay 2_000_000 >> fs.fsBackend.sbSnapshot r kind n l}
    withTwoProcesses url $ \a b -> do
        ma <- newSandboxManager defaultSandboxConfig (singleHost slow) a.hsSandboxes
        mb <- newSandboxManager defaultSandboxConfig (singleHost slow) b.hsSandboxes
        sid <- newSessionId
        _ <- createRecord ma sid (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just IdleSnapshot} False
        inst <- expectRight =<< ensureRunning ma sid
        void (fakeWrite fs inst.irName "/work/f" "work")
        armIdle ma sid
        -- longer than its claim: it is renewed
        k fs ma{smClaimTtl = 1} mb{smClaimTtl = 1} sid

sandboxOneActsTest :: String -> Assertion
sandboxOneActsTest baseUrl = withIdleSandbox baseUrl $ \fs a b sid -> do
    acted <- forConcurrently [a, b, a, b] $ \m -> idleTick m (\_ _ -> pure (Just 1))
    concat acted @?= [sid]
    length <$> a.smStore.sstSnapshots >>= (@?= 1)
    Map.size <$> readTVarIO fs.fsInstances >>= (@?= 0)

-- | Two servers look at one container, and report it, at the same time.
sandboxMeterTest :: String -> Assertion
sandboxMeterTest baseUrl = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    mem <- newMemoryLedger
    addBucket mem "b1" (memBucket [("secs", (1e9, True))])
    env <- newBudgetEnv mem.mlLedger (mergeBucketteConfig Nothing (BudgetFlags Nothing Nothing (Just "b1") Nothing Nothing False False [] [])) False silent
    budget <- either fail pure (Aeson.eitherDecode "{\"report\": {\"container\": {\"seconds\": \"secs\"}}}")
    setBudgetSetting (BudgetOn env)
    (`finally` setBudgetSetting BudgetOff) $ withTwoProcesses url $ \a b -> do
        ma <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) a.hsSandboxes
        mb <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) b.hsSandboxes
        sid@(SessionId u) <- newSessionId
        noteAgent (Text.pack (show u)) (AgentNote Nothing "lead" "m" (Just budget) Nothing Nothing)
        _ <- createRecord ma sid (defaultSandboxSpec "img") False
        _ <- expectRight =<< ensureRunning ma sid
        forM_ [1 .. 5 :: Int] $ \_ -> do
            threadDelay 50_000
            Just r <- a.hsSandboxes.sstGet sid
            void $ forConcurrently [ma, mb, ma, mb] $ \m -> Metering.observe m.smMetering sid r >> Metering.flush m.smMetering sid
        _ <- stopNow mb sid Nothing
        void $ forConcurrently [ma, mb, ma, mb] $ \m -> Metering.flush m.smMetering sid
        lives <- Map.elems <$> readTVarIO fs.fsTimes
        booked <- readTVarIO mem.mlConsumeKeys
        sent <- Ledger.calls mem
        let life = sum [realToFrac (diffUTCTime e s) | (s, Just e) <- lives] :: Double
            once = Map.elems (Map.fromList [(key, rq.crqAmounts) | CallConsume _ rq <- sent, Just key <- [rq.crqIdempotencyKey], Map.member key booked])
            total = sum (map (Map.findWithDefault 0 "secs") once)
        assertBool (show (total, life)) (life > 0.2 && abs (total - life) < 0.005)

sandboxResumeRaceTest :: String -> Assertion
sandboxResumeRaceTest baseUrl = withIdleSandbox baseUrl $ \fs a b sid -> do
    [_, Just inst] <- forConcurrently [True, False] $ \snapshots ->
        if snapshots
            then Nothing <$ idleTick a (\_ _ -> pure (Just 1))
            else threadDelay 500_000 >> Just <$> (expectRight =<< ensureRunning b sid)
    fmap (.fbRunning) . Map.lookup inst.irName <$> readTVarIO fs.fsInstances >>= (@?= Just True)
    fakeFileOf fs inst.irName "/work/f" >>= (@?= Just "work")

{- | Two servers on the database and the machine; a third one's note, which
nobody renews, is what a server that died leaves.
-}
sandboxSharedTest :: String -> Assertion
sandboxSharedTest baseUrl = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    withTwoProcesses url $ \a b -> withSandboxServer a fs "here" $ \serverA -> do
        meta <- expectRight =<< createSessionAs serverA Nothing "pg-sandboxed" Nothing Nothing Map.empty
        let sid = meta.smSessionId
            state = fmap (.recState) <$> a.hsSandboxes.sstGet sid
        a.hsSandboxes.sstUse "third" 6 [sid]
        withSandboxServer b fs "here" $ \serverB -> do
            _ <- expectRight =<< postMessage serverA sid (NewMessage "first" [] False) (Just UntilBlocked) Map.empty
            waitUntil $ maybe False ((== StatusIdle) . (.smStatus) . snd) <$> getSession serverA sid
            waitUntil $ (== Right False) . fmap snd <$> awaitRun serverA sid 0
            sandboxIdleTick serverA >>= (@?= [])
            sandboxIdleTick serverB >>= (@?= [])
        -- B has shut down
        state >>= (@?= Just SbRunning)
        waitUntil $ (== Just SbStopped) <$> state

{- | A background call of @a@ goes on after its run, and ends. In one session
another server has started it again meanwhile, and noted nothing.
-}
sandboxEndedCallTest :: String -> Assertion
sandboxEndedCallTest baseUrl = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    gate <- newEmptyMVar
    let slow = registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription "slow" "waits for the test") (\_ (_ :: Aeson.Value) -> Char8.pack "slow result" <$ readMVar gate)) []
        call = LlmToolCall $ Aeson.object ["id" .= ("call_slow" :: Text), "type" .= ("function" :: Text), "function" .= Aeson.object ["name" .= ("io_slow" :: Text), "arguments" .= ("{}" :: Text)]]
        callsSlow completion
            | null completion.completeToolResponses = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [call])
            | otherwise = answer completion
        withSlow :: Host -> IO ()
        withSlow host = hostFileAgents host >>= mapM_ (\node -> atomically (writeTVar node.osNodeTools [slow]))
        background :: Session -> [TrackedToolCall]
        background sess = [tc | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls, tc.tcState == Running]
    withTwoProcesses url $ \a b -> withSandboxServerOf a fs "here" callsSlow withSlow $ \serverA -> do
        let state sid = fmap (.recState) <$> a.hsSandboxes.sstGet sid
            started = do
                meta <- expectRight =<< createSession serverA "pg-sandboxed" (NewMessage "go" [] False) (Just StepOnce)
                let sid = meta.smSessionId
                _ <- expectRight =<< awaitRun serverA sid 5
                _ <- expectRight =<< resume serverA sid StepOnce Map.empty
                waitUntil $ (== Right False) . fmap snd <$> awaitRun serverA sid 5
                Just (sess, _) <- getSession serverA sid
                length (background sess) @?= 1
                pure sid
            stopsNothing server = sandboxIdleTick server >>= (@?= [])
        own <- started
        moved <- started
        Just (sess, meta) <- b.hsSessions.sbLoadMeta moved
        again <- newEntityId
        let rerun = \case
                PartialUserTurn p u -> PartialUserTurn p{pTrackedToolCalls = [tc{tcEntityId = Just again} | tc <- p.pTrackedToolCalls]} u
                turn -> turn
        _ <- expectRight =<< b.hsSessions.sbCompareAndStore meta sess{turns = map rerun sess.turns}
        stopsNothing serverA
        -- its own idle check, and its shutdown
        withSandboxServer b fs "here" stopsNothing
        mapM state [own, moved] >>= (@?= [Just SbRunning, Just SbRunning])
        putMVar gate ()
        waitUntil $ heartbeat serverA >> sandboxIdleTick serverA >> (== Just SbStopped) <$> state own
        stopsNothing serverA
        state moved >>= (@?= Just SbRunning)

{- | A server that is killed while a background call runs leaves the session
stored as running, with the call; the next one takes it over at its start.
-}
sandboxLostCallTest :: String -> Assertion
sandboxLostCallTest baseUrl = withDatabase baseUrl $ \url -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    withTwoProcesses url $ \killed stores -> do
        sid <- newSessionId
        sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
        callId <- newToolCallId
        now <- getCurrentTime
        let slow = remoteCall "call_slow"
            lost = TrackedToolCall callId slow Running Nothing Nothing (AppliedPolicy (RunAsync Nothing) Nothing) Nothing False Nothing Nothing Nothing Nothing
            llm = LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Aeson.Null Nothing) [slow]) Nothing
            partial = PartialUserTurn (PartialUserTurnContent (SystemPrompt "sys") [] Nothing [lost] [] False) Nothing
        _ <- expectRight =<< killed.hsSessions.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "pg-sandboxed", smStatus = StatusRunning} sess{turns = partial : llm : sess.turns}
        mgr <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) killed.hsSandboxes
        _ <- createRecord mgr sid (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just IdleStop} False
        inst <- (.irName) <$> (expectRight =<< ensureRunning mgr sid)
        void (fakeWrite fs inst "/work/f" "work")
        withSandboxServer stores fs "here" $ \next -> do
            let state = fmap (.recState) <$> stores.hsSandboxes.sstGet sid
            state >>= (@?= Just SbRunning)
            recoverOnStartup next >>= (@?= [sid])
            waitUntil $ sandboxIdleTick next >> (== Just SbStopped) <$> state
            fakeFileOf fs inst "/work/f" >>= (@?= Just "work")
            _ <- expectRight =<< resume next sid UntilBlocked Map.empty
            waitUntil $ maybe False ((== StatusIdle) . (.smStatus) . snd) <$> getSession next sid
            Just (resumed, _) <- getSession next sid
            let told = [t | UserTurn c _ <- resumed.turns, (_, TextResponse t) <- c.userToolResponses]
            assertBool (show told) (any ("orphaned" `Text.isInfixOf`) told)

mailStoreTest :: String -> Assertion
mailStoreTest baseUrl = withDatabase baseUrl $ \url -> withPostgresStores url $ \stores -> do
    sid <- newSessionId
    mb1 <- newDurableMailbox stores.hsMail sid
    let outgoing =
            Outgoing
                { outId = Nothing
                , outStartsRun = False
                , outFrom = FromUser Nothing
                , outPriority = Normal
                , outHops = 0
                , outBody = UserMessage (UserQuery "hi" [])
                }
    r1 <- mb1.mbSend outgoing :: IO (Either SendError Receipt)
    either (assertFailure . ("send failed: " <>) . show) (const (pure ())) r1
    r2 <- mb1.mbSend outgoing{outBody = UserMessage (UserQuery "again" [])}
    either (assertFailure . ("send failed: " <>) . show) (const (pure ())) r2
    -- Simulate the session being reloaded on another process: a fresh
    -- mailbox over the same durable store.
    mb2 <- newDurableMailbox stores.hsMail sid
    unread <- atomically (awaitMail mb2 0 (const True))
    length unread @?= 2
    map envSeq unread @?= [1, 2]

-------------------------------------------------------------------------------
-- Several processes on one database
-------------------------------------------------------------------------------

-- | Two sets of stores on the database, as two processes would open them.
withTwoProcesses :: Char8.ByteString -> (HostStores -> HostStores -> IO a) -> IO a
withTwoProcesses url k = withPostgresStores url $ \a -> withPostgresStores url $ \b -> k a b

leaseTest :: String -> Assertion
leaseTest baseUrl = withDatabase baseUrl $ \url -> withTwoProcesses url $ \a b -> do
    let coA = a.hsCoordination
        coB = b.hsCoordination
    assertBool "each process has its own name" (coA.coInstance /= coB.coInstance)
    sid <- newSessionId
    coA.coAcquire sid 60 >>= (@?= LeaseNoSession)
    now <- getCurrentTime
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    _ <- expectRight =<< a.hsSessions.sbCompareAndStore (freshSessionMeta sid now){smStatus = StatusRunning} sess
    -- Stored as running by a process that left no lease: only startup recovers it.
    coB.coExpired >>= (@?= [])
    coB.coAbandoned >>= (@?= [sid])
    coA.coAcquire sid 60 >>= (@?= LeaseAcquired)
    coA.coAcquire sid 60 >>= (@?= LeaseAcquired)
    coB.coAcquire sid 60 >>= (@?= LeaseHeldBy coA.coInstance)
    coB.coHolder sid >>= (@?= Just coA.coInstance)
    coA.coHolder sid >>= (@?= Nothing)
    coB.coRenew [sid] 60 >>= (@?= [])
    coB.coRelease sid
    coB.coHolder sid >>= (@?= Just coA.coInstance)
    coB.coAbandoned >>= (@?= [])
    -- Renewed for a short while, then left to expire.
    coA.coRenew [sid] 0.2 >>= (@?= [sid])
    threadDelay 400_000
    coB.coHolder sid >>= (@?= Nothing)
    coB.coExpired >>= (@?= [sid])
    coA.coExpired >>= (@?= [])
    coB.coAcquire sid 60 >>= (@?= LeaseAcquired)
    coA.coRenew [sid] 60 >>= (@?= [])
    coA.coAcquire sid 60 >>= (@?= LeaseHeldBy coB.coInstance)
    coB.coRelease sid
    coA.coHolder sid >>= (@?= Nothing)
    coA.coAcquire sid 60 >>= (@?= LeaseAcquired)

sharedMailTest :: String -> Assertion
sharedMailTest baseUrl = withDatabase baseUrl $ \url -> withTwoProcesses url $ \a b -> do
    sid <- newSessionId
    heardByA <- newIORef []
    stop <- a.hsCoordination.coListen $ \s signal -> modifyIORef' heardByA ((s, signal) :)
    -- Both open the mailbox while it is empty: each would number from 1.
    mbA <- newDurableMailbox a.hsMail sid
    mbB <- newDurableMailbox b.hsMail sid
    let send :: Mailbox -> Text -> IO Receipt
        send mb text = expectRight =<< mb.mbSend (Outgoing Nothing False (FromUser Nothing) Normal 0 (UserMessage (UserQuery text [])))
    r1 <- send mbA "from a"
    r2 <- send mbB "from b"
    r3 <- send mbA "from a again"
    map rcptSeq [r1, r2, r3] @?= [1, 2, 3]
    -- The second send of A caught up with B's on its way.
    unreadA <- atomically (awaitMail mbA 0 (const True))
    map envSeq unreadA @?= [1, 2, 3]
    mbB.mbSync
    unreadB <- atomically (awaitMail mbB 0 (const True))
    map envSeq unreadB @?= [1, 2, 3]
    -- A hears of B's mail, and not of its own.
    waitUntil $ (== [(sid, MailAccepted)]) <$> readIORef heardByA
    stop

-- | A server on the database: its own stores, host and runner, with the given LLM.
withServerOn :: Char8.ByteString -> RunnerConfig -> (HostStores -> HostStores) -> Completion -> (SessionRunner -> IO a) -> IO a
withServerOn url config adjust completion k = withSystemTempDirectory "agents-pg-host" $ \dir -> do
    let agentFile = dir </> "agent.json"
        keysFile = dir </> "keys.json"
    LByteString.writeFile agentFile $ Aeson.encode $ Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= agentConfig]
    writeFile keysFile "{\"keys\": []}"
    let cfg = (defaultHostConfig [agentFile] (Just keysFile) "unused.db"){hcCompletion = Just (const completion)}
    withPostgresStores url $ \stores ->
        withHostStores cfg (adjust stores) silent $ \host ->
            bracket (newSessionRunnerWith config host) shutdownSessionRunner k

twoServersTest :: String -> Assertion
twoServersTest baseUrl = withDatabase baseUrl $ \url -> do
    gate <- newGate
    withServerOn url defaultRunnerConfig id (gated gate) $ \serverA ->
        withServerOn url defaultRunnerConfig id answer $ \serverB -> do
            meta <- expectRight =<< createSessionAs serverA (Just "alice") "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty
            let sid = meta.smSessionId
            readMVar gate.gateEntered
            -- Starting next to a live server recovers nothing of what it runs.
            recoverOnStartup serverB >>= (@?= [])
            resume serverB sid UntilBlocked Map.empty >>= (@?= Left (RunInProgress sid)) . void
            deleteSession serverB sid DeleteForReal >>= (@?= Left (RunInProgress sid)) . void
            (rsActiveRuns <$> runnerStats serverB) >>= (@?= 0)
            (running, active) <- expectRight =<< awaitRun serverB sid 0.2
            running.smStatus @?= StatusRunning
            assertBool "the run counts as active from the other server" active
            -- A message for the busy session becomes mail, which its owner hears of.
            _ <- expectRight =<< postMessage serverB sid (NewMessage "one more thing" [] False) (Just UntilBlocked) Map.empty
            waitUntil $ do
                mail <- either (const []) id <$> listMail serverA sid False
                pure ([q | UserMessage (UserQuery q _) <- map (.envBody) mail] == ["one more thing"])
            -- The other server follows the run: its events, and its end.
            next <- subscribeSession serverB sid
            openGate gate
            (done, stillActive) <- expectRight =<< awaitRun serverB sid 10
            assertBool "the run stopped" (not stillActive)
            assertBool ("the session is not running: " <> show done.smStatus) (done.smStatus /= StatusRunning)
            -- The message came too late for that run; the owner's next one read it.
            waitUntil $ either (const False) null <$> listMail serverB sid True
            kinds <- drainKinds next
            assertBool ("session.updated was forwarded: " <> show kinds) ("session.updated" `elem` kinds)
            -- Released: the other server runs the session now.
            waitUntil $ (== Right False) . fmap snd <$> awaitRun serverA sid 0
            Just (_, before) <- getSession serverB sid
            _ <-
                expectRight
                    =<< if before.smStatus == StatusIdle
                        then postMessage serverB sid (NewMessage "again" [] False) (Just UntilBlocked) Map.empty
                        else resume serverB sid UntilBlocked Map.empty
            (final, _) <- expectRight =<< awaitRun serverB sid 10
            final.smStatus @?= StatusIdle
  where
    drainKinds :: IO Event -> IO [Text]
    drainKinds next =
        timeoutIO 300_000 next >>= \case
            Nothing -> pure []
            Just ev -> (eventKind ev.evBody :) <$> drainKinds next

{- | What a server accepted is read by exactly one turn, whichever server runs
the session at that moment. A refused message is posted again, as a client does.
-}
messageRaceTest :: String -> Assertion
messageRaceTest baseUrl = withDatabase baseUrl $ \url -> do
    let complete c = threadDelay 2_000 >> answer c
    withServerOn url defaultRunnerConfig id complete $ \serverA ->
        withServerOn url defaultRunnerConfig id complete $ \serverB -> do
            meta <- expectRight =<< createSessionAs serverA Nothing "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty
            let sid = meta.smSessionId
                post server text tries =
                    postMessage server sid (NewMessage text [] False) (Just UntilBlocked) Map.empty >>= \case
                        Right _ -> pure ()
                        Left err
                            | tries > (0 :: Int) -> threadDelay 5_000 >> post server text (tries - 1)
                            | otherwise -> assertFailure ("refused: " <> show err)
                texts = ["message<" <> Text.pack (show n) <> ">" | n <- [1 .. 60 :: Int]]
            forM_ (zip [1 :: Int ..] texts) $ \(n, text) -> do
                threadDelay ((n * 1_370) `mod` 25_000)
                post (if even (n `div` 2) then serverA else serverB) text 200
            waitUntil $ do
                Just (_, now) <- getSession serverA sid
                left <- either (const []) id <$> listMail serverB sid True
                pure (now.smStatus == StatusIdle && null left)
            Just (sess, _) <- getSession serverA sid
            let asked = Text.unlines [q | UserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.userQuery]]
            [(t, Text.count t asked) | t <- texts, Text.count t asked /= 1] @?= []

resumeAfterPauseTest :: String -> Assertion
resumeAfterPauseTest baseUrl = withDatabase baseUrl $ \url -> do
    asked <- newEmptyMVar
    release <- newEmptyMVar
    let held c = putMVar asked () >> takeMVar release >> answer c
    withServerOn url defaultRunnerConfig id held $ \serverA -> withServerOn url defaultRunnerConfig id answer $ \serverB -> do
        meta <- expectRight =<< createSessionAs serverA Nothing "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty
        let sid = meta.smSessionId
            statusIs status = waitUntil $ maybe False ((== status) . (.smStatus) . snd) <$> getSession serverB sid
            pause server = void $ expectRight =<< pauseSession server sid
            mail server text = void $ expectRight =<< sendMail server sid Nothing Normal (UserMessage (UserQuery text []))
            unread = either (const []) (map (.envBody)) <$> listMail serverB sid True
        takeMVar asked
        pause serverB
        _ <- expectRight =<< postMessage serverB sid (NewMessage "first" [] False) (Just UntilBlocked) Map.empty
        putMVar release ()
        statusIs StatusPaused
        waitUntil $ (== Right False) . fmap snd <$> awaitRun serverA sid 0
        -- paused already: nothing acts on these
        pause serverB
        mail serverB "second"
        pause serverA
        _ <- expectRight =<< resume serverA sid UntilBlocked Map.empty
        takeMVar asked
        pause serverB
        putMVar release ()
        statusIs StatusPaused
        _ <- expectRight =<< resume serverB sid UntilBlocked Map.empty
        statusIs StatusIdle
        unread >>= (@?= [])
        Just (sess, _) <- getSession serverB sid
        let texts = Text.unlines [q | UserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.userQuery]]
        [Text.count t texts | t <- ["first", "second"]] @?= [1, 1]

narrowedTest :: String -> Assertion
narrowedTest baseUrl = withDatabase baseUrl $ \url -> do
    seen <- newIORef []
    let recording c = modifyIORef' seen ((c.completePrompt, length c.completeTools) :) >> answer c
        narrow = SessionNarrow (Just "only review") ["look_up"] Nothing
        tool n = DeclaredToolSpec n "looks" (Aeson.object ["type" .= ("object" :: Text)])
    withServerOn url defaultRunnerConfig id recording $ \serverA -> withServerOn url defaultRunnerConfig id recording $ \serverB -> do
        meta <- expectRight =<< createSessionWithNarrow serverA Nothing Nothing "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty noSecurity [tool "look_up", tool "look_down"] Map.empty (Just narrow)
        let sid = meta.smSessionId
            go server = do
                _ <- expectRight =<< postMessage server sid (NewMessage "again" [] False) (Just UntilBlocked) Map.empty
                expectRight =<< awaitRun server sid 10
        _ <- expectRight =<< awaitRun serverA sid 10
        (there, _) <- go serverB
        smNarrow there @?= Narrowed narrow{narrowAgent = Just "pg-test"}
        requests <- readIORef seen
        length requests @?= 2
        forM_ requests $ \(SystemPrompt said, tools) -> do
            tools @?= 1
            assertBool (show said) ("only review" `Text.isInfixOf` said)
        bracket (connectPostgreSQL url) close $ \conn -> void $ execute_ conn "UPDATE sessions SET helper_call = '{\"narrow\": 1}'"
        withServerOn url defaultRunnerConfig id recording $ \serverC -> do
            outcome <- postMessage serverC sid (NewMessage "again" [] False) (Just UntilBlocked) Map.empty
            _ <- awaitRun serverC sid 10
            Just (_, lost) <- getSession serverC sid
            assertBool (show (void outcome, lost)) (either (const True) (const False) outcome || lost.smStatus == StatusFailed)
        length <$> readIORef seen >>= (@?= 2)

-- | The budget a session brought is there for another server: all but the key.
sessionBudgetTest :: String -> Assertion
sessionBudgetTest baseUrl = withDatabase baseUrl $ \url -> do
    let budget = SessionBudget "https://budget.example.com" "b-1" (Map.singleton "project" "red") "root" Nothing
    sid <- newSessionId
    tid <- newTurnId
    now <- getCurrentTime
    let sess = Session [] sid Nothing tid Nothing Nothing 0 Nothing
    withPostgresStores url $ \stores -> do
        first <- stores.hsSessions.sbCompareAndStore (freshSessionMeta sid now){smBudget = Just budget} sess
        either (assertFailure . show) (const (pure ())) first
    withPostgresStores url $ \stores -> do
        Just (_, once) <- stores.hsSessions.sbLoadMeta sid
        once.smBudget @?= Just budget
        second <- stores.hsSessions.sbCompareAndStore once{smStatus = StatusIdle} sess
        either (assertFailure . show) (const (pure ())) second
        Just (_, twice) <- stores.hsSessions.sbLoadMeta sid
        twice.smBudget @?= Just budget

expectedAddressTest :: String -> Assertion
expectedAddressTest baseUrl = withDatabase baseUrl $ \url -> do
    calls <- newIORef (0 :: Int)
    let counting c = modifyIORef' calls (+ 1) >> answer c
        elsewhere = "https://elsewhere.example.com/v1"
        moved = Aeson.encode $ Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= withUrl elsewhere agentConfig]
        withUrl u = \case
            Aeson.Object o -> Aeson.Object (KeyMapA.insert "modelUrl" (Aeson.String u) o)
            v -> v
        here = case agentConfig of
            Aeson.Object o | Just (Aeson.String u) <- KeyMapA.lookup "modelUrl" o -> either (error . show) id (parseExpectedAddress u)
            _ -> error "no address"
        withMovedServer k = withSystemTempDirectory "agents-pg-host" $ \dir -> do
            LByteString.writeFile (dir </> "agent.json") moved
            writeFile (dir </> "keys.json") "{\"keys\": []}"
            withPostgresStores url $ \stores ->
                withHostStores (defaultHostConfig [dir </> "agent.json"] (Just (dir </> "keys.json")) "unused.db"){hcCompletion = Just (const counting)} stores silent $ \host ->
                    bracket (newSessionRunnerWith defaultRunnerConfig host) shutdownSessionRunner k
        say server sid = fmap void (postMessage server sid (NewMessage "again" [] False) (Just UntilBlocked) Map.empty)
        code = either runnerErrorCode (const "ran")
    withServerOn url defaultRunnerConfig id counting $ \serverA -> withMovedServer $ \serverB -> do
        refused <- createSessionExpecting serverB (Just here) Nothing Nothing Nothing "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty noSecurity [] Map.empty Nothing
        code refused @?= "model_address_mismatch"
        meta <- expectRight =<< createSessionExpecting serverA (Just here) Nothing Nothing Nothing "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty noSecurity [] Map.empty Nothing
        let sid = meta.smSessionId
        _ <- expectRight =<< awaitRun serverA sid 10
        readIORef calls >>= (@?= 1)
        say serverB sid >>= (@?= "model_address_mismatch") . code
        resume serverB sid UntilBlocked Map.empty >>= (@?= "model_address_mismatch") . code
        readIORef calls >>= (@?= 1)
        say serverA sid >>= (@?= "ran") . code
        _ <- expectRight =<< awaitRun serverA sid 10
        readIORef calls >>= (@?= 2)
        bracket (connectPostgreSQL url) close $ \conn -> void $ execute_ conn "UPDATE sessions SET expected_address = 'nonsense'"
    withServerOn url defaultRunnerConfig id counting $ \serverC -> do
        sid <- maybe (assertFailure "no session") (pure . (.smSessionId)) . listToMaybe =<< listSessions serverC allSessionsQuery
        say serverC sid >>= (@?= "model_address_mismatch") . code
    readIORef calls >>= (@?= 2)

takeOverTest :: String -> Assertion
takeOverTest baseUrl = withDatabase baseUrl $ \url -> do
    gate <- newGate
    cutOff <- newIORef False
    -- A server that can be cut off from its leases: it stops renewing, as a
    -- dead one would, while its run is still in memory.
    let flaky stores =
            stores
                { hsCoordination =
                    stores.hsCoordination
                        { coRenew = \sids ttl -> do
                            cut <- readIORef cutOff
                            when cut $ throwIO (userError "cut off")
                            stores.hsCoordination.coRenew sids ttl
                        }
                }
        config = defaultRunnerConfig{rcLeaseTtl = 1}
    withServerOn url config flaky (gated gate) $ \serverA ->
        withServerOn url config id answer $ \serverB -> do
            meta <- expectRight =<< createSessionAs serverA (Just "alice") "pg-test" (Just (NewMessage "hello" [] False)) (Just UntilBlocked) Map.empty
            let sid = meta.smSessionId
            readMVar gate.gateEntered
            -- Renewed: well past the lease's duration, the run is still A's.
            threadDelay 1_500_000
            resume serverB sid UntilBlocked Map.empty >>= (@?= Left (RunInProgress sid)) . void
            writeIORef cutOff True
            -- B's own heartbeat takes the session over, once the lease expired.
            waitUntil $ maybe False ((== StatusReady) . (.smStatus) . snd) <$> getSession serverB sid
            _ <- expectRight =<< resume serverB sid UntilBlocked Map.empty
            (done, _) <- expectRight =<< awaitRun serverB sid 10
            done.smStatus @?= StatusIdle
            -- A comes back: it finds the lease gone, and stores nothing.
            writeIORef cutOff False
            openGate gate
            waitUntil $ (== 0) . rsActiveRuns <$> runnerStats serverA
            Just (_, late) <- getSession serverA sid
            late.smStatus @?= StatusIdle
            late.smVersion @?= done.smVersion

data Gate = Gate
    { gateEntered :: MVar ()
    , gateOpen :: MVar ()
    }

newGate :: IO Gate
newGate = Gate <$> newEmptyMVar <*> newEmptyMVar

openGate :: Gate -> IO ()
openGate gate = putMVar gate.gateOpen ()

-- | An LLM that answers once the gate is open.
gated :: Gate -> Completion
gated gate completion = do
    void $ tryPutMVar gate.gateEntered ()
    readMVar gate.gateOpen
    answer completion

-- | An LLM that answers at once, calling no tool.
answer :: Completion
answer _ = pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])

-- | Poll a condition every 20ms for up to 10 seconds.
waitUntil :: IO Bool -> Assertion
waitUntil check = go (500 :: Int)
  where
    go 0 = assertFailure "condition not reached in time"
    go n = do
        ok <- check
        if ok then pure () else threadDelay 20_000 >> go (n - 1)

timeoutIO :: Int -> IO a -> IO (Maybe a)
timeoutIO = timeout

-------------------------------------------------------------------------------
-- Mock LLM
-------------------------------------------------------------------------------

-- | The first completion of a turn calls the tools; the next one answers.
firstThen :: [LlmToolCall] -> Completion
firstThen calls completion
    | null completion.completeToolResponses = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, calls)
    | otherwise = pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])

remoteCall :: Text -> LlmToolCall
remoteCall callId =
    LlmToolCall $
        Aeson.object
            [ "id" .= callId
            , "type" .= ("function" :: Text)
            , "function" .= Aeson.object ["name" .= ("fetch_remote" :: Text), "arguments" .= ("{}" :: Text)]
            ]

-------------------------------------------------------------------------------
-- Postgres server
-------------------------------------------------------------------------------

-- | How to get a server: an existing one, a throwaway cluster, or none.
findServer :: IO (Maybe ((String -> IO ()) -> IO ()))
findServer =
    lookupEnv "AGENTS_TEST_POSTGRES_URL" >>= \case
        Just url -> pure $ Just ($ url)
        Nothing -> do
            bindir <- try (readProcess "pg_config" ["--bindir"] "")
            case bindir of
                Left (_ :: IOException) -> pure Nothing
                Right out -> do
                    let dir = takeWhile (/= '\n') out
                    found <- doesFileExist (dir </> "initdb")
                    pure $ if found then Just (withCluster dir) else Nothing

-- | A cluster in a temporary directory, stopped afterwards.
withCluster :: FilePath -> (String -> IO ()) -> IO ()
withCluster bindir k = withSystemTempDirectory "agents-pg" $ \dir -> do
    let dataDir = dir </> "data"
    port <- freePort
    _ <- readProcess (bindir </> "initdb") ["-D", dataDir, "-A", "trust", "-U", "postgres", "-E", "UTF8", "--no-sync"] ""
    let options = "-p " <> show port <> " -k " <> dir <> " -c listen_addresses=127.0.0.1 -c fsync=off"
        pgCtl args = callProcess (bindir </> "pg_ctl") (["-D", dataDir, "-l", dir </> "log", "-s"] <> args)
    bracket_
        (pgCtl ["-o", options, "-w", "start"])
        (pgCtl ["-m", "immediate", "-w", "stop"])
        (k ("postgresql://postgres@127.0.0.1:" <> show port))

freePort :: IO Int
freePort = bracket (socket AF_INET Stream defaultProtocol) Socket.close $ \sock -> do
    bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    getSocketName sock >>= \case
        SockAddrInet port _ -> pure (fromIntegral port)
        other -> fail ("unexpected address " <> show other)

databaseCounter :: IORef Int
databaseCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE databaseCounter #-}

-- | A fresh database on the server, for one test.
withDatabase :: String -> (Char8.ByteString -> IO a) -> IO a
withDatabase baseUrl k = do
    n <- atomicModifyIORef' databaseCounter (\i -> (i + 1, i))
    now <- getCurrentTime
    let name = "agents_test_" <> show n <> "_" <> filter (`elem` ['0' .. '9']) (show now)
        admin = Char8.pack (baseUrl <> "/postgres")
    bracket_
        (withConn admin $ \c -> void $ execute_ c (fromStringQ ("CREATE DATABASE " <> name)))
        (withConn admin $ \c -> void $ execute_ c (fromStringQ ("DROP DATABASE " <> name <> " WITH (FORCE)")))
        (k (Char8.pack (baseUrl <> "/" <> name)))
  where
    withConn url = bracket (connectPostgreSQL url) close
    fromStringQ = fromString

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\e -> assertFailure ("unexpected error: " <> show e)) pure
