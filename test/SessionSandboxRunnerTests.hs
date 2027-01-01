{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Session sandboxes through the runner (@todos/session-sandbox.md@ §5,
§5.2, §7, §8): a scripted LLM on SQLite, the fake backend of
"SessionSandboxTests".
-}
module SessionSandboxRunnerTests (tests) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (Tracer (..))
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import System.Agents.AgentFactory
import RunnerTests (backgroundAll, currentSession, expectRight, firstThen, gatedTool, hasBackgroundCall, message, responseTexts, sessionLeftRunning, slowCall, testHost, waitUntil)
import SessionSandboxTests (FakeBackend (..), FakeInstance (..), fakeBackend, longAgo)
import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..), HelperRef (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (ContinueParams (..), runnerErrorCode)
import System.Agents.ToolRegistration (registerSystemTools)
import qualified System.Agents.Tools.SystemToolbox as SystemTools
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Ownership (instanceKey)
import System.Agents.SessionSandbox.Podman (labelSession, labelStore)
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.SessionSandbox.Fake
import Database.SQLite.Simple (open)
import qualified System.Agents.OneShot as OneShot
import System.Agents.SessionSandbox.RunFile
import System.IO.Temp (withSystemTempDirectory)
import Prod.Tracer (silent)

tests :: TestTree
tests =
    testGroup
        "Session sandboxes through the runner"
        [ testCase "a run starts the sandbox; idle stops it; the next message restarts it and tells the model" lifecycleTest
        , testCase "helpers: share by default, fork from a snapshot of the caller, fresh their own, none nothing" helperModesTest
        , testCase "a detached helper shares its caller's instance" detachedShareTest
        , testCase "a compaction keeps the instance and records a snapshot on the archive" compactionTest
        , testCase "a tail call keeps the instance; a different declaration is traced" tailCallTest
        , testCase "delete removes the instance and the snapshots; a dry run counts them" deleteTest
        , testCase "fail closed: a refused create fails the run with sandbox_failed" failClosedTest
        , testCase "a sandbox of another host fails the run with sandbox_elsewhere" elsewhereTest
        , testCase "the sandbox capability: status, and a snapshot with a label" capabilityTest
        , testCase "reconciliation at start removes this host's orphans and leaves another host's alone" reconcileTest
        , testGroup
            "lineage (§7), with files, on SQLite"
            [ testCase "a fork of an archive gets the files of the swap" archiveForkTest
            , testCase "a fork of a prefix picks its snapshot by turn_count" prefixForkTest
            , testCase "a fork child's writes do not reach the parent, nor the parent's the child" forkChildTest
            ]
        , testCase "agents-exe run: the session file carries the sandbox to the next run, which restores it" runFileTest
        , testGroup
            "background calls and the idle step"
            [ testCase "a call lost by a restart holds nothing up: stopped, files kept, reported on the next run" lostCallTest
            , testCase "nor does one of a session that was not running when the server stopped" lostCallAtRestTest
            , testCase "a session with only lost calls is dropped from memory at the TTL" lostCallEvictedTest
            , testCase "a call that runs here holds the sandbox and the session, until it ends" liveCallHoldsTest
            ]
        , testGroup
            "recovering a stuck sandbox (§8)"
            [ testCase "stuck in ready: keep is refused with no instance; discard and resume runs the message" stuckReadyTest
            , testCase "stuck in failed: keep and resume keeps the edit and answers" stuckFailedTest
            ]
        ]

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

sandboxed :: String
sandboxed = ", \"sessionSandbox\": {\"image\": \"img\", \"idle\": {\"afterSeconds\": 0, \"then\": \"stop\"}}"

-- | A host whose sandboxes are the fake's.
withSandboxHost :: [OSAgentNode] -> (OSAgentNode -> Completion) -> (FakeBackend -> SandboxManager -> Host -> IO a) -> IO a
withSandboxHost nodes complete k = do
    fb <- fakeBackend "here"
    st <- mkMemorySandboxStore
    mgr <- newSandboxManager defaultSandboxConfig (singleHost fb.fbBackend) st
    host <- testHost nodes complete
    k fb mgr host{hostSandbox = Just mgr}

answer :: Text -> IO (LlmResponse, [LlmToolCall])
answer txt = pure (LlmResponse (Just txt) Nothing Aeson.Null Nothing, [])

calls :: [LlmToolCall] -> IO (LlmResponse, [LlmToolCall])
calls cs = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, cs)

call :: Text -> Text -> Text -> LlmToolCall
call callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= args]
            ]

promptText :: LlmCompletion -> Text
promptText completion = maybe "" (\(UserQuery q _) -> q) completion.completeQuery

answers :: Session -> [Text]
answers sess = [txt | LlmTurn llm _ <- sess.turns, Just txt <- [llm.llmResponse.responseText]]

idleWith :: SessionRunner -> SessionId -> (Session -> Bool) -> IO Bool
idleWith runner sid ok = do
    (sess, meta) <- getSession runner sid >>= maybe (assertFailure "session missing") pure
    (_, active) <- expectRight =<< awaitRun runner sid 0
    pure (meta.smStatus == StatusIdle && not active && ok sess)

stateOf :: SandboxManager -> SessionId -> IO (Maybe SandboxState)
stateOf mgr sid = fmap (.recState) <$> recordOf mgr sid

record :: IORef [Text] -> LlmCompletion -> IO ()
record ref completion = modifyIORef' ref (promptText completion :)

helperRef :: Maybe HelperSandbox -> [CallMode] -> HelperRef
helperRef mode modes = HelperRef Nothing Base.NarrowingOffered modes ReportFinal mode

-- | The lead calls the reviewer through this reference.
wire :: Host -> OSAgentNode -> OSAgentNode -> HelperRef -> IO ()
wire host lead reviewer ref = do
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar lead.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps reviewer "lead" agentId ref]

childOf :: SessionRunner -> SessionId -> IO SessionId
childOf runner sid = do
    kids <- listSessions runner allSessionsQuery{sqParent = Just sid}
    case [k.smSessionId | k <- kids, k.smRelation /= Just RelationArchive] of
        [k] -> pure k
        other -> assertFailure ("expected one child, got " <> show other)

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

lifecycleTest :: Assertion
lifecycleTest = do
    lead <- testNode ("{\"slug\": \"lead\"" <> sandboxed <> "}")
    prompts <- newIORef []
    withSandboxHost [lead] (\_ c -> record prompts c >> answer "ok") $ \fb mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            Just r <- recordOf mgr sid
            assertBool "an instance was created" (isJust r.recInstance)
            -- the idle step stops it, the instance is kept
            waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid
            insts <- readTVarIO fb.fbInstances
            map fiRunning (Map.elems insts) @?= [False]
            -- the next message starts it again, and the model is told
            _ <- expectRight =<< postMessage runner sid (message "second") (Just UntilBlocked) Map.empty
            waitUntil $ idleWith runner sid ((== 2) . length . answers)
            seen <- readIORef prompts
            assertBool (show seen) (any ("[sandbox restarted from its stopped instance" `Text.isPrefixOf`) seen)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)

helperModesTest :: Assertion
helperModesTest =
    forM_ [Nothing, Just HelperShare, Just HelperFork, Just HelperFresh, Just HelperNone] $ \mode -> do
        reviewer <- testNode "{\"slug\": \"reviewer\"}"
        lead0 <- testNode ("{\"slug\": \"lead\"" <> sandboxed <> "}")
        let lead = lead0{osNodeChildren = [reviewer]}
        withSandboxHost [lead] complete $ \fb mgr host -> do
            wire host lead reviewer (helperRef mode [CallReturn])
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "lead" (message "review it") (Just UntilBlocked)
                let sid = meta.smSessionId
                waitUntil $ idleWith runner sid ((== ["done"]) . take 1 . answers)
                child <- childOf runner sid
                rec <- recordOf mgr child
                let what = show mode
                case mode of
                    m | m `elem` [Nothing, Just HelperShare] -> do
                        fmap (.recSharedFrom) rec @?= Just (Just sid)
                        ownerOf mgr child >>= (@?= Just sid) . fmap fst
                    Just HelperFork -> do
                        -- its own record, from a snapshot of the caller taken at the call
                        Just r <- pure rec
                        r.recSharedFrom @?= Nothing
                        snaps <- readTVarIO fb.fbSnapshots
                        assertBool what (not (null snaps))
                        -- the helper's instance was made from the caller's snapshot
                        Just inst <- pure r.recInstance
                        insts <- readTVarIO fb.fbInstances
                        fmap fiFrom (Map.lookup inst.irName insts) @?= Just (Set.lookupMin snaps)
                    Just HelperFresh -> do
                        Just r <- pure rec
                        (r.recSharedFrom, r.recSpec.specImage) @?= (Nothing, "img")
                        -- its own instance, from the image
                        Just callerRec <- recordOf mgr sid
                        assertBool what (r.recInstance /= callerRec.recInstance && isJust r.recInstance)
                        insts <- readTVarIO fb.fbInstances
                        (fmap fiFrom . (`Map.lookup` insts) . (.irName) =<< r.recInstance) @?= Just Nothing
                    _ -> assertBool what (isNothing rec)
  where
    complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
    complete node completion
        | slugOf node == "reviewer" = answer "looked"
        | not (null completion.completeToolResponses) = answer "done"
        | otherwise = calls [call "c1" "io_prompt_agent_reviewer" "{\"what\": \"look\"}"]

slugOf :: OSAgentNode -> Text
slugOf node = Base.slug node.osNodeConfig

detachedShareTest :: Assertion
detachedShareTest = do
    reviewer <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode ("{\"slug\": \"lead\"" <> sandboxed <> "}")
    let lead = lead0{osNodeChildren = [reviewer]}
        complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
        complete node completion
            | slugOf node == "reviewer" = answer "looked"
            | not (null completion.completeToolResponses) = answer "done"
            | "[helper" `Text.isInfixOf` promptText completion = answer "done"
            | otherwise = calls [call "c1" "io_prompt_agent_reviewer" "{\"what\": \"look\", \"mode\": \"detached\"}"]
    withSandboxHost [lead] complete $ \_ mgr host -> do
        wire host lead reviewer (helperRef Nothing [CallReturn, CallDetached])
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "review it") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== ["done"]) . take 1 . answers)
            child <- childOf runner sid
            (fmap (.recSharedFrom) <$> recordOf mgr child) >>= (@?= Just (Just sid))

compactionTest :: Assertion
compactionTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \_ mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            Just before <- recordOf mgr sid
            _ <- expectRight =<< continueSession runner sid (ContinueParams Nothing Nothing mempty True)
            waitUntil $ idleWith runner sid (\s -> isJust s.continuedFrom)
            (sess, _) <- getSession runner sid >>= maybe (assertFailure "gone") pure
            Just archive <- pure sess.continuedFrom
            Just after <- recordOf mgr sid
            after.recInstance @?= before.recInstance
            Just onArchive <- recordOf mgr archive
            (onArchive.recState, isJust onArchive.recSnapshot, onArchive.recInstance) @?= (SbSnapshotted, True, Nothing)

tailCallTest :: Assertion
tailCallTest = do
    writer <- testNode "{\"slug\": \"writer\", \"sessionSandbox\": {\"image\": \"other-img\"}}"
    lead0 <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    let lead = lead0{osNodeChildren = [writer]}
        complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
        complete node completion
            | slugOf node == "writer" = answer "written"
            | not (null completion.completeToolResponses) = answer "lead-after"
            | otherwise = calls [call "t1" "io_prompt_agent_writer" "{\"what\": \"write it\"}"]
    traces <- newIORef []
    withSandboxHost [lead] complete $ \_ mgr host0 -> do
        let host = host0{hostTracer = Tracer (\t -> modifyIORef' traces (t :))}
        wire host lead writer (helperRef Nothing [CallTail])
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== ["written"]) . answers)
            Just r <- recordOf mgr sid
            r.recSpec.specImage @?= "img"
            assertBool "still the session's instance" (isJust r.recInstance)
            ts <- readIORef traces
            assertBool "traced" (not (null [() | HostSandboxDeclarationIgnored s "writer" "img" "other-img" <- ts, s == sid]))

deleteTest :: Assertion
deleteTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \fb mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            _ <- expectRight =<< snapshotSessionSandbox runner sid (Just "before delete")
            dry <- expectRight =<< deleteSession runner sid DryRun
            (dry.dpSandboxInstances, dry.dpSandboxSnapshots) @?= (1, 1)
            plan <- expectRight =<< deleteSession runner sid DeleteForReal
            (plan.dpSandboxInstances, plan.dpSandboxSnapshots) @?= (1, 1)
            Map.null <$> readTVarIO fb.fbInstances >>= (@?= True)
            null <$> readTVarIO fb.fbSnapshots >>= (@?= True)
            recordOf mgr sid >>= (@?= Nothing) . fmap (.recState)

failClosedTest :: Assertion
failClosedTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \fb mgr host -> do
        atomically $ writeTVar fb.fbFailCreate True
        withSessionRunner host $ \runner -> do
            r <- createSession runner "lead" (message "first") (Just UntilBlocked)
            case r of
                Left e -> runnerErrorCode e @?= "sandbox_failed"
                Right meta -> do
                    -- the session exists; its run did not start
                    (sess, _) <- getSession runner meta.smSessionId >>= maybe (assertFailure "gone") pure
                    answers sess @?= []
                    stateOf mgr meta.smSessionId >>= (@?= Just SbFailed)

elsewhereTest :: Assertion
elsewhereTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \_ mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSessionAs runner Nothing "lead" Nothing Nothing Map.empty
            let sid = meta.smSessionId
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recHost = SandboxHostId "elsewhere", recState = SbStopped, recInstance = Just (InstanceRef "fake" (SandboxHostId "elsewhere") "agents-x")}
            res <- postMessage runner sid (message "hello") (Just UntilBlocked) Map.empty
            either (Just . runnerErrorCode) (const Nothing) res @?= Just "sandbox_elsewhere"

reconcileTest :: Assertion
reconcileTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \fb mgr host -> do
        let orphan host' = FakeInstance True Nothing [("agents-exe.host", host'), (labelStore, smStoreId mgr), (labelSession, "00000000-0000-0000-0000-000000000009")]
        atomically $ modifyTVar' fb.fbInstances (Map.insert "mine" (orphan "here") . Map.insert "theirs" (orphan "elsewhere"))
        longAgo mgr (instanceKey "mine")
        withSessionRunner host $ \runner -> do
            void (recoverOnStartup runner)
            Map.keys <$> readTVarIO fb.fbInstances >>= (@?= ["theirs"])

capabilityTest :: Assertion
capabilityTest = do
    lead <- testNode ("{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}")
    results <- newIORef []
    let complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
        complete _ completion = case [r | (_, r) <- completion.completeToolResponses] of
            [] ->
                calls
                    [ call "s1" "system_sys_system_info" "{\"capability\": \"sandbox\", \"sandbox_op\": \"snapshot\", \"label\": \"before the migration\"}"
                    , call "s2" "system_sys_system_info" "{\"capability\": \"sandbox\"}"
                    ]
            rs -> modifyIORef' results (<> map show rs) >> answer "done"
    box <-
        either (fail . show) pure
            =<< SystemTools.initializeToolbox
                silent
                Base.SystemToolboxDescription
                    { Base.systemToolboxName = "sys"
                    , Base.systemToolboxDescription = "system"
                    , Base.systemToolboxCapabilities = [Base.SystemToolSandbox]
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
    tools <- either fail pure =<< registerSystemTools box
    atomically $ writeTVar lead.osNodeTools tools
    withSandboxHost [lead] complete $ \_ mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "migrate") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== ["done"]) . take 1 . answers)
            Just st <- sandboxStatus mgr sid
            [(.snapLabel) r | r <- st.stSnapshots] @?= [Just "before the migration"]
            rs <- readIORef results
            length rs @?= 2
            assertBool (show rs) (any ("before the migration" `Text.isInfixOf`) (map Text.pack rs) && any ("running" `Text.isInfixOf`) (map Text.pack rs))

-------------------------------------------------------------------------------
-- Lineage, with the files of the in-memory fake
-------------------------------------------------------------------------------

-- | A host whose sandboxes are the in-memory fake's, their records on SQLite.
withFakeHost :: [OSAgentNode] -> (OSAgentNode -> Completion) -> (FakeSandbox -> SandboxManager -> Host -> IO a) -> IO a
withFakeHost nodes complete k = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    st <- mkSqliteSandboxStore =<< open ":memory:"
    mgr <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st
    host <- testHost nodes complete
    k fs mgr host{hostSandbox = Just mgr}

-- | The instance a session's record names.
instanceOf :: SandboxManager -> SessionId -> IO Text
instanceOf mgr sid =
    recordOf mgr sid >>= \case
        Just r | Just i <- r.recInstance -> pure i.irName
        other -> assertFailure ("no instance: " <> show (fmap (.recState) other))

{- | What a server leaves that was killed while a background call ran in its
session's sandbox: the session, stored with this status and the call as
running, and a running instance with a file in it.
-}
withLostCall :: SessionStatus -> (FakeSandbox -> SandboxManager -> Host -> SessionId -> Text -> IO a) -> IO a
withLostCall status k = do
    lead <- testNode "{\"slug\": \"lead\"}"
    withFakeHost [lead] (\_ _ -> answer "ok") $ \fs mgr host -> do
        sid <- newSessionId
        sess <- sessionLeftRunning sid
        now <- getCurrentTime
        _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "lead", smStatus = status} sess
        _ <- createRecord mgr sid (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just IdleStop} False
        _ <- expectRight =<< ensureRunning mgr sid
        inst <- instanceOf mgr sid
        fakeWrite fs inst "/work/f" "work" >>= (@?= True)
        k fs mgr host sid inst

-- | The states of the calls in the session's partial turns.
callStates :: SessionRunner -> SessionId -> IO [ToolCallState]
callStates runner sid = do
    sess <- currentSession runner sid
    pure [tc.tcState | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls]

lostCallTest :: Assertion
lostCallTest = withLostCall StatusRunning $ \fs mgr host sid inst ->
    withSessionRunner host $ \runner -> do
        recoverOnStartup runner >>= (@?= [sid])
        waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid
        -- stopped, not removed; and the session is as the restart left it
        instanceOf mgr sid >>= (@?= inst)
        fakeFileOf fs inst "/work/f" >>= (@?= Just "work")
        callStates runner sid >>= (@?= [Running])
        fmap ((.smStatus) . snd) <$> getSession runner sid >>= (@?= Just StatusReady)
        -- the next run starts it again, and tells the model that the call is lost
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        waitUntil $ idleWith runner sid ((== 1) . length . answers)
        instanceOf mgr sid >>= (@?= inst)
        fakeFileOf fs inst "/work/f" >>= (@?= Just "work")
        told <- responseTexts <$> currentSession runner sid
        assertBool (show told) (any ("orphaned" `Text.isInfixOf`) told)

lostCallAtRestTest :: Assertion
lostCallAtRestTest = withLostCall StatusReady $ \_ mgr host sid _ ->
    withSessionRunner host $ \runner -> do
        recoverOnStartup runner >>= (@?= [])
        -- anything that brings the session into memory
        _ <- expectRight =<< pauseSession runner sid
        (.rsLiveSessions) <$> runnerStats runner >>= (@?= 1)
        waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid

lostCallEvictedTest :: Assertion
lostCallEvictedTest = withLostCall StatusRunning $ \_ _ host sid _ ->
    withSessionRunner host{hostLiveSessionTtl = 0.1} $ \runner -> do
        recoverOnStartup runner >>= (@?= [sid])
        waitUntil $ (== 0) . (.rsLiveSessions) <$> runnerStats runner
        -- nothing of it is gone
        callStates runner sid >>= (@?= [Running])

liveCallHoldsTest :: Assertion
liveCallHoldsTest = do
    gate <- newEmptyMVar
    lead <- testNode ("{\"slug\": \"lead\"" <> sandboxed <> ", " <> drop 1 backgroundAll)
    atomically $ writeTVar lead.osNodeTools [gatedTool gate]
    withFakeHost [lead] (\_ -> firstThen [slowCall]) $ \_ mgr host ->
        withSessionRunner host{hostLiveSessionTtl = 0.1} $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "go") (Just StepOnce)
            let sid = meta.smSessionId
            _ <- expectRight =<< awaitRun runner sid 5
            _ <- expectRight =<< resume runner sid StepOnce Map.empty
            (_, active) <- expectRight =<< awaitRun runner sid 5
            active @?= False
            hasBackgroundCall <$> currentSession runner sid >>= assertBool "a call runs in the background"
            -- well past the TTL
            threadDelay 400_000
            sandboxIdleTick runner >>= (@?= [])
            stateOf mgr sid >>= (@?= Just SbRunning)
            (.rsLiveSessions) <$> runnerStats runner >>= (@?= 1)
            -- it ends after its run: the turns still show it as running
            putMVar gate ()
            waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid
            waitUntil $ (== 0) . (.rsLiveSessions) <$> runnerStats runner
            callStates runner sid >>= (@?= [Running])
            -- the result was kept for the model
            _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
            waitUntil $ idleWith runner sid (const True)
            told <- responseTexts <$> currentSession runner sid
            told @?= ["slow result"]

-- | Post a message (or resume a session whose last turn awaits an answer) and wait for the answer.
runAgain :: SessionRunner -> SessionId -> Text -> IO ()
runAgain runner sid txt = do
    Just (sess, meta) <- getSession runner sid
    let before = length (answers sess)
    _ <-
        expectRight
            =<< if meta.smStatus == StatusReady
                then resume runner sid UntilBlocked Map.empty
                else postMessage runner sid (message txt) (Just UntilBlocked) Map.empty
    waitUntil $ idleWith runner sid ((> before) . length . answers)

turnsOf :: SessionRunner -> SessionId -> IO Int
turnsOf runner sid = maybe 0 (length . (.turns) . fst) <$> getSession runner sid

archiveForkTest :: Assertion
archiveForkTest = do
    lead <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    withFakeHost [lead] (\_ _ -> answer "ok") $ \fs mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            inst <- instanceOf mgr sid
            fakeWrite fs inst "/work/f" "at the swap" >>= (@?= True)
            -- a compaction: the archive records a snapshot of the files at the swap
            _ <- expectRight =<< continueSession runner sid (ContinueParams Nothing Nothing mempty True)
            waitUntil $ idleWith runner sid (\s -> isJust s.continuedFrom)
            Just archive <- (>>= (.continuedFrom) . fst) <$> getSession runner sid
            -- the session goes on in the same instance, and changes the file
            instanceOf mgr sid >>= (@?= inst)
            fakeWrite fs inst "/work/f" "after the swap" >>= (@?= True)
            -- forking the archive (the undo of the compaction) restores the files of the swap
            forked <- expectRight =<< forkSession runner Nothing archive Nothing Nothing
            let f = forked.smSessionId
            stateOf mgr f >>= (@?= Just SbSnapshotted)
            runAgain runner f "from the archive"
            finst <- instanceOf mgr f
            assertBool "an instance of its own" (finst /= inst)
            fakeFileOf fs finst "/work/f" >>= (@?= Just "at the swap")
            fakeFileOf fs inst "/work/f" >>= (@?= Just "after the swap")

prefixForkTest :: Assertion
prefixForkTest = do
    lead <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    prompts <- newIORef []
    withFakeHost [lead] (\_ c -> record prompts c >> answer "ok") $ \fs mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "run 1") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            -- after each run, the files change and a snapshot records them with the turn count
            counts <- forM [1 :: Int, 2, 3] $ \n -> do
                when' (n > 1) (runAgain runner sid ("run " <> Text.pack (show n)))
                inst <- instanceOf mgr sid
                void (fakeWrite fs inst "/work/f" ("after run " <> Text.pack (show n)))
                _ <- expectRight =<< snapshotSessionSandbox runner sid (Just ("run " <> Text.pack (show n)))
                turnsOf runner sid
            [t1, t2, t3] <- pure counts
            -- a prefix that ends where a snapshot was taken gets exactly those files
            exact <- expectRight =<< forkSession runner Nothing sid (Just (t3 - t2)) Nothing
            turnsOf runner exact.smSessionId >>= (@?= t2)
            runAgain runner exact.smSessionId "from turn t2"
            (instanceOf mgr exact.smSessionId >>= \i -> fakeFileOf fs i "/work/f") >>= (@?= Just "after run 2")
            -- a prefix between two snapshots gets the newest one at most that long, and is told
            between <- expectRight =<< forkSession runner Nothing sid (Just (t3 - t2 + 1)) Nothing
            turnsOf runner between.smSessionId >>= (@?= t2 - 1)
            runAgain runner between.smSessionId "from before turn t2"
            (instanceOf mgr between.smSessionId >>= \i -> fakeFileOf fs i "/work/f") >>= (@?= Just "after run 1")
            seen <- readIORef prompts
            let told = "snapshot taken after turn " <> Text.pack (show t1) <> ". Files are as they were."
            assertBool (show seen) (any (told `Text.isInfixOf`) seen)
            -- the source is untouched
            (instanceOf mgr sid >>= \i -> fakeFileOf fs i "/work/f") >>= (@?= Just "after run 3")
  where
    when' c a = if c then a else pure ()

forkChildTest :: Assertion
forkChildTest = do
    reviewer <- testNode "{\"slug\": \"reviewer\"}"
    lead0 <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    let lead = lead0{osNodeChildren = [reviewer]}
    fsRef <- newIORef Nothing
    let -- write into the instances made from the image (the caller's) or from a snapshot (the child's)
        writeWhere :: Bool -> Text -> IO ()
        writeWhere fromSnapshot txt =
            readIORef fsRef >>= mapM_ (\fs -> do
                insts <- readTVarIO fs.fsInstances
                forM_ [n | (n, b) <- Map.toList insts, isJust b.fbFrom == fromSnapshot] $ \n -> fakeWrite fs n "/work/f" txt)
        complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
        complete node completion
            | slugOf node == "reviewer" = do
                -- the child sees the caller's files of the call, then changes them
                writeWhere True "child"
                answer "reviewed"
            | not (null completion.completeToolResponses) = answer "done"
            | otherwise = do
                writeWhere False "parent"
                calls [call "c1" "io_prompt_agent_reviewer" "{\"what\": \"look\"}"]
    withFakeHost [lead] complete $ \fs mgr host -> do
        writeIORef fsRef (Just fs)
        wire host lead reviewer (helperRef (Just HelperFork) [CallReturn])
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "review it") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== ["done"]) . take 1 . answers)
            child <- childOf runner sid
            pinst <- instanceOf mgr sid
            cinst <- instanceOf mgr child
            assertBool "two instances" (pinst /= cinst)
            -- the child started from the caller's files, and its write stayed its own
            Just cbox <- Map.lookup cinst <$> readTVarIO fs.fsInstances
            snapFiles <- maybe Map.empty id . (\m -> cbox.fbFrom >>= (`Map.lookup` m)) <$> readTVarIO fs.fsSnapshots
            Map.lookup "/work/f" snapFiles @?= Just "parent"
            fakeFileOf fs cinst "/work/f" >>= (@?= Just "child")
            fakeFileOf fs pinst "/work/f" >>= (@?= Just "parent")
            -- and a later write of the parent does not reach the child
            void (fakeWrite fs pinst "/work/g" "later")
            fakeFileOf fs cinst "/work/g" >>= (@?= Nothing)

runFileTest :: Assertion
runFileTest = withSystemTempDirectory "run-sandbox" $ \dir -> do
    node <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    fs <- fakeSandbox (SandboxHostId "here") "agents-exe-run"
    let path = dir <> "/session.json"
        managerOn st = newSandboxManager defaultSandboxConfig{scStoreId = "agents-exe-run"} (singleHost fs.fsBackend) st
    sid <- newSessionId
    tid <- newTurnId
    latest <- newIORef (Session [] sid Nothing tid (Just 1) Nothing 0 Nothing)
    -- the first run: a record, an instance from the image, nothing to tell
    mgr <- managerOn =<< mkMemorySandboxStore
    OneShot.runSandboxBefore mgr sid node >>= (@?= Nothing)
    inst <- instanceOf mgr sid
    void (fakeWrite fs inst "/work/f" "kept")
    -- at its end: idle.then (a snapshot, the instance removed), the records in the file
    OneShot.runSandboxAfter mgr sid latest (Just path)
    Map.null <$> readTVarIO fs.fsInstances >>= (@?= True)
    fmap (.sessionId) <$> readSessionFromFile path >>= (@?= Just sid)
    Right (Just section) <- readSandboxSection path
    map fst section.ssRecords @?= [sid]
    length section.ssSnapshots @?= 1
    let printed = renderSandboxSection False sid section
    assertBool (Text.unpack printed) ("(snapshotted)" `Text.isInfixOf` printed && any (\r -> r.snapId `Text.isInfixOf` printed) section.ssSnapshots)
    -- the next run starts from the file alone: restored, and told so
    st2 <- mkMemorySandboxStore
    loadSandboxSection st2 section
    mgr2 <- managerOn st2
    Just line <- OneShot.runSandboxBefore mgr2 sid node
    assertBool (Text.unpack line) ("[sandbox restored from a filesystem snapshot" `Text.isPrefixOf` line)
    inst2 <- instanceOf mgr2 sid
    fakeFileOf fs inst2 "/work/f" >>= (@?= Just "kept")
    -- a run without a session file cannot be resumed: nothing is left behind
    OneShot.runSandboxAfter mgr2 sid latest Nothing
    Map.null <$> readTVarIO fs.fsInstances >>= (@?= True)
    Map.null <$> readTVarIO fs.fsSnapshots >>= (@?= True)

-------------------------------------------------------------------------------
-- Recovering a stuck sandbox (§8)
-------------------------------------------------------------------------------

field :: [Text] -> Aeson.Value -> Maybe Aeson.Value
field [] v = Just v
field (k : ks) (Aeson.Object o) = KeyMap.lookup (Key.fromText k) o >>= field ks
field _ _ = Nothing

{- | Stuck in @ready@: the instance vanished and a new one cannot be
created, so a message is stored and its run refused. The plan says so;
keep is refused (nothing left to keep); discard with resume runs it.
-}
stuckReadyTest :: Assertion
stuckReadyTest = do
    lead <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    withFakeHost [lead] (\_ _ -> answer "ok") $ \fs mgr host ->
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            inst <- instanceOf mgr sid
            -- stopped at idle, then the container vanished
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recState = SbStopped}
            atomically $ do
                modifyTVar' fs.fsInstances (Map.delete inst)
                writeTVar fs.fsFailCreate True
            res <- postMessage runner sid (message "second") (Just UntilBlocked) Map.empty
            either (Just . runnerErrorCode) (const Nothing) res @?= Just "sandbox_failed"
            plan <- expectRight =<< sandboxRecoveryPlan runner sid
            field ["session_status"] plan @?= Just "ready"
            field ["stuck"] plan @?= Just (Aeson.Bool True)
            field ["sandbox_state"] plan @?= Just "failed"
            assertBool "last error" (maybe False (\case Aeson.String t -> "refused by the fake" `Text.isInfixOf` t; _ -> False) (field ["last_error"] plan))
            field ["choices", "keep", "available"] plan @?= Just (Aeson.Bool False)
            kept <- recoverSessionSandbox runner sid RecoverKeep (Just UntilBlocked)
            either (Just . runnerErrorCode) (const Nothing) kept @?= Just "sandbox_recover_refused"
            atomically $ writeTVar fs.fsFailCreate False
            out <- expectRight =<< recoverSessionSandbox runner sid RecoverDiscard (Just UntilBlocked)
            field ["started"] out @?= Just (Aeson.Bool True)
            field ["choice"] out @?= Just "discard"
            waitUntil $ idleWith runner sid ((== 2) . length . answers)

{- | Stuck in @failed@: the run failed and the sandbox is marked failed;
keep with resume restarts from a snapshot of the instance with the edit,
and resumes the session, logged as a trace.
-}
stuckFailedTest :: Assertion
stuckFailedTest = do
    lead <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    broken <- newIORef False
    traces <- newIORef []
    let complete _ c
            | "break" `Text.isInfixOf` promptText c = do
                once <- readIORef broken
                if once then answer "fixed" else writeIORef broken True >> ioError (userError "the model is down")
            | otherwise = answer "ok"
    withFakeHost [lead] complete $ \fs mgr host0 -> do
        let host = host0{hostTracer = Tracer (\t -> modifyIORef' traces (t :))}
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "lead" (message "first") (Just UntilBlocked)
            let sid = meta.smSessionId
            waitUntil $ idleWith runner sid ((== 1) . length . answers)
            inst <- instanceOf mgr sid
            _ <- expectRight =<< snapshotSessionSandbox runner sid (Just "good")
            fakeWrite fs inst "/work/edit" "since the snapshot" >>= (@?= True)
            _ <- expectRight =<< postMessage runner sid (message "break") (Just UntilBlocked) Map.empty
            waitUntil $ maybe False ((== StatusFailed) . (.smStatus) . snd) <$> getSession runner sid
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recState = SbFailed, recDetail = Just "sandbox_failed: exec: boom"}
            plan <- expectRight =<< sandboxRecoveryPlan runner sid
            field ["session_status"] plan @?= Just "failed"
            field ["stuck"] plan @?= Just (Aeson.Bool True)
            field ["last_error"] plan @?= Just "sandbox_failed: exec: boom"
            field ["choices", "keep", "available"] plan @?= Just (Aeson.Bool True)
            out <- expectRight =<< recoverSessionSandbox runner sid RecoverKeep (Just UntilBlocked)
            field ["started"] out @?= Just (Aeson.Bool True)
            waitUntil $ idleWith runner sid ((== ["fixed", "ok"]) . answers)
            inst' <- instanceOf mgr sid
            fakeFileOf fs inst' "/work/edit" >>= (@?= Just "since the snapshot")
            ts <- readIORef traces
            assertBool "logged" (not (null [() | HostSandboxRecovered s "keep" (Right _) <- ts, s == sid]))
