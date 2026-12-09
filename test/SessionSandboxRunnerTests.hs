{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Session sandboxes through the runner (@todos/session-sandbox.md@ §5,
§5.2, §7, §8): a scripted LLM on SQLite, the fake backend of
"SessionSandboxTests".
-}
module SessionSandboxRunnerTests (tests) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (Tracer (..))
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import System.Agents.AgentFactory
import RunnerTests (expectRight, message, testHost, waitUntil)
import SessionSandboxTests (FakeBackend (..), FakeInstance (..), fakeBackend)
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
import System.Agents.SessionSandbox.Podman (labelSession)
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.SessionStore hiding (listSessions)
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
helperRef mode modes = HelperRef Nothing True modes ReportFinal mode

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
    withSandboxHost [lead] (\_ _ -> answer "ok") $ \fb _ host -> do
        let orphan host' = FakeInstance True Nothing [("agents-exe.host", host'), (labelSession, "00000000-0000-0000-0000-000000000009")]
        atomically $ modifyTVar' fb.fbInstances (Map.insert "mine" (orphan "here") . Map.insert "theirs" (orphan "elsewhere"))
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
