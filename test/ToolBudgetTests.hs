{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tool budgets (@todos/buckette-integration.md@ delivery 2: §6, slices 7,
8, 9 and 12): how a call's @budget@ decorators merge and where they act,
the middleware on the in-memory ledger (consume, reserve, hold, report,
refusals, the run's hold, mapping, dry run, unreachable, restarts, long
calls, late reports, @settleEvery@), the bash runtime's report file (on the
host, under bwrap, through a session sandbox), stream events, MCP @_meta@,
a session end to end, and a live test against the dev tenant.
-}
module ToolBudgetTests (toolBudgetTestSuite) where

import Control.Concurrent (threadDelay)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (newMVar)
import Control.Concurrent.STM (atomically, newTVarIO, writeTVar)
import Control.Exception (SomeException, finally, throwIO, try)
import Control.Monad (void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Bits ((.&.))
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Prod.Tracer (Tracer (..))
import System.Directory (doesDirectoryExist, findExecutable, getPermissions, setOwnerExecutable, setPermissions)
import System.Exit (ExitCode (..))
import System.Environment (getEnvironment)
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import BudgetTests
import RunnerTests (expectRight, firstThen, message, testHost)
import System.Agents.Base (ConversationId (..))
import qualified System.Agents.Base as Base
import System.Agents.Budget.Http (HttpLedgerConfig (..), newHttpLedger)
import System.Agents.Budget.Ledger
import System.Agents.Budget.Memory
import System.Agents.Budget.Run
import System.Agents.Budget.Tools (declaredResourcesPolicy, refusalText, resolveAmount, toolBudgetMiddleware)
import qualified System.Agents.Budget.Trace as Trace
import System.Agents.Budget.Types
import System.Agents.Host.Runner (awaitRun, createSession, withSessionRunner)
import qualified System.Agents.MCP.Base as Mcp
import System.Agents.Protocol (RunMode (..))
import System.Agents.Session.Base (SessionStatus (..))
import System.Agents.Session.Isolation (IsolationEnvelope (..), IsolationResultEnvelope (..), IsolationResultStatus (..), localProcessRunner, mkIsolationEnvelope)
import System.Agents.Session.Async (newContinuationToken)
import System.Agents.Session.Types (IsolationSpec (..))
import System.Agents.Tools.Isolated (ToolIsolation (..), isolateToolCalls)
import System.Agents.Session.Durable (AsyncToolResponse (..), BudgetedCall (..), WrapperEnv (..), applyDecorators, budgetedCallOf, defaultWrapperEnv, flattenDisposition)
import System.Agents.Session.Types (Decorator (..), ToolCallDisposition (..), HookTarget (..), LlmToolCall (..), SessionId (..), TurnId (..), UserToolResponse (..))
import System.Agents.SessionSandbox.Backend (ExecRequest (..), SandboxHostId (..), singleHost)
import System.Agents.SessionSandbox.Manager (SandboxConfig (..), createRecord, defaultSandboxConfig, deleteSandboxes, hookFor, newSandboxManager)
import System.Agents.SessionSandbox.Podman (defaultPodmanConfig, podmanBackend)
import System.Agents.SessionSandbox.Spec (SandboxMount (..), SandboxSpec (..), defaultSandboxSpec)
import System.Agents.SessionSandbox.Store (SandboxStore (..), mkMemorySandboxStore)
import qualified System.Agents.MCP.Client as McpClient
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.SessionStore (SessionMeta (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import qualified System.Agents.Tools.Base as ToolBase
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Context (ToolExecutionContext (..), contextSnapshot, mkMinimalContext)
import qualified System.Agents.Tools.McpToolbox as McpTools
import System.Agents.Tools.ResourceReport (ResourceReporter (..), mcpResultResources)
import System.Agents.Tools.ScriptRuntime (Launch (..), SandboxMechanism (..), ToolRuntimeConfig (..), defaultToolRuntimeConfig)
import System.Agents.Tools.ScriptTypes (ScriptDescription (..), ScriptInfo (..), validateScriptV2)

toolBudgetTestSuite :: TestTree
toolBudgetTestSuite =
    testGroup
        "Tool budgets (buckette, delivery 2)"
        [ mergeTests
        , middlewareTests
        , runtimeTests
        , mcpTests
        , isolationTests
        , testCase "a session end to end: a bash tool's describe resources are held and settled" endToEndTest
        , testGroup "live (skipped without the dev tenant)" [testCase "a tool call holds and settles on the dev tenant" liveToolTest, testCase "an isolated call reports its usage to the dev tenant" liveIsolatedTest]
        ]

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

decls :: LBS8.ByteString -> [ResourceDecl]
decls raw = either error id (Aeson.eitherDecode raw)

budgeted :: LBS8.ByteString -> BudgetedCall
budgeted raw = BudgetedCall (decls raw) Nothing Nothing

callNamed :: Text -> Text -> Text -> LlmToolCall
callNamed callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= args]
            ]

ctx0 :: ToolExecutionContext
ctx0 = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) (\_ _ -> fail "no portal")

-- | A bucket with the dimensions the tool tests use.
toolBucket :: MemBucket
toolBucket =
    memBucket
        [ ("tokens", (10000, True))
        , ("usd", (100, True))
        , ("api_calls", (10, True))
        , ("slots", (2, True))
        , ("calls", (0, False))
        ]

reserveBudget :: LBS8.ByteString
reserveBudget =
    "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}}, \
    \\"tools\": {\"map\": {\"page_loads\": \"api_calls\", \"wall_seconds\": null}}}"

newFixture :: IO Fixture
newFixture = fixtureWith toolBucket baseCfg False

-- | Run one call through the middleware; @body@ is the tool (it gets the call's context).
runTool :: Fixture -> AgentBudget -> BudgetedCall -> Text -> (ToolExecutionContext -> IO ()) -> IO (AsyncToolResponse, Int)
runTool fx ab bc args body = do
    ran <- newIORef (0 :: Int)
    let next ctx _ = do
            modifyIORef ran (+ 1)
            body ctx
            pure (ToolComplete (TextResponse "ok"))
    r <- toolBudgetMiddleware fx.fxEnv ab "s1" bc next ctx0 (callNamed "call_1" "bash_t" args)
    (,) r <$> readIORef ran

responseText :: AsyncToolResponse -> Text
responseText = \case
    ToolComplete (TextResponse t) -> t
    ToolComplete other -> Text.pack (show other)
    ToolYield{} -> "<yield>"

report :: Map.Map Text Double -> ToolExecutionContext -> IO ()
report m ctx = mapM_ (\r -> r.rrReported m) ctx.ctxResourceReporter

failed :: ToolExecutionContext -> IO ()
failed ctx = mapM_ (.rrFailed) ctx.ctxResourceReporter

commits :: Fixture -> IO [Amounts]
commits fx = (\cs -> [a | CallCommit _ _ a _ <- cs]) <$> calls fx.fxMem

reserves :: Fixture -> IO [ReserveRequest]
reserves fx = (\cs -> [r | CallReserve _ r <- cs]) <$> calls fx.fxMem

consumes :: Fixture -> IO [ConsumeRequest]
consumes fx = (\cs -> [r | CallConsume _ r <- cs]) <$> calls fx.fxMem

amount :: Fixture -> Dimension -> IO Double
amount fx d = maybe 0 (\b -> maybe 0 (.mdCurrent) (Map.lookup d b.mbDimensions)) <$> readBucket fx.fxMem bucket

waitUntilTrue :: Int -> IO Bool -> IO Bool
waitUntilTrue n cond = do
    ok <- cond
    if ok || n <= 0 then pure ok else threadDelay 100000 >> waitUntilTrue (n - 1) cond

writeTool :: FilePath -> String -> IO ()
writeTool path content = do
    writeFile path content
    perms <- getPermissions path
    setPermissions path (setOwnerExecutable True perms)

describeThen :: String -> String -> String
describeThen json body =
    unlines ["#!/usr/bin/env bash", "if [[ \"$1\" == \"describe\" ]]; then", "  cat << 'EOF'", json, "EOF", "  exit 0", "fi", body]

loadTool :: ToolRuntimeConfig -> FilePath -> IO ScriptDescription
loadTool cfg path = Bash.loadScriptWith cfg (Tracer (const (pure ()))) path >>= either (\e -> assertFailure (show e) >> fail "load") pure

-- | A reporter that collects what it is told.
collector :: IO (ResourceReporter, IORef (Map.Map Text Double), IORef (Map.Map Text Double))
collector = do
    rep <- newIORef Map.empty
    mea <- newIORef Map.empty
    let r =
            ResourceReporter
                { rrReported = \m -> modifyIORef rep (Map.unionWith (+) m)
                , rrMeasured = \m -> modifyIORef mea (Map.unionWith (+) m)
                , rrFailed = pure ()
                , rrWantsFile = True
                }
    pure (r, rep, mea)

-------------------------------------------------------------------------------
-- Merging and placement
-------------------------------------------------------------------------------

mergeTests :: TestTree
mergeTests =
    testGroup
        "decorators"
        [ testCase "a call's budget decorators merge: the last one wins per name, none silences" $ do
            let first = decls "[{\"name\": \"a\", \"kind\": \"consume\", \"amount\": 1}, {\"name\": \"b\", \"kind\": \"hold\", \"amount\": 1}]"
                second = decls "[{\"name\": \"a\", \"kind\": \"reserve\", \"amount\": 2}, {\"name\": \"b\", \"kind\": \"none\"}]"
            case budgetedCallOf [WithBudget first Nothing, WithTimeout 30, WithBudget second (Just ToolStop), WithTimeout 90] of
                Nothing -> assertFailure "a budget"
                Just bc -> do
                    map (\r -> (r.rdName, r.rdKind)) bc.bcResources @?= [("a", KindReserve)]
                    bc.bcOnRefused @?= Just ToolStop
                    bc.bcTimeoutSeconds @?= Just 90
            budgetedCallOf [WithTimeout 3] @?= Nothing
        , testCase "a tool's own declaration comes first: the agent's wrappers override it, a bad one is traced" $ do
            fx <- newFixture
            let agentPolicy _ _ = Decorate [WithBudget (decls "[{\"name\": \"usd\", \"kind\": \"none\"}]") Nothing] RunSync
            policy <- declaredResourcesPolicy fx.fxEnv [("bash_t", Right (decls "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 1}, {\"name\": \"slots\", \"kind\": \"hold\", \"amount\": 1}]")), ("mcp_x", Left "bad")] agentPolicy
            let (ds, base) = flattenDisposition (policy ctx0 (callNamed "c" "bash_t" "{}"))
            base @?= RunSync
            fmap (map (.rdName) . (.bcResources)) (budgetedCallOf ds) @?= Just ["slots"]
            traces <- readIORef fx.fxTraces
            [x.btTool | x@Trace.BudgetMetaIgnored{} <- traces] @?= ["mcp_x"]
        , testCase "the budget acts once, outside retries" $ do
            budgetRuns <- newIORef (0 :: Int)
            attempts <- newIORef (0 :: Int)
            let env = defaultWrapperEnv{weBudget = Just (\_ next ctx call -> modifyIORef budgetRuns (+ 1) >> next ctx call)}
                base _ _ = do
                    n <- atomicModifyIORef' attempts (\x -> (x + 1, x + 1))
                    when (n == 1) $ throwIO (userError "flaky")
                    pure (ToolComplete (TextResponse "ok"))
                rs = decls "[{\"name\": \"a\", \"kind\": \"consume\", \"amount\": 1}]"
            r <- applyDecorators env [WithRetries 2, WithBudget rs Nothing] base ctx0 (callNamed "c" "t" "{}")
            responseText r @?= "ok"
            readIORef budgetRuns >>= (@?= 1)
            readIORef attempts >>= (@?= 2)
        , testCase "a call a before hook denies costs nothing" $ do
            budgetRuns <- newIORef (0 :: Int)
            let env = defaultWrapperEnv{weBudget = Just (\_ next ctx call -> modifyIORef budgetRuns (+ 1) >> next ctx call)}
                rs = decls "[{\"name\": \"a\", \"kind\": \"consume\", \"amount\": 1}]"
            _ <- applyDecorators env [WithBudget rs Nothing, WithBeforeHook (HookCommand "false")] (\_ _ -> pure (ToolComplete (TextResponse "ran"))) ctx0 (callNamed "c" "t" "{}")
            readIORef budgetRuns >>= (@?= 0)
        , testCase "without a budget configured, the decorator changes nothing" $ do
            let rs = decls "[{\"name\": \"a\", \"kind\": \"consume\", \"amount\": 1}]"
            r <- applyDecorators defaultWrapperEnv [WithBudget rs Nothing] (\_ _ -> pure (ToolComplete (TextResponse "ran"))) ctx0 (callNamed "c" "t" "{}")
            responseText r @?= "ran"
        , testCase "amounts from arguments: scale, default, missing, negative" $ do
            let [r] = decls "[{\"name\": \"p\", \"kind\": \"consume\", \"amount\": {\"arg\": \"pages\", \"scale\": 2, \"default\": 5}}]"
                [strict] = decls "[{\"name\": \"p\", \"kind\": \"consume\", \"amount\": {\"arg\": \"pages\"}}]"
            resolveAmount (Aeson.object ["pages" Aeson..= (3 :: Int)]) r @?= Right (Just 6)
            resolveAmount (Aeson.object []) r @?= Right (Just 5)
            assertBool "missing without default" (either (const True) (const False) (resolveAmount (Aeson.object []) strict))
            assertBool "negative" (either (const True) (const False) (resolveAmount (Aeson.object ["pages" Aeson..= (-1 :: Int)]) strict))
        , testCase "tools.waitSeconds parses; a measured name the runtime does not measure is refused" $ do
            case parseBudget "{\"mode\": \"report\", \"tools\": {\"waitSeconds\": 5, \"onRefused\": \"wait\"}}" of
                Left e -> assertFailure e
                Right b -> fmap (.tbWaitSeconds) b.budgetTools @?= Just (Just 5)
            assertBool "refused" (not (null (validateResources (decls "[{\"name\": \"usd\", \"kind\": \"report\", \"actual\": \"measured\"}]"))))
        , testCase "a refusal told to the model names amounts, never a bucket" $ do
            now <- getCurrentTime
            let r = Refusal ReasonExhausted MidRun ActStop (Map.fromList [("api_calls", 1)]) (Map.fromList [("api_calls", 1)]) (Just (EtaAt 60)) Nothing ""
                t = refusalText now r
            assertBool (Text.unpack t) ("api_calls short by 1 (0 available); retry possible after" `Text.isInfixOf` t)
        ]

-------------------------------------------------------------------------------
-- The middleware, on the in-memory ledger
-------------------------------------------------------------------------------

middlewareTests :: TestTree
middlewareTests =
    testGroup
        "middleware"
        [ testCase "consume: one hold of the declared amount (from the arguments), committed in full" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            (r, ran) <- runTool fx ab (budgeted "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": {\"arg\": \"max_pages\", \"scale\": 2, \"default\": 1}}]") "{\"max_pages\": 3}" (const (pure ()))
            (responseText r, ran) @?= ("ok", 1)
            rs <- reserves fx
            map (.rrqAmounts) rs @?= [Map.fromList [("api_calls", 6)]]
            case rs of
                [q] -> do
                    assertBool "transaction" (maybe False ("s1:tool:call_1:" `Text.isPrefixOf`) q.rrqTransactionId)
                    KeyMap.lookup "toolCall" q.rrqMetadata @?= Just (Aeson.String "s1:call_1")
                    KeyMap.lookup "tool" q.rrqMetadata @?= Just (Aeson.String "bash_t")
                    KeyMap.lookup "kind" q.rrqMetadata @?= Just (Aeson.String "tool")
                _ -> assertFailure "one reserve"
            commits fx >>= (@?= [Map.fromList [("api_calls", 6)]])
            activeHolds fx.fxMem bucket >>= (@?= Map.empty)
            amount fx "api_calls" >>= (@?= 4)
        , testCase "reserve: the reported actual is committed, capped at the hold" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
                bc = budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\"}]"
            _ <- runTool fx ab bc "{}" (report (Map.fromList [("usd", 0.12)]))
            _ <- runTool fx ab bc "{}" (report (Map.fromList [("usd", 2)]))
            commits fx >>= (@?= [Map.fromList [("usd", 0.12)], Map.fromList [("usd", 0.5)]])
        , testCase "reserve: a failed call gives it back, unless on_failure commits" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            _ <- runTool fx ab (budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\"}]") "{}" (\c -> report (Map.fromList [("usd", 0.3)]) c >> failed c)
            _ <- runTool fx ab (budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\", \"on_failure\": \"commit\"}]") "{}" (\c -> report (Map.fromList [("usd", 0.3)]) c >> failed c)
            commits fx >>= (@?= [Map.fromList [("usd", 0)], Map.fromList [("usd", 0.3)]])
        , testCase "reserve: a missing report commits the bound and is traced" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            _ <- runTool fx ab (budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\"}]") "{}" (const (pure ()))
            commits fx >>= (@?= [Map.fromList [("usd", 0.5)]])
            traces <- readIORef fx.fxTraces
            assertBool "report_missing" (not (null [() | Trace.BudgetReportMissing{} <- traces]))
        , testCase "an exception settles as a failure and goes on" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            r <- try (runTool fx ab (budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5}]") "{}" (const (throwIO (userError "boom"))))
            case r of
                Left (_ :: SomeException) -> pure ()
                Right _ -> assertFailure "the exception goes on"
            commits fx >>= (@?= [Map.fromList [("usd", 0)]])
        , testCase "hold: held during the call, all of it freed" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            during <- newIORef 0
            _ <- runTool fx ab (budgeted "[{\"name\": \"slots\", \"kind\": \"hold\", \"amount\": 1}]") "{}" (\_ -> Map.size <$> activeHolds fx.fxMem bucket >>= writeIORef during)
            readIORef during >>= (@?= (1 :: Int))
            commits fx >>= (@?= [Map.fromList [("slots", 0)]])
            amount fx "slots" >>= (@?= 2)
        , testCase "report: measured calls are reported Partial after the call" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            _ <- runTool fx ab (budgeted "[{\"name\": \"calls\", \"kind\": \"report\", \"actual\": \"measured\"}, {\"name\": \"wall_seconds\", \"kind\": \"report\", \"actual\": \"measured\"}]") "{}" (const (pure ()))
            flushReporter fx.fxEnv 5
            cs <- consumes fx
            map (.crqAmounts) cs @?= [Map.fromList [("calls", 1)]]
            assertBool "partial" (all (.crqPartial) cs)
            map (.crqIdempotencyKey) cs @?= [Just "s1:call_1:report"]
        , testCase "a missing argument without default fails the call before anything is asked" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            (r, ran) <- runTool fx ab (budgeted "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": {\"arg\": \"max_pages\"}}]") "{}" (const (pure ()))
            ran @?= 0
            assertBool (Text.unpack (responseText r)) ("max_pages is missing" `Text.isInfixOf` responseText r)
            calls fx.fxMem >>= (@?= [])
        , testCase "refused, tell: the model is told what is short, the call does not run" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            (r, ran) <- runTool fx ab (budgeted "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": 25}]") "{}" (const (pure ()))
            ran @?= 0
            assertBool (Text.unpack (responseText r)) ("api_calls short by 15 (10 available)" `Text.isInfixOf` responseText r)
            traces <- readIORef fx.fxTraces
            [x.btAction | x@Trace.BudgetToolRefusal{} <- traces] @?= ["tell"]
        , testCase "refused, stop: the run stops at its next completion" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            (r, _) <- runTool fx ab (BudgetedCall (decls "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": 25}]") (Just ToolStop) Nothing) "{}" (const (pure ()))
            assertBool "told" ("The run stops here" `Text.isInfixOf` responseText r)
            s <- step fx ab 10
            case s of
                Left (BudgetRefused rf) -> (rf.rfAction, rf.rfReason) @?= (ActStop, ReasonExhausted)
                Right () -> assertFailure "the run stops"
            -- once: the next run asks again
            step fx ab 10 >>= either (assertFailure . show) pure
        , testCase "refused, defer: the call is deferred" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            (r, ran) <- runTool fx ab (BudgetedCall (decls "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": 25}]") (Just ToolDefer) Nothing) "{}" (const (pure ()))
            (responseText r, ran) @?= ("<yield>", 0)
        , testCase "refused, wait: sleeps until the ETA, then holds" $ do
            fx0 <- fixtureWith toolBucket{mbEta = Just (EtaAt 20)} baseCfg False
            let env = fx0.fxEnv
                fx = fx0{fxEnv = env{beSleep = \s -> modifyIORef fx0.fxSlept (s :) >> credit fx0.fxMem bucket "api_calls" 20}}
                ab = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}}, \"tools\": {\"onRefused\": \"wait\", \"waitSeconds\": 60}}"
            (_, ran) <- runTool fx ab (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 25}]") "{}" (const (pure ()))
            ran @?= 1
            readIORef fx.fxSlept >>= (@?= [20])
        , testCase "mode report: every kind is reported, nothing is held or refused" $ do
            fx <- newFixture
            let ab = agentBudget fx "{\"mode\": \"report\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}}"
            (_, ran) <- runTool fx ab (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 25}]") "{}" (const (pure ()))
            ran @?= 1
            flushReporter fx.fxEnv 5
            reserves fx >>= (@?= [])
            map (.crqAmounts) <$> consumes fx >>= (@?= [Map.fromList [("api_calls", 25)]])
        , testCase "a resource on a dimension the run holds is taken from the run's hold" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            step fx ab 100 >>= either (assertFailure . show) pure
            _ <- runTool fx ab (budgeted "[{\"name\": \"tokens\", \"kind\": \"reserve\", \"amount\": 300, \"actual\": \"reported\"}]") "{}" (report (Map.fromList [("tokens", 50)]))
            length <$> reserves fx >>= (@?= 1)
            _ <- endRun fx.fxEnv "s1" "idle"
            commits fx >>= (@?= [Map.fromList [("tokens", 150)]])
        , testCase "the run's hold grows for a tool that needs more than is left" $ do
            fx <- newFixture
            let ab = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}, \"grow\": {\"tokens\": 500}}}"
            step fx ab 900 >>= either (assertFailure . show) pure
            _ <- runTool fx ab (budgeted "[{\"name\": \"tokens\", \"kind\": \"consume\", \"amount\": 300}]") "{}" (const (pure ()))
            cs <- calls fx.fxMem
            [a | CallGrow _ _ a <- cs] @?= [Map.fromList [("tokens", 500)]]
        , testCase "tools.map renames and drops; a dimension the bucket lacks is ignored, or refused under unmapped error" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
                bc = budgeted "[{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": 1}, {\"name\": \"wall_seconds\", \"kind\": \"report\", \"actual\": \"measured\"}, {\"name\": \"gpu_hours\", \"kind\": \"consume\", \"amount\": 1}]"
            (_, ran) <- runTool fx ab bc "{}" (const (pure ()))
            ran @?= 1
            map (.rrqAmounts) <$> reserves fx >>= (@?= [Map.fromList [("api_calls", 1)]])
            traces <- readIORef fx.fxTraces
            [x.btDimension | x@Trace.BudgetUnmapped{} <- traces] @?= ["gpu_hours"]
            let strict = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}}, \"tools\": {\"unmapped\": \"error\"}}"
            (r, ran2) <- runTool fx strict bc "{}" (const (pure ()))
            ran2 @?= 0
            assertBool (Text.unpack (responseText r)) ("does not have" `Text.isInfixOf` responseText r)
        , testCase "dry run: checks, holds nothing, reports what was used" $ do
            fx <- fixtureWith toolBucket baseCfg True
            let ab = agentBudget fx reserveBudget
            (_, ran) <- runTool fx ab (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 25}]") "{}" (const (pure ()))
            ran @?= 1
            flushReporter fx.fxEnv 5
            reserves fx >>= (@?= [])
            cs <- calls fx.fxMem
            length [() | CallCheck{} <- cs] @?= 1
            traces <- readIORef fx.fxTraces
            assertBool "would refuse" (not (null [() | Trace.BudgetWouldRefuse{} <- traces]))
            map (.crqAmounts) <$> consumes fx >>= (@?= [Map.fromList [("api_calls", 25)]])
        , testCase "unreachable: closed refuses the call, open runs it unreserved and reports" $ do
            fx <- newFixture
            setUnreachable fx.fxMem True
            let ab = agentBudget fx reserveBudget
            (_, ran) <- runTool fx ab (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 1}]") "{}" (const (pure ()))
            ran @?= 0
            let open = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}}, \"tools\": {\"onUnreachable\": \"open\"}}"
            (_, ran2) <- runTool fx open (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 1}]") "{}" (const (pure ()))
            ran2 @?= 1
            traces <- readIORef fx.fxTraces
            assertBool "unreserved" (not (null [() | Trace.BudgetUnreserved{} <- traces]))
        , testCase "a call started again after a restart adopts its own hold" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            now <- getCurrentTime
            Right (Reserved old) <- fx.fxMem.mlLedger.lgReserve bucket (ReserveRequest (Map.fromList [("api_calls", 1)]) Nothing (addSeconds 600 now) (Just "s1:tool:call_1:old") (KeyMap.fromList ["session" Aeson..= ("s1" :: Text), "toolCall" Aeson..= ("s1:call_1" :: Text)]))
            _ <- runTool fx ab (budgeted "[{\"name\": \"api_calls\", \"kind\": \"consume\", \"amount\": 1}]") "{}" (const (pure ()))
            length <$> reserves fx >>= (@?= 1)
            cs <- calls fx.fxMem
            [rid | CallCommit _ rid _ _ <- cs] @?= [old.rvId]
        , testCase "a tool hold a previous process left is given back at the session's next completion" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            now <- getCurrentTime
            Right (Reserved lost) <- fx.fxMem.mlLedger.lgReserve bucket (ReserveRequest (Map.fromList [("api_calls", 3)]) Nothing (addSeconds 600 now) (Just "s1:tool:call_7:old") (KeyMap.fromList ["session" Aeson..= ("s1" :: Text), "toolCall" Aeson..= ("s1:call_7" :: Text)]))
            step fx ab 10 >>= either (assertFailure . show) pure
            gone <- waitUntilTrue 30 (not . Map.member lost.rvId <$> activeHolds fx.fxMem bucket)
            assertBool "released" gone
            -- the run's own hold was not adopted from it
            Map.size <$> activeHolds fx.fxMem bucket >>= (@?= 1)
            amount fx "api_calls" >>= (@?= 10)
        , testCase "a long call has its hold refreshed" $ do
            fx <- newFixture
            let ab = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}}, \"tools\": {\"holdTtlSeconds\": 2}}"
            _ <- runTool fx ab (budgeted "[{\"name\": \"slots\", \"kind\": \"hold\", \"amount\": 1}]") "{}" (const (threadDelay 2300000))
            cs <- calls fx.fxMem
            assertBool "refreshed" (not (null [() | CallRefresh{} <- cs]))
        , testCase "what a service reports after its call is settled is reported as it comes" $ do
            fx <- newFixture
            let ab = agentBudget fx reserveBudget
            kept <- newIORef Nothing
            _ <- runTool fx ab (budgeted "[{\"name\": \"page_loads\", \"kind\": \"report\", \"actual\": \"reported\"}]") "{}" (\c -> writeIORef kept c.ctxResourceReporter)
            readIORef kept >>= mapM_ (\r -> r.rrReported (Map.fromList [("page_loads", 2)]))
            flushReporter fx.fxEnv 5
            map (.crqAmounts) <$> consumes fx >>= (@?= [Map.fromList [("api_calls", 2)]])
        , testCase "settleEvery commits the run on the way and holds again" $ do
            fx <- newFixture
            let ab = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}, \"settleEvery\": 2}}"
            mapM_ (\_ -> step fx ab 10 >>= either (assertFailure . show) pure) [1 :: Int .. 3]
            length <$> reserves fx >>= (@?= 2)
            commits fx >>= (@?= [Map.fromList [("tokens", 20)]])
        ]
  where
    addSeconds :: Double -> UTCTime -> UTCTime
    addSeconds s = addUTCTime (realToFrac s)

-------------------------------------------------------------------------------
-- The bash runtime: AGENT_RESOURCE_REPORT, measures, stream events
-------------------------------------------------------------------------------

-- | A v2 oneshot tool that writes a report when it is given a file.
reportingTool :: String -> String
reportingTool runtime =
    describeThen
        ("{\"protocol\": 2, \"slug\": \"r\", \"description\": \"d\", \"args\": []" <> runtime <> ", \"resources\": [{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\"}]}")
        "if [ -n \"$AGENT_RESOURCE_REPORT\" ]; then echo '{\"usd\": 0.25, \"pages\": 3, \"bad\": -1, \"word\": \"x\"}' > \"$AGENT_RESOURCE_REPORT\"; printf '{\"p\": \"%s\"}\\n' \"$AGENT_RESOURCE_REPORT\"; else echo '{\"p\": \"none\"}'; fi"

runReporting :: ToolRuntimeConfig -> ToolExecutionContext -> FilePath -> IO (Either String Text, Map.Map Text Double, Map.Map Text Double)
runReporting cfg ctx path = do
    (r, rep, mea) <- collector
    d <- loadTool cfg path
    out <- Bash.runValueWith cfg (Tracer (const (pure ()))) d (Just ctx{ctxResourceReporter = Just r}) (Aeson.object [])
    (,,) (either (Left . show) (Right . pathOf) out) <$> readIORef rep <*> readIORef mea

-- | The @p@ a reporting tool printed.
pathOf :: ByteString -> Text
pathOf out = Text.takeWhile (/= '"') (snd (Text.breakOnEnd "\"p\":\"" (TextEnc.decodeUtf8 out)))

-- | A session sandbox that runs everything on the host: the sandbox's code path, no container.
hostHook :: SessionSandboxHook
hostHook =
    SessionSandboxHook
        { sshActive = pure True
        , sshWrap = pure . Right
        , sshExec = \req -> do
            e <- getEnvironment
            pure $ case req.erArgv of
                (c : as) -> Right (Launch c as e Nothing)
                [] -> Left "empty"
        , sshStatus = pure Nothing
        , sshSnapshot = \_ -> pure (Left "no snapshots")
        }

runtimeTests :: TestTree
runtimeTests =
    testGroup
        "bash runtime"
        [ testCase "describe resources parse, show in describe-tool's JSON, and are validated" $ do
            withSystemTempDirectory "tool-budget" $ \dir -> do
                let t = dir </> "t"
                writeTool t (reportingTool "")
                d <- loadTool defaultToolRuntimeConfig t
                map (.rdName) d.scriptInfo.scriptResources @?= ["usd"]
                case Aeson.toJSON d.scriptInfo of
                    Aeson.Object o -> assertBool "resources in JSON" (KeyMap.member "resources" o)
                    _ -> assertFailure "an object"
                let bad = d.scriptInfo{scriptResources = decls "[{\"name\": \"usd\", \"kind\": \"report\", \"actual\": \"measured\"}]"}
                assertBool "a problem" (any ("resources:" `elem'`) (validateScriptV2 defaultToolRuntimeConfig bad))
        , testCase "a oneshot tool writes its report; it is read, filtered and removed; measures are given" $
            withSystemTempDirectory "tool-budget" $ \dir -> do
                let t = dir </> "t"
                writeTool t (reportingTool "")
                (out, rep, mea) <- runReporting defaultToolRuntimeConfig ctx0 t
                rep @?= Map.fromList [("usd", 0.25), ("pages", 3)]
                assertBool "stdout measured" (Map.member "stdout_bytes" mea)
                case out of
                    Right path -> do
                        assertBool (Text.unpack path) ("agents-exe-report-" `Text.isInfixOf` path)
                        doesDirectoryExist (takeDir (Text.unpack path)) >>= (@?= False)
                    Left e -> assertFailure e
        , testCase "without a reporter the tool is given no file" $
            withSystemTempDirectory "tool-budget" $ \dir -> do
                let t = dir </> "t"
                writeTool t (reportingTool "")
                d <- loadTool defaultToolRuntimeConfig t
                out <- Bash.runValueWith defaultToolRuntimeConfig (Tracer (const (pure ()))) d (Just ctx0) (Aeson.object [])
                either (Left . show) (Right . pathOf) out @?= Right "none"
        , testCase "under bwrap, the report file stays writable" $ do
            bw <- findExecutable "bwrap"
            usable <- case bw of
                Nothing -> pure False
                Just _ -> (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "bwrap" ["--ro-bind", "/", "/", "true"] ""
            if not usable
                then putStrLn "  (skipped: no usable bwrap)"
                else withSystemTempDirectory "tool-budget" $ \dir -> do
                    let t = dir </> "t"
                        cfg = defaultToolRuntimeConfig{sandboxMechanism = Just SandboxBwrap}
                    writeTool t (reportingTool ", \"runtime\": {\"sandbox\": {\"fs\": {\"read\": [], \"write\": []}, \"net\": \"none\"}}")
                    (out, rep, _) <- runReporting cfg ctx0 t
                    either assertFailure (const (pure ())) out
                    rep @?= Map.fromList [("usd", 0.25), ("pages", 3)]
        , testCase "in a session sandbox, the file is made and read where the tool runs" $
            withSystemTempDirectory "tool-budget" $ \dir -> do
                let t = dir </> "t"
                writeTool t (reportingTool "")
                (out, rep, _) <- runReporting defaultToolRuntimeConfig ctx0{ctxSessionSandbox = Just hostHook} t
                rep @?= Map.fromList [("usd", 0.25), ("pages", 3)]
                case out of
                    Right path -> do
                        assertBool "in the instance's /tmp" ("/tmp/agents-exe-report-" `Text.isPrefixOf` path)
                        doesDirectoryExist (takeDir (Text.unpack path)) >>= (@?= False)
                    Left e -> assertFailure e
        , testCase "in a podman session sandbox (skipped without podman)" podmanReportTest
        , testCase "a stream tool's events carry resources" $
            withSystemTempDirectory "tool-budget" $ \dir -> do
                let t = dir </> "s"
                writeTool t $
                    describeThen
                        "{\"protocol\": 2, \"slug\": \"s\", \"description\": \"d\", \"args\": [], \"process\": {\"mode\": \"stream\"}, \"resources\": [{\"name\": \"pages\", \"kind\": \"report\", \"actual\": \"reported\"}]}"
                        "echo '{\"page\": 1, \"resources\": {\"pages\": 1}}'; echo '{\"page\": 2, \"resources\": {\"pages\": 2}}'; echo '{\"done\": true}'"
                (out, rep, _) <- runReporting defaultToolRuntimeConfig ctx0 t
                either assertFailure (const (pure ())) out
                rep @?= Map.fromList [("pages", 3)]
        ]
  where
    elem' :: String -> String -> Bool
    elem' pat s = Text.pack pat `Text.isInfixOf` Text.pack s
    takeDir :: FilePath -> FilePath
    takeDir = reverse . drop 1 . dropWhile (/= '/') . reverse

podmanReportTest :: Assertion
podmanReportTest = do
    exe <- findExecutable "podman"
    let image = "docker.io/library/debian:bookworm-slim"
    present <- case exe of
        Nothing -> pure False
        Just _ -> (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", image] ""
    if not present
        then putStrLn "  (skipped: no podman, or no debian:bookworm-slim)"
        else withSystemTempDirectory "tool-budget" $ \dir -> do
            store <- Text.pack . show <$> UUID.nextRandom
            let b = podmanBackend (defaultPodmanConfig (SandboxHostId ("test-" <> store)) store)
            st <- mkMemorySandboxStore
            mgr <- newSandboxManager defaultSandboxConfig{scStoreId = store} (singleHost b) st
            sid <- SessionId <$> UUID.nextRandom
            let cleanup = st.sstList >>= \recs -> void (deleteSandboxes mgr False (map fst recs))
            flip finally cleanup $ do
                _ <- createRecord mgr sid (defaultSandboxSpec (Text.pack image)){specMounts = [SandboxMount dir dir False]} False
                let t = dir </> "t"
                writeTool t (reportingTool "")
                (out, rep, _) <- runReporting defaultToolRuntimeConfig ctx0{ctxSessionSandbox = Just (hookFor mgr (pure 0) (\_ -> pure ()) sid)} t
                either assertFailure (const (pure ())) out
                rep @?= Map.fromList [("usd", 0.25), ("pages", 3)]
                -- the directory is gone from the instance, and was never on the host
                case out of
                    Right path -> do
                        Right l <- (hookFor mgr (pure 0) (\_ -> pure ()) sid).sshExec (ExecRequest ["test", "-e", Text.unpack path] [] Nothing Nothing False)
                        (c, _, _) <- readCreateProcessWithExitCode (proc l.launchCommand l.launchArgs) ""
                        c @?= ExitFailure 1
                    Left _ -> pure ()

-------------------------------------------------------------------------------
-- Isolated calls: --isolate-tools and run_as report what they used
-------------------------------------------------------------------------------

isolationTests :: TestTree
isolationTests =
    testGroup
        "isolated calls report their usage"
        [ testCase "a result envelope carries resources and measures; a bad report is no report, not a failed call" $ do
            token <- newContinuationToken
            let parse :: LBS8.ByteString -> Either String IsolationResultEnvelope
                parse = Aeson.eitherDecode
                tok = Aeson.encode token
            fmap (\e -> (e.ireResources, e.ireMeasured)) (parse (envelopeJson tok "\"status\":\"success\",\"result\":{\"type\":\"text\",\"content\":\"x\"},\"resources\":{\"usd\":0.12,\"bad\":-1,\"word\":\"x\"},\"measured\":{\"stdout_bytes\":3}"))
                @?= Right (Just (Map.fromList [("usd", 0.12)]), Just (Map.fromList [("stdout_bytes", 3)]))
            fmap (\e -> (e.ireStatus, e.ireResources)) (parse (envelopeJson tok "\"status\":\"success\",\"result\":{\"type\":\"text\",\"content\":\"x\"},\"resources\":\"lots\""))
                @?= Right (IsolationSuccess, Nothing)
            let env = mkIsolationEnvelope token (callNamed "call_1" "bash_r" "{}") (contextSnapshot ctx0) (RunIsolated (LocalProcess "/w")) Nothing
            case Aeson.toJSON env{ieReportResources = True} of
                Aeson.Object o -> KeyMap.lookup "reportResources" o @?= Just (Aeson.Bool True)
                _ -> assertFailure "an object"
            case Aeson.toJSON env of
                Aeson.Object o -> KeyMap.member "reportResources" o @?= False
                _ -> assertFailure "an object"
            Aeson.eitherDecode (Aeson.encode env{ieReportResources = True}) @?= Right env{ieReportResources = True}
        , testCase "--isolate-tools: the worker's report is committed, not the bound" $
            isolatedCase (workerAnswering okResult ",\"resources\":{\"usd\":0.12}") $ \fx r -> do
                responseText r @?= "isolated"
                commits fx >>= (@?= [Map.fromList [("usd", 0.12)]])
                noTrace fx isMissing
        , testCase "--isolate-tools: a report above the bound is clamped to it, and traced" $
            isolatedCase (workerAnswering okResult ",\"resources\":{\"usd\":2}") $ \fx _ -> do
                commits fx >>= (@?= [Map.fromList [("usd", 0.5)]])
                traces <- readIORef fx.fxTraces
                [(t.btResource, t.btActual, t.btBound) | t@Trace.BudgetReportClamped{} <- traces] @?= [("usd", 2, 0.5)]
        , testCase "--isolate-tools: a worker that reports nothing costs the bound, traced" $
            fallsBack (workerAnswering okResult "")
        , testCase "--isolate-tools: a worker that crashes costs the bound, even if it printed a report" $
            fallsBack (workerAnswering okResult ",\"resources\":{\"usd\":0.1}" <> "exit 1\n")
        , testCase "--isolate-tools: a killed worker costs the bound" $
            fallsBack (workerAnswering okResult ",\"resources\":{\"usd\":0.1}" <> "kill -9 $$\n")
        , testCase "--isolate-tools: a report for another call is not used" $
            fallsBack (workerFor "\"$TOKEN-other\"" (okResult <> ",\"resources\":{\"usd\":0.1}"))
        , testCase "--isolate-tools: a malformed report costs the bound" $
            fallsBack (workerAnswering okResult ",\"resources\":{\"usd\":\"0.1\"}")
        , testCase "--isolate-tools: an error the worker reports usage for fails the call (on_failure release)" $
            isolatedCase (workerAnswering "\"status\":\"error\",\"error\":\"boom\"" ",\"resources\":{\"usd\":0.3}") $ \fx r -> do
                assertBool (Text.unpack (responseText r)) ("isolation error: boom" `Text.isInfixOf` responseText r)
                commits fx >>= (@?= [Map.fromList [("usd", 0)]])
        , testCase "--isolate-tools in a podman container: the report crosses back (skipped without podman)" podmanIsolationTest
        , testCase "run_as: the report file is writable by the tool's user and read only here" $ do
            (r, rep, _) <- collector
            Bash.withResourceReportFile True (Just ctx0{ctxResourceReporter = Just r}) $ \env -> case lookup "AGENT_RESOURCE_REPORT" env of
                Nothing -> assertFailure "no report file"
                Just file -> do
                    dirMode <- (.&. 0o777) . Posix.fileMode <$> Posix.getFileStatus (takeDirectory file)
                    fileMode <- (.&. 0o777) . Posix.fileMode <$> Posix.getFileStatus file
                    (dirMode, fileMode) @?= (0o711, 0o622)
                    asOther <- writeAsOtherUser file
                    case asOther of
                        Nothing -> do
                            putStrLn "  (cross-user write skipped: no podman unshare/setpriv)"
                            writeFile file "{\"usd\": 0.2}"
                        Just (code, err) -> (code, err) @?= (ExitSuccess, "")
            readIORef rep >>= (@?= Map.fromList [("usd", 0.2)])
        , testCase "without run_as, the report directory stays private to this user" $ do
            (r, rep, _) <- collector
            Bash.withResourceReportFile False (Just ctx0{ctxResourceReporter = Just r}) $ \env -> case lookup "AGENT_RESOURCE_REPORT" env of
                Nothing -> assertFailure "no report file"
                Just file -> do
                    dirMode <- (.&. 0o777) . Posix.fileMode <$> Posix.getFileStatus (takeDirectory file)
                    dirMode @?= 0o700
                    asOther <- writeAsOtherUser file
                    case asOther of
                        Nothing -> putStrLn "  (cross-user write skipped: no podman unshare/setpriv)"
                        Just (code, _) -> assertBool "another user cannot write" (code /= ExitSuccess)
            readIORef rep >>= (@?= Map.empty)
        ]
  where
    okResult = "\"status\":\"success\",\"result\":{\"type\":\"text\",\"content\":\"isolated\"}"
    envelopeJson tok rest = "{\"token\":" <> tok <> "," <> rest <> "}"
    isMissing :: Trace.BudgetTrace -> Bool
    isMissing = \case
        Trace.BudgetReportMissing{} -> True
        _ -> False
    noTrace :: Fixture -> (Trace.BudgetTrace -> Bool) -> Assertion
    noTrace fx p = readIORef fx.fxTraces >>= \ts -> assertBool "no such trace" (not (any p ts))
    fallsBack :: String -> Assertion
    fallsBack worker = isolatedCase worker $ \fx _ -> do
        commits fx >>= (@?= [Map.fromList [("usd", 0.5)]])
        traces <- readIORef fx.fxTraces
        [t.btResource | t@Trace.BudgetReportMissing{} <- traces] @?= ["usd"]

{- | A worker (a @/bin/sh@ script) that reads the envelope, refuses one that
does not ask for a report, and answers @{"token": <token>, <body><extra>}@.
-}
workerAnswering :: String -> String -> String
workerAnswering body extra = workerFor "\"$TOKEN\"" (body <> extra)

workerFor :: String -> String -> String
workerFor tokenExpr rest =
    unlines
        [ "#!/bin/sh"
        , "IN=$(cat)"
        , "TOKEN=$(printf '%s' \"$IN\" | sed -n 's/.*\"token\":\"\\([^\"]*\\)\".*/\\1/p' | head -1)"
        , "case \"$IN\" in *'\"reportResources\":true'*) ;; *) echo 'no reportResources in the envelope' >&2; exit 3;; esac"
        , "printf '{\"token\":\"%s\",%s}\\n' " <> tokenExpr <> " '" <> rest <> "'"
        ]

-- | One call of the reporting tool (@bash_r@, reserve 0.5 usd, reported) through @--isolate-tools@ and its budget.
isolatedCase :: String -> (Fixture -> AsyncToolResponse -> Assertion) -> Assertion
isolatedCase workerScript check = withSystemTempDirectory "tool-budget-isolated" $ \dir -> do
    let t = dir </> "t"
        worker = dir </> "worker"
    writeTool t (reportingTool "")
    writeTool worker workerScript
    d <- loadTool defaultToolRuntimeConfig t
    r <- isolatedCall worker (ToolRegistration.registerBashToolInLLM Nothing d)
    uncurry (flip check) r

isolatedCall :: FilePath -> ToolRegistration.ToolRegistration -> IO (AsyncToolResponse, Fixture)
isolatedCall worker reg = do
    fx <- newFixture
    let ab = agentBudget fx reserveBudget
        isolation = ToolIsolation (LocalProcess worker) (localProcessRunner worker)
        inProcess _ _ = pure (TextResponse "ran in-process")
        next ctx call = ToolComplete <$> isolateToolCalls (Just isolation) (pure [reg]) inProcess ctx call
    r <- toolBudgetMiddleware fx.fxEnv ab "s1" (budgeted "[{\"name\": \"usd\", \"kind\": \"reserve\", \"amount\": 0.5, \"actual\": \"reported\"}]") next ctx0 (callNamed "call_1" "bash_r" "{}")
    pure (r, fx)

{- | The worker runs the call in a podman container (debian:bookworm-slim,
no network), which answers the envelope: the report crosses a real
container boundary back to the budget.
-}
podmanIsolationTest :: Assertion
podmanIsolationTest = do
    exe <- findExecutable "podman"
    let image = "docker.io/library/debian:bookworm-slim"
    present <- case exe of
        Nothing -> pure False
        Just _ -> (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", image] ""
    if not present
        then putStrLn "  (skipped: no podman, or no debian:bookworm-slim)"
        else withSystemTempDirectory "tool-budget-isolated" $ \dir -> do
            let inner = dir </> "inner.sh"
                t = dir </> "t"
                worker = dir </> "worker"
            writeFile inner (workerAnswering "\"status\":\"success\",\"result\":{\"type\":\"text\",\"content\":\"from podman\"}" ",\"resources\":{\"usd\":0.07},\"measured\":{\"stdout_bytes\":11}")
            writeTool worker (unlines ["#!/bin/sh", "exec podman run --rm -i --network none " <> image <> " sh -c \"$(cat '" <> inner <> "')\""])
            writeTool t (reportingTool "")
            d <- loadTool defaultToolRuntimeConfig t
            (r, fx) <- isolatedCall worker (ToolRegistration.registerBashToolInLLM Nothing d)
            responseText r @?= "from podman"
            commits fx >>= (@?= [Map.fromList [("usd", 0.07)]])

{- | Writes @{"usd": 0.2}@ to a file as another user: uid 1000 of the
rootless podman user namespace, who is neither this user nor in its group.
'Nothing' when that cannot be set up here.
-}
writeAsOtherUser :: FilePath -> IO (Maybe (ExitCode, String))
writeAsOtherUser file = do
    podman <- findExecutable "podman"
    setpriv <- findExecutable "setpriv"
    case (podman, setpriv) of
        (Just _, Just _) -> do
            (ok, _, _) <- readProcessWithExitCode "podman" ["unshare", "true"] ""
            if ok /= ExitSuccess
                then pure Nothing
                else do
                    (code, _, err) <-
                        readProcessWithExitCode
                            "podman"
                            ["unshare", "setpriv", "--reuid=1000", "--regid=1000", "--clear-groups", "sh", "-c", "printf '{\"usd\": 0.2}' > \"$1\"", "sh", file]
                            ""
                    pure (Just (code, err))
        _ -> pure Nothing

-------------------------------------------------------------------------------
-- MCP _meta
-------------------------------------------------------------------------------

mcpTests :: TestTree
mcpTests =
    testGroup
        "MCP _meta"
        [ testCase "tools/list _meta declares resources; a bad one is reported, not used" $ do
            good <- mcpRegistration "{\"name\": \"fetch\", \"inputSchema\": {\"type\": \"object\", \"properties\": {}}, \"_meta\": {\"buckette/resources\": [{\"name\": \"page_loads\", \"kind\": \"consume\", \"amount\": 1}]}}" Nothing
            fmap (fmap (map (.rdName)) . snd) (ToolRegistration.toolDeclaredResources good) @?= Just (Right ["page_loads"])
            bad <- mcpRegistration "{\"name\": \"fetch\", \"inputSchema\": {\"type\": \"object\", \"properties\": {}}, \"_meta\": {\"buckette/resources\": [{\"name\": \"x\", \"kind\": \"sometimes\"}]}}" Nothing
            assertBool "unparsed" (maybe False (either (const True) (const False) . snd) (ToolRegistration.toolDeclaredResources bad))
            plain <- mcpRegistration "{\"name\": \"fetch\", \"inputSchema\": {\"type\": \"object\", \"properties\": {}}}" Nothing
            assertBool "nothing declared" (not (isJust (ToolRegistration.toolDeclaredResources plain)))
        , testCase "a call result's _meta carries what it used; an error result fails the call" $ do
            mcpResultResources (Just (KeyMap.fromList [("buckette/resources", Aeson.object ["usd" Aeson..= (0.1 :: Double)])])) @?= Just (Map.fromList [("usd", 0.1)])
            reg <- mcpRegistration "{\"name\": \"fetch\", \"inputSchema\": {\"type\": \"object\", \"properties\": {}}}" (Just "{\"content\": [], \"isError\": true, \"_meta\": {\"buckette/resources\": {\"usd\": 0.1}}}")
            (r, rep, _) <- collector
            failedRef <- newIORef False
            _ <- ToolBase.toolRun reg.innerTool (Tracer (const (pure ()))) ctx0{ctxResourceReporter = Just r{rrFailed = writeIORef failedRef True}} (Aeson.object [])
            readIORef rep >>= (@?= Map.fromList [("usd", 0.1)])
            readIORef failedRef >>= (@?= True)
        ]

-- | An MCP tool, registered from its tools/list entry, whose calls answer the given result.
mcpRegistration :: LBS8.ByteString -> Maybe LBS8.ByteString -> IO ToolRegistration.ToolRegistration
mcpRegistration toolJson resultJson = do
    tool <- either fail pure (Aeson.eitherDecode toolJson)
    result <- traverse (either fail pure . Aeson.eitherDecode) resultJson
    job <- Async.async (pure ())
    tools <- newTVarIO [McpTools.ToolDescription tool]
    done <- newMVar ()
    let box =
            McpTools.Toolbox
                { McpTools.name = "srv"
                , McpTools.job = job
                , McpTools.toolsList = tools
                , McpTools.callTool = \_ _ _ -> pure (Just . Right . McpClient.CallToolResultRsp <$> result >>= id)
                , McpTools.initialDiscoveryDone = done
                , McpTools.mcpActivation = Nothing
                , McpTools.stopToolbox = pure ()
                , McpTools.sessionResolver = Nothing
                }
    either fail pure (ToolRegistration.registerMcpToolInLLM box (McpTools.ToolDescription tool))

-------------------------------------------------------------------------------
-- End to end
-------------------------------------------------------------------------------

endToEndTest :: Assertion
endToEndTest = withSystemTempDirectory "tool-budget" $ \dir -> do
    fx <- newFixture
    let t = dir </> "t"
    writeTool t (reportingTool "")
    d <- loadTool defaultToolRuntimeConfig t
    node <- testNode "{\"budget\": {\"mode\": \"reserve\", \"report\": {\"turns\": \"tokens\"}, \"run\": {\"hold\": {\"tokens\": 1000}}}}"
    atomically $ writeTVar node.osNodeTools [ToolRegistration.registerBashToolInLLM Nothing d]
    host <- testHost [node] (const (firstThen [callNamed "call_1" "bash_r" "{}"]))
    setBudgetSetting (BudgetOn fx.fxEnv)
    flip finally (setBudgetSetting BudgetOff) $
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
            (final, _) <- expectRight =<< awaitRun runner meta.smSessionId 20
            final.smStatus @?= StatusIdle
            rs <- reserves fx
            map (.rrqAmounts) rs @?= [Map.fromList [("tokens", 1000)], Map.fromList [("usd", 0.5)]]
            cs <- commits fx
            assertBool (show cs) (Map.fromList [("usd", 0.25)] `elem` cs)
            holdsOf fx >>= (@?= 0)

-------------------------------------------------------------------------------
-- Live
-------------------------------------------------------------------------------

{- | On the dev tenant's bucket of delivery 1 (dimension @tokens@): a tool
call that reserves tokens, reports less, and leaves no hold. Skipped
without the tenant file or once the key expired; nothing it reads is
printed.
-}
liveToolTest :: Assertion
liveToolTest =
    liveTenant >>= \case
        Nothing -> putStrLn "  (skipped: no dev tenant)"
        Just lv -> do
            ledger <- newHttpLedger (HttpLedgerConfig (Text.dropWhileEnd (== '/') lv.lvUrl) lv.lvKey 10000 2)
            traces <- newIORef []
            env <- newBudgetEnv ledger baseCfg{bkBucket = Just lv.lvBucket, bkClass = Just "interactive"} False (Tracer (\x -> modifyIORef traces (x :)))
            budget <- either fail pure (parseBudget "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 100}}}")
            sid <- UUID.toText <$> UUID.nextRandom
            let ab = AgentBudget "live-agent" "model" budget lv.lvBucket (Just "interactive")
                next ctx _ = report (Map.fromList [("tokens", 7)]) ctx >> pure (ToolComplete (TextResponse "ok"))
            _ <- toolBudgetMiddleware env ab sid (budgeted "[{\"name\": \"tokens\", \"kind\": \"reserve\", \"amount\": 50, \"actual\": \"reported\"}]") next ctx0 (callNamed "call_1" "bash_t" "{}")
            held <- ledger.lgActiveHolds lv.lvBucket ("toolCall", sid <> ":call_1")
            fmap length held @?= Right 0
            ts <- readIORef traces
            [x.btCommitted | x@Trace.BudgetToolSettled{} <- ts] @?= [Map.fromList [("tokens", 7)]]

{- | On the dev tenant: a call run by an isolation worker (a local process)
reports 7 tokens in its result envelope; 7 are committed, not the 50
reserved, and no hold is left. Skipped like 'liveToolTest'.
-}
liveIsolatedTest :: Assertion
liveIsolatedTest =
    liveTenant >>= \case
        Nothing -> putStrLn "  (skipped: no dev tenant)"
        Just lv -> withSystemTempDirectory "tool-budget-isolated" $ \dir -> do
            ledger <- newHttpLedger (HttpLedgerConfig (Text.dropWhileEnd (== '/') lv.lvUrl) lv.lvKey 10000 2)
            traces <- newIORef []
            env <- newBudgetEnv ledger baseCfg{bkBucket = Just lv.lvBucket, bkClass = Just "interactive"} False (Tracer (\x -> modifyIORef traces (x :)))
            budget <- either fail pure (parseBudget "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 100}}}")
            sid <- UUID.toText <$> UUID.nextRandom
            let t = dir </> "t"
                worker = dir </> "worker"
            writeTool t (reportingTool "")
            writeTool worker (workerAnswering "\"status\":\"success\",\"result\":{\"type\":\"text\",\"content\":\"ok\"}" ",\"resources\":{\"tokens\":7}")
            d <- loadTool defaultToolRuntimeConfig t
            let ab = AgentBudget "live-agent" "model" budget lv.lvBucket (Just "interactive")
                isolation = ToolIsolation (LocalProcess worker) (localProcessRunner worker)
                reg = ToolRegistration.registerBashToolInLLM Nothing d
                next ctx call = ToolComplete <$> isolateToolCalls (Just isolation) (pure [reg]) (\_ _ -> pure (TextResponse "ran in-process")) ctx call
            _ <- toolBudgetMiddleware env ab sid (budgeted "[{\"name\": \"tokens\", \"kind\": \"reserve\", \"amount\": 50, \"actual\": \"reported\"}]") next ctx0 (callNamed "call_1" "bash_r" "{}")
            held <- ledger.lgActiveHolds lv.lvBucket ("toolCall", sid <> ":call_1")
            fmap length held @?= Right 0
            ts <- readIORef traces
            [x.btCommitted | x@Trace.BudgetToolSettled{} <- ts] @?= [Map.fromList [("tokens", 7)]]
