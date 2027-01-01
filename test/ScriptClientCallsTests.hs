{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A Lua script that calls the tools a client runs: the script waits, the
client answers each call through the route of a deferred one, and no call is
made twice or lost without a word ("System.Agents.Session.ClientCalls").
-}
module ScriptClientCallsTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Monad (forM_, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (silent)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import RunnerTests hiding (tests)
import System.Agents.AgentFactory (Completion)
import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Coordination (Coordination (..), noCoordination)
import System.Agents.Host.Runner
import System.Agents.Media.Types (MediaAttachment (..))
import System.Agents.Session.Async (ContinuationStore (..))
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.ClientCalls (scriptReport)
import System.Agents.SessionStore (SessionBackend (..), SessionMeta (..))
import System.Agents.ToolRegistration (ToolRegistration, registerDeclaredTool, registerLuaTool)
import qualified System.Agents.Tools.LuaToolbox as LuaTools

tests :: TestTree
tests =
    testGroup
        "A script calls the client's tools"
        [ testCase "each call waits for the client, and the script goes on with the answer" simpleTest
        , testCase "a session whose script waits stays in memory past the idle time" idleTest
        , testCase "a loop of 300 calls: every one asked once, in order, and the turn stays small" loopTest
        , testCase "an answer that is JSON is a table; an image is left out with a line" answerShapesTest
        , testCase "a call has one token: listed the same twice, and a second answer is refused" secondAnswerTest
        , testCase "a restart while the client has a call: same id and token; the answer leads to a report" restartWaitingTest
        , testCase "a restart between two calls: resume leads to a report, and the script is not run again" restartBetweenTest
        , testCase "rerunOnRestart does not run a script again that asked the client" restartRerunTest
        , testCase "a shutdown while a script waits ends at once and leaves the call for the next process" shutdownTest
        , testCase "the script's time limit stands still while the client has the call" clockStandsStillTest
        , testCase "the time limit still stops a script that keeps busy after an answer" clockStillStopsTest
        , testCase "MaxClientWaitSeconds: the script is stopped, the call closed, the model told" clientWaitTest
        , testCase "a paused session's answer waits for the resume, past MaxClientWaitSeconds" pauseTest
        , testCase "asyncCallTimeoutSeconds counts while the client has the call" asyncTimeoutTest
        , testCase "cancel while the script waits: stopped, call closed, session stored" cancelWaitingTest
        , testCase "cancel after a restart closes the call of a lost script" cancelLostTest
        , testCase "cancel while the script runs between two calls reports them" cancelRunningTest
        , testCase "maxConcurrency 1: a waiting script leaves its place to the others" concurrencyTest
        , testCase "two scripts and a deferred call of the model wait side by side" sideBySideTest
        , testCase "an answer reaches its script while another call still runs" answerWhileBusyTest
        , testCase "an interrupt does not detach a script that waits" interruptTest
        , testCase "several sessions at once keep their answers apart" severalSessionsTest
        , testCase "AllowedTools decides which of the client's tools a script may call" allowedToolsTest
        , testCase "givenAddresses holds for a script's calls to the client" givenAddressesTest
        , testCase "runLimits.toolCalls counts a script's calls to the client" runLimitsTest
        , testCase "a script of a background call is refused, and goes on" backgroundTest
        , testCase "with the sessions in Postgres the call is refused with the reason" postgresTest
        , testCase "a fork of a waiting session reports the script lost; the original goes on" forkTest
        , testCase "deleting a session with a waiting script stops it" deleteWaitingTest
        , testCase "a call of the model's own looks as before, and an old stored session loads" compatibleTest
        , testCase "a report stays under 8 KB" reportSizeTest
        ]

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

declared :: Text -> ToolRegistration
declared name =
    registerDeclaredTool "client" (Base.DeclaredToolSpec name "runs at the client" (Aeson.object ["type" Aeson..= ("object" :: Text)]))

data Box = Box
    { bAllowed :: [Text]
    , bSeconds :: Int
    , bClientWait :: Maybe Int
    }

box0 :: Box
box0 = Box ["file_card", "other_tool"] 20 Nothing

lua :: Box -> IO ToolRegistration
lua b = do
    box <-
        either fail pure
            =<< LuaTools.initializeToolbox
                silent
                Base.LuaToolboxDescription
                    { Base.luaToolboxName = "box"
                    , Base.luaToolboxDescription = "orchestration"
                    , Base.luaToolboxMaxMemoryMB = 64
                    , Base.luaToolboxMaxExecutionTimeSeconds = b.bSeconds
                    , Base.luaToolboxMaxClientWaitSeconds = b.bClientWait
                    , Base.luaToolboxAllowedTools = b.bAllowed
                    , Base.luaToolboxAllowedHosts = []
                    , Base.luaToolboxHttpMode = Nothing
                    , Base.luaToolboxDeniedHosts = Nothing
                    , Base.luaToolboxActivation = Nothing
                    , Base.luaToolboxFileSandbox = Nothing
                    }
    either fail pure (registerLuaTool box)

call :: Text -> Text -> Aeson.Value -> LlmToolCall
call callId name args =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= Text.pack (LBS8.unpack (Aeson.encode args))]
            ]

script :: Text -> Text -> LlmToolCall
script callId source = call callId "lua_box_execute" (Aeson.object ["script" Aeson..= source])

-- | A script that calls file_card n times and returns what it got.
loopOf :: Int -> Text
loopOf n =
    Text.unlines
        [ "local out = {}"
        , "for i = 1, " <> Text.pack (show n) <> " do"
        , "  local r = tools.call('file_card', {n = i})"
        , "  out[i] = r.status .. ':' .. tostring(r.output or r.error)"
        , "end"
        , "return table.concat(out, ' ')"
        ]

-- | An agent with this configuration, a Lua toolbox, two client tools and @io_slow@.
node' :: String -> Box -> [ToolRegistration] -> IO OSAgentNode
node' config b more = do
    node <- testNode config
    box <- lua b
    atomically $ writeTVar node.osNodeTools ([box, declared "file_card", declared "other_tool"] <> more)
    pure node

asynchronous :: String
asynchronous = "{\"executionMode\": \"asynchronous\"}"

-- | Calls once, then answers.
hostFor :: OSAgentNode -> [LlmToolCall] -> IO Host
hostFor node calls = do
    complete <- onceThen calls
    testHost [node] (const complete :: OSAgentNode -> Completion)

start :: SessionRunner -> IO SessionId
start runner = (.smSessionId) <$> (expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked))

pendingOf :: SessionRunner -> SessionId -> IO [DeferredCallView]
pendingOf runner sid = pendingDeferredCalls <$> currentSession runner sid

-- | The one pending call, once the session waits for it.
awaitPending :: SessionRunner -> SessionId -> IO DeferredCallView
awaitPending runner sid = do
    views <- awaitPendings 1 runner sid
    case views of
        [v] -> pure v
        _ -> assertFailure "expected one pending call"

awaitPendings :: Int -> SessionRunner -> SessionId -> IO [DeferredCallView]
awaitPendings n runner sid = do
    waitUntil $ (\(m, active) -> m.smStatus == StatusWaitingExternal && not active) <$> (expectRight =<< awaitRun runner sid 5)
    waitUntil $ (== n) . length <$> pendingOf runner sid
    pendingOf runner sid

answer :: SessionRunner -> DeferredCallView -> Text -> IO ()
answer runner v txt = void $ expectRight =<< post runner v txt

post :: SessionRunner -> DeferredCallView -> Text -> IO (Either RunnerError SessionMeta)
post runner v txt = case v.dcvToken of
    Just token -> completeCall runner token (TextResponse txt) True Map.empty
    Nothing -> assertFailure "a pending call without a token"

indexOf :: DeferredCallView -> Maybe Int
indexOf v = (.srIndex) <$> v.dcvScript

awaitStatus :: SessionRunner -> SessionId -> SessionStatus -> Assertion
awaitStatus runner sid status = waitUntilFor' 500 $ (\(m, active) -> m.smStatus == status && not active) <$> (expectRight =<< awaitRun runner sid 5)

waitUntilFor' :: Int -> IO Bool -> Assertion
waitUntilFor' 0 _ = assertFailure "condition not reached in time"
waitUntilFor' n check = check >>= \ok -> if ok then pure () else threadDelay 20_000 >> waitUntilFor' (n - 1) check

-- | Everything the model was told, as one text.
told :: SessionRunner -> SessionId -> IO Text
told runner sid = do
    sess <- currentSession runner sid
    pure $ Text.intercalate "\n" (sessionTexts sess <> [asText r | PartialUserTurn p _ <- sess.turns, tc <- p.pTrackedToolCalls, Just r <- [tc.tcResult]])
  where
    asText = \case
        TextResponse t -> t
        other -> Text.pack (show other)

has :: Text -> [Text] -> Assertion
has txt parts = forM_ parts $ \p -> assertBool (show p <> " in: " <> Text.unpack txt) (p `Text.isInfixOf` txt)

hasNot :: Text -> [Text] -> Assertion
hasNot txt parts = forM_ parts $ \p -> assertBool (show p <> " not in: " <> Text.unpack txt) (not (p `Text.isInfixOf` txt))

-------------------------------------------------------------------------------
-- The loop
-------------------------------------------------------------------------------

simpleTest :: Assertion
simpleTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        v1.dcvToolName @?= "file_card"
        v1.dcvDisposition @?= Defer (Reason Base.declaredToolDeferReason)
        indexOf v1 @?= Just 1
        fmap (.srTool) v1.dcvScript @?= Just "lua_box_execute"
        let LlmToolCall callJson = v1.dcvCall
            ToolCallId callId = v1.dcvToolCallId
        callJson @?= Aeson.object ["id" Aeson..= callId, "type" Aeson..= ("function" :: Text), "function" Aeson..= Aeson.object ["name" Aeson..= ("file_card" :: Text), "arguments" Aeson..= ("{\"n\":1}" :: Text)]]
        -- The model is not asked before the script is over.
        sess <- currentSession runner sid
        length [() | LlmTurn{} <- sess.turns] @?= 1
        answer runner v1 "one"
        v2 <- awaitPending runner sid
        indexOf v2 @?= Just 2
        fmap (.srToolCallId) v2.dcvScript @?= fmap (.srToolCallId) v1.dcvScript
        answer runner v2 "two"
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["ok:one ok:two"]
        hasNot txt ["The script had made"]

-- | An idle session leaves memory after a while, not one whose script waits.
idleTest :: Assertion
idleTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host{hostLiveSessionTtl = 0.1} $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        threadDelay 1_000_000
        answer runner v1 "one"
        awaitPending runner sid >>= \v2 -> answer runner v2 "two"
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["ok:one ok:two"]

loopTest :: Assertion
loopTest = do
    node <- node' asynchronous box0{bSeconds = 120} []
    host <- hostFor node [script "c1" (loopOf 300)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        seen <- newTVarIO []
        largest <- newTVarIO 0
        let go n = when (n <= (300 :: Int)) $ do
                v <- next (n - 1)
                atomically $ modifyTVar' seen (v.dcvToken :)
                indexOf v @?= Just n
                size <- LBS8.length . Aeson.encode <$> currentSession runner sid
                atomically $ modifyTVar' largest (max size)
                answer runner v (Text.pack (show n))
                go (n + 1)
            -- The call after the one answered last.
            next before = do
                views <- pendingOf runner sid
                case views of
                    [v] | indexOf v == Just (before + 1) -> pure v
                    _ -> threadDelay 500 >> next before
        finished <- timeout 60_000_000 (go 1)
        assertBool "the loop ended in a minute" (isJust finished)
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt [Text.unwords ["ok:" <> Text.pack (show n) | n <- [1 .. 300 :: Int]]]
        tokens <- readTVarIO seen
        length (Map.fromList [(t, ()) | t <- tokens]) @?= 300
        biggest <- readTVarIO largest
        assertBool ("the stored session stays small: " <> show biggest) (biggest < 40_000)
        known <- host.hostContinuations.csCountSession sid
        known @?= 300

answerShapesTest :: Assertion
answerShapesTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" "local a = tools.call('file_card', {})\nlocal b = tools.call('file_card', {})\nlocal c = tools.call('file_card', {})\nreturn a.output.id, b.output.id, c.output"]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        let reply r = do
                v <- awaitPending runner sid
                token <- maybe (assertFailure "no token") pure v.dcvToken
                _ <- expectRight =<< completeCall runner token r True Map.empty
                waitUntil $ all ((/= v.dcvToken) . (.dcvToken)) <$> pendingOf runner sid
        reply (TextResponse "{\"id\": \"text-7\"}")
        reply (JsonResponse (Aeson.object ["id" Aeson..= ("json-8" :: Text)]))
        reply (MediaResponse (MediaAttachment "image/png" "aGk=" Nothing))
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["text-7", "json-8", "[image/png left out"]

secondAnswerTest :: Assertion
secondAnswerTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        again <- awaitPending runner sid
        again @?= v1
        answer runner v1 "one"
        early <- post runner v1 "one again"
        refused v1 early
        v2 <- awaitPendingIndex runner sid 2
        late <- post runner v1 "one once more"
        refused v1 late
        answer runner v2 "two"
        awaitStatus runner sid StatusIdle
        final <- post runner v2 "two again"
        refused v2 final
        txt <- told runner sid
        has txt ["ok:one ok:two"]
        hasNot txt ["again", "once more"]

refused :: DeferredCallView -> Either RunnerError SessionMeta -> Assertion
refused v result = either Just (const Nothing) result @?= (TokenAlreadyCompleted <$> v.dcvToken)

awaitPendingIndex :: SessionRunner -> SessionId -> Int -> IO DeferredCallView
awaitPendingIndex runner sid n = do
    waitUntil $ any ((== Just n) . indexOf) <$> pendingOf runner sid
    v <- awaitPending runner sid
    indexOf v @?= Just n
    pure v

-------------------------------------------------------------------------------
-- Restarts
-------------------------------------------------------------------------------

restartWaitingTest :: Assertion
restartWaitingTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 3)]
    (sid, v2) <- withSessionRunner host $ \runner -> do
        sid <- start runner
        answerNext runner sid 1 "one"
        v2 <- awaitPendingIndex runner sid 2
        pure (sid, v2)
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        (meta, _) <- expectRight =<< awaitRun runner sid 1
        meta.smStatus @?= StatusWaitingExternal
        same <- pendingOf runner sid
        same @?= [v2]
        answer runner v2 "two, after the restart"
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["lost when the server restarted", "will not be run again", "had made 2 calls", "2 answered", "file_card 2", "two, after the restart", "Check what exists"]
        refused v2 =<< post runner v2 "once more"
        pendingOf runner sid >>= (@?= 0) . length

answerNext :: SessionRunner -> SessionId -> Int -> Text -> IO ()
answerNext runner sid n txt = awaitPendingIndex runner sid n >>= \v -> answer runner v txt

-- | The stored session as a process that died between two calls leaves it.
restartBetweenTest :: Assertion
restartBetweenTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 3)]
    (sid, sess) <- withSessionRunner host $ \runner -> do
        sid <- start runner
        v <- awaitPending runner sid
        sess <- currentSession runner sid
        woken <- maybe (assertFailure "no token") (\t -> pure (wake t sess)) v.dcvToken
        pure (sid, woken)
    Just (_, meta) <- host.hostBackend.sbLoadMeta sid
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore meta{smStatus = StatusRunning} sess
    withSessionRunner host $ \runner -> do
        recovered <- recoverOnStartup runner
        recovered @?= [sid]
        (ready, _) <- expectRight =<< awaitRun runner sid 1
        ready.smStatus @?= StatusReady
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["lost when the server restarted", "had made 1 call ", "1 answered"]
  where
    wake token sess = sess{turns = map turn sess.turns}
      where
        turn (PartialUserTurn p u) = PartialUserTurn p{pTrackedToolCalls = map tracked p.pTrackedToolCalls} u
        turn t = t
        tracked tc = tc{tcScriptCalls = (\s -> s{scsCalls = [if sc.scToken == token then sc{scState = ScriptAnswered} else sc | sc <- s.scsCalls]}) <$> tc.tcScriptCalls}

restartRerunTest :: Assertion
restartRerunTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": [], \"wrappers\": [{\"match\": {\"tool\": \"lua_*\"}, \"decorators\": [{\"tag\": \"rerunOnRestart\"}]}]}}" box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    (sid, v1) <- withSessionRunner host $ \runner -> do
        sid <- start runner
        (,) sid <$> awaitPending runner sid
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        answer runner v1 "late"
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["will not be run again", "had made 1 call "]

shutdownTest :: Assertion
shutdownTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2), script "c2" (loopOf 2)]
    began <- newTVarIO Nothing
    (sid, views) <- withSessionRunner host $ \runner -> do
        sid <- start runner
        views <- awaitPendings 2 runner sid
        now <- getCurrentTime
        atomically $ writeTVar began (Just now)
        pure (sid, views)
    ended <- getCurrentTime
    Just from <- readTVarIO began
    assertBool ("the shutdown took " <> show (diffUTCTime ended from)) (diffUTCTime ended from < 5)
    withSessionRunner host $ \runner -> do
        pendingOf runner sid >>= (@?= views)
        -- Both scripts are lost, and both calls can still be answered.
        answer runner (head views) "x"
        rest <- awaitPending runner sid
        [rest] @?= drop 1 views
        answer runner rest "y"
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        length (Text.breakOnAll "will not be run again" txt) @?= 2

-------------------------------------------------------------------------------
-- Time
-------------------------------------------------------------------------------

clockStandsStillTest :: Assertion
clockStandsStillTest = do
    node <- node' asynchronous box0{bSeconds = 1} []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        threadDelay 1_500_000
        answer runner v1 "one"
        v2 <- awaitPendingIndex runner sid 2
        threadDelay 1_500_000
        answer runner v2 "two"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:one ok:two"])

clockStillStopsTest :: Assertion
clockStillStopsTest = do
    node <- node' asynchronous box0{bSeconds = 1} []
    host <- hostFor node [script "c1" "tools.call('file_card', {n = 1})\nwhile true do end"]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        threadDelay 1_200_000
        answer runner v1 "one"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["exceeded the time limit of 1 s", "had made 1 call ", "1 answered"])

clientWaitTest :: Assertion
clientWaitTest = do
    node <- node' asynchronous box0{bClientWait = Just 1} []
    host <- hostFor node [script "c1" (loopOf 3)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        answerNext runner sid 1 "one"
        v2 <- awaitPendingIndex runner sid 2
        -- Nobody answers: the session goes on by itself.
        awaitStatus runner sid StatusIdle
        txt <- told runner sid
        has txt ["did not answer its call to file_card in time", "may have been done", "had made 2 calls", "1 answered", "1 whose outcome is unknown"]
        refused v2 =<< post runner v2 "too late"

pauseTest :: Assertion
pauseTest = do
    node <- node' asynchronous box0{bClientWait = Just 2} []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        _ <- expectRight =<< pauseSession runner sid
        answer runner v1 "one"
        awaitStatus runner sid StatusPaused
        pendingOf runner sid >>= (@?= 0) . length
        threadDelay 3_000_000
        (meta, _) <- expectRight =<< awaitRun runner sid 1
        meta.smStatus @?= StatusPaused
        refused v1 =<< post runner v1 "one again"
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        answerNext runner sid 2 "two"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:one ok:two"])

asyncTimeoutTest :: Assertion
asyncTimeoutTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"asyncCallTimeoutSeconds\": 1}" box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["timed out after 1s", "had made 1 call ", "1 whose outcome is unknown"])
        refused v1 =<< post runner v1 "too late"

-------------------------------------------------------------------------------
-- Cancel
-------------------------------------------------------------------------------

cancelWaitingTest :: Assertion
cancelWaitingTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        cancelled <- expectRight =<< cancelRun runner sid
        cancelled.smStatus @?= StatusReady
        pendingOf runner sid >>= (@?= 0) . length
        refused v1 =<< post runner v1 "too late"
        again <- cancelRun runner sid
        either Just (const Nothing) again @?= Just (NoActiveRun sid)
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["cancelled", "had made 1 call ", "1 whose outcome is unknown"])

cancelLostTest :: Assertion
cancelLostTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    sid <- withSessionRunner host $ \runner -> do
        sid <- start runner
        sid <$ awaitPending runner sid
    withSessionRunner host $ \runner -> do
        cancelled <- expectRight =<< cancelRun runner sid
        cancelled.smStatus @?= StatusReady
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["the script was cancelled", "1 whose outcome is unknown"])

cancelRunningTest :: Assertion
cancelRunningTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" "tools.call('file_card', {n = 1})\nwhile true do end"]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        answerNext runner sid 1 "one"
        waitUntil $ null <$> pendingOf runner sid
        threadDelay 200_000
        -- The turn with only a running script is not shown to the model.
        sess <- currentSession runner sid
        length [() | LlmTurn{} <- sess.turns] @?= 1
        cancelled <- expectRight =<< cancelRun runner sid
        cancelled.smStatus @?= StatusReady
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["cancelled", "had made 1 call ", "1 answered"])

-------------------------------------------------------------------------------
-- Several calls
-------------------------------------------------------------------------------

concurrencyTest :: Assertion
concurrencyTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"maxConcurrency\": 1}" box0 []
    host <- hostFor node [script "c1" (loopOf 2), script "c2" (loopOf 2), script "c3" "return 'quick'"]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        -- All three got to run, though one may at a time.
        answerAll runner sid 4
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:x ok:x", "quick"])

-- | Answer whatever is asked until n calls were answered.
answerAll :: SessionRunner -> SessionId -> Int -> IO ()
answerAll _ _ 0 = pure ()
answerAll runner sid n = do
    waitUntil $ not . null <$> pendingOf runner sid
    views <- pendingOf runner sid
    done <- mapM (\v -> either (const 0) (const 1) <$> post runner v "x") (take 1 views)
    answerAll runner sid (n - sum done)

sideBySideTest :: Assertion
sideBySideTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 1), call "c2" "other_tool" (Aeson.object []), script "c3" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        views <- awaitPendings 3 runner sid
        let own = [v | v <- views, isNothing v.dcvScript]
            scripted = [v | v <- views, isJust v.dcvScript]
        map (.dcvToolName) own @?= ["other_tool"]
        length scripted @?= 2
        mapM_ (\v -> answer runner v "a") scripted
        -- The model's own call still holds the turn.
        rest <- awaitPendings 2 runner sid
        sess <- currentSession runner sid
        length [() | LlmTurn{} <- sess.turns] @?= 1
        mapM_ (\v -> answer runner v "b") rest
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:a ok:b"])

answerWhileBusyTest :: Assertion
answerWhileBusyTest = do
    gate <- newEmptyMVar
    node <- node' asynchronous box0{bAllowed = ["file_card", "io_slow"]} [gatedTool gate]
    host <- hostFor node [script "c1" (loopOf 2), script "c2" "tools.call('file_card', {n = 0})\nreturn tools.call('io_slow', {}).output"]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        [a, b] <- awaitPendings 2 runner sid
        -- The second script goes on to a slow tool; the first one is answered meanwhile.
        answer runner b "b"
        waitUntil $ (== 1) . length <$> pendingOf runner sid
        answer runner a "a1"
        waitUntil $ null <$> pendingOf runner sid
        putMVar gate ()
        answerNext runner sid 2 "a2"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:a1 ok:a2", "slow result"])

interruptTest :: Assertion
interruptTest = do
    gate <- newEmptyMVar
    node <- node' asynchronous box0 [gatedTool gate]
    host <- hostFor node [script "c1" (loopOf 2), slowCall]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        -- The script asks at once; the slow call keeps the step waiting.
        threadDelay 500_000
        _ <- expectRight =<< postMessage runner sid (NewMessage "hurry up" [] True) (Just UntilBlocked) Map.empty
        v1 <- awaitPending runner sid
        answer runner v1 "one"
        answerNext runner sid 2 "two"
        putMVar gate ()
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:one ok:two", "hurry up", "slow result"])

severalSessionsTest :: Assertion
severalSessionsTest = do
    node <- node' asynchronous box0 []
    host <- testHost [node] (\_ c -> firstThen [script "c1" (loopOf 5)] c)
    withSessionRunner host $ \runner ->
        forConcurrently_ [1 .. 8 :: Int] $ \k -> do
            sid <- start runner
            forM_ [1 .. 5 :: Int] $ \n -> answerNext runner sid n (Text.pack (show k <> "-" <> show n))
            awaitStatus runner sid StatusIdle
            told runner sid >>= (`has` [Text.unwords ["ok:" <> Text.pack (show k <> "-" <> show n) | n <- [1 .. 5 :: Int]]])

-------------------------------------------------------------------------------
-- What is allowed
-------------------------------------------------------------------------------

allowedToolsTest :: Assertion
allowedToolsTest =
    forM_ [[], ["other_tool"]] $ \allowed -> do
        node <- node' asynchronous box0{bAllowed = allowed} []
        host <- hostFor node [script "c1" "local r = tools.call('file_card', {})\nreturn r.status"]
        withSessionRunner host $ \runner -> do
            sid <- start runner
            awaitStatus runner sid StatusIdle
            told runner sid >>= (`has` ["not-allowed"])

givenAddressesTest :: Assertion
givenAddressesTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": [], \"wrappers\": [{\"match\": {\"tool\": \"file_card\"}, \"decorators\": [{\"tag\": \"givenAddresses\", \"argument\": \"url\"}]}]}}" box0 []
    host <- hostFor node [script "c1" "local bad = tools.call('file_card', {url = 'https://made.up/x'})\nlocal good = tools.call('file_card', {url = 'https://given.example/a'})\nreturn bad.status .. ' ' .. bad.error, good.output"]
    withSessionRunner host $ \runner -> do
        sid <- (.smSessionId) <$> (expectRight =<< createSession runner "test-agent" (message "open https://given.example/a") (Just UntilBlocked))
        v <- awaitPending runner sid
        assertBool (show v.dcvCall) ("given.example" `Text.isInfixOf` Text.pack (show v.dcvCall))
        answer runner v "the page"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["error refused", "the page"])

runLimitsTest :: Assertion
runLimitsTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"runLimits\": {\"toolCalls\": {\"file_card\": 3}}}" box0 []
    -- One call of the model's own, then four of the script.
    host <- hostFor node [call "c0" "file_card" (Aeson.object []), script "c1" (loopOf 4)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        views <- awaitPendings 2 runner sid
        mapM_ (\v -> answer runner v "x") views
        answerNext runner sid 2 "x"
        waitUntil $ not . snd <$> (expectRight =<< awaitRun runner sid 5)
        waitUntil $ null <$> pendingOf runner sid
        txt <- told runner sid
        has txt ["ok:x ok:x error:[run limit] Not run"]

backgroundTest :: Assertion
backgroundTest = do
    node <- node' "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runAsync\"}, \"rules\": []}}" box0 []
    host <- hostFor node [script "c1" (loopOf 1)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["error:", "runs in the background"])

postgresTest :: Assertion
postgresTest = do
    node <- node' asynchronous box0 []
    host0 <- hostFor node [script "c1" (loopOf 1)]
    let host = host0{hostCoordination = noCoordination{coEnabled = True}}
    withSessionRunner host $ \runner -> do
        sid <- start runner
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["error:", "keeps its sessions in Postgres"])

-------------------------------------------------------------------------------
-- Forks, deletes, compatibility
-------------------------------------------------------------------------------

forkTest :: Assertion
forkTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        fork <- expectRight =<< forkSession runner Nothing sid Nothing Nothing
        fork.smStatus @?= StatusReady
        pendingOf runner fork.smSessionId >>= (@?= 0) . length
        _ <- expectRight =<< resume runner fork.smSessionId UntilBlocked Map.empty
        awaitStatus runner fork.smSessionId StatusIdle
        told runner fork.smSessionId >>= (`has` ["goes on in the session this one was forked from", "1 whose outcome is unknown"])
        answer runner v1 "one"
        answerNext runner sid 2 "two"
        awaitStatus runner sid StatusIdle
        told runner sid >>= (`has` ["ok:one ok:two"])

deleteWaitingTest :: Assertion
deleteWaitingTest = do
    node <- node' asynchronous box0 []
    host <- hostFor node [script "c1" (loopOf 2)]
    withSessionRunner host $ \runner -> do
        sid <- start runner
        v1 <- awaitPending runner sid
        _ <- expectRight =<< deleteSession runner sid DeleteForReal
        result <- post runner v1 "x"
        either (const True) (const False) result @? "no such call any more"

compatibleTest :: Assertion
compatibleTest = do
    callId <- ToolCallId <$> nextRandom
    token <- ContinuationToken <$> nextRandom
    let own = DeferredCallView callId (Just token) "file_card" (Defer (Reason "declared")) (call "c1" "file_card" (Aeson.object [])) Nothing
        keys v = case Aeson.toJSON v of
            Aeson.Object o -> KeyMap.keys o
            _ -> []
    keys own @?= ["call", "continuation_token", "disposition", "tool", "tool_call_id"]
    let tracked = TrackedToolCall callId (call "c1" "file_card" (Aeson.object [])) Running Nothing Nothing (AppliedPolicy RunSync Nothing) Nothing False Nothing Nothing Nothing Nothing
    assertBool "a call without a script's calls is stored as before" ("scriptCalls" `notElem` keys tracked)
    Aeson.fromJSON (Aeson.toJSON tracked) @?= Aeson.Success tracked
    now <- getCurrentTime
    let withScript = tracked{tcScriptCalls = Just (ScriptCalls (Map.fromList [("file_card", 3)]) [scriptCall callId token now 4 ScriptPending])}
    Aeson.fromJSON (Aeson.toJSON withScript) @?= Aeson.Success withScript

reportSizeTest :: Assertion
reportSizeTest = do
    callId <- ToolCallId <$> nextRandom
    token <- ContinuationToken <$> nextRandom
    now <- getCurrentTime
    let long = Text.replicate 3000 "x"
        calls = [(scriptCall callId token now n ScriptAnswered){scCall = call "c" "file_card" (Aeson.String long)} | n <- [281 .. 300]]
        last' = (scriptCall callId token now 301 ScriptAnswered){scResult = Just (TextResponse long)}
        report = scriptReport (ScriptCalls (Map.fromList [("tool_" <> Text.pack (show n), 7) | n <- [1 .. 40 :: Int]]) (calls <> [last']))
    has report ["301 calls", "301 answered"]
    assertBool ("bytes: " <> show (LBS8.length (Aeson.encode report))) (LBS8.length (Aeson.encode report) < 8192)
    length (mapMaybe (Text.stripPrefix "- ") (Text.lines report)) @?= 20
    assertBool "utf-8" (Text.decodeUtf8 (Text.encodeUtf8 report) == report)

scriptCall :: ToolCallId -> ContinuationToken -> UTCTime -> Int -> ScriptCallState -> ScriptCall
scriptCall callId token now n state =
    ScriptCall callId token (call "c1" "file_card" (Aeson.object [])) (Defer (Reason "declared")) n state now Nothing
