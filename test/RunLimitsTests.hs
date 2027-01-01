{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | An agent's @runLimits@ ("System.Agents.Budget.RunLimits"): the block in
the agent file, the counting around a completion and a tool call, and what a
session's run does past a limit, on the runner.
-}
module RunLimitsTests (tests) where

import Control.Exception (finally, try)
import Control.Concurrent.STM (atomically, writeTVar)
import Control.Monad (replicateM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import BudgetTests (Fixture (..), baseCfg, fixture, holdsOf)
import RunnerTests (expectRight, message, testHost)
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.Budget.Memory (MemCall (..), calls)
import System.Agents.Budget.Run (BudgetRefused (..), BudgetSetting (..), Refusal (..), flushReporter, refusalMessage, setBudgetSetting)
import System.Agents.Budget.RunLimits
import System.Agents.Budget.Types (RefusalAction (..), RunLimits (..))
import qualified System.Agents.Base as Base
import System.Agents.FailureCause (FailureCode (..), failureCause)
import System.Agents.Host.Runner (SessionRunner, awaitRun, completeCall, createSession, getSession, pauseSession, postMessage, resume, withSessionRunner)
import System.Agents.LLMs.OpenAI (ApiBaseUrl (..), TokenUsage (..))
import System.Agents.Protocol (RunMode (..))
import System.Agents.Session.Base (LlmCompletion (..))
import System.Agents.Session.OpenAI (withMaxOutputTokens)
import System.Agents.Session.Types
import System.Agents.SessionStore (SessionMeta (..))
import System.Agents.Tools.Context (ToolCall (..), ToolResult (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import qualified System.Agents.Base as Declared (DeclaredToolSpec (..))

tests :: TestTree
tests = testGroup "Run limits (runLimits)" [configTests, countingTests, runnerTests]

-------------------------------------------------------------------------------
-- The agent file
-------------------------------------------------------------------------------

parseAgent :: String -> String -> Either String Base.Agent
parseAgent flavor extra =
    Aeson.eitherDecode . LBS8.pack $
        "{\"slug\":\"a\",\"apiKeyId\":\"\",\"flavor\":\"" <> flavor <> "\",\"modelUrl\":\"http://m\",\"modelName\":\"m\",\"announce\":\"a\",\"systemPrompt\":[]" <> extra <> "}"

limitsOf :: String -> Either String (Maybe RunLimits)
limitsOf block = Base.runLimits <$> parseAgent "OpenAIv1" (",\"runLimits\":" <> block)

configTests :: TestTree
configTests =
    testGroup
        "agent file"
        [ testCase "an agent without the block has no limits, and writes none" $ do
            agent <- either assertFailure pure (parseAgent "OpenAIv1" "")
            Base.runLimits agent @?= Nothing
            assertBool "not in the JSON" (not ("runLimits" `isInfixOf` LBS8.unpack (Aeson.encode agent)))
        , testCase "every field, and back" $ do
            let full = RunLimits (Just 30) (Just 1000000) (Map.fromList [("bash_read_page", 25)]) (Just 4000) ActDegrade
            limitsOf "{\"completions\":30,\"tokens\":1000000,\"toolCalls\":{\"bash_read_page\":25},\"maxOutputTokens\":4000,\"onLimit\":\"degrade\"}" @?= Right (Just full)
            Aeson.decode (Aeson.encode full) @?= Just full
        , testCase "onLimit is stop when not given" $
            limitsOf "{\"completions\":1}" @?= Right (Just (RunLimits (Just 1) Nothing Map.empty Nothing ActStop))
        , testCase "mistakes are load errors" $ do
            refuses "completion" "{\"completion\":30}"
            refuses "runLimits.completions" "{\"completions\":0}"
            refuses "runLimits.tokens" "{\"tokens\":-1}"
            refuses "runLimits.maxOutputTokens" "{\"maxOutputTokens\":0}"
            refuses "runLimits.toolCalls" "{\"toolCalls\":{\"x\":-1}}"
            refuses "runLimits.onLimit" "{\"onLimit\":\"ask\"}"
        , testCase "maxOutputTokens has to leave room for the claude flavor's thinking" $ do
            let parse n = either (const False) (const True) (parseAgent "claude-v1" (",\"runLimits\":{\"maxOutputTokens\":" <> n <> "}"))
            map parse ["4000", "10000", "10001"] @?= [False, False, True]
        , testCase "maxOutputTokens in the request: the field the endpoint takes" $ do
            let request url = withMaxOutputTokens (ApiBaseUrl url) 7 (Aeson.object ["model" Aeson..= ("m" :: Text)])
            request "http://127.0.0.1:11434/v1" @?= Aeson.object ["model" Aeson..= ("m" :: Text), "max_tokens" Aeson..= (7 :: Int)]
            request "https://api.openai.com/v1" @?= Aeson.object ["model" Aeson..= ("m" :: Text), "max_completion_tokens" Aeson..= (7 :: Int)]
        ]
  where
    refuses needle block = case limitsOf block of
        Left err -> assertBool err (needle `isInfixOf` err)
        Right _ -> assertFailure ("accepted: " <> block)

-------------------------------------------------------------------------------
-- Counting
-------------------------------------------------------------------------------

noLimits :: RunLimits
noLimits = RunLimits Nothing Nothing Map.empty Nothing ActStop

newAgent :: Maybe RunLimits -> IO LimitedAgent
newAgent limits = do
    key <- UUID.toText <$> UUID.nextRandom
    pure (LimitedAgent key "a" limits)

call :: Text -> Text -> LlmToolCall
call callId name =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= callId
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= ("{}" :: Text)]
            ]

aTool :: SystemTool
aTool = SystemTool (V0 (Aeson.object ["name" Aeson..= ("t" :: Text)]))

asked :: [Turn] -> LlmCompletion
asked history = LlmCompletion (SystemPrompt "p") [aTool] Nothing [] history [] (Just (SessionId UUID.nil)) False

usage :: Int -> TokenUsage
usage n = TokenUsage{tokenPromptTokens = n, tokenCompletionTokens = 0, tokenTotalTokens = n, tokenCachedTokens = Nothing, tokenThinkingTokens = Nothing, tokenRawUsage = mempty}

answer :: Maybe Int -> LlmResponse
answer used = LlmResponse (Just "answer") Nothing Aeson.Null (usage <$> used)

-- | One completion of the run, by a model that always wants a tool: what it was asked, or why not.
ask :: LimitedAgent -> LlmCompletion -> IO (Either Refusal ([SystemTool], [LlmToolCall]))
ask agent completion = do
    seen <- newIORef []
    let model c = writeIORef seen c.completeTools >> pure (answer (Just 10), [call "c" "t"])
    out <- try (limitComplete agent model completion)
    case out of
        Left (BudgetRefused r) -> pure (Left r)
        Right (_, calls) -> (\tools -> Right (tools, calls)) <$> readIORef seen

goes :: LimitedAgent -> LlmCompletion -> Assertion
goes agent completion = ask agent completion >>= (@?= Right ([aTool], [call "c" "t"]))

stops :: Text -> LimitedAgent -> LlmCompletion -> Assertion
stops why agent completion =
    ask agent completion >>= \out -> case out of
        Left r -> do
            r.rfAction @?= ActStop
            refusalMessage r @?= "budget_run_limit: the run reached a limit of its agent file (" <> why <> ")"
        Right _ -> assertFailure "the completion was asked for"

-- | A turn of the model that called tools, and the turn with their results.
round_ :: Int -> [Text] -> [Turn]
round_ used names =
    [ UserTurn (UserTurnContent (SystemPrompt "p") [] Nothing [(c, TextResponse "r") | c <- calls] []) Nothing
    , LlmTurn (LlmTurnContent (answer (Just used)) calls) Nothing
    ]
  where
    calls = map (call "c") names

finalAnswer :: Turn
finalAnswer = LlmTurn (LlmTurnContent (answer (Just 1000)) []) Nothing

countingTests :: TestTree
countingTests =
    testGroup
        "counting"
        [ testCase "without limits, nothing is counted or changed" $ do
            agent <- newAgent Nothing
            replicateM_ 5 $ goes agent (asked [])
            refuseCall agent [] (call "c" "t") >>= (@?= Nothing)
            runRefusal agent.laSession >>= (@?= Nothing)
        , testCase "completions, stop" $ do
            agent <- newAgent (Just noLimits{rlCompletions = Just 2})
            replicateM_ 2 $ goes agent (asked [])
            replicateM_ 2 $ stops "runLimits.completions: 2" agent (asked [])
        , testCase "degrade: one last completion, without tools, then no more" $ do
            agent <- newAgent (Just noLimits{rlCompletions = Just 1, rlOnLimit = ActDegrade})
            goes agent (asked [])
            ask agent (asked []) >>= (@?= Right ([], []))
            stops "runLimits.completions: 1" agent (asked [])
            ended <- endRun agent.laSession
            fmap (.rfAction) ended @?= Just ActDegrade
        , testCase "tokens: the provider's total, checked before each completion" $ do
            agent <- newAgent (Just noLimits{rlTokens = Just 15})
            replicateM_ 2 $ goes agent (asked [])
            stops "runLimits.tokens: 15, used 20" agent (asked [])
        , testCase "tokens: estimated when the provider reports none" $ do
            agent <- newAgent (Just noLimits{rlTokens = Just 1})
            _ <- limitComplete agent (\_ -> pure (answer Nothing, [])) (asked (round_ 0 ["t"]))
            out <- ask agent (asked [])
            assertBool "refused" (either (const True) (const False) out)
        , testCase "tool calls: those over the limit are refused, and end the run" $ do
            agent <- newAgent (Just noLimits{rlToolCalls = Map.fromList [("t", 2)]})
            let refused = maybe False ("Not run" `Text.isInfixOf`) <$> refuseCall agent [] (call "c" "t")
            sequence [refused, refused] >>= (@?= [False, False])
            refuseCall agent [] (call "c" "other") >>= (@?= Nothing)
            goes agent (asked [])
            refused >>= (@?= True)
            stops "runLimits.toolCalls.t: 2" agent (asked [])
        , testCase "a tool's own calls (tools.call) count too" $ do
            agent <- newAgent (Just noLimits{rlToolCalls = Map.fromList [("t", 1)]})
            ran <- newIORef (0 :: Int)
            let portal = limitPortal agent (\_ _ -> modifyIORef ran (+ 1) >> pure (ToolResult Aeson.Null 0 "ok"))
            traces <- mapM (const ((.resultTraceId) <$> portal Nothing (ToolCall "t" Aeson.Null))) [1, 2 :: Int]
            traces @?= ["ok", "run-limit-refused"]
            readIORef ran >>= (@?= 1)
        , testCase "a run found in the middle is counted from the session's turns" $ do
            let history = concat (replicate 2 (round_ 10 ["t"])) <> [finalAnswer] <> round_ 500 ["t", "t"]
                fresh limits = newAgent (Just limits)
            byCompletions <- fresh noLimits{rlCompletions = Just 3}
            goes byCompletions (asked history)
            stops "runLimits.completions: 3" byCompletions (asked history)
            byTokens <- fresh noLimits{rlTokens = Just 21}
            goes byTokens (asked history)
            stops "runLimits.tokens: 21, used 30" byTokens (asked history)
            byCalls <- fresh noLimits{rlToolCalls = Map.fromList [("t", 2)]}
            refuseCall byCalls history (call "c" "t") >>= assertBool "the third" . (/= Nothing)
        , testCase "a run that begins does not count the session's earlier turns" $ do
            agent <- newAgent (Just noLimits{rlCompletions = Just 1})
            beginRun agent.laSession
            goes agent (asked (concat (replicate 5 (round_ 10 ["t"]))))
            stops "runLimits.completions: 1" agent (asked [])
        , testCase "after a tail call, the first agent's limits hold and the second's start at zero" $ do
            first <- newAgent (Just noLimits{rlCompletions = Just 3})
            goes first (asked [])
            let unlimited = first{laSlug = "b", laLimits = Nothing}
                second = first{laSlug = "c", laLimits = Just noLimits{rlCompletions = Just 2}}
            goes unlimited (asked [])
            goes second (asked [])
            stops "runLimits.completions: 3" unlimited (asked [])
        , testCase "a compaction's summary counts, and is never the last completion" $ do
            agent <- newAgent (Just noLimits{rlCompletions = Just 2, rlOnLimit = ActDegrade})
            let summary = (asked []){completeSessionId = Nothing}
            goes agent (asked [])
            goes agent summary
            stops "runLimits.completions: 2" agent summary
            ask agent (asked []) >>= (@?= Right ([], []))
        ]

-------------------------------------------------------------------------------
-- The runner
-------------------------------------------------------------------------------

{- | A model that calls @wanted@ until it is given no tools; how often it was
asked, and how often without tools.
-}
insisting :: OSAgentNode -> [Text] -> IO (IORef [Bool], LlmCompletion -> IO (LlmResponse, [LlmToolCall]))
insisting node wanted = do
    seen <- newIORef []
    atomically $ writeTVar node.osNodeTools [ToolRegistration.registerDeclaredTool "client" (Declared.DeclaredToolSpec "fetch" "fetches" (Aeson.object []))]
    let model c = do
            n <- atomicModifyIORef' seen (\s -> (null c.completeTools : s, length s))
            pure $
                if null c.completeTools
                    then (answer (Just 10), [])
                    else (answer (Just 10), [call ("call_" <> Text.pack (show n) <> "_" <> Text.pack (show i)) name | (i, name) <- zip [0 :: Int ..] wanted])
    pure (seen, model)

-- | Wait for the run to stop: the session's status, its detail, its deferred calls.
settled :: SessionRunner -> SessionId -> IO (SessionStatus, Maybe Text, [DeferredCallView])
settled runner sid = do
    (meta, _) <- expectRight =<< awaitRun runner sid 10
    mSess <- getSession runner sid
    pure (meta.smStatus, meta.smStatusDetail, maybe [] (pendingDeferredCalls . fst) mSess)

-- | Answer every deferred call; the last one starts the run again.
answerAll :: SessionRunner -> [DeferredCallView] -> IO ()
answerAll runner views = mapM_ (\v -> maybe (assertFailure "no token") (\t -> expectRight =<< completeCall runner t (TextResponse "page") True Map.empty) v.dcvToken) views

runnerTests :: TestTree
runnerTests =
    testGroup
        "runner"
        [ testCase "stop: the session pauses with the reason; a wait for a deferred call is not a new run, a resume is" $ do
            node <- testNode "{\"runLimits\": {\"completions\": 2}}"
            (seen, model) <- insisting node ["fetch"]
            host <- testHost [node] (const model)
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
                let sid = meta.smSessionId
                    toTheLimit = do
                        (s1, _, c1) <- settled runner sid
                        (s1, length c1) @?= (StatusWaitingExternal, 1)
                        answerAll runner c1
                        (s2, _, c2) <- settled runner sid
                        s2 @?= StatusWaitingExternal
                        answerAll runner c2
                        (s3, detail, _) <- settled runner sid
                        (s3, detail) @?= (StatusPaused, Just "budget_run_limit: the run reached a limit of its agent file (runLimits.completions: 2)")
                toTheLimit
                fmap ((.smCause) . snd) <$> getSession runner sid >>= (@?= Just (Just (failureCause BudgetRefusedCause)))
                length <$> readIORef seen >>= (@?= 2)
                _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
                toTheLimit
                length <$> readIORef seen >>= (@?= 4)
        , testCase "a run that was paused goes on with its count" $ do
            node <- testNode "{\"runLimits\": {\"completions\": 1}}"
            (seen, model) <- insisting node ["fetch"]
            host <- testHost [node] (const model)
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
                let sid = meta.smSessionId
                (_, _, calls) <- settled runner sid
                _ <- expectRight =<< pauseSession runner sid
                answerAll runner calls
                _ <- settled runner sid
                _ <- resume runner sid UntilBlocked Map.empty
                (status, detail, _) <- settled runner sid
                status @?= StatusPaused
                assertBool (show detail) (maybe False ("budget_run_limit" `Text.isPrefixOf`) detail)
                length <$> readIORef seen >>= (@?= 1)
        , testCase "degrade: a call over the limit does not reach the client, and the run ends with an answer" $ do
            node <- testNode "{\"runLimits\": {\"toolCalls\": {\"fetch\": 2}, \"onLimit\": \"degrade\"}}"
            (seen, model) <- insisting node ["fetch", "fetch", "fetch"]
            host <- testHost [node] (const model)
            withSessionRunner host $ \runner -> do
                meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
                let sid = meta.smSessionId
                (s1, _, calls) <- settled runner sid
                (s1, length calls) @?= (StatusWaitingExternal, 2)
                answerAll runner calls
                (s2, detail, _) <- settled runner sid
                (s2, detail) @?= (StatusPaused, Just "budget_run_limit: the run reached a limit of its agent file (runLimits.toolCalls.fetch: 2)")
                readIORef seen >>= (@?= [True, False])
                Just (sess, _) <- getSession runner sid
                case sess.turns of
                    (LlmTurn a _ : UserTurn u _ : _) -> do
                        a.llmResponse.responseText @?= Just "answer"
                        [("Not run" `Text.isInfixOf` t) | (_, TextResponse t) <- u.userToolResponses] @?= [False, False, True]
                    _ -> assertFailure "expected an answer after the tool results"
        , testCase "next to a budget: both count, and the budget's hold is settled" $ do
            fx <- fixture 10000 baseCfg False
            node <- testNode "{\"runLimits\": {\"completions\": 1, \"onLimit\": \"degrade\"}, \"budget\": {\"mode\": \"reserve\", \"report\": {\"turns\": \"tokens\"}, \"run\": {\"hold\": {\"tokens\": 1000}}}}"
            (seen, model) <- insisting node ["fetch"]
            host <- testHost [node] (const model)
            setBudgetSetting (BudgetOn fx.fxEnv)
            flip finally (setBudgetSetting BudgetOff) $
                withSessionRunner host $ \runner -> do
                    meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
                    (_, _, calls1) <- settled runner meta.smSessionId
                    answerAll runner calls1
                    (status, detail, _) <- settled runner meta.smSessionId
                    status @?= StatusPaused
                    assertBool (show detail) (maybe False ("budget_run_limit" `Text.isPrefixOf`) detail)
                    readIORef seen >>= (@?= [True, False])
                    flushReporter fx.fxEnv 5
                    holdsOf fx >>= (@?= 0)
                    made <- calls fx.fxMem
                    sum [sum (Map.elems a) | CallCommit _ _ a _ <- made] @?= 2
        , testCase "every message has a run of its own; an agent without limits is as before" $ do
            limited <- testNode "{\"runLimits\": {\"completions\": 1}}"
            plain <- testNode "{}"
            let reply _ = pure (answer (Just 10), [])
                ask3 node = do
                    host <- testHost [node] (const reply)
                    withSessionRunner host $ \runner -> do
                        meta <- expectRight =<< createSession runner "test-agent" (message "1") (Just UntilBlocked)
                        first <- settled runner meta.smSessionId
                        rest <- mapM (\t -> postMessage runner meta.smSessionId (message t) (Just UntilBlocked) Map.empty >>= expectRight >> settled runner meta.smSessionId) ["2", "3"]
                        pure [(s, d) | (s, d, _) <- first : rest]
            ask3 limited >>= (@?= replicate 3 (StatusIdle, Nothing))
            ask3 plain >>= (@?= replicate 3 (StatusIdle, Nothing))
        ]
