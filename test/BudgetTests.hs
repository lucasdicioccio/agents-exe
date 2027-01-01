{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Budgets (@todos/buckette-integration.md@ delivery 1): the configuration,
the in-memory ledger, and the run logic of 'budgetComplete' (report,
reserve, grow, max, settle, refusals, waiting, degrade, unreachable, dry
run, @ask@ grants), plus the HTTP client's answer parsers.
-}
module BudgetTests (
    budgetTestSuite,

    -- * Fixtures, reused by "ToolBudgetTests"
    Fixture (..),
    fixture,
    fixtureWith,
    baseCfg,
    bucket,
    agentBudget,
    parseBudget,
    holdsOf,
    currentTokens,
    completion,
    model,
    step,
    liveTenant,
    Live (..),
) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (finally, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Either (isLeft)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..))
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import RunnerTests (expectRight, message, testHost)
import System.Agents.Host.Runner (awaitRun, createSession, decideBudget, withSessionRunner)
import System.Agents.Protocol (RunMode (..))
import System.Agents.Session.Base (SessionStatus (..))
import System.Agents.SessionStore (SessionMeta (..))
import System.Agents.FailureCause (FailureCode (..), failureCause)
import System.Agents.Budget.Http (HttpLedgerConfig (..), classifyError, newHttpLedger, parseConsumeOutcome, parseReserveOutcome)
import System.Agents.Budget.Probe (ProbeAgent (..), probe, probeFailed, renderFindings)
import qualified Data.Text.IO as TextIO
import Data.Time (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Agents.Budget.Ledger
import System.Agents.Budget.Memory
import System.Agents.Budget.Run
import System.Agents.Budget.Trace (BudgetTrace)
import qualified System.Agents.Budget.Trace as Trace
import System.Agents.Budget.Types
import System.Agents.LLMs.OpenAI (TokenUsage (..))
import System.Agents.Session.Base (LlmCompletion (..))
import System.Agents.Session.Types (LlmResponse (..), SystemPrompt (..))
import System.Agents.Tools.Secrets (SecretSource (..))

budgetTestSuite :: TestTree
budgetTestSuite =
    testGroup
        "Budgets (buckette, delivery 1)"
        [ configTests
        , httpTests
        , runTests
        , testCase "runner: a refused run pauses with the reason; a retry decision resumes it" runnerRefusalTest
        , liveTests
        ]

-------------------------------------------------------------------------------
-- Configuration
-------------------------------------------------------------------------------

parseBudget :: LBS8.ByteString -> Either String BudgetConfig
parseBudget = Aeson.eitherDecode

reserveJson :: LBS8.ByteString
reserveJson =
    "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \
    \\"run\": {\"hold\": {\"tokens\": 1000}, \"grow\": {\"tokens\": 500}, \"max\": {\"tokens\": 2000}}}"

configTests :: TestTree
configTests =
    testGroup
        "configuration"
        [ testCase "an agent file's budget carries no class" $ do
            let r = parseBudget "{\"mode\": \"report\", \"class\": \"batch\"}"
            assertBool "refused" (isLeft r)
            either (\e -> assertBool e ("agentClasses" `Text.isInfixOf` Text.pack e)) (const (pure ())) r
        , testCase "unknown keys are refused" $
            assertBool "refused" (isLeft (parseBudget "{\"mode\": \"report\", \"bukcet\": \"x\"}"))
        , testCase "a valid reserve budget validates" $
            case parseBudget reserveJson of
                Left e -> assertFailure e
                Right b -> validateBudgetConfig "a" b @?= []
        , testCase "reserve without a hold does not validate" $
            case parseBudget "{\"mode\": \"reserve\", \"report\": {\"turns\": \"turns\"}}" of
                Left e -> assertFailure e
                Right b -> assertBool "an error" (not (null (validateBudgetConfig "a" b)))
        , testCase "a held dimension the report does not produce does not validate" $
            case parseBudget "{\"mode\": \"reserve\", \"report\": {\"turns\": \"turns\"}, \"run\": {\"hold\": {\"tokens\": 10}}}" of
                Left e -> assertFailure e
                Right b -> assertBool "an error" (not (null (validateBudgetConfig "a" b)))
        , testCase "an inline buckette key is refused" $ do
            let c = (mergeBucketteConfig Nothing noFlags){bkUrl = Just "https://x", bkKey = Just (Given "bk_x")}
            assertBool "refused" (not (null (validateBucketteConfig c)))
        , testCase "an ask decision parses" $ do
            Aeson.eitherDecode "{\"decision\": \"unreserved\", \"turns\": 3}" @?= Right (DecideUnreserved 3)
            assertBool "turns must be positive" (isLeft (Aeson.eitherDecode "{\"decision\": \"unreserved\", \"turns\": 0}" :: Either String Decision))
        ]

noFlags :: BudgetFlags
noFlags = BudgetFlags Nothing Nothing Nothing Nothing Nothing False False [] []

-------------------------------------------------------------------------------
-- HTTP answers
-------------------------------------------------------------------------------

httpTests :: TestTree
httpTests =
    testGroup
        "http client"
        [ testCase "5xx and 429 are unreachable" $ do
            assertBool "503" (isUnreachable (classifyError 503 ""))
            assertBool "429" (isUnreachable (classifyError 429 "{\"errCode\": \"rate_limited\"}"))
        , testCase "class errors are configuration errors" $
            classifyError 403 "{\"errCode\": \"class_not_allowed\", \"errMessage\": \"no\"}" @?= LedgerConfigError "class_not_allowed" "no"
        , testCase "a used transaction id" $
            classifyError 409 "{\"errCode\": \"transaction_id_used\"}" @?= LedgerTransactionUsed
        , testCase "a protected shortfall parses" $ do
            let v =
                    Aeson.object
                        [ "tag" Aeson..= ("ConsumeShortfall" :: Text)
                        , "coShortfall" Aeson..= Aeson.object ["tokens" Aeson..= (10 :: Int)]
                        , "coProtection" Aeson..= Aeson.object ["cpClass" Aeson..= ("batch" :: Text), "cpFloor" Aeson..= Aeson.object ["tokens" Aeson..= (500 :: Int)], "cpProtected" Aeson..= True]
                        , "coEta" Aeson..= Aeson.object ["seOverall" Aeson..= Aeson.object ["tag" Aeson..= ("EtaAt" :: Text), "eaSeconds" Aeson..= (60 :: Int)]]
                        ]
            case Aeson.parseEither parseConsumeOutcome v of
                Right (ConsumeRefused sf) -> do
                    isProtected sf @?= True
                    sf.sfEta @?= Just (EtaAt 60)
                    sf.sfShort @?= Map.fromList [("tokens", 10)]
                other -> assertFailure (show other)
        , testCase "a reservation parses" $ do
            let v = Aeson.object ["tag" Aeson..= ("ReserveSuccess" :: Text), "rsReservation" Aeson..= Aeson.object ["rvId" Aeson..= ("r1" :: Text), "rvAmounts" Aeson..= Aeson.object ["tokens" Aeson..= (5 :: Int)]]]
            case Aeson.parseEither parseReserveOutcome v of
                Right (Reserved r) -> (r.rvId, r.rvAmounts) @?= ("r1", Map.fromList [("tokens", 5)])
                other -> assertFailure (show other)
        ]

-------------------------------------------------------------------------------
-- Runs
-------------------------------------------------------------------------------

data Fixture = Fixture
    { fxMem :: MemoryLedger
    , fxEnv :: BudgetEnv
    , fxTraces :: IORef [BudgetTrace]
    , fxSlept :: IORef [Int]
    }

bucket :: Text
bucket = "b1"

fixture :: Double -> BucketteConfig -> Bool -> IO Fixture
fixture tokens cfg dryRun = fixtureWith (memBucket [("tokens", (tokens, True))]) cfg dryRun

fixtureWith :: MemBucket -> BucketteConfig -> Bool -> IO Fixture
fixtureWith mb cfg dryRun = do
    mem <- newMemoryLedger
    addBucket mem bucket mb
    traces <- newIORef []
    slept <- newIORef []
    env0 <- newBudgetEnv mem.mlLedger cfg{bkBucket = Just bucket} dryRun (Tracer (\t -> modifyIORef traces (t :)))
    let env = env0{beSleep = \s -> modifyIORef slept (s :)}
    pure (Fixture mem env traces slept)

baseCfg :: BucketteConfig
baseCfg = mergeBucketteConfig Nothing noFlags

agentBudget :: Fixture -> LBS8.ByteString -> AgentBudget
agentBudget fx raw = case parseBudget raw of
    Left e -> error e
    Right cfg -> either (error . Text.unpack) id (resolveAgentBudget fx.fxEnv "agent" "model" (const Nothing) cfg)

completion :: LlmCompletion
completion = LlmCompletion (SystemPrompt "you are a test") [] Nothing [] [] [] Nothing False

-- | A model that answers with this many tokens, and records the prompts it saw.
model :: IORef [LlmCompletion] -> Int -> LlmCompletion -> IO (LlmResponse, [a])
model seen n c = do
    modifyIORef seen (c :)
    pure (LlmResponse (Just "ok") Nothing Aeson.Null (Just (TokenUsage n 0 n Nothing Nothing mempty)), [])

step :: Fixture -> AgentBudget -> Int -> IO (Either BudgetRefused ())
step fx ab n = do
    seen <- newIORef []
    try (() <$ budgetComplete fx.fxEnv ab "s1" (model seen n) completion)

holdsOf :: Fixture -> IO Int
holdsOf fx = Map.size <$> activeHolds fx.fxMem bucket

currentTokens :: Fixture -> IO Double
currentTokens fx = maybe 0 (\b -> maybe 0 (.mdCurrent) (Map.lookup "tokens" b.mbDimensions)) <$> readBucket fx.fxMem bucket

refusalOf :: Either BudgetRefused () -> IO Refusal
refusalOf = \e -> case e of
    Left (BudgetRefused r) -> pure r
    Right () -> assertFailure "expected a refusal" >> error "unreachable"

runTests :: TestTree
runTests =
    testGroup
        "runs"
        [ testCase "report mode reports each completion" $ do
            fx <- fixture 10000 baseCfg False
            let ab = agentBudget fx "{\"mode\": \"report\", \"report\": {\"tokens\": {\"total\": \"tokens\"}, \"turns\": \"turns\"}}"
            _ <- step fx ab 120
            flushReporter fx.fxEnv 5
            cs <- calls fx.fxMem
            [r.crqAmounts | CallConsume _ r <- cs] @?= [Map.fromList [("tokens", 120), ("turns", 1)]]
            assertBool "partial" (and [r.crqPartial | CallConsume _ r <- cs])
        , testCase "reserve holds, debits locally and commits what was used" $ do
            fx <- fixture 10000 baseCfg False
            let ab = agentBudget fx reserveJson
            _ <- step fx ab 100
            _ <- step fx ab 100
            holdsOf fx >>= (@?= 1)
            cs <- calls fx.fxMem
            length [() | CallReserve _ _ <- cs] @?= 1
            length [() | CallConsume _ _ <- cs] @?= 0
            _ <- endRun fx.fxEnv "s1" "idle"
            holdsOf fx >>= (@?= 0)
            currentTokens fx >>= (@?= 9800)
        , testCase "a hold grows, then run.max refuses mid-run" $ do
            fx <- fixture 10000 baseCfg False
            let ab = agentBudget fx reserveJson
            step fx ab 900 >>= either (assertFailure . show) pure
            step fx ab 900 >>= either (assertFailure . show) pure
            cs <- calls fx.fxMem
            [a | CallGrow _ _ a <- cs] @?= [Map.fromList [("tokens", 1000)]]
            r <- step fx ab 900 >>= refusalOf
            r.rfStage @?= MidRun
            r.rfDetail @?= "run.max reached"
            _ <- endRun fx.fxEnv "s1" "refused"
            currentTokens fx >>= (@?= 8200)
        , testCase "an exhausted budget refuses at the start" $ do
            fx <- fixture 500 baseCfg False
            r <- step fx (agentBudget fx reserveJson) 10 >>= refusalOf
            (r.rfReason, r.rfStage, r.rfShort) @?= (ReasonExhausted, AtStart, Map.fromList [("tokens", 500)])
        , testCase "a class floor refuses as protected" $ do
            let mb = (memBucket [("tokens", (1500, True))]){mbFloors = Map.fromList [("batch", Map.fromList [("tokens", 800)]), ("interactive", Map.empty)]}
            fx <- fixtureWith mb baseCfg{bkClass = Just "batch"} False
            r <- step fx (agentBudget fx reserveJson) 10 >>= refusalOf
            r.rfReason @?= ReasonProtected
            refusalCode r @?= "budget_protected"
        , testCase "an agent class from agentClasses is sent" $ do
            let mb = (memBucket [("tokens", (5000, True))]){mbFloors = Map.fromList [("batch", Map.empty)]}
            fx <- fixtureWith mb baseCfg{bkAgentClasses = Map.fromList [("agent", "batch")]} False
            _ <- step fx (agentBudget fx reserveJson) 10
            cs <- calls fx.fxMem
            [r.rrqClass | CallReserve _ r <- cs] @?= [Just "batch"]
        , testCase "waitSeconds waits for the ETA, then gets the hold" $ do
            let mb = (memBucket [("tokens", (500, True))]){mbEta = Just (EtaAt 20)}
            fx <- fixtureWith mb baseCfg False
            let ab = agentBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}, \"onRefused\": {\"waitSeconds\": 60}}}"
                env = fx.fxEnv
                -- A refill arrives while the run sleeps.
                fx' = fx{fxEnv = env{beSleep = \s -> modifyIORef fx.fxSlept (s :) >> credit fx.fxMem bucket "tokens" 1000}}
            step fx' ab 10 >>= either (assertFailure . show) pure
            readIORef fx.fxSlept >>= (@?= [20])
            holdsOf fx >>= (@?= 1)
        , testCase "degrade: one wrap-up completion without tools, then the run stops" $ do
            fx <- fixture 10000 baseCfg False
            let ab =
                    agentBudget fx $
                        "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}, \
                        \\"max\": {\"tokens\": 1000}, \"wrapUp\": {\"tokens\": 200}, \"onRefused\": {\"midRun\": \"degrade\"}}}"
            step fx ab 700 >>= either (assertFailure . show) pure
            seen <- newIORef []
            _ <- budgetComplete fx.fxEnv ab "s1" (model seen 100) completion
            prompts <- readIORef seen
            case prompts of
                [c] -> do
                    let SystemPrompt p = c.completePrompt
                    assertBool "the wrap-up note" ("[budget]" `Text.isInfixOf` p)
                _ -> assertFailure "one completion"
            stopped <- runRefusal fx.fxEnv "s1"
            assertBool "the run is stopped" (isJust stopped)
            _ <- step fx ab 10 >>= refusalOf
            pure ()
        , testCase "unreachable, closed: the run is refused" $ do
            fx <- fixture 10000 baseCfg False
            setUnreachable fx.fxMem True
            r <- step fx (agentBudget fx reserveJson) 10 >>= refusalOf
            r.rfReason @?= ReasonUnreachable
        , testCase "unreachable, open: the run goes on unreserved and reports" $ do
            fx <- fixture 10000 baseCfg{bkOnUnreachable = Just UnreachableOpen} False
            setUnreachable fx.fxMem True
            step fx (agentBudget fx reserveJson) 10 >>= either (assertFailure . show) pure
            traces <- readIORef fx.fxTraces
            assertBool "traced" (any isUnreserved traces)
        , testCase "dry run checks, holds nothing and refuses nothing" $ do
            fx <- fixture 500 baseCfg True
            step fx (agentBudget fx reserveJson) 10 >>= either (assertFailure . show) pure
            holdsOf fx >>= (@?= 0)
            traces <- readIORef fx.fxTraces
            assertBool "would refuse" (any isWouldRefuse traces)
        , testCase "an ask grant runs N completions unreserved" $ do
            fx <- fixture 500 baseCfg False
            let ab = agentBudget fx reserveJson
            _ <- step fx ab 10 >>= refusalOf
            decide fx.fxEnv "s1" (Just "me") (DecideUnreserved 2)
            step fx ab 10 >>= either (assertFailure . show) pure
            step fx ab 10 >>= either (assertFailure . show) pure
            _ <- step fx ab 10 >>= refusalOf
            grants <- readTVarIO fx.fxEnv.beGrants
            grants @?= Map.empty
        , testCase "a restarted process adopts the session's hold" $ do
            fx <- fixture 10000 baseCfg False
            let ab = agentBudget fx reserveJson
            _ <- step fx ab 10
            -- The process forgets its open runs (a restart).
            env2 <- newBudgetEnv fx.fxMem.mlLedger baseCfg{bkBucket = Just bucket} False (Tracer (const (pure ())))
            _ <- step fx{fxEnv = env2} ab 10
            cs <- calls fx.fxMem
            length [() | CallReserve _ _ <- cs] @?= 1
            holdsOf fx >>= (@?= 1)
        ]
  where
    isUnreserved t = case t of
        Trace.BudgetUnreserved{} -> True
        _ -> False
    isWouldRefuse t = case t of
        Trace.BudgetWouldRefuse{} -> True
        _ -> False

-------------------------------------------------------------------------------
-- The runner
-------------------------------------------------------------------------------

{- | §4.4 end to end through the session runner, with the in-memory ledger
as the process's budget: a run whose hold is refused pauses with the
reason as its status detail and holds nothing; once the bucket is refilled,
a @retry@ decision resumes it, and its hold is settled when it goes idle.
-}
runnerRefusalTest :: Assertion
runnerRefusalTest = do
    fx <- fixture 500 baseCfg False
    let budget = "{\"budget\": {\"mode\": \"reserve\", \"report\": {\"turns\": \"tokens\"}, \"run\": {\"hold\": {\"tokens\": 1000}, \"onRefused\": {\"atStart\": \"ask\"}}}}"
    node <- testNode budget
    host <- testHost [node] (const mockCompletion)
    setBudgetSetting (BudgetOn fx.fxEnv)
    flip finally (setBudgetSetting BudgetOff) $
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
            let sid = meta.smSessionId
            (paused, _) <- expectRight =<< awaitRun runner sid 5
            paused.smStatus @?= StatusPaused
            assertBool "the reason" (maybe False ("budget_exhausted" `Text.isPrefixOf`) paused.smStatusDetail)
            paused.smCause @?= Just (failureCause BudgetRefusedCause)
            holdsOf fx >>= (@?= 0)
            credit fx.fxMem bucket "tokens" 1000
            _ <- expectRight =<< decideBudget runner sid Nothing DecideRetry
            (idle, _) <- expectRight =<< awaitRun runner sid 5
            (idle.smStatus, idle.smCause) @?= (StatusIdle, Nothing)
            holdsOf fx >>= (@?= 0)
            cs <- calls fx.fxMem
            [a | CallCommit _ _ a _ <- cs] @?= [Map.fromList [("tokens", 1)]]

-------------------------------------------------------------------------------
-- Live (the buckette dev tenant)
-------------------------------------------------------------------------------

{- | Against the dev tenant in @~/.config/agents-exe/buckette-dev.env@
(@BUCKETTE_ENDPOINT@, @BUCKETTE_API_KEY@, @BUCKETTE_EXPIRES_AT@), on the
bucket @BUCKETTE_LIVE_BUCKET@ names (else the one made for these tests:
tokens, Locking, classes @interactive@ (no floor) and @batch@ (a floor that
leaves it 1000 tokens), a reservation policy). Passes without doing
anything when the file is missing or the key expired. Nothing it reads is
printed.
-}
liveTests :: TestTree
liveTests =
    testGroup
        "live (skipped without the dev tenant)"
        [ testCase "probe, reserve and settle, a protected refusal, reporting" $
            liveTenant >>= maybe (pure ()) liveScenario
        ]

liveDefaultBucket :: Text
liveDefaultBucket = "819d685f-d770-4967-9b66-21c3eb10a7ca"

data Live = Live {lvUrl :: Text, lvKey :: Text, lvBucket :: Text}

liveTenant :: IO (Maybe Live)
liveTenant = do
    home <- getHomeDirectory
    let path = home </> ".config" </> "agents-exe" </> "buckette-dev.env"
    present <- doesFileExist path
    if not present
        then pure Nothing
        else do
            vars <- envFile <$> TextIO.readFile path
            now <- getCurrentTime
            override <- fmap Text.pack <$> lookupEnv "BUCKETTE_LIVE_BUCKET"
            let get k = Map.lookup k vars >>= \v -> if Text.null v then Nothing else Just v
                expired = case get "BUCKETTE_EXPIRES_AT" >>= iso8601ParseM . Text.unpack of
                    Just at -> at < now
                    Nothing -> False
                bucketId = case override of
                    Just b -> b
                    Nothing -> maybe liveDefaultBucket id (get "BUCKETTE_LIVE_BUCKET")
            pure $ case (get "BUCKETTE_ENDPOINT", get "BUCKETTE_API_KEY") of
                (Just url, Just key) | not expired -> Just (Live url key bucketId)
                _ -> Nothing
  where
    envFile :: Text -> Map.Map Text Text
    envFile raw =
        Map.fromList
            [ (Text.strip k, unquote (Text.strip (Text.drop 1 v)))
            | line <- Text.lines raw
            , let l = Text.strip (maybe (Text.strip line) id (Text.stripPrefix "export " (Text.strip line)))
            , not (Text.null l)
            , not ("#" `Text.isPrefixOf` l)
            , let (k, v) = Text.breakOn "=" l
            , not (Text.null v)
            ]
    unquote t = maybe t id (Text.stripPrefix "\"" t >>= Text.stripSuffix "\"") `orElse` (Text.stripPrefix "'" t >>= Text.stripSuffix "'")
    orElse a b = maybe a id b

liveScenario :: Live -> IO ()
liveScenario lv = do
    ledger <- newHttpLedger (HttpLedgerConfig (Text.dropWhileEnd (== '/') lv.lvUrl) lv.lvKey 10000 2)
    traces <- newIORef []
    let cfg = baseCfg{bkBucket = Just lv.lvBucket, bkClass = Just "interactive", bkAgentClasses = Map.fromList [("batch-agent", "batch")]}
    env <- newBudgetEnv ledger cfg False (Tracer (\t -> modifyIORef traces (t :)))
    budget <- either fail pure (parseBudget reserveJson)
    -- The probe finds nothing wrong with the bucket and the classes.
    findings <- probe ledger cfg [ProbeAgent "live-agent" budget (Right lv.lvBucket) (Just "interactive") []]
    assertBool (Text.unpack (renderFindings findings)) (not (probeFailed findings))
    -- A run reserves, debits and settles: no hold of the session is left.
    sid <- UUID.toText <$> UUID.nextRandom
    let ab = AgentBudget "live-agent" "model" budget lv.lvBucket (Just "interactive")
        once s n = do
            seen <- newIORef []
            try (() <$ budgetComplete env ab s (model seen n) completion) :: IO (Either BudgetRefused ())
    once sid 10 >>= either (assertFailure . show) pure
    once sid 10 >>= either (assertFailure . show) pure
    _ <- endRun env sid "idle"
    held <- ledger.lgActiveHolds lv.lvBucket ("session", sid)
    fmap length held @?= Right 0
    settled <- readIORef traces
    assertBool "settled" (not (null [() | Trace.BudgetSettled{Trace.btSession = s} <- settled, s == sid]))
    -- The batch class may take 1000 at most: a hold of 1000 plus is protected.
    sid2 <- UUID.toText <$> UUID.nextRandom
    let abBatch = ab{abSlug = "batch-agent", abClass = Just "batch"}
        big = either error id (parseBudget "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 5000}}}")
    seen <- newIORef []
    r <- try (() <$ budgetComplete env abBatch{abConfig = big} sid2 (model seen 10) completion)
    case r of
        Left (BudgetRefused rf) -> rf.rfReason @?= ReasonProtected
        Right () -> assertFailure "expected a protected refusal"
    -- Report mode: the usage is consumed, nothing is dropped.
    let abReport = ab{abConfig = either error id (parseBudget "{\"mode\": \"report\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}}")}
    _ <- budgetComplete env abReport sid2 (model seen 3) completion
    flushReporter env 10
    after <- readIORef traces
    assertBool "no report dropped" (null [() | Trace.BudgetReportDropped{} <- after])
    assertBool "reported" (not (null [() | Trace.BudgetReported{} <- after]))
