{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a session's container costs, reported to its budget
("System.Agents.SessionSandbox.Metering"): through the runner, with the fake
backend, which knows when each instance started and ended, and buckette in
memory. A reported amount is compared with those times.
-}
module ContainerBudgetTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Either (isLeft)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.UUID.V4 (nextRandom)
import Database.SQLite.Simple (open)
import Prod.Tracer (Tracer (..), silent)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import BudgetTests (baseCfg)
import RunnerTests (expectRight, message, testHost, waitUntil)
import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..))
import qualified System.Agents.Base as Base
import System.Agents.Budget.Ledger
import System.Agents.Budget.Memory
import System.Agents.Budget.Run
import System.Agents.Budget.Session
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.SessionBudget
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Meter
import qualified System.Agents.SessionSandbox.Metering as Metering
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.SessionStore (SessionMeta (..), SessionQuery (..), allSessionsQuery, noSecurity)

tests :: TestTree
tests =
    testGroup
        "the cost of a session's container goes to its budget"
        [ testGroup
            "the meter"
            [ testCase "a second is counted once, whoever looks and how often" meterOnceTest
            , testCase "a container that ended is counted to its end, one that is gone to the last look" meterEndTest
            , testCase "disk is gigabytes times hours" meterDiskTest
            , testCase "a report keeps its key and amounts until it is taken; what is left over is for the next" meterSealTest
            , testCase "a meter is stored and read again, and two writers do not undo each other" meterStoreTest
            ]
        , testCase "budget.report.container: what it takes, and what it refuses" configTest
        , testGroup
            "the server's own budget"
            [ testCase "two runs with an idle stop between: both of the container's lives, with labels" twoRunsTest
            , testCase "a helper that shares the container: counted once" sharedTest
            , testCase "a fork has a container of its own" forkTest
            , testCase "a restart while the container runs: no second twice, and none left out" restartTest
            , testCase "a container that ended while no server ran is counted to its end" endedMeanwhileTest
            , testCase "deleted while the container runs" deleteTest
            , testCase "no budget, or one that does not name the container: nothing is counted" offTest
            , testCase "a bucket without the dimensions: tokens are reported, the container is not" unmappedTest
            , testCase "buckette does not answer: sent again with the same key" unreachableTest
            , testCase "snapshots: the layers of this session's own, each once" diskTest
            ]
        , testGroup
            "a budget the session brought"
            [ testCase "the session left memory before the stop: the key is kept for it, then goes" broughtEvictedTest
            , testCase "a restart without the key: it waits, and is counted once the key is back" broughtRestartTest
            , testCase "deleted without a key: lost, and said so" broughtLostTest
            , testCase "a session label wins, and the image is the last to be cut" labelTest
            ]
        ]

-------------------------------------------------------------------------------
-- The meter
-------------------------------------------------------------------------------

at :: Double -> UTCTime
at s = addUTCTime (realToFrac s) (read "2026-01-01 00:00:00 UTC")

payer :: Payer
payer = Payer "b1" Nothing (Just "secs") (Just "gbh") False mempty

meter :: Meter
meter = newMeter "here" payer (at 0)

meterOnceTest :: Assertion
meterOnceTest = do
    let run = RanSince (at 10)
        looks = [observed (at 20) "c" run, observed (at 15) "c" run, observed (at 20) "c" run, observed (at 60) "c" run]
    (foldl (flip ($)) meter looks).mtSeconds @?= 50
    -- started before the meter began: counted from there
    (observed (at 20) "c" (RanSince (at (-100))) meter).mtSeconds @?= 20
    -- a stop, then somebody who looked before it writes late
    let stopped = observed (at 40) "c" (RanUntil (at 10) (at 30)) meter
        late = observed (at 25) "c" run stopped
    (stopped.mtSeconds, late.mtSeconds) @?= (20, 20)
    (observed (at 50) "c" (RanUntil (at 10) (at 30)) late).mtSeconds @?= 20
    -- the same container once more
    (observed (at 100) "c" (RanSince (at 90)) stopped).mtSeconds @?= 30

meterEndTest :: Assertion
meterEndTest = do
    let seen = observed (at 20) "c" (RanSince (at 10)) meter
    (observed (at 500) "c" (RanUntil (at 10) (at 100)) seen).mtSeconds @?= 90
    let gone = observed (at 500) "c" RanNever seen
    (gone.mtSeconds, gone.mtRunning) @?= (10, False)
    observed (at 500) "c" RanUnknown seen @?= seen

meterDiskTest :: Assertion
meterDiskTest = do
    let m = withDisk (at 7200) (Just 0) (withDisk (at 3600) (Just 500_000_000) meter)
    (m.mtGbHours, m.mtDiskBytes) @?= (0.5, 0)
    -- unknown: as before
    (withDisk (at 10) Nothing (withDisk (at 0) (Just 7) meter)).mtDiskBytes @?= 7
    (withDisk (at 86400) Nothing (withDisk (at 0) (Just 2_000_000_000) meter)).mtGbHours @?= 48

meterSealTest :: Assertion
meterSealTest = do
    let m = (observed (at 10.0004) "c" (RanSince (at 0)) meter)
        s = seal "k1" "b1" (at 11) (const True) m
    fmap (\b -> (b.baKey, b.baAmounts)) s.mtBatch @?= Just ("k1", Map.fromList [("secs", 10)])
    assertBool "the rest stays" (s.mtSeconds > 0 && s.mtSeconds < 0.001)
    -- more time does not change what may have been taken
    let later = observed (at 20) "c" (RanSince (at 0)) s
    (seal "k2" "b1" (at 21) (const True) later).mtBatch @?= s.mtBatch
    let next = seal "k2" "b1" (at 21) (const True) (cleared (at 21) "k1" later)
    fmap (\b -> (b.baKey, b.baAmounts)) next.mtBatch @?= Just ("k2", Map.fromList [("secs", 10)])
    assertBool "given back" (abs ((unseal "k1" s).mtSeconds - m.mtSeconds) < 1e-9)
    -- only what the bucket has
    (seal "k" "b1" (at 11) (== "gbh") m).mtBatch @?= Nothing
    owesNothing (seal "k" "b1" (at 11) (== "gbh") m) @?= True

meterStoreTest :: Assertion
meterStoreTest = do
    conn <- open ":memory:"
    sqlite <- mkSqliteSandboxStore conn
    memory <- mkMemorySandboxStore
    forM_ [sqlite, memory] $ \st -> do
        sid <- SessionId <$> nextRandom
        st.sstMeter sid id >>= (@?= Nothing)
        let full = seal "k" "b1" (at 30) (const True) (withDisk (at 30) (Just 5) (observed (at 30) "c" (RanSince (at 1)) meter))
        st.sstMeter sid (const (Just full)) >>= (@?= Just full)
        st.sstMeters >>= (@?= [(sid, full)])
        void $ st.sstMeter sid (fmap (observed (at 40) "c" (RanSince (at 1))))
        void $ st.sstMeter sid (fmap (observed (at 35) "c" (RanSince (at 1))))
        fmap (.mtSeconds) <$> st.sstMeter sid id >>= (@?= Just 10)
        -- the record goes before the last report
        st.sstDelete sid
        isJust <$> st.sstMeter sid id >>= (@?= True)
        st.sstMeter sid (const Nothing) >>= (@?= Nothing)
        st.sstMeters >>= (@?= [])

-------------------------------------------------------------------------------
-- The agent's file
-------------------------------------------------------------------------------

configTest :: Assertion
configTest = do
    let parsed raw = Aeson.eitherDecode raw :: Either String BudgetConfig
    Right cfg <- pure (parsed "{\"report\": {\"container\": {\"seconds\": \"s\", \"diskGbHours\": \"d\"}}}")
    (cfg.budgetReport >>= (.reportContainer)) @?= Just (ContainerReport (Just "s") (Just "d"))
    parsed (Aeson.encode cfg) @?= Right cfg
    forM_ ["{\"report\": {\"container\": {}}}", "{\"report\": {\"container\": {\"minutes\": \"m\"}}}"] $ \raw ->
        assertBool (show raw) (isLeft (parsed raw))
    -- no run holds a container's time
    Right held <- pure (parsed "{\"mode\": \"reserve\", \"report\": {\"turns\": \"t\", \"container\": {\"seconds\": \"s\"}}, \"run\": {\"hold\": {\"s\": 5}}}")
    assertBool "refused" (not (null (validateBudgetConfig "a" held)))

-------------------------------------------------------------------------------
-- Through the runner
-------------------------------------------------------------------------------

data Bench = Bench
    { bFake :: FakeSandbox
    , bStore :: SandboxStore
    , bMem :: MemoryLedger
    , bTraces :: IORef [BudgetTrace]
    , bKeys :: TVar [Text]
    -- ^ The keys buckette takes, for a budget a session brought.
    , bHost :: IORef (Maybe Host)
    -- ^ The first server's: a second one has the same database.
    }

-- | The server's own buckette has these dimensions.
withBench :: [Text] -> (Bench -> IO a) -> IO a
withBench dims k = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    conn <- open ":memory:"
    st <- mkSqliteSandboxStore conn
    mem <- newMemoryLedger
    addBucket mem "b1" (memBucket [(d, (1e9, True)) | d <- dims])
    addBucket mem "mine" (memBucket [(d, (1e9, True)) | d <- dims])
    traces <- newIORef []
    keys <- newTVarIO ["good"]
    let tracer = Tracer (\t -> modifyIORef traces (t :))
    env <- newBudgetEnv mem.mlLedger baseCfg{bkBucket = Just "b1"} False tracer
    setBudgetSetting (BudgetOn env)
    setBudgetDefaults (BudgetDefaults tracer False Nothing Nothing Nothing)
    first <- newIORef Nothing
    k (Bench fs st mem traces keys first)
        `finally` (setBudgetSetting BudgetOff >> setBudgetDefaults (BudgetDefaults silent False Nothing Nothing Nothing))

dimensions :: [Text]
dimensions = ["tokens", "secs", "gbh"]

counting, sandboxed :: String
counting = ", \"budget\": {\"report\": {\"turns\": \"tokens\", \"container\": {\"seconds\": \"secs\", \"diskGbHours\": \"gbh\"}}}"
sandboxed = ", \"sessionSandbox\": {\"image\": \"img\", \"idle\": {\"afterSeconds\": 0, \"then\": \"stop\"}}"

agent :: Text -> String -> IO OSAgentNode
agent slug more = testNode ("{\"slug\": \"" <> Text.unpack slug <> "\"" <> more <> "}")

-- | One life of a server on the bench's store.
serving :: Bench -> [OSAgentNode] -> (OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])) -> (SandboxManager -> SessionRunner -> IO a) -> IO a
serving b nodes complete k = do
    -- as with podman, a container that is removed while it runs takes a while to end
    let backend = b.bFake.fsBackend{sbRemove = \ref -> threadDelay 100_000 >> b.bFake.fsBackend.sbRemove ref}
    mgr <- newSandboxManager defaultSandboxConfig (singleHost backend) b.bStore
    fresh <- testHost nodes complete
    before <- readIORef b.bHost
    let host = maybe fresh (\h -> fresh{hostBackend = h.hostBackend}) before
    writeIORef b.bHost (Just host)
    withSessionRunner host{hostSandbox = Just mgr, hostSessionBudgets = Just (theirs b)} (k mgr)

answer :: Text -> IO (LlmResponse, [LlmToolCall])
answer txt = pure (LlmResponse (Just txt) Nothing Aeson.Null Nothing, [])

run :: SessionRunner -> SessionId -> IO ()
run runner sid = do
    _ <- expectRight =<< postMessage runner sid (message "more") (Just UntilBlocked) Map.empty
    settled runner sid

settled :: SessionRunner -> SessionId -> IO ()
settled runner sid = void (expectRight =<< awaitRun runner sid 20)

begin :: SessionRunner -> Text -> IO SessionId
begin runner slug = do
    meta <- expectRight =<< createSession runner slug (message "go") (Just UntilBlocked)
    settled runner meta.smSessionId
    pure meta.smSessionId

stopIdle :: SandboxManager -> SessionRunner -> SessionId -> IO ()
stopIdle mgr runner sid =
    waitUntil $ sandboxIdleTick runner >> (/= Just SbRunning) . fmap (.recState) <$> recordOf mgr sid

-- | The reports of containers that buckette took, each key once: bucket, amounts, metadata.
taken :: Bench -> IO [(Text, Map.Map Text Double, Aeson.Object)]
taken b = do
    cs <- calls b.bMem
    booked <- readTVarIO b.bMem.mlConsumeKeys
    pure . Map.elems $
        Map.fromList
            [ (key, (bucket, rq.crqAmounts, rq.crqMetadata))
            | CallConsume bucket rq <- cs
            , KeyMap.lookup "kind" rq.crqMetadata == Just "container"
            , Just key <- [rq.crqIdempotencyKey]
            , Map.member key booked
            ]

secondsOf :: Bench -> IO Double
secondsOf b = sum . map (\(_, a, _) -> Map.findWithDefault 0 "secs" a) <$> taken b

turnsOf :: Bench -> IO Int
turnsOf b = (\cs -> length [() | CallConsume _ rq <- cs, KeyMap.lookup "kind" rq.crqMetadata == Just "llm"]) <$> calls b.bMem

-- | How long each instance ran the last time it was started.
lives :: Bench -> IO [Double]
lives b = do
    now <- getCurrentTime
    map (\(s, e) -> realToFrac (diffUTCTime (maybe now id e) s)) . Map.elems <$> readTVarIO b.bFake.fsTimes

-- | Equal but for what is rounded down.
same :: Double -> Double -> Bool
same x y = abs (x - y) < 0.005

reaches :: Bench -> Double -> IO ()
reaches b expected = do
    waitUntil (same expected <$> secondsOf b)
    -- and nothing comes after it
    threadDelay 200_000
    got <- secondsOf b
    assertBool (show (got, expected)) (same got expected)

twoRunsTest :: Assertion
twoRunsTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> sandboxed)
    serving b [lead] (\_ _ -> threadDelay 150_000 >> answer "ok") $ \mgr runner -> do
        sid <- begin runner "lead"
        -- at the end of the run, with the container still there
        waitUntil ((> 0.1) <$> secondsOf b)
        stopIdle mgr runner sid
        [first] <- lives b
        reaches b first
        threadDelay 300_000
        run runner sid
        stopIdle mgr runner sid
        [second] <- lives b
        reaches b (first + second)
        rs <- taken b
        forM_ rs $ \(bucket, _, meta) -> do
            bucket @?= "b1"
            [KeyMap.lookup (Key.fromText k) meta | k <- ["kind", "image", "agent", "session"]]
                @?= map (Just . Aeson.String) ["container", "img", "lead", sidText sid]
        turnsOf b >>= (@?= 2)
        -- nothing waits
        Metering.waiting mgr.smMetering sid >>= maybe (assertFailure "no meter") (\(s, _) -> assertBool (show s) (s < 0.001))

sidText :: SessionId -> Text
sidText (SessionId u) = Text.pack (show u)

slugOf :: OSAgentNode -> Text
slugOf node = Base.slug node.osNodeConfig

callHelper :: LlmToolCall
callHelper =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= ("c1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("io_prompt_agent_reviewer" :: Text), "arguments" Aeson..= ("{\"what\": \"look\"}" :: Text)]
            ]

sharedTest :: Assertion
sharedTest = withBench dimensions $ \b -> do
    reviewer <- agent "reviewer" counting
    lead0 <- agent "lead" (counting <> sandboxed)
    let lead = lead0{osNodeChildren = [reviewer]}
        complete :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
        complete node c
            | slugOf node == "reviewer" = threadDelay 200_000 >> answer "looked"
            | not (null c.completeToolResponses) = answer "done"
            | otherwise = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [callHelper])
    mgr <- newSandboxManager defaultSandboxConfig (singleHost b.bFake.fsBackend) b.bStore
    host <- testHost [lead] complete
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar lead.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps reviewer "lead" agentId (Base.plainHelperRef Nothing True)]
    withSessionRunner host{hostSandbox = Just mgr} $ \runner -> do
        sid <- begin runner "lead"
        kids <- listSessions runner allSessionsQuery{sqParent = Just sid}
        map (.smRelation) kids @?= [Just RelationCall]
        stopIdle mgr runner sid
        [life] <- lives b
        assertBool (show life) (life > 0.2)
        reaches b life
        length <$> b.bStore.sstMeters >>= (@?= 1)
        rs <- taken b
        [KeyMap.lookup "session" m | (_, _, m) <- rs] @?= [Just (Aeson.String (sidText sid)) | _ <- rs]

forkTest :: Assertion
forkTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> sandboxed)
    serving b [lead] (\_ _ -> threadDelay 100_000 >> answer "ok") $ \mgr runner -> do
        sid <- begin runner "lead"
        meta <- expectRight =<< forkSession runner Nothing sid Nothing Nothing
        let fork = meta.smSessionId
        run runner fork
        stopIdle mgr runner sid
        stopIdle mgr runner fork
        both <- lives b
        length both @?= 2
        reaches b (sum both)
        rs <- taken b
        let per s = sum [Map.findWithDefault 0 "secs" a | (_, a, m) <- rs, KeyMap.lookup "session" m == Just (Aeson.String (sidText s))]
        assertBool (show (per sid, per fork, both)) (per sid > 0 && per fork > 0)

keeping :: String
keeping = ", \"sessionSandbox\": {\"image\": \"img\", \"idle\": {\"then\": \"keep\"}}"

restartTest :: Assertion
restartTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    sid <- serving b [lead] (\_ _ -> answer "ok") $ \_ runner -> begin runner "lead"
    -- what the first server could count is reported when it stops
    before <- secondsOf b
    threadDelay 400_000
    serving b [lead] (\_ _ -> answer "ok") $ \mgr _ -> do
        _ <- reconcile mgr
        -- two looks, and two sends at once
        Metering.askFlush mgr.smMetering sid
        Metering.tick mgr.smMetering
        Metering.flush mgr.smMetering sid
        _ <- stopNow mgr sid Nothing
        [life] <- lives b
        assertBool (show (before, life)) (life - before > 0.4)
        reaches b life

endedMeanwhileTest :: Assertion
endedMeanwhileTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    sid <- serving b [lead] (\_ _ -> answer "ok") $ \_ runner -> begin runner "lead"
    threadDelay 200_000
    Just inst <- (>>= (.recInstance)) <$> b.bStore.sstGet sid
    _ <- b.bFake.fsBackend.sbStop inst
    threadDelay 300_000
    serving b [lead] (\_ _ -> answer "ok") $ \mgr _ -> do
        _ <- reconcile mgr
        [life] <- lives b
        reaches b life

deleteTest :: Assertion
deleteTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    serving b [lead] (\_ _ -> answer "ok") $ \_ runner -> do
        sid <- begin runner "lead"
        threadDelay 300_000
        _ <- expectRight =<< deleteSession runner sid DeleteForReal
        life <- lives b
        reaches b (sum life)
        waitUntil (null <$> b.bStore.sstMeters)

offTest :: Assertion
offTest = withBench dimensions $ \b -> do
    without <- agent "without" sandboxed
    tokens <- agent "tokens" (", \"budget\": {\"report\": {\"turns\": \"tokens\"}}" <> sandboxed)
    serving b [without, tokens] (\_ _ -> answer "ok") $ \mgr runner -> do
        forM_ ["without", "tokens"] $ \slug -> do
            sid <- begin runner slug
            stopIdle mgr runner sid
        Metering.tick mgr.smMetering
        threadDelay 200_000
        taken b >>= (@?= 0) . length
        b.bStore.sstMeters >>= (@?= [])
        turnsOf b >>= (@?= 1)

unmappedTest :: Assertion
unmappedTest = withBench ["tokens"] $ \b -> do
    lead <- agent "lead" (counting <> sandboxed)
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        sid <- begin runner "lead"
        stopIdle mgr runner sid
        waitUntil ((== 1) <$> turnsOf b)
        waitUntil (any (\case BudgetUnmapped "b1" "container" "seconds" "secs" -> True; _ -> False) <$> readIORef b.bTraces)
        threadDelay 200_000
        taken b >>= (@?= 0) . length
        cs <- calls b.bMem
        [() | CallConsume _ rq <- cs, Map.member "secs" rq.crqAmounts] @?= []

unreachableTest :: Assertion
unreachableTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> sandboxed)
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        setUnreachable b.bMem True
        sid <- begin runner "lead"
        stopIdle mgr runner sid
        waitUntil (isJust . (>>= (.mtBatch)) <$> b.bStore.sstMeter sid id)
        Metering.flush mgr.smMetering sid
        taken b >>= (@?= 0) . length
        setUnreachable b.bMem False
        Metering.sendAgain mgr.smMetering
        [life] <- lives b
        reaches b life

diskTest :: Assertion
diskTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> ", \"sessionSandbox\": {\"image\": \"img\", \"idle\": {\"afterSeconds\": 0, \"then\": \"snapshot\"}}")
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        sid <- begin runner "lead"
        Just inst <- (>>= (.recInstance)) <$> recordOf mgr sid
        forM_ ["/a", "/b", "/c"] $ \f -> fakeWrite b.bFake inst.irName f "xxx"
        stopIdle mgr runner sid
        [life] <- lives b
        waitUntil (same life <$> secondsOf b)
        -- the image's own layer (100) is not counted, the snapshot's is
        waitUntil ((== Just 3) . fmap (.mtDiskBytes) <$> b.bStore.sstMeter sid id)
        -- a day later
        now <- getCurrentTime
        void $ b.bStore.sstMeter sid (fmap (\m -> m{mtDiskBytes = 2_000_000_000, mtDiskSince = addUTCTime (-86400) now, mtReported = addUTCTime (-86400) now}))
        Metering.tick mgr.smMetering
        rs <- taken b
        let gbh = sum [Map.findWithDefault 0 "gbh" a | (_, a, _) <- rs]
        assertBool (show gbh) (abs (gbh - 48) < 0.001)
        fmap (.mtDiskBytes) <$> b.bStore.sstMeter sid id >>= (@?= Just 3)

-------------------------------------------------------------------------------
-- A budget the session brought
-------------------------------------------------------------------------------

-- | buckette as the sessions' budgets reach it: it takes only the keys it knows.
theirs :: Bench -> SessionBudgets
theirs b =
    SessionBudgets "https://budget.example.com" ledger (BudgetDefaults (Tracer (\t -> modifyIORef b.bTraces (t :))) False Nothing Nothing Nothing)
  where
    ledger keyOf =
        let l = b.bMem.mlLedger
            keyed act =
                keyOf >>= \case
                    Left e -> pure (Left e)
                    Right key -> do
                        known <- readTVarIO b.bKeys
                        if key `elem` known then act else pure (Left (LedgerKeyRefused "unauthorized" "no such key"))
         in l{lgConsume = \bk rq -> keyed (l.lgConsume bk rq), lgBucket = keyed . l.lgBucket}

-- | A session with a budget of its own, whose first run has ended.
brought :: SessionRunner -> IO SessionId
brought runner = do
    let ask = BudgetAsk (Just "mine") Nothing (Just (Map.fromList [("customer", "42")])) (either (const Nothing) Just (budgetKey "good"))
    meta <- expectRight =<< createSessionBringing runner (Just ask) Nothing Nothing Nothing Nothing "lead" (Just (message "go")) (Just UntilBlocked) Map.empty noSecurity [] Map.empty Nothing
    settled runner meta.smSessionId
    pure meta.smSessionId

broughtEvictedTest :: Assertion
broughtEvictedTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        sid <- brought runner
        -- as when the session is dropped from memory
        leaveBudget (sidText sid)
        threadDelay 300_000
        hasBudgetKey ("container:" <> sidText sid) >>= (@?= True)
        _ <- stopNow mgr sid Nothing
        [life] <- lives b
        reaches b life
        rs <- taken b
        forM_ rs $ \(bucket, _, meta) -> do
            bucket @?= "mine"
            [KeyMap.lookup k meta | k <- ["customer", "image", "kind"]] @?= [Just "42", Just "img", Just "container"]
        -- its key is gone with the container
        waitUntil (not <$> hasBudgetKey ("container:" <> sidText sid))

broughtRestartTest :: Assertion
broughtRestartTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    sid <- serving b [lead] (\_ _ -> answer "ok") $ \_ runner -> brought runner
    forM_ [sidText sid, "container:" <> sidText sid] leaveBudget
    before <- secondsOf b
    assertBool "the first server's part" (before > 0)
    threadDelay 300_000
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        _ <- reconcile mgr
        _ <- stopNow mgr sid Nothing
        Metering.flush mgr.smMetering sid
        -- no key: it waits, and never goes to the server's own bucket
        secondsOf b >>= (@?= before)
        Just (waits, _) <- Metering.waiting mgr.smMetering sid
        [life] <- lives b
        assertBool (show (waits, before, life)) (same (waits + before) life)
        void (expectRight =<< bringBudget runner sid (BudgetAsk Nothing Nothing Nothing (either (const Nothing) Just (budgetKey "good"))))
        reaches b life
        rs <- taken b
        [() | (bucket, _, _) <- rs, bucket /= "mine"] @?= []

broughtLostTest :: Assertion
broughtLostTest = withBench dimensions $ \b -> do
    lead <- agent "lead" (counting <> keeping)
    serving b [lead] (\_ _ -> answer "ok") $ \mgr runner -> do
        sid <- brought runner
        waitUntil ((> 0) <$> secondsOf b)
        before <- secondsOf b
        forM_ [sidText sid, "container:" <> sidText sid] leaveBudget
        threadDelay 200_000
        _ <- deleteSandboxes mgr False [sid]
        Metering.flush mgr.smMetering sid
        waitUntil (null <$> b.bStore.sstMeters)
        secondsOf b >>= (@?= before)
        lost <- readIORef b.bTraces
        assertBool (show lost) (not (null [() | BudgetReportLost s "mine" a _ <- lost, s == sidText sid, Map.findWithDefault 0 "secs" a > 0.1]))

labelTest :: Assertion
labelTest = do
    KeyMap.lookup "image" (withLabels (Map.fromList [("image", "theirs")]) (KeyMap.fromList [("image", "img")])) @?= Just "theirs"
    let long = Aeson.String (Text.replicate 90 "é")
        meta = withLabels (Map.fromList [("l" <> Text.pack (show n), Text.replicate 60 "y") | n <- [1 .. 8 :: Int]]) (KeyMap.fromList ([(k, long) | k <- ["image", "agent", "model", "session", "x1", "x2"]]))
    fmap (\case Aeson.String t -> Text.length t; _ -> 0) (KeyMap.lookup "image" meta) @?= Just 24
    isNothing (KeyMap.lookup "x1" meta) @?= True
