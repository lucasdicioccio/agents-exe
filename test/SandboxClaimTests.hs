{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Two servers, each with a manager, on one store and one machine's
containers: who may stop or snapshot an idle sandbox, against the other one
that does the same or starts to use it at that moment. The backend stops at
gates, so each order of events is made, not waited for. A claim expires when a
test says so; that it does by the database's clock is tested in
@agents-postgres-tests@.
-}
module SandboxClaimTests (tests, withClaims, expireClaims) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, poll, wait, withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM
import Control.Monad (unless, void)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store

tests :: TestTree
tests =
    testGroup
        "Session sandboxes: servers on one store take turns"
        [ testCase "two find it idle: one snapshots it, the other leaves it alone" oneActsTest
        , testCase "without claims both would act (the fault)" withoutClaimsTest
        , testCase "a run that starts during the snapshot waits, and goes on from it" resumeWaitsTest
        , testCase "a run that started before the claim is seen: nothing is stopped" startedBeforeTest
        , testCase "the timer another run's end set again is seen: nothing is stopped" rearmedTest
        , testCase "a server that died after it stopped the container: once its claim expired, a run starts it" diedAfterStopTest
        , testCase "a step cut short gives the sandbox to the next one at once, files kept" cutShortTest
        , testCase "a server stalled in its snapshot past its claim leaves a container that runs again alone" stalledInSnapshotTest
        , testCase "a server stalled right before it removes: a container that runs again is not removed" stalledBeforeRemoveTest
        , testCase "a record written without a claim meanwhile (an earlier version): the container is kept" earlierVersionTest
        , testCase "a snapshot that fails leaves the container stopped, its files in it" failedSnapshotTest
        , testCase "a clean-up leaves a container alone while its session's sandbox is claimed" sweepTest
        ]

-------------------------------------------------------------------------------

oneActsTest :: Assertion
oneActsTest = withServers $ \w -> do
    g <- holdAt w.wSnapshots
    withAsync (tick w.wA) $ \a -> do
        reached g
        within (tick w.wB) >>= (@?= [])
        letGo w.wSnapshots g
        wait a >>= (@?= [w.wSid])
    within (tick w.wB) >>= (@?= [])
    stateOf w >>= (@?= Just SbSnapshotted)
    snapshotCount w >>= (@?= 1)
    events w >>= (@?= [("a", "snapshotted"), ("a", "removed")])
    Map.size <$> readTVarIO w.wFake.fsInstances >>= (@?= 0)

withoutClaimsTest :: Assertion
withoutClaimsTest = withServersOn pure $ \w -> do
    g <- holdAt w.wSnapshots
    withAsync (tick w.wA) $ \a -> do
        reached g
        withAsync (tick w.wB) $ \b -> do
            waitUntil $ (>= 2) <$> readTVarIO w.wSnapshots.gReached
            letGo w.wSnapshots g
            void (wait a) >> void (wait b)
    -- two snapshots, or one and a failure
    said <- events w
    assertBool (show said) (length said > 2)

resumeWaitsTest :: Assertion
resumeWaitsTest = withServers $ \w -> do
    g <- holdAt w.wSnapshots
    withAsync (tick w.wA) $ \a -> do
        reached g
        withAsync (ensureRunning w.wB w.wSid) $ \b -> do
            threadDelay 600000
            poll b >>= assertBool "the run waits" . isNothing
            letGo w.wSnapshots g
            void (wait a)
            inst <- expectRight' =<< within (wait b)
            running w inst.irName >>= (@?= Just True)
            fakeFileOf w.wFake inst.irName "/work/f" >>= (@?= Just "work")
    stateOf w >>= (@?= Just SbRunning)
    snapshotCount w >>= (@?= 1)

startedBeforeTest :: Assertion
startedBeforeTest = withServers $ \w -> do
    asked <- newTVarIO (0 :: Int)
    -- B's run takes its lease between A's first look and its claim
    let idle _ _ = atomically $ do
            n <- readTVar asked
            writeTVar asked (n + 1)
            pure (if n == 0 then Just 1 else Nothing)
    idleTick w.wA idle >>= (@?= [])
    readTVarIO asked >>= (@?= 2)
    stateOf w >>= (@?= Just SbRunning)
    events w >>= (@?= [])
    -- and A gave the claim back
    within (ensureRunning w.wB w.wSid) >>= assertBool "it runs" . either (const False) (const True)

rearmedTest :: Assertion
rearmedTest = withServersSpec (spec IdleSnapshot){specIdleAfterSeconds = Just 60} withFake $ \w -> do
    setTimer w (-120)
    -- the end of a run on B, after A looked at the timer. Were A to ask again
    -- with its claim, this would wait for it
    let idle _ _ = Just 1 <$ armIdle w.wB w.wSid
    within (idleTick w.wA idle) >>= (@?= [])
    stateOf w >>= (@?= Just SbRunning)

diedAfterStopTest :: Assertion
diedAfterStopTest = withServers $ \w -> do
    -- what A leaves: its claim, the container stopped, the record as it was
    claims <- maybe (assertFailure "claims") pure w.wStore.sstClaims
    claims.scTake w.wSid "dead" 30 >>= (@?= Claimed)
    void (w.wFake.fsBackend.sbStop (ref w))
    withAsync (ensureRunning w.wB w.wSid) $ \b -> do
        threadDelay 400000
        poll b >>= assertBool "its claim holds" . isNothing
        expireClaims w.wClaims
        inst <- expectRight' =<< within (wait b)
        running w inst.irName >>= (@?= Just True)
        fakeFileOf w.wFake inst.irName "/work/f" >>= (@?= Just "work")
    claims.scLook w.wSid >>= (@?= ClaimFree)

cutShortTest :: Assertion
cutShortTest = withServers $ \w -> do
    g <- holdAt w.wSnapshots
    a <- async (tick w.wA)
    reached g
    cancel a
    letGo w.wSnapshots g
    stateOf w >>= (@?= Just SbRunning)
    running w (nameOf w) >>= (@?= Just False)
    inst <- expectRight' =<< within (ensureRunning w.wB w.wSid)
    running w inst.irName >>= (@?= Just True)
    fakeFileOf w.wFake inst.irName "/work/f" >>= (@?= Just "work")

stalledInSnapshotTest :: Assertion
stalledInSnapshotTest = withServers $ \w -> do
    g <- holdAt w.wSnapshots
    withAsync (tick w.wA) $ \a -> do
        reached g
        expireClaims w.wClaims
        inst <- expectRight' =<< within (ensureRunning w.wB w.wSid)
        void (fakeWrite w.wFake inst.irName "/work/new" "newer")
        letGo w.wSnapshots g
        wait a >>= (@?= [])
        running w inst.irName >>= (@?= Just True)
        fakeFileOf w.wFake inst.irName "/work/new" >>= (@?= Just "newer")
        (>>= (.recInstance)) <$> recordOf w.wB w.wSid >>= (@?= Just inst)
        stateOf w >>= (@?= Just SbRunning)

stalledBeforeRemoveTest :: Assertion
stalledBeforeRemoveTest = withServers $ \w -> do
    g <- holdAt w.wRemovals
    withAsync (tick w.wA) $ \a -> do
        reached g
        expireClaims w.wClaims
        -- B takes over; its own removal of what is left is not held
        letNext w.wRemovals
        inst <- expectRight' =<< within (ensureRunning w.wB w.wSid)
        inst.irName @?= nameOf w
        void (fakeWrite w.wFake inst.irName "/work/new" "newer")
        letGo w.wRemovals g
        void (wait a)
        running w inst.irName >>= (@?= Just True)
        fakeFileOf w.wFake inst.irName "/work/f" >>= (@?= Just "work")
        fakeFileOf w.wFake inst.irName "/work/new" >>= (@?= Just "newer")
        stateOf w >>= (@?= Just SbRunning)

earlierVersionTest :: Assertion
earlierVersionTest = withServers $ \w -> do
    g <- holdAt w.wSnapshots
    withAsync (tick w.wA) $ \a -> do
        reached g
        setTimer w 0
        letGo w.wSnapshots g
        wait a >>= (@?= [])
    fakeFileOf w.wFake (nameOf w) "/work/f" >>= (@?= Just "work")
    (>>= (.recInstance)) <$> recordOf w.wB w.wSid >>= (@?= Just (ref w))
    inst <- expectRight' =<< within (ensureRunning w.wB w.wSid)
    running w inst.irName >>= (@?= Just True)

failedSnapshotTest :: Assertion
failedSnapshotTest = withServers $ \w -> do
    atomically $ writeTVar w.wFailSnapshot True
    tick w.wA >>= (@?= [])
    stateOf w >>= (@?= Just SbStopped)
    events w >>= (@?= [("a", "stopped"), ("a", "failed")])
    inst <- expectRight' =<< within (ensureRunning w.wB w.wSid)
    fakeFileOf w.wFake inst.irName "/work/f" >>= (@?= Just "work")

sweepTest :: Assertion
sweepTest = withServers $ \w -> do
    claims <- maybe (assertFailure "claims") pure w.wStore.sstClaims
    -- an old container that no record names, of a session that B restores now
    now <- getCurrentTime
    Just r <- recordOf w.wB w.wSid
    w.wStore.sstPut w.wSid r{recState = SbNone, recInstance = Nothing}
    w.wStore.sstMade ("instance:" <> nameOf w) (addUTCTime (negate (orphanAge + 1)) now)
    claims.scTake w.wSid "b" 30 >>= (@?= Claimed)
    (.swRemoved) <$> sweepOrphans w.wA >>= (@?= [])
    claims.scDrop w.wSid "b"
    (.swRemoved) <$> sweepOrphans w.wA >>= (@?= [nameOf w])

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

data World = World
    { wStore :: SandboxStore
    , wClaims :: FakeClaims
    , wFake :: FakeSandbox
    , wA :: SandboxManager
    , wB :: SandboxManager
    , wSid :: SessionId
    , wSnapshots :: Gated
    , wRemovals :: Gated
    , wFailSnapshot :: TVar Bool
    , wEvents :: TVar [(Text, Text)]
    }

-- | A sandbox that ran on A, holds a file, and is idle now.
withServers :: (World -> IO a) -> IO a
withServers = withServersOn withFake

withFake :: (SandboxStore, FakeClaims) -> IO (SandboxStore, FakeClaims)
withFake (st, _) = withClaims st

withServersOn :: ((SandboxStore, FakeClaims) -> IO (SandboxStore, FakeClaims)) -> (World -> IO a) -> IO a
withServersOn = withServersSpec (spec IdleSnapshot)

withServersSpec :: SandboxSpec -> ((SandboxStore, FakeClaims) -> IO (SandboxStore, FakeClaims)) -> (World -> IO a) -> IO a
withServersSpec sp claiming k = do
    base <- mkMemorySandboxStore
    none <- FakeClaims <$> newTVarIO Map.empty
    (st, claims) <- claiming (base, none)
    fs <- fakeSandbox (SandboxHostId "here") "default"
    snaps <- newGated
    removals <- newGated
    failing <- newTVarIO False
    evs <- newTVarIO []
    let b0 = fs.fsBackend
        b =
            b0
                { sbSnapshot = \r kind name labels -> do
                    pass snaps
                    no <- readTVarIO failing
                    if no then pure (Left (SandboxFailed "snapshot" "no space")) else b0.sbSnapshot r kind name labels
                , sbRemoveStopped = \r -> pass removals >> b0.sbRemoveStopped r
                }
        server name = do
            mgr <- newSandboxManager defaultSandboxConfig (singleHost b) st
            setSandboxEmitter mgr (\ev -> atomically $ modifyTVar' evs ((name, ev.sevKind) :))
            pure mgr
    a <- server "a"
    other <- server "b"
    sid <- SessionId <$> UUIDv4.nextRandom
    _ <- createRecord a sid sp False
    inst <- expectRight' =<< ensureRunning a sid
    void (fakeWrite fs inst.irName "/work/f" "work")
    armIdle a sid
    atomically $ writeTVar evs []
    k (World st claims fs a other sid snaps removals failing evs)

spec :: IdleThen -> SandboxSpec
spec t = (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just t}

tick :: SandboxManager -> IO [SessionId]
tick mgr = idleTick mgr (\_ _ -> pure (Just 1))

-- | Written as a server of an earlier version does.
setTimer :: World -> Double -> IO ()
setTimer w by = do
    now <- getCurrentTime
    w.wStore.sstGet w.wSid >>= mapM_ (\r -> w.wStore.sstPut w.wSid r{recLastRunEnded = Just (addUTCTime (realToFrac by) now)})

stateOf :: World -> IO (Maybe SandboxState)
stateOf w = fmap (.recState) <$> recordOf w.wB w.wSid

snapshotCount :: World -> IO Int
snapshotCount w = (\rows images -> max (length rows) (Map.size images)) <$> w.wStore.sstSnapshots <*> readTVarIO w.wFake.fsSnapshots

events :: World -> IO [(Text, Text)]
events w = reverse <$> readTVarIO w.wEvents

nameOf :: World -> Text
nameOf w = let SessionId u = w.wSid in "agents-" <> UUID.toText u

ref :: World -> InstanceRef
ref w = InstanceRef "fake" (SandboxHostId "here") (nameOf w)

running :: World -> Text -> IO (Maybe Bool)
running w name = fmap (.fbRunning) . Map.lookup name <$> readTVarIO w.wFake.fsInstances

expectRight' :: (Show e) => Either e a -> IO a
expectRight' = either (assertFailure . show) pure

within :: IO a -> IO a
within io = timeout 10000000 io >>= maybe (assertFailure "it still waits") pure

waitUntil :: IO Bool -> IO ()
waitUntil cond = within go
  where
    go = cond >>= \ok -> unless ok (threadDelay 5000 >> go)

-- | A step of the backend that a test may stop at.
data Gated = Gated
    { gReached :: TVar Int
    , gHeld :: TVar (Maybe Gate)
    , gFree :: TVar Int
    -- ^ How many may pass while it is held.
    }

data Gate = Gate {gateReached :: MVar (), gateOpen :: MVar ()}

newGated :: IO Gated
newGated = Gated <$> newTVarIO 0 <*> newTVarIO Nothing <*> newTVarIO 0

holdAt :: Gated -> IO Gate
holdAt g = do
    gate <- Gate <$> newEmptyMVar <*> newEmptyMVar
    atomically $ writeTVar g.gHeld (Just gate)
    pure gate

reached :: Gate -> IO ()
reached = within . readMVar . (.gateReached)

letNext :: Gated -> IO ()
letNext g = atomically $ modifyTVar' g.gFree (+ 1)

letGo :: Gated -> Gate -> IO ()
letGo g gate = atomically (writeTVar g.gHeld Nothing) >> putMVar gate.gateOpen ()

pass :: Gated -> IO ()
pass g = do
    held <- atomically $ do
        modifyTVar' g.gReached (+ 1)
        free <- readTVar g.gFree
        if free > 0 then Nothing <$ writeTVar g.gFree (free - 1) else readTVar g.gHeld
    case held of
        Nothing -> pure ()
        Just gate -> tryPutMVar gate.gateReached () >> readMVar gate.gateOpen

-- | Who holds which sandbox, and whether the claim still lasts.
newtype FakeClaims = FakeClaims (TVar (Map.Map SessionId (Text, Bool)))

-- | Every claim's time is over: its holders are dead, or stalled and will not renew in time.
expireClaims :: FakeClaims -> IO ()
expireClaims (FakeClaims v) = atomically $ modifyTVar' v (Map.map (False <$))

{- | Claims on a store in memory. One that 'expireClaims' ended is not renewed
by its holder's loop, unlike the database's, so that a test has the time to
take it.
-}
withClaims :: SandboxStore -> IO (SandboxStore, FakeClaims)
withClaims st = do
    v <- newTVarIO Map.empty
    lock <- newMVar ()
    let mine sid token = maybe False ((== token) . fst) . Map.lookup sid
        claims =
            SandboxClaims
                { scTake = \sid token _ -> atomically $ do
                    m <- readTVar v
                    case Map.lookup sid m of
                        Just (_, True) -> pure NotClaimed
                        old -> (if isJust old then ClaimedAfter else Claimed) <$ writeTVar v (Map.insert sid (token, True) m)
                , scRenew = \sid token ttl -> atomically $ do
                    m <- readTVar v
                    let ok = mine sid token m
                    if ok && ttl <= 0 then writeTVar v (Map.insert sid (token, False) m) else pure ()
                    pure ok
                , scDrop = \sid token -> atomically $ modifyTVar' v (\m -> if mine sid token m then Map.delete sid m else m)
                , scLook = \sid -> maybe ClaimFree (\(_, lasts) -> if lasts then ClaimHeld else ClaimLeft) . Map.lookup sid <$> readTVarIO v
                , scPut = \sid token expected r -> withMVar lock $ \_ -> do
                    held <- mine sid token <$> readTVarIO v
                    cur <- st.sstGet sid
                    if held && isJust cur && maybe True ((== cur) . Just) expected then True <$ st.sstPut sid r else pure False
                }
    pure (st{sstClaims = Just claims}, FakeClaims v)
