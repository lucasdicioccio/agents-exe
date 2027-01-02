{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Count what the containers of sessions cost, and report it to the sessions'
budgets ("System.Agents.SessionSandbox.Meter" has the arithmetic,
"System.Agents.Budget.Container" the budgets).

Only for a session whose agent's @budget.report.container@ asks for it. A meter
belongs to the session that holds the container: one that shares it, such as a
helper, has none, so the container is counted once.

The sandbox manager calls 'observe' after each change of a record. What is
counted is stored at once, and is sent by 'flush', outside the sandbox's lock:
when a run ended, when the container stopped, when the session is deleted, and
by 'tick' at least once an hour.
-}
module System.Agents.SessionSandbox.Metering (
    Metering (..),
    newMetering,
    observe,
    observeStart,
    endFirst,
    close,
    askFlush,
    flush,
    flushAsked,
    flushSeconds,
    tick,
    sendAgain,
    waiting,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, catch, fromException, throwIO)
import Control.Monad (forM, forM_, unless, void, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import System.Timeout (timeout)

import System.Agents.Budget.Container
import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Meter
import System.Agents.SessionSandbox.Spec (SandboxSpec (..))
import System.Agents.SessionSandbox.Store

data Metering = Metering
    { mgStore :: SandboxStore
    , mgHost :: SandboxHostId
    , mgBackend :: Maybe SandboxBackend
    , mgSizes :: TVar (Map.Map Text ([ImageLayer], Maybe Integer))
    -- ^ The layers of snapshots, and what each adds to its first image: they never change.
    , mgAsked :: TVar (Set.Set SessionId)
    , mgFlushing :: MVar ()
    }

newMetering :: SandboxStore -> SandboxHosts -> IO Metering
newMetering st hosts = Metering st hosts.shLocal (hosts.shBackend hosts.shLocal) <$> newTVarIO Map.empty <*> newTVarIO Set.empty <*> newMVar ()

sidText :: SessionId -> Text
sidText (SessionId u) = UUID.toText u

-- | Nothing that goes wrong here may harm the sandbox.
quietly :: IO () -> IO ()
quietly io = io `catch` \(e :: SomeException) -> case fromException e of
    Just (async :: SomeAsyncException) -> throwIO async
    Nothing -> pure ()

-------------------------------------------------------------------------------
-- Counting
-------------------------------------------------------------------------------

-- | Look at the container and the snapshots of a session, whose record is this now.
observe :: Metering -> SessionId -> SandboxRecord -> IO ()
observe = observeAs False

-- | 'observe' for a container that was started just now: it is counted from its start.
observeStart :: Metering -> SessionId -> SandboxRecord -> IO ()
observeStart = observeAs True

observeAs :: Bool -> Metering -> SessionId -> SandboxRecord -> IO ()
observeAs starting mg sid r = when (isNothing r.recSharedFrom && r.recHost == mg.mgHost) $ quietly $ do
    before <- mg.mgStore.sstMeter sid id
    pays <- payerOf (sidText sid) r.recSpec.specImage
    let counting = (.mtPayer) <$> (if maybe False (.mtOver) before then Nothing else before)
        wanted = case pays of
            -- a budget that the session brought stays its own: it is leaving the memory just now
            Pays p | Just known <- counting, known.pyBrought, not p.pyBrought -> Just known
            Pays p -> Just p
            PaysNothing -> Nothing
            PaysUnknown -> counting
    case (before, wanted) of
        (Nothing, Nothing) -> pure ()
        (Just m, Nothing) -> unless m.mtOver $ do
            look <- lookAt m.mtInstance
            now <- getCurrentTime
            void $ mg.mgStore.sstMeter sid (fmap (ended now . look now))
            askFlush mg sid
        (_, Just payer) -> do
            let seen = before >>= (.mtInstance)
                current = (.irName) <$> r.recInstance
            old <- if isJust seen && seen /= current then lookAt seen else pure (const id)
            new <- lookAt current
            level <- if isNothing payer.pyDisk then pure Nothing else diskLevel mg sid r
            ran <- if starting then maybe (pure RanNever) ranAt current else pure RanNever
            now <- getCurrentTime
            key <- newKey sid
            let fresh = newMeter (hostIdText mg.mgHost) payer (case ran of RanSince s -> min now s; _ -> now)
                step = \case
                    Nothing -> counted fresh
                    Just m
                        -- it ended before, or was not wanted for a while: that time stays uncounted
                        | m.mtOver -> counted m{mtOver = False, mtPayer = payer, mtCounted = max m.mtCounted fresh.mtCounted, mtDiskSince = now}
                        | samePayer m.mtPayer payer -> (counted m){mtPayer = payer}
                        -- what was counted so far is for the one that paid until now
                        | otherwise -> withDisk now level (seal key m.mtPayer.pyBucket now (const True) (counted m)){mtPayer = payer}
                counted m =
                    let m' = withDisk now level (new now (old now m))
                     in -- a container that the record does not name any more is about to go
                        if isNothing current then m'{mtRunning = False, mtInstance = Nothing} else m'
            after <- mg.mgStore.sstMeter sid (Just . step)
            forM_ after $ \m -> do
                when (m.mtRunning && payer.pyBrought) $ holdBudget (sidText sid)
                when (maybe False (.mtRunning) before && not m.mtRunning) $ askFlush mg sid
  where
    ranAt name = maybe (pure RanUnknown) (\b -> b.sbRanAt (InstanceRef b.sbName b.sbHost name)) mg.mgBackend
    lookAt = \case
        Nothing -> pure (const id)
        Just name -> (\ran now -> observed now name ran) <$> ranAt name
    samePayer :: Payer -> Payer -> Bool
    samePayer a b = (a.pyBucket, a.pyBrought, a.pyClass) == (b.pyBucket, b.pyBrought, b.pyClass)

{- | The bytes of the layers that the session's own snapshots hold, each layer
once, without those of the image it started from. Never more than what the
snapshots add to that image one by one, which is known even when the image was
replaced since. 'Nothing' when podman does not say.
-}
diskLevel :: Metering -> SessionId -> SandboxRecord -> IO (Maybe Integer)
diskLevel mg sid r = case mg.mgBackend of
    Nothing -> pure Nothing
    Just b -> do
        rows <- filter (\s -> s.snapSession == sid && s.snapHost == mg.mgHost) <$> mg.mgStore.sstSnapshots
        if null rows
            then pure (Just 0)
            else do
                sizes <- forM (sortOn (.snapCreatedAt) rows) (sizeOf b)
                base <- fromMaybe [] <$> b.sbImageLayers r.recSpec.specImage
                pure $ do
                    known <- sequence sizes
                    let held = Set.fromList (concatMap fst known) `Set.difference` Set.fromList base
                        distinct = sum (map (.ilBytes) (Set.toList held))
                    pure (maybe distinct (min distinct . sum) (mapM snd known))
  where
    sizeOf :: SandboxBackend -> SnapshotRow -> IO (Maybe ([ImageLayer], Maybe Integer))
    sizeOf b s =
        Map.lookup s.snapRef <$> readTVarIO mg.mgSizes >>= \case
            Just known -> pure (Just known)
            Nothing ->
                b.sbImageLayers s.snapRef >>= \case
                    Just layers -> do
                        adds <- b.sbSnapshotAdds (SnapshotRef s.snapBackend s.snapHost s.snapRef) r.recSpec
                        atomically $ modifyTVar' mg.mgSizes (Map.insert s.snapRef (layers, adds))
                        pure (Just (layers, adds))
                    Nothing -> do
                        there <- b.sbSnapshotExists (SnapshotRef s.snapBackend s.snapHost s.snapRef)
                        pure (if there then Nothing else Just ([], Just 0))

{- | Before a container is removed: when its time is counted and it still runs,
stop it and look when it ended, which nobody can tell after the removal. This
record is the one that still names it.
-}
endFirst :: Metering -> SessionId -> SandboxRecord -> IO (Either SandboxError ()) -> IO ()
endFirst mg sid r stop = do
    found <- newIORef False
    quietly $ mg.mgStore.sstMeter sid id >>= writeIORef found . maybe False (.mtRunning)
    readIORef found >>= \running -> when running $ stop >> observe mg sid r

{- | The container and the snapshots of a deleted session are gone, or go now.
What was counted is still reported.
-}
close :: Metering -> SessionId -> IO ()
close mg sid = quietly $ do
    now <- getCurrentTime
    m <- mg.mgStore.sstMeter sid (fmap (\m -> if m.mtOver then m else ended now m))
    when (isJust m) $ askFlush mg sid

-------------------------------------------------------------------------------
-- Reporting
-------------------------------------------------------------------------------

-- | Have what was counted for this session sent soon.
askFlush :: Metering -> SessionId -> IO ()
askFlush mg sid = atomically $ modifyTVar' mg.mgAsked (Set.insert sid)

newKey :: SessionId -> IO Text
newKey sid = (\u -> "container:" <> sidText sid <> ":" <> UUID.toText u) <$> UUIDv4.nextRandom

{- | Report what was counted for a session. A report that buckette did not
answer stays in the meter, and is sent again with its key.
-}
flush :: Metering -> SessionId -> IO ()
flush mg sid = withMVar mg.mgFlushing $ \() -> quietly (go (4 :: Int))
  where
    key = sidText sid
    change = mg.mgStore.sstMeter sid
    go n =
        change id >>= \case
            Just m | n > 0, not (foreignTo m) -> do
                let brought = maybe m.mtPayer.pyBrought (.baBrought) m.mtBatch
                    bucket = maybe m.mtPayer.pyBucket (.baBucket) m.mtBatch
                wayFor key brought bucket >>= \case
                    NoWay -> nowhere m
                    Way env now'
                        -- the session has another budget since, and the key of the first one is gone
                        | Just b <- m.mtBatch, b.baBucket /= now' -> drop' b "the session has another budget now" >> go (n - 1)
                        | otherwise -> do
                            known <- if isJust m.mtBatch then pure (const True) else knownDimensions env now' m.mtPayer
                            fresh <- newKey sid
                            now <- getCurrentTime
                            change (fmap (seal fresh now' now known)) >>= \sealed -> case sealed >>= (.mtBatch) of
                                Nothing -> finish
                                Just b
                                    | diffUTCTime now b.baSince > sixDays -> drop' b "it waited for six days" >> go (n - 1)
                                    | otherwise ->
                                        send env key b >>= \case
                                            Delivered -> getCurrentTime >>= \t -> change (fmap (cleared t b.baKey)) >> go (n - 1)
                                            NeverTaken why -> drop' b why >> go (n - 1)
                                            NoAnswer -> pure ()
                                            NotTaken -> do
                                                -- one of an earlier time may have been taken then
                                                when (b.baKey == fresh) $ void $ change (fmap (unseal fresh))
                                                change id >>= mapM_ nowhere
            _ -> pure ()
    foreignTo :: Meter -> Bool
    foreignTo m = m.mtHost /= hostIdText mg.mgHost
    sixDays = 6 * 86400

    drop' :: Batch -> Text -> IO ()
    drop' b why = do
        traceLost key b.baBucket b.baAmounts why
        now <- getCurrentTime
        void $ change (fmap (cleared now b.baKey))

    -- It waits in the meter for a key. After a deletion none can come, unless
    -- another server of the store has it.
    nowhere :: Meter -> IO ()
    nowhere m = do
        gone <- isNothing <$> mg.mgStore.sstGet sid
        now <- getCurrentTime
        when (m.mtOver && gone && ((m.mtPayer.pyBrought && isNothing mg.mgStore.sstClaims) || diffUTCTime now m.mtReported > sixDays)) $ do
            let left = seal "" m.mtPayer.pyBucket now (const True) (maybe m (\b -> unseal b.baKey m) m.mtBatch)
            forM_ left.mtBatch $ \b -> traceLost key b.baBucket b.baAmounts "the session was deleted, and its budget has no key"
            void $ change (const Nothing)
        unless m.mtRunning $ releaseBudget key

    finish =
        change (\case Just m | m.mtOver, owesNothing m -> Nothing; x -> x) >>= \left ->
            unless (maybe False (.mtRunning) left) $ releaseBudget key

-- | Wait until somebody asked ('askFlush'), then send for those.
flushAsked :: Metering -> IO ()
flushAsked mg = do
    sids <- atomically $ do
        asked <- readTVar mg.mgAsked
        check (not (Set.null asked))
        asked <$ writeTVar mg.mgAsked Set.empty
    forM_ (Set.toList sids) (flush mg)

local :: Metering -> IO [(SessionId, Meter)]
local mg = filter ((== hostIdText mg.mgHost) . (.mtHost) . snd) <$> mg.mgStore.sstMeters

{- | At the end of a server or a run, within so many seconds: what containers
used, and everything of a session that is gone. The rest stays in the store.
-}
flushSeconds :: Metering -> Int -> IO ()
flushSeconds mg bound = void $ timeout (bound * 1000000) $ quietly $ do
    rows <- local mg
    forM_ [sid | (sid, m) <- rows, m.mtSeconds > 0 || isJust m.mtBatch || m.mtOver] (flush mg)

{- | Now and then, for every meter of this host: look at the container, so that
little is lost if it is gone at the next look, and report at least once an hour.
-}
tick :: Metering -> IO ()
tick mg = quietly $ do
    rows <- local mg
    forM_ rows $ \(sid, m) -> do
        unless m.mtOver $
            mg.mgStore.sstGet sid >>= \case
                Just r -> observe mg sid r
                Nothing -> do
                    recorded <- mg.mgStore.sstSessions
                    unless (Set.member sid recorded) (close mg sid)
        now <- getCurrentTime
        when (isJust m.mtBatch || m.mtOver || diffUTCTime now m.mtReported >= 3600) $ flush mg sid

-- | Send the reports again that got no answer.
sendAgain :: Metering -> IO ()
sendAgain mg = quietly $ local mg >>= \rows -> forM_ [sid | (sid, m) <- rows, isJust m.mtBatch || m.mtOver] (flush mg)

-- | What was counted for a session and is not reported yet: seconds and gigabyte-hours.
waiting :: Metering -> SessionId -> IO (Maybe (Double, Double))
waiting mg sid = fmap total <$> mg.mgStore.sstMeter sid id
  where
    total :: Meter -> (Double, Double)
    total m = (m.mtSeconds + maybe 0 (.baSeconds) m.mtBatch, m.mtGbHours + maybe 0 (.baGbHours) m.mtBatch)
