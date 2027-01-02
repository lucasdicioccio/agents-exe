{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | An in-memory 'Ledger' for tests (@todos/buckette-integration.md@ slice 2):
buckets with @Locking@ and @Reporting@ dimensions, constant class floors,
a key's class list, reservations with transaction ids, idempotent consumes,
and switches to make it unreachable or to answer a configured ETA. Every
request is logged so a test can look at what was asked.
-}
module System.Agents.Budget.Memory (
    MemoryLedger (..),
    MemBucket (..),
    MemDimension (..),
    MemHold (..),
    MemCall (..),
    newMemoryLedger,
    memBucket,
    addBucket,
    setUnreachable,
    setKeyClasses,
    credit,
    readBucket,
    calls,
    activeHolds,
    scopedLedger,
) where

import Control.Concurrent.STM
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

import System.Agents.Budget.Ledger
import System.Agents.Budget.Types (Amounts, Dimension)

data MemDimension = MemDimension
    { mdCurrent :: Double
    , mdReserved :: Double
    , mdLocking :: Bool
    }
    deriving (Show, Eq)

data MemHold = MemHold
    { mhAmounts :: Amounts
    , mhClass :: Maybe Text
    , mhExpiresAt :: Maybe UTCTime
    , mhMetadata :: Metadata
    , mhStatus :: Text
    , mhTransactionId :: Maybe Text
    }
    deriving (Show, Eq)

data MemBucket = MemBucket
    { mbDimensions :: Map Dimension MemDimension
    , mbFloors :: Map Text Amounts
    -- ^ Declared classes and their constant floors ('Map.empty' for @{}@).
    , mbDefaultClass :: Maybe Text
    , mbEta :: Maybe Eta
    -- ^ What a shortfall answers as its ETA.
    , mbHolds :: Map ReservationId MemHold
    , mbHasSchedule :: Bool
    , mbHasPolicy :: Bool
    , mbParent :: Maybe BucketId
    -- ^ The bucket it was split from.
    , mbStatus :: Text
    -- ^ @Active@, or @Archived@ once reclaimed.
    }
    deriving (Show, Eq)

-- | A bucket with these dimensions: @(name, (amount, locking))@.
memBucket :: [(Dimension, (Double, Bool))] -> MemBucket
memBucket dims =
    MemBucket
        { mbDimensions = Map.fromList [(d, MemDimension a 0 l) | (d, (a, l)) <- dims]
        , mbFloors = Map.empty
        , mbDefaultClass = Nothing
        , mbEta = Nothing
        , mbHolds = Map.empty
        , mbHasSchedule = False
        , mbHasPolicy = True
        , mbParent = Nothing
        , mbStatus = "Active"
        }

-- | One request the ledger received.
data MemCall
    = CallConsume BucketId ConsumeRequest
    | CallCheck BucketId ConsumeRequest
    | CallReserve BucketId ReserveRequest
    | CallGrow BucketId ReservationId Amounts
    | CallRefresh BucketId ReservationId
    | CallCommit BucketId ReservationId Amounts Metadata
    | CallRelease BucketId ReservationId
    | CallEta BucketId Amounts (Maybe Text)
    | CallSplit BucketId SplitRequest
    | CallReclaim BucketId
    | CallMintKey BucketId
    -- ^ A key confined to this bucket ('lgScoped').
    | CallScoped BucketId MemCall
    -- ^ A request made with a key confined to this bucket.
    | CallRequest Text Text (Maybe Aeson.Value)
    deriving (Show, Eq)

data MemoryLedger = MemoryLedger
    { mlLedger :: Ledger
    , mlBuckets :: TVar (Map BucketId MemBucket)
    , mlUnreachable :: TVar Bool
    , mlKeyClasses :: TVar [Text]
    , mlCalls :: TVar [MemCall]
    , mlConsumeKeys :: TVar (Map Text ConsumeOutcome)
    , mlTxnIds :: TVar (Set.Set Text)
    , mlCounter :: TVar Int
    , mlSplitKeys :: TVar (Map Text BucketId)
    -- ^ The child of each split idempotency key.
    , mlConfigs :: TVar (Map BucketId Aeson.Value)
    -- ^ What @budget init@ wrote (class configs, keys), for tests.
    }

newMemoryLedger :: IO MemoryLedger
newMemoryLedger = do
    buckets <- newTVarIO Map.empty
    unreachable <- newTVarIO False
    keyClasses <- newTVarIO []
    callLog <- newTVarIO []
    keys <- newTVarIO Map.empty
    txns <- newTVarIO Set.empty
    counter <- newTVarIO 0
    splits <- newTVarIO Map.empty
    configs <- newTVarIO Map.empty
    let m = MemoryLedger undefinedLedger buckets unreachable keyClasses callLog keys txns counter splits configs
    pure m{mlLedger = mkLedger m}
  where
    undefinedLedger = error "MemoryLedger: ledger used before it was built"

addBucket :: MemoryLedger -> BucketId -> MemBucket -> IO ()
addBucket m b mb = atomically $ modifyTVar' m.mlBuckets (Map.insert b mb)

setUnreachable :: MemoryLedger -> Bool -> IO ()
setUnreachable m = atomically . writeTVar m.mlUnreachable

-- | The classes the key may name (empty: all).
setKeyClasses :: MemoryLedger -> [Text] -> IO ()
setKeyClasses m = atomically . writeTVar m.mlKeyClasses

-- | Add to a dimension's balance (a refill).
credit :: MemoryLedger -> BucketId -> Dimension -> Double -> IO ()
credit m b d x = atomically $ modifyTVar' m.mlBuckets (Map.adjust (\mb -> mb{mbDimensions = Map.adjust (\md -> md{mdCurrent = md.mdCurrent + x}) d mb.mbDimensions}) b)

readBucket :: MemoryLedger -> BucketId -> IO (Maybe MemBucket)
readBucket m b = Map.lookup b <$> readTVarIO m.mlBuckets

-- | The requests received, oldest first.
calls :: MemoryLedger -> IO [MemCall]
calls m = reverse <$> readTVarIO m.mlCalls

activeHolds :: MemoryLedger -> BucketId -> IO (Map ReservationId MemHold)
activeHolds m b = maybe Map.empty (Map.filter ((== "active") . (.mhStatus)) . (.mbHolds)) <$> readBucket m b

mkLedger :: MemoryLedger -> Ledger
mkLedger m =
    Ledger
        { lgHealth = guarded (pure (Right ()))
        , lgWhoAmI = guarded (pure (Right (KeyInfo "memory" ["ScopeConsume", "ScopeRead"] [])))
        , lgBucket = \b -> guarded $ atomically $ withBucket b $ \mb -> pure (Right (bucketInfo b mb))
        , lgCheck = \b r -> guarded $ do
            logCall (CallCheck b r)
            atomically $ withBucket b $ \mb -> do
                cls <- resolveClass mb r.crqClass
                pure $ cls >>= \c -> Right (fst (consumeOn mb c r))
        , lgConsume = \b r -> guarded $ do
            logCall (CallConsume b r)
            atomically $ do
                known <- maybe (pure Nothing) (\k -> Map.lookup k <$> readTVar m.mlConsumeKeys) r.crqIdempotencyKey
                case known of
                    Just o -> pure (Right o)
                    Nothing -> withBucket b $ \mb -> do
                        cls <- resolveClass mb r.crqClass
                        case cls of
                            Left e -> pure (Left e)
                            Right c -> do
                                let (o, mb') = consumeOn mb c r
                                modifyTVar' m.mlBuckets (Map.insert b mb')
                                mapM_ (\k -> modifyTVar' m.mlConsumeKeys (Map.insert k o)) r.crqIdempotencyKey
                                pure (Right o)
        , lgReserve = \b r -> guarded $ do
            logCall (CallReserve b r)
            atomically $ withBucket b $ \mb -> do
                used <- maybe (pure False) (\t -> Set.member t <$> readTVar m.mlTxnIds) r.rrqTransactionId
                cls <- resolveClass mb r.rrqClass
                case cls of
                    Left e -> pure (Left e)
                    Right _ | used -> pure (Left LedgerTransactionUsed)
                    Right c -> case shortOf mb c r.rrqAmounts of
                        Just sf -> pure (Right (ReserveRefused sf))
                        Nothing -> do
                            rid <- nextId
                            mapM_ (modifyTVar' m.mlTxnIds . Set.insert) r.rrqTransactionId
                            let hold = MemHold r.rrqAmounts c (Just r.rrqExpiresAt) r.rrqMetadata "active" r.rrqTransactionId
                            modifyTVar' m.mlBuckets (Map.insert b (addReserved r.rrqAmounts mb){mbHolds = Map.insert rid hold mb.mbHolds})
                            pure (Right (Reserved (Reservation rid r.rrqAmounts (Just r.rrqExpiresAt) r.rrqTransactionId)))
        , lgGrow = \b rid amounts txn -> guarded $ do
            logCall (CallGrow b rid amounts)
            atomically $ withBucket b $ \mb -> do
                used <- maybe (pure False) (\t -> Set.member t <$> readTVar m.mlTxnIds) txn
                case Map.lookup rid mb.mbHolds of
                    Just h
                        | h.mhStatus == "active" ->
                            if used
                                then pure (Left LedgerTransactionUsed)
                                else case shortOf mb h.mhClass amounts of
                                    Just sf -> pure (Right (ReserveRefused sf))
                                    Nothing -> do
                                        mapM_ (modifyTVar' m.mlTxnIds . Set.insert) txn
                                        let h' = h{mhAmounts = Map.unionWith (+) h.mhAmounts amounts}
                                        modifyTVar' m.mlBuckets (Map.insert b (addReserved amounts mb){mbHolds = Map.insert rid h' mb.mbHolds})
                                        pure (Right (Reserved (Reservation rid h'.mhAmounts h.mhExpiresAt h.mhTransactionId)))
                    _ -> pure (Left (LedgerRequestError 400 "invalid_operation" "reservation is not active"))
        , lgRefresh = \b rid at -> guarded $ do
            logCall (CallRefresh b rid)
            atomically $ withBucket b $ \mb -> case Map.lookup rid mb.mbHolds of
                Just h | h.mhStatus == "active" -> do
                    modifyTVar' m.mlBuckets (Map.insert b mb{mbHolds = Map.insert rid h{mhExpiresAt = Just at} mb.mbHolds})
                    pure (Right (Reservation rid h.mhAmounts (Just at) h.mhTransactionId))
                _ -> pure (Left (LedgerRequestError 400 "invalid_operation" "reservation is not active"))
        , lgCommit = \b rid amounts meta -> guarded $ do
            logCall (CallCommit b rid amounts meta)
            atomically $ withBucket b $ \mb -> case Map.lookup rid mb.mbHolds of
                Just h
                    | h.mhStatus == "active"
                    , and [Map.member d h.mhAmounts && x >= 0 && x <= Map.findWithDefault 0 d h.mhAmounts | (d, x) <- Map.toList amounts] -> do
                        let committed = Map.union amounts h.mhAmounts
                            dims' =
                                Map.mapWithKey
                                    ( \d md ->
                                        md
                                            { mdReserved = md.mdReserved - Map.findWithDefault 0 d h.mhAmounts
                                            , mdCurrent = md.mdCurrent - Map.findWithDefault 0 d committed
                                            }
                                    )
                                    mb.mbDimensions
                        modifyTVar' m.mlBuckets (Map.insert b mb{mbDimensions = dims', mbHolds = Map.insert rid h{mhStatus = "committed"} mb.mbHolds})
                        pure (Right ())
                    | h.mhStatus == "active" -> pure (Left (LedgerRequestError 400 "InvalidOperation" "commit amount out of the hold"))
                _ -> pure (Left (LedgerRequestError 400 "invalid_operation" "reservation is not active"))
        , lgRelease = \b rid -> guarded $ do
            logCall (CallRelease b rid)
            atomically $ withBucket b $ \mb -> case Map.lookup rid mb.mbHolds of
                Just h | h.mhStatus == "active" -> do
                    let dims' = Map.mapWithKey (\d md -> md{mdReserved = md.mdReserved - Map.findWithDefault 0 d h.mhAmounts}) mb.mbDimensions
                    modifyTVar' m.mlBuckets (Map.insert b mb{mbDimensions = dims', mbHolds = Map.insert rid h{mhStatus = "released"} mb.mbHolds})
                    pure (Right ())
                _ -> pure (Left (LedgerRequestError 400 "invalid_operation" "reservation is not active"))
        , lgHoldStatus = \b rid -> guarded $ atomically $ withBucket b $ \mb ->
            pure (maybe (Left (LedgerConfigError "not_found" "no such reservation")) (Right . (.mhStatus)) (Map.lookup rid mb.mbHolds))
        , lgEta = \b amounts cls -> guarded $ do
            logCall (CallEta b amounts cls)
            atomically $ withBucket b $ \mb -> do
                c <- resolveClass mb cls
                pure $ c >>= \c' -> Right $ case shortOf mb c' amounts of
                    Nothing -> EtaAt 0
                    Just _ -> fromMaybe (EtaUnknown "NoSchedule") mb.mbEta
        , lgActiveHolds = \b (k, v) -> guarded $ atomically $ withBucket b $ \mb ->
            pure . Right $
                [ Reservation rid h.mhAmounts h.mhExpiresAt h.mhTransactionId
                | (rid, h) <- Map.toList mb.mbHolds
                , h.mhStatus == "active"
                , KeyMap.lookup (fromTextKey k) h.mhMetadata == Just (Aeson.String v)
                ]
        , lgSplit = \b r -> guarded $ do
            logCall (CallSplit b r)
            atomically $ do
                known <- maybe (pure Nothing) (\k -> Map.lookup k <$> readTVar m.mlSplitKeys) r.spqIdempotencyKey
                case known of
                    Just child -> pure (Right child)
                    Nothing -> withBucket b $ \mb -> do
                        allowed <- readTVar m.mlKeyClasses
                        let short =
                                [ d
                                | (d, x) <- Map.toList r.spqAllocation
                                , maybe True (\md -> md.mdCurrent - md.mdReserved < x) (Map.lookup d mb.mbDimensions)
                                ]
                        if
                            | not (null allowed) -> pure (Left (LedgerConfigError "class_limited_key" "a class-limited key cannot split"))
                            | mb.mbStatus /= "Active" -> pure (Left (LedgerConfigError "bucket_not_active" b))
                            | not (null short) -> pure (Left (LedgerRequestError 409 "insufficient_resources" (Text.intercalate ", " short)))
                            | otherwise -> do
                                n <- nextCounter
                                let child = b <> "-child-" <> Text.pack (show n)
                                    dims = Map.fromList [(d, MemDimension x 0 (maybe True (.mdLocking) (Map.lookup d mb.mbDimensions))) | (d, x) <- Map.toList r.spqAllocation]
                                    parent' = mb{mbDimensions = Map.mapWithKey (\d md -> md{mdCurrent = md.mdCurrent - Map.findWithDefault 0 d r.spqAllocation}) mb.mbDimensions}
                                modifyTVar' m.mlBuckets (Map.insert b parent' . Map.insert child (memBucket []){mbDimensions = dims, mbParent = Just b})
                                mapM_ (\k -> modifyTVar' m.mlSplitKeys (Map.insert k child)) r.spqIdempotencyKey
                                pure (Right child)
        , lgReclaim = \b -> guarded $ do
            logCall (CallReclaim b)
            atomically $ withBucket b $ \mb -> case mb.mbParent of
                _ | mb.mbStatus /= "Active" -> pure (Left (LedgerConfigError "bucket_not_active" b))
                Nothing -> pure (Left (LedgerRequestError 403 "forbidden" "a top-level bucket"))
                Just parent -> do
                    let back = Map.map (\md -> if md.mdLocking then md.mdCurrent else 0) mb.mbDimensions
                    modifyTVar' m.mlBuckets $
                        Map.adjust (\p -> p{mbDimensions = Map.mapWithKey (\d md -> md{mdCurrent = md.mdCurrent + Map.findWithDefault 0 d back}) p.mbDimensions}) parent
                            . Map.insert b mb{mbStatus = "Archived", mbHolds = Map.map (\h -> if h.mhStatus == "active" then h{mhStatus = "voided"} else h) mb.mbHolds, mbDimensions = Map.map (\md -> md{mdCurrent = if md.mdLocking then 0 else md.mdCurrent, mdReserved = 0}) mb.mbDimensions}
                    pure (Right ())
        , lgScoped = \b _ _ -> guarded $ do
            logCall (CallMintKey b)
            pure (Right (scopedLedger b (mkLedger m)))
        , lgRequest = \method path body -> guarded $ do
            logCall (CallRequest method path body)
            memRequest m method path body
        }
  where
    nextCounter = do
        n <- readTVar m.mlCounter
        writeTVar m.mlCounter (n + 1)
        pure (n + 1)
    fromTextKey = Key.fromText
    guarded act = do
        down <- readTVarIO m.mlUnreachable
        if down then pure (Left (LedgerUnreachable "memory ledger switched off")) else act
    logCall c = atomically $ modifyTVar' m.mlCalls (c :)
    nextId = do
        n <- readTVar m.mlCounter
        writeTVar m.mlCounter (n + 1)
        pure ("res-" <> Text.pack (show (n + 1)))
    withBucket :: BucketId -> (MemBucket -> STM (Either LedgerError a)) -> STM (Either LedgerError a)
    withBucket b k = Map.lookup b <$> readTVar m.mlBuckets >>= maybe (pure (Left (LedgerConfigError "not_found" ("bucket " <> b <> " not found")))) k
    -- The key's list first (class_not_allowed, class_required), then the bucket's (unknown_class, default_class).
    resolveClass :: MemBucket -> Maybe Text -> STM (Either LedgerError (Maybe Text))
    resolveClass mb named = do
        allowed <- readTVar m.mlKeyClasses
        pure $ case named of
            Just c
                | not (null allowed) && c `notElem` allowed -> Left (LedgerConfigError "class_not_allowed" c)
                | not (Map.member c mb.mbFloors) -> Left (LedgerConfigError "unknown_class" c)
                | otherwise -> Right (Just c)
            Nothing -> case allowed of
                [one] -> if Map.member one mb.mbFloors then Right (Just one) else Left (LedgerConfigError "unknown_class" one)
                (_ : _ : _) -> Left (LedgerConfigError "class_required" "")
                [] -> Right mb.mbDefaultClass

bucketInfo :: BucketId -> MemBucket -> BucketInfo
bucketInfo b mb =
    BucketInfo
        { biId = b
        , biStatus = "Active"
        , biDimensions = Map.map (\d -> DimensionInfo (if d.mdLocking then "Locking" else "Reporting") (d.mdCurrent - d.mdReserved)) mb.mbDimensions
        , biClasses =
            if Map.null mb.mbFloors
                then Nothing
                else Just (BucketClasses (Map.map (Map.map (\f -> ClassFloorInfo f "none")) mb.mbFloors) mb.mbDefaultClass)
        , biHasSchedule = mb.mbHasSchedule
        , biHasReservationPolicy = mb.mbHasPolicy
        }

floorOf :: MemBucket -> Maybe Text -> Dimension -> Double
floorOf mb cls d = maybe 0 (\c -> Map.findWithDefault 0 d (Map.findWithDefault Map.empty c mb.mbFloors)) cls

protectionOf :: MemBucket -> Maybe Text -> Bool -> Maybe Protection
protectionOf mb cls protected = (\c -> Protection c (Map.findWithDefault Map.empty c mb.mbFloors) protected) <$> cls

-- | The shortfall of a strict request, or 'Nothing' when it fits.
shortOf :: MemBucket -> Maybe Text -> Amounts -> Maybe Shortfall
shortOf mb cls amounts =
    let shortOn d x = case Map.lookup d mb.mbDimensions of
            Nothing -> Just (x, False)
            Just md
                | not md.mdLocking -> Nothing
                | otherwise ->
                    let free = md.mdCurrent - md.mdReserved
                        avail = free - floorOf mb cls d
                     in if x <= avail then Nothing else Just (x - max 0 avail, x <= free)
        results = Map.mapMaybeWithKey shortOn amounts
     in if Map.null results
            then Nothing
            else
                Just
                    Shortfall
                        { sfShort = Map.map fst results
                        , sfAvailable = Map.filterWithKey (\d _ -> not (Map.member d results)) amounts
                        , sfEta = mb.mbEta
                        , sfProtection = protectionOf mb cls (all snd results)
                        }

addReserved :: Amounts -> MemBucket -> MemBucket
addReserved amounts mb = mb{mbDimensions = Map.mapWithKey (\d md -> md{mdReserved = md.mdReserved + Map.findWithDefault 0 d amounts}) mb.mbDimensions}

consumeOn :: MemBucket -> Maybe Text -> ConsumeRequest -> (ConsumeOutcome, MemBucket)
consumeOn mb cls r
    | not r.crqPartial, Just sf <- shortOf mb cls r.crqAmounts = (ConsumeRefused sf, mb)
    | otherwise =
        let take' d x = case Map.lookup d mb.mbDimensions of
                Nothing -> 0
                Just md
                    | not md.mdLocking -> x
                    | otherwise -> max 0 (min x (md.mdCurrent - md.mdReserved - floorOf mb cls d))
            taken = Map.mapWithKey take' r.crqAmounts
            clampedByFloor =
                or
                    [ t < x && x <= md.mdCurrent - md.mdReserved
                    | (d, x) <- Map.toList r.crqAmounts
                    , let t = Map.findWithDefault 0 d taken
                    , Just md <- [Map.lookup d mb.mbDimensions]
                    ]
            dims' = Map.mapWithKey (\d md -> md{mdCurrent = md.mdCurrent - Map.findWithDefault 0 d taken}) mb.mbDimensions
            mb' = mb{mbDimensions = dims'}
         in ( Consumed taken (Map.map (\md -> md.mdCurrent - md.mdReserved) dims') (if isJust cls then protectionOf mb cls clampedByFloor else Nothing)
            , mb'
            )

{- | A ledger whose key is confined to a bucket and its children: every other
bucket is not found, as buckette answers a scoped key. Its requests are
logged as made with that key.
-}
scopedLedger :: BucketId -> Ledger -> Ledger
scopedLedger root l =
    l
        { lgBucket = \b -> inScope b (l.lgBucket b)
        , lgCheck = \b r -> inScope b (l.lgCheck b r)
        , lgConsume = \b r -> inScope b (l.lgConsume b r)
        , lgReserve = \b r -> inScope b (l.lgReserve b r)
        , lgGrow = \b rid a t -> inScope b (l.lgGrow b rid a t)
        , lgRefresh = \b rid at -> inScope b (l.lgRefresh b rid at)
        , lgCommit = \b rid a meta -> inScope b (l.lgCommit b rid a meta)
        , lgRelease = \b rid -> inScope b (l.lgRelease b rid)
        , lgHoldStatus = \b rid -> inScope b (l.lgHoldStatus b rid)
        , lgEta = \b a c -> inScope b (l.lgEta b a c)
        , lgActiveHolds = \b kv -> inScope b (l.lgActiveHolds b kv)
        , lgSplit = \b r -> inScope b (l.lgSplit b r)
        , lgReclaim = \_ -> pure (Left (LedgerRequestError 403 "forbidden" "reclaiming its own root needs ScopeAdmin"))
        , lgScoped = \b n x -> inScope b (l.lgScoped b n x)
        }
  where
    inScope :: BucketId -> IO (Either LedgerError a) -> IO (Either LedgerError a)
    inScope b act
        | b == root || (root <> "-child-") `Text.isPrefixOf` b = act
        | otherwise = pure (Left (LedgerConfigError "not_found" ("bucket " <> b <> " not found")))

{- | The few other calls 'lgRequest' answers in memory: a bucket and its
holds, an empty pacing and breakdown (@budget status@), and a bucket, a
class configuration and a key created (@budget init@).
-}
memRequest :: MemoryLedger -> Text -> Text -> Maybe Aeson.Value -> IO (Either LedgerError Aeson.Value)
memRequest m method path body = case (method, Text.splitOn "/" (Text.takeWhile (/= '?') path)) of
    ("GET", ["", "buckets", "pacing"]) -> pure (Right (Aeson.object ["prBuckets" Aeson..= ([] :: [Aeson.Value])]))
    ("GET", ["", "buckets", b]) -> atomically $ withB b $ \mb -> pure (Right (bucketJSON b mb))
    ("GET", ["", "buckets", b, "reservations"]) ->
        atomically $ withB b $ \mb ->
            pure . Right . Aeson.toJSON $
                [ Aeson.object
                    [ "rvId" Aeson..= rid
                    , "rvAmounts" Aeson..= h.mhAmounts
                    , "rvExpiresAt" Aeson..= h.mhExpiresAt
                    , "rvMetadata" Aeson..= h.mhMetadata
                    , "rvStatus" Aeson..= h.mhStatus
                    , "rvTransactionId" Aeson..= h.mhTransactionId
                    ]
                | (rid, h) <- Map.toList mb.mbHolds
                , h.mhStatus == "active"
                ]
    ("GET", ["", "buckets", _, "consume-breakdown"]) -> pure (Right (Aeson.object ["brGroups" Aeson..= ([] :: [Aeson.Value])]))
    ("POST", ["", "buckets"]) -> case body of
        Just (Aeson.Object o)
            | Just (Aeson.Object res) <- KeyMap.lookup "cbrResources" o -> atomically $ do
                let key = case KeyMap.lookup "cbrIdempotencyKey" o of
                        Just (Aeson.String k) -> Just k
                        _ -> Nothing
                known <- maybe (pure Nothing) (\k -> Map.lookup ("bucket:" <> k) <$> readTVar m.mlSplitKeys) key
                case known of
                    Just b -> Right . (\mb -> bucketJSON b (fromMaybe (memBucket []) mb)) . Map.lookup b <$> readTVar m.mlBuckets
                    Nothing -> do
                        n <- readTVar m.mlCounter
                        writeTVar m.mlCounter (n + 1)
                        let b = "bucket-" <> Text.pack (show (n + 1))
                            dim v = case v of
                                Aeson.Object r ->
                                    MemDimension
                                        (case KeyMap.lookup "raCurrent" r of Just (Aeson.Number x) -> realToFrac x; _ -> 0)
                                        0
                                        (KeyMap.lookup "raMode" r == Just (Aeson.String "Locking"))
                                _ -> MemDimension 0 0 False
                            mb = (memBucket []){mbDimensions = Map.fromList [(Key.toText k, dim v) | (k, v) <- KeyMap.toList res], mbHasPolicy = KeyMap.member "cbrReservationPolicy" o}
                        modifyTVar' m.mlBuckets (Map.insert b mb)
                        mapM_ (\k -> modifyTVar' m.mlSplitKeys (Map.insert ("bucket:" <> k) b)) key
                        modifyTVar' m.mlConfigs (Map.insert (b <> ":created") (Aeson.Object o))
                        pure (Right (bucketJSON b mb))
        _ -> pure (Left (LedgerRequestError 400 "bad_request" "cbrResources is required"))
    ("PUT", ["", "buckets", b, "class-config"]) -> case body of
        Just v@(Aeson.Object o)
            | Just (Aeson.Object cls) <- KeyMap.lookup "classes" o -> atomically $ withB b $ \mb -> do
                let floors = Map.fromList [(Key.toText k, classFloors c) | (k, c) <- KeyMap.toList cls]
                    dflt = case KeyMap.lookup "default_class" o of
                        Just (Aeson.String d) -> Just d
                        _ -> Nothing
                    mb' = mb{mbFloors = floors, mbDefaultClass = dflt}
                modifyTVar' m.mlBuckets (Map.insert b mb')
                modifyTVar' m.mlConfigs (Map.insert (b <> ":class-config") v)
                pure (Right (bucketJSON b mb'))
        _ -> pure (Left (LedgerRequestError 400 "bad_request" "classes is required"))
    ("POST", ["", "api-keys"]) -> do
        atomically $ modifyTVar' m.mlConfigs (Map.insert "api-key" (fromMaybe Aeson.Null body))
        pure (Right (Aeson.object ["cakrId" Aeson..= ("key-1" :: Text), "cakrKey" Aeson..= ("bk_memory_minted" :: Text), "cakrName" Aeson..= ("minted" :: Text), "cakrScopes" Aeson..= (["ScopeConsume", "ScopeRead"] :: [Text])]))
    _ -> pure (Left (LedgerConfigError "not_found" ("no such route in the in-memory ledger: " <> method <> " " <> path)))
  where
    withB :: BucketId -> (MemBucket -> STM (Either LedgerError a)) -> STM (Either LedgerError a)
    withB b k = Map.lookup b <$> readTVar m.mlBuckets >>= maybe (pure (Left (LedgerConfigError "not_found" ("bucket " <> b <> " not found")))) k
    classFloors :: Aeson.Value -> Amounts
    classFloors = \case
        Aeson.Object c -> Map.fromList [(Key.toText d, x) | (d, Aeson.Object f) <- KeyMap.toList c, Just (Aeson.Number n) <- [KeyMap.lookup "floor" f], let x = realToFrac n]
        _ -> Map.empty

-- | A bucket as buckette answers @GET /buckets/:id@ (the fields agents-exe reads).
bucketJSON :: BucketId -> MemBucket -> Aeson.Value
bucketJSON b mb =
    Aeson.object
        [ "bucketId" Aeson..= b
        , "bucketStatus" Aeson..= mb.mbStatus
        , "bucketResources"
            Aeson..= Map.map
                ( \d ->
                    Aeson.object
                        [ "raCurrent" Aeson..= d.mdCurrent
                        , "raReserved" Aeson..= d.mdReserved
                        , "raAvailable" Aeson..= (d.mdCurrent - d.mdReserved)
                        , "raMode" Aeson..= (if d.mdLocking then "Locking" else "Reporting" :: Text)
                        , "raUnit" Aeson..= ("" :: Text)
                        ]
                )
                mb.mbDimensions
        , "bucketClassConfig"
            Aeson..= ( if Map.null mb.mbFloors
                        then Aeson.Null
                        else
                            Aeson.object
                                ( ["classes" Aeson..= Map.map (Map.map (\f -> Aeson.object ["floor" Aeson..= f, "release" Aeson..= ("none" :: Text)])) mb.mbFloors]
                                    <> maybe [] (\d -> ["default_class" Aeson..= d]) mb.mbDefaultClass
                                )
                     )
        ]
