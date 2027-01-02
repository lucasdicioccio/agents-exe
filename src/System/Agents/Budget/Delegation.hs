{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Helpers spend a share of their caller's budget
(@todos/buckette-integration.md@ §7, slices 10, 11 and 14).

When a budgeted session calls a helper agent, the call takes a 'Share'
for it before the helper starts ('beginDelegation'):

* a carve (§7.1): the share is taken out of the caller's account, in
  memory; what the helper does not use goes back when the call ends;
* @"inherit"@: the helper draws on the caller's account, with no share of
  its own (also what no @delegation@ entry means, D7);
* a reservation of its own (§7.2): for a helper the process gives a lower
  class, and for a detached helper (D7, owner decision of 2026-12-10), on
  the caller's bucket;
* a split (§7.3): a child bucket, with a key confined to it when
  @scopedKey@ is set.

The share is keyed by the helper's session id once it is known
('claimDelegation'); the helper's completions then go through
'shareAwareComplete', whatever its own @budget@ says. The call settles the
share when it ends ('endDelegation'); a detached helper's share is held
again for each of its runs ('System.Agents.Budget.Run.settleShareRun').
-}
module System.Agents.Budget.Delegation (
    HelperCall (..),
    Delegation (..),
    DelegationRefused (..),
    beginDelegation,
    claimDelegation,
    endDelegation,
    refusedCallText,
    stoppedCallText,
    shareAwareComplete,
    isLowerClass,
    delegationEntry,

    -- * For the call sites
    startDelegation,
    claimShare,
    claimToken,
    finishDelegation,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (throwIO)
import Control.Monad (forM_, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, diffUTCTime)

import System.Agents.Budget.Ledger
import System.Agents.Budget.Run
import System.Agents.Budget.Session (getBudgetEnvFor)
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.Session.Base (LlmCompletion (..))
import System.Agents.Session.Types (LlmResponse (..), LlmToolCall)

type Complete = LlmCompletion -> IO (LlmResponse, [LlmToolCall])

-- | A helper call, as the calling tool sees it.
data HelperCall = HelperCall
    { hcCaller :: Text
    -- ^ The caller's session id.
    , hcCallerSlug :: Text
    , hcChild :: Text
    -- ^ The helper's slug.
    , hcChildBudget :: Maybe BudgetConfig
    -- ^ The helper's own @budget@, if it has one.
    , hcDetached :: Bool
    -- ^ A detached helper (@todos/helper-call-modes.md@ mode b): a session that outlives the call.
    }

-- | A share taken for a helper call, until the call ends.
data Delegation = Delegation
    { dlToken :: Text
    -- ^ The share's id: what a front-end that starts the helper's session claims it by.
    , dlCaller :: Text
    , dlChild :: Text
    , dlKind :: ShareKind
    }

-- | A helper call the budget refused, and what the caller's @delegation.onRefused@ says to do.
data DelegationRefused = DelegationRefused
    { drRefusal :: Refusal
    , drAction :: ToolOnRefused
    }

-- | The tool result of a helper call refused before it started (§7.2: @tell@).
refusedCallText :: Refusal -> Text
refusedCallText r = "sub-agent not started: " <> refusalMessage r

-- | The tool result of a helper stopped by its share (§7.1), with what it produced.
stoppedCallText :: Refusal -> Text -> Text
stoppedCallText r produced =
    "sub-agent stopped: " <> refusalMessage r <> (if Text.null (Text.strip produced) then "" else "\n\n" <> produced)

{- | The caller's @delegation@ entry for a helper: its own, else @default@,
else @"inherit"@ (D7: no entry is never "unbudgeted").
-}
delegationEntry :: Maybe DelegationConfig -> Text -> DelegationEntry
delegationEntry mCfg child = fromMaybe DelegInherit $ do
    cfg <- mCfg
    Map.lookup child cfg.dcAgents <|> cfg.dcDefault

-------------------------------------------------------------------------------
-- Taking a share
-------------------------------------------------------------------------------

{- | Take the helper's share before it starts. 'Nothing': the caller has no
budget to share (it is not budgeted, or says @"none"@ for this helper),
and the helper runs on its own budget, if any.
-}
beginDelegation :: BudgetEnv -> HelperCall -> IO (Either DelegationRefused (Maybe Delegation))
beginDelegation env call = do
    callerShare <- lookupShare env call.hcCaller
    callerAb <- sessionBudget env call.hcCaller
    case (callerShare, callerAb) of
        (Nothing, Nothing) -> pure (Right Nothing)
        _ -> do
            let delegCfg = callerAb >>= (.abConfig.budgetDelegation)
                onRefused = maybe ToolTell (.dcOnRefused) delegCfg
                waitFor = fromMaybe 60 (callerAb >>= (.abConfig.budgetTools) >>= (.tbWaitSeconds))
                entry = case callerAb of
                    Just _ -> delegationEntry delegCfg call.hcChild
                    Nothing -> DelegInherit
            case entry of
                DelegNone -> pure (Right Nothing)
                _ -> do
                    start <- env.beNow
                    let loop = do
                            r <- prepare callerShare callerAb entry
                            now <- env.beNow
                            let left = floor (fromIntegral waitFor - diffUTCTime now start) :: Int
                            case r of
                                Left refusal
                                    | onRefused == ToolWait
                                    , refusal.rfReason `elem` [ReasonExhausted, ReasonProtected, ReasonKey]
                                    , left > 0 -> do
                                        let secs = max 1 (min left (fromMaybe 10 (refusal.rfEta >>= etaSeconds)))
                                        budgetTrace env (BudgetWaiting call.hcCaller (callerBucket callerShare callerAb) secs (refusalCode refusal))
                                        env.beSleep secs
                                        loop
                                Left refusal -> do
                                    traceRefusalOf env call.hcCaller (callerBucket callerShare callerAb) (callerClass callerShare callerAb) refusal
                                    pure (Left (DelegationRefused refusal onRefused))
                                Right sh -> do
                                    atomically $ modifyTVar' env.bePendingShares (Map.insert sh.shToken sh)
                                    pure (Right (Just (Delegation sh.shToken call.hcCaller call.hcChild sh.shKind)))
                    loop
  where
    callerBucket :: Maybe Share -> Maybe AgentBudget -> BucketId
    callerBucket sh ab = maybe (maybe "" (.abBucket) ab) (.shBucket) sh
    callerClass :: Maybe Share -> Maybe AgentBudget -> Maybe Text
    callerClass sh ab = maybe ((.abClass) =<< ab) (.shClass) sh

    prepare :: Maybe Share -> Maybe AgentBudget -> DelegationEntry -> IO (Either Refusal Share)
    prepare callerShare callerAb entry = do
        now <- env.beNow
        token <- newShortId
        let bucket = callerBucket callerShare callerAb
            cClass = callerClass callerShare callerAb
            callerSlug = maybe (maybe call.hcCallerSlug (.abSlug) callerAb) (.shChildSlug) callerShare
            reportMode = case callerShare of
                Just sh -> sh.shKind == ShareReport
                Nothing -> maybe True ((== ModeReport) . (.abConfig.budgetMode)) callerAb
            ownClass = Map.lookup call.hcChild env.beAgentClasses
            lower = case ownClass of
                Just c -> Just c /= cClass
                Nothing -> False
            childClass = ownClass <|> cClass
            carve = case entry of
                DelegShare{dsCarve = c} -> c
                _ -> Nothing
            scoped = case entry of
                DelegShare{dsScopedKey = k} -> k
                _ -> False
            callerReport = case callerShare of
                Just sh -> sh.shReport
                Nothing -> fromMaybe emptyReport (callerAb >>= (.abConfig.budgetReport))
            childReport = fromMaybe callerReport (call.hcChildBudget >>= (.budgetReport))
            childWrapUp = maybe Map.empty (.runWrapUp) (call.hcChildBudget >>= (.budgetRun))
            ttl = case callerShare of
                Just sh -> sh.shTtl
                Nothing -> maybe 900 (.runTtlSeconds) (callerAb >>= (.abConfig.budgetRun))
            callerHold = case callerShare of
                Just sh -> sh.shLimit
                Nothing -> maybe Map.empty (.runHold) (callerAb >>= (.abConfig.budgetRun))
            skeleton kind cls lim =
                Share
                    { shParent = call.hcCaller
                    , shParentSlug = callerSlug
                    , shChildSlug = call.hcChild
                    , shKind = kind
                    , shBucket = bucket
                    , shParentBucket = bucket
                    , shClass = cls
                    , shLimit = lim
                    , shTaken = Map.empty
                    , shReservation = Nothing
                    , shLedger = Nothing
                    , shScopedKey = scoped
                    , shUsed = Map.empty
                    , shLastTurn = Map.empty
                    , shReport = childReport
                    , shWrapUp = childWrapUp
                    , shTtl = ttl
                    , shRefreshedAt = now
                    , shPerRun = call.hcDetached
                    , shStopped = Nothing
                    , shToken = token
                    }
            configRefusal detail = Refusal ReasonConfig AtStart ActStop Map.empty Map.empty Nothing Nothing detail
        remaining <- accountRemaining env call.hcCaller
        let size = case entry of
                DelegShare{dsAllocation = Just a} -> Just a
                DelegShare{dsFraction = Just f, dsMax = mx} ->
                    Just (Map.mapWithKey (\d v -> maybe v (min v) (mx >>= Map.lookup d)) (Map.map (* f) (Map.filter (> 0) remaining)))
                _ -> Nothing
            sized = fromMaybe callerHold size
        if
            | reportMode -> do
                budgetTrace env (BudgetCarved call.hcCaller call.hcChild "report" Map.empty)
                pure (Right (skeleton ShareReport childClass Map.empty))
            | lower && carve == Just CarveHold ->
                pure (Left (configRefusal ("delegation." <> call.hcChild <> ": carve \"hold\" cannot give a helper the lower class " <> fromMaybe "" ownClass <> " the process gives it (§7.2)")))
            | carve == Just CarveSplit && lower ->
                pure (Left (configRefusal ("delegation." <> call.hcChild <> ": a split child bucket has no classes, so it cannot spend as the class " <> fromMaybe "" ownClass <> " (§7.3)")))
            | carve == Just CarveSplit -> do
                acquireShare env call.hcCaller (skeleton ShareSplit Nothing sized)
            | lower || carve == Just CarveReserve || call.hcDetached -> do
                checked <- if lower then checkLower env bucket cClass (fromMaybe "" ownClass) (Map.keys sized) else pure (Right ())
                case checked of
                    Left why -> pure (Left (configRefusal why))
                    Right ()
                        | Map.null sized -> pure (Left (configRefusal ("delegation." <> call.hcChild <> ": nothing to hold for this helper (give it an allocation)")))
                        | otherwise -> acquireShare env call.hcCaller (skeleton ShareReserved childClass sized)
            | Nothing <- size -> do
                budgetTrace env (BudgetCarved call.hcCaller call.hcChild "inherit" Map.empty)
                pure (Right (skeleton ShareInherit cClass Map.empty))
            | Just alloc <- size -> do
                taken <- takeFrom env call.hcCaller alloc
                case taken of
                    Left refusal -> pure (Left refusal{rfStage = AtStart})
                    Right t -> do
                        budgetTrace env (BudgetCarved call.hcCaller call.hcChild "carve" alloc)
                        pure (Right (skeleton ShareCarved cClass alloc){shTaken = t})

{- | Hold a share as a reservation of its own: on the caller's bucket under
the helper's class (§7.2, D7), or on a child bucket split for it (§7.3).
@key@ names the session the transaction id is made from.
-}
acquireShare :: BudgetEnv -> Text -> Share -> IO (Either Refusal Share)
acquireShare env key sh = do
    now <- env.beNow
    let policy = env.beOnUnreachable
        meta = shareMetadata env sh key "child"
        expires = addUTCTime (fromIntegral sh.shTtl) now
        refused stage sf =
            Refusal
                { rfReason = if isProtected sf then ReasonProtected else ReasonExhausted
                , rfStage = stage
                , rfAction = ActStop
                , rfRequested = sh.shLimit
                , rfShort = sf.sfShort
                , rfEta = sf.sfEta
                , rfFloor = (.prFloor) <$> sf.sfProtection
                , rfDetail = ""
                }
        failed e =
            Refusal
                { rfReason = errorReason e
                , rfStage = AtStart
                , rfAction = ActStop
                , rfRequested = sh.shLimit
                , rfShort = Map.empty
                , rfEta = Nothing
                , rfFloor = Nothing
                , rfDetail = ledgerErrorText e
                }
        -- §8.2: under "open" the helper runs unreserved, reporting under its class.
        orOpen e
            | isPassing e && policy == UnreachableOpen = do
                budgetTrace env (BudgetUnreachable key "delegate" (ledgerErrorText e) "open")
                pure (Right sh{shKind = ShareReport, shBucket = sh.shParentBucket, shLedger = Nothing})
            | otherwise = pure (Left (failed e))
        reserveOn :: Ledger -> BucketId -> Maybe Text -> IO (Either LedgerError ReserveOutcome)
        reserveOn ledger bucket cls = do
            txn <- (\u -> key <> childHoldMarker <> u) <$> newShortId
            ledger.lgReserve bucket (ReserveRequest sh.shLimit cls expires (Just txn) meta)
    case sh.shKind of
        ShareReserved -> do
            r <- reserveOn env.beLedger sh.shBucket sh.shClass
            case r of
                Right (Reserved res) -> do
                    budgetTrace env (BudgetDelegatedReserved key sh.shChildSlug sh.shBucket Nothing sh.shClass res.rvId res.rvAmounts)
                    pure (Right sh{shReservation = Just res.rvId, shLimit = res.rvAmounts, shRefreshedAt = now})
                Right (ReserveRefused sf) -> pure (Left (refused AtStart sf))
                Left e -> orOpen e
        ShareSplit -> do
            split <-
                if sh.shBucket /= sh.shParentBucket
                    then pure (Right (sh.shBucket, sh.shLedger))
                    else do
                        let title = sh.shChildSlug <> ": call " <> sh.shToken
                            splitMeta =
                                KeyMap.fromList
                                    [ "buckette/bucket-title" .= title
                                    , "buckette/labels" .= (["agents-exe", "agent:" <> sh.shChildSlug, "parent:" <> sh.shParentSlug, "session:" <> key] :: [Text])
                                    , "agent" .= sh.shChildSlug
                                    , "parent" .= sh.shParentSlug
                                    , "session" .= key
                                    ]
                        idem <- (\u -> key <> ":split:" <> sh.shToken <> ":" <> u) <$> newShortId
                        r <- env.beLedger.lgSplit sh.shParentBucket (SplitRequest sh.shLimit (Just idem) (Just (addUTCTime 86400 now)) splitMeta)
                        case r of
                            Left e -> pure (Left e)
                            Right child -> do
                                scoped <-
                                    if sh.shScopedKey
                                        then fmap Just <$> env.beLedger.lgScoped child ("agents-exe " <> sh.shChildSlug <> " " <> sh.shToken) (addUTCTime 86400 now)
                                        else pure (Right Nothing)
                                case scoped of
                                    Left e -> do
                                        _ <- env.beLedger.lgReclaim child
                                        pure (Left e)
                                    Right l -> do
                                        budgetTrace env (BudgetSplit key sh.shChildSlug sh.shParentBucket child sh.shLimit sh.shScopedKey)
                                        pure (Right (child, l))
            case split of
                Left (LedgerRequestError 409 code msg) ->
                    pure (Left (refused AtStart (Shortfall sh.shLimit Map.empty Nothing Nothing)){rfDetail = code <> ": " <> msg})
                Left e -> orOpen e
                Right (child, ledger) -> do
                    r <- reserveOn (fromMaybe env.beLedger ledger) child Nothing
                    let sh' = sh{shBucket = child, shLedger = ledger, shClass = Nothing}
                    case r of
                        Right (Reserved res) -> pure (Right sh'{shReservation = Just res.rvId, shRefreshedAt = now})
                        Right (ReserveRefused sf) -> do
                            reclaim sh'
                            pure (Left (refused AtStart sf))
                        Left e -> do
                            reclaim sh'
                            pure (Left (failed e))
        _ -> pure (Right sh)
  where
    reclaim :: Share -> IO ()
    reclaim s = do
        r <- env.beLedger.lgReclaim s.shBucket
        case r of
            Right () -> budgetTrace env (BudgetReclaimed key s.shParentBucket s.shBucket)
            Left e -> budgetTraceError env key "reclaim" e

-- | §7.2: whether the helper's class is lower than its caller's, read from the bucket's floors.
checkLower :: BudgetEnv -> BucketId -> Maybe Text -> Text -> [Dimension] -> IO (Either Text ())
checkLower env bucket callerCls childCls dims = do
    cached <- Map.lookup bucket <$> readTVarIO env.beClassInfo
    info <- case cached of
        Just i -> pure (Right i)
        Nothing -> do
            r <- env.beLedger.lgBucket bucket
            case r of
                Left e -> pure (Left (ledgerErrorText e))
                Right bi -> do
                    atomically $ modifyTVar' env.beClassInfo (Map.insert bucket bi.biClasses)
                    pure (Right bi.biClasses)
    pure $ case info of
        Left e -> Left ("cannot read the class floors of bucket " <> bucket <> ": " <> e)
        Right Nothing -> Left ("bucket " <> bucket <> " declares no classes, so " <> childCls <> " cannot be a lower class (§7.2)")
        Right (Just bc) -> isLowerClass bc callerCls childCls dims

{- | §7.2, decision Q15: class C is lower than class P when, on every
dimension the helper's reservation names, C's base floor is at least P's,
and higher on one of them (equal floors are not lower). A caller without a
class spends as the bucket's default class.
-}
isLowerClass :: BucketClasses -> Maybe Text -> Text -> [Dimension] -> Either Text ()
isLowerClass bc callerCls childCls dims
    | not (Map.member childCls bc.bcClasses) = Left ("the bucket does not declare the class " <> childCls <> " (unknown_class)")
    | null dims = Left ("the helper's share names no dimension to compare the floors of " <> childCls <> " on")
    | all (\d -> fc d >= fp d) dims && any (\d -> fc d > fp d) dims = Right ()
    | otherwise =
        Left
            ( "the class "
                <> childCls
                <> " is not lower than "
                <> fromMaybe "the bucket's default class" (callerCls <|> bc.bcDefault)
                <> " (its floors must be at least the caller's on "
                <> Text.intercalate ", " dims
                <> ", and higher on one): a helper may only go down a class (§7.2)"
            )
  where
    floorOf c d = maybe 0 (maybe 0 (.cfiFloor) . Map.lookup d) (Map.lookup c bc.bcClasses)
    fc = floorOf childCls
    fp d = maybe 0 (`floorOf` d) (callerCls <|> bc.bcDefault)

-- | The share's metadata: the fleet's labels, then the helper and its caller.
shareMetadata :: BudgetEnv -> Share -> Text -> Text -> Metadata
shareMetadata env sh sid kind =
    let ours = Map.fromList [("agent", sh.shChildSlug), ("parent", sh.shParentSlug), ("session", sid), ("kind", kind)]
     in KeyMap.fromList [(Key.fromText k, Aeson.String v) | (k, v) <- Map.toList (Map.union (Map.map (Text.take 96) ours) env.beLabels)]

-------------------------------------------------------------------------------
-- The helper's session
-------------------------------------------------------------------------------

{- | The helper's session exists: its share is now found by its session id.
'False' when the token is unknown (the call already ended).
-}
claimDelegation :: BudgetEnv -> Text -> Text -> IO Bool
claimDelegation env token childSid = atomically $ do
    pending <- readTVar env.bePendingShares
    case Map.lookup token pending of
        Just sh -> do
            writeTVar env.bePendingShares (Map.delete token pending)
            modifyTVar' env.beShares (Map.insert childSid sh)
            pure True
        Nothing -> do
            -- Claimed already, by a session that did not start: move it.
            shares <- readTVar env.beShares
            case [(k, sh) | (k, sh) <- Map.toList shares, sh.shToken == token] of
                ((k, sh) : _) -> do
                    writeTVar env.beShares (Map.insert childSid sh (Map.delete k shares))
                    pure True
                [] -> pure False

{- | The call ended, however it ended (§7.1, §7.2, §7.3): a carve gives back
what the helper did not use, a reservation of its own is committed, a
split child is reclaimed. Not for a detached helper once it started: its
share lives with its session.
-}
endDelegation :: BudgetEnv -> Delegation -> IO ()
endDelegation env dl = do
    found <- atomically $ do
        pending <- readTVar env.bePendingShares
        case Map.lookup dl.dlToken pending of
            Just sh -> do
                writeTVar env.bePendingShares (Map.delete dl.dlToken pending)
                pure (Just (dl.dlCaller, sh))
            Nothing -> do
                shares <- readTVar env.beShares
                case [(k, sh) | (k, sh) <- Map.toList shares, sh.shToken == dl.dlToken] of
                    ((k, sh) : _) -> do
                        writeTVar env.beShares (Map.delete k shares)
                        pure (Just (k, sh))
                    [] -> pure Nothing
    forM_ found $ \(sid, sh) -> case sh.shKind of
        ShareCarved -> do
            let used = Map.filterWithKey (\d _ -> Map.member d sh.shTaken) sh.shUsed
            _ <- giveBack env sh.shParent sh.shTaken used
            budgetTrace env (BudgetReturned sh.shParent sh.shChildSlug used (Map.filter (> 0) (Map.unionWith (-) sh.shTaken used)))
        ShareReserved -> forM_ sh.shReservation $ \rid -> commitOrRelease sid sh rid
        ShareSplit -> do
            forM_ sh.shReservation $ \rid -> commitOrRelease sid sh rid
            when (sh.shBucket /= sh.shParentBucket) $ do
                r <- env.beLedger.lgReclaim sh.shBucket
                case r of
                    Right () -> budgetTrace env (BudgetReclaimed sid sh.shParentBucket sh.shBucket)
                    Left e -> budgetTraceError env sid "reclaim" e
        _ -> pure ()
  where
    commitOrRelease sid sh rid = do
        let ledger = fromMaybe env.beLedger sh.shLedger
            committed = Map.mapWithKey (\d h -> min h (Map.findWithDefault 0 d sh.shUsed)) sh.shLimit
            excess = Map.filter (> 0) (Map.mapWithKey (\d u -> u - Map.findWithDefault 0 d sh.shLimit) (Map.filterWithKey (\d _ -> Map.member d sh.shLimit) sh.shUsed))
            meta = shareMetadata env sh sid "child" <> KeyMap.fromList ["end" .= ("call ended" :: Text)]
        r <- ledger.lgCommit sh.shBucket rid committed meta
        case r of
            Right () -> budgetTrace env (BudgetSettled sid sh.shBucket rid committed (Map.unionWith (-) sh.shLimit committed) "call ended")
            Left e -> do
                budgetTraceError env sid "commit" e
                commitLost env (CommitJob sh.shBucket sh.shClass sid rid (sid <> ":" <> rid <> ":settle") committed meta meta "call ended")
        unless (Map.null excess) $
            enqueueReport env sh.shBucket sh.shClass sid (Just (sid <> ":" <> rid <> ":excess")) excess meta False

-------------------------------------------------------------------------------
-- Accounts: a run's hold, or a share
-------------------------------------------------------------------------------

{- | What a session may still use: its share's limit less what it used, its
caller's for @"inherit"@, its run's hold less what it used.
-}
accountRemaining :: BudgetEnv -> Text -> IO Amounts
accountRemaining env sid = do
    share <- lookupShare env sid
    case share of
        Just sh -> case sh.shKind of
            ShareInherit -> accountRemaining env sh.shParent
            ShareReport -> pure Map.empty
            _ -> pure (Map.mapWithKey (\d l -> l - Map.findWithDefault 0 d sh.shUsed) sh.shLimit)
        Nothing ->
            openRun env sid >>= \case
                Just o | isJust o.orReservation -> pure (Map.mapWithKey (\d h -> h - Map.findWithDefault 0 d o.orUsed) o.orHeld)
                _ -> pure Map.empty

-- | The dimensions a session's account keeps; 'Nothing' when nothing is kept (they are reported).
accountDims :: BudgetEnv -> Text -> IO (Maybe (Set.Set Dimension))
accountDims env sid = do
    share <- lookupShare env sid
    case share of
        Just sh -> case sh.shKind of
            ShareInherit -> accountDims env sh.shParent
            ShareReport -> pure Nothing
            _ -> pure (Just (Map.keysSet sh.shLimit))
        Nothing ->
            openRun env sid >>= \case
                Just o | isJust o.orReservation -> pure (Just (Map.keysSet o.orHeld))
                _ -> pure Nothing

{- | Take amounts from a session's account, for a carve or a turn of an
inheriting helper: a run's hold grows if it must (§4.2, under the
caller's @run.grow@ and @run.max@); a share cannot grow. What was taken.
-}
takeFrom :: BudgetEnv -> Text -> Amounts -> IO (Either Refusal Amounts)
takeFrom env sid amounts = do
    share <- lookupShare env sid
    case share of
        Just sh -> case sh.shKind of
            ShareInherit -> takeFrom env sh.shParent amounts
            ShareReport -> pure (Right Map.empty)
            _ -> atomically $ do
                shares <- readTVar env.beShares
                case Map.lookup sid shares of
                    Nothing -> pure (Right Map.empty)
                    Just cur -> do
                        let a = Map.filterWithKey (\d _ -> Map.member d cur.shLimit) amounts
                            short = Map.filter (> 0) (Map.mapWithKey (\d x -> Map.findWithDefault 0 d cur.shUsed + x - Map.findWithDefault 0 d cur.shLimit) a)
                        if Map.null short
                            then do
                                writeTVar env.beShares (Map.insert sid cur{shUsed = Map.unionWith (+) cur.shUsed a} shares)
                                pure (Right a)
                            else pure (Left (Refusal ReasonExhausted MidRun ActStop a short Nothing Nothing "the share its own caller gave it"))
        Nothing -> do
            mo <- openRun env sid
            mab <- sessionBudget env sid
            case (mo, mab) of
                (Just o, Just ab)
                    | isJust o.orReservation -> do
                        let a = Map.filterWithKey (\d _ -> Map.member d o.orHeld) amounts
                        r <- holdFromRun env (fromMaybe defaultRunConfig ab.abConfig.budgetRun) sid a
                        pure (a <$ r)
                _ -> pure (Right Map.empty)

{- | The other half of 'takeFrom': the account keeps what was really used
of its dimensions instead of what was taken. What it does not keep is
returned, for the caller to report.
-}
giveBack :: BudgetEnv -> Text -> Amounts -> Amounts -> IO Amounts
giveBack env sid taken actual = do
    share <- lookupShare env sid
    case share of
        Just sh | sh.shKind == ShareInherit -> giveBack env sh.shParent taken actual
        _ -> do
            dims <- accountDims env sid
            case dims of
                Nothing -> pure actual
                Just ds -> do
                    let kept = Map.filterWithKey (\d _ -> Set.member d ds) actual
                        rest = Map.filterWithKey (\d _ -> not (Set.member d ds)) actual
                        delta = Map.unionWith (+) kept (Map.map negate taken)
                    case share of
                        Just _ -> atomically $ modifyTVar' env.beShares (Map.adjust (\x -> x{shUsed = Map.unionWith (+) x.shUsed delta}) sid)
                        Nothing -> settleFromRun env sid taken kept
                    pure rest

-------------------------------------------------------------------------------
-- The helper's completions
-------------------------------------------------------------------------------

{- | A helper's @complete@ under the share its caller gave it, when it has
one; else @own@ (its own budget, or none). Installed on every agent built
while buckette is configured: a share is found by session id at each
completion, so an agent built before its call knows nothing of it.
-}
shareAwareComplete :: BudgetEnv -> Text -> Text -> Text -> Complete -> Complete -> Complete
shareAwareComplete env sid slug model own inner completion =
    lookupShare env sid >>= \case
        Nothing -> own completion
        Just sh -> shareCompletion env sid slug model sh inner completion

shareCompletion :: BudgetEnv -> Text -> Text -> Text -> Share -> Complete -> Complete
shareCompletion env sid slug model sh0 inner completion = do
    forM_ sh0.shStopped $ \r -> throwIO (BudgetRefused r{rfAction = ActStop})
    case sh0.shKind of
        ShareReport -> do
            out <- inner completion
            let (amounts, estimated) = usageAmounts sh0.shReport completion out
            report sh0 amounts estimated
            pure out
        ShareInherit -> do
            r <- takeFrom env sh0.shParent (estimate sh0)
            case r of
                Left refusal -> refuse sh0 refusal
                Right taken -> do
                    out <- inner completion
                    let (amounts, estimated) = usageAmounts sh0.shReport completion out
                    rest <- giveBack env sh0.shParent taken amounts
                    report sh0 rest estimated
                    setLastTurn amounts
                    pure out
        _ -> do
            ready <- ensureHeld sh0
            case ready of
                Left refusal -> do
                    traceRefusalOf env sid sh0.shBucket sh0.shClass refusal
                    markStopped refusal
                    throwIO (BudgetRefused refusal)
                Right sh -> do
                    let remaining d = Map.findWithDefault 0 d sh.shLimit - Map.findWithDefault 0 d sh.shUsed - Map.findWithDefault 0 d sh.shWrapUp
                        deficit = Map.filter (> 0) (Map.mapWithKey (\d e -> e - remaining d) (Map.filterWithKey (\d _ -> Map.member d sh.shLimit) (estimate sh)))
                    if Map.null deficit
                        then do
                            out <- inner completion
                            account sh out
                            pure out
                        else refuse sh (Refusal ReasonExhausted MidRun ActStop (estimate sh) deficit Nothing Nothing "its share")
  where
    estimate :: Share -> Amounts
    estimate sh = Map.map (* 1.25) sh.shLastTurn

    setLastTurn :: Amounts -> IO ()
    setLastTurn amounts = atomically $ modifyTVar' env.beShares (Map.adjust (\x -> x{shLastTurn = amounts}) sid)

    metadata :: Share -> Metadata
    metadata sh =
        let ours = Map.fromList [("agent", slug), ("session", sid), ("model", model), ("kind", "llm"), ("parent", sh.shParentSlug)]
            caller = Map.union sh.shReport.reportMetadata env.beLabels
         in KeyMap.fromList [(Key.fromText k, Aeson.String v) | (k, v) <- Map.toList (Map.union (Map.map (Text.take 96) ours) caller)]

    report :: Share -> Amounts -> Bool -> IO ()
    report sh amounts estimated = unless (Map.null amounts) $ do
        key <- completionKeyFor sid
        enqueueReport env sh.shBucket sh.shClass sid (Just key) amounts (metadata sh) estimated

    -- The share keeps what it limits; the rest is reported.
    account :: Share -> (LlmResponse, [LlmToolCall]) -> IO ()
    account sh out = do
        let (amounts, estimated) = usageAmounts sh.shReport completion out
            (kept, rest) = Map.partitionWithKey (\d _ -> Map.member d sh.shLimit) amounts
        atomically $ modifyTVar' env.beShares (Map.adjust (\x -> x{shUsed = Map.unionWith (+) x.shUsed kept, shLastTurn = amounts}) sid)
        report sh rest estimated

    markStopped :: Refusal -> IO ()
    markStopped r = atomically $ modifyTVar' env.beShares (Map.adjust (\x -> x{shStopped = Just r}) sid)

    {- §7.1: a helper cannot grow its share; exhausted, it stops, or wraps
    up when it declares @run.wrapUp@ (one last completion without tools). -}
    refuse :: Share -> Refusal -> IO (LlmResponse, [LlmToolCall])
    refuse sh refusal = do
        traceRefusalOf env sid sh.shBucket sh.shClass refusal
        if Map.null sh.shWrapUp || sh.shKind `elem` [ShareInherit, ShareReport]
            then do
                markStopped refusal{rfAction = ActStop}
                throwIO (BudgetRefused refusal{rfAction = ActStop})
            else do
                let note = "[budget] The share of the budget this helper was given is used up. Do not call any tool: give your final answer now, from what you already know."
                    c' = (withNote completion note){completeTools = []}
                (rsp, _) <- inner c'
                account sh (rsp, [])
                markStopped refusal{rfAction = ActDegrade}
                pure (rsp, [])

    -- A share held as a reservation of its own is taken at the run's first completion, and refreshed.
    ensureHeld :: Share -> IO (Either Refusal Share)
    ensureHeld sh
        | sh.shKind `notElem` [ShareReserved, ShareSplit] = pure (Right sh)
        | Nothing <- sh.shReservation = do
            r <- acquireShare env sid sh
            case r of
                Left refusal -> pure (Left refusal)
                Right sh' -> do
                    atomically $ modifyTVar' env.beShares (Map.adjust (const sh') sid)
                    pure (Right sh')
        | Just rid <- sh.shReservation = do
            now <- env.beNow
            when (diffUTCTime now sh.shRefreshedAt >= fromIntegral sh.shTtl / 2) $ do
                let ledger = fromMaybe env.beLedger sh.shLedger
                r <- ledger.lgRefresh sh.shBucket rid (addUTCTime (fromIntegral sh.shTtl) now)
                case r of
                    Right res -> do
                        budgetTrace env (BudgetRefreshed sid sh.shBucket rid res.rvExpiresAt)
                        atomically $ modifyTVar' env.beShares (Map.adjust (\x -> x{shRefreshedAt = now}) sid)
                    Left e -> budgetTraceError env sid "refresh" e
            pure (Right sh)

-------------------------------------------------------------------------------
-- For the call sites
-------------------------------------------------------------------------------

{- | Take a helper's share at a call site (@prompt_agent_*@, @spawn-session@):
'Right' 'Nothing' without buckette or with nothing to share; 'Left' the
tool result of a refused call, after doing what @delegation.onRefused@
says (@stop@ also stops the caller's run at its next completion).
-}
startDelegation :: Text -> Text -> Text -> Maybe BudgetConfig -> Bool -> IO (Either Text (Maybe Delegation))
startDelegation caller callerSlug child childBudget detached =
    getBudgetEnvFor caller >>= \case
        Nothing -> pure (Right Nothing)
        Just env -> do
            r <- beginDelegation env (HelperCall caller callerSlug child childBudget detached)
            case r of
                Right d -> pure (Right d)
                Left refused -> do
                    when (refused.drAction == ToolStop) $ stopForTool env caller refused.drRefusal
                    pure (Left (refusedCallText refused.drRefusal))

-- | The helper's session is known: its share is found by its id from now on.
claimShare :: Maybe Delegation -> Text -> IO ()
claimShare Nothing _ = pure ()
claimShare (Just dl) childSid = getBudgetEnvFor dl.dlCaller >>= mapM_ (\env -> () <$ claimDelegation env dl.dlToken childSid)

{- | 'claimShare' by the share's token ('SubagentNarrowing''s @snBudget@).
Under a budget the session brought, the helper shares it already ('shareBudgetWith').
-}
claimToken :: Maybe Text -> Text -> IO ()
claimToken Nothing _ = pure ()
claimToken (Just token) childSid = getBudgetEnvFor childSid >>= mapM_ (\env -> () <$ claimDelegation env token childSid)

-- | The call ended ('endDelegation').
finishDelegation :: Maybe Delegation -> IO ()
finishDelegation Nothing = pure ()
finishDelegation (Just dl) = getBudgetEnvFor dl.dlCaller >>= mapM_ (`endDelegation` dl)
