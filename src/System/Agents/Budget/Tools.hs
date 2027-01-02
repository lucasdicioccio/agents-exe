{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tool budgets (@todos/buckette-integration.md@ §6, slices 7 to 9 and
12): what a budgeted agent does around one tool call.

All the @budget@ decorators of a call (the tool's own declaration from
@describe@ or an MCP @_meta@, then the agent's wrappers) arrive merged as one
'BudgetedCall' ("System.Agents.Session.Durable.applyDecorators" places this
right inside the before-hooks and the cache, outside retries). Then:

1. __Before.__ The amounts of the call's @reserve@, @consume@ and @hold@
   resources go in one reservation, under the run's class, unless the run
   already holds their dimension: those are taken from the run's hold, in
   memory ('holdFromRun'). A refusal does what @onRefused@ says (§6.5).
2. __Run.__ The call runs with a 'ResourceReporter' in its context; a hold
   that would expire before the call ends is refreshed (slice 12).
3. __Settle.__ One commit: @consume@ in full, @hold@ nothing, @reserve@ the
   actual amount capped at the hold, or nothing when it failed under
   @on_failure: "release"@. Then the @report@ resources go in one @Partial@
   consume. What a @service@ reports after that is reported as it comes.

Under @mode: "report"@ every kind is a @report@: nothing is held or refused.
-}
module System.Agents.Budget.Tools (
    toolBudgetMiddleware,
    declaredResourcesPolicy,
    warnOnce,
    bucketDims,
    resolveAmount,
    refusalText,
    toolCallKey,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, finally, fromException, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Either (isLeft)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Scientific as Scientific
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)

import System.Agents.Budget.Ledger
import System.Agents.Budget.Run
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.Session.AgentConfig (argAtPath, llmToolCallArguments)
import System.Agents.Session.Async (newContinuationToken)
import System.Agents.Session.Durable (AsyncToolResponse (..), BudgetMiddleware, BudgetedCall (..), ToolCallPolicy)
import System.Agents.Session.Types (Decorator (..), ToolCallDisposition (..), UserToolResponse (..), llmToolCallName, providerToolCallId)
import qualified System.Agents.Tools.Cache as Cache
import System.Agents.Tools.Context (ToolExecutionContext (..))
import System.Agents.Tools.ResourceReport (ResourceReporter (..))

-- | A resource of the call with its dimension and its declared amount.
data Resolved = Resolved
    { rsDecl :: ResourceDecl
    , rsDim :: Dimension
    , rsDeclared :: Maybe Double
    , rsKind :: ResourceKind
    -- ^ The kind acted on: always @report@ under @mode: "report"@.
    }

-- | What 'acquire' got before the call.
data Acquired = Acquired
    { aqHold :: Maybe Reservation
    -- ^ The call's own hold; 'Nothing' when it has none or runs unreserved.
    , aqUnreserved :: Bool
    -- ^ It should have held, and goes on without (@onUnreachable: open@, dry run).
    , aqShared :: Amounts
    -- ^ What it took from the run's hold.
    }

-- | What the tool runtime said during the call.
data CallState = CallState
    { csReported :: Map.Map Text Double
    , csMeasured :: Map.Map Text Double
    , csFailed :: Bool
    , csSettled :: Bool
    }

{- | The key of a call: @<session>:<tool call id>@, as in the hold's
@toolCall@ metadata.
-}
toolCallKey :: Text -> Text -> Text
toolCallKey sid callId = sid <> ":" <> callId

{- | The budget of one call of an agent with a @budget@, for the session
@sid@. A call whose merged decorators declare nothing runs untouched.
-}
toolBudgetMiddleware :: BudgetEnv -> AgentBudget -> Text -> BudgetMiddleware
toolBudgetMiddleware env ab sid bc next ctx call
    | null bc.bcResources = next ctx call
    | otherwise = do
        callId <- maybe newShortId pure (providerToolCallId call)
        case traverse (resolveAmount (llmToolCallArguments call)) bc.bcResources of
            Left why -> pure (ToolComplete (TextResponse ("budget: " <> why)))
            Right amounts -> do
                dims <- bucketDims env ab.abBucket
                let mapped =
                        [ Resolved r d amt (if reserveMode then r.rdKind else KindReport)
                        | (r, amt) <- zip bc.bcResources amounts
                        , Just d <- [toolDimension tools r.rdName]
                        ]
                    unknown = [x | Just ds <- [dims], x <- mapped, not (Set.member x.rsDim ds)]
                case (tools.tbUnmapped, unknown) of
                    (UnmappedError, x : _) ->
                        pure (ToolComplete (TextResponse ("budget: " <> x.rsDecl.rdName <> " goes to dimension " <> x.rsDim <> ", which the budget's bucket does not have")))
                    _ -> do
                        forM_ unknown $ \x -> warnOnce env ("unmapped:" <> ab.abBucket <> ":" <> toolName <> ":" <> x.rsDim) (BudgetUnmapped ab.abBucket toolName x.rsDecl.rdName x.rsDim)
                        let known = [x | x <- mapped, maybe True (Set.member x.rsDim) dims]
                        runCall callId known
  where
    tools = fromMaybe defaultToolsBudgetConfig ab.abConfig.budgetTools
    run = fromMaybe defaultRunConfig ab.abConfig.budgetRun
    reserveMode = ab.abConfig.budgetMode == ModeReserve
    toolName = llmToolCallName call
    onRefused = fromMaybe tools.tbOnRefused bc.bcOnRefused
    policy = fromMaybe env.beOnUnreachable tools.tbOnUnreachable
    holdTtl = max (fromMaybe 600 tools.tbHoldTtlSeconds) (fromMaybe 0 bc.bcTimeoutSeconds)

    isHeldKind k = k `elem` [KindReserve, KindConsume, KindHold]

    runCall :: Text -> [Resolved] -> IO AsyncToolResponse
    runCall callId known = do
        open <- openRun env sid
        let key = toolCallKey sid callId
            runHeld = case open of
                Just o | isJust o.orReservation -> Map.keysSet o.orHeld
                _ -> Set.empty
            held = [x | x <- known, isHeldKind x.rsKind]
            (shared, own) = (filter (\x -> Set.member x.rsDim runHeld) held, filter (\x -> not (Set.member x.rsDim runHeld)) held)
            sumOf xs = Map.fromListWith (+) [(x.rsDim, fromMaybe 0 x.rsDeclared) | x <- xs]
        atomically $ modifyTVar' env.beToolCalls (Set.insert key)
        flip finally (atomically $ modifyTVar' env.beToolCalls (Set.delete key)) $ do
            acquired <- acquireWaiting callId key (sumOf own) (sumOf shared)
            case acquired of
                Left (r, act) -> refused r act
                Right aq -> runAndSettle callId known aq

    -- §6.5 @wait@: retry until @tools.waitSeconds@, sleeping until the ETA.
    acquireWaiting :: Text -> Text -> Amounts -> Amounts -> IO (Either (Refusal, ToolOnRefused) Acquired)
    acquireWaiting callId key own shared = do
        start <- env.beNow
        let deadline = addUTCTime (fromIntegral (fromMaybe 60 tools.tbWaitSeconds)) start
            loop = do
                r <- acquire callId key own shared
                case r of
                    Right aq -> pure (Right aq)
                    Left refusal
                        | onRefused == ToolWait
                        , refusal.rfReason /= ReasonConfig
                        , not (isNever refusal.rfEta) -> do
                            now <- env.beNow
                            let left = floor (diffUTCTime deadline now) :: Int
                            if left <= 0
                                then pure (Left (refusal, ToolTell))
                                else do
                                    let secs = max 1 (min left (fromMaybe 30 (refusal.rfEta >>= etaSeconds)))
                                    budgetTrace env (BudgetWaiting sid ab.abBucket secs (refusalCode refusal))
                                    env.beSleep secs
                                    loop
                        | onRefused == ToolWait -> pure (Left (refusal, ToolTell))
                        | otherwise -> pure (Left (refusal, onRefused))
        loop
    isNever = \case
        Just (EtaNever _) -> True
        _ -> False

    acquire :: Text -> Text -> Amounts -> Amounts -> IO (Either Refusal Acquired)
    acquire callId key own shared = do
        ownHeld <- if Map.null own then pure (Right (Nothing, False)) else holdOwn callId key own
        case ownHeld of
            Left r -> pure (Left r)
            Right (hold, unreserved) ->
                if Map.null shared
                    then pure (Right (Acquired hold unreserved Map.empty))
                    else do
                        taken <- holdFromRun env run sid shared
                        case taken of
                            Right () -> pure (Right (Acquired hold unreserved shared))
                            Left r -> do
                                -- The run could not cover its part: the call's own hold goes back.
                                forM_ hold $ \res -> void (env.beLedger.lgRelease ab.abBucket res.rvId)
                                pure (Left r)

    holdOwn :: Text -> Text -> Amounts -> IO (Either Refusal (Maybe Reservation, Bool))
    holdOwn callId key own
        | env.beDryRun = do
            r <- env.beLedger.lgCheck ab.abBucket (ConsumeRequest own False ab.abClass Nothing (meta key))
            case r of
                Right (ConsumeRefused sf) -> budgetTrace env (BudgetWouldRefuse sid ab.abBucket ab.abClass sf.sfShort (isProtected sf))
                Left e -> budgetTraceError env sid "check" e
                _ -> pure ()
            pure (Right (Nothing, True))
        | otherwise = do
            now <- env.beNow
            adopted <- adopt key now
            case adopted of
                Just res -> do
                    budgetTrace env (BudgetToolReserved sid ab.abBucket ab.abClass toolName callId res.rvAmounts res.rvId res.rvExpiresAt True)
                    pure (Right (Just res, False))
                Nothing -> do
                    u <- newShortId
                    let txn = toolHoldPrefix sid <> callId <> ":" <> u
                        request = ReserveRequest own ab.abClass (addUTCTime (fromIntegral holdTtl) now) (Just txn) (meta key)
                    r <- env.beLedger.lgReserve ab.abBucket request
                    case r of
                        Right (Reserved res) -> do
                            budgetTrace env (BudgetToolReserved sid ab.abBucket ab.abClass toolName callId res.rvAmounts res.rvId res.rvExpiresAt False)
                            pure (Right (Just res, False))
                        Right (ReserveRefused sf) ->
                            pure (Left (Refusal (if isProtected sf then ReasonProtected else ReasonExhausted) MidRun ActStop own sf.sfShort sf.sfEta ((.prFloor) <$> sf.sfProtection) ""))
                        Left e
                            | policy == UnreachableOpen && (isUnreachable e || isConfig e) -> do
                                budgetTrace env (BudgetUnreachable sid "tool reserve" (ledgerErrorText e) "open")
                                budgetTrace env (BudgetUnreserved sid ab.abBucket ("tool " <> toolName <> ": buckette unreachable"))
                                pure (Right (Nothing, True))
                            | otherwise ->
                                pure (Left (Refusal (errorReason e) MidRun ActStop own Map.empty Nothing Nothing (ledgerErrorText e)))
    isConfig = \case
        LedgerUnreachable _ -> False
        _ -> True

    {- A hold of this call already there: the call was started again after a
    restart (slice 12), or a reserve's answer was lost. -}
    adopt :: Text -> UTCTime -> IO (Maybe Reservation)
    adopt key now = do
        found <- env.beLedger.lgActiveHolds ab.abBucket ("toolCall", key)
        case found of
            Right (res : _) -> either (const Nothing) Just <$> env.beLedger.lgRefresh ab.abBucket res.rvId (addUTCTime (fromIntegral holdTtl) now)
            _ -> pure Nothing

    meta :: Text -> Metadata
    meta key = runMetadata env ab sid "tool" <> KeyMap.fromList ["tool" .= Text.take 96 toolName, "toolCall" .= Text.take 160 key]

    refused :: Refusal -> ToolOnRefused -> IO AsyncToolResponse
    refused r act = do
        now <- env.beNow
        budgetTrace env $
            BudgetToolRefusal
                sid
                ab.abBucket
                ab.abClass
                toolName
                (fromMaybe "" (providerToolCallId call))
                (reasonText r.rfReason)
                r.rfRequested
                r.rfShort
                r.rfFloor
                r.rfEta
                (actionText act)
        let message = refusalText now r
        case act of
            ToolDefer -> do
                token <- newContinuationToken
                pure (ToolYield token (Cache.scopedCacheKey (Cache.cacheScopeOf ctx.ctxParams ctx.ctxInheritedBindings) call))
            ToolStop -> do
                stopForTool env sid r
                pure (ToolComplete (TextResponse (message <> ". The run stops here.")))
            _ -> pure (ToolComplete (TextResponse message))

    runAndSettle :: Text -> [Resolved] -> Acquired -> IO AsyncToolResponse
    runAndSettle callId known aq = do
        state <- newIORef (CallState Map.empty Map.empty False False)
        let lateReport m = do
                let amounts = Map.fromListWith (+) [(d, x) | (n, x) <- Map.toList m, Just d <- [toolDimension tools n], x > 0]
                unless (Map.null amounts) $ do
                    u <- newShortId
                    enqueueReport env ab.abBucket ab.abClass sid (Just (toolCallKey sid callId <> ":late:" <> u)) amounts (meta (toolCallKey sid callId)) False
            reporter =
                ResourceReporter
                    { rrReported = \m -> do
                        late <- atomicModifyIORef' state $ \st ->
                            if st.csSettled then (st, True) else (st{csReported = Map.unionWith (+) st.csReported m}, False)
                        when late (lateReport m)
                    , rrMeasured = \m -> atomicModifyIORef' state (\st -> (st{csMeasured = Map.unionWith (+) st.csMeasured m}, ()))
                    , rrFailed = atomicModifyIORef' state (\st -> (st{csFailed = True}, ()))
                    , rrWantsFile = any (\x -> x.rsDecl.rdActual == Just ActualReported) known
                    }
        start <- env.beNow
        refresher <- case aq.aqHold of
            Nothing -> pure Nothing
            Just res -> Just <$> forkIO (refreshLoop res)
        outcome <- try (next ctx{ctxResourceReporter = Just reporter} call)
        forM_ refresher killThread
        end <- env.beNow
        let settleNow = do
                st <- readIORef state
                let measured = Map.fromList [("calls", 1), ("wall_seconds", realToFrac (diffUTCTime end start))] `Map.union` st.csMeasured
                    failed = isLeft outcome || st.csFailed || isYield outcome
                settle callId known aq measured st.csReported failed
                atomicModifyIORef' state (\s -> (s{csSettled = True}, ()))
        case outcome of
            Left (e :: SomeException)
                | isJust (fromException e :: Maybe SomeAsyncException) -> do
                    -- A cancel or a timeout: settled as a failure, off this thread.
                    _ <- forkIO settleNow
                    throwIO e
                | otherwise -> settleNow >> throwIO e
            Right rsp -> settleNow >> pure rsp
      where
        isYield = \case
            Right ToolYield{} -> True
            _ -> False

    -- Slice 12: a call that outlives its hold has it refreshed, like a run's.
    refreshLoop :: Reservation -> IO ()
    refreshLoop res = forever $ do
        threadDelay (max 1 (holdTtl `div` 2) * 1000000)
        now <- env.beNow
        r <- env.beLedger.lgRefresh ab.abBucket res.rvId (addUTCTime (fromIntegral holdTtl) now)
        case r of
            Right x -> budgetTrace env (BudgetRefreshed sid ab.abBucket res.rvId x.rvExpiresAt)
            Left e -> budgetTraceError env sid "tool refresh" e

    settle :: Text -> [Resolved] -> Acquired -> Map.Map Text Double -> Map.Map Text Double -> Bool -> IO ()
    settle callId known aq measured reported failed = do
        actuals <- mapM (\x -> (,) x <$> actualOf callId measured reported x) known
        let settled x act = case x.rsKind of
                KindConsume -> fromMaybe 0 x.rsDeclared
                KindHold -> 0
                KindReserve
                    | failed && x.rsDecl.rdOnFailure /= Just FailureCommit -> 0
                    | otherwise -> min (fromMaybe 0 x.rsDeclared) (fromMaybe (fromMaybe 0 x.rsDeclared) act)
                _ -> 0
            perDim xs = Map.fromListWith (+) [(x.rsDim, settled x act) | (x, act) <- xs]
            heldOnes = [(x, a) | (x, a) <- actuals, isHeldKind x.rsKind]
            sharedOnes = [(x, a) | (x, a) <- heldOnes, Map.member x.rsDim aq.aqShared]
            ownOnes = [(x, a) | (x, a) <- heldOnes, not (Map.member x.rsDim aq.aqShared)]
            reports = Map.filter (> 0) (Map.fromListWith (+) [(x.rsDim, a) | (x, Just a) <- actuals, x.rsKind == KindReport])
            key = toolCallKey sid callId
        -- the run's hold keeps what the call used of what it took
        unless (Map.null aq.aqShared) $ settleFromRun env sid aq.aqShared (perDim sharedOnes)
        -- the call's own hold: one commit
        case aq.aqHold of
            Just res -> do
                let committed = Map.intersectionWith const (perDim ownOnes) res.rvAmounts `Map.union` Map.map (const 0) res.rvAmounts
                    freed = Map.unionWith (-) res.rvAmounts committed
                r <- env.beLedger.lgCommit ab.abBucket res.rvId committed (meta key <> KeyMap.fromList ["end" .= (if failed then "failed" else "done" :: Text)])
                case r of
                    Right () -> budgetTrace env (BudgetToolSettled sid ab.abBucket toolName callId res.rvId committed freed failed)
                    Left e -> do
                        budgetTraceError env sid "tool commit" e
                        -- §8.2: work done is never undone; the usage is reported instead.
                        commitLost env (CommitJob ab.abBucket ab.abClass sid res.rvId (key <> ":settle") committed (meta key <> KeyMap.fromList ["end" .= (if failed then "failed" else "done" :: Text)]) (meta key) "tool call")
            Nothing
                | aq.aqUnreserved -> do
                    -- §8.2, §8.3: unreserved, the usage is reported afterwards.
                    let used = Map.filter (> 0) (perDim ownOnes)
                    unless (Map.null used) $ enqueueReport env ab.abBucket ab.abClass sid (Just (key <> ":unreserved")) used (meta key) False
                | otherwise -> pure ()
        unless (Map.null reports) $ enqueueReport env ab.abBucket ab.abClass sid (Just (key <> ":report")) reports (meta key) False

    -- Where the real amount of a resource comes from (§6.1).
    actualOf :: Text -> Map.Map Text Double -> Map.Map Text Double -> Resolved -> IO (Maybe Double)
    actualOf callId measured reported x = case fromMaybe ActualDeclared x.rsDecl.rdActual of
        ActualDeclared -> pure x.rsDeclared
        ActualMeasured -> missingIfNothing (Map.lookup x.rsDecl.rdName measured)
        ActualReported -> missingIfNothing (Map.lookup x.rsDecl.rdName reported)
      where
        missingIfNothing = \case
            -- the declared bound is a reserve's cap, whatever was reported
            Just v
                | x.rsKind == KindReserve
                , Just bound <- x.rsDeclared
                , v > bound -> do
                    budgetTrace env (BudgetReportClamped sid toolName callId x.rsDecl.rdName v bound)
                    pure (Just bound)
            Just v -> pure (Just v)
            Nothing -> do
                budgetTrace env (BudgetReportMissing sid toolName callId x.rsDecl.rdName)
                -- a reserve falls back to its bound (the safe side), a report to nothing
                pure (if x.rsKind == KindReserve then x.rsDeclared else Nothing)

{- | The amount a resource declares for a call: a number, or read from the
call's arguments (@arg@, times @scale@, else @default@). A missing argument
without a default, or one that is not a non-negative number, fails the call
before anything is asked (§6.1). A @report@ resource without an amount has
none: its actual says how much.
-}
resolveAmount :: Aeson.Value -> ResourceDecl -> Either Text (Maybe Double)
resolveAmount args r = case r.rdAmount of
    Nothing -> Right Nothing
    Just (AmountFixed x) -> Right (Just x)
    Just (AmountArg name scale dflt) -> case argAtPath name args of
        Just (Aeson.Number n)
            | x <- Scientific.toRealFloat n, x >= 0 -> Right (Just (x * scale))
            | otherwise -> Left (r.rdName <> ": argument " <> name <> " must not be negative")
        Just Aeson.Null -> fromDefault name dflt
        Nothing -> fromDefault name dflt
        Just _ -> Left (r.rdName <> ": argument " <> name <> " is not a number")
  where
    fromDefault name = maybe (Left (r.rdName <> ": argument " <> name <> " is missing and has no default")) (Right . Just)

{- | What the model is told of a refused call (§6.5): amounts and
availability, an ETA; never a bucket, a class or anything about the key.
-}
refusalText :: UTCTime -> Refusal -> Text
refusalText now r =
    "budget refused"
        <> what
        <> shorts
        <> maybe "" eta r.rfEta
  where
    what = case r.rfReason of
        ReasonProtected -> ": held back for higher-priority work"
        ReasonUnreachable -> ": the budget could not be reached"
        ReasonConfig -> ": a budget configuration error"
        ReasonKey -> ": the budget's key is not accepted"
        ReasonRunLimit -> ": a limit of the agent file"
        ReasonExhausted -> ""
    shorts
        | Map.null r.rfShort = ""
        | otherwise =
            (if r.rfReason == ReasonProtected then " (" else ": ")
                <> Text.intercalate
                    ", "
                    [ d <> " short by " <> num v <> " (" <> num (max 0 (Map.findWithDefault v d r.rfRequested - v)) <> " available)"
                    | (d, v) <- Map.toList r.rfShort
                    ]
                <> (if r.rfReason == ReasonProtected then ")" else "")
    eta = \case
        EtaAt s -> (if r.rfReason == ReasonProtected then " until " else "; retry possible after ") <> Text.pack (iso8601Show (addUTCTime (fromIntegral s) now))
        _ -> ""
    num v
        | v == fromIntegral (round v :: Integer) = Text.pack (show (round v :: Integer))
        | otherwise = Text.pack (show v)

reasonText :: RefusalReason -> Text
reasonText = \case
    ReasonExhausted -> "exhausted"
    ReasonProtected -> "protected"
    ReasonUnreachable -> "unreachable"
    ReasonConfig -> "config"
    ReasonKey -> "key_refused"
    ReasonRunLimit -> "run_limit"

actionText :: ToolOnRefused -> Text
actionText = \case
    ToolTell -> "tell"
    ToolWait -> "wait"
    ToolDefer -> "defer"
    ToolStop -> "stop"

-- | The dimensions of a bucket, read once per process; 'Nothing' when they cannot be read.
bucketDims :: BudgetEnv -> BucketId -> IO (Maybe (Set Dimension))
bucketDims env b = do
    cached <- Map.lookup b <$> readTVarIO env.beBucketDims
    case cached of
        Just ds -> pure (Just ds)
        Nothing -> do
            r <- env.beLedger.lgBucket b
            case r of
                Right info -> do
                    let ds = Map.keysSet info.biDimensions
                    atomically $ modifyTVar' env.beBucketDims (Map.insert b ds)
                    pure (Just ds)
                Left _ -> pure Nothing

warnOnce :: BudgetEnv -> Text -> BudgetTrace -> IO ()
warnOnce env k t = do
    first <- atomically $ do
        seen <- readTVar env.beWarned
        if Set.member k seen then pure False else True <$ writeTVar env.beWarned (Set.insert k seen)
    when first (budgetTrace env t)

{- | §6.1, §6.2, D6: what tools declare for their own calls (@describe@'s
@resources@, an MCP @_meta["buckette/resources"]@) becomes a @budget@
decorator on their calls, outside the agent's wrappers, so that the
agent's have the last word for a name. A declaration that does not parse
is ignored with a @budget.meta_ignored@ trace, once (the first argument:
'warnOnce' of the budget that is there when the agent is built).
-}
declaredResourcesPolicy :: (Text -> BudgetTrace -> IO ()) -> [(Text, Either Text [ResourceDecl])] -> ToolCallPolicy -> IO ToolCallPolicy
declaredResourcesPolicy warn declared policy = do
    forM_ [(n, why) | (n, Left why) <- declared] $ \(n, why) ->
        warn ("meta:" <> n) (BudgetMetaIgnored n why)
    let byName = Map.fromList [(n, rs) | (n, Right rs) <- declared, not (null rs)]
    pure $
        if Map.null byName
            then policy
            else \ctx call -> case Map.lookup (llmToolCallName call) byName of
                Just rs -> Decorate [WithBudget rs Nothing] (policy ctx call)
                Nothing -> policy ctx call
