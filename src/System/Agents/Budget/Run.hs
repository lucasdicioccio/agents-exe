{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The budget of a running agent (@todos/buckette-integration.md@ slices
4 to 6): reporting per completion (§3), the run's reservation with its local
account, refresh, grow and settle (§4.1 to §4.3), and what happens when
buckette says no (§4.4: wait, stop, ask, degrade).

The whole integration sits around one function, the agent's @complete@
('budgetComplete'): an agent without a @budget@ is never wrapped, so nothing
here runs for it. A run's hold lives in a process-wide table keyed by
session id ('BudgetEnv'), so an agent rebuilt between two steps (a tail
call, an eviction) finds the hold its session has; the loop drivers settle
it when the run ends ('endRun').

A refusal that stops the run is thrown as 'BudgetRefused' before the
completion is asked: the session is exactly as it was, and a later run asks
again.
-}
module System.Agents.Budget.Run (
    -- * Process state
    BudgetEnv (..),
    BudgetSetting (..),
    newBudgetEnv,
    setBudgetSetting,
    getBudgetSetting,
    getBudgetEnv,
    budgetEnvWith,

    -- * Agents
    AgentBudget (..),
    resolveAgentBudget,
    resolveAgentBudgetFor,
    agentClass,
    budgetComplete,
    registerSessionBudget,
    sessionBudget,

    -- * Shares of a caller's budget (§7)
    Share (..),
    ShareKind (..),
    shareKindText,
    lookupShare,
    settleShareRun,
    childHoldMarker,

    -- * Fleet surface (§9)
    registerBudgetSink,
    sessionBudgetView,
    lastRefusal,

    -- * Runs
    endRun,
    runRefusal,
    Decision (..),
    decide,

    -- * Refusals
    Refusal (..),
    RefusalReason (..),
    RefusalStage (..),
    BudgetRefused (..),
    refusalCode,
    refusalMessage,

    -- * Reporting
    Reporter (..),
    OutboxJob (..),
    ReportJob (..),
    CommitJob (..),
    flushReporter,
    commitLost,
    traceOutcome,
    usageMetadata,
    usageAmounts,
    enqueueReport,

    -- * For tool budgets ("System.Agents.Budget.Tools")
    OpenRun (..),
    openRun,
    holdFromRun,
    settleFromRun,
    errorReason,
    reportOfCommit,
    stopForTool,
    runMetadata,
    budgetTrace,
    traceTo,
    budgetTraceError,
    newShortId,
    isRunHold,
    isToolHold,
    toolHoldPrefix,
    recordRefusal,
    traceRefusalOf,
    emptyReport,
    withNote,
    showAmount,
    completionKeyFor,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (Exception (..), SomeException, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Prod.Tracer (Tracer, runTracer)
import System.IO.Unsafe (unsafePerformIO)

import System.Agents.Budget.Ledger
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.LLMs.OpenAI (TokenUsage (..))
import System.Agents.Session.Base (LlmCompletion (..))
import System.Agents.Session.Types (LlmResponse (..), LlmToolCall, SystemPrompt (..))

-------------------------------------------------------------------------------
-- Process state
-------------------------------------------------------------------------------

{- | What the process was started with. 'BudgetOff': no buckette
configuration (an agent with a @budget@ does not load, §8.1).
'BudgetDisabled': @--no-budget@, every budget rule is ignored.
-}
data BudgetSetting
    = BudgetOff
    | BudgetDisabled
    | BudgetOn BudgetEnv

-- | The budget integration of one process.
data BudgetEnv = BudgetEnv
    { beLedger :: Ledger
    , beConfig :: BucketteConfig
    -- ^ The configuration the process started with (the probe reads it).
    , beBucket :: Maybe BucketId
    , beClass :: Maybe Text
    , beAgentClasses :: Map Text Text
    , beLabels :: Map Text Text
    , beOnUnreachable :: Unreachable
    , beDryRun :: Bool
    , beTracer :: Tracer IO BudgetTrace
    , beReporter :: Reporter
    , beRuns :: TVar (Map Text OpenRun)
    -- ^ The open run of each session, by session id.
    , beGrants :: TVar (Map Text Int)
    -- ^ @ask@'s "run unreserved for N turns", by session id.
    , beToolStops :: TVar (Map Text Refusal)
    {- ^ A tool call refused under @onRefused: "stop"@ (§6.5): the session's
    next completion stops the run with this refusal.
    -}
    , beToolCalls :: TVar (Set Text)
    -- ^ The budgeted tool calls running in this process, by @session:call@.
    , beSwept :: TVar (Set Text)
    {- ^ The sessions whose tool holds left by a previous process were
    looked for (slice 12, "settle on durable restart").
    -}
    , beWarned :: TVar (Set Text)
    -- ^ Warnings given once per process (an unparsable MCP declaration).
    , beBucketDims :: TVar (Map BucketId (Set Dimension))
    -- ^ The dimensions of each bucket a tool call spent from, read once.
    , beShares :: TVar (Map Text Share)
    -- ^ §7: the share a caller gave each helper session, by the helper's session id.
    , bePendingShares :: TVar (Map Text Share)
    {- ^ Shares taken for a helper whose session does not exist yet, by a
    token the call hands to the front-end that starts it.
    -}
    , beSessionBudgets :: TVar (Map Text AgentBudget)
    -- ^ The budget each session's agent was last built with, by session id.
    , beLastRefusals :: TVar (Map Text Refusal)
    -- ^ The last refusal of each session (§9: the session's @budget@ object).
    , beClassInfo :: TVar (Map BucketId (Maybe BucketClasses))
    -- ^ The class configuration of each bucket a lower-class helper spent from, read once (§7.2).
    , beNow :: IO UTCTime
    , beSleep :: Int -> IO ()
    -- ^ Sleep this many seconds (replaced in tests).
    , beBrought :: Bool
    {- ^ A budget a session brought ("System.Agents.Budget.Session"), not the
    process's: its bucket is where every agent of the session spends, and no
    use is dropped because it cannot be reported now.
    -}
    }

newBudgetEnv :: Ledger -> BucketteConfig -> Bool -> Tracer IO BudgetTrace -> IO BudgetEnv
newBudgetEnv ledger cfg dryRun tracer = do
    reporter <- newReporter ledger tracer
    budgetEnvWith reporter False ledger cfg dryRun tracer

-- | 'newBudgetEnv' with a reporter of its own, and whether a session brought it ('beBrought').
budgetEnvWith :: Reporter -> Bool -> Ledger -> BucketteConfig -> Bool -> Tracer IO BudgetTrace -> IO BudgetEnv
budgetEnvWith reporter brought ledger cfg dryRun tracer = do
    runs <- newTVarIO Map.empty
    grants <- newTVarIO Map.empty
    stops <- newTVarIO Map.empty
    toolCalls <- newTVarIO Set.empty
    swept <- newTVarIO Set.empty
    warned <- newTVarIO Set.empty
    dims <- newTVarIO Map.empty
    shares <- newTVarIO Map.empty
    pending <- newTVarIO Map.empty
    sessionBudgets <- newTVarIO Map.empty
    refusals <- newTVarIO Map.empty
    classInfo <- newTVarIO Map.empty
    pure
        BudgetEnv
            { beLedger = ledger
            , beConfig = cfg
            , beBucket = cfg.bkBucket
            , beClass = cfg.bkClass
            , beAgentClasses = cfg.bkAgentClasses
            , beLabels = cfg.bkLabels
            , beOnUnreachable = fromMaybe UnreachableClosed cfg.bkOnUnreachable
            , beDryRun = dryRun
            , beTracer = tracer
            , beReporter = reporter
            , beRuns = runs
            , beGrants = grants
            , beToolStops = stops
            , beToolCalls = toolCalls
            , beSwept = swept
            , beWarned = warned
            , beBucketDims = dims
            , beShares = shares
            , bePendingShares = pending
            , beSessionBudgets = sessionBudgets
            , beLastRefusals = refusals
            , beClassInfo = classInfo
            , beNow = getCurrentTime
            , beSleep = \s -> threadDelay (s * 1_000_000)
            , beBrought = brought
            }

{- | Process-wide, like the tool runtime configuration
('System.Agents.Tools.ScriptRuntime.setToolRuntimeConfig'): every entry
point builds agents through it without carrying it.
-}
budgetSettingRef :: IORef BudgetSetting
budgetSettingRef = unsafePerformIO (newIORef BudgetOff)
{-# NOINLINE budgetSettingRef #-}

setBudgetSetting :: BudgetSetting -> IO ()
setBudgetSetting = writeIORef budgetSettingRef

getBudgetSetting :: IO BudgetSetting
getBudgetSetting = readIORef budgetSettingRef

getBudgetEnv :: IO (Maybe BudgetEnv)
getBudgetEnv =
    getBudgetSetting >>= \case
        BudgetOn env -> pure (Just env)
        _ -> pure Nothing

-------------------------------------------------------------------------------
-- Agents
-------------------------------------------------------------------------------

-- | An agent's budget with its bucket and class resolved.
data AgentBudget = AgentBudget
    { abSlug :: Text
    , abModel :: Text
    , abConfig :: BudgetConfig
    , abBucket :: BucketId
    , abClass :: Maybe Text
    }

-- | The class an agent's runs spend as (§2.3): @agentClasses[slug]@, else @class@.
agentClass :: BudgetEnv -> Text -> Maybe Text
agentClass env slug = case Map.lookup slug env.beAgentClasses of
    Just c -> Just c
    Nothing -> env.beClass

{- | The bucket an agent spends from: its own (an id, or a parameter's
value), else the process's.
-}
resolveAgentBudget :: BudgetEnv -> Text -> Text -> (Text -> Maybe Text) -> BudgetConfig -> Either Text AgentBudget
resolveAgentBudget env = resolveAgentBudgetFor env Nothing

{- | 'resolveAgentBudget' for a session of an owner (@agents-server@, §2.3):
the agent's own bucket, else the owner's @--owner-budget@, else the
process's; the class is the owner's, else @agentClasses[slug]@, else the
process's. Under a budget the session brought, its bucket, whatever the
agent or the owner says, and no class: the bucket's default one.
-}
resolveAgentBudgetFor :: BudgetEnv -> Maybe Text -> Text -> Text -> (Text -> Maybe Text) -> BudgetConfig -> Either Text AgentBudget
resolveAgentBudgetFor env owner slug model param cfg
  | env.beBrought = maybe (Left "the session's budget has no bucket") (\b -> Right (AgentBudget slug model cfg b Nothing)) env.beBucket
  | otherwise = do
    let ownerBudget = owner >>= (`Map.lookup` env.beConfig.bkOwnerBudgets)
    bucket <- case cfg.budgetBucket of
        Just (BucketById b) -> Right b
        Just (BucketByParam p) -> maybe (Left ("agent " <> slug <> ": budget.bucket.param: parameter " <> p <> " has no value")) Right (param p)
        Nothing -> maybe (Left ("agent " <> slug <> ": budget: no bucket (set buckette.bucket, --budget-bucket, or budget.bucket)")) Right ((.obBucket) <$> ownerBudget <|> env.beBucket)
    pure (AgentBudget slug model cfg bucket ((ownerBudget >>= (.obClass)) <|> agentClass env slug))

{- | Remember the budget a session's agent was built with: a helper it
delegates to finds its caller's budget here (§7), and an agent without a
budget that takes the session over by a tail call spends from the run it
continues (D7).
-}
registerSessionBudget :: BudgetEnv -> Text -> AgentBudget -> IO ()
registerSessionBudget env sid ab = atomically $ modifyTVar' env.beSessionBudgets (Map.insert sid ab)

-- | The budget a session's agent was last built with.
sessionBudget :: BudgetEnv -> Text -> IO (Maybe AgentBudget)
sessionBudget env sid = Map.lookup sid <$> readTVarIO env.beSessionBudgets

-------------------------------------------------------------------------------
-- Refusals
-------------------------------------------------------------------------------

data RefusalReason
    = -- | The allowance does not have it.
      ReasonExhausted
    | -- | The allowance has it, and a class floor keeps it for higher-priority work.
      ReasonProtected
    | -- | buckette could not be reached, under @onUnreachable: closed@.
      ReasonUnreachable
    | -- | A configuration error (a key, a bucket, a class).
      ReasonConfig
    | -- | The key a session brought is refused, or is not there (a new one may come).
      ReasonKey
    | -- | A limit of the agent file (@runLimits@), counted without buckette.
      ReasonRunLimit
    deriving (Show, Eq)

-- | Why a call that failed refuses what it was for.
errorReason :: LedgerError -> RefusalReason
errorReason e
    | isUnreachable e = ReasonUnreachable
    | isKeyRefused e = ReasonKey
    | otherwise = ReasonConfig

data RefusalStage = AtStart | MidRun
    deriving (Show, Eq)

data Refusal = Refusal
    { rfReason :: RefusalReason
    , rfStage :: RefusalStage
    , rfAction :: RefusalAction
    , rfRequested :: Amounts
    , rfShort :: Amounts
    , rfEta :: Maybe Eta
    , rfFloor :: Maybe Amounts
    , rfDetail :: Text
    }
    deriving (Show, Eq)

-- | Thrown by a budgeted @complete@ when the run must stop before a completion.
newtype BudgetRefused = BudgetRefused Refusal
    deriving (Show)

instance Exception BudgetRefused where
    displayException (BudgetRefused r) = Text.unpack (refusalMessage r)

-- | The pause reason (§4.4): @budget_exhausted@, @budget_protected@...
refusalCode :: Refusal -> Text
refusalCode r = case r.rfReason of
    ReasonExhausted -> "budget_exhausted"
    ReasonProtected -> "budget_protected"
    ReasonUnreachable -> "budget_unreachable"
    ReasonConfig -> "budget_config_error"
    ReasonKey -> "budget_key_refused"
    ReasonRunLimit -> "budget_run_limit"

-- | One line for a person: the reason, the short dimensions, the ETA.
refusalMessage :: Refusal -> Text
refusalMessage r =
    refusalCode r
        <> ": "
        <> what
        <> shorts
        <> maybe "" (\e -> "; retry possible " <> etaText e) r.rfEta
  where
    what :: Text
    what = case r.rfReason of
        ReasonExhausted -> "the budget does not have it"
        ReasonProtected -> "held back for higher-priority work"
        ReasonUnreachable -> "buckette could not be reached"
        ReasonConfig -> r.rfDetail
        ReasonKey -> r.rfDetail
        ReasonRunLimit -> "the run reached a limit of its agent file"
    shorts :: Text
    shorts
        | Map.null r.rfShort = if r.rfReason `elem` [ReasonConfig, ReasonKey] || Text.null r.rfDetail then "" else " (" <> r.rfDetail <> ")"
        | otherwise = " (" <> Text.intercalate ", " [d <> " short by " <> showAmount v | (d, v) <- Map.toList r.rfShort] <> ")"

showAmount :: Double -> Text
showAmount v
    | v == fromIntegral (round v :: Integer) = Text.pack (show (round v :: Integer))
    | otherwise = Text.pack (show v)

-------------------------------------------------------------------------------
-- Runs
-------------------------------------------------------------------------------

-- | The open run of a session: its hold and its local account.
data OpenRun = OpenRun
    { orBucket :: BucketId
    , orClass :: Maybe Text
    , orReservation :: Maybe ReservationId
    -- ^ 'Nothing': the run goes on unreserved (@onUnreachable: open@, dry run, an @ask@ grant).
    , orHeld :: Amounts
    , orUsed :: Amounts
    , orLastTurn :: Amounts
    , orRefreshedAt :: UTCTime
    , orTtl :: Int
    , orGrows :: Int
    , orWhy :: Text
    -- ^ Why a run is unreserved.
    , orStopped :: Maybe Refusal
    -- ^ Set by a @degrade@ wrap-up: the run ends, with this reason.
    , orMetadata :: Metadata
    , orTurns :: Int
    -- ^ Completions debited since the hold was taken (@settleEvery@, slice 12).
    , orAnnounced :: Bool
    -- ^ The @announce@ note was given for this run (slice 13).
    }

{- | Settle a session's run however it ended (§4.3): commit what was used of
each held dimension, at most the hold; report the excess; free the rest.
Returns the refusal that ended it, if a wrap-up did. Does nothing for a
session with no open run.
-}
endRun :: BudgetEnv -> Text -> Text -> IO (Maybe Refusal)
endRun env sid why = do
    mRun <- atomically $ stateTVar env.beRuns (\m -> (Map.lookup sid m, Map.delete sid m))
    shareStop <- settleShareRun env sid why
    case mRun of
        Nothing -> pure shareStop
        Just run -> do
            settle env sid run why
            pure (run.orStopped <|> shareStop)

-- | The refusal a @degrade@ wrap-up ended the session's open run with.
runRefusal :: BudgetEnv -> Text -> IO (Maybe Refusal)
runRefusal env sid = (>>= (.orStopped)) . Map.lookup sid <$> readTVarIO env.beRuns

settle :: BudgetEnv -> Text -> OpenRun -> Text -> IO ()
settle env sid run why = case run.orReservation of
    Nothing -> pure ()
    Just rid -> do
        let committed = Map.mapWithKey (\d h -> min h (Map.findWithDefault 0 d run.orUsed)) run.orHeld
            excess = Map.filter (> 0) (Map.mapWithKey (\d u -> u - Map.findWithDefault 0 d run.orHeld) (Map.filterWithKey (\d _ -> Map.member d run.orHeld) run.orUsed))
            freed = Map.unionWith (-) run.orHeld committed
            meta = run.orMetadata <> KeyMap.fromList ["end" .= why]
        r <- env.beLedger.lgCommit run.orBucket rid committed meta
        case r of
            Right () -> trace env (BudgetSettled sid run.orBucket rid committed freed why)
            Left e -> do
                traceError env sid "commit" e
                -- §8.2: work done is never undone; the usage is reported instead
                -- and the hold is left to its expiry.
                commitLost env (CommitJob run.orBucket run.orClass sid rid (sid <> ":" <> rid <> ":settle") committed meta run.orMetadata why)
        unless (Map.null excess) $
            enqueueReport env run.orBucket run.orClass sid (Just (sid <> ":" <> rid <> ":excess")) excess run.orMetadata False

-- | Record a decision; an unreserved grant applies to the session's next completions.
decide :: BudgetEnv -> Text -> Maybe Text -> Decision -> IO ()
decide env sid author d = do
    case d of
        DecideUnreserved n | n > 0 -> atomically $ modifyTVar' env.beGrants (Map.insert sid n)
        _ -> atomically $ modifyTVar' env.beGrants (Map.delete sid)
    trace env (BudgetDecision sid (decisionText d) author)
  where
    decisionText = \case
        DecideRetry -> "retry"
        DecideUnreserved n -> "unreserved:" <> Text.pack (show n)
        DecideStop -> "stop"

-------------------------------------------------------------------------------
-- The budgeted completion
-------------------------------------------------------------------------------

type Complete = LlmCompletion -> IO (LlmResponse, [LlmToolCall])

{- | Wrap an agent's @complete@ with its budget, for the session @sid@.
@report@ mode reports each completion; @reserve@ mode holds before the
first completion of a run, debits each one from the hold, grows it when
the next turn would not fit, and refreshes it.
-}
budgetComplete :: BudgetEnv -> AgentBudget -> Text -> Complete -> Complete
budgetComplete env ab sid inner completion = do
    -- §6.5 @stop@: a tool call refused under it stops the run here.
    stopped <- atomically $ stateTVar env.beToolStops (\m -> (Map.lookup sid m, Map.delete sid m))
    forM_ stopped $ \r -> throwIO (BudgetRefused r{rfAction = ActStop})
    if ab.abConfig.budgetMode == ModeReport
        then reportOnly
        else do
            sweepOnce
            takeGrant >>= \case
                True -> reportOnly
                False -> reserved
  where
    -- Slice 12: the tool holds a previous process left for this session.
    sweepOnce :: IO ()
    sweepOnce = do
        first <- atomically $ do
            done <- readTVar env.beSwept
            if Set.member sid done then pure False else True <$ writeTVar env.beSwept (Set.insert sid done)
        when first $ void $ forkIO $ releaseLostToolHolds env ab.abBucket sid
    report :: ReportConfig
    report = fromMaybe emptyReport ab.abConfig.budgetReport
    run :: RunConfig
    run = fromMaybe defaultRunConfig ab.abConfig.budgetRun
    policy :: Unreachable
    policy = fromMaybe env.beOnUnreachable run.runOnUnreachable

    reportOnly :: IO (LlmResponse, [LlmToolCall])
    reportOnly = do
        out <- inner completion
        let (amounts, estimated) = usageAmounts report completion out
        unless (Map.null amounts) $ do
            key <- completionKey
            enqueueReport env ab.abBucket ab.abClass sid (Just key) amounts (metadata env ab sid "llm") estimated
        pure out

    takeGrant :: IO Bool
    takeGrant = atomically $ do
        grants <- readTVar env.beGrants
        case Map.lookup sid grants of
            Just n | n > 0 -> do
                writeTVar env.beGrants (if n == 1 then Map.delete sid grants else Map.insert sid (n - 1) grants)
                pure True
            _ -> pure False

    reserved :: IO (LlmResponse, [LlmToolCall])
    reserved = do
        prepared <- prepare
        case prepared of
            Left refusal
                | refusal.rfStage == MidRun && refusal.rfAction == ActDegrade -> wrapUp refusal
                | otherwise -> throwIO (BudgetRefused refusal)
            Right () -> do
                note <- announcement
                out <- inner (maybe completion (withNote completion) note)
                debit out
                pure out

    {- §9 @announce@: once a run may use less than @below@ of what it may
    hold at most (@max@, else its hold), the model is told what is left. -}
    announcement :: IO (Maybe Text)
    announcement = case run.runAnnounce of
        Nothing -> pure Nothing
        Just below -> atomically $ do
            m <- readTVar env.beRuns
            case Map.lookup sid m of
                Just o
                    | isJust o.orReservation
                    , not o.orAnnounced -> do
                        let cap d h = maybe h (Map.findWithDefault h d) run.runMax
                            left = Map.mapWithKey (\d h -> cap d h - Map.findWithDefault 0 d o.orUsed) o.orHeld
                            low = [() | (d, l) <- Map.toList left, let c = cap d (Map.findWithDefault 0 d o.orHeld), c > 0, l / c < below]
                        if null low
                            then pure Nothing
                            else do
                                writeTVar env.beRuns (Map.insert sid o{orAnnounced = True} m)
                                pure (Just ("[budget] about " <> Text.intercalate " and " [showAmount (max 0 l) <> " " <> d | (d, l) <- Map.toList left] <> " left for this run."))
                _ -> pure Nothing

    -- §4.4 degrade: one last completion, no tools, paid by the wrap-up part.
    wrapUp :: Refusal -> IO (LlmResponse, [LlmToolCall])
    wrapUp refusal = do
        open <- Map.lookup sid <$> readTVarIO env.beRuns
        case open of
            Just o | isJust o.orReservation, not (isJust o.orStopped) -> do
                let SystemPrompt p = completion.completePrompt
                    note = "[budget] The budget for this run is exhausted. Do not call any tool: give your final answer now, from what you already know."
                    c' = completion{completePrompt = SystemPrompt (p <> "\n\n" <> note), completeTools = []}
                (rsp, _) <- inner c'
                debit (rsp, [])
                atomically $ modifyTVar' env.beRuns (Map.adjust (\r -> r{orStopped = Just refusal{rfAction = ActDegrade}}) sid)
                pure (rsp, [])
            _ -> throwIO (BudgetRefused refusal{rfAction = ActStop})

    -- Make sure the run holds enough for this completion.
    prepare :: IO (Either Refusal ())
    prepare = do
        open <- Map.lookup sid <$> readTVarIO env.beRuns
        case open of
            Just o
                | Just r <- o.orStopped -> pure (Left r{rfAction = ActStop})
                | o.orBucket /= ab.abBucket || o.orClass /= ab.abClass -> do
                    -- A tail call to an agent of another bucket or class: the
                    -- hold so far is settled, the new frame holds its own.
                    _ <- endRun env sid "frame changed"
                    reserveNew MidRun
                | Nothing <- o.orReservation -> pure (Right ())
                | Just n <- run.runSettleEvery
                , o.orTurns >= n -> do
                    -- Slice 12, @settleEvery@: what the run used so far is
                    -- committed, and a new hold is taken for the rest of it.
                    _ <- endRun env sid "settleEvery"
                    reserveNew MidRun
                | otherwise ->
                    refreshIfDue o >>= \case
                        True -> growIfNeeded
                        False -> do
                            -- The hold ended while no key could refresh it:
                            -- what it covered is reported, a new one is taken.
                            _ <- endRun env sid "hold expired"
                            reserveNew MidRun
            Nothing -> reserveNew AtStart

    refusalFrom :: RefusalStage -> Amounts -> Shortfall -> Refusal
    refusalFrom stage requested sf =
        Refusal
            { rfReason = if isProtected sf then ReasonProtected else ReasonExhausted
            , rfStage = stage
            , rfAction = if stage == AtStart then run.runOnRefused.orAtStart else run.runOnRefused.orMidRun
            , rfRequested = requested
            , rfShort = sf.sfShort
            , rfEta = sf.sfEta
            , rfFloor = (.prFloor) <$> sf.sfProtection
            , rfDetail = ""
            }

    errorRefusal :: RefusalStage -> Amounts -> LedgerError -> Refusal
    errorRefusal stage requested e =
        Refusal
            { rfReason = errorReason e
            , rfStage = stage
            , rfAction = if isPassing e then (if stage == AtStart then run.runOnRefused.orAtStart else run.runOnRefused.orMidRun) else ActStop
            , rfRequested = requested
            , rfShort = Map.empty
            , rfEta = Nothing
            , rfFloor = Nothing
            , rfDetail = ledgerErrorText e
            }

    traceRefusal :: Refusal -> IO ()
    traceRefusal = traceRefusalOf env sid ab.abBucket ab.abClass

    {- Retry an operation refused for want of budget until @waitSeconds@ have
    passed, sleeping until the ETA when there is one (§4.4). A configuration
    error is never waited on. -}
    withWait :: RefusalStage -> Amounts -> IO (Either LedgerError ReserveOutcome) -> (Reservation -> IO (Either Refusal ())) -> IO (Either Refusal ())
    withWait stage requested op onSuccess = do
        start <- env.beNow
        let deadline = addUTCTime (fromIntegral run.runOnRefused.orWaitSeconds) start
            loop = do
                r <- op
                now <- env.beNow
                let left = floor (diffUTCTime deadline now) :: Int
                case r of
                    Right (Reserved res) -> onSuccess res
                    Right (ReserveRefused sf) -> do
                        let refusal = refusalFrom stage requested sf
                        case sf.sfEta of
                            Just (EtaNever _) -> traceRefusal refusal >> pure (Left refusal)
                            _ | left > 0 -> waitAndRetry (etaWait sf.sfEta left) (refusalCode refusal) loop
                            _ -> traceRefusal refusal >> pure (Left refusal)
                    Left e
                        | isPassing e && policy == UnreachableClosed && left > 0 -> waitAndRetry (min left 10) (if isKeyRefused e then "budget_key_refused" else "budget_unreachable") loop
                        | otherwise -> pure (Left (errorRefusal stage requested e))
        loop
    etaWait :: Maybe Eta -> Int -> Int
    etaWait eta left = max 1 (min left (maybe 30 id (eta >>= etaSeconds)))
    waitAndRetry :: Int -> Text -> IO a -> IO a
    waitAndRetry secs reason k = do
        trace env (BudgetWaiting sid ab.abBucket secs reason)
        env.beSleep secs
        k

    -- §4.1: the hold before the run's first completion.
    reserveNew :: RefusalStage -> IO (Either Refusal ())
    reserveNew stage = do
        now <- env.beNow
        let meta = metadata env ab sid "run"
            emptyRun = OpenRun ab.abBucket ab.abClass Nothing Map.empty Map.empty Map.empty now run.runTtlSeconds 0 "" Nothing meta 0 False
        if env.beDryRun
            then do
                -- §8.3: a check with the same amounts and class; nothing is held.
                r <- env.beLedger.lgCheck ab.abBucket (ConsumeRequest run.runHold False ab.abClass Nothing meta)
                case r of
                    Right (ConsumeRefused sf) -> trace env (BudgetWouldRefuse sid ab.abBucket ab.abClass sf.sfShort (isProtected sf))
                    Left e -> traceError env sid "check" e
                    _ -> pure ()
                startUnreserved emptyRun "dry run"
            else do
                adopted <- adopt now
                case adopted of
                    Just res -> do
                        trace env (BudgetReserved sid ab.abBucket ab.abClass res.rvAmounts res.rvId res.rvExpiresAt True)
                        storeRun emptyRun{orReservation = Just res.rvId, orHeld = res.rvAmounts}
                        growIfNeeded
                    Nothing -> do
                        txn <- (\u -> sid <> ":run:" <> u) <$> shortId
                        let request = ReserveRequest run.runHold ab.abClass (addUTCTime (fromIntegral run.runTtlSeconds) now) (Just txn) meta
                        outcome <-
                            withWait stage run.runHold (env.beLedger.lgReserve ab.abBucket request) $ \res -> do
                                trace env (BudgetReserved sid ab.abBucket ab.abClass res.rvAmounts res.rvId res.rvExpiresAt False)
                                storeRun emptyRun{orReservation = Just res.rvId, orHeld = res.rvAmounts}
                                pure (Right ())
                        case outcome of
                            Left r
                                | r.rfReason `elem` [ReasonUnreachable, ReasonConfig, ReasonKey], policy == UnreachableOpen -> do
                                    trace env (BudgetUnreachable sid "reserve" r.rfDetail "open")
                                    startUnreserved emptyRun "buckette unreachable"
                                | otherwise -> do
                                    when (r.rfReason `elem` [ReasonUnreachable, ReasonConfig, ReasonKey]) $ traceRefusal r
                                    pure (Left r)
                            Right () -> pure (Right ())

    startUnreserved :: OpenRun -> Text -> IO (Either Refusal ())
    startUnreserved emptyRun why = do
        trace env (BudgetUnreserved sid ab.abBucket why)
        storeRun emptyRun{orWhy = why}
        pure (Right ())

    {- A hold this session already has (a process that restarted, or a
    reserve whose answer was lost): it is the run's hold again. -}
    adopt :: UTCTime -> IO (Maybe Reservation)
    adopt now = do
        found <- fmap (filter isRunHold) <$> env.beLedger.lgActiveHolds ab.abBucket ("session", sid)
        case found of
            Right (res : _) -> do
                refreshed <- env.beLedger.lgRefresh ab.abBucket res.rvId (addUTCTime (fromIntegral run.runTtlSeconds) now)
                pure $ case refreshed of
                    Right r -> Just r
                    Left _ -> Nothing
            _ -> pure Nothing

    storeRun :: OpenRun -> IO ()
    storeRun r = atomically $ modifyTVar' env.beRuns (Map.insert sid r)

    {- §4.2: at half the hold's lifetime, push its expiry out again. 'False'
    when the hold of a budget the session brought is over. -}
    refreshIfDue :: OpenRun -> IO Bool
    refreshIfDue o = do
        now <- env.beNow
        case o.orReservation of
            Just rid | diffUTCTime now o.orRefreshedAt >= fromIntegral o.orTtl / 2 -> do
                r <- env.beLedger.lgRefresh o.orBucket rid (addUTCTime (fromIntegral o.orTtl) now)
                case r of
                    Right res -> do
                        trace env (BudgetRefreshed sid o.orBucket rid res.rvExpiresAt)
                        atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orRefreshedAt = now}) sid)
                        pure True
                    Left e -> do
                        traceError env sid "refresh" e
                        pure (not env.beBrought || isPassing e)
            _ -> pure True

    {- §4.2: grow when what is left of the hold, less the wrap-up part, would
    not cover the next turn: the previous turn's amounts and a quarter more,
    since a prompt only grows. -}
    growIfNeeded :: IO (Either Refusal ())
    growIfNeeded = do
        open <- Map.lookup sid <$> readTVarIO env.beRuns
        case open of
            Nothing -> pure (Right ())
            Just o -> case o.orReservation of
                Nothing -> pure (Right ())
                Just rid -> do
                    let remaining d = Map.findWithDefault 0 d o.orHeld - Map.findWithDefault 0 d o.orUsed - Map.findWithDefault 0 d run.runWrapUp
                        estimate = Map.map (* 1.25) (Map.filterWithKey (\d _ -> Map.member d o.orHeld) o.orLastTurn)
                        deficit = Map.filter (> 0) (Map.mapWithKey (\d e -> e - remaining d) estimate)
                    if Map.null deficit
                        then pure (Right ())
                        else do
                            let wanted = Map.unionWith max run.runGrow deficit
                                capped = case run.runMax of
                                    Nothing -> wanted
                                    Just mx -> Map.mapWithKey (\d w -> maybe w (\m -> max 0 (min w (m - Map.findWithDefault 0 d o.orHeld))) (Map.lookup d mx)) wanted
                                stillShort = Map.filterWithKey (\d need -> Map.findWithDefault 0 d capped < need) deficit
                                growBy = Map.filter (> 0) capped
                            if not (Map.null stillShort) && Map.null growBy
                                then do
                                    -- §4.2: reaching run.max is a refused grow.
                                    let r = (refusalFrom MidRun deficit (Shortfall stillShort Map.empty Nothing Nothing)){rfDetail = "run.max reached"}
                                    traceRefusal r
                                    pure (Left r)
                                else do
                                    let k = o.orGrows + 1
                                        txn = sid <> ":" <> rid <> ":grow:" <> Text.pack (show k)
                                    outcome <-
                                        withWait MidRun growBy (env.beLedger.lgGrow o.orBucket rid growBy (Just txn)) $ \res -> do
                                            trace env (BudgetGrown sid o.orBucket growBy rid)
                                            atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orHeld = res.rvAmounts, orGrows = k}) sid)
                                            pure (Right ())
                                    case outcome of
                                        Left r
                                            | r.rfReason `elem` [ReasonUnreachable, ReasonConfig, ReasonKey], policy == UnreachableOpen -> do
                                                -- §8.2: the run continues on what it holds.
                                                trace env (BudgetUnreachable sid "grow" r.rfDetail "open")
                                                atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orGrows = k}) sid)
                                                pure (Right ())
                                            | otherwise -> do
                                                when (r.rfReason `elem` [ReasonUnreachable, ReasonConfig, ReasonKey]) $ traceRefusal r
                                                pure (Left r)
                                        Right () -> pure (Right ())

    -- The local account: held dimensions are debited in memory; the others are reported.
    debit :: (LlmResponse, [LlmToolCall]) -> IO ()
    debit out = do
        let (amounts, estimated) = usageAmounts report completion out
        open <- Map.lookup sid <$> readTVarIO env.beRuns
        let held = maybe Map.empty (\o -> if isJust o.orReservation then o.orHeld else Map.empty) open
            (local, reported) = Map.partitionWithKey (\d _ -> Map.member d held) amounts
        atomically $ modifyTVar' env.beRuns (Map.adjust (\o -> o{orUsed = Map.unionWith (+) o.orUsed local, orLastTurn = amounts, orTurns = o.orTurns + 1}) sid)
        unless (Map.null reported) $ do
            key <- completionKey
            enqueueReport env ab.abBucket ab.abClass sid (Just key) reported (metadata env ab sid "llm") estimated

    completionKey :: IO Text
    completionKey = (\u -> sid <> ":" <> u <> ":llm") <$> shortId

emptyReport :: ReportConfig
emptyReport = ReportConfig Nothing Map.empty Nothing Map.empty Nothing

-- | A completion with one more system note.
withNote :: LlmCompletion -> Text -> LlmCompletion
withNote c note = let SystemPrompt p = c.completePrompt in c{completePrompt = SystemPrompt (p <> "\n\n" <> note)}

-- | The idempotency key of a completion's report.
completionKeyFor :: Text -> IO Text
completionKeyFor sid = (\u -> sid <> ":" <> u <> ":llm") <$> shortId

shortId :: IO Text
shortId = UUID.toText <$> UUID.nextRandom

{- | What a completion used, per dimension of the agent's @report@ (§3),
and whether it was estimated: a provider that returns no usage is counted
from bytes, four to a token (Q4).
-}
usageAmounts :: ReportConfig -> LlmCompletion -> (LlmResponse, [LlmToolCall]) -> (Amounts, Bool)
usageAmounts report completion (rsp, calls) =
    let (usage, estimated) = case rsp.responseTokenUsage of
            Just u -> (tokenFields u, False)
            Nothing -> (estimate, True)
        tokens = Map.fromListWith (+) [(d, Map.findWithDefault 0 f usage) | (f, d) <- Map.toList report.reportTokens]
        turns = maybe Map.empty (\d -> Map.singleton d 1) report.reportTurns
        cost = case report.reportCost of
            Nothing -> Map.empty
            Just c -> Map.singleton c.costDimension (sum [p * Map.findWithDefault 0 f usage / 1_000_000 | (f, p) <- Map.toList c.costPerMillion])
     in (Map.unionsWith (+) [turns, tokens, cost], estimated)
  where
    tokenFields :: TokenUsage -> Map TokenField Double
    tokenFields u =
        Map.fromList
            [ (TokPrompt, fromIntegral u.tokenPromptTokens)
            , (TokCompletion, fromIntegral u.tokenCompletionTokens)
            , (TokTotal, fromIntegral u.tokenTotalTokens)
            , (TokCached, maybe 0 fromIntegral u.tokenCachedTokens)
            , (TokThinking, maybe 0 fromIntegral u.tokenThinkingTokens)
            ]
    estimate :: Map TokenField Double
    estimate =
        let SystemPrompt p = completion.completePrompt
            inBytes =
                Text.length p
                    + fromIntegral (LByteString.length (Aeson.encode completion.completeConversationHistory))
                    + fromIntegral (LByteString.length (Aeson.encode (map snd completion.completeToolResponses)))
                    + maybe 0 (fromIntegral . LByteString.length . Aeson.encode) completion.completeQuery
            outBytes = maybe 0 Text.length rsp.responseText + maybe 0 Text.length rsp.responseThinking + fromIntegral (LByteString.length (Aeson.encode calls))
            prompt = fromIntegral inBytes / 4
            compl = fromIntegral outBytes / 4
         in Map.fromList [(TokPrompt, prompt), (TokCompletion, compl), (TokTotal, prompt + compl), (TokCached, 0), (TokThinking, 0)]

{- | The metadata of every request (§3): the fleet's labels and the agent's
own, then ours (agent, session, model, kind), our values cut so the whole
stays under buckette's 1 KiB.
-}
usageMetadata :: BudgetEnv -> AgentBudget -> Text -> Text -> Metadata
usageMetadata = metadata

metadata :: BudgetEnv -> AgentBudget -> Text -> Text -> Metadata
metadata env ab sid kind =
    let caller = Map.union (maybe Map.empty (.reportMetadata) ab.abConfig.budgetReport) env.beLabels
        ours = Map.fromList [("agent", ab.abSlug), ("session", sid), ("model", ab.abModel), ("kind", kind)]
        cut = Map.map (Text.take 96) ours
     in KeyMap.fromList [(Key.fromText k, Aeson.String v) | (k, v) <- Map.toList (Map.union cut caller)]

-------------------------------------------------------------------------------
-- Reporting, off the loop's path
-------------------------------------------------------------------------------

data ReportJob = ReportJob
    { rjBucket :: BucketId
    , rjSession :: Text
    , rjRequest :: ConsumeRequest
    , rjEstimated :: Bool
    }

{- | The commit of a hold that did not go through: what was used, by the hold
or, once that is over, as a report under 'cjKey'.
-}
data CommitJob = CommitJob
    { cjBucket :: BucketId
    , cjClass :: Maybe Text
    , cjSession :: Text
    , cjReservation :: ReservationId
    , cjKey :: Text
    , cjAmounts :: Amounts
    , cjMetadata :: Metadata
    -- ^ The commit's.
    , cjReportMetadata :: Metadata
    , cjEnd :: Text
    }

-- | What waits to be told to buckette.
data OutboxJob = OutboxReport ReportJob | OutboxCommit CommitJob

{- | Reports go through one queue and one sender thread: in order, never
on the session's path, never failing it (§3). 'flushReporter' waits for
them before the process exits. The process's own drops one that fails; that
of a budget a session brought keeps it ("System.Agents.Budget.Session").
-}
data Reporter = Reporter
    { rpPut :: OutboxJob -> IO ()
    , rpPending :: TVar Int
    }

newReporter :: Ledger -> Tracer IO BudgetTrace -> IO Reporter
newReporter ledger tracer = do
    q <- newTQueueIO
    pending <- newTVarIO 0
    _ <- forkIO $ forever $ do
        ReportJob bucket sid req estimated <- atomically (readTQueue q)
        r <- try (ledger.lgConsume bucket req)
        case r of
            Left (e :: SomeException) -> runTracer tracer (BudgetReportDropped bucket (Text.pack (show e)))
            Right (Left e) -> runTracer tracer (BudgetReportDropped bucket (ledgerErrorText e))
            Right (Right outcome) -> traceOutcome (runTracer tracer) (ReportJob bucket sid req estimated) outcome
        atomically $ modifyTVar' pending (subtract 1)
    let put = \case
            OutboxReport job -> atomically (modifyTVar' pending (+ 1) >> writeTQueue q job)
            OutboxCommit job -> put (OutboxReport (reportOfCommit job))
    pure (Reporter put pending)

-- | Trace a report that was taken, and what the bucket did not book of it.
traceOutcome :: (BudgetTrace -> IO ()) -> ReportJob -> ConsumeOutcome -> IO ()
traceOutcome say (ReportJob bucket sid req estimated) outcome = do
    say (BudgetReported sid bucket req.crqClass req.crqAmounts estimated)
    case outcome of
        Consumed got _ prot ->
            forM_ (Map.toList req.crqAmounts) $ \(d, asked) -> do
                let booked = Map.findWithDefault asked d got
                when (booked < asked) $
                    say (BudgetOverrun sid bucket d (asked - booked) (maybe False (.prProtected) prot))
        ConsumeRefused sf ->
            forM_ (Map.toList sf.sfShort) $ \(d, x) -> say (BudgetOverrun sid bucket d x (isProtected sf))

-- | The report that stands for a commit whose hold is over.
reportOfCommit :: CommitJob -> ReportJob
reportOfCommit job = ReportJob job.cjBucket job.cjSession (ConsumeRequest (Map.filter (> 0) job.cjAmounts) True job.cjClass (Just job.cjKey) job.cjReportMetadata) False

{- | A commit failed. The process's budget reports the use instead. One a
session brought tries the commit again first: its answer may have been lost,
and then the use is counted already.
-}
commitLost :: BudgetEnv -> CommitJob -> IO ()
commitLost env job
    | env.beBrought = env.beReporter.rpPut (OutboxCommit job)
    | otherwise = unless (Map.null (Map.filter (> 0) job.cjAmounts)) $ env.beReporter.rpPut (OutboxCommit job)

enqueueReport :: BudgetEnv -> BucketId -> Maybe Text -> Text -> Maybe Text -> Amounts -> Metadata -> Bool -> IO ()
enqueueReport env bucket cls sid key amounts meta estimated = do
    -- One that may be sent twice needs a key.
    key' <- if env.beBrought then Just <$> maybe (completionKeyFor sid) pure key else pure key
    env.beReporter.rpPut (OutboxReport (ReportJob bucket sid (ConsumeRequest amounts True cls key' meta) estimated))

-- | Wait, at most this many seconds, for the reports still queued.
flushReporter :: BudgetEnv -> Int -> IO ()
flushReporter env secs = do
    timeout <- registerDelay (secs * 1_000_000)
    void $ atomically $ do
        n <- readTVar env.beReporter.rpPending
        expired <- readTVar timeout
        unless (n <= 0 || expired) retry

-------------------------------------------------------------------------------
-- Traces
-------------------------------------------------------------------------------

trace :: BudgetEnv -> BudgetTrace -> IO ()
trace env = traceTo env.beTracer

-- | Trace to a tracer and to the sinks.
traceTo :: Tracer IO BudgetTrace -> BudgetTrace -> IO ()
traceTo tracer t = do
    runTracer tracer t
    sinks <- readIORef budgetSinksRef
    forM_ (Map.elems sinks) ($ t)

-- | Trace a refusal and remember it as the session's last one (§9).
traceRefusalOf :: BudgetEnv -> Text -> BucketId -> Maybe Text -> Refusal -> IO ()
traceRefusalOf env sid bucket cls r = do
    recordRefusal env sid r
    trace env $
        BudgetRefusal
            sid
            bucket
            cls
            ( case r.rfReason of
                ReasonExhausted -> "exhausted"
                ReasonProtected -> "protected"
                ReasonUnreachable -> "unreachable"
                ReasonConfig -> "config"
                ReasonKey -> "key_refused"
                ReasonRunLimit -> "run_limit"
            )
            (if r.rfStage == AtStart then "at_start" else "mid_run")
            r.rfRequested
            r.rfShort
            r.rfFloor
            r.rfEta
            (refusalActionText r.rfAction)

recordRefusal :: BudgetEnv -> Text -> Refusal -> IO ()
recordRefusal env sid r = atomically $ modifyTVar' env.beLastRefusals (Map.insert sid r)

lastRefusal :: BudgetEnv -> Text -> IO (Maybe Refusal)
lastRefusal env sid = Map.lookup sid <$> readTVarIO env.beLastRefusals

{- | Where else budget traces go (§9, slice 13): the server turns those of
its sessions into @budget.*@ events. Process-wide, like the setting.
-}
budgetSinksRef :: IORef (Map Int (BudgetTrace -> IO ()))
budgetSinksRef = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE budgetSinksRef #-}

-- | Add a sink; the action returned removes it.
registerBudgetSink :: (BudgetTrace -> IO ()) -> IO (IO ())
registerBudgetSink sink = do
    k <- atomicModifyIORef' budgetSinksRef (\m -> let k = maybe 0 ((+ 1) . fst) (Map.lookupMax m) in (Map.insert k sink m, k))
    pure (atomicModifyIORef' budgetSinksRef (\m -> (Map.delete k m, ())))

traceError :: BudgetEnv -> Text -> Text -> LedgerError -> IO ()
traceError env sid op e
    | isPassing e = trace env (BudgetUnreachable sid op (ledgerErrorText e) (unreachableText env.beOnUnreachable))
    | otherwise = trace env (BudgetConfigError sid op (ledgerErrorText e))

-------------------------------------------------------------------------------
-- For tool budgets
-------------------------------------------------------------------------------

-- | The prefix of the transaction id of a tool call's hold: @<session>:tool:@.
toolHoldPrefix :: Text -> Text
toolHoldPrefix sid = sid <> ":tool:"

-- | Whether a hold is a tool call's (its transaction id says so).
isToolHold :: Reservation -> Bool
isToolHold res = maybe False (":tool:" `Text.isInfixOf`) res.rvTransactionId

-- | Whether a hold is a run's: anything but a tool call's or a helper's (§7.2).
isRunHold :: Reservation -> Bool
isRunHold res = not (isToolHold res) && not (maybe False (childHoldMarker `Text.isInfixOf`) res.rvTransactionId)

-- | What the transaction id of a helper's own hold carries (§7.2, §7.3).
childHoldMarker :: Text
childHoldMarker = ":child:"


-- | The open run of a session, if it has one.
openRun :: BudgetEnv -> Text -> IO (Maybe OpenRun)
openRun env sid = Map.lookup sid <$> readTVarIO env.beRuns

runMetadata :: BudgetEnv -> AgentBudget -> Text -> Text -> Metadata
runMetadata = metadata

budgetTrace :: BudgetEnv -> BudgetTrace -> IO ()
budgetTrace = trace

budgetTraceError :: BudgetEnv -> Text -> Text -> LedgerError -> IO ()
budgetTraceError = traceError

newShortId :: IO Text
newShortId = shortId

{- | §6.4: tool resources on dimensions the run already holds are taken from
the run's hold, in memory, instead of a hold of their own; the hold grows
(under @run.grow@ and @run.max@) when what is left of it, less the wrap-up
part, does not cover them. A run that goes on unreserved only counts them.
The 'Refusal' is the refused grow; its action is the tool's to choose.
-}
holdFromRun :: BudgetEnv -> RunConfig -> Text -> Amounts -> IO (Either Refusal ())
holdFromRun env run sid amounts = do
    mo <- openRun env sid
    case mo of
        Nothing -> pure (Right ())
        Just o -> case o.orReservation of
            Nothing -> debitRun >> pure (Right ())
            Just rid -> do
                let remaining d = Map.findWithDefault 0 d o.orHeld - Map.findWithDefault 0 d o.orUsed - Map.findWithDefault 0 d run.runWrapUp
                    deficit = Map.filter (> 0) (Map.mapWithKey (\d a -> a - remaining d) amounts)
                if Map.null deficit
                    then debitRun >> pure (Right ())
                    else do
                        let wanted = Map.unionWith max (Map.filterWithKey (\d _ -> Map.member d deficit) run.runGrow) deficit
                            capped = case run.runMax of
                                Nothing -> wanted
                                Just mx -> Map.mapWithKey (\d w -> maybe w (\m -> max 0 (min w (m - Map.findWithDefault 0 d o.orHeld))) (Map.lookup d mx)) wanted
                            stillShort = Map.filterWithKey (\d need -> Map.findWithDefault 0 d capped < need) deficit
                            refusal reason short eta prot detail =
                                Refusal reason MidRun ActStop amounts short eta prot detail
                        if not (Map.null stillShort)
                            then pure (Left (refusal ReasonExhausted stillShort Nothing Nothing "run.max reached"))
                            else do
                                let k = o.orGrows + 1
                                    txn = sid <> ":" <> rid <> ":grow:" <> Text.pack (show k)
                                    growBy = Map.filter (> 0) capped
                                r <- env.beLedger.lgGrow o.orBucket rid growBy (Just txn)
                                case r of
                                    Right (Reserved res) -> do
                                        trace env (BudgetGrown sid o.orBucket growBy rid)
                                        atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orHeld = res.rvAmounts, orGrows = k}) sid)
                                        debitRun
                                        pure (Right ())
                                    Right (ReserveRefused sf) ->
                                        pure (Left (refusal (if isProtected sf then ReasonProtected else ReasonExhausted) sf.sfShort sf.sfEta ((.prFloor) <$> sf.sfProtection) ""))
                                    Left e ->
                                        pure (Left (refusal (errorReason e) Map.empty Nothing Nothing (ledgerErrorText e)))
  where
    debitRun = atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orUsed = Map.unionWith (+) x.orUsed amounts}) sid)

{- | The other half of 'holdFromRun', once the call is over: the run's
account keeps what the call really used of what it took.
-}
settleFromRun :: BudgetEnv -> Text -> Amounts -> Amounts -> IO ()
settleFromRun env sid taken actual =
    let delta = Map.unionWith (+) actual (Map.map negate taken)
     in atomically $ modifyTVar' env.beRuns (Map.adjust (\x -> x{orUsed = Map.unionWith (+) x.orUsed delta}) sid)

{- | §6.5 @stop@: the session's run stops before its next completion, with
this refusal, as a refused grow under @midRun: "stop"@ does.
-}
stopForTool :: BudgetEnv -> Text -> Refusal -> IO ()
stopForTool env sid r = atomically $ modifyTVar' env.beToolStops (Map.insert sid r{rfAction = ActStop, rfStage = MidRun})

{- | Slice 12, "settle on durable restart": the tool holds this session has
that no call of this process owns were left by a process that stopped
mid-call. A call started again after a restart ('WithRerunOnRestart')
adopts its hold before this looks; every other one ended without a result
(it is reported orphaned), so its hold is given back, as a failed call's.
-}
releaseLostToolHolds :: BudgetEnv -> BucketId -> Text -> IO ()
releaseLostToolHolds env bucketId sid = do
    found <- env.beLedger.lgActiveHolds bucketId ("session", sid)
    case found of
        Left e -> traceError env sid "list holds" e
        Right holds ->
            forM_ (filter isToolHold holds) $ \res -> do
                inFlight <- readTVarIO env.beToolCalls
                let owned = any (\k -> maybe False ((toolHoldPrefix sid <> Text.drop (Text.length sid + 1) k <> ":") `Text.isPrefixOf`) res.rvTransactionId) (Set.toList inFlight)
                unless owned $ do
                    r <- env.beLedger.lgRelease bucketId res.rvId
                    case r of
                        Right () -> trace env (BudgetReleased sid bucketId res.rvId "tool call lost in a restart")
                        Left e -> traceError env sid "release" e

-------------------------------------------------------------------------------
-- Shares of a caller's budget (§7)
-------------------------------------------------------------------------------

-- | How a helper's share is held (§7).
data ShareKind
    = -- | The caller is in @mode: "report"@: the helper reports on its bucket.
      ShareReport
    | -- | @"inherit"@: the helper draws on its caller's account, with no share of its own.
      ShareInherit
    | -- | §7.1: a share taken out of the caller's account, in memory.
      ShareCarved
    | -- | §7.2 (a lower class), or a detached helper (D7): a reservation of its own.
      ShareReserved
    | -- | §7.3: a child bucket split from the caller's.
      ShareSplit
    deriving (Show, Eq)

shareKindText :: ShareKind -> Text
shareKindText = \case
    ShareReport -> "report"
    ShareInherit -> "inherit"
    ShareCarved -> "carve"
    ShareReserved -> "reserve"
    ShareSplit -> "split"

{- | What a caller gave one of its helpers (§7): where the helper spends,
under which class, how much at most, and what it used.
-}
data Share = Share
    { shParent :: Text
    -- ^ The caller's session id.
    , shParentSlug :: Text
    , shChildSlug :: Text
    , shKind :: ShareKind
    , shBucket :: BucketId
    -- ^ Where the helper spends: the caller's bucket, or its split child.
    , shParentBucket :: BucketId
    , shClass :: Maybe Text
    , shLimit :: Amounts
    -- ^ The share: the most the helper may use of each dimension.
    , shTaken :: Amounts
    -- ^ What a carve took from the caller's account, given back when the call ends.
    , shReservation :: Maybe ReservationId
    , shLedger :: Maybe Ledger
    -- ^ A ledger with a key confined to the split child (@scopedKey@).
    , shScopedKey :: Bool
    , shUsed :: Amounts
    , shLastTurn :: Amounts
    , shReport :: ReportConfig
    -- ^ How the helper's completions are counted.
    , shWrapUp :: Amounts
    -- ^ The helper's own @run.wrapUp@: what a last wrap-up turn is paid with.
    , shTtl :: Int
    , shRefreshedAt :: UTCTime
    , shPerRun :: Bool
    {- ^ A detached helper: its share is held for each of its runs, settled
    when the run ends and taken again when the next one starts (D7).
    -}
    , shStopped :: Maybe Refusal
    , shToken :: Text
    -- ^ The call's own id for the share (transaction ids, metadata).
    }

lookupShare :: BudgetEnv -> Text -> IO (Maybe Share)
lookupShare env sid = Map.lookup sid <$> readTVarIO env.beShares

{- | When a helper's run ends: a share held as a reservation of its own is
committed (what was used, at most the hold), and a detached helper's share
is made ready to be taken again at its next run (a split child is
reclaimed). The refusal a wrap-up ended the run with, if any.
-}
settleShareRun :: BudgetEnv -> Text -> Text -> IO (Maybe Refusal)
settleShareRun env sid why = do
    found <- lookupShare env sid
    case found of
        Nothing -> pure Nothing
        Just sh -> do
            forM_ sh.shReservation $ \rid -> commitShare env sid sh rid why
            reclaimed <-
                if sh.shPerRun && sh.shKind == ShareSplit && sh.shBucket /= sh.shParentBucket
                    then reclaimSplit env sid sh >> pure True
                    else pure False
            atomically $
                modifyTVar' env.beShares $
                    Map.adjust
                        ( \x ->
                            x
                                { shReservation = Nothing
                                , shUsed = if sh.shKind `elem` [ShareReserved, ShareSplit] then Map.empty else x.shUsed
                                , shStopped = if sh.shPerRun then Nothing else x.shStopped
                                , shBucket = if reclaimed then x.shParentBucket else x.shBucket
                                , shLedger = if reclaimed then Nothing else x.shLedger
                                }
                        )
                        sid
            pure sh.shStopped

{- | Commit a helper's own hold: what it used of each held dimension, at most
the hold; the excess is reported.
-}
commitShare :: BudgetEnv -> Text -> Share -> ReservationId -> Text -> IO ()
commitShare env sid sh rid why = do
    let ledger = fromMaybe env.beLedger sh.shLedger
        committed = Map.mapWithKey (\d h -> min h (Map.findWithDefault 0 d sh.shUsed)) sh.shLimit
        excess = Map.filter (> 0) (Map.mapWithKey (\d u -> u - Map.findWithDefault 0 d sh.shLimit) (Map.filterWithKey (\d _ -> Map.member d sh.shLimit) sh.shUsed))
        freed = Map.unionWith (-) sh.shLimit committed
        meta = KeyMap.fromList ["agent" .= sh.shChildSlug, "parent" .= sh.shParentSlug, "session" .= sid, "kind" .= ("child" :: Text), "end" .= why]
    r <- ledger.lgCommit sh.shBucket rid committed meta
    case r of
        Right () -> trace env (BudgetSettled sid sh.shBucket rid committed freed why)
        Left e -> do
            traceError env sid "commit" e
            commitLost env (CommitJob sh.shBucket sh.shClass sid rid (sid <> ":" <> rid <> ":settle") committed meta meta why)
    unless (Map.null excess) $
        enqueueReport env sh.shBucket sh.shClass sid (Just (sid <> ":" <> rid <> ":excess")) excess meta False

-- | Give a split child bucket back to its parent (§7.3).
reclaimSplit :: BudgetEnv -> Text -> Share -> IO ()
reclaimSplit env sid sh = do
    r <- env.beLedger.lgReclaim sh.shBucket
    case r of
        Right () -> trace env (BudgetReclaimed sid sh.shParentBucket sh.shBucket)
        Left e -> traceError env sid "reclaim" e

{- | A session's budget as the server's session JSON and the @budget@
capability show it (§9): the open run (class, held, used), the share its
caller gave it, the last refusal. With @withIds@ unset (for the model),
amounts only: no bucket, no class.
-}
sessionBudgetView :: BudgetEnv -> Bool -> Text -> IO (Maybe Aeson.Value)
sessionBudgetView env withIds sid = do
    run <- openRun env sid
    share <- lookupShare env sid
    refusal <- lastRefusal env sid
    budgeted <- sessionBudget env sid
    let ids kvs = if withIds then kvs else []
        runView = case run of
            Nothing -> []
            Just o ->
                [ "run"
                    .= Aeson.object
                        ( ids ["bucket" .= o.orBucket, "class" .= o.orClass]
                            <> [ "reserved" .= isJust o.orReservation
                               , "held" .= o.orHeld
                               , "used" .= o.orUsed
                               , "left" .= Map.mapWithKey (\d h -> h - Map.findWithDefault 0 d o.orUsed) o.orHeld
                               ]
                        )
                ]
        shareView = case share of
            Nothing -> []
            Just sh ->
                [ "share"
                    .= Aeson.object
                        ( ids ["bucket" .= sh.shBucket, "class" .= sh.shClass, "parent" .= sh.shParent]
                            <> [ "kind" .= shareKindText sh.shKind
                               , "limit" .= sh.shLimit
                               , "used" .= sh.shUsed
                               , "left" .= Map.mapWithKey (\d h -> h - Map.findWithDefault 0 d sh.shUsed) sh.shLimit
                               ]
                        )
                ]
        refusalView = case refusal of
            Nothing -> []
            Just r ->
                [ "last_refusal"
                    .= Aeson.object
                        [ "reason" .= refusalCode r
                        , "stage" .= (if r.rfStage == AtStart then "at_start" else "mid_run" :: Text)
                        , "message" .= refusalMessage r
                        ]
                ]
        classView = ids (maybe [] (\ab -> ["class" .= ab.abClass, "bucket" .= ab.abBucket, "mode" .= ab.abConfig.budgetMode]) budgeted)
        fields = classView <> runView <> shareView <> refusalView
    pure $ if null fields then Nothing else Just (Aeson.object fields)
