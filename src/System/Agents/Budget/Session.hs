{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The budgets sessions bring ("System.Agents.SessionBudget"). Each one is
an account: a 'BudgetEnv' of its own, with the session's bucket, key and
labels. The session that brought it and its helpers, at every depth, are its
members, and everything that reports or reserves looks for the account of its
session first ('getBudgetEnvFor'), then for the process's budget.

The key is in the account's memory and nowhere else. It is read for each
call, so a new one counts from the next call on. No error that leaves the
account's ledger holds it.

Nothing is dropped because buckette or the key fails: reports wait in the
account, in memory, and go out with the same idempotency key as the first
time ('deliver'). They are lost when the process ends first, after six days
(buckette knows an idempotency key for seven), or beyond 'maxWaiting'.
-}
module System.Agents.Budget.Session (
    -- * Looking up
    getBudgetEnvFor,
    getBudgetSettingFor,
    helperReport,

    -- * What the process allows
    SessionBudgets (..),
    BudgetDefaults (..),
    setBudgetDefaults,
    defaultBudgetTracer,
    openSessionBudgets,
    closeSessionBudgets,
    sessionBudgetsAllowed,

    -- * Members
    joinBudget,
    shareBudgetWith,
    leaveBudget,
    giveBudgetKey,
    hasBudgetKey,
    accountView,

    -- * Exposed for tests
    fitMetadata,
    withLabels,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Prod.Tracer (Tracer, silent)
import System.IO.Unsafe (unsafePerformIO)

import System.Agents.Budget.Http (SessionCalls (..), newSessionManager, sessionHttpLedger)
import System.Agents.Budget.Ledger
import System.Agents.Budget.Run
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.SessionBudget

-------------------------------------------------------------------------------
-- Accounts
-------------------------------------------------------------------------------

data KeyState
    = NoKey
    | KeyHeld BudgetKey
    | -- | buckette refused it, with this code. Still tried now and then.
      KeyRefused BudgetKey Text

data Account = Account
    { acBudget :: SessionBudget
    , acEnv :: BudgetEnv
    , acKey :: TVar KeyState
    , acKeyCount :: TVar Int
    -- ^ How many keys were given: an answer to an earlier one says nothing about this one.
    , acJobs :: TVar (Seq (UTCTime, OutboxJob))
    , acPending :: TVar Int
    , acLost :: TVar Int
    , acState :: TVar AccountState
    , acTracer :: Tracer IO BudgetTrace
    }

data AccountState
    = InUse
    | -- | No member: it ends, and its key goes, once nothing waits.
      Closing
    | Ended
    deriving (Eq)

-- | By the session that brought it, and the same for each member.
accountsVar :: TVar (Map Text Account)
accountsVar = unsafePerformIO (newTVarIO Map.empty)
{-# NOINLINE accountsVar #-}

-- | With how a member's use is counted without a @budget@ of its agent ('sbReport').
membersVar :: TVar (Map Text (Account, Maybe ReportConfig))
membersVar = unsafePerformIO (newTVarIO Map.empty)
{-# NOINLINE membersVar #-}

-- | How many servers of this process take a session's budget.
allowedVar :: TVar Int
allowedVar = unsafePerformIO (newTVarIO 0)
{-# NOINLINE allowedVar #-}

-- | The budget a session spends from: the one it or its caller brought, else the process's.
getBudgetEnvFor :: Text -> IO (Maybe BudgetEnv)
getBudgetEnvFor sid =
    getBudgetSettingFor sid >>= \case
        BudgetOn env -> pure (Just env)
        _ -> pure Nothing

getBudgetSettingFor :: Text -> IO BudgetSetting
getBudgetSettingFor sid = Map.lookup sid <$> readTVarIO membersVar >>= maybe getBudgetSetting (pure . BudgetOn . (.acEnv) . fst)

{- | How the use of a helper's session is counted under a brought budget, when
no share of its caller's says so (any more): 'sbReport'.
-}
helperReport :: Text -> IO (Maybe ReportConfig)
helperReport sid = (>>= snd) . Map.lookup sid <$> readTVarIO membersVar

-------------------------------------------------------------------------------
-- What the process allows
-------------------------------------------------------------------------------

-- | The process's budget options that hold for a session's budget too.
data BudgetDefaults = BudgetDefaults
    { bdTracer :: Tracer IO BudgetTrace
    , bdDryRun :: Bool
    , bdOnUnreachable :: Maybe Unreachable
    , bdTimeoutMs :: Maybe Int
    , bdRetries :: Maybe Int
    }

budgetDefaultsRef :: IORef BudgetDefaults
budgetDefaultsRef = unsafePerformIO (newIORef (BudgetDefaults silent False Nothing Nothing Nothing))
{-# NOINLINE budgetDefaultsRef #-}

setBudgetDefaults :: BudgetDefaults -> IO ()
setBudgetDefaults = writeIORef budgetDefaultsRef

-- | Where a session's budget is traced when it has no account here.
defaultBudgetTracer :: IO (Tracer IO BudgetTrace)
defaultBudgetTracer = (.bdTracer) <$> readIORef budgetDefaultsRef

-- | A server that takes the budgets sessions bring, for one address.
data SessionBudgets = SessionBudgets
    { sbsUrl :: Text
    , sbsLedger :: IO (Either LedgerError Text) -> Ledger
    -- ^ A ledger that asks for its key before each call.
    , sbsDefaults :: BudgetDefaults
    }

-- | Take the budgets sessions bring, at this address only ('readBudgetUrl').
openSessionBudgets :: Text -> IO SessionBudgets
openSessionBudgets url = do
    defaults <- readIORef budgetDefaultsRef
    mgr <- newSessionManager (fromMaybe 5000 defaults.bdTimeoutMs)
    atomically $ modifyTVar' allowedVar (+ 1)
    pure (SessionBudgets url (sessionHttpLedger . SessionCalls mgr url (fromMaybe 2 defaults.bdRetries)) defaults)

{- | At the end: what waits has a few seconds to go out. What is left then is
lost, each report with a trace.
-}
closeSessionBudgets :: SessionBudgets -> IO ()
closeSessionBudgets server = do
    atomically $ modifyTVar' allowedVar (subtract 1)
    timeout <- registerDelay 5_000_000
    accounts <- filter ((== server.sbsUrl) . (.acBudget.sbUrl)) . Map.elems <$> readTVarIO accountsVar
    -- One that waits before its next try, tries now.
    atomically $ forM_ accounts $ \ac -> modifyTVar' ac.acKeyCount (+ 1)
    forM_ accounts $ \ac -> do
        atomically $ do
            n <- readTVar ac.acPending
            key <- readTVar ac.acKey
            expired <- readTVar timeout
            check (n <= 0 || expired || case key of KeyHeld _ -> False; _ -> True)
        left <- atomically $ do
            writeTVar ac.acKey NoKey
            writeTVar ac.acState Ended
            modifyTVar' membersVar (Map.filter ((/= ac.acBudget.sbRoot) . (.acBudget.sbRoot) . fst))
            modifyTVar' accountsVar (Map.delete ac.acBudget.sbRoot)
            swapTVar ac.acJobs Seq.empty
        forM_ left $ \(_, job) -> lose ac "the server stopped" job

-- | Whether an agent with a @budget@ may load without the process's buckette.
sessionBudgetsAllowed :: IO Bool
sessionBudgetsAllowed = (> 0) <$> readTVarIO allowedVar

-------------------------------------------------------------------------------
-- Members
-------------------------------------------------------------------------------

{- | The session spends from this budget from now on, with the account of the
session that brought it. Without a server that takes its address, the account
has no key and gets none: its use waits, and goes nowhere else.
-}
joinBudget :: Maybe SessionBudgets -> Text -> SessionBudget -> IO ()
joinBudget server sid budget = do
    fresh <- newAccount server budget
    mine <- atomically $ do
        accounts <- readTVar accountsVar
        case Map.lookup budget.sbRoot accounts of
            Just ac | sameBudget ac.acBudget budget -> enter ac >> pure False
            previous -> do
                -- One that was replaced still sends what waits in it.
                forM_ previous $ \ac -> writeTVar ac.acState Closing
                modifyTVar' accountsVar (Map.insert budget.sbRoot fresh)
                enter fresh
                pure True
    when mine $ void $ forkIO $ sender fresh
  where
    enter ac = writeTVar ac.acState InUse >> modifyTVar' membersVar (Map.insert sid (ac, budget.sbReport))

-- | A helper spends from the budget its caller's session brought, if it did.
shareBudgetWith :: Text -> Text -> IO ()
shareBudgetWith caller helper = atomically $ do
    members <- readTVar membersVar
    forM_ (Map.lookup caller members) $ \(ac, _) -> writeTVar membersVar (Map.insert helper (ac, Nothing) members)

{- | The session is no longer in memory. With the last member the account
ends, and its key with it, once what waits is sent.
-}
leaveBudget :: Text -> IO ()
leaveBudget sid = atomically $ do
    members <- readTVar membersVar
    forM_ (Map.lookup sid members) $ \(ac, _) -> do
        let rest = Map.delete sid members
        writeTVar membersVar rest
        unless (hasMember ac rest) $ modifyTVar' ac.acState (\st -> if st == InUse then Closing else st)

hasMember :: Account -> Map Text (Account, a) -> Bool
hasMember ac = any (\(m, _) -> m.acKey == ac.acKey)

-- | A new key for the account of this session; what waits is sent with it.
giveBudgetKey :: Text -> BudgetKey -> IO ()
giveBudgetKey sid key = do
    given <- atomically $ do
        found <- Map.lookup sid <$> readTVar membersVar
        case found of
            Nothing -> pure Nothing
            Just (ac, _) -> do
                before <- readTVar ac.acKey
                case before of
                    KeyHeld k | k == key -> pure Nothing
                    _ -> do
                        writeTVar ac.acKey (KeyHeld key)
                        modifyTVar' ac.acKeyCount (+ 1)
                        waiting <- readTVar ac.acPending
                        pure (Just (ac, waiting))
    forM_ given $ \(ac, waiting) -> traceTo ac.acTracer (BudgetKeySet ac.acBudget.sbRoot ac.acBudget.sbBucket waiting)

-- | Whether the account of this session has a key, accepted or not.
hasBudgetKey :: Text -> IO Bool
hasBudgetKey sid =
    Map.lookup sid <$> readTVarIO membersVar >>= \case
        Nothing -> pure False
        Just (ac, _) ->
            readTVarIO ac.acKey >>= \case
                NoKey -> pure False
                _ -> pure True

-- | What a client may know of a session's budget. Never the key.
accountView :: Text -> SessionBudget -> IO [Aeson.Pair]
accountView sid budget = do
    found <- Map.lookup sid <$> readTVarIO membersVar
    state <- case found of
        Nothing -> pure ["key" .= ("missing" :: Text), "waiting" .= (0 :: Int), "lost" .= (0 :: Int)]
        Just (ac, _) -> do
            key <- readTVarIO ac.acKey
            waiting <- readTVarIO ac.acPending
            lost <- readTVarIO ac.acLost
            let keyState = case key of
                    NoKey -> ["key" .= ("missing" :: Text)]
                    KeyHeld _ -> ["key" .= ("held" :: Text)]
                    KeyRefused _ code -> ["key" .= ("refused" :: Text), "key_error" .= code]
            pure (keyState <> ["waiting" .= waiting, "lost" .= lost])
    pure (["source" .= ("session" :: Text), "url" .= budget.sbUrl, "bucket" .= budget.sbBucket, "labels" .= budget.sbLabels] <> state)

newAccount :: Maybe SessionBudgets -> SessionBudget -> IO Account
newAccount server budget = do
    processDefaults <- readIORef budgetDefaultsRef
    key <- newTVarIO NoKey
    count <- newTVarIO 0
    jobs <- newTVarIO Seq.empty
    pending <- newTVarIO 0
    lost <- newTVarIO 0
    state <- newTVarIO InUse
    let defaults = maybe processDefaults (.sbsDefaults) server
        tracer = defaults.bdTracer
        currentKey =
            readTVarIO key >>= \case
                NoKey -> pure (Left (LedgerKeyRefused "no_key" "the session has no key now: send one with the next request"))
                KeyHeld k -> pure (Right (revealBudgetKey k))
                KeyRefused k _ -> pure (Right (revealBudgetKey k))
        calls = case server of
            Just s | s.sbsUrl == budget.sbUrl -> s.sbsLedger currentKey
            -- Not an address this server may call: the key is never there.
            _ -> offLedger
        cfg = emptyBucketteConfig{bkBucket = Just budget.sbBucket, bkOnUnreachable = defaults.bdOnUnreachable}
        put job = do
            now <- getCurrentTime
            kept <- atomically $ do
                st <- readTVar state
                if st == Ended
                    then pure False
                    else True <$ (modifyTVar' jobs (Seq.|> (now, job)) >> modifyTVar' pending (+ 1))
            unless kept $ loseWith tracer lost "its session is over" job
    env <- budgetEnvWith (Reporter put pending) True (sessionLedger budget key count tracer pending (settling jobs) calls) cfg defaults.bdDryRun tracer
    pure
        Account
            { acBudget = budget
            , acEnv = env{beSleep = \secs -> readTVarIO count >>= \before -> waitForKey count before secs}
            , acKey = key
            , acKeyCount = count
            , acJobs = jobs
            , acPending = pending
            , acLost = lost
            , acState = state
            , acTracer = tracer
            }

-- | The holds that a commit in the queue is to settle.
settling :: TVar (Seq (UTCTime, OutboxJob)) -> STM [ReservationId]
settling jobs = do
    waiting <- readTVar jobs
    pure [c.cjReservation | (_, OutboxCommit c) <- toList waiting]

-- | Sleep so many seconds, or until there is another key than the given one.
waitForKey :: TVar Int -> Int -> Int -> IO ()
waitForKey count before secs = do
    timeout <- registerDelay (secs * 1_000_000)
    atomically $ do
        now <- readTVar count
        expired <- readTVar timeout
        check (expired || now /= before)

-------------------------------------------------------------------------------
-- The ledger of an account
-------------------------------------------------------------------------------

-- | For an address this server may not call: nothing is sent.
offLedger :: Ledger
offLedger =
    Ledger
        { lgHealth = no
        , lgWhoAmI = no
        , lgBucket = const no
        , lgCheck = \_ _ -> no
        , lgConsume = \_ _ -> no
        , lgReserve = \_ _ -> no
        , lgGrow = \_ _ _ _ -> no
        , lgRefresh = \_ _ _ -> no
        , lgCommit = \_ _ _ _ -> no
        , lgRelease = \_ _ -> no
        , lgHoldStatus = \_ _ -> no
        , lgEta = \_ _ _ -> no
        , lgActiveHolds = \_ _ -> no
        , lgSplit = \_ _ -> no
        , lgReclaim = const no
        , lgScoped = \_ _ _ -> no
        , lgRequest = \_ _ _ -> no
        }
  where
    no :: IO (Either LedgerError a)
    no = pure (Left (LedgerKeyRefused "no_key" "this server does not report to the session's address"))

{- | The calls of an account: the session's labels on everything that is
counted, a refused key noticed, and the key taken out of what buckette says.
-}
sessionLedger :: SessionBudget -> TVar KeyState -> TVar Int -> Tracer IO BudgetTrace -> TVar Int -> STM [ReservationId] -> Ledger -> Ledger
sessionLedger budget key count tracer pending ending l = self
  where
    self =
        l
            { lgHealth = watched l.lgHealth
            , lgWhoAmI = watched l.lgWhoAmI
            , lgBucket = watched . onBucket . l.lgBucket
            , lgCheck = \b r -> watched (onBucket (l.lgCheck b r{crqMetadata = labelled r.crqMetadata}))
            , lgConsume = \b r -> watched (onBucket (l.lgConsume b r{crqMetadata = labelled r.crqMetadata}))
            , lgReserve = \b r -> watched (onBucket (l.lgReserve b r{rrqMetadata = labelled r.rrqMetadata}))
            , lgGrow = \b rid a t -> watched (l.lgGrow b rid a t)
            , lgRefresh = \b rid at -> watched (l.lgRefresh b rid at)
            , lgCommit = \b rid a m -> watched (l.lgCommit b rid a (labelled m))
            , lgRelease = \b rid -> watched (l.lgRelease b rid)
            , lgHoldStatus = \b rid -> watched (l.lgHoldStatus b rid)
            , lgEta = \b a c -> watched (l.lgEta b a c)
            , -- Not one whose settling waits: a run that took it up would lose
              -- it under its feet. Asked first: a settling that is done by the
              -- time buckette answers has ended its hold.
              lgActiveHolds = \b kv -> do
                taken <- atomically ending
                fmap (filter ((`notElem` taken) . (.rvId))) <$> watched (l.lgActiveHolds b kv)
            , lgSplit = \b r -> watched (onBucket (l.lgSplit b r{spqMetadata = labelled r.spqMetadata}))
            , lgReclaim = watched . l.lgReclaim
            , -- The session's key is the narrow one already.
              lgScoped = \_ _ _ -> pure (Right self)
            , lgRequest = \m p b -> watched (l.lgRequest m p b)
            }

    labelled = withLabels budget.sbLabels

    -- A bucket the key cannot see: as good as a refused key.
    onBucket :: IO (Either LedgerError a) -> IO (Either LedgerError a)
    onBucket =
        fmap $ \case
            Left (LedgerConfigError code msg) | "not_found" `Text.isSuffixOf` code -> Left (LedgerKeyRefused "bucket_not_found" msg)
            r -> r

    watched :: IO (Either LedgerError a) -> IO (Either LedgerError a)
    watched act = do
        (used, before) <- atomically ((,) <$> readTVar key <*> readTVar count)
        r <- act
        case (used, r) of
            (NoKey, _) -> pure r
            (_, Left e) -> do
                let e' = without (heldKey used) e
                case e' of
                    LedgerKeyRefused code _ | code `notElem` ["no_key", "consume_only_key"] -> noteRefused used before code
                    _ -> pure ()
                pure (Left e')
            (KeyRefused k _, Right _) -> r <$ atomically (sameKey before (writeTVar key (KeyHeld k)))
            _ -> pure r

    heldKey = \case
        NoKey -> ""
        KeyHeld k -> revealBudgetKey k
        KeyRefused k _ -> revealBudgetKey k

    sameKey before act = readTVar count >>= \now -> when (now == before) act

    noteRefused used before code = case used of
        KeyHeld k -> do
            told <- atomically $ do
                now <- readTVar count
                current <- readTVar key
                case current of
                    KeyHeld _ | now == before -> Just <$> (writeTVar key (KeyRefused k code) >> readTVar pending)
                    _ -> pure Nothing
            forM_ told $ \waiting -> traceTo tracer (BudgetKeyRefused budget.sbRoot budget.sbBucket code waiting)
        _ -> pure ()

    without k = \case
        LedgerUnreachable why -> LedgerUnreachable (clean why)
        LedgerConfigError code msg -> LedgerConfigError (clean code) (clean msg)
        LedgerKeyRefused code msg -> LedgerKeyRefused (clean code) (clean msg)
        LedgerTransactionUsed -> LedgerTransactionUsed
        LedgerRequestError st code msg -> LedgerRequestError st (clean code) (clean msg)
      where
        clean t = if Text.null k then t else Text.replace k "[key]" t

-- | The session's labels win over everything of the same name.
withLabels :: Map Text Text -> Metadata -> Metadata
withLabels labels meta = fitMetadata (Map.keys labels) (KeyMap.fromList [(Key.fromText k, Aeson.String v) | (k, v) <- Map.toList labels] <> meta)

{- | buckette takes 1 KiB of metadata. What an agent's file adds goes first,
the longest of it before the rest; then the server's own values are cut. The
session's labels, its id and a tool call's stay whole.
-}
fitMetadata :: [Text] -> Metadata -> Metadata
fitMetadata labels meta
    | fits meta = meta
    | (k : _) <- sortOn (\k' -> negate (size (KeyMap.lookup k' meta))) extra = fitMetadata labels (KeyMap.delete k meta)
    | otherwise = KeyMap.mapWithKey cut meta
  where
    fits m = size (Just (Aeson.Object m)) <= 1024
    size = LByteString.length . Aeson.encode
    extra = [k | k <- KeyMap.keys meta, Key.toText k `notElem` (labels <> ours)]
    ours = ["agent", "session", "model", "kind", "parent", "tool", "toolCall", "end", "image"]
    cut k = \case
        Aeson.String t | Key.toText k `elem` ["agent", "model", "parent", "tool", "end", "image"], Key.toText k `notElem` labels -> Aeson.String (Text.take 24 t)
        v -> v

-------------------------------------------------------------------------------
-- What waits
-------------------------------------------------------------------------------

-- | The most reports an account keeps; the oldest go first.
maxWaiting :: Int
maxWaiting = 10_000

data Sent = Sent | SentBetter OutboxJob | NotYet | Never Text

{- | Send what waits, oldest first. A job leaves the queue once buckette has
it, so one that is being sent is among those that wait.
-}
sender :: Account -> IO ()
sender ac = go 1
  where
    go :: Int -> IO ()
    go backoff = do
        over <- atomically $ do
            jobs <- readTVar ac.acJobs
            st <- readTVar ac.acState
            members <- readTVar membersVar
            case st of
                Ended -> pure True
                Closing | Seq.null jobs, not (hasMember ac members) -> do
                    writeTVar ac.acState Ended
                    writeTVar ac.acKey NoKey
                    -- Another may have taken its place.
                    modifyTVar' accountsVar (Map.update (\x -> if x.acKey == ac.acKey then Nothing else Just x) ac.acBudget.sbRoot)
                    pure True
                _ -> False <$ check (not (Seq.null jobs))
        unless over $ do
            dropOld
            (jobs, key, given) <- atomically ((,,) <$> readTVar ac.acJobs <*> readTVar ac.acKey <*> readTVar ac.acKeyCount)
            case (toList (Seq.take 1 jobs), key) of
                ([], _) -> go backoff
                (_, NoKey) -> waitForKey ac.acKeyCount given 60 >> go 1
                ((since, job) : _, _) ->
                    (either (\(_ :: SomeException) -> NotYet) id <$> try (deliver ac job)) >>= \case
                        Sent -> settled Nothing >> go 1
                        Never why -> settled Nothing >> lose ac why job >> go 1
                        SentBetter job' -> settled (Just (since, job')) >> go 1
                        NotYet -> do
                            settled (Just (since, job))
                            refused <-
                                readTVarIO ac.acKey >>= \case
                                    KeyHeld _ -> pure False
                                    _ -> pure True
                            waitForKey ac.acKeyCount given (if refused then 60 else backoff)
                            go (min 60 (backoff * 2))

    -- The first one is done with, or goes to the end as something else.
    settled again = atomically $ do
        st <- readTVar ac.acState
        -- The end took what was there.
        unless (st == Ended) $ do
            modifyTVar' ac.acJobs (\js -> maybe id (flip (Seq.|>)) again (Seq.drop 1 js))
            when (isNothing again) $ modifyTVar' ac.acPending (subtract 1)

    dropOld = do
        now <- getCurrentTime
        old <- atomically $ do
            jobs <- readTVar ac.acJobs
            let (stale, fine) = Seq.partition (\(since, _) -> diffUTCTime now since > 6 * 86400) jobs
                (beyond, kept) = Seq.splitAt (Seq.length fine - maxWaiting) fine
            unless (Seq.null stale && Seq.null beyond) $ do
                writeTVar ac.acJobs kept
                modifyTVar' ac.acPending (subtract (Seq.length stale + Seq.length beyond))
            pure (map ((,) "it waited for six days" . snd) (toList stale) <> map ((,) "too many were waiting" . snd) (toList beyond))
        forM_ old $ uncurry (lose ac)

{- | One try. A report has the same idempotency key each time, so one that
was taken though its answer got lost is not counted again. A commit that was
taken says so ('lgHoldStatus'); the use of a hold that is over is reported.
-}
deliver :: Account -> OutboxJob -> IO Sent
deliver ac = \case
    OutboxReport job
        | Map.null (Map.filter (> 0) job.rjRequest.crqAmounts) -> pure Sent
        | otherwise ->
            ledger.lgConsume job.rjBucket job.rjRequest >>= \case
                Right outcome -> Sent <$ traceOutcome (traceTo ac.acTracer) job outcome
                Left (LedgerRequestError st code msg) | st `elem` [400, 409, 413, 422] -> pure (Never (code <> (if Text.null msg then "" else ": " <> msg)))
                Left _ -> pure NotYet
    OutboxCommit job -> do
        let asReport = SentBetter (OutboxReport (reportOfCommit job))
        ledger.lgCommit job.cjBucket job.cjReservation job.cjAmounts job.cjMetadata >>= \case
            Right () -> Sent <$ traceTo ac.acTracer (BudgetSettled job.cjSession job.cjBucket job.cjReservation job.cjAmounts Map.empty job.cjEnd)
            Left e
                | isPassing e -> pure NotYet
                | otherwise ->
                    ledger.lgHoldStatus job.cjBucket job.cjReservation >>= \case
                        Right "committed" -> pure Sent
                        Right "active" -> pure NotYet
                        Right _ -> pure asReport
                        Left (LedgerConfigError code _) | "not_found" `Text.isSuffixOf` code -> pure asReport
                        Left _ -> pure NotYet
  where
    ledger = ac.acEnv.beLedger

lose :: Account -> Text -> OutboxJob -> IO ()
lose ac = loseWith ac.acTracer ac.acLost

loseWith :: Tracer IO BudgetTrace -> TVar Int -> Text -> OutboxJob -> IO ()
loseWith tracer lost why job = do
    atomically $ modifyTVar' lost (+ 1)
    traceTo tracer $ case job of
        OutboxReport r -> BudgetReportLost r.rjSession r.rjBucket r.rjRequest.crqAmounts why
        OutboxCommit c -> BudgetReportLost c.cjSession c.cjBucket c.cjAmounts why
