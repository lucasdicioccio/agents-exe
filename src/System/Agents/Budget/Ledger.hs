{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The ledger agents-exe spends from (@todos/buckette-integration.md@,
slice 2): the few buckette calls the integration makes, as one record of
functions. "System.Agents.Budget.Http" implements it against a tenant,
"System.Agents.Budget.Memory" in memory (with class floors) for tests.

Outcomes keep buckette's distinction between a refusal (a 'Shortfall':
nothing was taken, and whether a class floor did it) and an error
('LedgerError': unreachable, or a configuration error such as a wrong key or
an unknown class, which is never a shortfall and never waited on).
-}
module System.Agents.Budget.Ledger (
    Ledger (..),
    BucketId,
    ReservationId,
    Metadata,

    -- * Requests
    ConsumeRequest (..),
    ReserveRequest (..),

    -- * Outcomes
    Protection (..),
    Eta (..),
    etaSeconds,
    etaText,
    Shortfall (..),
    isProtected,
    ConsumeOutcome (..),
    Reservation (..),
    ReserveOutcome (..),
    LedgerError (..),
    ledgerErrorText,
    isUnreachable,
    isKeyRefused,
    isPassing,

    -- * Reads
    KeyInfo (..),
    BucketInfo (..),
    DimensionInfo (..),
    ClassFloorInfo (..),
    BucketClasses (..),

    -- * Delegation
    SplitRequest (..),
) where

import qualified Data.Aeson as Aeson
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

import System.Agents.Budget.Types (Amounts, Dimension)

type BucketId = Text
type ReservationId = Text

-- | Metadata sent with a request (at most 1 KiB once encoded).
type Metadata = Aeson.Object

-- | A consume or a check (@POST /buckets/:id/consume@, @.../check@).
data ConsumeRequest = ConsumeRequest
    { crqAmounts :: Amounts
    , crqPartial :: Bool
    -- ^ @Partial@ (never fails) when set, @Strict@ otherwise.
    , crqClass :: Maybe Text
    , crqIdempotencyKey :: Maybe Text
    , crqMetadata :: Metadata
    }
    deriving (Show, Eq)

-- | A reservation (@POST /buckets/:id/reservations@).
data ReserveRequest = ReserveRequest
    { rrqAmounts :: Amounts
    , rrqClass :: Maybe Text
    , rrqExpiresAt :: UTCTime
    , rrqTransactionId :: Maybe Text
    , rrqMetadata :: Metadata
    }
    deriving (Show, Eq)

-- | A split (@POST /buckets/:id/split@), for later slices.
data SplitRequest = SplitRequest
    { spqAllocation :: Amounts
    , spqIdempotencyKey :: Maybe Text
    , spqExpiresAt :: Maybe UTCTime
    , spqMetadata :: Metadata
    }
    deriving (Show, Eq)

-- | @coProtection@ / @roProtection@: the class floor that applied.
data Protection = Protection
    { prClass :: Text
    , prFloor :: Amounts
    , prProtected :: Bool
    -- ^ The balance alone would have served the request: the floor held it back.
    }
    deriving (Show, Eq)

-- | When a refused request could succeed.
data Eta
    = EtaAt Int
    -- ^ Seconds from the answer.
    | EtaNever Text
    | EtaUnknown Text
    deriving (Show, Eq)

etaSeconds :: Eta -> Maybe Int
etaSeconds (EtaAt s) = Just s
etaSeconds _ = Nothing

etaText :: Eta -> Text
etaText = \case
    EtaAt s -> "in " <> Text.pack (show s) <> "s"
    EtaNever why -> "never (" <> why <> ")"
    EtaUnknown why -> "unknown (" <> why <> ")"

-- | A refusal: nothing was taken.
data Shortfall = Shortfall
    { sfShort :: Amounts
    -- ^ Per short dimension, what was missing.
    , sfAvailable :: Amounts
    -- ^ buckette's @coAvailable@: the requested amounts of the dimensions that had enough.
    , sfEta :: Maybe Eta
    , sfProtection :: Maybe Protection
    }
    deriving (Show, Eq)

-- | Whether a class floor, not the allowance, refused it (§4.4).
isProtected :: Shortfall -> Bool
isProtected s = maybe False (.prProtected) s.sfProtection

data ConsumeOutcome
    = Consumed
        { coConsumed :: Amounts
        , coRemaining :: Amounts
        , coProtection :: Maybe Protection
        }
    | ConsumeRefused Shortfall
    deriving (Show, Eq)

data Reservation = Reservation
    { rvId :: ReservationId
    , rvAmounts :: Amounts
    , rvExpiresAt :: Maybe UTCTime
    , rvTransactionId :: Maybe Text
    }
    deriving (Show, Eq)

data ReserveOutcome
    = Reserved Reservation
    | ReserveRefused Shortfall
    deriving (Show, Eq)

{- | Why a call did not get an answer about the budget (§8.2). Only
'LedgerUnreachable' is about the network or the tenant's state; the rest
are configuration errors, never shortfalls.
-}
data LedgerError
    = -- | Connection, TLS, timeout, 5xx, 429, @tenant_on_hold@, @tenant_moved@.
      LedgerUnreachable Text
    | -- | 401, @wrong_key_kind@, a 404 bucket, a class error: the code and the message.
      LedgerConfigError Text Text
    | {- | The key a session brought is refused (or is not there): the code and
      the message. A new key may come, so what it was for can wait.
      -}
      LedgerKeyRefused Text Text
    | -- | A reserve or grow under a transaction id that was already used.
      LedgerTransactionUsed
    | -- | Any other refusal of the request itself: status, code, message.
      LedgerRequestError Int Text Text
    deriving (Show, Eq)

ledgerErrorText :: LedgerError -> Text
ledgerErrorText = \case
    LedgerUnreachable why -> "buckette unreachable: " <> why
    LedgerConfigError code msg -> "budget configuration error: " <> code <> (if Text.null msg then "" else ": " <> msg)
    LedgerKeyRefused code msg -> "the session's buckette key was refused: " <> code <> (if Text.null msg then "" else ": " <> msg)
    LedgerTransactionUsed -> "transaction id already used"
    LedgerRequestError st code msg -> "buckette refused the request (" <> Text.pack (show st) <> " " <> code <> "): " <> msg

isUnreachable :: LedgerError -> Bool
isUnreachable (LedgerUnreachable _) = True
isUnreachable _ = False

isKeyRefused :: LedgerError -> Bool
isKeyRefused (LedgerKeyRefused _ _) = True
isKeyRefused _ = False

-- | Whether the same request may go through later: buckette out of reach, or a key to be replaced.
isPassing :: LedgerError -> Bool
isPassing e = isUnreachable e || isKeyRefused e

-- | What the key says about itself (@GET /tenants/me@).
data KeyInfo = KeyInfo
    { kiTenant :: Text
    , kiScopes :: [Text]
    , kiBucketIds :: [BucketId]
    }
    deriving (Show, Eq)

data DimensionInfo = DimensionInfo
    { diMode :: Text
    -- ^ @Locking@, @Reporting@ or @MeteredOverage@.
    , diAvailable :: Double
    }
    deriving (Show, Eq)

data ClassFloorInfo = ClassFloorInfo
    { cfiFloor :: Double
    , cfiRelease :: Text
    }
    deriving (Show, Eq)

data BucketClasses = BucketClasses
    { bcClasses :: Map Text (Map Dimension ClassFloorInfo)
    , bcDefault :: Maybe Text
    }
    deriving (Show, Eq)

-- | What the probe reads of a bucket (@GET /buckets/:id@).
data BucketInfo = BucketInfo
    { biId :: BucketId
    , biStatus :: Text
    , biDimensions :: Map Dimension DimensionInfo
    , biClasses :: Maybe BucketClasses
    , biHasSchedule :: Bool
    , biHasReservationPolicy :: Bool
    }
    deriving (Show, Eq)

{- | The calls the integration makes. Every function names the bucket; the
class is named on every request that can be refused or clamped (a grow and
a commit inherit the hold's).
-}
data Ledger = Ledger
    { lgHealth :: IO (Either LedgerError ())
    , lgWhoAmI :: IO (Either LedgerError KeyInfo)
    , lgBucket :: BucketId -> IO (Either LedgerError BucketInfo)
    , lgCheck :: BucketId -> ConsumeRequest -> IO (Either LedgerError ConsumeOutcome)
    , lgConsume :: BucketId -> ConsumeRequest -> IO (Either LedgerError ConsumeOutcome)
    , lgReserve :: BucketId -> ReserveRequest -> IO (Either LedgerError ReserveOutcome)
    , lgGrow :: BucketId -> ReservationId -> Amounts -> Maybe Text -> IO (Either LedgerError ReserveOutcome)
    , lgRefresh :: BucketId -> ReservationId -> UTCTime -> IO (Either LedgerError Reservation)
    , lgCommit :: BucketId -> ReservationId -> Amounts -> Metadata -> IO (Either LedgerError ())
    , lgRelease :: BucketId -> ReservationId -> IO (Either LedgerError ())
    , lgHoldStatus :: BucketId -> ReservationId -> IO (Either LedgerError Text)
    -- ^ @active@, @committed@, @cancelled@, @expired@ or @released@.
    , lgEta :: BucketId -> Amounts -> Maybe Text -> IO (Either LedgerError Eta)
    , lgActiveHolds :: BucketId -> (Text, Text) -> IO (Either LedgerError [Reservation])
    -- ^ Active holds whose metadata has this key and value.
    , lgSplit :: BucketId -> SplitRequest -> IO (Either LedgerError BucketId)
    , lgReclaim :: BucketId -> IO (Either LedgerError ())
    , lgScoped :: BucketId -> Text -> UTCTime -> IO (Either LedgerError Ledger)
    {- ^ §7.3 @scopedKey@: mint a key confined to this bucket (@ScopeConsume@
    and @ScopeRead@, expiring at the given time) and give a ledger that uses
    it. The key itself never leaves the ledger.
    -}
    , lgRequest :: Text -> Text -> Maybe Aeson.Value -> IO (Either LedgerError Aeson.Value)
    {- ^ Any other call, by method, path (with its query) and body: the reads
    of @budget status@ and the setup of @budget init@ (slices 13 and 15).
    -}
    }
