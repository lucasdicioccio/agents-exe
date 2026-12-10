{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @BudgetTrace@ (@todos/buckette-integration.md@ §9): what the budget
integration did, for the JSON log. No event carries the key or a tool's
arguments.
-}
module System.Agents.Budget.Trace (
    BudgetTrace (..),
    budgetTraceEvent,
) where

import Data.Aeson (ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time (UTCTime)

import System.Agents.Budget.Ledger (BucketId, Eta, ReservationId, etaText)
import System.Agents.Budget.Types (Amounts, Dimension)

data BudgetTrace
    = BudgetReported {btSession :: Text, btBucket :: BucketId, btClass :: Maybe Text, btAmounts :: Amounts, btEstimated :: Bool}
    | BudgetOverrun {btSession :: Text, btBucket :: BucketId, btDimension :: Dimension, btNotBooked :: Double, btProtected :: Bool}
    | BudgetReserved {btSession :: Text, btBucket :: BucketId, btClass :: Maybe Text, btAmounts :: Amounts, btReservation :: ReservationId, btExpiresAt :: Maybe UTCTime, btAdopted :: Bool}
    | BudgetGrown {btSession :: Text, btBucket :: BucketId, btAmounts :: Amounts, btReservation :: ReservationId}
    | BudgetRefreshed {btSession :: Text, btBucket :: BucketId, btReservation :: ReservationId, btExpiresAt :: Maybe UTCTime}
    | BudgetRefusal
        { btSession :: Text
        , btBucket :: BucketId
        , btClass :: Maybe Text
        , btReason :: Text
        -- ^ @exhausted@, @protected@, @unreachable@ or @config@.
        , btStage :: Text
        -- ^ @at_start@ or @mid_run@.
        , btRequested :: Amounts
        , btShortfall :: Amounts
        , btFloor :: Maybe Amounts
        , btEta :: Maybe Eta
        , btAction :: Text
        }
    | BudgetWaiting {btSession :: Text, btBucket :: BucketId, btSeconds :: Int, btReason :: Text}
    | BudgetSettled {btSession :: Text, btBucket :: BucketId, btReservation :: ReservationId, btCommitted :: Amounts, btFreed :: Amounts, btEndReason :: Text}
    | BudgetUnreserved {btSession :: Text, btBucket :: BucketId, btWhy :: Text}
    | BudgetUnreachable {btSession :: Text, btOperation :: Text, btError :: Text, btPolicy :: Text}
    | BudgetConfigError {btSession :: Text, btOperation :: Text, btError :: Text}
    | BudgetReportDropped {btBucket :: BucketId, btError :: Text}
    | BudgetWouldRefuse {btSession :: Text, btBucket :: BucketId, btClass :: Maybe Text, btShortfall :: Amounts, btProtected :: Bool}
    | BudgetDecision {btSession :: Text, btDecision :: Text, btAuthor :: Maybe Text}
    | BudgetDisabled
    deriving (Show, Eq)

budgetTraceEvent :: BudgetTrace -> Text
budgetTraceEvent = \case
    BudgetReported{} -> "budget.reported"
    BudgetOverrun{} -> "budget.overrun"
    BudgetReserved{} -> "budget.reserved"
    BudgetGrown{} -> "budget.grown"
    BudgetRefreshed{} -> "budget.refreshed"
    BudgetRefusal{} -> "budget.refused"
    BudgetWaiting{} -> "budget.waiting"
    BudgetSettled{} -> "budget.settled"
    BudgetUnreserved{} -> "budget.unreserved"
    BudgetUnreachable{} -> "budget.unreachable"
    BudgetConfigError{} -> "budget.config_error"
    BudgetReportDropped{} -> "budget.report_dropped"
    BudgetWouldRefuse{} -> "budget.would_refuse"
    BudgetDecision{} -> "budget.decision"
    BudgetDisabled -> "budget.disabled"

instance ToJSON BudgetTrace where
    toJSON t =
        Aeson.object $
            ("event" .= budgetTraceEvent t) : case t of
                BudgetReported s b c a e -> ["session" .= s, "bucket" .= b, "class" .= c, "amounts" .= a, "estimated" .= e]
                BudgetOverrun s b d n p -> ["session" .= s, "bucket" .= b, "dimension" .= d, "not_booked" .= n, "protected" .= p]
                BudgetReserved s b c a r x ad -> ["session" .= s, "bucket" .= b, "class" .= c, "amounts" .= a, "reservation" .= r, "expires_at" .= x, "adopted" .= ad]
                BudgetGrown s b a r -> ["session" .= s, "bucket" .= b, "amounts" .= a, "reservation" .= r]
                BudgetRefreshed s b r x -> ["session" .= s, "bucket" .= b, "reservation" .= r, "expires_at" .= x]
                BudgetRefusal s b c reason stage req short fl eta action ->
                    [ "session" .= s
                    , "bucket" .= b
                    , "class" .= c
                    , "reason" .= reason
                    , "stage" .= stage
                    , "requested" .= req
                    , "shortfall" .= short
                    , "action" .= action
                    ]
                        <> catMaybes [("floor" .=) <$> fl, ("eta" .=) . etaText <$> eta]
                BudgetWaiting s b secs reason -> ["session" .= s, "bucket" .= b, "seconds" .= secs, "reason" .= reason]
                BudgetSettled s b r c f why -> ["session" .= s, "bucket" .= b, "reservation" .= r, "committed" .= c, "freed" .= f, "end" .= why]
                BudgetUnreserved s b why -> ["session" .= s, "bucket" .= b, "why" .= why]
                BudgetUnreachable s op e p -> ["session" .= s, "operation" .= op, "error" .= e, "policy" .= p]
                BudgetConfigError s op e -> ["session" .= s, "operation" .= op, "error" .= e]
                BudgetReportDropped b e -> ["bucket" .= b, "error" .= e]
                BudgetWouldRefuse s b c short p -> ["session" .= s, "bucket" .= b, "class" .= c, "shortfall" .= short, "protected" .= p]
                BudgetDecision s d a -> ["session" .= s, "decision" .= d, "author" .= a]
                BudgetDisabled -> []
