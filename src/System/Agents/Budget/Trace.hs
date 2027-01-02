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
    | -- | A tool call's own hold (§6.4).
      BudgetToolReserved {btSession :: Text, btBucket :: BucketId, btClass :: Maybe Text, btTool :: Text, btCall :: Text, btAmounts :: Amounts, btReservation :: ReservationId, btExpiresAt :: Maybe UTCTime, btAdopted :: Bool}
    | BudgetToolSettled {btSession :: Text, btBucket :: BucketId, btTool :: Text, btCall :: Text, btReservation :: ReservationId, btCommitted :: Amounts, btFreed :: Amounts, btFailed :: Bool}
    | -- | A tool call refused (§6.5); @btAction@ is what @onRefused@ did.
      BudgetToolRefusal
        { btSession :: Text
        , btBucket :: BucketId
        , btClass :: Maybe Text
        , btTool :: Text
        , btCall :: Text
        , btReason :: Text
        , btRequested :: Amounts
        , btShortfall :: Amounts
        , btFloor :: Maybe Amounts
        , btEta :: Maybe Eta
        , btAction :: Text
        }
    | -- | A hold given back whole: a tool hold a previous process left (slice 12).
      BudgetReleased {btSession :: Text, btBucket :: BucketId, btReservation :: ReservationId, btWhy :: Text}
    | -- | A @reported@ resource the tool did not report (§6.1).
      BudgetReportMissing {btSession :: Text, btTool :: Text, btCall :: Text, btResource :: Text}
    | {- | A @reserve@ resource whose actual amount (reported or measured) is
      above its declared bound: the bound is committed instead.
      -}
      BudgetReportClamped {btSession :: Text, btTool :: Text, btCall :: Text, btResource :: Text, btActual :: Double, btBound :: Double}
    | -- | An MCP tool's @_meta["buckette/resources"]@ that does not parse (§6.2).
      BudgetMetaIgnored {btTool :: Text, btWhy :: Text}
    | -- | A tool resource whose dimension the bucket lacks (§6.3, @unmapped: "ignore"@).
      BudgetUnmapped {btBucket :: BucketId, btTool :: Text, btResource :: Text, btDimension :: Dimension}
    | -- | §7.1: a helper's share taken out of its caller's account (or, @kind@ inherit or report, none taken).
      BudgetCarved {btSession :: Text, btChildSlug :: Text, btKind :: Text, btAmounts :: Amounts}
    | -- | §7.1: what a carved helper did not use, given back to its caller's account.
      BudgetReturned {btSession :: Text, btChildSlug :: Text, btUsed :: Amounts, btReturned :: Amounts}
    | -- | §7.2: a helper's reservation of its own, under its class.
      BudgetDelegatedReserved
        { btSession :: Text
        , btChildSlug :: Text
        , btBucket :: BucketId
        , btCallerClass :: Maybe Text
        , btClass :: Maybe Text
        , btReservation :: ReservationId
        , btAmounts :: Amounts
        }
    | -- | §7.3: a child bucket split for a helper.
      BudgetSplit {btSession :: Text, btChildSlug :: Text, btBucket :: BucketId, btChildBucket :: BucketId, btAmounts :: Amounts, btScopedKey :: Bool}
    | -- | §7.3: a split child bucket given back.
      BudgetReclaimed {btSession :: Text, btBucket :: BucketId, btChildBucket :: BucketId}
    | -- | The key a session brought was refused: once for each key. So many reports wait.
      BudgetKeyRefused {btSession :: Text, btBucket :: BucketId, btCode :: Text, btWaiting :: Int}
    | -- | A session got a (new) key. So many reports waited for it.
      BudgetKeySet {btSession :: Text, btBucket :: BucketId, btWaiting :: Int}
    | -- | Use of a session with its own budget that is not and will not be reported.
      BudgetReportLost {btSession :: Text, btBucket :: BucketId, btAmounts :: Amounts, btWhy :: Text}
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
    BudgetToolReserved{} -> "budget.reserved"
    BudgetToolSettled{} -> "budget.settled"
    BudgetToolRefusal{} -> "budget.refused"
    BudgetReleased{} -> "budget.released"
    BudgetReportMissing{} -> "budget.report_missing"
    BudgetReportClamped{} -> "budget.report_clamped"
    BudgetMetaIgnored{} -> "budget.meta_ignored"
    BudgetUnmapped{} -> "budget.unmapped"
    BudgetCarved{} -> "budget.carved"
    BudgetReturned{} -> "budget.returned"
    BudgetDelegatedReserved{} -> "budget.delegated_reserved"
    BudgetSplit{} -> "budget.split"
    BudgetReclaimed{} -> "budget.reclaimed"
    BudgetKeyRefused{} -> "budget.key_refused"
    BudgetKeySet{} -> "budget.key_set"
    BudgetReportLost{} -> "budget.report_lost"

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
                BudgetToolReserved sess b c tool call a r x ad -> ["session" .= sess, "bucket" .= b, "class" .= c, "tool" .= tool, "tool_call" .= call, "amounts" .= a, "reservation" .= r, "expires_at" .= x, "adopted" .= ad]
                BudgetToolSettled sess b tool call r c f failed -> ["session" .= sess, "bucket" .= b, "tool" .= tool, "tool_call" .= call, "reservation" .= r, "committed" .= c, "freed" .= f, "failed" .= failed]
                BudgetToolRefusal sess b c tool call reason req short fl eta action ->
                    [ "session" .= sess
                    , "bucket" .= b
                    , "class" .= c
                    , "tool" .= tool
                    , "tool_call" .= call
                    , "reason" .= reason
                    , "requested" .= req
                    , "shortfall" .= short
                    , "action" .= action
                    ]
                        <> catMaybes [("floor" .=) <$> fl, ("eta" .=) . etaText <$> eta]
                BudgetReleased sess b r why -> ["session" .= sess, "bucket" .= b, "reservation" .= r, "why" .= why]
                BudgetReportMissing sess tool call r -> ["session" .= sess, "tool" .= tool, "tool_call" .= call, "resource" .= r]
                BudgetReportClamped sess tool call r a b -> ["session" .= sess, "tool" .= tool, "tool_call" .= call, "resource" .= r, "actual" .= a, "bound" .= b]
                BudgetMetaIgnored tool why -> ["tool" .= tool, "why" .= why]
                BudgetUnmapped b tool r d -> ["bucket" .= b, "tool" .= tool, "resource" .= r, "dimension" .= d]
                BudgetCarved sess child kind a -> ["session" .= sess, "child" .= child, "kind" .= kind, "allocation" .= a]
                BudgetReturned sess child u r -> ["session" .= sess, "child" .= child, "used" .= u, "returned" .= r]
                BudgetDelegatedReserved sess child b cc c r a -> ["session" .= sess, "child" .= child, "bucket" .= b, "caller_class" .= cc, "class" .= c, "reservation" .= r, "allocation" .= a]
                BudgetSplit sess child b cb a k -> ["session" .= sess, "child" .= child, "bucket" .= b, "child_bucket" .= cb, "allocation" .= a, "scoped_key" .= k]
                BudgetReclaimed sess b cb -> ["session" .= sess, "bucket" .= b, "child_bucket" .= cb]
                BudgetKeyRefused sess b code n -> ["session" .= sess, "bucket" .= b, "code" .= code, "waiting" .= n]
                BudgetKeySet sess b n -> ["session" .= sess, "bucket" .= b, "waiting" .= n]
                BudgetReportLost sess b a why -> ["session" .= sess, "bucket" .= b, "amounts" .= a, "why" .= why]
