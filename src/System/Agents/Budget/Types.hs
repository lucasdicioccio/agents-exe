{-# LANGUAGE TupleSections #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Configuration of the optional buckette integration
(@todos/buckette-integration.md@, slice 1).

Two levels:

* the agent's @budget@ field ('BudgetConfig'): what is reported, what a run
  holds, how tools and helpers are budgeted. It never names a class or a key.
* the process's @buckette@ block and flags ('BucketteConfig', 'BudgetFlags'):
  where buckette is, the key (a 'SecretSource', never inline), the default
  bucket, the class of each agent.

Everything here is parsed and validated only; "System.Agents.Budget.Run"
acts on it.
-}
module System.Agents.Budget.Types (
    -- * Amounts
    Amounts,
    Dimension,

    -- * The agent's @budget@ field
    BudgetConfig (..),
    BudgetMode (..),
    BucketRef (..),
    ReportConfig (..),
    ContainerReport (..),
    TokenField (..),
    tokenFieldName,
    CostConfig (..),
    RunConfig (..),
    defaultRunConfig,
    OnRefused (..),
    RefusalAction (..),
    refusalActionText,
    Unreachable (..),
    unreachableText,
    ToolsBudgetConfig (..),
    defaultToolsBudgetConfig,
    toolDimension,
    Unmapped (..),
    ToolOnRefused (..),
    DelegationConfig (..),
    DelegationEntry (..),
    Carve (..),

    -- * Tool resources (the @budget@ decorator, @describe@, MCP @_meta@)
    ResourceDecl (..),
    ResourceKind (..),
    ResourceAmount (..),
    ActualSource (..),
    OnFailure (..),

    -- * Decisions (@ask@)
    Decision (..),

    -- * Process configuration
    BucketteConfig (..),
    emptyBucketteConfig,
    BudgetFlags (..),
    emptyBudgetFlags,
    OwnerBudget (..),
    mergeBucketteConfig,

    -- * Limits of one run, counted here
    RunLimits (..),
    countsSomething,

    -- * Validation
    validateBudgetConfig,
    validateBucketteConfig,
    validateResources,
    budgetDimensions,
    validClassName,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Tools.Secrets (SecretSource (..))

-- | A dimension of a bucket (@turns@, @tokens@, @usd@...).
type Dimension = Text

-- | Amounts per dimension.
type Amounts = Map Dimension Double

-------------------------------------------------------------------------------
-- The agent's budget field
-------------------------------------------------------------------------------

-- | @mode@: reporting only (the default) or reservations (§2.3).
data BudgetMode = ModeReport | ModeReserve
    deriving (Show, Eq, Ord)

instance FromJSON BudgetMode where
    parseJSON = Aeson.withText "budget.mode" $ \case
        "report" -> pure ModeReport
        "reserve" -> pure ModeReserve
        other -> fail ("budget.mode: expected \"report\" or \"reserve\", got " <> show other)

instance ToJSON BudgetMode where
    toJSON ModeReport = "report"
    toJSON ModeReserve = "reserve"

-- | @bucket@: an id, or the name of an agent parameter that holds one.
data BucketRef = BucketById Text | BucketByParam Text
    deriving (Show, Eq, Ord)

instance FromJSON BucketRef where
    parseJSON = Aeson.withObject "budget.bucket" $ \o -> do
        mId <- o .:? "id"
        mParam <- o .:? "param"
        case (mId, mParam) of
            (Just i, Nothing) -> pure (BucketById i)
            (Nothing, Just p) -> pure (BucketByParam p)
            _ -> fail "budget.bucket: give exactly one of {\"id\": ...} or {\"param\": ...}"

instance ToJSON BucketRef where
    toJSON (BucketById i) = Aeson.object ["id" .= i]
    toJSON (BucketByParam p) = Aeson.object ["param" .= p]

{- | An agent's @budget@ (§2.3). There is no @class@: the class is process
configuration (§2.2, decision Q12), and a @class@ key is refused with a
message saying so.
-}
data BudgetConfig = BudgetConfig
    { budgetMode :: BudgetMode
    , budgetBucket :: Maybe BucketRef
    , budgetReport :: Maybe ReportConfig
    , budgetRun :: Maybe RunConfig
    , budgetTools :: Maybe ToolsBudgetConfig
    -- ^ Parsed and validated; acted on by later slices (§6).
    , budgetDelegation :: Maybe DelegationConfig
    -- ^ Parsed and validated; acted on by later slices (§7).
    }
    deriving (Show, Eq, Ord)

budgetKeys :: [Text]
budgetKeys = ["mode", "bucket", "report", "run", "tools", "delegation"]

instance FromJSON BudgetConfig where
    parseJSON = Aeson.withObject "budget" $ \o -> do
        when (KeyMap.member "class" o) $
            fail "budget.class: an agent file carries no class. The class is process configuration: buckette.class, buckette.agentClasses or --agent-class SLUG=CLASS (see documentation/budgets.md)"
        rejectUnknown "budget" budgetKeys o
        BudgetConfig
            <$> o .:? "mode" .!= ModeReport
            <*> o .:? "bucket"
            <*> o .:? "report"
            <*> o .:? "run"
            <*> o .:? "tools"
            <*> o .:? "delegation"

instance ToJSON BudgetConfig where
    toJSON b =
        Aeson.object $
            ["mode" .= b.budgetMode]
                <> catMaybes
                    [ ("bucket" .=) <$> b.budgetBucket
                    , ("report" .=) <$> b.budgetReport
                    , ("run" .=) <$> b.budgetRun
                    , ("tools" .=) <$> b.budgetTools
                    , ("delegation" .=) <$> b.budgetDelegation
                    ]

{- | An agent's @runLimits@: what one of its runs may do at most, counted by
this process ("System.Agents.Budget.RunLimits"), with or without buckette.
Independent of @budget@.
-}
data RunLimits = RunLimits
    { rlCompletions :: Maybe Int
    -- ^ @completions@: requests to the model.
    , rlTokens :: Maybe Int
    -- ^ @tokens@: the total the provider reports for them.
    , rlToolCalls :: Map Text Int
    -- ^ @toolCalls@: calls per tool, by the name the model calls it by.
    , rlMaxOutputTokens :: Maybe Int
    -- ^ @maxOutputTokens@: what one completion may write; sent to the provider.
    , rlOnLimit :: RefusalAction
    -- ^ @onLimit@: 'ActStop' (the default) or 'ActDegrade'.
    }
    deriving (Show, Eq, Ord)

-- | Whether there is anything to count, beyond a cap the provider applies.
countsSomething :: RunLimits -> Bool
countsSomething l = isJust l.rlCompletions || isJust l.rlTokens || not (Map.null l.rlToolCalls)

instance FromJSON RunLimits where
    parseJSON = Aeson.withObject "runLimits" $ \o -> do
        rejectUnknown "runLimits" ["completions", "tokens", "toolCalls", "maxOutputTokens", "onLimit"] o
        limits <-
            RunLimits
                <$> o .:? "completions"
                <*> o .:? "tokens"
                <*> o .:? "toolCalls" .!= Map.empty
                <*> o .:? "maxOutputTokens"
                <*> o .:? "onLimit" .!= ActStop
        let positive name = maybe (pure ()) $ \n -> when (n < 1) $ fail ("runLimits." <> name <> " must be at least 1")
        positive "completions" limits.rlCompletions
        positive "tokens" limits.rlTokens
        positive "maxOutputTokens" limits.rlMaxOutputTokens
        when (any (< 0) limits.rlToolCalls) $ fail "runLimits.toolCalls: a limit must not be negative"
        when (limits.rlOnLimit == ActAsk) $ fail "runLimits.onLimit: expected \"stop\" or \"degrade\""
        pure limits

instance ToJSON RunLimits where
    toJSON l =
        Aeson.object $
            catMaybes
                [ ("completions" .=) <$> l.rlCompletions
                , ("tokens" .=) <$> l.rlTokens
                , if Map.null l.rlToolCalls then Nothing else Just ("toolCalls" .= l.rlToolCalls)
                , ("maxOutputTokens" .=) <$> l.rlMaxOutputTokens
                , Just ("onLimit" .= l.rlOnLimit)
                ]

-- | A field of the provider's token usage (§3).
data TokenField = TokPrompt | TokCompletion | TokTotal | TokCached | TokThinking
    deriving (Show, Eq, Ord, Enum, Bounded)

tokenFieldName :: TokenField -> Text
tokenFieldName = \case
    TokPrompt -> "prompt"
    TokCompletion -> "completion"
    TokTotal -> "total"
    TokCached -> "cached"
    TokThinking -> "thinking"

parseTokenField :: Text -> Aeson.Parser TokenField
parseTokenField t = case [f | f <- [minBound .. maxBound], tokenFieldName f == t] of
    (f : _) -> pure f
    [] -> fail ("unknown token field " <> show t <> " (expected prompt, completion, total, cached or thinking)")

parseTokenMap :: Text -> Aeson.Value -> Aeson.Parser (Map TokenField Aeson.Value)
parseTokenMap what = Aeson.withObject (Text.unpack what) $ \o ->
    Map.fromList <$> mapM (\(k, v) -> (,v) <$> parseTokenField (Key.toText k)) (KeyMap.toList o)

tokenMapJSON :: (ToJSON v) => Map TokenField v -> Aeson.Value
tokenMapJSON m = Aeson.object [Key.fromText (tokenFieldName k) .= v | (k, v) <- Map.toList m]

-- | @report@ (§3): which dimension each part of a completion's usage goes to.
data ReportConfig = ReportConfig
    { reportTurns :: Maybe Dimension
    , reportTokens :: Map TokenField Dimension
    , reportCost :: Maybe CostConfig
    , reportMetadata :: Map Text Text
    , reportContainer :: Maybe ContainerReport
    }
    deriving (Show, Eq, Ord)

{- | @report.container@: what the session's container costs, each part to its
dimension. Neither is counted unless it is named here. It is reported as it is
counted, under any @mode@: no run holds it.
-}
data ContainerReport = ContainerReport
    { crSeconds :: Maybe Dimension
    -- ^ The seconds the container ran.
    , crDiskGbHours :: Maybe Dimension
    -- ^ What its snapshots take on the disk, by how long: gigabytes times hours.
    }
    deriving (Show, Eq, Ord)

instance FromJSON ContainerReport where
    parseJSON = Aeson.withObject "budget.report.container" $ \o -> do
        rejectUnknown "budget.report.container" ["seconds", "diskGbHours"] o
        c <- ContainerReport <$> o .:? "seconds" <*> o .:? "diskGbHours"
        when (c == ContainerReport Nothing Nothing) $ fail "budget.report.container: name a dimension for seconds, diskGbHours or both"
        pure c

instance ToJSON ContainerReport where
    toJSON c = Aeson.object (catMaybes [("seconds" .=) <$> c.crSeconds, ("diskGbHours" .=) <$> c.crDiskGbHours])

instance FromJSON ReportConfig where
    parseJSON = Aeson.withObject "budget.report" $ \o -> do
        rejectUnknown "budget.report" ["turns", "tokens", "cost", "metadata", "container"] o
        tokens <- o .:? "tokens" >>= maybe (pure Map.empty) parseDims
        ReportConfig
            <$> o .:? "turns"
            <*> pure tokens
            <*> o .:? "cost"
            <*> o .:? "metadata" .!= Map.empty
            <*> o .:? "container"
      where
        parseDims v = do
            m <- parseTokenMap "budget.report.tokens" v
            traverse parseJSON m

instance ToJSON ReportConfig where
    toJSON r =
        Aeson.object $
            catMaybes
                [ ("turns" .=) <$> r.reportTurns
                , if Map.null r.reportTokens then Nothing else Just ("tokens" .= tokenMapJSON r.reportTokens)
                , ("cost" .=) <$> r.reportCost
                , if Map.null r.reportMetadata then Nothing else Just ("metadata" .= r.reportMetadata)
                , ("container" .=) <$> r.reportContainer
                ]

-- | @report.cost@: money derived from the usage, per million tokens.
data CostConfig = CostConfig
    { costDimension :: Dimension
    , costPerMillion :: Map TokenField Double
    }
    deriving (Show, Eq, Ord)

instance FromJSON CostConfig where
    parseJSON = Aeson.withObject "budget.report.cost" $ \o -> do
        rejectUnknown "budget.report.cost" ["dimension", "perMillion"] o
        per <- o .: "perMillion" >>= parseTokenMap "budget.report.cost.perMillion" >>= traverse parseJSON
        CostConfig <$> o .: "dimension" <*> pure per

instance ToJSON CostConfig where
    toJSON c = Aeson.object ["dimension" .= c.costDimension, "perMillion" .= tokenMapJSON c.costPerMillion]

-- | What to do when buckette says no (§4.4).
data RefusalAction = ActStop | ActAsk | ActDegrade
    deriving (Show, Eq, Ord)

refusalActionText :: RefusalAction -> Text
refusalActionText = \case
    ActStop -> "stop"
    ActAsk -> "ask"
    ActDegrade -> "degrade"

instance FromJSON RefusalAction where
    parseJSON = Aeson.withText "onRefused action" $ \case
        "stop" -> pure ActStop
        "ask" -> pure ActAsk
        "degrade" -> pure ActDegrade
        other -> fail ("expected \"stop\", \"ask\" or \"degrade\", got " <> show other)

instance ToJSON RefusalAction where
    toJSON = Aeson.String . refusalActionText

-- | @run.onRefused@.
data OnRefused = OnRefused
    { orAtStart :: RefusalAction
    , orMidRun :: RefusalAction
    , orWaitSeconds :: Int
    }
    deriving (Show, Eq, Ord)

defaultOnRefused :: OnRefused
defaultOnRefused = OnRefused ActStop ActStop 0

instance FromJSON OnRefused where
    parseJSON = Aeson.withObject "budget.run.onRefused" $ \o -> do
        rejectUnknown "budget.run.onRefused" ["atStart", "midRun", "waitSeconds"] o
        OnRefused
            <$> o .:? "atStart" .!= ActStop
            <*> o .:? "midRun" .!= ActStop
            <*> o .:? "waitSeconds" .!= 0

instance ToJSON OnRefused where
    toJSON r = Aeson.object ["atStart" .= r.orAtStart, "midRun" .= r.orMidRun, "waitSeconds" .= r.orWaitSeconds]

-- | @onUnreachable@ (§8.2).
data Unreachable = UnreachableOpen | UnreachableClosed
    deriving (Show, Eq, Ord)

unreachableText :: Unreachable -> Text
unreachableText UnreachableOpen = "open"
unreachableText UnreachableClosed = "closed"

instance FromJSON Unreachable where
    parseJSON = Aeson.withText "onUnreachable" $ \case
        "open" -> pure UnreachableOpen
        "closed" -> pure UnreachableClosed
        other -> fail ("onUnreachable: expected \"open\" or \"closed\", got " <> show other)

instance ToJSON Unreachable where
    toJSON = Aeson.String . unreachableText

-- | @run@ (§4): the reservation a run takes, keeps and settles.
data RunConfig = RunConfig
    { runHold :: Amounts
    , runGrow :: Amounts
    , runMax :: Maybe Amounts
    , runTtlSeconds :: Int
    , runWrapUp :: Amounts
    , runOnRefused :: OnRefused
    , runOnUnreachable :: Maybe Unreachable
    , runSettleEvery :: Maybe Int
    -- ^ Parsed; acted on by slice 12.
    , runAnnounce :: Maybe Double
    {- ^ @announce.below@ (§9, slice 13): one system note to the model when
    what the run may still use falls under this fraction of what it may
    hold at most.
    -}
    }
    deriving (Show, Eq, Ord)

defaultRunConfig :: RunConfig
defaultRunConfig = RunConfig Map.empty Map.empty Nothing 900 Map.empty defaultOnRefused Nothing Nothing Nothing

instance FromJSON RunConfig where
    parseJSON = Aeson.withObject "budget.run" $ \o -> do
        rejectUnknown "budget.run" ["hold", "grow", "max", "ttlSeconds", "wrapUp", "onRefused", "onUnreachable", "settleEvery", "announce"] o
        announce <-
            o .:? "announce" >>= \case
                Nothing -> pure Nothing
                Just v -> flip (Aeson.withObject "budget.run.announce") v $ \a -> do
                    rejectUnknown "budget.run.announce" ["below"] a
                    Just <$> a .: "below"
        RunConfig
            <$> o .:? "hold" .!= Map.empty
            <*> o .:? "grow" .!= Map.empty
            <*> o .:? "max"
            <*> o .:? "ttlSeconds" .!= 900
            <*> o .:? "wrapUp" .!= Map.empty
            <*> o .:? "onRefused" .!= defaultOnRefused
            <*> o .:? "onUnreachable"
            <*> o .:? "settleEvery"
            <*> pure announce

instance ToJSON RunConfig where
    toJSON r =
        Aeson.object $
            [ "hold" .= r.runHold
            , "grow" .= r.runGrow
            , "ttlSeconds" .= r.runTtlSeconds
            , "wrapUp" .= r.runWrapUp
            , "onRefused" .= r.runOnRefused
            ]
                <> catMaybes
                    [ ("max" .=) <$> r.runMax
                    , ("onUnreachable" .=) <$> r.runOnUnreachable
                    , ("settleEvery" .=) <$> r.runSettleEvery
                    , (\b -> "announce" .= Aeson.object ["below" .= b]) <$> r.runAnnounce
                    ]

-- | @tools.unmapped@ (§6.3).
data Unmapped = UnmappedIgnore | UnmappedError
    deriving (Show, Eq, Ord)

-- | @tools.onRefused@ (§6.5), also the values of @delegation.onRefused@.
data ToolOnRefused = ToolTell | ToolWait | ToolDefer | ToolStop
    deriving (Show, Eq, Ord)

instance FromJSON ToolOnRefused where
    parseJSON = Aeson.withText "onRefused" $ \case
        "tell" -> pure ToolTell
        "wait" -> pure ToolWait
        "defer" -> pure ToolDefer
        "stop" -> pure ToolStop
        other -> fail ("onRefused: expected tell, wait, defer or stop, got " <> show other)

instance ToJSON ToolOnRefused where
    toJSON = \case
        ToolTell -> "tell"
        ToolWait -> "wait"
        ToolDefer -> "defer"
        ToolStop -> "stop"

-- | @tools@ (§6.3).
data ToolsBudgetConfig = ToolsBudgetConfig
    { tbMap :: Map Text (Maybe Dimension)
    , tbUnmapped :: Unmapped
    , tbOnRefused :: ToolOnRefused
    , tbHoldTtlSeconds :: Maybe Int
    , tbOnUnreachable :: Maybe Unreachable
    , tbWaitSeconds :: Maybe Int
    {- ^ How long @onRefused: "wait"@ retries before telling the model (§6.5);
    60 when absent.
    -}
    }
    deriving (Show, Eq, Ord)

instance FromJSON ToolsBudgetConfig where
    parseJSON = Aeson.withObject "budget.tools" $ \o -> do
        rejectUnknown "budget.tools" ["map", "unmapped", "onRefused", "holdTtlSeconds", "onUnreachable", "waitSeconds"] o
        unmapped <-
            (o .:? "unmapped" :: Aeson.Parser (Maybe Text)) >>= \case
                Nothing -> pure UnmappedIgnore
                Just "ignore" -> pure UnmappedIgnore
                Just "error" -> pure UnmappedError
                Just other -> fail ("budget.tools.unmapped: expected \"ignore\" or \"error\", got " <> show other)
        ToolsBudgetConfig
            <$> o .:? "map" .!= Map.empty
            <*> pure unmapped
            <*> o .:? "onRefused" .!= ToolTell
            <*> o .:? "holdTtlSeconds"
            <*> o .:? "onUnreachable"
            <*> o .:? "waitSeconds"

instance ToJSON ToolsBudgetConfig where
    toJSON t =
        Aeson.object $
            [ "map" .= t.tbMap
            , "unmapped" .= (case t.tbUnmapped of UnmappedIgnore -> "ignore" :: Text; UnmappedError -> "error")
            , "onRefused" .= t.tbOnRefused
            ]
                <> catMaybes [("holdTtlSeconds" .=) <$> t.tbHoldTtlSeconds, ("onUnreachable" .=) <$> t.tbOnUnreachable, ("waitSeconds" .=) <$> t.tbWaitSeconds]

-- | @tools@ when the agent's budget has none.
defaultToolsBudgetConfig :: ToolsBudgetConfig
defaultToolsBudgetConfig = ToolsBudgetConfig Map.empty UnmappedIgnore ToolTell Nothing Nothing Nothing

{- | The dimension a tool's resource name goes to (§6.3): @tools.map@'s
entry, else the same name; 'Nothing' when the map drops it (@null@).
-}
toolDimension :: ToolsBudgetConfig -> Text -> Maybe Dimension
toolDimension t name = fromMaybe (Just name) (Map.lookup name t.tbMap)

-- | How a helper's share is taken (§7).
data Carve = CarveHold | CarveReserve | CarveSplit
    deriving (Show, Eq, Ord)

instance FromJSON Carve where
    parseJSON = Aeson.withText "carve" $ \case
        "hold" -> pure CarveHold
        "reserve" -> pure CarveReserve
        "split" -> pure CarveSplit
        other -> fail ("carve: expected hold, reserve or split, got " <> show other)

instance ToJSON Carve where
    toJSON = \case
        CarveHold -> "hold"
        CarveReserve -> "reserve"
        CarveSplit -> "split"

-- | One entry of @delegation@ (§7).
data DelegationEntry
    = DelegInherit
    | DelegNone
    | DelegShare
        { dsAllocation :: Maybe Amounts
        , dsFraction :: Maybe Double
        , dsMax :: Maybe Amounts
        , dsCarve :: Maybe Carve
        , dsScopedKey :: Bool
        }
    deriving (Show, Eq, Ord)

instance FromJSON DelegationEntry where
    parseJSON (Aeson.String "inherit") = pure DelegInherit
    parseJSON (Aeson.String "none") = pure DelegNone
    parseJSON v = flip (Aeson.withObject "delegation entry") v $ \o -> do
        rejectUnknown "delegation entry" ["allocation", "fraction", "max", "carve", "scopedKey"] o
        DelegShare
            <$> o .:? "allocation"
            <*> o .:? "fraction"
            <*> o .:? "max"
            <*> o .:? "carve"
            <*> o .:? "scopedKey" .!= False

instance ToJSON DelegationEntry where
    toJSON DelegInherit = "inherit"
    toJSON DelegNone = "none"
    toJSON d =
        Aeson.object $
            catMaybes
                [ ("allocation" .=) <$> d.dsAllocation
                , ("fraction" .=) <$> d.dsFraction
                , ("max" .=) <$> d.dsMax
                , ("carve" .=) <$> d.dsCarve
                , if d.dsScopedKey then Just ("scopedKey" .= True) else Nothing
                ]

-- | @delegation@ (§7).
data DelegationConfig = DelegationConfig
    { dcDefault :: Maybe DelegationEntry
    , dcAgents :: Map Text DelegationEntry
    , dcOnRefused :: ToolOnRefused
    , dcOnUnreachable :: Maybe Unreachable
    }
    deriving (Show, Eq, Ord)

instance FromJSON DelegationConfig where
    parseJSON = Aeson.withObject "budget.delegation" $ \o -> do
        rejectUnknown "budget.delegation" ["default", "agents", "onRefused", "onUnreachable"] o
        DelegationConfig
            <$> o .:? "default"
            <*> o .:? "agents" .!= Map.empty
            <*> o .:? "onRefused" .!= ToolTell
            <*> o .:? "onUnreachable"

instance ToJSON DelegationConfig where
    toJSON d =
        Aeson.object $
            ["agents" .= d.dcAgents, "onRefused" .= d.dcOnRefused]
                <> catMaybes [("default" .=) <$> d.dcDefault, ("onUnreachable" .=) <$> d.dcOnUnreachable]

-------------------------------------------------------------------------------
-- Tool resources
-------------------------------------------------------------------------------

-- | @kind@ of a declared resource (§6.1); @none@ silences one (§6.3).
data ResourceKind = KindReport | KindReserve | KindConsume | KindHold | KindNone
    deriving (Show, Eq, Ord)

instance FromJSON ResourceKind where
    parseJSON = Aeson.withText "resource kind" $ \case
        "report" -> pure KindReport
        "reserve" -> pure KindReserve
        "consume" -> pure KindConsume
        "hold" -> pure KindHold
        "none" -> pure KindNone
        other -> fail ("resource kind: expected report, reserve, consume, hold or none, got " <> show other)

instance ToJSON ResourceKind where
    toJSON = \case
        KindReport -> "report"
        KindReserve -> "reserve"
        KindConsume -> "consume"
        KindHold -> "hold"
        KindNone -> "none"

-- | @amount@: a number, or taken from the call's arguments.
data ResourceAmount
    = AmountFixed Double
    | AmountArg {amountArg :: Text, amountScale :: Double, amountDefault :: Maybe Double}
    deriving (Show, Eq, Ord)

instance FromJSON ResourceAmount where
    parseJSON (Aeson.Number n) = pure (AmountFixed (realToFrac n))
    parseJSON v = flip (Aeson.withObject "resource amount") v $ \o ->
        AmountArg <$> o .: "arg" <*> o .:? "scale" .!= 1 <*> o .:? "default"

instance ToJSON ResourceAmount where
    toJSON (AmountFixed n) = toJSON n
    toJSON (AmountArg a s d) = Aeson.object (["arg" .= a, "scale" .= s] <> catMaybes [("default" .=) <$> d])

-- | @actual@: where the real amount comes from.
data ActualSource = ActualDeclared | ActualMeasured | ActualReported
    deriving (Show, Eq, Ord)

instance FromJSON ActualSource where
    parseJSON = Aeson.withText "actual" $ \case
        "declared" -> pure ActualDeclared
        "measured" -> pure ActualMeasured
        "reported" -> pure ActualReported
        other -> fail ("actual: expected declared, measured or reported, got " <> show other)

instance ToJSON ActualSource where
    toJSON = \case
        ActualDeclared -> "declared"
        ActualMeasured -> "measured"
        ActualReported -> "reported"

-- | @on_failure@ of a @reserve@ resource.
data OnFailure = FailureRelease | FailureCommit
    deriving (Show, Eq, Ord)

instance FromJSON OnFailure where
    parseJSON = Aeson.withText "on_failure" $ \case
        "release" -> pure FailureRelease
        "commit" -> pure FailureCommit
        other -> fail ("on_failure: expected release or commit, got " <> show other)

instance ToJSON OnFailure where
    toJSON FailureRelease = "release"
    toJSON FailureCommit = "commit"

-- | One declared resource of a tool call (§6.1), in the tool's own names.
data ResourceDecl = ResourceDecl
    { rdName :: Text
    , rdKind :: ResourceKind
    , rdAmount :: Maybe ResourceAmount
    , rdActual :: Maybe ActualSource
    , rdOnFailure :: Maybe OnFailure
    }
    deriving (Show, Eq, Ord)

instance FromJSON ResourceDecl where
    parseJSON = Aeson.withObject "resource" $ \o -> do
        rejectUnknown "resource" ["name", "kind", "amount", "actual", "on_failure"] o
        d <-
            ResourceDecl
                <$> o .: "name"
                <*> o .: "kind"
                <*> o .:? "amount"
                <*> o .:? "actual"
                <*> o .:? "on_failure"
        when (d.rdKind `elem` [KindReserve, KindConsume, KindHold] && isNothing d.rdAmount) $
            fail ("resource " <> show d.rdName <> ": a " <> show (Aeson.encode d.rdKind) <> " resource needs an amount")
        when (d.rdKind == KindReport && isNothing d.rdAmount && isNothing d.rdActual) $
            fail ("resource " <> show d.rdName <> ": a report resource needs an amount or an actual")
        pure d

instance ToJSON ResourceDecl where
    toJSON d =
        Aeson.object $
            ["name" .= d.rdName, "kind" .= d.rdKind]
                <> catMaybes [("amount" .=) <$> d.rdAmount, ("actual" .=) <$> d.rdActual, ("on_failure" .=) <$> d.rdOnFailure]

-------------------------------------------------------------------------------
-- Decisions
-------------------------------------------------------------------------------

{- | What a person or a client decided about a run that @onRefused: ask@
paused (§4.4): ask again, run unreserved for N turns (reporting only), or
stay stopped. JSON: @{"decision": "retry"}@, @{"decision": "unreserved",
"turns": 5}@, @{"decision": "stop"}@.
-}
data Decision
    = DecideRetry
    | DecideUnreserved Int
    | DecideStop
    deriving (Show, Eq)

instance FromJSON Decision where
    parseJSON = Aeson.withObject "budget decision" $ \o -> do
        d <- o .: "decision"
        case (d :: Text) of
            "retry" -> pure DecideRetry
            "stop" -> pure DecideStop
            "unreserved" -> do
                n <- o .: "turns"
                when (n <= 0) $ fail "budget decision: turns must be positive"
                pure (DecideUnreserved n)
            other -> fail ("budget decision: expected retry, unreserved or stop, got " <> show other)

instance ToJSON Decision where
    toJSON = \case
        DecideRetry -> Aeson.object ["decision" .= ("retry" :: Text)]
        DecideStop -> Aeson.object ["decision" .= ("stop" :: Text)]
        DecideUnreserved n -> Aeson.object ["decision" .= ("unreserved" :: Text), "turns" .= n]

-------------------------------------------------------------------------------
-- Process configuration
-------------------------------------------------------------------------------

{- | The @buckette@ block of @agents-exe.cfg.json@ (§2.2). Every field is
optional here; flags win over it ('mergeBucketteConfig').
-}
data BucketteConfig = BucketteConfig
    { bkUrl :: Maybe Text
    , bkKey :: Maybe SecretSource
    , bkBucket :: Maybe Text
    , bkClass :: Maybe Text
    , bkAgentClasses :: Map Text Text
    , bkLabels :: Map Text Text
    , bkOnUnreachable :: Maybe Unreachable
    , bkTimeoutMs :: Maybe Int
    , bkRetries :: Maybe Int
    , bkOwnerBudgets :: Map Text OwnerBudget
    {- ^ @--owner-budget OWNER=BUCKET[:CLASS]@ (§2.2, slice 13): the bucket
    and class of an owner's sessions on @agents-server@. Flags only.
    -}
    }
    deriving (Show, Eq)

-- | An owner's bucket and, optionally, class (@--owner-budget@).
data OwnerBudget = OwnerBudget
    { obBucket :: Text
    , obClass :: Maybe Text
    }
    deriving (Show, Eq)

emptyBucketteConfig :: BucketteConfig
emptyBucketteConfig = BucketteConfig Nothing Nothing Nothing Nothing Map.empty Map.empty Nothing Nothing Nothing Map.empty

instance FromJSON BucketteConfig where
    parseJSON = Aeson.withObject "buckette" $ \o -> do
        rejectUnknown "buckette" ["url", "key", "bucket", "class", "agentClasses", "labels", "onUnreachable", "timeoutMs", "retries"] o
        BucketteConfig
            <$> o .:? "url"
            <*> o .:? "key"
            <*> o .:? "bucket"
            <*> o .:? "class"
            <*> o .:? "agentClasses" .!= Map.empty
            <*> o .:? "labels" .!= Map.empty
            <*> o .:? "onUnreachable"
            <*> o .:? "timeoutMs"
            <*> o .:? "retries"
            <*> pure Map.empty

-- | The process flags (§2.2, §8.1, §8.3). They win over the file.
data BudgetFlags = BudgetFlags
    { bfUrl :: Maybe Text
    , bfKeyId :: Maybe Text
    -- ^ An id in the @--api-keys@ file.
    , bfBucket :: Maybe Text
    , bfClass :: Maybe Text
    , bfOnUnreachable :: Maybe Unreachable
    , bfDryRun :: Bool
    , bfNoBudget :: Bool
    , bfAgentClasses :: [(Text, Text)]
    , bfOwnerBudgets :: [(Text, OwnerBudget)]
    -- ^ @--owner-budget@, @agents-server@ only.
    }
    deriving (Show, Eq)

emptyBudgetFlags :: BudgetFlags
emptyBudgetFlags = BudgetFlags Nothing Nothing Nothing Nothing Nothing False False [] []

-- | The file's block with the flags laid over it.
mergeBucketteConfig :: Maybe BucketteConfig -> BudgetFlags -> BucketteConfig
mergeBucketteConfig mFile flags =
    let f = fromMaybe emptyBucketteConfig mFile
     in f
            { bkUrl = flags.bfUrl <|> f.bkUrl
            , bkKey = (ApiKeySource <$> flags.bfKeyId) <|> f.bkKey
            , bkBucket = flags.bfBucket <|> f.bkBucket
            , bkClass = flags.bfClass <|> f.bkClass
            , bkAgentClasses = Map.union (Map.fromList flags.bfAgentClasses) f.bkAgentClasses
            , bkOnUnreachable = flags.bfOnUnreachable <|> f.bkOnUnreachable
            , bkOwnerBudgets = Map.union (Map.fromList flags.bfOwnerBudgets) f.bkOwnerBudgets
            }

-------------------------------------------------------------------------------
-- Validation
-------------------------------------------------------------------------------

-- | A class name as buckette accepts it: 1 to 64 of @A-Z a-z 0-9 . _ -@.
validClassName :: Text -> Bool
validClassName t =
    not (Text.null t)
        && Text.length t <= 64
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String)) t

{- | Problems of the process configuration that make it unusable, for plain
@check@ and at load: an inline key, a malformed class.
-}
validateBucketteConfig :: BucketteConfig -> [Text]
validateBucketteConfig c =
    [ "buckette.key: an inline value (\"Given\") is refused; use {\"tag\": \"ApiKey\", \"contents\": \"<id in the --api-keys file>\"}, a FileSystem, EnvVar or Command source"
    | Just (Given _) <- [c.bkKey]
    ]
        <> [ "buckette.key: a parameter source is per request; the buckette key is process configuration"
           | Just (ParamSource _) <- [c.bkKey]
           ]
        <> [ "buckette.class: " <> cls <> " is not a valid class name (1 to 64 of A-Z a-z 0-9 . _ -)"
           | Just cls <- [c.bkClass]
           , not (validClassName cls)
           ]
        <> [ "buckette.agentClasses." <> slug <> ": " <> cls <> " is not a valid class name (1 to 64 of A-Z a-z 0-9 . _ -)"
           | (slug, cls) <- Map.toList c.bkAgentClasses
           , not (validClassName cls)
           ]
        <> [ "--owner-budget " <> owner <> ": " <> cls <> " is not a valid class name (1 to 64 of A-Z a-z 0-9 . _ -)"
           | (owner, ob) <- Map.toList c.bkOwnerBudgets
           , Just cls <- [ob.obClass]
           , not (validClassName cls)
           ]
        <> ["buckette.timeoutMs must be positive" | Just t <- [c.bkTimeoutMs], t <= 0]
        <> ["buckette.retries must not be negative" | Just r <- [c.bkRetries], r < 0]

-- | Every dimension a budget names (for the probe).
budgetDimensions :: BudgetConfig -> Set.Set Dimension
budgetDimensions b =
    Set.fromList $
        concat
            [ maybe [] reportDims b.budgetReport
            , maybe [] runDims b.budgetRun
            , maybe [] delegationDims b.budgetDelegation
            ]
  where
    reportDims :: ReportConfig -> [Dimension]
    reportDims r = catMaybes [r.reportTurns] <> Map.elems r.reportTokens <> maybe [] (\c -> [c.costDimension]) r.reportCost <> maybe [] (\c -> catMaybes [c.crSeconds, c.crDiskGbHours]) r.reportContainer
    runDims :: RunConfig -> [Dimension]
    runDims r = Map.keys r.runHold <> Map.keys r.runGrow <> maybe [] Map.keys r.runMax <> Map.keys r.runWrapUp
    delegationDims :: DelegationConfig -> [Dimension]
    delegationDims d =
        concat
            [ maybe [] Map.keys a <> maybe [] Map.keys m
            | DelegShare a _ m _ _ <- maybe [] pure d.dcDefault <> Map.elems d.dcAgents
            ]

{- | The problems of an agent's @budget@ that plain @check@ reports and that
fail the agent's load. Warnings are not here: the probe gives those.
-}
validateBudgetConfig :: Text -> BudgetConfig -> [Text]
validateBudgetConfig slug b = map (("agent " <> slug <> ": budget") <>) (runProblems <> reportProblems <> toolsProblems <> delegationProblems)
  where
    runProblems = case (b.budgetMode, b.budgetRun) of
        (ModeReserve, Nothing) -> [": mode \"reserve\" needs run.hold, the amounts a run holds before it starts"]
        (ModeReserve, Just r)
            | Map.null r.runHold -> [".run.hold: mode \"reserve\" needs at least one dimension to hold"]
        (_, Just r) -> checkRun r
        _ -> []
    checkRun :: RunConfig -> [Text]
    checkRun r =
        [ ".run.hold." <> d <> ": no usage goes to this dimension (map it in budget.report: turns, tokens or cost)"
        | b.budgetMode == ModeReserve
        , d <- Map.keys r.runHold
        , not (Set.member d reported)
        ]
            <> [".run." <> what <> "." <> d <> ": amounts must not be negative" | (what, m) <- [("hold", r.runHold), ("grow", r.runGrow), ("wrapUp", r.runWrapUp)] <> [("max", m) | Just m <- [r.runMax]], (d, v) <- Map.toList m, v < 0]
            <> [".run.ttlSeconds must be positive" | r.runTtlSeconds <= 0]
            <> [".run.onRefused.waitSeconds must not be negative" | r.runOnRefused.orWaitSeconds < 0]
            <> [".run.settleEvery must be positive" | Just n <- [r.runSettleEvery], n <= 0]
            <> [".run.announce.below must be in (0, 1)" | Just f <- [r.runAnnounce], f <= 0 || f >= 1]
            <> [ ".run.wrapUp." <> d <> ": a wrap-up is paid from the hold, so it must name a dimension of run.hold"
               | d <- Map.keys r.runWrapUp
               , not (Map.member d r.runHold)
               ]
            <> [ ".run.wrapUp." <> d <> ": the wrap-up part must be smaller than the hold"
               | (d, w) <- Map.toList r.runWrapUp
               , Just h <- [Map.lookup d r.runHold]
               , w >= h
               ]
            <> [ ".run.max." <> d <> ": the maximum must be at least the hold"
               | Just mx <- [r.runMax]
               , (d, h) <- Map.toList r.runHold
               , Just m <- [Map.lookup d mx]
               , m < h
               ]
            <> [ ".run.grow." <> d <> ": a grow names a dimension the run holds"
               | d <- Map.keys r.runGrow
               , not (Map.member d r.runHold)
               ]
            <> [ ".run.onRefused.midRun: \"degrade\" needs run.wrapUp, the part of the hold the wrap-up turn is paid with"
               | r.runOnRefused.orMidRun == ActDegrade
               , Map.null r.runWrapUp
               ]
            <> [ ".run.onRefused.atStart: \"degrade\" is not available at the start of a run (nothing is held to wrap up with); use \"stop\" or \"ask\""
               | r.runOnRefused.orAtStart == ActDegrade
               ]
    reportProblems = case b.budgetReport of
        Nothing -> []
        Just r ->
            [ ".report.cost.perMillion." <> tokenFieldName f <> ": a price must not be negative"
            | Just c <- [r.reportCost]
            , (f, p) <- Map.toList c.costPerMillion
            , p < 0
            ]
    toolsProblems = case b.budgetTools of
        Nothing -> []
        Just t ->
            [".tools.holdTtlSeconds must be positive" | Just n <- [t.tbHoldTtlSeconds], n <= 0]
                <> [".tools.waitSeconds must not be negative" | Just n <- [t.tbWaitSeconds], n < 0]
    delegationProblems = case b.budgetDelegation of
        Nothing -> []
        Just d -> concatMap (uncurry entry) (maybe [] (\e -> [("default", e)]) d.dcDefault <> Map.toList d.dcAgents)
    reported :: Set.Set Dimension
    reported = case b.budgetReport of
        Nothing -> Set.empty
        Just r -> Set.fromList (catMaybes [r.reportTurns] <> Map.elems r.reportTokens <> maybe [] (\c -> [c.costDimension]) r.reportCost)
    entry :: Text -> DelegationEntry -> [Text]
    entry name = \case
        DelegShare alloc frac mx carve scoped ->
            [ ".delegation." <> name <> ": give allocation or fraction, not both" | isJust alloc && isJust frac
            ]
                <> [".delegation." <> name <> ": give allocation or fraction" | isNothing alloc && isNothing frac]
                <> [".delegation." <> name <> ".fraction must be in (0, 1]" | Just f <- [frac], f <= 0 || f > 1]
                <> [".delegation." <> name <> ".scopedKey is only for carve \"split\"" | scoped, carve /= Just CarveSplit]
                <> [".delegation." <> name <> ": amounts must not be negative" | Just m <- [alloc, mx], any (< 0) (Map.elems m)]
                <> [".delegation." <> name <> ": carve \"split\" needs an allocation (a split child bucket is carved with fixed amounts)" | carve == Just CarveSplit, isNothing alloc]
        _ -> []

{- | The problems of a list of declared resources (a @budget@ decorator, a
tool's @describe@): a fixed amount or a scale must not be negative, a name
must not be empty, and @measured@ is for the runtime's own names.
-}
validateResources :: [ResourceDecl] -> [Text]
validateResources rs =
    concat
        [ ["a resource needs a name" | Text.null r.rdName]
            <> [r.rdName <> ": an amount must not be negative" | Just (AmountFixed x) <- [r.rdAmount], x < 0]
            <> [r.rdName <> ": a scale must not be negative" | Just (AmountArg _ k _) <- [r.rdAmount], k < 0]
            <> [r.rdName <> ": a default must not be negative" | Just (AmountArg _ _ (Just d)) <- [r.rdAmount], d < 0]
            <> [ r.rdName <> ": \"measured\" is for calls, wall_seconds, stdout_bytes and stdin_bytes"
               | r.rdActual == Just ActualMeasured
               , r.rdName `notElem` ["calls", "wall_seconds", "stdout_bytes", "stdin_bytes"]
               ]
            <> [r.rdName <> ": on_failure is for a \"reserve\" resource" | isJust r.rdOnFailure, r.rdKind /= KindReserve]
        | r <- rs
        ]

-- | Refuse keys a section does not know, so that a typo is not silently ignored.
rejectUnknown :: Text -> [Text] -> Aeson.Object -> Aeson.Parser ()
rejectUnknown what known o = do
    let unknown = [Key.toText k | k <- KeyMap.keys o, Key.toText k `notElem` known]
    unless (null unknown) $
        fail (Text.unpack what <> ": unknown key(s) " <> Text.unpack (Text.intercalate ", " unknown) <> " (known: " <> Text.unpack (Text.intercalate ", " known) <> ")")
