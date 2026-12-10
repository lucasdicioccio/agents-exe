{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @agents-exe check --probe@ (@todos/buckette-integration.md@ §2.4, slice 3):
ask the tenant whether the configuration will work, spending nothing (only
@GET@, @/check@ and reads). Each finding is an error (the configuration will
not work), a warning (it works, perhaps not as meant) or an ok.
-}
module System.Agents.Budget.Probe (
    ProbeLevel (..),
    ProbeFinding (..),
    ProbeAgent (..),
    probe,
    probeFailed,
    renderFindings,
) where

import Control.Monad (forM)
import Data.Aeson (ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Budget.Delegation (isLowerClass)
import System.Agents.Budget.Ledger
import System.Agents.Budget.Types

data ProbeLevel = ProbeOk | ProbeWarning | ProbeError
    deriving (Show, Eq, Ord)

data ProbeFinding = ProbeFinding
    { pfLevel :: ProbeLevel
    , pfSubject :: Text
    , pfMessage :: Text
    }
    deriving (Show, Eq)

instance ToJSON ProbeFinding where
    toJSON f =
        Aeson.object
            [ "level" .= (case f.pfLevel of ProbeOk -> "ok" :: Text; ProbeWarning -> "warning"; ProbeError -> "error")
            , "subject" .= f.pfSubject
            , "message" .= f.pfMessage
            ]

-- | An agent with a budget, and the bucket it resolves to.
data ProbeAgent = ProbeAgent
    { paSlug :: Text
    , paBudget :: BudgetConfig
    , paBucket :: Either Text BucketId
    -- ^ 'Left': why no bucket could be resolved.
    , paClass :: Maybe Text
    , paToolResources :: [(Text, Dimension)]
    {- ^ The resources the agent's tool calls declare (@describe@, MCP
    @_meta@, @budget@ decorators), as @(tool or resource, dimension)@ once
    mapped by @tools.map@ (§6.3).
    -}
    }

probeFailed :: [ProbeFinding] -> Bool
probeFailed = any ((== ProbeError) . (.pfLevel))

renderFindings :: [ProbeFinding] -> Text
renderFindings fs = Text.unlines [lvl f.pfLevel <> "  " <> f.pfSubject <> ": " <> f.pfMessage | f <- fs]
  where
    lvl = \case
        ProbeOk -> "ok     "
        ProbeWarning -> "warning"
        ProbeError -> "error  "

-- | A class name no bucket declares: how the probe tells a class-limited key from an unlimited one.
probeClass :: Text
probeClass = "agents-exe-probe-no-such-class"

probe :: Ledger -> BucketteConfig -> [ProbeAgent] -> IO [ProbeFinding]
probe ledger cfg agents = do
    health <- ledger.lgHealth
    case health of
        Left e -> pure [ProbeFinding ProbeError "tenant" ("unreachable: " <> ledgerErrorText e)]
        Right () -> do
            who <- ledger.lgWhoAmI
            case who of
                Left e -> pure [ProbeFinding ProbeError "key" (keyError e)]
                Right ki -> do
                    let keyFindings = scopeFindings ki
                        buckets = nub ([b | a <- agents, Right b <- [a.paBucket]] <> maybe [] pure cfg.bkBucket)
                    classFindings <- case buckets of
                        (b : _) -> keyClassFindings b
                        [] -> pure []
                    bucketFindings <- concat <$> forM agents agentFindings
                    pure (ProbeFinding ProbeOk "tenant" ("reachable, key of tenant " <> ki.kiTenant) : keyFindings <> classFindings <> bucketFindings)
  where
    configuredClasses = nub (catMaybes [cfg.bkClass] <> Map.elems cfg.bkAgentClasses)

    keyError :: LedgerError -> Text
    keyError = \case
        LedgerConfigError "wrong_key_kind" _ -> "a console key was configured where a tenant key is needed"
        LedgerConfigError code msg | code `elem` ["unauthorized", "invalid_api_key"] -> "the key was refused (401" <> (if Text.null msg then ")" else ": " <> msg <> ")")
        e -> ledgerErrorText e

    scopeFindings :: KeyInfo -> [ProbeFinding]
    scopeFindings ki =
        [ProbeFinding ProbeError "key" "missing ScopeConsume: no run can report or reserve" | "ScopeConsume" `notElem` ki.kiScopes]
            <> [ProbeFinding ProbeError "key" "missing ScopeRead: holds cannot be found again and the probe cannot read buckets" | "ScopeRead" `notElem` ki.kiScopes]
            <> [ProbeFinding ProbeWarning "key" "the key has ScopeAdmin; nothing at run time needs it (mint one with ScopeConsume and ScopeRead)" | "ScopeAdmin" `elem` ki.kiScopes]
            <> [ProbeFinding ProbeWarning "key" "the key is not confined to a bucket (cakreBucketId): it can spend from every bucket of the tenant" | null ki.kiBucketIds]
            <> [ProbeFinding ProbeOk "key" "ScopeConsume and ScopeRead" | all (`elem` ki.kiScopes) ["ScopeConsume", "ScopeRead"]]

    -- §2.4: every configured class against the key's list, with checks that spend nothing.
    keyClassFindings :: BucketId -> IO [ProbeFinding]
    keyClassFindings bucket = do
        limited <- ledger.lgCheck bucket (ConsumeRequest Map.empty False (Just probeClass) Nothing mempty)
        let limitFinding = case limited of
                Left (LedgerConfigError "class_not_allowed" _) -> [ProbeFinding ProbeOk "key" "limited to some classes (the classes it may spend as are enforced by buckette)"]
                Left (LedgerConfigError "unknown_class" _) -> [ProbeFinding ProbeWarning "key" "no class limit: the class is whatever this process says it is (mint the key with cakreClasses to bind it)"]
                Left e -> [ProbeFinding ProbeWarning "key" ("could not tell whether the key is limited to classes: " <> ledgerErrorText e)]
                Right _ -> [ProbeFinding ProbeWarning "key" "could not tell whether the key is limited to classes"]
        perClass <- forM configuredClasses $ \cls -> do
            r <- ledger.lgCheck bucket (ConsumeRequest Map.empty False (Just cls) Nothing mempty)
            pure $ case r of
                Left (LedgerConfigError "class_not_allowed" _) -> ProbeFinding ProbeError ("class " <> cls) "the key may not spend as this class (class_not_allowed)"
                Left (LedgerConfigError "unknown_class" _) -> ProbeFinding ProbeError ("class " <> cls) ("bucket " <> bucket <> " does not declare this class (unknown_class)")
                Left e -> ProbeFinding ProbeWarning ("class " <> cls) (ledgerErrorText e)
                Right _ -> ProbeFinding ProbeOk ("class " <> cls) "allowed by the key"
        pure (limitFinding <> perClass)

    agentFindings :: ProbeAgent -> IO [ProbeFinding]
    agentFindings a = case a.paBucket of
        Left why -> pure [ProbeFinding ProbeError ("agent " <> a.paSlug) why]
        Right b -> do
            r <- ledger.lgBucket b
            pure $ case r of
                Left (LedgerConfigError code _) | code `elem` ["not_found", "BucketNotFound", "bucket_not_found"] -> [ProbeFinding ProbeError subject ("bucket " <> b <> " not found (or not visible to this key)")]
                Left e -> [ProbeFinding ProbeError subject ("bucket " <> b <> ": " <> ledgerErrorText e)]
                Right bi -> bucketChecks b bi
      where
        subject = "agent " <> a.paSlug
        dims = budgetDimensions a.paBudget
        held = maybe Set.empty (Set.fromList . Map.keys . (.runHold)) a.paBudget.budgetRun
        reserve = a.paBudget.budgetMode == ModeReserve
        unmappedError = maybe False (\t -> t.tbUnmapped == UnmappedError) a.paBudget.budgetTools
        bucketChecks :: BucketId -> BucketInfo -> [ProbeFinding]
        bucketChecks b bi =
            [ProbeFinding ProbeError subject ("bucket " <> b <> " has no dimension " <> d) | d <- Set.toList dims, not (Map.member d bi.biDimensions)]
                <> [ProbeFinding ProbeWarning subject ("bucket " <> b <> " is " <> bi.biStatus) | bi.biStatus /= "Active"]
                <> [ ProbeFinding ProbeWarning subject ("mode \"reserve\" holds " <> d <> ", a Reporting dimension: it will never refuse")
                   | reserve
                   , d <- Set.toList held
                   , Just di <- [Map.lookup d bi.biDimensions]
                   , di.diMode == "Reporting"
                   ]
                <> [ ProbeFinding ProbeWarning subject ("reports " <> d <> ", a " <> di.diMode <> " dimension: a report may be clamped when it is short")
                   | d <- Set.toList dims
                   , not (reserve && Set.member d held)
                   , Just di <- [Map.lookup d bi.biDimensions]
                   , di.diMode == "Locking"
                   ]
                <> classChecks b bi
                <> lowerChecks b bi
                <> [ ProbeFinding ProbeWarning subject ("bucket " <> b <> " has no reservation policy: a crashed run's hold relies only on the expiry agents-exe sets")
                   | reserve
                   , not bi.biHasReservationPolicy
                   ]
                <> [ ProbeFinding
                        (if unmappedError then ProbeError else ProbeWarning)
                        subject
                        (what <> " goes to " <> d <> ", which bucket " <> b <> " does not have: " <> (if unmappedError then "its calls are refused (tools.unmapped: \"error\")" else "it is ignored"))
                   | (what, d) <- a.paToolResources
                   , not (Map.member d bi.biDimensions)
                   ]
                <> [ProbeFinding ProbeOk subject ("bucket " <> b) | all (`Map.member` bi.biDimensions) (Set.toList dims)]
        -- §7.2, Q15: a helper the process gives another class than this
        -- agent's must be given a lower one, by the bucket's floors.
        lowerChecks :: BucketId -> BucketInfo -> [ProbeFinding]
        lowerChecks b bi =
            [ case bi.biClasses of
                Nothing -> ProbeFinding ProbeError subject ("helper " <> child <> " spends as " <> cls <> ", but bucket " <> b <> " declares no classes (§7.2)")
                Just bc -> case isLowerClass bc a.paClass cls (shareDims entry) of
                    Left why -> ProbeFinding ProbeError subject ("helper " <> child <> ": " <> why)
                    Right () -> ProbeFinding ProbeOk subject ("helper " <> child <> " spends as " <> cls <> ", a lower class")
            | Just d <- [a.paBudget.budgetDelegation]
            , (child, entry) <- Map.toList d.dcAgents
            , entry /= DelegNone
            , Just cls <- [Map.lookup child cfg.bkAgentClasses]
            , Just cls /= a.paClass
            ]
        shareDims = \case
            DelegShare{dsAllocation = Just al} -> Map.keys al
            DelegShare{dsMax = Just mx} -> Map.keys mx
            _ -> Set.toList held
        classChecks :: BucketId -> BucketInfo -> [ProbeFinding]
        classChecks b bi = case (a.paClass, bi.biClasses) of
            (Nothing, _) -> []
            (Just cls, Nothing) -> [ProbeFinding ProbeError subject ("spends as class " <> cls <> ", and bucket " <> b <> " declares no class (unknown_class)")]
            (Just cls, Just bc) -> case Map.lookup cls bc.bcClasses of
                Nothing -> [ProbeFinding ProbeError subject ("spends as class " <> cls <> ", which bucket " <> b <> " does not declare (unknown_class)")]
                Just floors ->
                    [ ProbeFinding ProbeWarning subject ("class " <> cls <> " has a " <> f.cfiRelease <> " floor on " <> d <> ", and bucket " <> b <> " has no replenishment schedule: the floor never releases")
                    | not bi.biHasSchedule
                    , (d, f) <- Map.toList floors
                    , f.cfiRelease `elem` ["linear", "step", "curve"]
                    ]
