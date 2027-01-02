{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The budgets of a loaded agent tree (@todos/buckette-integration.md@
§8.1, §2.4): why it cannot load on this process, and what the probe asks
about it.
-}
module System.Agents.Budget.Agents (
    budgetedNodes,
    checkBudgetNeeds,
    probeAgents,
    noBuckette,
) where

import Control.Concurrent.STM (readTVarIO)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.Budget.Probe (ProbeAgent (..))
import System.Agents.Budget.Run
import System.Agents.Budget.Session (sessionBudgetsAllowed)
import System.Agents.Budget.Types
import System.Agents.Session.Types (Decorator (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import System.Agents.Tools.Params.Types (ParamValue (..))

allNodes :: OSAgentNode -> [OSAgentNode]
allNodes n = n : concatMap allNodes n.osNodeChildren

-- | Every agent of the tree with a @budget@, with it.
budgetedNodes :: OSAgentNode -> [(OSAgentNode, BudgetConfig)]
budgetedNodes root = [(n, b) | n <- allNodes root, Just b <- [Base.budget n.osNodeConfig]]

noBuckette :: Text
noBuckette =
    "this process has no buckette configuration (a \"buckette\" block in agents-exe.cfg.json with url and key, or --buckette-url and --buckette-key); start it with --no-budget to run budgeted agents without their budget, or a server with --session-budget-url to let sessions bring theirs"

{- | Why the tree cannot load here (§8.1): a budget that does not validate,
a budget on a process without buckette (unless sessions may bring one), a bucket that cannot be resolved.
Under @--no-budget@ only the validation applies.
-}
checkBudgetNeeds :: OSAgentNode -> IO [Text]
checkBudgetNeeds root = do
    setting <- getBudgetSetting
    allowed <- sessionBudgetsAllowed
    (decoratorProblems <>) . concat
        <$> mapM
            ( \(node, cfg) -> do
                let slug = Base.slug node.osNodeConfig
                    problems = validateBudgetConfig slug cfg
                case setting of
                    BudgetDisabled -> pure problems
                    -- A session may bring one; one that does not reports nothing.
                    BudgetOff | allowed -> pure problems
                    BudgetOff -> pure (problems <> ["agent " <> slug <> ": budget: " <> noBuckette])
                    BudgetOn env -> do
                        resolved <- resolveNode env node cfg
                        pure (problems <> either pure (const []) resolved <> lowerClassProblems env slug cfg)
            )
            (budgetedNodes root)
  where
    decoratorProblems = concatMap nodeDecoratorProblems (allNodes root)

{- | The @budget@ decorators of an agent's wrappers (§6.3): their resources
must validate, and they need the agent's @budget@ (which says which bucket
and mode they spend under); without one they would be ignored, the failure
§8.1 prevents.
-}
nodeDecoratorProblems :: OSAgentNode -> [Text]
nodeDecoratorProblems node =
    let cfg = node.osNodeConfig
        slug = Base.slug cfg
        decorated = [rs | Just p <- [Base.toolCallPolicyConfig cfg], w <- Base.tpcWrappers p, WithBudget rs _ <- Base.twrDecorators w]
     in [ "agent " <> slug <> ": a budget decorator needs the agent's budget (add \"budget\" to the agent, or remove the decorator)"
        | not (null decorated)
        , Nothing <- [Base.budget cfg]
        ]
            <> ["agent " <> slug <> ": budget decorator: " <> problem | rs <- decorated, problem <- validateResources rs]

{- | §7.2, §7.3 at load: a helper this process gives a class other than its
caller's must hold a reservation of its own under that class, which neither
carve @"hold"@ (a part of the caller's own hold) nor @"split"@ (a child
bucket has no classes) gives it. Whether the class is lower is checked
against the bucket's floors at the first delegation and by the probe.
-}
lowerClassProblems :: BudgetEnv -> Text -> BudgetConfig -> [Text]
lowerClassProblems env slug cfg =
    [ "agent " <> slug <> ": budget.delegation." <> child <> ": carve \"" <> carveText c <> "\" cannot give " <> child <> " the class " <> cls <> " (" <> why c <> ")"
    | Just d <- [cfg.budgetDelegation]
    , (child, DelegShare{dsCarve = Just c}) <- Map.toList d.dcAgents
    , c /= CarveReserve
    , Just cls <- [Map.lookup child env.beAgentClasses]
    , Just cls /= agentClass env slug
    ]
  where
    carveText = \case
        CarveHold -> "hold"
        CarveSplit -> "split"
        CarveReserve -> "reserve"
    why = \case
        CarveSplit -> "a split child bucket has no classes, §7.3"
        _ -> "a lower class needs a reservation of its own, §7.2: use \"reserve\""

resolveNode :: BudgetEnv -> OSAgentNode -> BudgetConfig -> IO (Either Text AgentBudget)
resolveNode env node cfg = do
    params <- readTVarIO node.osNodeParams
    let paramText p = case Map.lookup p params of
            Just pv | Aeson.String t <- pv.pvValue -> Just t
            _ -> Nothing
    pure (resolveAgentBudget env (Base.slug node.osNodeConfig) (Base.modelName node.osNodeConfig) paramText cfg)

-- | What the probe asks about each budgeted agent of the tree.
probeAgents :: BudgetEnv -> OSAgentNode -> IO [ProbeAgent]
probeAgents env root =
    mapM
        ( \(node, cfg) -> do
            resolved <- resolveNode env node cfg
            let slug = Base.slug node.osNodeConfig
            regs <- readTVarIO node.osNodeTools
            let tools = fromMaybe defaultToolsBudgetConfig cfg.budgetTools
                declared = [(n <> ": " <> r.rdName, r) | Just (n, Right rs) <- map ToolRegistration.toolDeclaredResources regs, r <- rs]
                decorated = [("budget decorator: " <> r.rdName, r) | Just p <- [Base.toolCallPolicyConfig node.osNodeConfig], w <- Base.tpcWrappers p, WithBudget rs _ <- Base.twrDecorators w, r <- rs]
                toolDims = nub [(what, d) | (what, r) <- declared <> decorated, r.rdKind /= KindNone, Just d <- [toolDimension tools r.rdName]]
            pure (ProbeAgent slug cfg (fmap (.abBucket) resolved) (agentClass env slug) toolDims)
        )
        (budgetedNodes root)
