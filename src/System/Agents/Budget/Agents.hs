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
import Data.Text (Text)

import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.Budget.Probe (ProbeAgent (..))
import System.Agents.Budget.Run
import System.Agents.Budget.Types
import System.Agents.Tools.Params.Types (ParamValue (..))

allNodes :: OSAgentNode -> [OSAgentNode]
allNodes n = n : concatMap allNodes n.osNodeChildren

-- | Every agent of the tree with a @budget@, with it.
budgetedNodes :: OSAgentNode -> [(OSAgentNode, BudgetConfig)]
budgetedNodes root = [(n, b) | n <- allNodes root, Just b <- [Base.budget n.osNodeConfig]]

noBuckette :: Text
noBuckette =
    "this process has no buckette configuration (a \"buckette\" block in agents-exe.cfg.json with url and key, or --buckette-url and --buckette-key); start it with --no-budget to run budgeted agents without their budget"

{- | Why the tree cannot load here (§8.1): a budget that does not validate,
a budget on a process without buckette, a bucket that cannot be resolved.
Under @--no-budget@ only the validation applies.
-}
checkBudgetNeeds :: OSAgentNode -> IO [Text]
checkBudgetNeeds root = do
    setting <- getBudgetSetting
    concat
        <$> mapM
            ( \(node, cfg) -> do
                let slug = Base.slug node.osNodeConfig
                    problems = validateBudgetConfig slug cfg
                case setting of
                    BudgetDisabled -> pure problems
                    BudgetOff -> pure (problems <> ["agent " <> slug <> ": budget: " <> noBuckette])
                    BudgetOn env -> do
                        resolved <- resolveNode env node cfg
                        pure (problems <> either pure (const []) resolved)
            )
            (budgetedNodes root)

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
            pure (ProbeAgent slug cfg (fmap (.abBucket) resolved) (agentClass env slug))
        )
        (budgetedNodes root)
