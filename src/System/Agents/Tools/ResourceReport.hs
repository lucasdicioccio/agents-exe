{-# LANGUAGE OverloadedStrings #-}

{- | What a tool call reports about the resources it used
(@todos/buckette-integration.md@ §6.1, §6.2, slice 12), in the tool's own
names: the channel from the tool runtimes (bash, MCP) back to the budget of
the call that runs them.

A budgeted call ("System.Agents.Budget.Tools") puts a 'ResourceReporter'
in the call's 'System.Agents.Tools.Context.ToolExecutionContext'; the
runtimes that can tell something push it there:

* a bash @oneshot@ tool writes one JSON object to the file named by
  @AGENT_RESOURCE_REPORT@ ('resourceReportEnvVar');
* a @stream@ or @service@ tool adds @"resources": {...}@ to an output event
  ('eventResources');
* an MCP server puts @_meta["buckette/resources"]@ on a call result
  ('mcpResultResources');
* the bash runtime measures @stdout_bytes@ and @stdin_bytes@.

Nothing here knows buckette: the names and amounts are the tool's.
-}
module System.Agents.Tools.ResourceReport (
    ResourceReporter (..),
    resourceReportEnvVar,
    parseResourceAmounts,
    eventResources,
    mcpResourcesKey,
    mcpResultResources,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (toRealFloat)
import Data.Text (Text)

{- | Where a tool runtime sends what it learns about one call. Every function
may be called from any thread, any number of times; amounts add up.
-}
data ResourceReporter = ResourceReporter
    { rrReported :: Map Text Double -> IO ()
    {- ^ Amounts the tool itself reports. A @service@ keeps reporting after
    the call that started it is settled: those amounts are reported to the
    budget as they come.
    -}
    , rrMeasured :: Map Text Double -> IO ()
    -- ^ Amounts the runtime measured (@stdout_bytes@, @stdin_bytes@).
    , rrFailed :: IO ()
    -- ^ The call ended in an error (a failed exit, an MCP @isError@ result).
    , rrWantsFile :: Bool
    {- ^ Whether a bash @oneshot@ tool gets an @AGENT_RESOURCE_REPORT@ file:
    only when one of the call's resources is @actual: "reported"@.
    -}
    }

-- | The variable naming the file a bash tool writes its report to.
resourceReportEnvVar :: String
resourceReportEnvVar = "AGENT_RESOURCE_REPORT"

{- | A report: a JSON object of non-negative numbers. Other keys and values
are ignored; anything else is no report.
-}
parseResourceAmounts :: Aeson.Value -> Maybe (Map Text Double)
parseResourceAmounts (Aeson.Object o) =
    Just $
        Map.fromList
            [ (Key.toText k, x)
            | (k, Aeson.Number n) <- KeyMap.toList o
            , let x = toRealFloat n
            , x >= 0
            ]
parseResourceAmounts _ = Nothing

-- | The @"resources"@ of a @stream@ or @service@ output event, if it has one.
eventResources :: Aeson.Value -> Maybe (Map Text Double)
eventResources (Aeson.Object o) = KeyMap.lookup "resources" o >>= parseResourceAmounts
eventResources _ = Nothing

-- | The @_meta@ key of the MCP convention (decision Q10).
mcpResourcesKey :: Aeson.Key
mcpResourcesKey = "buckette/resources"

-- | The actual amounts an MCP call result carries in @_meta["buckette/resources"]@.
mcpResultResources :: Maybe Aeson.Object -> Maybe (Map Text Double)
mcpResultResources meta = meta >>= KeyMap.lookup mcpResourcesKey >>= parseResourceAmounts
