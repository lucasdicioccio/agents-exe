{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Progressive Disclosure combinators for agent tool management.

This module provides combinators for dynamically managing tool visibility
based on session state. The primary function 'agentEvaluateActiveTools'
wraps an agent to filter tools based on activation state, implementing
a "progressive disclosure" pattern where tools are revealed on demand.
-}
module System.Agents.Combinators.ProgressiveDisclosure (
    Trace (..),

    -- * Progressive Disclosure
    agentEvaluateActiveTools,
    Disclosure (..),
    discloseTools,
    visibleTools,
    callableTools,

    -- * Tool conversion
    toolRegistrationToSystemTool,
) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Prod.Tracer (Tracer (..), contramap)

import System.Agents.Session.Base
import qualified System.Agents.Session.Compat as SessionCompat
import qualified System.Agents.ToolPortal as ToolPortal
import System.Agents.ToolRegistration (ToolRegistration (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..), ToolName (..))
import System.Agents.Tools.Activation (Activation (..), ToolboxSessionState, ToolgroupName)
import System.Agents.Tools.Activation.Session (
    extractToolgroups,
    foldSession,
    isToolgroupActive,
    makeActivateTool,
    makeDeactivateTool,
    makeDiscoverTools,
 )
import qualified System.Agents.Tools.Bindings as Bindings
import System.Agents.Tools.Bindings.Types (Binding)
import System.Agents.Tools.ExecuteToolCall (executeLlmToolCall)
import System.Agents.Tools.Params.Types (Params)

import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)

{- | Trace type re-exported from System.Agents.OneShot for compatibility.
This module shares the same trace types as OneShot for simplicity.
-}
data Trace
    = ToolRegistrationTrace !ToolRegistration.Trace
    | ToolPortalTrace !ToolPortal.Trace
    deriving (Show)

-- | A nil UUID for creating initial empty session references.
nilUUID :: UUID
nilUUID = UUID.fromWords 0 0 0 0

{- | Wrap an agent to dynamically evaluate and filter active tools based on session history.

This decorator:
1. Takes an action reading the available ToolRegistrations (a node's TVar,
   possibly with an agent's own tools added)
2. Creates an IORef to track the current session state
3. Updates the IORef after each step (like onProgress)
4. Reads them and filters ToolRegistrations based on session activation state
5. Maps the filtered ToolRegistrations to SystemTools
6. Adds meta tools (meta_activate_tool, meta_deactivate_tool, meta_discover_tools) conditionally:
   - meta_activate_tool only if there are inactive toolgroups
   - meta_deactivate_tool only if there are active toolgroups
   - meta_discover_tools always added when any toolgroups exist

Tools are filtered based on 'meta_activate_tool' and 'meta_deactivate_tool' calls
in the session history. The list of ToolRegistrations is read fresh
on each access, allowing runtime changes to the available tools.

Tools with 'OnDemandActivated' activation are only visible when their toolgroup
is active. Tools with 'AlwaysActivated' or no activation are always visible.

A call is looked up in 'callableTools', not in the tools the next request
offers: the session it runs in already holds the call itself.

Also re-hides every @whenUnbound: "expose"@ argument (§7,
@todos/tool-partial-application.md@) whose parameter happens to be bound,
against a fresh read of @liveParams@ each time the tool list is built: the
same "read fresh on every access" pattern this decorator already uses for
activation, so the shared registrations never need to be mutated per
session. An agent with no such bindings ('exposeBindings' empty) pays for
none of this: @liveParams@ is never even read.

Example usage:

@
import System.Agents.Combinators.ProgressiveDisclosure (agentEvaluateActiveTools)

agent <- nodeToAgent store mPath convId tracer loadedApiKeys node
dynamicAgent <- agentEvaluateActiveTools tracer (pure mempty) [] (readTVarIO (osNodeTools node)) agent
@
-}
agentEvaluateActiveTools :: forall r. Tracer IO Trace -> IO Params -> [Binding] -> IO [ToolRegistration] -> Agent r -> IO (Agent r)
agentEvaluateActiveTools tracer liveParams exposeBindings readTools agent = do
    -- Create an IORef to track the current session
    -- Use nil UUIDs for initial empty session
    let emptySessionId = SessionId nilUUID
    let emptyTurnId = TurnId nilUUID
    let emptySession = Session [] emptySessionId Nothing emptyTurnId (Just 1) Nothing 0 Nothing
    sessionRef <- newIORef emptySession

    let rTools = filterTools sessionRef
    -- Create the decorated agent
    pure $
        agent
            { step = decorateStep sessionRef agent.step
            , sysTools = fmap (map toolRegistrationToSystemTool) rTools
            , toolCall =
                executeLlmToolCall
                    (contramap ToolRegistrationTrace tracer)
                    (callableTools <$> readIORef sessionRef <*> readTools)
                    (SessionCompat.parseToolCallFromLlmToolCall, SessionCompat.callResultToUserToolResponse)
            }
  where
    -- \| Decorates the step function to update the sessionRef after each step
    decorateStep :: IORef Session -> (Session -> IO (Action r)) -> (Session -> IO (Action r))
    decorateStep sessionRef stepFn = \sess -> do
        -- Update the session reference with the current session
        writeIORef sessionRef sess
        -- Call the original step function
        stepFn sess

    -- \| Filters tools based on the current session activation state
    filterTools :: IORef Session -> IO [ToolRegistration]
    filterTools sessionRef = do
        currentSession <- readIORef sessionRef
        rawToolRegs <- readTools
        -- liveParams is only read when some argument may need re-hiding.
        params <- if null exposeBindings then pure mempty else liveParams
        pure $ visibleTools (discloseTools currentSession params exposeBindings rawToolRegs)

{- | What a session's agent can call, and what it could once a toolgroup is
activated: the same computation 'agentEvaluateActiveTools' does before each
LLM call, for a session as it stands.

The registrations are read against the session's activation state (from
its @meta_activate_tool@ / @meta_deactivate_tool@ calls), and every
@whenUnbound: "expose"@ argument whose parameter is bound in @params@ is
hidden again (§7). Nothing here is cached: give it a fresh read of the
node's tools and the session's parameters to get the list as of now.
-}
data Disclosure = Disclosure
    { disclosedMeta :: [ToolRegistration]
    -- ^ The meta tools (activate, deactivate, discover) the session is given.
    , disclosedTools :: [(ToolRegistration, Bool)]
    -- ^ Every registration, its schema narrowed, and whether it is active now.
    }

-- | See 'Disclosure'.
discloseTools :: Session -> Params -> [Binding] -> [ToolRegistration] -> Disclosure
discloseTools session params exposeBindings rawToolRegs =
    Disclosure
        { disclosedMeta = metaTools
        , disclosedTools = [(r, isRegistrationActive activationState r) | r <- allToolRegs]
        }
  where
    -- Compute the activation state from session history
    activationState = foldSession session

    -- Re-hide any 'Expose' argument whose parameter is bound for this
    -- session (§7): read fresh, never baked into the registrations themselves.
    allToolRegs
        | null exposeBindings = rawToolRegs
        | otherwise = map (Bindings.narrowExposedSchema params exposeBindings) rawToolRegs

    -- Extract all unique toolgroups from the registrations (returns a Set)
    allToolgroups :: Set ToolgroupName
    allToolgroups = extractToolgroups allToolRegs

    -- Determine which toolgroups are active vs inactive
    activeToolgroups :: Set ToolgroupName
    activeToolgroups = Set.filter (isToolgroupActive activationState) allToolgroups
    inactiveToolgroups :: Set ToolgroupName
    inactiveToolgroups = allToolgroups Set.\\ activeToolgroups

    -- Build meta tools conditionally based on active/inactive toolgroups
    metaTools =
        concat
            [ [makeActivateTool inactiveToolgroups | not (Set.null inactiveToolgroups)]
            , [makeDeactivateTool activeToolgroups | not (Set.null activeToolgroups)]
            , [makeDiscoverTools allToolgroups | not (Set.null allToolgroups)]
            ]

-- | Check if a ToolRegistration is active based on the activation state
isRegistrationActive :: ToolboxSessionState -> ToolRegistration -> Bool
isRegistrationActive activationState toolReg =
    case toolReg.toolActivation of
        Nothing -> True -- No activation control = always visible
        Just AlwaysActivated -> True -- Always activated
        Just (OnDemandActivated toolgroup) ->
            -- Check if the toolgroup is active in the session state
            isToolgroupActive activationState toolgroup

-- | The tools the LLM is given: the meta tools, then the active registrations.
visibleTools :: Disclosure -> [ToolRegistration]
visibleTools d = d.disclosedMeta ++ [r | (r, True) <- d.disclosedTools]

{- | The tools a call of the session's last LLM turn is looked up in.

The session holds that turn already, so its activation state is the one
after the calls: the group a pending @meta_activate_tool@ names is active,
and one a pending @meta_deactivate_tool@ names is not. 'visibleTools' would
leave out the very tool, or the very group, the call is about. So:

* the meta tools are always there, and know every toolgroup. Turning on a
  group that is on, or off one that is off, changes nothing and succeeds;
* a toolgroup's tools are there when it was active before the turn (the
  model was offered them) or is after it (the turn turned it on).
-}
callableTools :: Session -> [ToolRegistration] -> [ToolRegistration]
callableTools session regs =
    concat [[makeActivateTool toolgroups, makeDeactivateTool toolgroups, makeDiscoverTools toolgroups] | not (Set.null toolgroups)]
        ++ filter (\r -> isRegistrationActive before r || isRegistrationActive after r) regs
  where
    toolgroups = extractToolgroups regs
    after = foldSession session
    before = foldSession session{turns = drop 1 (dropWhile (not . isLlmTurn) session.turns)}

    isLlmTurn :: Turn -> Bool
    isLlmTurn LlmTurn{} = True
    isLlmTurn _ = False

-- | Convert a ToolRegistration to a SystemTool for the Session agent.
toolRegistrationToSystemTool :: ToolRegistration -> SystemTool
toolRegistrationToSystemTool reg =
    let llmTool = reg.declareTool
        toolDefv1 =
            SystemToolDefinitionV1
                { name = llmTool.toolDescriptionName.getToolName
                , llmName = llmTool.toolDescriptionName.getToolName
                , description = llmTool.toolDescriptionText
                , properties = llmTool.toolDescriptionParamProperties
                , raw =
                    Aeson.object
                        [ "type" .= ("function" :: Text)
                        , "function"
                            .= Aeson.object
                                [ "name" .= llmTool.toolDescriptionName.getToolName
                                , "description" .= llmTool.toolDescriptionText
                                , "parameters" .= toolParamsToJson llmTool.toolDescriptionParamProperties
                                ]
                        ]
                }
     in SystemTool $ V1 toolDefv1

{- | Convert tool parameters to JSON schema.

Only properties with 'propertyRequired = True' are included in the 'required' array.
-}
toolParamsToJson :: [ParamProperty] -> Aeson.Value
toolParamsToJson props =
    Aeson.object
        [ "type" .= ("object" :: Text)
        , "properties" .= KeyMap.fromList (map paramPropertyToJson props)
        , "required" .= map propertyKey (filter propertyRequired props)
        , "additionalProperties" .= False
        ]
  where
    paramPropertyToJson :: ParamProperty -> (Aeson.Key, Aeson.Value)
    paramPropertyToJson p = (AesonKey.fromText p.propertyKey, paramTypeToJson p)
    paramTypeToJson :: ParamProperty -> Aeson.Value
    paramTypeToJson p =
        Aeson.object $
            [ "type" .= paramTypeToString p.propertyType
            , "description" .= p.propertyDescription
            ]
                ++ case p.propertyType of
                    EnumParamType values -> ["enum" .= values]
                    _ -> []

    paramTypeToString :: ParamType -> Text
    paramTypeToString NullParamType = "null"
    paramTypeToString StringParamType = "string"
    paramTypeToString BoolParamType = "boolean"
    paramTypeToString NumberParamType = "number"
    paramTypeToString (EnumParamType _) = "string"
    paramTypeToString (OpaqueParamType t) = t
    paramTypeToString (MultipleParamType t) = t
    paramTypeToString (ObjectParamType _) = "object"
    paramTypeToString (SchemaParamType _) = "object"
