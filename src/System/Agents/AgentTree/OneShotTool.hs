{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | Provides a version of turnAgentRuntimeIntoIOTool based on OneShot.hs
implementation of LLM session calls.

This module has been updated to work with OS-native structures and includes
TUI visibility support for subcall conversations.

Type conversion strategy:
- Base.ConversationId is used throughout most logic (from System.Agents.Base)
- OS.Core.Types.ConversationId/EntityId are only used when interacting with OS World
- Conversion: Base.ConversationId (UUID) -> EntityId (UUID) -> OS ConversationId
-}
module System.Agents.AgentTree.OneShotTool (
    Trace (..),
    turnAgentRuntimeIntoIOTool,
) where

import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO)
import Control.Exception (Exception (..), SomeAsyncException, catch, finally, fromException, throwIO)
import Control.Monad (forM_)
import Data.Aeson ((.=))
import Data.Dynamic (toDyn)
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as CByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (getCurrentTime)
import Prod.Tracer (Tracer (..), contramap)

import System.Agents.Tools.Arguments (quoted)
import System.Agents.AgentFactory (AgentDeps, AgentRole (..), buildAgent)
import qualified System.Agents.AgentFactory as AgentFactory
import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.Base (HelperRef (..))
import qualified System.Agents.Budget.Delegation as Delegation
import qualified System.Agents.Budget.Run as Budget
import qualified System.Agents.Budget.RunLimits as RunLimits
import System.Agents.OS.Conversation (
    ConversationConfig (..),
    ConversationState (..),
    ConversationStatus (..),
    Lineage (..),
    emptyLineage,
    pushLineage,
 )
import qualified System.Agents.OS.Conversation as OSConv
import System.Agents.OS.Core.Types (
    AgentId (..),
    ConversationId (..),
    EntityId (..),
 )
import System.Agents.OS.Core.World (World, setComponent)
import qualified System.Agents.OS.Core.World as OSWorld
import System.Agents.OS.Events (OSEmission (..))
import System.Agents.Session.Async.Engine (exceptionText)
import System.Agents.Session.Base (
    Agent (..),
    CallMode (..),
    SessionRelation (..),
    callModeText,
    parseCallMode,
    LlmResponse (..),
    LlmTurnContent (..),
    MailBody (UserMessage),
    Outgoing (..),
    PartialUserTurnContent (..),
    Priority (Normal),
    Sender (FromUser),
    Session (..),
    Turn (..),
    UserQuery (..),
    newInMemoryMailbox,
    newTurnId,
 )
import qualified System.Agents.Session.Base as SessionBase
import System.Agents.Session.Loop (run)
import qualified System.Agents.SessionStore as SessionStore
import System.Agents.ToolRegistration (
    ToolRegistration,
    registerIOScriptInLLM,
 )
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..))

-- Import ToolExecutionContext with qualified access to avoid ambiguity with Agent fields.
-- DuplicateRecordFields allows both Agent and ToolExecutionContext to have the same field names.
import qualified System.Agents.Tools.Bindings as Bindings
import qualified System.Agents.Tools.Helpers as Helpers
import qualified System.Agents.Tools.TailCall as TailCall
import qualified System.Agents.Session.Continue as SessionContinue
import System.Agents.Tools.Bindings.Types (
    AgentAddress (..),
    AgentBinding (..),
    Binding (..),
    BindingValue (..),
    DerivedNarrowing (..),
    ScopedBinding (..),
    WhenUnbound (..),
    reRootBindings,
 )
import System.Agents.Tools.Context (CallStackEntry (..), ToolExecutionContext (..))
import qualified System.Agents.Tools.Context as Ctx
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.Params.Types (ParamName, ParamValue (..), Params)

-------------------------------------------------------------------------------
-- Trace Types
-------------------------------------------------------------------------------

newtype Trace
    = OneShotTrace AgentFactory.Trace
    deriving (Show)

-------------------------------------------------------------------------------

-- | Data type for the prompt argument to the sub-agent.
data PromptOtherAgent = PromptOtherAgent
    { what :: Text
    , poaBindings :: Maybe [AgentBinding]
    {- ^ Narrows one of the helper's own tool arguments, or one of its
    helpers' (@todos/tool-partial-application.md@, §8.3). Resolved against
    the caller's 'ctxParams' when this call is made.
    -}
    , poaWith :: Maybe (Map.Map ParamName BindingValue)
    {- ^ Call-time @with@ (§8.3): fills the helper's own parameters for
    this call, same as the reference's static @with@ (§7), but chosen by
    the calling model. Cannot refill a parameter the reference's @with@
    already fills.
    -}
    , poaMode :: Maybe Text
    {- ^ The call mode (@todos/helper-call-modes.md@ §2), among the ones the
    reference allows; absent means its default (the first one listed).
    -}
    , poaAbandonCalls :: Maybe Bool
    {- ^ For a tail call (§5.5): cancel the session's tool calls still
    running in the background instead of refusing the call.
    -}
    , poaAs :: Maybe Text
    {- ^ Reuses a narrowing @derive_agent@ saved under this name for this
    helper, earlier in the session (§8.4). Its @bindings@ apply before this
    call's own 'poaBindings'; its @with@ fills what this call's own
    'poaWith' and the reference's static @with@ do not.
    -}
    }
    deriving (Show)

instance Aeson.FromJSON PromptOtherAgent where
    parseJSON = Aeson.withObject "PromptOtherAgent" $ \v ->
        PromptOtherAgent
            <$> v Aeson..: "what"
            <*> v Aeson..:? "bindings"
            <*> v Aeson..:? "with"
            <*> v Aeson..:? "mode"
            <*> v Aeson..:? "abandon_calls"
            <*> v Aeson..:? "as"

-------------------------------------------------------------------------------
-- Type Conversions
-------------------------------------------------------------------------------

{- | Convert a Base.AgentId to an OS.Core.Types.AgentId
Base.AgentId wraps UUID, OS.AgentId wraps EntityId which wraps UUID
-}
baseAgentIdToOS :: Base.AgentId -> AgentId
baseAgentIdToOS (Base.AgentId uuid) = AgentId (EntityId uuid)

{- | Convert a Base.ConversationId to an OS.Core.Types.ConversationId
Base.ConversationId wraps UUID, OS.ConversationId wraps EntityId which wraps UUID
-}
baseConversationIdToOS :: Base.ConversationId -> ConversationId
baseConversationIdToOS (Base.ConversationId uuid) = ConversationId (EntityId uuid)

-- | Convert an OS.Core.Types.ConversationId to an EntityId (for World operations)
osConversationIdToEntityId :: ConversationId -> EntityId
osConversationIdToEntityId = unConversationId

-- | Convert a Base.ConversationId directly to an EntityId
baseConversationIdToEntityId :: Base.ConversationId -> EntityId
baseConversationIdToEntityId (Base.ConversationId uuid) = EntityId uuid

-- | Create a new Base.ConversationId
newBaseConversationId :: IO Base.ConversationId
newBaseConversationId = Base.newConversationId

-------------------------------------------------------------------------------

{- | Converts an OSAgentNode into an IO Tool using the OneShot session-based approach.

This version uses the LLM session calls from OneShot.hs. It creates an Agent from
the OSAgentNode, runs it with a session, and returns the result.

When the ToolExecutionContext includes a World and 'ctxEmit', this function:
1. Inserts the subcall conversation into the OS World as a first-class entity
2. Emits 'EmitSubcallStarted' at the beginning
3. Emits 'EmitSubcallCompleted' or 'EmitSubcallFailed' at the end

This enables TUI\/runner visibility for subcall conversations, showing
parent/child relationships and tracking subcall lifecycle.

Type handling:
- ctx.ctxConversationId is Base.ConversationId (from Tools.Context)
- OS World operations use OS.Core.Types.ConversationId/EntityId
- Session.run uses Base.ConversationId
-}
turnAgentRuntimeIntoIOTool ::
    Tracer IO Trace ->
    -- | Dependencies shared with the calling agent (API keys, session storage)
    AgentDeps ->
    -- | The OS agent node to convert into a tool
    OSAgentNode ->
    -- | The slug of the calling agent (for tracing)
    Base.AgentSlug ->
    -- | The ID of the calling agent (for tracing)
    Base.AgentId ->
    {- | What the reference to this helper says. Its @with@
    (@todos/tool-partial-application.md@, §7) fills the child's parameters
    from the caller's 'ctxParams' at call time. When it is not narrowable
    (§8, Phase 6), the tool has no @bindings@/@with@/@as@; a call that
    passes one all the same is refused, and any inherited binding addressed
    at this agent or below is left out. Its call modes
    (@todos/helper-call-modes.md@ §2) say what a call may mean: with more
    than one the tool takes a @mode@ argument, with exactly one the schema
    is the one it always was.
    -}
    Base.HelperRef ->
    -- | The resulting tool registration
    ToolRegistration
turnAgentRuntimeIntoIOTool tracer deps node callerSlug _callerId helperRef =
    registerIOScriptInLLM io (props ++ modeProps)
  where
    agent = node.osNodeConfig
    mWith = helperRef.hrWith
    narrowable = helperRef.hrNarrowable
    callModes = case helperRef.hrCallModes of
        [] -> [CallReturn]
        modes -> modes
    defaultMode = case callModes of
        (m : _) -> m
        [] -> CallReturn

    -- The @mode@ argument exists only when there is a choice to make.
    modeProps = modeChoice ++ abandonProp
    modeChoice = case callModes of
        (_ : _ : _) ->
            [ ParamProperty
                { propertyKey = "mode"
                , propertyType = EnumParamType (map callModeText callModes)
                , propertyDescription =
                    "what this call means (default \"" <> callModeText defaultMode <> "\"): "
                        <> Text.intercalate "; " (map describeMode callModes)
                , propertyRequired = False
                }
            ]
        _ -> []
    abandonProp =
        [ ParamProperty
                { propertyKey = "abandon_calls"
                , propertyType = BoolParamType
                , propertyDescription =
                    "for a \"tail\" call: cancel your tool calls still running in the background instead of refusing the call (default false)"
                , propertyRequired = False
                }
        | CallTail `elem` callModes
        ]

    describeMode :: CallMode -> Text
    describeMode mode = case mode of
        CallReturn -> "\"return\": the helper runs to its final answer, which is this call's result"
        CallDetached ->
            "\"detached\": the helper runs in a session of its own next to yours, this call returns its session id at once, "
                <> "and you talk by mail (its answers arrive as mail; you write with the io_helpers tool)"
        CallTail ->
            "\"tail\": your session continues with the helper in a fresh context: your conversation is archived, "
                <> "\"what\" is all the helper gets, and its answer is the session's answer. Call it alone in its turn"

    toolText = case callModes of
        [CallReturn] -> asks
        [mode] -> asks <> " (" <> describeMode mode <> ")"
        _ -> asks <> " (see \"mode\" for what the call may mean)"
    asks = "asks a prompt to the expert agent: " <> Base.slug agent <> itsJob
    -- What the helper is for, by its own announce.
    itsJob = case Text.strip (Base.announce agent) of
        "" -> ""
        txt -> " - " <> txt

    -- Define the parameter properties for the LLM tool schema
    props =
        [ ParamProperty
            { propertyKey = "what"
            , propertyType = StringParamType
            , propertyDescription = "the request, with all it needs: the agent sees only this text"
            , propertyRequired = True
            }
        ]
            ++ narrowingProps

    -- What narrows the helper, offered only when the call may do so. The
    -- call still reads and refuses these arguments otherwise.
    narrowingProps
        | not narrowable = []
        | otherwise =
            [ ParamProperty
                { propertyKey = "bindings"
                , propertyType = OpaqueParamType "array"
                , propertyDescription =
                    "fixes tool arguments of this helper, or of its own helpers (see describe_agent): "
                        <> "[{\"agent\": \"<path below this helper; omit for itself; \\\"**\\\" for it and all below>\", "
                        <> "\"tool\": \"<glob, optional>\", \"arg\": \"<name>\", "
                        <> "\"value\": {\"tag\": \"Literal\", \"contents\": <json>} | {\"tag\": \"Param\", \"contents\": \"<your own parameter name>\"}}]"
                , propertyRequired = False
                }
            , ParamProperty
                { propertyKey = "with"
                , propertyType = OpaqueParamType "object"
                , propertyDescription =
                    "fills parameters of this helper for this call: "
                        <> "{\"<parameter name>\": {\"tag\": \"Literal\", \"contents\": <json>} | "
                        <> "{\"tag\": \"Param\", \"contents\": \"<your own parameter name>\"}}"
                , propertyRequired = False
                }
            , ParamProperty
                { propertyKey = "as"
                , propertyType = StringParamType
                , propertyDescription =
                    "name of bindings/with saved with derive_agent, applied before this call's own"
                , propertyRequired = False
                }
            ]

    -- Create the IO script that wraps the agent
    io =
        IOTools.IOScript
            ( IOTools.IOScriptDescription
                ("prompt_agent_" <> Base.slug agent)
                toolText
            )
            runSubAgent

    -- Run the sub-agent with the given prompt and execution context
    runSubAgent :: ToolExecutionContext -> PromptOtherAgent -> IO CByteString.ByteString
    runSubAgent ctx (PromptOtherAgent query mBindingsArg mCallWith mModeArg mAbandon mAs)
        | Left err <- chosenMode = pure $ Text.encodeUtf8 err
        | not narrowable, Just _ <- mBindingsArg =
            pure $ Text.encodeUtf8 $ "agent '" <> Base.slug agent <> "' is not narrowable: 'bindings' on this call is refused"
        | not narrowable, Just _ <- mCallWith =
            pure $ Text.encodeUtf8 $ "agent '" <> Base.slug agent <> "' is not narrowable: 'with' on this call is refused"
        | not narrowable, Just _ <- mAs =
            pure $ Text.encodeUtf8 $ "agent '" <> Base.slug agent <> "' is not narrowable: 'as' on this call is refused"
        | otherwise = case mAs of
            Nothing -> proceed (fromMaybe [] mBindingsArg) (fromMaybe Map.empty mCallWith)
            Just asSlug -> case Map.lookup (Base.slug agent, asSlug) ctx.ctxDerivedNarrowings of
                Nothing ->
                    pure $
                        Text.encodeUtf8 $
                            "no narrowing named " <> quoted asSlug <> " has been derived for '" <> Base.slug agent
                                <> "'; call derive_agent {\"from\": \"" <> Base.slug agent <> "\", \"slug\": \"" <> Text.take 60 asSlug <> "\", ...} first"
                Just dn ->
                    proceed
                        (dn.dnBindings ++ fromMaybe [] mBindingsArg)
                        (Map.union (fromMaybe Map.empty mCallWith) dn.dnWith)
      where
        -- The mode of this call: the one asked for, when the reference
        -- allows it, else the reference's default.
        chosenMode :: Either Text CallMode
        chosenMode = case mModeArg of
            Nothing -> Right defaultMode
            Just txt -> case parseCallMode txt of
                Just mode | mode `elem` callModes -> Right mode
                _ ->
                    Left $
                        "agent '" <> Base.slug agent <> "' cannot be called with mode " <> quoted txt <> ": allowed "
                            <> Text.intercalate ", " (map callModeText callModes)

        proceed :: [AgentBinding] -> Map.Map ParamName BindingValue -> IO CByteString.ByteString
        proceed bindingsArg callWith = case resolveCallBindings ctx.ctxParams bindingsArg of
            Left err -> pure $ Text.encodeUtf8 err
            Right ownScoped -> case chosenMode of
                Left err -> pure $ Text.encodeUtf8 err
                Right CallTail -> runTailCall ctx query (mAbandon == Just True) ownScoped callWith
                Right mode -> runSubAgentWithBindings ctx mode query ownScoped callWith

    runSubAgentWithBindings :: ToolExecutionContext -> CallMode -> Text -> [ScopedBinding] -> Map.Map ParamName BindingValue -> IO CByteString.ByteString
    runSubAgentWithBindings ctx mode query ownScoped callWith = do
        -- Extract the conversation ID from the execution context for tracing
        -- ctx.ctxConversationId is Base.ConversationId
        let parentBaseConvId = ctx.ctxConversationId

        -- Calculate new call stack from parent context for arbitrarily deep nesting
        -- Use qualified access to avoid ambiguity with Agent fields
        let parentCallStack = Ctx.ctxCallStack ctx
        subcallBaseConvId <- newBaseConversationId
        let newEntry = CallStackEntry (Base.slug agent) subcallBaseConvId (length parentCallStack)
        let subcallCallStack = newEntry : parentCallStack

        -- Narrowing helpers, down the call chain (§8.3, Phase 6): the
        -- caller's inherited bindings, re-rooted at this helper, plus this
        -- call's own bindings. Those addressed at the helper itself are
        -- applied now, wrapping its tools for this call only (the shared,
        -- loaded toolboxes are never mutated); the rest travel in the
        -- sub-agent's own 'ctxInheritedBindings' for it to apply when it
        -- prompts its own helpers.
        let inheritedHere = if narrowable then reRootBindings (Base.slug agent) ctx.ctxInheritedBindings else []
            allScoped = ownScoped ++ inheritedHere
            hereBindings = [sb | sb <- allScoped, sbAddress sb == AgentHere]
            restBindings = [sb | sb <- allScoped, sbAddress sb /= AgentHere]
        let parentSessionId = SessionStore.conversationIdToSessionId parentBaseConvId
            depth = length parentCallStack
        -- Phase 5 (@todos/os-as-standalone-server.md@ G10): when the
        -- calling agent was built by the runner ('ctx.ctxRunSubagent' is
        -- installed), run the child as a real, cancellable, observable
        -- session instead of in-tool. Whatever the call narrows -- its own
        -- bindings, inherited ones, 'with' -- travels to the runner as a
        -- 'SubagentNarrowing', which builds the child's agent the way
        -- 'runSubAgentInTool' would. Without the hook (@agents-exe run@,
        -- the durable @session@ CLI, tests that build agents directly) the
        -- call runs in-tool below.
        let refWith = fromMaybe Map.empty mWith
            narrowing =
                SessionBase.SubagentNarrowing
                    { SessionBase.snNode = Just (toDyn node)
                    , SessionBase.snHere = hereBindings
                    , SessionBase.snRest = restBindings
                    , SessionBase.snWith = resolveWith ctx.ctxParams (Map.union refWith (Map.difference callWith refWith))
                    , SessionBase.snMode = mode
                    , SessionBase.snReport = helperRef.hrReport
                    , SessionBase.snSandbox = helperRef.hrSandbox
                    , SessionBase.snBudget = Nothing
                    }
        -- @todos/buckette-integration.md@ §7: the helper's share of this
        -- session's budget, taken before it starts (a refused share is a
        -- refused call), claimed by the helper's session once it exists,
        -- settled when the call ends. A detached helper keeps its share for
        -- its own runs. Nothing happens without buckette.
        let callerKey = AgentFactory.budgetSessionKey parentBaseConvId
        delegated <- Delegation.startDelegation callerKey callerSlug (Base.slug agent) (Base.budget agent) (mode == CallDetached)
        case delegated of
            Left refused -> pure (Text.encodeUtf8 refused)
            Right mDeleg -> runDelegated ctx mode query hereBindings restBindings callWith parentBaseConvId parentCallStack subcallBaseConvId subcallCallStack parentSessionId depth narrowing{SessionBase.snBudget = Delegation.dlToken <$> mDeleg} mDeleg

    runDelegated ::
        ToolExecutionContext ->
        CallMode ->
        Text ->
        [ScopedBinding] ->
        [ScopedBinding] ->
        Map.Map ParamName BindingValue ->
        Base.ConversationId ->
        [CallStackEntry] ->
        Base.ConversationId ->
        [CallStackEntry] ->
        SessionBase.SessionId ->
        Int ->
        SessionBase.SubagentNarrowing ->
        Maybe Delegation.Delegation ->
        IO CByteString.ByteString
    runDelegated ctx mode query hereBindings restBindings callWith parentBaseConvId parentCallStack subcallBaseConvId subcallCallStack parentSessionId depth narrowing mDeleg = do
        let inTool = do
                Delegation.claimShare mDeleg (AgentFactory.budgetSessionKey subcallBaseConvId)
                runSubAgentInTool ctx parentBaseConvId parentCallStack subcallBaseConvId subcallCallStack query hereBindings restBindings callWith
                    `finally` Delegation.finishDelegation mDeleg
        case (mode, Ctx.ctxRunSubagent ctx) of
            -- @todos/helper-call-modes.md@ §4.1: a detached call takes the
            -- same hook as a returning one and does not run the waiter it
            -- is handed, which is the only thing tying the child's life to
            -- the call. No @subcall.*@ events: the child is announced by
            -- @session.created@. Without a runner (@agents-exe run@) the
            -- path is the front-end's spawn hook, in memory.
            (CallDetached, Just hook) -> do
                resolved <- hook parentSessionId (Base.slug agent) narrowing query
                case resolved of
                    Left err -> Delegation.finishDelegation mDeleg >> pure (detachedError err)
                    Right (childSessionId, _waiter) -> pure (detachedResult childSessionId)
            (CallDetached, Nothing) -> case Ctx.ctxSpawnSession ctx of
                Nothing -> Delegation.finishDelegation mDeleg >> pure (detachedError "detached helper sessions are not available in this context")
                Just spawn -> do
                    spawned <- spawn (Base.slug agent) narrowing query
                    case spawned of
                        Left err -> Delegation.finishDelegation mDeleg >> pure (detachedError err)
                        Right child -> pure (detachedResult child)
            (_, Just hook) -> do
                resolved <- hook parentSessionId (Base.slug agent) narrowing query
                case resolved of
                    -- The hook could not resolve this helper as a session:
                    -- fall back to the in-tool path below, which already has
                    -- the exact 'node' in hand. Once a child session has
                    -- actually started (the 'Right' case), a failure is real
                    -- and reported, never retried in-tool (that would run
                    -- the call twice).
                    Left _resolutionErr -> inTool
                    Right (childSessionId, waiter) -> do
                        -- Same report as the in-tool path makes: the call's
                        -- tracking entity learns its child session, so a
                        -- detached placeholder shows it and
                        -- @send-to-tool-call@ can reach the helper.
                        traverse_ ($ childSessionId) (Ctx.ctxRecordChildSession ctx)
                        runSubAgentViaRunner (Ctx.ctxEmit ctx) parentSessionId depth childSessionId waiter
                            `finally` Delegation.finishDelegation mDeleg
            (_, Nothing) -> inTool

    {- A tail call (@todos/helper-call-modes.md@ §5.2): the restrictions
    are checked, the request is posted as control mail to the session's own
    mailbox, and the loop's driver replaces the frame before the next
    completion. Where the agent has no session of its own (a helper running
    in-tool), the call is refused.
    -}
    runTailCall :: ToolExecutionContext -> Text -> Bool -> [ScopedBinding] -> Map.Map ParamName BindingValue -> IO CByteString.ByteString
    runTailCall ctx query abandon ownScoped callWith = do
        let inheritedHere = if narrowable then reRootBindings (Base.slug agent) ctx.ctxInheritedBindings else []
            allScoped = ownScoped ++ inheritedHere
            refWith = fromMaybe Map.empty mWith
            narrowing =
                SessionBase.SubagentNarrowing
                    { SessionBase.snNode = Just (toDyn node)
                    , SessionBase.snHere = [sb | sb <- allScoped, sbAddress sb == AgentHere]
                    , SessionBase.snRest = [sb | sb <- allScoped, sbAddress sb /= AgentHere]
                    , SessionBase.snWith = resolveWith ctx.ctxParams (Map.union refWith (Map.difference callWith refWith))
                    , SessionBase.snMode = CallTail
                    , SessionBase.snReport = helperRef.hrReport
                    , SessionBase.snSandbox = Nothing
                    , SessionBase.snBudget = Nothing
                    }
            request =
                SessionBase.ContinueCall
                    { SessionBase.ccTarget = Just (Base.slug agent)
                    , SessionBase.ccPrompt = query
                    , SessionBase.ccReason = SessionBase.ContinueTailCall
                    , SessionBase.ccNarrowing = narrowing
                    }
        continued <- TailCall.requestContinue ctx abandon request
        pure . LByteString.toStrict . Aeson.encode $ case continued of
            Left err -> Aeson.object ["mode" .= ("tail" :: Text), "error" .= err]
            Right requestId -> SessionContinue.tailCallResult (Base.slug agent) requestId

    detachedResult :: SessionBase.SessionId -> CByteString.ByteString
    detachedResult child = LByteString.toStrict $ Aeson.encode $ Helpers.detachedCallResult (Base.slug agent) child

    detachedError :: Text -> CByteString.ByteString
    detachedError err =
        LByteString.toStrict . Aeson.encode $
            Aeson.object ["mode" .= ("detached" :: Text), "error" .= err]

    runSubAgentViaRunner :: Maybe (OSEmission -> IO ()) -> SessionBase.SessionId -> Int -> SessionBase.SessionId -> IO (Either Text Text) -> IO CByteString.ByteString
    runSubAgentViaRunner mEmit parentSessionId depth childSessionId waiter = do
        traverse_
            (\emitFn -> emitFn (EmitSubcallStarted parentSessionId childSessionId (Base.slug agent) depth))
            mEmit
        outcome <-
            catch
                waiter
                ( \e -> do
                    case fromException e of
                        Just (_ :: SomeAsyncException) -> throwIO e
                        Nothing -> pure ()
                    pure $ Left (exceptionText e)
                )
        case outcome of
            Right resultText -> do
                traverse_ (\emitFn -> emitFn (EmitSubcallCompleted childSessionId (Just resultText))) mEmit
                pure $ Text.encodeUtf8 resultText
            Left errMsg -> do
                traverse_ (\emitFn -> emitFn (EmitSubcallFailed childSessionId errMsg)) mEmit
                throwIO $ SubAgentFailed (Base.slug agent) errMsg

    runSubAgentInTool ::
        ToolExecutionContext ->
        Base.ConversationId ->
        [CallStackEntry] ->
        Base.ConversationId ->
        [CallStackEntry] ->
        Text ->
        [ScopedBinding] ->
        [ScopedBinding] ->
        Map.Map ParamName BindingValue ->
        IO CByteString.ByteString
    runSubAgentInTool ctx parentBaseConvId parentCallStack subcallBaseConvId subcallCallStack query hereBindings restBindings callWith = do
        -- @todos/buckette-integration.md@ §4.3: a helper run in-tool has no
        -- loop driver of its own to settle its run's hold; the call does.
        let settleChildRun = RunLimits.endRun (AgentFactory.budgetSessionKey subcallBaseConvId) >> Budget.getBudgetEnv >>= mapM_ (\env -> Budget.endRun env (AgentFactory.budgetSessionKey subcallBaseConvId) "idle")
        -- Extract OS integration fields from context (same as before Phase
        -- 5 split this branch out of the unconditional path).
        let mWorld = Ctx.ctxWorld ctx
        let mEmit = Ctx.ctxEmit ctx
        let mParentBaseConv = Ctx.ctxParentConversation ctx

        nodeForCall <-
            if null hereBindings
                then pure node
                else do
                    rawTools <- readTVarIO node.osNodeTools
                    let toolBindings = [Binding (sbTool sb) (sbArg sb) (Literal (sbValue sb)) Omit | sb <- hereBindings]
                        wrappedTools = map (Bindings.applyBindings toolBindings) rawTools
                    wrappedToolsTVar <- newTVarIO wrappedTools
                    pure node{osNodeTools = wrappedToolsTVar}

        -- Build the sub-agent with the caller's dependencies, then attach the
        -- OS integration fields: the World and 'ctxEmit' are essential for
        -- nested subcalls to be visible in the TUI
        sessionAgent0 <-
            buildAgent
                (contramap OneShotTrace tracer)
                deps
                (SubAgent parentBaseConvId subcallCallStack)
                subcallBaseConvId
                nodeForCall
        -- A call-time 'with' (§8.3) cannot refill a parameter the
        -- reference's own static 'with' (§7) already fills.
        let refWith = fromMaybe Map.empty mWith
            effectiveCallWith = Map.difference callWith refWith
            withOverlay = resolveWith ctx.ctxParams (Map.union refWith effectiveCallWith)
        let sessionAgent =
                sessionAgent0
                    { SessionBase.ctxWorld = mWorld
                    , SessionBase.ctxEmit = mEmit
                    , SessionBase.ctxParams = Map.union withOverlay sessionAgent0.ctxParams
                    , SessionBase.ctxInheritedBindings = restBindings
                    , -- Phase 4 (@todos/session-mailbox.md@ §5, D12): handed
                      -- down the same way as ctxWorld/ctxEmit, so a
                      -- deeply-nested helper can still send-message /
                      -- spawn-session.
                      SessionBase.ctxMailRouter = Ctx.ctxMailRouter ctx
                    , SessionBase.ctxSpawnSession = Ctx.ctxSpawnSession ctx
                    , -- Phase 5 (@todos/os-as-standalone-server.md@ G10): handed
                      -- down the same way, so a nested helper's own
                      -- prompt_agent_* calls also run as real sessions when
                      -- the whole tree is under the runner.
                      SessionBase.ctxRunSubagent = Ctx.ctxRunSubagent ctx
                    , SessionBase.ctxSessionSandbox = Ctx.ctxSessionSandbox ctx
                    , -- Phase 6 (@todos/session-mailbox.md@ §7): handed down the same way.
                      SessionBase.ctxWatchSession = Ctx.ctxWatchSession ctx
                    , SessionBase.ctxUnwatchSession = Ctx.ctxUnwatchSession ctx
                    }

        -- Set the query on the agent
        agentWithQuery <- agentSetQuery (UserQuery query []) sessionAgent

        -- Create a fresh session with media support (version 1), identified
        -- like its conversation so that its own sub-agents can name it as parent
        let subcallSessionId = SessionStore.conversationIdToSessionId subcallBaseConvId
        let parentSessionId = SessionStore.conversationIdToSessionId parentBaseConvId
        session0 <- Session [] subcallSessionId Nothing <$> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing

        -- Phase 4 (@todos/session-mailbox.md@ §5): report this call's own
        -- child session id back to its tracking entity (if one is watching,
        -- i.e. this call is running through the async engine), so a
        -- detached placeholder can show it and the caller can
        -- @send-message@ a helper that is still working.
        traverse_ ($ subcallSessionId) (Ctx.ctxRecordChildSession ctx)

        -- Get current time for timestamps
        now <- getCurrentTime

        let depth = length parentCallStack

        -- Insert into OS World and emit start event if OS integration is available
        -- Convert Base.ConversationId to OS types for World operations
        let subcallOSConvId = baseConversationIdToOS subcallBaseConvId
        let subcallEntityId = osConversationIdToEntityId subcallOSConvId

        -- Insert conversation into OS World if world is available
        case mWorld of
            Just world -> do
                -- Insert ConversationConfig using OS ConversationId
                let convConfig =
                        ConversationConfig
                            { conversationTitle = Just $ "↳ " <> Base.slug agent
                            , conversationMetadata =
                                Map.fromList
                                    [ ("agentSlug", Aeson.String $ Base.slug agent)
                                    , ("callerSlug", Aeson.String callerSlug)
                                    , ("isSubcall", Aeson.Bool True)
                                    ]
                            }

                -- Create TVar for last activity
                lastActivityVar <- newTVarIO now

                -- Convert Base.AgentId to OS.AgentId for conversation state
                let osAgentId = baseAgentIdToOS node.osNodeAgentId

                -- Insert ConversationState using OS AgentId
                let convState =
                        ConversationState
                            { conversationAgentId = osAgentId
                            , conversationStatus = ConversationActive
                            , conversationStartedAt = now
                            , conversationLastActivity = lastActivityVar
                            }

                -- Build lineage with parent link if available
                -- Convert parent Base.ConversationId to EntityId for lineage
                lineage <- case mParentBaseConv of
                    Just parentConvId -> do
                        let parentEntityId = baseConversationIdToEntityId parentConvId
                        let baseLineage = pushLineage OSConv.ConversationFrame parentEntityId now emptyLineage
                        pure $ pushLineage OSConv.ConversationFrame subcallEntityId now baseLineage
                    Nothing -> pure $ pushLineage OSConv.ConversationFrame subcallEntityId now emptyLineage

                -- Perform all insertions atomically
                atomically $ do
                    setComponent world subcallEntityId convConfig
                    setComponent world subcallEntityId convState
                    setComponent world subcallEntityId (Lineage $ OSConv.lineageStack lineage)
            Nothing -> pure ()

        -- Phase 2c/3c (@todos/os-as-standalone-server.md@ G3/G10): report
        -- the subcall start to the runner's stream through 'ctxEmit', the
        -- one emission mechanism. The child is not (yet) a runner session,
        -- so its 'SessionId' is just the id 'OneShotTool' already generates
        -- for it (the session-shaped view of 'subcallBaseConvId').
        traverse_
            (\emitFn -> emitFn (EmitSubcallStarted parentSessionId subcallSessionId (Base.slug agent) depth))
            mEmit

        -- While it runs, the helper's own mailbox is addressable on the
        -- router (@todos/session-mailbox.md@ §5: "the root and every
        -- sub-agent session register"), so its caller can @send-message@ or
        -- @send-to-tool-call@ it. It reads that mail before its next LLM
        -- completion. The server's router keeps no registrations, and there
        -- a sub-agent is a session of its own anyway.
        unregister <- case (Ctx.ctxMailRouter ctx, agentWithQuery.ctxMailbox) of
            (Just router, Just mb) ->
                router.mrRegister
                    subcallSessionId
                    SessionBase.MailboxInfo
                        { SessionBase.miAgentSlug = Just (Base.slug agent)
                        , SessionBase.miParent = Just parentSessionId
                        , SessionBase.miStatus = "running"
                        , SessionBase.miMailScope = fromMaybe SessionBase.MailScopeSubtree (Base.mailScope agent)
                        , SessionBase.miInterruptScope = fromMaybe SessionBase.MailScopeChildren (Base.interruptScope agent)
                        , SessionBase.miRelation = Just RelationCall
                        }
                    mb
            _ -> pure (pure ())

        -- Run the agent and handle result
        -- Session.run uses Base.ConversationId
        result <-
            runSubAgentWithEventEmission
                (Base.slug agent)
                subcallBaseConvId
                session0
                agentWithQuery
                mWorld
                mEmit
                (Ctx.ctxProgressCallback ctx)
                `finally` (unregister >> settleChildRun)

        -- Return the result
        pure $ Text.encodeUtf8 result

-- | A helper whose run failed: thrown so that its call is a failed call.
data SubAgentFailed = SubAgentFailed Base.AgentSlug Text
    deriving (Show)

instance Exception SubAgentFailed where
    displayException (SubAgentFailed slug why) = Text.unpack $ "the agent " <> slug <> " failed: " <> why

{- | Run the sub-agent with event emission for TUI visibility.

This function wraps the agent's step function to emit progress events after each
step, enabling the TUI to show the conversation as it loads. Without this, the TUI
would only see the start and end events, not the intermediate progress.

Uses Base.ConversationId throughout, converting to OS types only for World operations.
-}
runSubAgentWithEventEmission ::
    Base.AgentSlug ->
    Base.ConversationId ->
    Session ->
    Agent (LlmTurnContent, Session) ->
    Maybe World ->
    -- | Phase 2c/3c: subcall lifecycle, reported to the runner's stream.
    Maybe (OSEmission -> IO ()) ->
    -- | Progress callback of the calling tool call, if it runs in the background
    Maybe (Aeson.Value -> IO ()) ->
    IO Text
runSubAgentWithEventEmission slug baseConvId session0 agent mWorld mEmit mReportProgress = do
    let childSessionId = SessionStore.conversationIdToSessionId baseConvId
    -- Report progress to the calling tool call, if it runs in the
    -- background. There is no runner event for a sub-agent's step-by-step
    -- progress (Phase 3c retires 'OSEvent_SubcallProgress', which used to
    -- carry a whole 'Session'; Phase 5 gives a real sub-agent session its
    -- own 'SessionUpdated' events instead).
    let emitProgress sess = forM_ mReportProgress ($ subAgentProgress sess)

    -- Wrap the agent's step function to emit progress after each step
    latest <- newIORef session0
    let agentWithProgress = wrapAgentWithProgress (\sess -> writeIORef latest sess >> emitProgress sess) agent

    result <-
        catch
            ( do
                (finalTurnContent, finalSession) <- run baseConvId agentWithProgress session0
                -- Emit final progress with the completed session
                emitProgress finalSession
                -- Extract and return the response text
                let resultText = extractResponseText finalTurnContent.llmResponse
                pure $ Right resultText
            )
            ( \e -> do
                -- Cancellation (e.g. cancel-tool-call) must stop the sub-agent,
                -- not be reported as a failure.
                case fromException e of
                    Just (_ :: SomeAsyncException) -> throwIO e
                    Nothing -> pure ()
                case fromException e of
                    -- @todos/buckette-integration.md@ §7.1: a helper stopped
                    -- by its share answers with what it produced.
                    Just (Budget.BudgetRefused refusal) -> do
                        sess <- readIORef latest
                        let produced = case sess.turns of
                                (LlmTurn llm _ : _) -> fromMaybe "" llm.llmResponse.responseText
                                _ -> ""
                        pure $ Right (Delegation.stoppedCallText refusal produced)
                    Nothing -> do
                        let errMsg = exceptionText e
                        pure $ Left errMsg
            )

    -- Emit completion or failure through 'ctxEmit', and update the OS
    -- World status if any.
    case result of
        Right resultText -> do
            traverse_ (\emitFn -> emitFn (EmitSubcallCompleted childSessionId (Just resultText))) mEmit
            -- Update OS World status if available
            -- Convert Base.ConversationId to OS types for World update
            case mWorld of
                Just world -> do
                    let osConvId = baseConversationIdToOS baseConvId
                    updateConversationStatus world osConvId ConversationArchived
                Nothing -> pure ()
        Left errMsg -> do
            traverse_ (\emitFn -> emitFn (EmitSubcallFailed childSessionId errMsg)) mEmit
            -- Update OS World status if available
            -- Convert Base.ConversationId to OS types for World update
            case mWorld of
                Just world -> do
                    let osConvId = baseConversationIdToOS baseConvId
                    updateConversationStatus world osConvId (ConversationError errMsg)
                Nothing -> pure ()

    -- Return result or re-throw error
    case result of
        Right resultText -> pure resultText
        Left errMsg -> throwIO $ SubAgentFailed slug errMsg

{- | Progress payload describing where a sub-agent is, reported to the
calling tool call.
-}
subAgentProgress :: Session -> Aeson.Value
subAgentProgress sess =
    Aeson.object
        [ "message" .= describe sess.turns
        , "turns" .= length sess.turns
        ]
  where
    describe :: [Turn] -> Text
    describe = \case
        [] -> "sub-agent starting"
        (LlmTurn llm _ : _)
            | null llm.llmToolCalls -> "sub-agent answered"
            | otherwise -> "sub-agent calling " <> Text.intercalate ", " (map SessionBase.llmToolCallName llm.llmToolCalls)
        (UserTurn _ _ : _) -> "sub-agent waiting for its LLM"
        (PartialUserTurn partial _ : _) ->
            "sub-agent has " <> Text.pack (show (length partial.pTrackedToolCalls)) <> " tool calls in progress"

{- | Wrap an agent's step function to emit progress events after each step.

This allows the TUI to track the conversation as it progresses, showing
intermediate states rather than just the final result.
-}
wrapAgentWithProgress ::
    (Session -> IO ()) ->
    Agent (LlmTurnContent, Session) ->
    Agent (LlmTurnContent, Session)
wrapAgentWithProgress emitProgress agent =
    agent
        { step = \sess -> do
            -- Emit progress before executing the step
            emitProgress sess
            -- Execute the original step
            result <- agent.step sess
            pure result
        }

{- | Update conversation status in OS World.
Takes OS.Core.Types.ConversationId since this is a World operation.
-}
updateConversationStatus :: World -> ConversationId -> ConversationStatus -> IO ()
updateConversationStatus world osConvId newStatus = do
    now <- getCurrentTime
    let entityId = unConversationId osConvId
    mState <- atomically $ OSWorld.getComponent @ConversationState world entityId
    case mState of
        Just state -> do
            -- Update last activity
            newLastActivity <- newTVarIO now
            atomically $ do
                let updatedState =
                        state
                            { conversationStatus = newStatus
                            , conversationLastActivity = newLastActivity
                            }
                setComponent world entityId updatedState
        Nothing -> pure ()

{- | Resolves a reference's @with@ against the caller's 'ctxParams'
(@todos/tool-partial-application.md@, §7). A 'Param' that the caller has no
value for is left out: the child falls back to its own process value or
default, and a still-required, still-missing parameter fails the call the
same way an unbound binding does. A 'Literal' is never secret, since it is
the agent author's own text, not something routed through the model.
-}
resolveWith :: Params -> Map.Map ParamName BindingValue -> Params
resolveWith callerParams = Map.mapMaybe resolveOne
  where
    resolveOne (Literal v) = Just (ParamValue v False)
    resolveOne (Param p) = Map.lookup p callerParams

{- | Resolves a @prompt_agent_*@ call's own @bindings@ argument
(@todos/tool-partial-application.md@, §8.3) against the caller's
'ctxParams'. A 'Literal' value is never secret (the caller's own model
wrote it); a 'Param' inherits secrecy from the caller's value. An
unresolvable 'Param' fails the whole call when its policy is 'Fail' (told
to the caller's model, so it can retry, per D8's "errors the model can fix
are told to it"), and is dropped silently when it is not: the target
argument is simply left unbound, as if the binding had not been given.
-}
resolveCallBindings :: Params -> [AgentBinding] -> Either Text [ScopedBinding]
resolveCallBindings callerParams = go []
  where
    go :: [ScopedBinding] -> [AgentBinding] -> Either Text [ScopedBinding]
    go acc [] = Right (reverse acc)
    go acc (b : bs) = case abValue b of
        Literal v -> go (ScopedBinding (abAgent b) (abTool b) (abArg b) v False : acc) bs
        Param p -> case Map.lookup p callerParams of
            Just pv -> go (ScopedBinding (abAgent b) (abTool b) (abArg b) (pvValue pv) (pvSecret pv) : acc) bs
            Nothing -> case abWhenUnbound b of
                Fail -> Left $ "binding for argument '" <> abArg b <> "' has no value for parameter '" <> p <> "'"
                _ -> go acc bs

{- | Set the user query on an agent.

Pre-loads it as one 'UserMessage' envelope on a fresh in-memory mailbox
rather than answering 'usrQuery' (@todos/session-mailbox.md@, Phase 1); see
'System.Agents.OneShot.agentSetQuery'.
-}
agentSetQuery :: UserQuery -> Agent r -> IO (Agent r)
agentSetQuery query agent = do
    mb <- newInMemoryMailbox
    _ <- mb.mbSend Outgoing{outId = Nothing, outFrom = FromUser Nothing, outPriority = Normal, outHops = 0, outBody = UserMessage query}
    pure agent{ctxMailbox = Just mb}

extractResponseText :: LlmResponse -> Text
extractResponseText (LlmResponse txt _thinking _ _) =
    fromMaybe "" txt
