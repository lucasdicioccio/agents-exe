{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The single place where a loaded agent node becomes a runnable 'Agent'.

Every front-end (one-shot @run@, the TUI, the durable @session@ commands, the
MCP server, and agents called as tools by other agents) builds its agents with
'buildAgent', so they all get the same behaviour:

1. prompt, tools, tool execution, and the LLM completion function;
2. the execution settings from the agent's JSON, and what its tools declare
   for their own calls ('applyAgentDurableConfigWith', 'declaredDispositions');
   calls to tools declared by schema only are always deferred
   ('withForcedDeferrals', 'forcedDeferrals');
3. the optional continuation store and tool cache from 'AgentDeps';
4. progressive disclosure of tools ('agentEvaluateActiveTools');
5. session persistence into the 'SessionSink' from 'AgentDeps', installed
   last so it does not depend on fields set afterwards.

The agent never writes to stdout or stderr: front-ends that print (for
example thinking output) decorate the result.
-}
module System.Agents.AgentFactory (
    -- * Building agents
    buildAgent,
    AgentRole (..),
    budgetSessionKey,

    -- * Dependencies
    AgentDeps (..),
    defaultAgentDeps,
    fileAgentDeps,
    SessionSink (..),
    Completion,

    -- * Traces
    Trace (..),
    mapProgressiveDisclosureTrace,

    -- * Helpers
    toolRegistrationToSystemTool,
    declaredDispositions,
    forcedDeferrals,
) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.UUID as UUID
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Maybe
import Control.Applicative ((<|>))
import Data.Foldable (for_)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as NetHttpClient
import Prod.Tracer (Tracer, contramap)

import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.ApiKeys (LoadedApiKeys, lookupApiKey, missingApiKeyMessage)
import System.Agents.Base (ConversationId)
import qualified System.Agents.Base as Base
import qualified System.Agents.Budget.Container as Container
import qualified System.Agents.Budget.Delegation as Delegation
import qualified System.Agents.Budget.Run as Budget
import qualified System.Agents.Budget.Session as BudgetSession
import qualified System.Agents.Budget.RunLimits as RunLimits
import qualified System.Agents.Budget.Tools as BudgetTools
import System.Agents.Budget.Types (BucketRef (..), BudgetConfig (..), BudgetMode (..))
import System.Agents.Budget.Types (RunLimits (..))
import System.Agents.Combinators.ProgressiveDisclosure (agentEvaluateActiveTools, toolRegistrationToSystemTool)
import qualified System.Agents.Combinators.ProgressiveDisclosure as ProgressiveDisclosure
import System.Agents.Combinators.StoreSessionProgress (SessionSink (..), agentPersistSession)
import System.Agents.ExpectedAddress (Expected, addressRefusal, addressRefusalMessage, isExpecting, noExpected)
import System.Agents.FailureCause (FailureCause, FailureCode (..), LlmCallFailed (..), causeOfException, failureCause)
import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Session.AgentConfig (DeclaredDispositions, applyAgentDurableConfigWith, withForcedDeferrals, withoutUserAddresses)
import System.Agents.Session.Async (ContinuationStore)
import System.Agents.Session.Base
import qualified System.Agents.Session.Compat as SessionCompat
import System.Agents.Session.GivenAddresses (guardPortal)
import System.Agents.Session.Narrow (removedToolMessage)
import System.Agents.Session.OpenAI (OpenAICompletionConfig (..), RefusedImages, RefusedWithImages (..), mkOpenAICompletion, newRefusedImages)
import System.Agents.Session.Step (naiveTilNoToolCallStep)
import System.Agents.SessionStore (SessionLabels (..), SessionStore, conversationIdToSessionId)
import qualified System.Agents.ToolPortal as ToolPortal
import qualified System.Agents.ToolRegistration as ToolRegistration
import System.Agents.ToolSchema (ToolDescription (..), getToolName)
import System.Agents.Tools.Cache (ToolCache)
import System.Agents.Tools.Context (CallStackEntry (..), ToolCall (..), ToolPortal, ToolResult (..), noClientHere)
import System.Agents.Tools.ExecuteToolCall (executeLlmToolCall)
import System.Agents.Tools.Isolated (ToolIsolation, isolatePortal, isolateToolCalls)
import System.Agents.Tools.Params.Types (ParamValue (..), Params)
import System.Agents.Tools.ScriptProcess (ProcessBackground (..))
import System.Agents.TypedKey (KeySlot (..), TypedKeySource (..), agentKeySlot, redactCutKey, redactKey, redactKeyBytes, redactKeyValue, redactingDeltas, typedKeyMissingMessage, typedKeyRefusedMessage)

-------------------------------------------------------------------------------
-- Traces
-------------------------------------------------------------------------------

data Trace
    = ToolRegistrationTrace !ToolRegistration.Trace
    | ToolPortalTrace !ToolPortal.Trace
    | OpenAITrace !OpenAI.Trace
    | -- | Lifecycle of a background tool call (see "System.Agents.Session.Async.Engine")
      AsyncToolCallTrace !AsyncTrace
    deriving (Show)

mapProgressiveDisclosureTrace :: ProgressiveDisclosure.Trace -> Trace
mapProgressiveDisclosureTrace (ProgressiveDisclosure.ToolRegistrationTrace t) = ToolRegistrationTrace t
mapProgressiveDisclosureTrace (ProgressiveDisclosure.ToolPortalTrace t) = ToolPortalTrace t

-------------------------------------------------------------------------------
-- Dependencies
-------------------------------------------------------------------------------

-- | An LLM completion function.
type Completion = LlmCompletion -> IO (LlmResponse, [LlmToolCall])

-- | What agents need from their host, shared by an agent and its sub-agents.
data AgentDeps = AgentDeps
    { adApiKeys :: LoadedApiKeys
    , adSessionSink :: SessionSink
    -- ^ Where every agent built with these dependencies stores its sessions.
    , adContinuationStore :: Maybe ContinuationStore
    , adToolCache :: Maybe ToolCache
    , adCompletion :: Maybe (OSAgentNode -> Completion)
    {- ^ Replaces the LLM call, e.g. with a mock in tests. 'Nothing' calls the
    agent's configured OpenAI-compatible endpoint.
    -}
    , adOnTextDelta :: Maybe (Text.Text -> IO ())
    {- ^ Streams the LLM's answers, passing each piece of text here as it
    arrives. Ignored when 'adCompletion' replaces the LLM call.
    -}
    , adToolIsolation :: Maybe ToolIsolation
    {- ^ Run bash and MCP tool calls outside this process, for every agent
    built with these dependencies ("System.Agents.Tools.Isolated").
    'Nothing' runs them in-process.
    -}
    , adLiveParams :: IO Params
    {- ^ The current session/message-scope parameter overlay (§7,
    @todos/tool-partial-application.md@), read fresh every time the tool
    list is built: what decides, for this agent's own @whenUnbound: "expose"@
    bindings, whether their argument is currently bound (hidden) or not
    (visible). 'pure mempty' outside @agents-server@, where there is no
    notion of a session distinct from the process: an 'Expose'd argument then
    behaves like a process-scope-only binding, decided once from
    'osNodeParams'. @agents-server@'s 'System.Agents.Host.Runner' overrides
    this per session, backed by that session's own live parameter store.
    -}
    , adSessionTools :: [ToolRegistration.ToolRegistration]
    {- ^ Tools added to this one agent on top of its node's own
    ('osNodeTools', which every agent built from the node shares): the tools
    an @agents-server@ session declares for itself (@POST \/v1\/sessions@
    @tools@, 'ToolRegistration.registerDeclaredTools'). Their calls are
    deferred like any declared tool's ('forcedDeferrals'). A tool here whose
    name the node's own tools already have is left out. Empty by default.
    -}
    , adBudgetOwner :: Maybe Text.Text
    {- ^ The owner of the session these agents run for (@agents-server@): its
    @--owner-budget@ bucket and class (@todos/buckette-integration.md@ §2.3).
    -}
    , adTypedKey :: Maybe TypedKeySource
    {- ^ Where an agent with an @apiKeyParam@ finds the key a person typed
    for its session (@agents-server@). 'Nothing', everywhere else, fails its
    calls to the model: such an agent never falls back on another key.
    -}
    , adHelperSession :: Bool
    {- ^ Whether another agent started the session these agents run for, so
    that its user messages are a model's writing. A 'SubAgent' is one anyway.
    -}
    , adParentSession :: Maybe SessionId
    {- ^ The session that started the one these agents run for, recorded with
    it. For a detached helper of @agents-exe run@, which is no 'SubAgent';
    the server records it itself.
    -}
    , adRemovedTools :: Set.Set Text.Text
    {- ^ The tools the session's creator took from it, by name
    ("System.Agents.Session.Narrow"): these agents, whatever gives them the
    tool, neither offer nor run it, and nor do the helpers they call.
    -}
    , adInstructions :: Maybe Text.Text
    -- ^ Text after the system prompt, from the session's creator.
    , adExpected :: IO Expected
    {- ^ The address the session expects its model at
    ("System.Agents.ExpectedAddress"), read before each call to the model:
    one that would go elsewhere is not made.
    -}
    }

-- | Dependencies that store nothing.
defaultAgentDeps :: LoadedApiKeys -> AgentDeps
defaultAgentDeps keys =
    AgentDeps
        { adApiKeys = keys
        , adSessionSink = SinkNone
        , adContinuationStore = Nothing
        , adToolCache = Nothing
        , adCompletion = Nothing
        , adOnTextDelta = Nothing
        , adToolIsolation = Nothing
        , adLiveParams = pure mempty
        , adSessionTools = []
        , adBudgetOwner = Nothing
        , adTypedKey = Nothing
        , adHelperSession = False
        , adParentSession = Nothing
        , adRemovedTools = Set.empty
        , adInstructions = Nothing
        , adExpected = pure noExpected
        }

-- | Dependencies that store sessions as files, as the CLI and TUI do.
fileAgentDeps :: SessionStore -> LoadedApiKeys -> AgentDeps
fileAgentDeps store keys = (defaultAgentDeps keys){adSessionSink = SinkFiles store}

-------------------------------------------------------------------------------
-- Building agents
-------------------------------------------------------------------------------

-- | Whether the agent runs a top-level conversation or is called by another agent.
data AgentRole
    = RootAgent
    | SubAgent
        { subParentConversation :: ConversationId
        -- ^ Conversation of the calling agent.
        , subCallStack :: [CallStackEntry]
        -- ^ Call stack including the entry for this sub-agent.
        }

{- | Build a runnable agent for a conversation.

The 'ConversationId' identifies the conversation for tool contexts and
file-based storage. A 'SinkBackend' keys sessions by their own 'SessionId',
and records the agent's slug and, for sub-agents, the parent session (the
parent's conversation ID read as a session ID).
-}
buildAgent ::
    Tracer IO Trace ->
    AgentDeps ->
    AgentRole ->
    ConversationId ->
    OSAgentNode ->
    IO (Agent (LlmTurnContent, Session))
buildAgent tracer deps role convId node = do
    let agentCfg = node.osNodeConfig
    let sPrompt = SystemPrompt $ Text.unlines (Base.systemPrompt agentCfg) <> maybe "" ("\n" <>) deps.adInstructions
        removed = deps.adRemovedTools
        isKept toolName = not (toolName `Set.member` removed)
        -- The one place the removed tools are left out of: everything below
        -- that lists, offers or looks up a tool goes through it.
        keptTools = if Set.null removed then id else filter (isKept . registrationName)
    nodeRegistrations <- keptTools <$> readTVarIO node.osNodeTools
    let nodeNames = Set.fromList (map registrationName nodeRegistrations)
        sessionTools = filter (\r -> not (registrationName r `Set.member` nodeNames)) (keptTools deps.adSessionTools)
        -- The node's tools, read fresh (a toolbox may still be loading),
        -- then this agent's own.
        readTools = (++ sessionTools) . keptTools <$> readTVarIO node.osNodeTools
        registrations = nodeRegistrations <> sessionTools
    let sTools = fmap toolRegistrationToSystemTool registrations
    resolvedParams <- readTVarIO node.osNodeParams
    exposeBindings <- readTVarIO node.osNodeExposeBindings
    completeF <- case deps.adCompletion of
        Just mkCompletion -> pure (mkCompletion node)
        Nothing -> case agentKeySlot agentCfg of
            Just slot -> typedKeyCompletion tracer deps.adTypedKey slot deps.adOnTextDelta agentCfg
            Nothing -> openAICompletion tracer (isExpecting <$> deps.adExpected) deps.adApiKeys node.osNodeTypedUrl deps.adOnTextDelta agentCfg
    budgetedF <- withAgentBudget deps.adBudgetOwner agentCfg resolvedParams convId completeF
    -- The agent's own limits (@runLimits@) are looked at first, so a run
    -- they stop asks buckette for nothing.
    let limits = RunLimits.LimitedAgent (budgetSessionKey convId) (Base.slug agentCfg) (Base.runLimits agentCfg)
    let toolBudgetNow = agentToolBudget deps.adBudgetOwner agentCfg resolvedParams convId
    -- The agent's budget, where there is one to spend from or may be later.
    spending <- (||) <$> (Maybe.isJust <$> toolBudgetNow) <*> BudgetSession.sessionBudgetsAllowed
    let spendable = if spending then Base.budget agentCfg else Nothing
    let atExpectedAddress call completion =
            addressRefusal agentCfg <$> deps.adExpected >>= \case
                Just refusal -> throwIO $ LlmCallFailed (failureCause ModelAddressCause) ("model_address_mismatch: " <> addressRefusalMessage refusal)
                Nothing -> call completion
        (callStack, parent) = case role of
            RootAgent -> ([CallStackEntry "root" convId 0], Nothing)
            SubAgent parentConv stack -> (stack, Just parentConv)
    let labels =
            SessionLabels
                { slAgent = Just (Base.slug agentCfg)
                , slParent = (conversationIdToSessionId <$> parent) <|> deps.adParentSession
                , slOwner = Nothing
                }
    let base =
            Agent
                { step = naiveTilNoToolCallStep
                , sysPrompt = pure sPrompt
                , sysTools = pure sTools
                , usrQuery = pure Nothing
                , toolCall =
                    executeLlmToolCall
                        (contramap ToolRegistrationTrace tracer)
                        readTools
                        (SessionCompat.parseToolCallFromLlmToolCall, SessionCompat.callResultToUserToolResponse)
                , -- The portal (a Lua script's @tools.call@) sees the tools
                  -- the model's own calls see: the node's and this agent's
                  -- session tools (@io_message_parent@ of a detached helper).
                  toolPortal =
                    withoutRemoved removed $
                    RunLimits.limitPortal limits $
                     ToolPortal.clientToolsPortal (forcedDeferrals registrations) $
                      isolatePortal deps.adToolIsolation readTools $
                          ToolPortal.makeToolPortal (contramap ToolPortalTrace tracer) readTools
                , complete = atExpectedAddress (RunLimits.limitComplete limits budgetedF)
                , contextConfig = defaultContextConfig
                , ctxWorld = Nothing
                , ctxEmit = Nothing
                , ctxCallStack = callStack
                , ctxParentConversation = parent
                , ctxExecutionMode = Synchronous
                , ctxAsyncYieldStrategy = YieldWhenAllDone
                , ctxMaxConcurrency = Nothing
                , ctxAsyncCallTimeout = Nothing
                , ctxToolCache = deps.adToolCache
                , ctxToolCallPolicy = defaultToolCallPolicy
                , ctxToolExecutor = Nothing
                , ctxContinuationStore = deps.adContinuationStore
                , ctxDeploymentRunner = Nothing
                , ctxSessionBackend = sinkBackend deps.adSessionSink
                , ctxAsyncEngine = Nothing
                , ctxAsyncTracer = contramap AsyncToolCallTrace tracer
                , ctxParams = resolvedParams
                , ctxInheritedBindings = []
                , ctxRemovedTools = removed
                , ctxHeldKeys = []
                , ctxMailbox = Nothing
                , ctxMailRouter = Nothing
                , ctxSpawnSession = Nothing
                , ctxRunSubagent = Nothing
                , ctxSessionSandbox = Nothing
                , ctxContinueAs = Nothing
                , ctxWatchSession = Nothing
                , ctxUnwatchSession = Nothing
                , ctxInterruptCompletions = False
                , ctxMailInToolResult = False
                , ctxAfterFailure = False
                , ctxClientCalls = Left noClientHere
                , -- A removed tool first: such a call counts for no limit.
                  ctxRefuseCall = Just $ \history call ->
                    let called = llmToolCallName call
                     in if isKept called then RunLimits.refuseCall limits history call else pure (Just (removedToolMessage called))
                , -- Asked for each call, as for each completion.
                  ctxToolBudget =
                    (\_ bc next ctx call -> toolBudgetNow >>= maybe (next ctx call) (\(env, ab) -> BudgetTools.toolBudgetMiddleware env ab (budgetSessionKey convId) bc next ctx call))
                        <$> spendable
                }
    let configured = applyAgentDurableConfigWith (declaredDispositions registrations) agentCfg base
    -- §6.1, §6.2: what the tools declare about their resources, for a budgeted agent only.
    -- Without a budget to spend from, 'ctxToolBudget' leaves the calls alone.
    withResources <- case spendable of
        Nothing -> pure configured
        Just _ -> do
            warn <- maybe (\_ _ -> pure ()) (BudgetTools.warnOnce . fst) <$> toolBudgetNow
            policy <- BudgetTools.declaredResourcesPolicy warn (Maybe.mapMaybe ToolRegistration.toolDeclaredResources registrations) configured.ctxToolCallPolicy
            pure configured{ctxToolCallPolicy = policy}
    disclosed <-
        agentEvaluateActiveTools
            (contramap mapProgressiveDisclosureTrace tracer)
            (fmap (`Map.union` resolvedParams) deps.adLiveParams)
            exposeBindings
            readTools
            (withForcedDeferrals (forcedDeferrals registrations) (if isHelper then withoutUserAddresses withResources else withResources))
    -- Isolation wraps the tool execution that progressive disclosure
    -- installs, so that nothing set before it can leave a covered call
    -- in-process.
    let isolated =
            disclosed
                { -- The tools to turn toolgroups on and off are made there, not registered.
                  sysTools = filter (isKept . systemToolName) <$> disclosed.sysTools
                , toolCall = isolateToolCalls deps.adToolIsolation readTools disclosed.toolCall
                , toolPortal = guardPortal disclosed.ctxToolCallPolicy disclosed.toolPortal
                }
    pure $ agentPersistSession deps.adSessionSink labels convId isolated
  where
    isHelper = case role of
        SubAgent{} -> True
        RootAgent -> deps.adHelperSession

    sinkBackend :: SessionSink -> Maybe SessionBackend
    sinkBackend (SinkBackend backend) = Just backend
    sinkBackend _ = Nothing

    registrationName :: ToolRegistration.ToolRegistration -> Text.Text
    registrationName r = getToolName r.declareTool.toolDescriptionName

    systemToolName :: SystemTool -> Text.Text
    systemToolName (SystemTool (V1 def)) = def.name
    systemToolName (SystemTool (V0 _)) = ""

-- | A script's calls to the removed tools are refused like the model's own.
withoutRemoved :: Set.Set Text.Text -> ToolPortal -> ToolPortal
withoutRemoved removed portal ctx call
    | call.callToolName `Set.member` removed =
        pure
            ToolResult
                { resultData = Aeson.object ["error" Aeson..= removedToolMessage call.callToolName, "toolName" Aeson..= call.callToolName]
                , resultDuration = 0
                , resultTraceId = "removed-tool-refused"
                }
    | otherwise = portal ctx call

{- | The key of a conversation's runs in the budget's table of open runs
("System.Agents.Budget.Run"): its session id, as text.
-}
budgetSessionKey :: ConversationId -> Text.Text
budgetSessionKey convId = let SessionId u = conversationIdToSessionId convId in UUID.toText u

{- | The agent's @complete@ under its @budget@
(@todos/buckette-integration.md@ §3, §4), when it has one and the process
has buckette configured. A process without buckette, or started with
@--no-budget@, gives every agent its @complete@ unchanged. The bucket is
resolved here (a @budget.bucket.param@ from the agent's parameters); one
that cannot be resolved fails every completion with the reason, rather than
running the agent unbudgeted.

With buckette, every agent also looks, at each completion, for a share its
caller gave its session (§7, "System.Agents.Budget.Delegation"): a helper
spends that share whatever its own @budget@ says, and one without a
@budget@ is held to it all the same (D7). An agent without a @budget@ that
takes over a session by a tail call spends from the run it continues.
-}
withAgentBudget ::
    Maybe Text.Text ->
    Base.Agent ->
    Params ->
    ConversationId ->
    (LlmCompletion -> IO (LlmResponse, [LlmToolCall])) ->
    IO (LlmCompletion -> IO (LlmResponse, [LlmToolCall]))
withAgentBudget owner agentCfg params convId completeF = do
    -- Once at least: a helper's call finds the budget its caller was built with.
    _ <- budgeted
    Container.noteAgent sid (Container.AgentNote owner slug model (Base.budget agentCfg) bucketParam Nothing)
    pure $ \completion -> budgeted >>= ($ completion)
  where
    slug = Base.slug agentCfg
    model = Base.modelName agentCfg
    -- D7 and tail calls: the run this session holds goes on under the budget
    -- it was taken with; once it ends, an agent without a budget spends nothing.
    continuedRun env completion = do
        held <- Budget.openRun env sid
        previous <- Budget.sessionBudget env sid
        case (held, previous) of
            (Just _, Just ab) -> Budget.budgetComplete env ab{Budget.abSlug = slug, Budget.abModel = model} sid completeF completion
            _ -> completeF completion
    -- Asked again for each completion: a session may get a budget of its own
    -- after its agent was built.
    budgeted =
        BudgetSession.getBudgetSettingFor sid >>= \case
            Budget.BudgetOn env -> do
                own <- case Base.budget agentCfg of
                    Nothing ->
                        BudgetSession.helperReport sid >>= \case
                            Nothing -> pure (continuedRun env)
                            -- A helper of a session with its own budget, whose share is over.
                            Just counted -> do
                                let ab = Budget.AgentBudget slug model (BudgetConfig ModeReport Nothing (Just counted) Nothing Nothing Nothing) (Maybe.fromMaybe "" env.beBucket) Nothing
                                Budget.registerSessionBudget env sid ab
                                pure (Budget.budgetComplete env ab sid completeF)
                    Just cfg -> case Budget.resolveAgentBudgetFor env owner slug model paramText cfg of
                        Right ab -> do
                            Budget.registerSessionBudget env sid ab
                            pure (Budget.budgetComplete env ab sid completeF)
                        Left err -> pure (\_ -> ioError (userError (Text.unpack err)))
                pure (Delegation.shareAwareComplete env sid slug model own completeF)
            _ -> pure completeF
    sid = budgetSessionKey convId
    bucketParam = case Base.budget agentCfg >>= (.budgetBucket) of
        Just (BucketByParam p) -> paramText p
        _ -> Nothing
    paramText p = case Map.lookup p params of
        Just pv | Aeson.String t <- pv.pvValue -> Just t
        _ -> Nothing

{- | The budget the agent's tool calls spend from (§6), when it has a
@budget@ and the process has buckette; 'Nothing' otherwise, and then no
tool budget code runs. A bucket that cannot be resolved leaves tool calls
unbudgeted: every completion of the agent fails with the reason anyway
('withAgentBudget').
-}
agentToolBudget :: Maybe Text.Text -> Base.Agent -> Params -> ConversationId -> IO (Maybe (Budget.BudgetEnv, Budget.AgentBudget))
agentToolBudget owner agentCfg params convId = case Base.budget agentCfg of
    Nothing -> pure Nothing
    Just cfg ->
        BudgetSession.getBudgetSettingFor (budgetSessionKey convId) >>= \case
            Budget.BudgetOn env ->
                pure $ either (const Nothing) (\ab -> Just (env, ab)) (Budget.resolveAgentBudgetFor env owner (Base.slug agentCfg) (Base.modelName agentCfg) paramText cfg)
            _ -> pure Nothing
  where
    paramText p = case Map.lookup p params of
        Just pv | Aeson.String t <- pv.pvValue -> Just t
        _ -> Nothing

{- | What the agent's tools declare for their own calls: a tool declaring
@process.background@ asks for @RunAsync@, with its @attachSeconds@.

Read from the tools registered when the agent is built, like the tool list
the agent advertises, so a call is classified the same way every time the
policy is asked about it.
-}
declaredDispositions :: [ToolRegistration.ToolRegistration] -> DeclaredDispositions
declaredDispositions regs =
    Map.fromList
        [ (toolName, RunAsync bg.backgroundAttachSeconds)
        | Just (toolName, bg) <- fmap ToolRegistration.toolDeclaredBackground regs
        ]

{- | The tools whose calls are always deferred: those declared by schema
only ('Base.DeclaredToolbox'), keyed by the name the LLM calls them by.
-}
forcedDeferrals :: [ToolRegistration.ToolRegistration] -> Set Text.Text
forcedDeferrals regs = Set.fromList (Maybe.mapMaybe ToolRegistration.toolIsDeclared regs)

{- | The completion function for the agent's configured endpoint and API key.
A key id that is not in the keys file fails the call, without a request.
Loading the agent refuses it already ('MissingApiKey'); this covers an owner
whose own keys file lacks it.

At an address a session typed (the 'Bool', 'osNodeTypedUrl') there is never a
stored key, whatever the agent names, and no redirect is followed: one could
lead out of the addresses the server's owner allows. Nor is one followed
while the first action says so, for a session that expects an address.
-}
openAICompletion :: Tracer IO Trace -> IO Bool -> LoadedApiKeys -> Bool -> Maybe (Text.Text -> IO ()) -> Base.Agent -> IO Completion
openAICompletion tracer _ _ True onTextDelta agentCfg
    | not (Text.null (Base.apiKeyId agentCfg)) =
        pure $ \_ -> ioError $ userError $ Text.unpack $ "agent '" <> Base.slug agentCfg <> "' names a stored key (apiKeyId), and the address of its model was typed for this session: a stored key is never sent there"
    | otherwise = do
        runtimeFor <- HttpClient.newRuntimeForTokens (Base.modelTimeoutSeconds agentCfg)
        refused <- newRefusedImages
        pure $ mkOpenAICompletion (completionConfig (contramap OpenAITrace tracer) (runtimeFor HttpClient.NoToken) refused onTextDelta agentCfg)
openAICompletion tracer expecting keys False onTextDelta agentCfg = case lookupApiKey keys (Base.apiKeyId agentCfg) of
    Left keyId -> pure $ \_ -> ioError $ userError $ Text.unpack $ missingApiKeyMessage (Base.slug agentCfg) keyId
    Right (Just apiKey) -> completionWith (HttpClient.BearerToken $ Text.decodeUtf8 $ OpenAI.revealApiKey apiKey)
    Right Nothing -> completionWith HttpClient.NoToken
  where
    completionWith token = do
        httpRuntime <- HttpClient.newRuntimeStaying expecting (Base.modelTimeoutSeconds agentCfg) token
        refused <- newRefusedImages
        pure $ mkOpenAICompletion (completionConfig (contramap OpenAITrace tracer) httpRuntime refused onTextDelta agentCfg)

completionConfig :: Tracer IO OpenAI.Trace -> HttpClient.Runtime -> RefusedImages -> Maybe (Text.Text -> IO ()) -> Base.Agent -> OpenAICompletionConfig
completionConfig tracer runtime refused onTextDelta agentCfg =
    OpenAICompletionConfig
        { cfgTracer = tracer
        , cfgRuntime = runtime
        , cfgBaseUrl = OpenAI.ApiBaseUrl $ Base.modelUrl agentCfg
        , cfgModelName = Base.modelName agentCfg
        , cfgModelFlavor = Maybe.fromMaybe OpenAI.OpenAIv1 $ OpenAI.parseFlavor $ Base.flavor agentCfg
        , cfgOnTextDelta = onTextDelta
        , cfgToolResultMaxBytes = Base.effectiveToolResultMaxBytes agentCfg
        , cfgMaxOutputTokens = Base.runLimits agentCfg >>= (.rlMaxOutputTokens)
        , cfgSendImages = Base.sendImages agentCfg /= Just False
        , cfgRefusedImages = refused
        }

{- | 'openAICompletion' for an agent with an @apiKeyParam@: the key is looked
up at each call, and the call fails, without a request, when there is none.

Nothing that comes back may carry the key: a server can echo it (providers
quote a wrong key in their error message), and an answer is stored, sent to
browsers and read back by the model. So it is blanked in the answer, its
streamed pieces, the traces and the error. A refusal (401, 403) is reported
without the server's words, which may quote a part of the key.
-}
typedKeyCompletion :: Tracer IO Trace -> Maybe TypedKeySource -> KeySlot -> Maybe (Text.Text -> IO ()) -> Base.Agent -> IO Completion
typedKeyCompletion tracer mSource slot onTextDelta agentCfg = do
    runtimeFor <- HttpClient.newRuntimeForTokens (Base.modelTimeoutSeconds agentCfg)
    refused <- newRefusedImages
    pure $ \completion ->
        maybe (pure Nothing) (.tksLookup) mSource >>= \case
            Nothing -> failWith $ typedKeyMissingMessage (Base.slug agentCfg) slot.ksParam
            Just key -> do
                deltas <- traverse (redactingDeltas key) onTextDelta
                let runtime = runtimeFor (HttpClient.BearerToken (Text.decodeUtf8 (OpenAI.revealApiKey key)))
                    config = completionConfig (contramap (OpenAITrace . withoutKey key) tracer) runtime refused (fst <$> deltas) agentCfg
                try (mkOpenAICompletion config completion) >>= \case
                    Right (rsp, calls) -> do
                        for_ deltas snd
                        pure (cleanResponse key rsp, [LlmToolCall (redactKeyValue key v) | LlmToolCall v <- calls])
                    Left (e :: SomeException)
                        | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
                        | Just (RefusedWithImages images files err) <- fromException e -> throwIO $ RefusedWithImages images files (redactCutKey key err)
                        | "HTTP error: 401" `Text.isInfixOf` shown -> do
                            for_ mSource $ \source -> source.tksRefused key
                            failAs (failureCause LlmHttpStatus) $ typedKeyRefusedMessage slot.ksParam 401
                        | "HTTP error: 403" `Text.isInfixOf` shown -> failAs (failureCause LlmHttpStatus) $ typedKeyRefusedMessage slot.ksParam 403
                        | otherwise -> failAs (causeOfException e) (redactCutKey key shown)
                      where
                        shown = Text.pack (displayException e)
  where
    failWith :: Text.Text -> IO a
    failWith = ioError . userError . Text.unpack

    -- Reads as 'failWith' does.
    failAs :: FailureCause -> Text.Text -> IO a
    failAs cause text = throwIO $ LlmCallFailed cause ("user error (" <> text <> ")")

    cleanResponse key rsp =
        rsp
            { responseText = redactKey key <$> rsp.responseText
            , responseThinking = redactKey key <$> rsp.responseThinking
            , rawResponse = redactKeyValue key rsp.rawResponse
            }

    withoutKey key = \case
        OpenAI.CallChatCompletion payload bytes estimated -> OpenAI.CallChatCompletion (redactKeyValue key payload) bytes estimated
        OpenAI.GotChatCompletion body bytes usage -> OpenAI.GotChatCompletion (redactKeyValue key body) bytes usage
        OpenAI.HttpClientTrace (HttpClient.RunRequest req rsp) ->
            OpenAI.HttpClientTrace $
                HttpClient.RunRequest
                    req{NetHttpClient.requestHeaders = [h | h <- NetHttpClient.requestHeaders req, fst h /= "Authorization"]}
                    (LByteString.fromStrict . redactKeyBytes key . LByteString.toStrict <$> rsp)
        t@OpenAI.OverloadedBackoff{} -> t
        OpenAI.ImagesRefused images files err -> OpenAI.ImagesRefused images files (redactCutKey key err)
