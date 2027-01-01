{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedRecordDot #-}

{- | Core session types shared across the agent system.

This module contains the fundamental session types that need to be
accessible from multiple parts of the codebase, including tool execution
contexts. Keeping these types in a separate module helps avoid circular
dependencies between System.Agents.Session.Base and System.Agents.Tools.Context.
-}
module System.Agents.Session.Types (
    -- * Identifiers
    SessionId (..),
    TurnId (..),
    newSessionId,
    newTurnId,

    -- * Core types
    Session (..),
    newSessionFromPrompt,

    -- * Session status
    SessionStatus (..),
    sessionStatusOf,
    sessionStatusText,
    parseSessionStatus,
    isBlockedOnDeferredCalls,
    hasBackgroundCalls,
    backgroundCalls,
    failRunningCalls,
    lostCallMark,
    rerunnableCalls,
    withoutReruns,
    rerunsLeft,
    spendRerun,
    DeferredCallView (..),
    ScriptRef (..),
    pendingDeferredCalls,
    Turn (..),
    UserTurnContent (..),
    LlmTurnContent (..),
    PartialUserTurnContent (..),

    -- * Partial turn helpers
    partialCompletedResponses,
    partialToolMessages,
    partialPendingCalls,
    partialPendingContinuations,
    cacheKeyForTrackedCall,

    -- * Durable workflow primitives
    ToolCallId (..),
    newToolCallId,
    providerToolCallId,
    llmToolCallName,
    isFinalToolCallState,
    ToolCallState (..),
    ToolCallDisposition (..),
    IsolationSpec (..),
    Reason (..),
    Decorator (..),
    HookTarget (..),
    GivenAddresses (..),
    AppliedPolicy (..),
    TrackedToolCall (..),
    ScriptCalls (..),
    ScriptCall (..),
    ScriptCallState (..),
    scriptCallCounts,
    pendingScriptCall,
    attachedScript,

    -- * Execution mode / continuation types
    ExecutionMode (..),
    ContinuationToken (..),
    newContinuationToken,
    CacheKey (..),
    AsyncYieldStrategy (..),

    -- * Session mailbox (Phase 1 of the session-mailbox spec)
    Cursor,
    MessageId (..),
    newMessageId,
    messageIdText,
    Priority (..),
    Sender (..),
    ControlMsg (..),
    MailScope (..),
    WakeOnKind (..),
    defaultWakeOn,
    senderWakeKind,
    MailLineage (..),
    senderWakeKindIn,
    CallMode (..),
    ContinueReason (..),
    continueReasonText,
    ContinueRequest (..),
    callModeText,
    parseCallMode,
    HelperReportMode (..),
    SessionRelation (..),
    sessionRelationText,
    parseSessionRelation,
    helperReportMaxChars,
    truncateHelperAnswer,
    runMailHops,
    notifyProgress,
    isNotifyProgress,
    notifyProgressText,
    MailBody (..),
    Envelope (..),
    Outgoing (..),
    SendError (..),
    Receipt (..),

    -- * Byte usage tracking
    StepByteUsage (..),
    calculateStepByteUsage,
    sessionTotalBytes,
    promptAndToolsBytes,
    systemPromptBytes,
    toolsBytes,
    userQueryBytes,
    userToolResponseBytes,

    -- * Content types
    SystemPrompt (..),
    LlmResponse (..),
    ImagesLeftOut (..),
    imagesLeftOut,
    imagesLeftOutText,
    withImagesLeftOut,
    LlmToolCall (..),
    UserQuery (..),
    UserToolResponse (..),

    -- * Tool definitions
    SystemTool (..),
    SystemToolDefinition (..),
    SystemToolDefinitionV1 (..),

    -- * Signal types (trajectory analysis)
    InteractionSignals (..),
    ExecutionSignals (..),
    EnvironmentSignals (..),
    TrajectorySignals (..),
    StepSignals (..),
    defaultInteractionSignals,
    defaultExecutionSignals,
    defaultEnvironmentSignals,
    defaultTrajectorySignals,

    -- * Session progress tracking
    SessionProgress (..),
    OnSessionProgress,
    ignoreSessionProgress,

    -- * Migration helpers
    migrateSessionV1ToV2,

    -- * Re-exports for convenience
    TokenUsage (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Aeson (FromJSON, ToJSON, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types ((.!=))
import qualified Data.Aeson.Types as Aeson.Types
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Time (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import GHC.Generics (Generic)

import System.Agents.Budget.Types (ResourceDecl, ToolOnRefused)
import System.Agents.LLMs.OpenAI (TokenUsage (..))
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), PresentedFile (..), isRasterImage, presentedImageForModel, presentedModelText)
import System.Agents.OS.Core.Types (EntityId (..))
import System.Agents.ToolSchema
-------------------------------------------------------------------------------
-- Identifiers
-------------------------------------------------------------------------------

newtype SessionId = SessionId UUID
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

newSessionId :: IO SessionId
newSessionId =
    SessionId <$> UUID.nextRandom

newtype TurnId = TurnId UUID
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

newTurnId :: IO TurnId
newTurnId =
    TurnId <$> UUID.nextRandom

{- | Where a session stands, as recorded next to it in storage.

'StatusRunning', 'StatusPaused' and 'StatusFailed' are set by whoever runs
the session; 'sessionStatusOf' derives the others from the turns.
-}
data SessionStatus
    = -- | The LLM gave a final answer; the session waits for a user message.
      StatusIdle
    | -- | The next step can run in-process.
      StatusReady
    | -- | A live run owns the session.
      StatusRunning
    | -- | Only deferred calls remain, which an external worker must complete.
      StatusWaitingExternal
    | -- | Stopped by a 'Control' 'Pause' envelope (@todos/session-mailbox.md@
      -- §4); runnable again on 'Resume', or on any mail if the agent's
      -- @resumeOnAnyMail@ option is set.
      StatusPaused
    | -- | The last run failed.
      StatusFailed
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

sessionStatusText :: SessionStatus -> Text
sessionStatusText = \case
    StatusIdle -> "idle"
    StatusReady -> "ready"
    StatusRunning -> "running"
    StatusWaitingExternal -> "waiting_external"
    StatusPaused -> "paused"
    StatusFailed -> "failed"

parseSessionStatus :: Text -> Maybe SessionStatus
parseSessionStatus txt = lookup txt [(sessionStatusText s, s) | s <- [minBound .. maxBound]]

instance ToJSON SessionStatus where
    toJSON = Aeson.String . sessionStatusText

instance FromJSON SessionStatus where
    parseJSON = Aeson.withText "SessionStatus" $ \txt ->
        maybe (fail $ "unknown session status: " <> Text.unpack txt) pure (parseSessionStatus txt)

-- | The status implied by the turns of a session.
sessionStatusOf :: Session -> SessionStatus
sessionStatusOf sess =
    case sess.turns of
        [] -> StatusReady
        (UserTurn _ _ : _) -> StatusReady
        (LlmTurn llm _ : _)
            | null llm.llmToolCalls && not (hasBackgroundCalls sess) -> StatusIdle
            | otherwise -> StatusReady
        (PartialUserTurn _ _ : _)
            | isBlockedOnDeferredCalls sess -> StatusWaitingExternal
            | otherwise -> StatusReady

-- | A deferred call waiting for an external result, as shown to operators.
data DeferredCallView = DeferredCallView
    { dcvToolCallId :: ToolCallId
    , dcvToken :: Maybe ContinuationToken
    , dcvToolName :: Text
    , dcvDisposition :: ToolCallDisposition
    , dcvCall :: LlmToolCall
    -- ^ The call as the LLM made it, with its arguments.
    , dcvScript :: Maybe ScriptRef
    -- ^ The script that made the call; 'Nothing' for a call of the LLM's own.
    }
    deriving (Show, Eq)

-- | Which call of which script a pending call is.
data ScriptRef = ScriptRef
    { srToolCallId :: ToolCallId
    -- ^ The LLM's call that runs the script: the same for all of its calls.
    , srTool :: Text
    -- ^ The tool that runs the script.
    , srIndex :: Int
    -- ^ The script's how-manieth call to the client, from 1.
    }
    deriving (Show, Eq)

instance ToJSON ScriptRef where
    toJSON r = Aeson.object ["tool_call_id" .= r.srToolCallId, "tool" .= r.srTool, "index" .= r.srIndex]

instance FromJSON ScriptRef where
    parseJSON = Aeson.withObject "ScriptRef" $ \o -> ScriptRef <$> o .: "tool_call_id" <*> o .: "tool" <*> o .: "index"

instance ToJSON DeferredCallView where
    toJSON v =
        Aeson.object $
            [ "tool_call_id" .= v.dcvToolCallId
            , "continuation_token" .= v.dcvToken
            , "tool" .= v.dcvToolName
            , "disposition" .= v.dcvDisposition
            , "call" .= v.dcvCall
            ]
                ++ ["script" .= r | Just r <- [v.dcvScript]]

instance FromJSON DeferredCallView where
    parseJSON = Aeson.withObject "DeferredCallView" $ \o ->
        DeferredCallView
            <$> o .: "tool_call_id"
            <*> o .:? "continuation_token"
            <*> o .: "tool"
            <*> o .: "disposition"
            <*> o .: "call"
            <*> o .:? "script"

{- | The calls of the head partial turn that wait for a result from outside:
the deferred calls of the LLM, and those its running scripts make.
-}
pendingDeferredCalls :: Session -> [DeferredCallView]
pendingDeferredCalls sess =
    mapMaybe view [tc | PartialUserTurn partial _ <- take 1 sess.turns, tc <- partial.pTrackedToolCalls]
  where
    view tc
        | tc.tcState == Deferred = Just $ DeferredCallView tc.tcId tc.tcContinuation (llmToolCallName tc.tcCall) tc.tcPolicy.apDisposition tc.tcCall Nothing
        | otherwise = (\sc -> DeferredCallView sc.scId (Just sc.scToken) (llmToolCallName sc.scCall) sc.scDisposition sc.scCall (Just (ScriptRef tc.tcId (llmToolCallName tc.tcCall) sc.scIndex))) <$> pendingScriptCall tc

{- | Whether the head partial turn waits for results from outside (deferred
calls, or calls made by its running scripts: 'pendingScriptCall') and for
nothing else: no ready call, and no running one the turn is still attached to.
-}
isBlockedOnDeferredCalls :: Session -> Bool
isBlockedOnDeferredCalls session =
    case session.turns of
        (PartialUserTurn partial _ : _) ->
            let calls = partial.pTrackedToolCalls
                running = filter ((== Running) . (.tcState)) calls
                asks = isJust . pendingScriptCall
             in all ((/= Ready) . (.tcState)) calls
                    && if any asks running
                        then all (\tc -> asks tc || isJust tc.tcDetachedReason) running
                        else null running && any ((== Deferred) . (.tcState)) calls
        _ -> False

{- | Whether calls started in earlier turns still run in the background.

Such calls live in partial turns below the head. Step functions use this to
keep the session going (instead of stopping) until their results arrive.
-}
hasBackgroundCalls :: Session -> Bool
hasBackgroundCalls sess =
    not (null (backgroundCalls sess))

-- | Running, undelivered calls in partial turns below the head turn.
backgroundCalls :: Session -> [TrackedToolCall]
backgroundCalls sess =
    [ tc
    | PartialUserTurn partial _ <- drop 1 sess.turns
    , tc <- partial.pTrackedToolCalls
    , tcState tc == Running
    , not (tcDeliveredLate tc)
    ]

{- | The 'Running' calls of a session that would be started again if their
process were gone: those whose applied policy still has a re-run left (see
'rerunsLeft'). Whether the process is gone is for the caller to know.
-}
rerunnableCalls :: Session -> [TrackedToolCall]
rerunnableCalls sess =
    [ tc
    | PartialUserTurn partial _ <- sess.turns
    , tc <- partial.pTrackedToolCalls
    , tc.tcState == Running
    , not tc.tcDeliveredLate
    , rerunsLeft tc.tcPolicy.apDisposition > 0
    , -- What a script asked of the client must not be asked again.
    isNothing tc.tcScriptCalls
    ]

{- | Take every re-run left out of the session's 'Running' calls, so that
none of them is started again after a restart: for a run whose calls were
cancelled on purpose.
-}
withoutReruns :: Session -> Session
withoutReruns sess = sess{turns = map turn sess.turns}
  where
    turn (PartialUserTurn partial p) = PartialUserTurn partial{pTrackedToolCalls = map call partial.pTrackedToolCalls} p
    turn t = t
    call tc
        | tc.tcState == Running && rerunsLeft tc.tcPolicy.apDisposition > 0 =
            tc{tcPolicy = tc.tcPolicy{apDisposition = spendAll tc.tcPolicy.apDisposition}}
        | otherwise = tc
    spendAll disp
        | rerunsLeft disp > 0 = spendAll (spendRerun disp)
        | otherwise = disp

{- | Mark every 'Running' call, in every partial turn, 'Failed' with the
response given for its id: for a process that can tell up front that such calls can
never be picked up again (e.g. a restart lost a parameter they needed).
Also returns the ids of the calls it changed; none means the session came
back unchanged.
-}
failRunningCalls :: (ToolCallId -> UserToolResponse) -> Session -> (Session, [ToolCallId])
failRunningCalls response sess = (sess{turns = map failTurn sess.turns}, failedIds)
  where
    failedIds = [tc.tcId | PartialUserTurn partial _ <- sess.turns, tc <- partial.pTrackedToolCalls, tc.tcState == Running]
    failTurn (PartialUserTurn partial p) = PartialUserTurn partial{pTrackedToolCalls = map failCall partial.pTrackedToolCalls} p
    failTurn t = t
    failCall tc
        | tc.tcState == Running = tc{tcState = Failed, tcResult = Just (response tc.tcId)}
        | otherwise = tc

{- | What a response saying that a call's result is lost ends with. It names
the call, so that the real result, should it arrive after all as
'ToolCallFinished' mail, is told from one the session already has (see
'System.Agents.Session.Step.deliveredByStepper').
-}
lostCallMark :: ToolCallId -> Text
lostCallMark (ToolCallId u) = "(lost call " <> UUID.toText u <> ")"

{- | A new asynchronous session whose only turn asks the LLM the given query.

Nothing is sent to the LLM yet: the first step of an agent does that.
-}
newSessionFromPrompt :: SessionId -> SystemPrompt -> [SystemTool] -> UserQuery -> IO Session
newSessionFromPrompt sid sPrompt sTools query = do
    tid <- newTurnId
    let initialTurn = UserTurn (UserTurnContent sPrompt sTools (Just query) [] []) Nothing
    pure $ Session [initialTurn] sid Nothing tid (Just 2) (Just Asynchronous) 0 Nothing

-------------------------------------------------------------------------------
-- Async/Continuation Types
-------------------------------------------------------------------------------

{- | Unique token identifying a yielded tool call.

Used to resume a paused tool execution. Tokens are UUID-based for
global uniqueness across machines.
-}
newtype ContinuationToken = ContinuationToken UUID
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ContinuationToken where
    toJSON (ContinuationToken uuid) = Aeson.toJSON $ UUID.toText uuid

instance FromJSON ContinuationToken where
    parseJSON val = do
        txt <- Aeson.parseJSON val
        case UUID.fromText txt of
            Just uuid -> pure $ ContinuationToken uuid
            Nothing -> fail "Invalid UUID for ContinuationToken"

-- | Generate a new unique continuation token.
newContinuationToken :: IO ContinuationToken
newContinuationToken = ContinuationToken <$> UUID.nextRandom

{- | Cache key derived from tool call.

The key uniquely identifies a tool call based on:
* Tool name (e.g., "bash", "sqlite_query")
* Arguments hash (normalized JSON representation)

This content-addressable approach ensures that identical tool calls
(with the same arguments) map to the same cache key.
-}
data CacheKey = CacheKey
    { ckToolName :: Text
    -- ^ The name of the tool (e.g., "bash_command")
    , ckArgumentsHash :: Text
    -- ^ Hash of normalized arguments
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON CacheKey where
    toJSON key =
        Aeson.object
            [ "toolName" .= key.ckToolName
            , "argumentsHash" .= key.ckArgumentsHash
            ]

instance FromJSON CacheKey where
    parseJSON = Aeson.withObject "CacheKey" $ \v ->
        CacheKey
            <$> v .: "toolName"
            <*> v .: "argumentsHash"

-------------------------------------------------------------------------------
-- Execution Mode
-------------------------------------------------------------------------------

{- | Execution mode for the agent.

Determines how tool calls are executed within a session:
* 'Synchronous' - All tool calls execute immediately (traditional behavior)
* 'Asynchronous' - Tool calls execute one at a time, allowing pausing/resuming
-}
data ExecutionMode
    = Synchronous
    | Asynchronous
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ExecutionMode where
    toJSON Synchronous = Aeson.String "synchronous"
    toJSON Asynchronous = Aeson.String "asynchronous"

instance FromJSON ExecutionMode where
    parseJSON = Aeson.withText "ExecutionMode" $ \txt ->
        case txt of
            "synchronous" -> pure Synchronous
            "asynchronous" -> pure Asynchronous
            -- Legacy constructor-name values, kept for backward compatibility.
            "Synchronous" -> pure Synchronous
            "Asynchronous" -> pure Asynchronous
            other ->
                fail $
                    "Invalid ExecutionMode: " ++ Text.unpack other ++ ". Expected 'synchronous' or 'asynchronous'."

-------------------------------------------------------------------------------
-- Durable Workflow Primitives
-------------------------------------------------------------------------------

{- | Stable identifier for a single tool call within a user turn.

Using UUIDs makes it safe to reference calls across processes and
databases. This is essential for matching external results injected
via 'wakeSession' or completed by isolated workers.
-}
newtype ToolCallId = ToolCallId UUID
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ToolCallId where
    toJSON (ToolCallId uuid) = Aeson.toJSON $ UUID.toText uuid

instance FromJSON ToolCallId where
    parseJSON val = do
        txt <- Aeson.parseJSON val
        case UUID.fromText txt of
            Just uuid -> pure $ ToolCallId uuid
            Nothing -> fail "Invalid UUID for ToolCallId"

-- | Generate a new unique tool-call identifier.
newToolCallId :: IO ToolCallId
newToolCallId = ToolCallId <$> UUID.nextRandom

{- | The tool-call id assigned by the LLM provider (the @id@ field of the
raw call), which is the only id the model knows about.
-}
providerToolCallId :: LlmToolCall -> Maybe Text
providerToolCallId (LlmToolCall (Aeson.Object obj)) =
    case KeyMap.lookup "id" obj of
        Just (Aeson.String tid) | not (Text.null tid) -> Just tid
        _ -> Nothing
providerToolCallId _ = Nothing

-- | The function name of an OpenAI-style LLM tool call, or @unknown@.
llmToolCallName :: LlmToolCall -> Text
llmToolCallName (LlmToolCall (Aeson.Object obj))
    | Just (Aeson.Object func) <- KeyMap.lookup "function" obj
    , Just (Aeson.String n) <- KeyMap.lookup "name" func =
        n
llmToolCallName _ = "unknown"

{- | Lifecycle state of a tracked tool call.

State transitions:
* 'Ready'    -> 'Running' | 'Deferred' | 'Completed'
* 'Running'  -> 'Completed' | 'Failed'
* 'Deferred' -> 'Ready' | 'Completed' (via external wake)
* 'Completed' is terminal
-}
data ToolCallState
    = Ready
    | Running
    | Deferred
    | Completed
    | Failed
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ToolCallState
instance FromJSON ToolCallState

-- | Whether a tracked call reached a terminal state ('Completed' or 'Failed').
isFinalToolCallState :: ToolCallState -> Bool
isFinalToolCallState Completed = True
isFinalToolCallState Failed = True
isFinalToolCallState _ = False

-- | Human-readable reason for deferring or isolating a call.
newtype Reason = Reason Text
    deriving (Show, Eq, Ord, Generic, FromJSON, ToJSON)

{- | Specification for running a tool call outside the current process.

* 'Docker' image name / tag
* 'LocalProcess' path to a worker executable
* 'FunctionRunner' serverless/FaaS target (future)
-}
data IsolationSpec
    = Docker Text
    | LocalProcess FilePath
    | FunctionRunner Text
    deriving (Show, Eq, Ord, Generic)

instance ToJSON IsolationSpec where
    toJSON spec =
        case spec of
            Docker image ->
                Aeson.object
                    [ "tag" .= ("docker" :: Text)
                    , "image" .= image
                    ]
            LocalProcess path ->
                Aeson.object
                    [ "tag" .= ("localProcess" :: Text)
                    , "path" .= path
                    ]
            FunctionRunner target ->
                Aeson.object
                    [ "tag" .= ("functionRunner" :: Text)
                    , "target" .= target
                    ]

instance FromJSON IsolationSpec where
    parseJSON = Aeson.withObject "IsolationSpec" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "docker" -> Docker <$> v .: "image"
            "localProcess" -> LocalProcess <$> v .: "path"
            "functionRunner" -> FunctionRunner <$> v .: "target"
            _ -> fail $ "Unknown IsolationSpec tag: " ++ Text.unpack tag

{- | Where a @before@\/@after@ hook decorator (Phase 5 of
@todos/session-mailbox.md@, §6) runs:

* 'HookCommand' - a subprocess; JSON on stdin, JSON on stdout.
* 'HookTool' - any tool registered on the agent, visible to the LLM or not,
  including a sub-agent (LLM-as-guard).
-}
data HookTarget
    = HookCommand FilePath
    | HookTool Text
    deriving (Show, Eq, Ord, Generic)

instance ToJSON HookTarget where
    toJSON target = case target of
        HookCommand path -> Aeson.object ["command" .= path]
        HookTool toolName -> Aeson.object ["tool" .= toolName]

instance FromJSON HookTarget where
    parseJSON = Aeson.withObject "HookTarget" $ \v ->
        (HookCommand <$> v .: "command") <|> (HookTool <$> v .: "tool")

{- | Which addresses a tool may open ('WithGivenAddresses'): those that
already stand in the session, not ones the model made up. See
"System.Agents.Session.GivenAddresses".
-}
data GivenAddresses = GivenAddresses
    { gaArgument :: Text
    {- ^ The argument that holds the address, or a list of them: a
    dot-separated path, as in an argument predicate.
    -}
    , gaFrom :: [Text]
    {- ^ The tools whose results give addresses, by their full names. The
    checked tool's own results never do.
    -}
    , gaUserMessages :: Bool
    {- ^ Whether user messages give addresses. Forced off for an agent that
    another agent called: the model of that one wrote them.
    -}
    }
    deriving (Show, Eq, Ord, Generic)

{- | Decorators that can be attached to a tool-call disposition.

These modify how a call is executed without changing the core
decision (sync / async / deferred / isolated).
-}
data Decorator
    = WithTimeout Int
    -- ^ Maximum execution time in seconds
    | WithRetries Int
    -- ^ Number of retries on failure
    | WithCache CacheKey
    -- ^ Use a specific cache key (overrides default)
    | WithLabel Text
    -- ^ Human-readable label for observability
    | WithTruncate Int
    -- ^ Cap the result to at most this many bytes, noting the cut to the model
    | WithBeforeHook HookTarget
    -- ^ Run before the call: continue (optionally rewriting arguments), deny,
    -- defer, or answer directly. See "System.Agents.Session.Durable".
    | WithAfterHook HookTarget
    -- ^ Run after the call completes: continue (optionally rewriting the
    -- result) or annotate it. See "System.Agents.Session.Durable".
    | WithRerunOnRestart Int
    {- ^ The call is safe to run twice: when its process goes away while it
    runs in the background, the next process starts it again from the
    beginning instead of reporting it orphaned, at most this many times. On
    a tracked call's applied policy the number is what is left of that
    budget. See 'rerunsLeft' and "System.Agents.Session.Step".
    -}
    | WithBudget [ResourceDecl] (Maybe ToolOnRefused)
    {- ^ @todos/buckette-integration.md@ §6.3: the resources a call of the
    matched tools reports, reserves, consumes or holds, and what a refusal
    does. All of a call's budget decorators are merged and act once
    ("System.Agents.Session.Durable.applyDecorators",
    "System.Agents.Budget.Tools"); for an agent without a @budget@, or on a
    process without buckette, it changes nothing.
    -}
    | WithGivenAddresses GivenAddresses
    {- ^ Refuse the call unless the session was given the address it opens.
    Decided before anything else happens to the call (a hook, a cache, a
    budget, a deferral), whatever the order of the decorators.
    -}
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Decorator where
    toJSON dec =
        case dec of
            WithTimeout seconds ->
                Aeson.object
                    [ "tag" .= ("timeout" :: Text)
                    , "seconds" .= seconds
                    ]
            WithRetries count ->
                Aeson.object
                    [ "tag" .= ("retries" :: Text)
                    , "count" .= count
                    ]
            WithCache key ->
                Aeson.object
                    [ "tag" .= ("cache" :: Text)
                    , "key" .= key
                    ]
            WithLabel label ->
                Aeson.object
                    [ "tag" .= ("label" :: Text)
                    , "label" .= label
                    ]
            WithTruncate maxBytes ->
                Aeson.object
                    [ "tag" .= ("truncate" :: Text)
                    , "maxBytes" .= maxBytes
                    ]
            WithBeforeHook target ->
                Aeson.object
                    [ "tag" .= ("before" :: Text)
                    , "hook" .= target
                    ]
            WithAfterHook target ->
                Aeson.object
                    [ "tag" .= ("after" :: Text)
                    , "hook" .= target
                    ]
            WithRerunOnRestart times ->
                Aeson.object
                    [ "tag" .= ("rerunOnRestart" :: Text)
                    , "times" .= times
                    ]
            WithBudget resources onRefused ->
                Aeson.object $
                    [ "tag" .= ("budget" :: Text)
                    , "resources" .= resources
                    ]
                        ++ ["onRefused" .= r | Just r <- [onRefused]]
            WithGivenAddresses rule ->
                Aeson.object $
                    [ "tag" .= ("givenAddresses" :: Text)
                    , "argument" .= rule.gaArgument
                    , "from" .= rule.gaFrom
                    ]
                        ++ ["userMessages" .= False | not rule.gaUserMessages]

instance FromJSON Decorator where
    parseJSON = Aeson.withObject "Decorator" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "timeout" -> WithTimeout <$> v .: "seconds"
            "retries" -> WithRetries <$> v .: "count"
            "cache" -> WithCache <$> v .: "key"
            "label" -> WithLabel <$> v .: "label"
            "truncate" -> WithTruncate <$> v .: "maxBytes"
            "before" -> WithBeforeHook <$> v .: "hook"
            "after" -> WithAfterHook <$> v .: "hook"
            "rerunOnRestart" -> WithRerunOnRestart <$> v .:? "times" .!= 1
            "budget" -> WithBudget <$> v .: "resources" <*> v .:? "onRefused"
            -- A misspelled key would loosen or break a safety rule unseen.
            "givenAddresses"
                | (k : _) <- filter (`notElem` ["tag", "argument", "from", "userMessages"]) (KeyMap.keys v) ->
                    fail $ "givenAddresses: unknown key " ++ show k
                | otherwise -> do
                    argument <- v .: "argument"
                    when (Text.null argument) $ fail "givenAddresses: argument is empty"
                    from <- v .:? "from" .!= []
                    fromUser <- v .:? "userMessages" .!= True
                    pure $ WithGivenAddresses (GivenAddresses argument from fromUser)
            _ -> fail $ "Unknown Decorator tag: " ++ Text.unpack tag

{- | Decision made for a single tool call.

* 'RunSync' - In asynchronous mode (Phase 2 of @todos/session-mailbox.md@),
  attached until done: the step blocks on it (only an 'Interrupt' detaches
  it). Still executes in the current process, now through the async engine
  rather than the step's own thread, so it CAN be detached by an interrupt.
* 'RunAsync' - Runs through the async engine. With 'Nothing', attached per
  the agent's 'AsyncYieldStrategy' (unchanged historical behaviour). With
  @'Just' n@, attached for @n@ seconds and then detached regardless of the
  yield strategy (@n <= 0@: detached at once).
* 'RunIsolated' - Execute outside the current process; attached until done.
* 'Defer' - Intentionally pause (e.g., pending approval)
* 'Decorate' - Attach modifiers to an underlying disposition
-}
data ToolCallDisposition
    = RunSync
    | RunAsync (Maybe Int)
    | RunIsolated IsolationSpec
    | Defer Reason
    | Decorate [Decorator] ToolCallDisposition
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ToolCallDisposition where
    toJSON disp =
        case disp of
            RunSync -> Aeson.object ["tag" .= ("runSync" :: Text)]
            RunAsync attachSeconds ->
                Aeson.object $
                    ["tag" .= ("runAsync" :: Text)]
                        ++ ["attachSeconds" .= s | Just s <- [attachSeconds]]
            RunIsolated spec ->
                Aeson.object
                    [ "tag" .= ("runIsolated" :: Text)
                    , "spec" .= spec
                    ]
            Defer (Reason reason) ->
                Aeson.object
                    [ "tag" .= ("defer" :: Text)
                    , "reason" .= reason
                    ]
            Decorate decorators inner ->
                Aeson.object
                    [ "tag" .= ("decorate" :: Text)
                    , "decorators" .= decorators
                    , "inner" .= inner
                    ]

instance FromJSON ToolCallDisposition where
    parseJSON = Aeson.withObject "ToolCallDisposition" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "runSync" -> pure RunSync
            "runAsync" -> RunAsync <$> v .:? "attachSeconds"
            "runIsolated" -> RunIsolated <$> v .: "spec"
            "defer" -> Defer . Reason <$> v .: "reason"
            "decorate" -> Decorate <$> v .: "decorators" <*> v .: "inner"
            _ -> fail $ "Unknown ToolCallDisposition tag: " ++ Text.unpack tag

{- | How many times a call under this disposition may still be started again
after a restart: the 'WithRerunOnRestart' budget, the outermost one when
several apply. Zero without that decorator, which is every call that did not
opt in.
-}
rerunsLeft :: ToolCallDisposition -> Int
rerunsLeft disp = case disp of
    Decorate decorators inner -> case [n | WithRerunOnRestart n <- decorators] of
        (n : _) -> max 0 n
        [] -> rerunsLeft inner
    _ -> 0

-- | Take one re-run out of the budget 'rerunsLeft' reads.
spendRerun :: ToolCallDisposition -> ToolCallDisposition
spendRerun disp = case disp of
    Decorate decorators inner
        | any isRerun decorators -> Decorate (spendFirst decorators) inner
        | otherwise -> Decorate decorators (spendRerun inner)
    _ -> disp
  where
    isRerun (WithRerunOnRestart _) = True
    isRerun _ = False
    spendFirst (WithRerunOnRestart n : rest) = WithRerunOnRestart (max 0 (n - 1)) : rest
    spendFirst (d : rest) = d : spendFirst rest
    spendFirst [] = []

{- | Strategy that controls when an asynchronous step yields a partial user turn.

* 'YieldOnAnyProgress' - return as soon as at least one async call reaches a
  final state.
* 'YieldWhenAllDone' - block until every synchronous and asynchronous call in
  the batch has finished (default, preserves the traditional synchronous
  mental model).
* 'YieldOnTimeout Int' - return after the given number of milliseconds even if
  no call has finished.
-}
data AsyncYieldStrategy
    = YieldOnAnyProgress
    | YieldWhenAllDone
    | YieldOnTimeout Int
    deriving (Show, Eq, Ord, Generic)

instance ToJSON AsyncYieldStrategy where
    toJSON YieldOnAnyProgress = Aeson.String "yieldOnAnyProgress"
    toJSON YieldWhenAllDone = Aeson.String "yieldWhenAllDone"
    toJSON (YieldOnTimeout ms) =
        Aeson.object ["tag" .= ("yieldOnTimeout" :: Text), "milliseconds" .= ms]

instance FromJSON AsyncYieldStrategy where
    parseJSON v = Aeson.withText "AsyncYieldStrategy" parseText v <|> Aeson.withObject "AsyncYieldStrategy" parseObj v
      where
        parseText "yieldOnAnyProgress" = pure YieldOnAnyProgress
        parseText "yieldWhenAllDone" = pure YieldWhenAllDone
        parseText other = fail $ "Invalid AsyncYieldStrategy: " ++ Text.unpack other
        parseObj obj = do
            tag <- obj .: "tag"
            if tag == ("yieldOnTimeout" :: Text)
                then YieldOnTimeout <$> obj .: "milliseconds"
                else fail $ "Unknown AsyncYieldStrategy tag: " ++ Text.unpack tag




{- | Record of the policy decision applied to a tracked call.

Stored so that resumes and audits can see why a call was executed
the way it was.
-}
data AppliedPolicy = AppliedPolicy
    { apDisposition :: ToolCallDisposition
    -- ^ The final disposition applied
    , apReason :: Maybe Text
    -- ^ Optional human-readable reason
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON AppliedPolicy where
    toJSON policy =
        Aeson.object $
            [ "disposition" .= policy.apDisposition
            ]
                ++ ["reason" .= r | Just r <- [policy.apReason]]

instance FromJSON AppliedPolicy where
    parseJSON = Aeson.withObject "AppliedPolicy" $ \v ->
        AppliedPolicy
            <$> v .: "disposition"
            <*> v .:? "reason"

{- | A tool call tracked through its execution lifecycle.

Wraps an 'LlmToolCall' with durable-execution metadata:
* Stable ID for matching external results
* Current lifecycle state
* Optional result, continuation token, and applied policy
-}
data TrackedToolCall = TrackedToolCall
    { tcId :: ToolCallId
    -- ^ Stable identifier for this call
    , tcCall :: LlmToolCall
    -- ^ The original LLM-issued tool call
    , tcState :: ToolCallState
    -- ^ Current lifecycle state
    , tcResult :: Maybe UserToolResponse
    -- ^ Result once the call completes
    , tcContinuation :: Maybe ContinuationToken
    -- ^ Continuation token when deferred or async
    , tcPolicy :: AppliedPolicy
    -- ^ Record of why it ran this way
    , tcEntityId :: Maybe EntityId
    -- ^ Optional ECS entity id when the call is promoted to the OS world
    , tcDeliveredLate :: Bool
    {- ^ The LLM was shown a @running@ placeholder for this call and its
    result was delivered later in a subsequent user turn. The turn holding
    this call keeps rendering the placeholder so history matches what the
    model saw.
    -}
    , tcAttachDeadline :: Maybe UTCTime
    {- ^ Phase 2 (@todos/session-mailbox.md@ §3): for a call started with
    @'RunAsync' ('Just' n)@, the absolute wall-clock time at which the step
    stops waiting on it and detaches it (with 'tcDetachedReason' set). Fixed
    at start time so it survives across the several steps a 'PartialUserTurn'
    may be resumed over. 'Nothing' for calls attached forever ('RunSync',
    'RunIsolated') or attached per the yield strategy (@'RunAsync' 'Nothing'@).
    -}
    , tcDetachedReason :: Maybe Text
    {- ^ Phase 2: set when the step stops waiting on this call before it
    finished — either its 'tcAttachDeadline' elapsed, or an 'Interrupt'
    envelope arrived while it was attached. Rendered on the @running@
    placeholder so the LLM knows why (see 'partialToolMessages').
    -}
    , tcChildSessionId :: Maybe SessionId
    {- ^ Phase 4 (@todos/session-mailbox.md@ §5): for a @prompt_agent_\<slug\>@
    call, the id of the sub-agent session it started, once known. Copied
    from the call's OS entity by 'System.Agents.Session.Step.pollRunningCall'
    (see 'ctxRecordChildSession' on 'System.Agents.Tools.Context.ToolExecutionContext').
    'Nothing' for every other kind of call, and for a sub-agent call whose
    child session isn't known yet. Rendered on a detached @running@
    placeholder (see 'partialToolMessages') so the parent can
    @send-message@ a helper that is still working.
    -}
    , tcScriptCalls :: Maybe ScriptCalls
    {- ^ For a running script: the calls it made to tools that the client
    runs ("System.Agents.Session.ClientCalls"). 'Nothing' for a script that
    made none, for every other tool, and once the call is over.
    -}
    }
    deriving (Show, Eq, Ord, Generic)

{- | The calls a script made to tools that the client runs, one after the
other. Bounded: a call past the newest few is only counted, since the whole
turn is stored and sent as an event at each call.
-}
data ScriptCalls = ScriptCalls
    { scsEarlier :: Map.Map Text Int
    -- ^ The answered calls that are not in 'scsCalls' any more, by tool.
    , scsCalls :: [ScriptCall]
    -- ^ The newest calls, oldest first. Only the last one can be open.
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ScriptCalls where
    toJSON s = Aeson.object $ ["calls" .= s.scsCalls] ++ ["earlier" .= s.scsEarlier | not (Map.null s.scsEarlier)]

instance FromJSON ScriptCalls where
    parseJSON = Aeson.withObject "ScriptCalls" $ \o -> ScriptCalls <$> o .:? "earlier" .!= Map.empty <*> o .: "calls"

-- | How many calls a script made, by tool.
scriptCallCounts :: ScriptCalls -> Map.Map Text Int
scriptCallCounts s = Map.unionWith (+) s.scsEarlier (Map.fromListWith (+) [(llmToolCallName sc.scCall, 1) | sc <- s.scsCalls])

-- | One call of a script to a tool that the client runs.
data ScriptCall = ScriptCall
    { scId :: ToolCallId
    -- ^ Made once, when the script asks: the client's idempotency key.
    , scToken :: ContinuationToken
    , scCall :: LlmToolCall
    -- ^ In the shape of a call of the LLM. Its arguments are shortened once it is answered.
    , scDisposition :: ToolCallDisposition
    , scIndex :: Int
    -- ^ From 1.
    , scState :: ScriptCallState
    , scExpiresAt :: UTCTime
    -- ^ When the script stops waiting for the answer.
    , scResult :: Maybe UserToolResponse
    -- ^ The answer, until the script has it.
    }
    deriving (Show, Eq, Ord, Generic)

data ScriptCallState
    = -- | The script waits, and the call is not in the stored session yet: no client can know it.
      ScriptAsked
    | -- | Stored with the session, for the client to answer.
      ScriptPending
    | ScriptAnswered
    | -- | Given up on. The client may have done it all the same.
      ScriptUnanswered
    | -- | Given up on before any client could see it.
      ScriptNotSent
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ScriptCallState where
    toJSON = Aeson.String . \case
        ScriptAsked -> "asked"
        ScriptPending -> "pending"
        ScriptAnswered -> "answered"
        ScriptUnanswered -> "unanswered"
        ScriptNotSent -> "not_sent"

instance FromJSON ScriptCallState where
    parseJSON = Aeson.withText "ScriptCallState" $ \case
        "asked" -> pure ScriptAsked
        "pending" -> pure ScriptPending
        "answered" -> pure ScriptAnswered
        "unanswered" -> pure ScriptUnanswered
        "not_sent" -> pure ScriptNotSent
        other -> fail ("unknown script call state: " <> Text.unpack other)

instance ToJSON ScriptCall where
    toJSON sc =
        Aeson.object $
            [ "id" .= sc.scId
            , "token" .= sc.scToken
            , "call" .= sc.scCall
            , "disposition" .= sc.scDisposition
            , "index" .= sc.scIndex
            , "state" .= sc.scState
            , "expiresAt" .= sc.scExpiresAt
            ]
                ++ ["result" .= r | Just r <- [sc.scResult]]

instance FromJSON ScriptCall where
    parseJSON = Aeson.withObject "ScriptCall" $ \o ->
        ScriptCall
            <$> o .: "id"
            <*> o .: "token"
            <*> o .: "call"
            <*> o .: "disposition"
            <*> o .: "index"
            <*> o .: "state"
            <*> o .: "expiresAt"
            <*> o .:? "result"

-- | The call of a running script that waits for the client, as stored.
pendingScriptCall :: TrackedToolCall -> Maybe ScriptCall
pendingScriptCall tc
    | tc.tcState == Running = tc.tcScriptCalls >>= \s -> listToMaybe [sc | sc <- s.scsCalls, sc.scState == ScriptPending]
    | otherwise = Nothing

{- | Whether the turn waits for this running call, whatever it is doing now:
a script that asked the client for something and was not put in the
background. The LLM is not shown a placeholder for it.
-}
attachedScript :: TrackedToolCall -> Bool
attachedScript tc = tc.tcState == Running && isJust tc.tcScriptCalls && isNothing tc.tcDetachedReason

instance ToJSON TrackedToolCall where
    toJSON tc =
        Aeson.object $
            [ "id" .= tc.tcId
            , "call" .= tc.tcCall
            , "state" .= tc.tcState
            , "policy" .= tc.tcPolicy
            ]
                ++ ["result" .= r | Just r <- [tc.tcResult]]
                ++ ["continuation" .= c | Just c <- [tc.tcContinuation]]
                ++ ["entityId" .= e | Just e <- [tc.tcEntityId]]
                ++ ["deliveredLate" .= True | tc.tcDeliveredLate]
                ++ ["attachDeadline" .= d | Just d <- [tc.tcAttachDeadline]]
                ++ ["detachedReason" .= r | Just r <- [tc.tcDetachedReason]]
                ++ ["childSessionId" .= s | Just s <- [tc.tcChildSessionId]]
                ++ ["scriptCalls" .= s | Just s <- [tc.tcScriptCalls]]

instance FromJSON TrackedToolCall where
    parseJSON = Aeson.withObject "TrackedToolCall" $ \v ->
        TrackedToolCall
            <$> v .: "id"
            <*> v .: "call"
            <*> v .: "state"
            <*> v .:? "result"
            <*> v .:? "continuation"
            <*> v .: "policy"
            <*> v .:? "entityId"
            <*> v .:? "deliveredLate" .!= False
            <*> v .:? "attachDeadline"
            <*> v .:? "detachedReason"
            <*> v .:? "childSessionId"
            <*> v .:? "scriptCalls"

-------------------------------------------------------------------------------
-- Session Mailbox (Phase 1 of the session-mailbox spec, see
-- todos/session-mailbox.md)
-------------------------------------------------------------------------------

{- | A position in a mailbox's total order: everything with 'envSeq' at or
below a session's 'mailCursor' has been folded into that session.
-}
type Cursor = Int

-- | Idempotency key for an 'Envelope'. The sender may supply one; if not,
-- one is generated when the envelope is accepted.
newtype MessageId = MessageId UUID
    deriving (Show, Eq, Ord, Generic)

instance ToJSON MessageId where
    toJSON (MessageId uuid) = Aeson.toJSON $ UUID.toText uuid

instance FromJSON MessageId where
    parseJSON val = do
        txt <- Aeson.parseJSON val
        case UUID.fromText txt of
            Just uuid -> pure $ MessageId uuid
            Nothing -> fail $ "Invalid MessageId UUID: " ++ Text.unpack txt

newMessageId :: IO MessageId
newMessageId = MessageId <$> UUID.nextRandom

-- | Render a 'MessageId' as text, for logs and mail rendered to the LLM.
messageIdText :: MessageId -> Text
messageIdText (MessageId uuid) = UUID.toText uuid

-- | Whether an envelope may pre-empt a wait (see receive points R3/R4,
-- Phase 2). Phase 1 only defines the type; nothing acts on 'Interrupt' yet.
data Priority = Normal | Interrupt
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Priority where
    toJSON Normal = Aeson.String "normal"
    toJSON Interrupt = Aeson.String "interrupt"

instance FromJSON Priority where
    parseJSON = Aeson.withText "Priority" $ \case
        "normal" -> pure Normal
        "interrupt" -> pure Interrupt
        other -> fail $ "Unknown Priority: " ++ Text.unpack other

-- | Who an envelope came from.
data Sender
    = FromUser (Maybe Text)
    -- ^ The owner, when known.
    | FromSession SessionId (Maybe Text)
    -- ^ Another session, and its agent slug when known.
    | FromToolCall ToolCallId
    | FromSystem Text
    -- ^ Timers, watchers, the runner.
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Sender where
    toJSON sender = case sender of
        FromUser owner -> Aeson.object $ ["tag" .= ("user" :: Text)] ++ ["owner" .= o | Just o <- [owner]]
        FromSession sid agent ->
            Aeson.object $
                ["tag" .= ("session" :: Text), "sessionId" .= sid] ++ ["agent" .= a | Just a <- [agent]]
        FromToolCall tcid -> Aeson.object ["tag" .= ("toolCall" :: Text), "toolCallId" .= tcid]
        FromSystem source -> Aeson.object ["tag" .= ("system" :: Text), "source" .= source]

instance FromJSON Sender where
    parseJSON = Aeson.withObject "Sender" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "user" -> FromUser <$> v .:? "owner"
            "session" -> FromSession <$> v .: "sessionId" <*> v .:? "agent"
            "toolCall" -> FromToolCall <$> v .: "toolCallId"
            "system" -> FromSystem <$> v .: "source"
            _ -> fail $ "Unknown Sender tag: " ++ Text.unpack tag

-- | A control instruction delivered as mail. Phase 1 only defines the type
-- and makes it consumable (advances the cursor, renders nothing); the
-- runtime does not yet act on any of these (Phase 2/3/6).
data ControlMsg
    = Pause
    | Resume
    | CancelCalls [ToolCallId]
    | CancelAllAttached
    -- ^ Cancel every tool call currently attached to the session, without
    -- the sender needing to know their ids (the "hard cancel" interrupt,
    -- as opposed to an 'Interrupt'-priority 'UserMessage' which only
    -- detaches).
    | StopRun
    | ContinueAs ContinueRequest
    {- ^ Replace the session's frame (@todos/helper-call-modes.md@ §5.2): a
    tail call, a compaction, or a client's request. The driver of the loop
    performs the swap where it handles 'Pause' and 'StopRun'.
    -}
    deriving (Show, Eq, Ord, Generic)

{- | Why a session's frame is replaced (@todos/helper-call-modes.md@ §5.2):
a helper called with @"mode": "tail"@, a compaction (by the model, the
runner's threshold or the user), or a client's @continue@ request.
-}
data ContinueReason
    = ContinueTailCall
    | ContinueCompaction
    | ContinueApi
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

continueReasonText :: ContinueReason -> Text
continueReasonText reason = case reason of
    ContinueTailCall -> "tail-call"
    ContinueCompaction -> "compaction"
    ContinueApi -> "api"

instance ToJSON ContinueReason where
    toJSON = Aeson.String . continueReasonText

instance FromJSON ContinueReason where
    parseJSON = Aeson.withText "ContinueReason" $ \t ->
        maybe (fail $ "Unknown continue reason: " ++ Text.unpack t) pure $
            lookup t [(continueReasonText r, r) | r <- [minBound .. maxBound]]

{- | The serialisable part of a request to continue a session in a new frame
(@todos/helper-call-modes.md@ §5.2). What cannot be serialised (the call's
narrowing: a node, possibly secret values) stays in memory on the live
session, under 'crId'; 'crLive' says there was such a part, so that a
request read back after a restart is refused instead of running wider.
-}
data ContinueRequest = ContinueRequest
    { crId :: Text
    -- ^ Unique per request; the archive's session id derives from it.
    , crTarget :: Maybe Text
    -- ^ The agent the session continues with; 'Nothing' is the same agent.
    , crPrompt :: Maybe Text
    {- ^ The new frame's first message. 'Nothing' for a compaction whose
    summary the driver has yet to obtain.
    -}
    , crReason :: ContinueReason
    , crLive :: Bool
    -- ^ Whether a part of the request is held in memory only.
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ContinueRequest where
    toJSON req =
        Aeson.object $
            ["id" .= req.crId, "reason" .= req.crReason]
                ++ ["target" .= t | Just t <- [req.crTarget]]
                ++ ["prompt" .= p | Just p <- [req.crPrompt]]
                ++ ["live" .= True | req.crLive]

instance FromJSON ContinueRequest where
    parseJSON = Aeson.withObject "ContinueRequest" $ \v ->
        ContinueRequest
            <$> v .: "id"
            <*> v .:? "target"
            <*> v .:? "prompt"
            <*> v .: "reason"
            <*> v .:? "live" .!= False

instance ToJSON ControlMsg where
    toJSON msg = case msg of
        Pause -> Aeson.object ["tag" .= ("pause" :: Text)]
        Resume -> Aeson.object ["tag" .= ("resume" :: Text)]
        CancelCalls ids -> Aeson.object ["tag" .= ("cancelCalls" :: Text), "toolCallIds" .= ids]
        CancelAllAttached -> Aeson.object ["tag" .= ("cancelAllAttached" :: Text)]
        StopRun -> Aeson.object ["tag" .= ("stopRun" :: Text)]
        ContinueAs req -> Aeson.object ["tag" .= ("continueAs" :: Text), "request" .= req]

instance FromJSON ControlMsg where
    parseJSON = Aeson.withObject "ControlMsg" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "pause" -> pure Pause
            "resume" -> pure Resume
            "cancelCalls" -> CancelCalls <$> v .: "toolCallIds"
            "cancelAllAttached" -> pure CancelAllAttached
            "stopRun" -> pure StopRun
            "continueAs" -> ContinueAs <$> v .: "request"
            _ -> fail $ "Unknown ControlMsg tag: " ++ Text.unpack tag

{- | How far a sending agent's mail (or its 'Interrupt' priority) may reach,
relative to its own place in session lineage (@todos/session-mailbox.md@
§5 "Permissions": @mailScope@, default 'MailScopeSubtree'; @interruptScope@,
default 'MailScopeChildren').
-}
data MailScope
    = MailScopeOwn
    -- ^ Only the sender's own session.
    | MailScopeChildren
    -- ^ The sender itself, or a direct child.
    | MailScopeSubtree
    -- ^ The sender itself, or any descendant (children, grandchildren, ...).
    | MailScopeAll
    -- ^ Any session.
    deriving (Show, Eq, Ord, Generic)

instance ToJSON MailScope where
    toJSON scope = Aeson.String $ case scope of
        MailScopeOwn -> "own"
        MailScopeChildren -> "children"
        MailScopeSubtree -> "subtree"
        MailScopeAll -> "all"

instance FromJSON MailScope where
    parseJSON = Aeson.withText "MailScope" $ \t -> case t of
        "own" -> pure MailScopeOwn
        "children" -> pure MailScopeChildren
        "subtree" -> pure MailScopeSubtree
        "all" -> pure MailScopeAll
        _ -> fail $ "Unknown MailScope: " ++ Text.unpack t

{- | §5 "Scheduling rule": which senders' mail alone may make an idle
session runnable again. Mail from a sender not in an agent's @wakeOn@ list
is still queued (delivered whenever something else does start a run) —
this only gates whether the mail *by itself* is enough.
-}
data WakeOnKind
    = WakeOnUser
    | WakeOnTool
    | WakeOnParent
    | WakeOnChild
    | WakeOnPeer
    deriving (Show, Eq, Ord, Generic)

instance ToJSON WakeOnKind where
    toJSON kind = Aeson.String $ case kind of
        WakeOnUser -> "user"
        WakeOnTool -> "tool"
        WakeOnParent -> "parent"
        WakeOnChild -> "child"
        WakeOnPeer -> "peer"

instance FromJSON WakeOnKind where
    parseJSON = Aeson.withText "WakeOnKind" $ \t -> case t of
        "user" -> pure WakeOnUser
        "tool" -> pure WakeOnTool
        "parent" -> pure WakeOnParent
        "child" -> pure WakeOnChild
        "peer" -> pure WakeOnPeer
        _ -> fail $ "Unknown WakeOnKind: " ++ Text.unpack t

-- | The default @wakeOn@ list (§5): every category but 'WakeOnPeer'.
defaultWakeOn :: [WakeOnKind]
defaultWakeOn = [WakeOnUser, WakeOnTool, WakeOnParent, WakeOnChild]

{- | Classification of an envelope's sender into a 'WakeOnKind' (§5) when
nothing is known about the recipient's lineage: 'FromSession' is a
'WakeOnPeer'. Use 'senderWakeKindIn' wherever the lineage is at hand.
-}
senderWakeKind :: Sender -> WakeOnKind
senderWakeKind sender = case sender of
    FromUser _ -> WakeOnUser
    FromToolCall _ -> WakeOnTool
    FromSystem _ -> WakeOnTool
    FromSession{} -> WakeOnPeer

{- | What 'senderWakeKindIn' needs to tell a parent from a child from a peer
(@todos/helper-call-modes.md@ §4.4): the recipient, its parent, and the
parent of the sending session (when the sender is a session and it is known).
-}
data MailLineage = MailLineage
    { mlRecipient :: SessionId
    , mlRecipientParent :: Maybe SessionId
    , mlSenderParent :: Maybe SessionId
    }
    deriving (Show, Eq)

{- | Lineage-aware 'senderWakeKind': mail @FromSession s@ is 'WakeOnParent'
when @s@ is the recipient's parent, 'WakeOnChild' when the recipient is
@s@'s parent, 'WakeOnPeer' otherwise. With it the default @wakeOn@ (which
has @parent@ and @child@ but not @peer@) wakes a parent on its helper's mail
and a helper on its parent's, with no configuration.
-}
senderWakeKindIn :: MailLineage -> Sender -> WakeOnKind
senderWakeKindIn lineage sender = case sender of
    FromSession s _
        | lineage.mlRecipientParent == Just s -> WakeOnParent
        | lineage.mlSenderParent == Just lineage.mlRecipient -> WakeOnChild
        | otherwise -> WakeOnPeer
    other -> senderWakeKind other

{- | What a call to a helper agent means (@todos/helper-call-modes.md@ §2):
'CallReturn' runs the helper to its final answer, which is the tool result;
'CallDetached' starts it as a session of its own and returns at once;
'CallTail' continues the caller's session with the helper (Delivery 2: it
is parsed, and refused when called).
-}
data CallMode
    = CallReturn
    | CallDetached
    | CallTail
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

callModeText :: CallMode -> Text
callModeText mode = case mode of
    CallReturn -> "return"
    CallDetached -> "detached"
    CallTail -> "tail"

parseCallMode :: Text -> Maybe CallMode
parseCallMode txt = lookup txt [(callModeText m, m) | m <- [minBound .. maxBound]]

instance ToJSON CallMode where
    toJSON = Aeson.String . callModeText

instance FromJSON CallMode where
    parseJSON = Aeson.withText "CallMode" $ \t ->
        maybe (fail $ "Unknown call mode: " ++ Text.unpack t ++ ". Expected one of: return, detached, tail.") pure (parseCallMode t)

{- | Whether a detached helper's run ends are mailed to its parent (§4.5):
@"final"@ (the default) or @"none"@.
-}
data HelperReportMode
    = ReportFinal
    | ReportNone
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON HelperReportMode where
    toJSON mode = Aeson.String $ case mode of
        ReportFinal -> "final"
        ReportNone -> "none"

instance FromJSON HelperReportMode where
    parseJSON = Aeson.withText "HelperReportMode" $ \t -> case t of
        "final" -> pure ReportFinal
        "none" -> pure ReportNone
        _ -> fail $ "Unknown report mode: " ++ Text.unpack t ++ ". Expected \"final\" or \"none\"."

{- | How a session with a parent relates to it (@todos/helper-call-modes.md@
§7.1). A session with a parent and no recorded relation reads as
'RelationCall'.
-}
data SessionRelation
    = RelationCall
    -- ^ A call/return helper call: its life is its parent's tool call.
    | RelationDetached
    -- ^ A detached helper: a session of its own, talking to its parent by mail.
    | RelationArchive
    -- ^ The turns a tail call or a compaction replaced (Delivery 2).
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

sessionRelationText :: SessionRelation -> Text
sessionRelationText rel = case rel of
    RelationCall -> "call"
    RelationDetached -> "detached"
    RelationArchive -> "archive"

parseSessionRelation :: Text -> Maybe SessionRelation
parseSessionRelation txt = lookup txt [(sessionRelationText r, r) | r <- [minBound .. maxBound]]

instance ToJSON SessionRelation where
    toJSON = Aeson.String . sessionRelationText

instance FromJSON SessionRelation where
    parseJSON = Aeson.withText "SessionRelation" $ \t ->
        maybe (fail $ "Unknown session relation: " ++ Text.unpack t) pure (parseSessionRelation t)

-- | The most of a helper's answer a 'HelperReport' carries: 16 KiB of text.
helperReportMaxChars :: Int
helperReportMaxChars = 16 * 1024

{- | Cut a helper's answer for its report, with a line saying how to read the
rest.
-}
truncateHelperAnswer :: SessionId -> Text -> Text
truncateHelperAnswer sid answer0
    | Text.length answer <= helperReportMaxChars = answer
    | otherwise =
        Text.take helperReportMaxChars answer
            <> "\n[answer cut at 16 KiB; read the rest with io_helpers {\"op\": \"status\", \"session\": \""
            <> (case sid of SessionId uuid -> UUID.toText uuid)
            <> "\"} or read-session]"
  where
    answer = Text.strip answer0

{- | The payload of an 'Envelope'.

Only 'UserMessage' and 'ToolCallFinished' are produced in Phase 1 (by
front-ends posting user text, and by the async engine posting background
results). The rest of the constructors exist so the type matches the full
design in todos/session-mailbox.md; nothing produces them yet:
'AgentMessage' and 'ContinuationResult' are agent-to-agent mail (Phase 4),
'WatchedEvent' is Phase 7, 'Control' is Phase 2\/3\/6.
-}
data MailBody
    = UserMessage UserQuery
    | AgentMessage Text (Maybe MessageId) Bool
    -- ^ Text, in-reply-to, expects-reply.
    | ToolCallFinished ToolCallId ToolCallState UserToolResponse
    | ContinuationResult ContinuationToken UserToolResponse
    | WatchedEvent SessionId Text Aeson.Value
    | ToolCallNotice ToolCallId (Maybe Text) Text Aeson.Value
    {- ^ A running tool call asks for the model's attention (a progress
    payload at the notify level, see 'notifyProgress'): the call, the id the
    provider gave it (the one the model knows), the tool name, the payload.
    -}
    | HelperReport SessionId SessionStatus (Maybe Text)
    {- ^ A detached helper's run stopped (@todos/helper-call-modes.md@ §4.5):
    the helper's session, the status it stopped with, and its final answer
    when the run ended on one (or the failure's detail). Sent to its parent
    by the runtime, 'FromSession' the helper.
    -}
    | Control ControlMsg
    deriving (Show, Eq, Ord, Generic)

instance ToJSON MailBody where
    toJSON body = case body of
        UserMessage q -> Aeson.object ["tag" .= ("userMessage" :: Text), "query" .= q]
        AgentMessage txt inReplyTo expectsReply ->
            Aeson.object
                [ "tag" .= ("agentMessage" :: Text)
                , "text" .= txt
                , "inReplyTo" .= inReplyTo
                , "expectsReply" .= expectsReply
                ]
        ToolCallFinished tcid state result ->
            Aeson.object
                [ "tag" .= ("toolCallFinished" :: Text)
                , "toolCallId" .= tcid
                , "state" .= state
                , "result" .= result
                ]
        ContinuationResult token result ->
            Aeson.object ["tag" .= ("continuationResult" :: Text), "token" .= token, "result" .= result]
        WatchedEvent sid eventName payload ->
            Aeson.object
                ["tag" .= ("watchedEvent" :: Text), "sessionId" .= sid, "name" .= eventName, "payload" .= payload]
        ToolCallNotice tcid providerCallId toolName payload ->
            Aeson.object
                [ "tag" .= ("toolCallNotice" :: Text)
                , "toolCallId" .= tcid
                , "providerCallId" .= providerCallId
                , "tool" .= toolName
                , "payload" .= payload
                ]
        HelperReport sid status answer ->
            Aeson.object
                ["tag" .= ("helperReport" :: Text), "sessionId" .= sid, "status" .= status, "answer" .= answer]
        Control msg -> Aeson.object ["tag" .= ("control" :: Text), "message" .= msg]

instance FromJSON MailBody where
    parseJSON = Aeson.withObject "MailBody" $ \v -> do
        tag <- v .: "tag"
        case tag :: Text of
            "userMessage" -> UserMessage <$> v .: "query"
            "agentMessage" -> AgentMessage <$> v .: "text" <*> v .:? "inReplyTo" <*> v .: "expectsReply"
            "toolCallFinished" -> ToolCallFinished <$> v .: "toolCallId" <*> v .: "state" <*> v .: "result"
            "continuationResult" -> ContinuationResult <$> v .: "token" <*> v .: "result"
            "watchedEvent" -> WatchedEvent <$> v .: "sessionId" <*> v .: "name" <*> v .: "payload"
            "toolCallNotice" -> ToolCallNotice <$> v .: "toolCallId" <*> v .:? "providerCallId" <*> v .: "tool" <*> v .: "payload"
            "helperReport" -> HelperReport <$> v .: "sessionId" <*> v .: "status" <*> v .:? "answer"
            "control" -> Control <$> v .: "message"
            _ -> fail $ "Unknown MailBody tag: " ++ Text.unpack tag

{- | A progress payload at the notify level. Ordinary progress is state the
model reads when it asks; a notify-level payload is recorded the same way
and is also posted by the async engine as 'ToolCallNotice' mail, so the
model is told at its next receive point (and woken if it is idle or in
@wait@).

A tool reports it through its progress callback. Any JSON object whose
@level@ is @"notify"@ counts; this builds the plain-text one.
-}
notifyProgress :: Text -> Aeson.Value
notifyProgress message = Aeson.object ["level" .= ("notify" :: Text), "message" .= message]

-- | Whether a progress payload is at the notify level (see 'notifyProgress').
isNotifyProgress :: Aeson.Value -> Bool
isNotifyProgress (Aeson.Object obj) = KeyMap.lookup "level" obj == Just (Aeson.String "notify")
isNotifyProgress _ = False

{- | The text of a notify-level payload: its @message@ when that is a string,
else the payload itself, encoded.
-}
notifyProgressText :: Aeson.Value -> Text
notifyProgressText payload = case payload of
    Aeson.Object obj | Just (Aeson.String message) <- KeyMap.lookup "message" obj -> message
    _ -> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode payload))

{- | A single piece of mail, accepted into a mailbox with a total order
('envSeq') per session.
-}
data Envelope = Envelope
    { envId :: MessageId
    -- ^ Idempotency key; resending the same one returns the original receipt.
    , envSeq :: Int
    -- ^ Assigned on accept; total order per session.
    , envStartsRun :: Bool
    {- ^ A user message that asked for a run ('outStartsRun'): left unread
    when a run ends on its answer, it starts the next one
    ('System.Agents.Host.Runner.startingMessages'). Left out of the JSON
    when it is 'False', and read so from mail stored without it.
    -}
    , envFrom :: Sender
    , envPriority :: Priority
    , envHops :: Int
    -- ^ Agent-to-agent loop guard (Phase 4); user mail resets this to 0.
    , envSentAt :: UTCTime
    , envBody :: MailBody
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Envelope where
    toJSON e =
        Aeson.object $
            [ "id" .= e.envId
            , "seq" .= e.envSeq
            , "from" .= e.envFrom
            , "priority" .= e.envPriority
            , "hops" .= e.envHops
            , "sentAt" .= e.envSentAt
            , "body" .= e.envBody
            ]
                <> ["startsRun" .= True | e.envStartsRun]

instance FromJSON Envelope where
    parseJSON = Aeson.withObject "Envelope" $ \v ->
        Envelope
            <$> v .: "id"
            <*> v .: "seq"
            <*> v .:? "startsRun" .!= False
            <*> v .: "from"
            <*> v .: "priority"
            <*> v .: "hops"
            <*> v .: "sentAt"
            <*> v .: "body"

{- | What a caller hands to 'System.Agents.Session.Mailbox.mbSend'.

'outId' lets the sender supply their own idempotency key; when absent, one
is generated on accept.
-}
data Outgoing = Outgoing
    { outId :: Maybe MessageId
    , outStartsRun :: Bool
    {- ^ The sender asked for a run until the session is blocked, as
    @POST .\..\/messages@ does by default: see 'envStartsRun'. 'False' for
    everything but a user's message.
    -}
    , outFrom :: Sender
    , outPriority :: Priority
    , outHops :: Int
    , outBody :: MailBody
    }
    deriving (Show, Eq, Ord, Generic)

-- | Why 'System.Agents.Session.Mailbox.mbSend' refused an envelope.
data SendError
    = UnknownRecipient
    | MailboxFull
    | NotPermitted
    | TooManyHops
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SendError where
    toJSON e = Aeson.String $ case e of
        UnknownRecipient -> "unknown_recipient"
        MailboxFull -> "mailbox_full"
        NotPermitted -> "not_permitted"
        TooManyHops -> "too_many_hops"

instance FromJSON SendError where
    parseJSON = Aeson.withText "SendError" $ \t -> case t of
        "unknown_recipient" -> pure UnknownRecipient
        "mailbox_full" -> pure MailboxFull
        "not_permitted" -> pure NotPermitted
        "too_many_hops" -> pure TooManyHops
        _ -> fail $ "Unknown SendError: " ++ Text.unpack t

-- | Proof of acceptance for a sent envelope.
data Receipt = Receipt
    { rcptId :: MessageId
    , rcptSeq :: Int
    , rcptDuplicate :: Bool
    -- ^ True when 'outId' matched an envelope already accepted; 'rcptSeq'
    -- is then the original envelope's sequence number, not a new one.
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Receipt where
    toJSON r =
        Aeson.object
            [ "id" .= r.rcptId
            , "seq" .= r.rcptSeq
            , "duplicate" .= r.rcptDuplicate
            ]

instance FromJSON Receipt where
    parseJSON = Aeson.withObject "Receipt" $ \v ->
        Receipt
            <$> v .: "id"
            <*> v .: "seq"
            <*> v .: "duplicate"

-------------------------------------------------------------------------------
-- Signal Types (Trajectory Analysis)
-------------------------------------------------------------------------------
-------------------------------------------------------------------------------

{- | Interaction signals derived from user-assistant natural language discourse.

Based on: "Signals: Trajectory Sampling and Triage for Agentic Interactions"
(Chen et al., 2026)

These signals capture learning-oriented patterns in the conversation:
- Misalignment: Semantic/intent mismatches (rephrasing, corrections)
- Stagnation: Discourse without visible progress (near-duplicates, circular)
- Disengagement: Withdrawal of cooperative intent (exit requests, negative stance)
- Satisfaction: Successful convergence (gratitude, confirmations)
-}
data InteractionSignals = InteractionSignals
    { sigMisalignmentCount :: Int
    -- ^ Semantic/intent mismatches detected (rephrasing, corrections)
    , sigStagnationCount :: Int
    -- ^ Discourse without progress (near-duplicates, circular explanations)
    , sigDisengagementDetected :: Bool
    -- ^ User withdrawal markers detected (exit requests, negative stance)
    , sigSatisfactionDetected :: Bool
    -- ^ Success confirmation markers detected (gratitude, confirmations)
    }
    deriving (Show, Eq, Generic)

instance FromJSON InteractionSignals
instance ToJSON InteractionSignals

-- | Default empty interaction signals.
defaultInteractionSignals :: InteractionSignals
defaultInteractionSignals =
    InteractionSignals
        { sigMisalignmentCount = 0
        , sigStagnationCount = 0
        , sigDisengagementDetected = False
        , sigSatisfactionDetected = False
        }

{- | Execution signals derived from structured runtime events (tool calls, API responses).

These signals capture learning-oriented patterns in tool execution:
- Failure: Action attempts not yielding usable outcomes
- Loop: Repetitive execution without progress (retries, oscillations)
-}
data ExecutionSignals = ExecutionSignals
    { sigFailureCount :: Int
    -- ^ Tool/action attempts with non-advancing outcomes
    , sigLoopDetected :: Bool
    -- ^ Repetitive execution patterns without progress
    , sigLoopToolSequence :: [Text]
    -- ^ Tool names involved in detected loop (for diagnostics)
    }
    deriving (Show, Eq, Generic)

instance FromJSON ExecutionSignals
instance ToJSON ExecutionSignals

-- | Default empty execution signals.
defaultExecutionSignals :: ExecutionSignals
defaultExecutionSignals =
    ExecutionSignals
        { sigFailureCount = 0
        , sigLoopDetected = False
        , sigLoopToolSequence = []
        }

{- | Environment signals for system-level boundary conditions.

These signals capture diagnosis-oriented patterns:
- Exhaustion: Context overflows, rate limits, API failures, resource boundaries
-}
data EnvironmentSignals = EnvironmentSignals
    { sigExhaustionCount :: Int
    -- ^ Resource boundary hits (rate limits, context overflows)
    , sigExhaustionTypes :: [Text]
    -- ^ Types of exhaustion detected (e.g., "rate_limit", "context_overflow")
    }
    deriving (Show, Eq, Generic)

instance FromJSON EnvironmentSignals
instance ToJSON EnvironmentSignals

-- | Default empty environment signals.
defaultEnvironmentSignals :: EnvironmentSignals
defaultEnvironmentSignals =
    EnvironmentSignals
        { sigExhaustionCount = 0
        , sigExhaustionTypes = []
        }

{- | Combined trajectory signals for a session.

Aggregates all signal categories and provides a composite informativeness score.
Higher scores indicate trajectories more likely to contain actionable insights
for learning and improvement.
-}
data TrajectorySignals = TrajectorySignals
    { trajInteraction :: InteractionSignals
    , trajExecution :: ExecutionSignals
    , trajEnvironment :: EnvironmentSignals
    , trajInformativenessScore :: Int
    {- ^ Composite informativeness score (0-100)
    Higher = more likely to contain actionable insights
    -}
    }
    deriving (Show, Eq, Generic)

instance FromJSON TrajectorySignals
instance ToJSON TrajectorySignals

-- | Default empty trajectory signals.
defaultTrajectorySignals :: TrajectorySignals
defaultTrajectorySignals =
    TrajectorySignals
        { trajInteraction = defaultInteractionSignals
        , trajExecution = defaultExecutionSignals
        , trajEnvironment = defaultEnvironmentSignals
        , trajInformativenessScore = 0
        }

{- | Per-step signal tracking.

Stores signal information for individual turns, similar to how StepByteUsage
tracks per-turn byte usage. Uses Maybe for backward compatibility.
-}
data StepSignals = StepSignals
    { stepInteractionSignals :: Maybe InteractionSignals
    , stepExecutionSignals :: Maybe ExecutionSignals
    , stepEnvironmentSignals :: Maybe EnvironmentSignals
    }
    deriving (Show, Eq, Generic)

instance FromJSON StepSignals
instance ToJSON StepSignals

-------------------------------------------------------------------------------
-- Byte Usage Tracking
-------------------------------------------------------------------------------

{- | Byte usage breakdown for a single step.

Tracks the amount of data exchanged during a single turn of conversation,
broken down by category for cost transparency and debugging.

Also includes optional token usage from the LLM provider for accurate
billing and usage tracking.
-}
data StepByteUsage = StepByteUsage
    { stepTotalBytes :: Int
    -- ^ Total bytes for this step
    , stepInputBytes :: Int
    -- ^ Bytes in the input (prompt + context + query)
    , stepOutputBytes :: Int
    -- ^ Bytes in the LLM output response
    , stepReasoningBytes :: Int
    -- ^ Bytes in reasoning/thinking content (if model supports it)
    , stepToolBytes :: Int
    -- ^ Bytes in tool call responses
    , stepTokenUsage :: Maybe TokenUsage
    -- ^ Optional token usage from LLM provider for accurate billing
    }
    deriving (Show, Ord, Eq, Generic)

{- | Custom ToJSON for StepByteUsage that maintains backward compatibility.
Fields are only included if they have values (non-zero or Just).
-}
instance ToJSON StepByteUsage where
    toJSON usage =
        Aeson.object $
            [ "stepTotalBytes" .= usage.stepTotalBytes
            , "stepInputBytes" .= usage.stepInputBytes
            , "stepOutputBytes" .= usage.stepOutputBytes
            , "stepReasoningBytes" .= usage.stepReasoningBytes
            , "stepToolBytes" .= usage.stepToolBytes
            ]
                ++ ["stepTokenUsage" .= tu | Just tu <- [usage.stepTokenUsage]]

{- | Custom FromJSON for StepByteUsage that handles backward compatibility.
Missing fields are filled with default values (0 for Int, Nothing for Maybe).
-}
instance FromJSON StepByteUsage where
    parseJSON = Aeson.withObject "StepByteUsage" $ \v ->
        StepByteUsage
            <$> v .: "stepTotalBytes"
            <*> v .: "stepInputBytes"
            <*> v .: "stepOutputBytes"
            <*> v .: "stepReasoningBytes"
            <*> v .: "stepToolBytes"
            <*> v .:? "stepTokenUsage"

{- | Helper to calculate total bytes from components.
Use this when you have individual components but want to ensure
consistency between total and sum of parts.

Includes optional token usage from the LLM provider.
-}
calculateStepByteUsage :: Int -> Int -> Int -> Int -> Maybe TokenUsage -> StepByteUsage
calculateStepByteUsage input output reasoning tool mTokenUsage =
    StepByteUsage
        { stepTotalBytes = input + output + reasoning + tool
        , stepInputBytes = input
        , stepOutputBytes = output
        , stepReasoningBytes = reasoning
        , stepToolBytes = tool
        , stepTokenUsage = mTokenUsage
        }

{- | The bytes of a session's context: what the next request carries.

The system prompt and the tool catalogue are counted once, from the newest
user turn: every user turn holds them, but a request sends them once.

User turns are measured by what they hold, not by the 'StepByteUsage' stored
with them: a turn made from a posted message has none, and mail folded into a
pending turn ('System.Agents.Session.Step.amendHeadTurnWithMail') leaves the
stored one as it was. LLM turns always have theirs, and never change.
-}
sessionTotalBytes :: Session -> Int
sessionTotalBytes session =
    sum (map turnBytes session.turns) + fromMaybe 0 (listToMaybe (mapMaybe turnOverhead session.turns))
  where
    -- A turn without its system prompt and tool catalogue.
    turnBytes :: Turn -> Int
    turnBytes (UserTurn c _) =
        userQueryBytes c.userQuery + sum (map (userToolResponseContextBytes . snd) c.userToolResponses)
    turnBytes (PartialUserTurn c _) =
        userQueryBytes c.pUserQuery + sum (map userToolResponseContextBytes (mapMaybe tcResult c.pTrackedToolCalls))
    turnBytes (LlmTurn _ usage) = maybe 0 stepTotalBytes usage

    -- Newest first, as the turns are.
    turnOverhead :: Turn -> Maybe Int
    turnOverhead (UserTurn c _) = Just (promptAndToolsBytes c.userPrompt c.userTools)
    turnOverhead (PartialUserTurn c _) = Just (promptAndToolsBytes c.pUserPrompt c.pUserTools)
    turnOverhead (LlmTurn _ _) = Nothing

-- | The bytes of a system prompt and a tool catalogue, as a user turn counts them.
promptAndToolsBytes :: SystemPrompt -> [SystemTool] -> Int
promptAndToolsBytes sPrompt sTools = systemPromptBytes sPrompt + toolsBytes sTools

-- | Calculate bytes for system prompt.
systemPromptBytes :: SystemPrompt -> Int
systemPromptBytes (SystemPrompt txt) = Text.length txt * 4 -- Approximate UTF-8 max bytes per char

-- | Calculate bytes for tools list.
toolsBytes :: [SystemTool] -> Int
toolsBytes tools = sum (map toolDefBytes tools)

-- | Calculate bytes for a single tool definition.
toolDefBytes :: SystemTool -> Int
toolDefBytes (SystemTool (V0 val)) = fromIntegral (LByteString.length (Aeson.encode val))
toolDefBytes (SystemTool (V1 def)) =
    let nameBytes = Text.length def.name * 4
        descBytes = Text.length def.description * 4
        -- Properties contribute to size
        propsBytes = sum (map propertyBytes def.properties)
     in nameBytes + descBytes + propsBytes + 100 -- Base overhead

-- | Estimate bytes for a property definition.
propertyBytes :: ParamProperty -> Int
propertyBytes _ = 50 -- Rough estimate per property

-- | The UTF-8 bytes of a user query's text. Its attachments are not counted.
userQueryBytes :: Maybe UserQuery -> Int
userQueryBytes Nothing = 0
userQueryBytes (Just (UserQuery txt _)) = ByteString.length (Text.encodeUtf8 txt)

-- | Calculate bytes for a user tool response.
userToolResponseBytes :: UserToolResponse -> Int
userToolResponseBytes (TextResponse txt) = Text.length txt * 4 -- UTF-8 max bytes per char
userToolResponseBytes (JsonResponse val) = fromIntegral $ LByteString.length $ Aeson.encode val
userToolResponseBytes (MediaResponse media) = Text.length media.mediaBase64Data -- Already base64 = ASCII
userToolResponseBytes (MixedResponse parts) = sum (map contentPartBytes parts)

{- | What a tool response weighs in the model's context: its bytes, but an
image counts as 'imageContextBytes' whatever its size, and a file shown to the
user as the line the model gets. With the bytes of a screenshot, a session
would be compacted before the model could look at it.
-}
userToolResponseContextBytes :: UserToolResponse -> Int
userToolResponseContextBytes response = case response of
    MediaResponse media -> media `weighs` userToolResponseBytes response
    MixedResponse parts -> sum (map part parts)
    _ -> userToolResponseBytes response
  where
    part p = case p of
        TextPart _ -> contentPartBytes p
        MediaPart media -> media `weighs` contentPartBytes p
        PresentedPart file ->
            contentPartBytes (TextPart (presentedModelText file)) + maybe 0 (const imageContextBytes) (presentedImageForModel file)
    media `weighs` bytes = if isRasterImage media then min imageContextBytes bytes else bytes

{- | What one image counts for in 'sessionTotalBytes': about 1500 tokens, what
a provider makes of a large one.
-}
imageContextBytes :: Int
imageContextBytes = 6000

-- | Calculate bytes for a content part.
contentPartBytes :: ContentPart -> Int
contentPartBytes (TextPart txt) = Text.length txt * 4
contentPartBytes (MediaPart media) = Text.length media.mediaBase64Data
contentPartBytes (PresentedPart p) = Text.length p.presentedMedia.mediaBase64Data

-------------------------------------------------------------------------------
-- Core content types
-------------------------------------------------------------------------------

-- | A text prompt given.
newtype SystemPrompt = SystemPrompt Text
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

-- | LLM response.
data LlmResponse = LlmResponse
    { responseText :: Maybe Text
    , responseThinking :: Maybe Text
    -- ^ Separate thinking/reasoning content from models like o1/o3 and Claude
    , rawResponse :: Aeson.Value
    , responseTokenUsage :: Maybe TokenUsage
    -- ^ Token usage from the LLM response for accurate billing
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom ToJSON for LlmResponse that maintains backward compatibility.
instance ToJSON LlmResponse where
    toJSON rsp =
        Aeson.object $
            [ "responseText" .= rsp.responseText
            , "responseThinking" .= rsp.responseThinking
            , "rawResponse" .= rsp.rawResponse
            ]
                ++ ["responseTokenUsage" .= tu | Just tu <- [rsp.responseTokenUsage]]

-- | Custom FromJSON for LlmResponse that handles backward compatibility.
instance FromJSON LlmResponse where
    parseJSON = Aeson.withObject "LlmResponse" $ \v ->
        LlmResponse
            <$> v .: "responseText"
            <*> v .: "responseThinking"
            <*> v .: "rawResponse"
            <*> v .:? "responseTokenUsage"

{- | Images and files (PDFs) the model got a line about instead, because its
provider refuses them. Kept with the answer that was given without them
('withImagesLeftOut'), so that whoever reads the session is told too. The
attachments themselves stay in the turn that holds them.
-}
data ImagesLeftOut = ImagesLeftOut
    { iloImages :: [Text]
    -- ^ The type and size of each image.
    , iloFiles :: [Text]
    -- ^ The name, type and size of each file.
    , iloReason :: Maybe Text
    -- ^ The provider's refusal, when this answer's request met it.
    }
    deriving (Show, Eq)

instance ToJSON ImagesLeftOut where
    toJSON left = Aeson.object $ ["images" .= left.iloImages] ++ ["files" .= left.iloFiles | not (null left.iloFiles)] ++ ["reason" .= r | Just r <- [left.iloReason]]

instance FromJSON ImagesLeftOut where
    parseJSON = Aeson.withObject "ImagesLeftOut" $ \v -> ImagesLeftOut <$> v .: "images" <*> v .:? "files" .!= [] <*> v .:? "reason"

{- | Where 'withImagesLeftOut' puts it in 'rawResponse': the provider's answer
is stored whole, and older versions ignore a field they do not know.
-}
imagesLeftOutKey :: Aeson.Key
imagesLeftOutKey = "agents_exe_images_left_out"

withImagesLeftOut :: ImagesLeftOut -> LlmResponse -> LlmResponse
withImagesLeftOut left rsp = case rsp.rawResponse of
    Aeson.Object o -> rsp{rawResponse = Aeson.Object (KeyMap.insert imagesLeftOutKey (Aeson.toJSON left) o)}
    _ -> rsp

-- | The images and files an answer was given without, if any.
imagesLeftOut :: LlmResponse -> Maybe ImagesLeftOut
imagesLeftOut rsp = case rsp.rawResponse of
    Aeson.Object o -> KeyMap.lookup imagesLeftOutKey o >>= Aeson.Types.parseMaybe Aeson.parseJSON
    _ -> Nothing

-- | 'ImagesLeftOut' as a line for a person.
imagesLeftOutText :: ImagesLeftOut -> Text
imagesLeftOutText left =
    "Answered without "
        <> Text.intercalate " and " (counted left.iloImages "image" <> counted left.iloFiles "file")
        <> " ("
        <> Text.intercalate "; " (left.iloImages <> left.iloFiles)
        <> "): the model did not take "
        <> (if length (left.iloImages <> left.iloFiles) == 1 then "it" else "them")
        <> maybe "" (": " <>) left.iloReason
  where
    counted :: [Text] -> Text -> [Text]
    counted items kind = case length items of
        0 -> []
        1 -> ["1 " <> kind]
        n -> [Text.pack (show n) <> " " <> kind <> "s"]

-- | LLM tool-call.
newtype LlmToolCall = LlmToolCall Aeson.Value
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

-- Minimal tool structure loosely inspired by json-schema.
-- Caveat here is that we want at a same time to have a tool has a bag of function and as some json-serializable object.
data SystemToolDefinitionV1 = SystemToolDefinitionV1
    { name :: Text
    , llmName :: Text
    , description :: Text
    , properties :: [ParamProperty]
    , raw :: Aeson.Value
    }
    deriving (Show, Ord, Eq, Generic)
instance FromJSON SystemToolDefinitionV1
instance ToJSON SystemToolDefinitionV1

data SystemToolDefinition
    = V0 Aeson.Value
    | V1 SystemToolDefinitionV1
    deriving (Show, Ord, Eq, Generic)
instance FromJSON SystemToolDefinition
instance ToJSON SystemToolDefinition

-- | System Tool.
newtype SystemTool = SystemTool SystemToolDefinition
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

-- | User query - can include text and media attachments.
data UserQuery = UserQuery
    { queryText :: Text
    -- ^ The text query/prompt
    , queryMedia :: [MediaAttachment]
    -- ^ Optional media attachments (images, audio, video, etc.)
    }
    deriving (Show, Ord, Eq, Generic)

{- | Custom ToJSON for UserQuery with backward compatibility.
Legacy format was just a text string.
-}
instance ToJSON UserQuery where
    toJSON (UserQuery text []) = Aeson.toJSON text
    toJSON (UserQuery text media) =
        Aeson.object
            [ "text" .= text
            , "media" .= media
            ]

-- | Custom FromJSON for UserQuery with backward compatibility.
instance FromJSON UserQuery where
    parseJSON v = parseNewFormat v <|> parseLegacyFormat v
      where
        parseNewFormat = Aeson.withObject "UserQuery" $ \obj -> do
            text <- obj .: "text"
            media <- obj .:? "media" >>= pure . maybe [] id
            pure $ UserQuery text media
        parseLegacyFormat val = do
            text <- Aeson.parseJSON val
            pure $ UserQuery text []

-------------------------------------------------------------------------------
-- UserToolResponse - Multi-modal response type
-------------------------------------------------------------------------------

{- | Tool response from the user/agent system to the LLM.

This type supports multi-modal responses with four variants:

* 'TextResponse' - Plain UTF-8 text (most common case)
* 'JsonResponse' - Structured JSON data from API tools, SQLite, etc.
* 'MediaResponse' - Single binary media item (base64-encoded)
* 'MixedResponse' - Multi-modal: alternating text and media parts

Design principles:
* LLM-agnostic core representation
* Backwards compatible JSON serialization
* Explicit type tags for clarity
-}
data UserToolResponse
    = -- | Plain UTF-8 text response
      TextResponse Text
    | -- | Structured JSON data
      JsonResponse Aeson.Value
    | -- | Single binary media (base64-encoded)
      MediaResponse MediaAttachment
    | -- | Multi-modal: alternating text and media parts
      MixedResponse [ContentPart]
    deriving (Show, Ord, Eq, Generic)

{- | Custom ToJSON for UserToolResponse.

New format uses explicit type tags:
* {"type": "text", "content": "..."}
* {"type": "json", "content": {...}}
* {"type": "media", "mimeType": "...", "base64Data": "...", ...}
* {"type": "mixed", "parts": [...]}

Legacy format (newtype wrapper) is no longer produced, but can still be parsed.
-}
instance ToJSON UserToolResponse where
    toJSON (TextResponse txt) =
        Aeson.object
            [ "type" .= ("text" :: Text)
            , "content" .= txt
            ]
    toJSON (JsonResponse val) =
        Aeson.object
            [ "type" .= ("json" :: Text)
            , "content" .= val
            ]
    toJSON (MediaResponse media) =
        Aeson.object $
            [ "type" .= ("media" :: Text)
            , "mimeType" .= media.mediaMimeType
            , "base64Data" .= media.mediaBase64Data
            ]
                ++ ["filename" .= fname | Just fname <- [media.mediaFilename]]
    toJSON (MixedResponse parts) =
        Aeson.object
            [ "type" .= ("mixed" :: Text)
            , "parts" .= parts
            ]

{- | Custom FromJSON for UserToolResponse with backwards compatibility.

Handles both:
* New format: {"type": "text", "content": "..."}
* Legacy format: {"_userToolResponse": <any json>} or plain values

Legacy sessions stored UserToolResponse as a newtype wrapper around Aeson.Value.
These are now converted to TextResponse or JsonResponse based on content.
-}
instance FromJSON UserToolResponse where
    parseJSON v = parseNewFormat v <|> parseLegacyFormat v
      where
        -- New format with explicit type tags
        parseNewFormat = Aeson.withObject "UserToolResponse" $ \obj -> do
            typeTag <- obj .: "type"
            case typeTag :: Text of
                "text" -> TextResponse <$> obj .: "content"
                "json" -> JsonResponse <$> obj .: "content"
                "media" ->
                    MediaResponse
                        <$> ( MediaAttachment
                                <$> obj .: "mimeType"
                                <*> obj .: "base64Data"
                                <*> obj .:? "filename"
                            )
                "mixed" -> MixedResponse <$> obj .: "parts"
                _ -> fail $ "Unknown UserToolResponse type: " <> Text.unpack typeTag

        -- Legacy format: try to parse as the old newtype wrapper
        parseLegacyFormat val =
            case val of
                Aeson.Object obj ->
                    -- Check for legacy wrapper field
                    case KeyMap.lookup "_userToolResponse" obj of
                        Just innerVal -> parseLegacyValue innerVal
                        Nothing -> parseLegacyValue val
                _ -> parseLegacyValue val

        -- Convert legacy Aeson.Value to appropriate response type
        parseLegacyValue :: Aeson.Value -> Aeson.Types.Parser UserToolResponse
        parseLegacyValue val =
            case val of
                Aeson.String txt -> pure $ TextResponse txt
                other -> pure $ JsonResponse other

-------------------------------------------------------------------------------
-- Turn and Session types
-------------------------------------------------------------------------------

-- Bundle user-turn content.
-- todo: medias
data UserTurnContent
    = UserTurnContent
    { userPrompt :: SystemPrompt
    , userTools :: [SystemTool]
    , userQuery :: Maybe UserQuery
    , userToolResponses :: [(LlmToolCall, UserToolResponse)]
    , userMail :: [Envelope]
    {- ^ Mail folded into this turn's 'userQuery' (see receive point R1 in
    todos/session-mailbox.md §2). Kept alongside the rendered text so UIs
    and the audit trail can show senders properly. Empty for turns built
    without a mailbox, or predating this field.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON UserTurnContent where
    toJSON c =
        Aeson.object $
            [ "userPrompt" .= c.userPrompt
            , "userTools" .= c.userTools
            , "userQuery" .= c.userQuery
            , "userToolResponses" .= c.userToolResponses
            ]
                ++ ["userMail" .= c.userMail | not (null c.userMail)]

instance FromJSON UserTurnContent where
    parseJSON = Aeson.withObject "UserTurnContent" $ \v ->
        UserTurnContent
            <$> v .: "userPrompt"
            <*> v .: "userTools"
            <*> v .:? "userQuery"
            <*> v .: "userToolResponses"
            <*> v .:? "userMail" .!= []

-- Bundle llm-turn content.
data LlmTurnContent
    = LlmTurnContent
    { llmResponse :: LlmResponse
    , llmToolCalls :: [LlmToolCall]
    }
    deriving (Show, Ord, Eq, Generic)
instance FromJSON LlmTurnContent
instance ToJSON LlmTurnContent

{- | Partial user-turn content for async / durable execution.

Represents an incomplete user turn where tool calls are tracked
individually through their lifecycle states (ready, running, deferred,
completed, failed).
-}
data PartialUserTurnContent = PartialUserTurnContent
    { pUserPrompt :: SystemPrompt
    -- ^ System prompt used
    , pUserTools :: [SystemTool]
    -- ^ Tools available
    , pUserQuery :: Maybe UserQuery
    -- ^ User query if any
    , pTrackedToolCalls :: [TrackedToolCall]
    -- ^ All tool calls in this turn with their lifecycle state
    , pUserMail :: [Envelope]
    -- ^ Mail of this turn (see 'userMail').
    , pMailInToolResult :: Bool
    {- ^ The agent has @mailInToolResult@ on: 'pUserMail' is /not/ in
    'pUserQuery' but rendered into the last placeholder or result when the
    turn is shown to the LLM (@Session.Step.partialTurnForLlm@), and once
    when the round completes. When off, the mail is already in 'pUserQuery'.
    -}
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON PartialUserTurnContent where
    toJSON content =
        Aeson.object $
            [ "userPrompt" .= content.pUserPrompt
            , "userTools" .= content.pUserTools
            , "userQuery" .= content.pUserQuery
            , "trackedToolCalls" .= content.pTrackedToolCalls
            ]
                ++ ["userMail" .= content.pUserMail | not (null content.pUserMail)]
                ++ ["mailInToolResult" .= True | content.pMailInToolResult]

instance FromJSON PartialUserTurnContent where
    parseJSON = Aeson.withObject "PartialUserTurnContent" $ \v ->
        parseTracked v <|> parseLegacy v
      where
        parseTracked trackedV =
            PartialUserTurnContent
                <$> trackedV .: "userPrompt"
                <*> trackedV .: "userTools"
                <*> trackedV .:? "userQuery"
                <*> trackedV .: "trackedToolCalls"
                <*> trackedV .:? "userMail" .!= []
                <*> trackedV .:? "mailInToolResult" .!= False

        parseLegacy legacyV = do
            prompt <- legacyV .: "userPrompt"
            tools <- legacyV .: "userTools"
            query <- legacyV .:? "userQuery"
            completed <- legacyV .: "completedResponses"
            pending <- legacyV .: "pendingCalls"
            continuations <- (legacyV .:? "pendingContinuations" .!= [] :: Aeson.Types.Parser [(ContinuationToken, CacheKey)])
            unless (null continuations) $
                fail "Legacy pending continuations cannot be migrated; use the new durable format"
            tracked <- migrateLegacyPartialTurn completed pending
            pure $ PartialUserTurnContent prompt tools query tracked [] False

-- | Convert a legacy partial turn (completed + pending calls) into tracked calls.
migrateLegacyPartialTurn ::
    [(LlmToolCall, UserToolResponse)] ->
    [LlmToolCall] ->
    Aeson.Types.Parser [TrackedToolCall]
migrateLegacyPartialTurn completed pending =
    pure $ zipWith mkCompleted [0 ..] completed ++ zipWith mkPending [offset ..] pending
  where
    offset = fromIntegral $ length completed
    mkCompleted idx (call, result) =
        TrackedToolCall
            { tcId = ToolCallId $ UUID.fromWords 0 0 0 idx
            , tcCall = call
            , tcState = Completed
            , tcResult = Just result
            , tcContinuation = Nothing
            , tcPolicy = AppliedPolicy RunSync Nothing
            , tcEntityId = Nothing
            , tcDeliveredLate = False
            , tcAttachDeadline = Nothing
            , tcDetachedReason = Nothing
            , tcChildSessionId = Nothing
            , tcScriptCalls = Nothing
            }
    mkPending idx call =
        TrackedToolCall
            { tcId = ToolCallId $ UUID.fromWords 0 0 0 idx
            , tcCall = call
            , tcState = Ready
            , tcResult = Nothing
            , tcContinuation = Nothing
            , tcPolicy = AppliedPolicy RunSync Nothing
            , tcEntityId = Nothing
            , tcDeliveredLate = False
            , tcAttachDeadline = Nothing
            , tcDetachedReason = Nothing
            , tcChildSessionId = Nothing
            , tcScriptCalls = Nothing
            }

-- | Completed tool calls with their responses (backward-compatible view).
partialCompletedResponses :: PartialUserTurnContent -> [(LlmToolCall, UserToolResponse)]
partialCompletedResponses content =
    [ (tc.tcCall, result)
    | tc <- content.pTrackedToolCalls
    , tc.tcState == Completed
    , Just result <- [tc.tcResult]
    ]

{- | One tool message per call, as sent to the LLM.

Final calls ('Completed' or 'Failed') contribute their result. Calls that
are still in flight, and calls whose result was delivered late, contribute a
placeholder so that every tool call in the preceding LLM turn has exactly
one response.
-}
partialToolMessages :: PartialUserTurnContent -> [(LlmToolCall, UserToolResponse)]
partialToolMessages content =
    map toMessage content.pTrackedToolCalls
  where
    toMessage :: TrackedToolCall -> (LlmToolCall, UserToolResponse)
    toMessage tc =
        case tc.tcResult of
            Just result
                | isFinalToolCallState tc.tcState && not tc.tcDeliveredLate ->
                    (tc.tcCall, result)
            _ -> (tc.tcCall, pendingPlaceholder tc)

    pendingPlaceholder :: TrackedToolCall -> UserToolResponse
    pendingPlaceholder tc =
        let status :: Text
            status = case tc.tcState of
                Deferred -> "deferred"
                Ready -> "pending"
                _ -> "running"
            message :: Text
            message = case tc.tcDetachedReason of
                Just _ ->
                    "Its result will be delivered in a later message. Use wait, get-tool-call-status or cancel-tool-call."
                Nothing ->
                    "This tool call has not finished yet. Its result will be delivered in a later message. \
                    \Use get-tool-call-status with this tool_call_id to inspect it, or cancel-tool-call to stop it."
         in JsonResponse $
                Aeson.object $
                    [ "status" .= status
                    , "message" .= message
                    ]
                        ++ ["detached" .= reason | Just reason <- [tc.tcDetachedReason]]
                        ++ ["tool_call_id" .= tid | Just tid <- [providerToolCallId tc.tcCall]]
                        ++ ["childSessionId" .= sid | Just sid <- [tc.tcChildSessionId]]

-- | Tool calls that still need execution (backward-compatible view).
partialPendingCalls :: PartialUserTurnContent -> [LlmToolCall]
partialPendingCalls content =
    [ tc.tcCall
    | tc <- content.pTrackedToolCalls
    , tc.tcState == Ready
    ]

-- | Continuation tokens for yielded tool calls (backward-compatible view).
partialPendingContinuations :: PartialUserTurnContent -> [(ContinuationToken, CacheKey)]
partialPendingContinuations content =
    [ (token, cacheKeyForTrackedCall tc)
    | tc <- content.pTrackedToolCalls
    , tc.tcState == Deferred
    , Just token <- [tc.tcContinuation]
    ]

-- | Compute a cache key for a tracked call from its content.
cacheKeyForTrackedCall :: TrackedToolCall -> CacheKey
cacheKeyForTrackedCall tc =
    let LlmToolCall val = tc.tcCall
        jsonStr = Text.pack $ show val
     in CacheKey "tool" (Text.take 64 jsonStr)

{- | Unification.

Each turn now optionally includes 'StepByteUsage' for tracking
data exchange sizes. The 'Maybe' allows backward compatibility
with sessions that were created before byte tracking was added.

Version 2 additions:
* 'PartialUserTurn' - Represents incomplete tool execution in async mode
-}
data Turn
    = UserTurn UserTurnContent (Maybe StepByteUsage)
    | LlmTurn LlmTurnContent (Maybe StepByteUsage)
    | PartialUserTurn PartialUserTurnContent (Maybe StepByteUsage)
    deriving (Show, Ord, Eq, Generic)

{- | Custom ToJSON instance that matches the FromJSON format.
Produces objects with "tag", "contents", and optional "byteUsage" fields.
-}
instance ToJSON Turn where
    toJSON (UserTurn contents byteUsage) =
        Aeson.object $
            ["tag" .= ("UserTurn" :: Text), "contents" .= contents]
                ++ ["byteUsage" .= usage | Just usage <- [byteUsage]]
    toJSON (LlmTurn contents byteUsage) =
        Aeson.object $
            ["tag" .= ("LlmTurn" :: Text), "contents" .= contents]
                ++ ["byteUsage" .= usage | Just usage <- [byteUsage]]
    toJSON (PartialUserTurn contents byteUsage) =
        Aeson.object $
            ["tag" .= ("PartialUserTurn" :: Text), "contents" .= contents]
                ++ ["byteUsage" .= usage | Just usage <- [byteUsage]]

{- | Legacy Turn structure without byte usage tracking.
Used for backward compatibility when parsing old sessions.
-}
data Turn_v0
    = UserTurn_v0 UserTurnContent
    | LlmTurn_v0 LlmTurnContent
    deriving (Show, Ord, Eq, Generic)

instance FromJSON Turn_v0

{- | Custom FromJSON instance for Turn that handles retro-compatibility.
First tries to parse as the new format (with Maybe StepByteUsage),
then falls back to the old Turn_v0 format (without byte usage).
-}
instance FromJSON Turn where
    parseJSON v = parseNew v <|> parseOld v
      where
        parseNew = Aeson.withObject "Turn" $ \obj -> do
            tag <- obj .: "tag"
            case tag :: Text of
                "UserTurn" -> do
                    contents <- obj .: "contents"
                    byteUsage <- obj .:? "byteUsage"
                    pure $ UserTurn contents byteUsage
                "LlmTurn" -> do
                    contents <- obj .: "contents"
                    byteUsage <- obj .:? "byteUsage"
                    pure $ LlmTurn contents byteUsage
                "PartialUserTurn" -> do
                    contents <- obj .: "contents"
                    byteUsage <- obj .:? "byteUsage"
                    pure $ PartialUserTurn contents byteUsage
                _ -> fail $ "Unknown Turn tag: " ++ show tag

        parseOld = Aeson.withObject "Turn" $ \obj -> do
            -- Try parsing as old format (v0)
            turnV0 <- Aeson.parseJSON (Aeson.Object obj)
            case turnV0 of
                UserTurn_v0 content -> pure $ UserTurn content Nothing
                LlmTurn_v0 content -> pure $ LlmTurn content Nothing

-------------------------------------------------------------------------------
-- Session with versioning
-------------------------------------------------------------------------------

{- | A session representing a conversation with the LLM.

Sessions track the conversation history (turns), identifiers for correlation,
and an optional version field for feature compatibility.

Version history:
* Nothing / missing - Legacy session (pre-media support)
* Just 1 - Media support enabled (base64-encoded binary content)
* Just 2 - Async/resumable execution support
-}
data Session
    = Session
    { turns :: [Turn]
    , sessionId :: SessionId
    , forkedFromSessionId :: Maybe SessionId
    , turnId :: TurnId
    , sessionVersion :: Maybe Int
    {- ^ Optional session version for feature compatibility:
    Nothing = legacy (pre-media), Just 1 = media support, Just 2 = async support
    -}
    , sessionExecutionMode :: Maybe ExecutionMode
    {- ^ Execution mode used for this session.
    Nothing = default to Synchronous for backward compatibility.
    -}
    , mailCursor :: Cursor
    {- ^ Everything with 'envSeq' at or below this has been folded into a
    turn (see todos/session-mailbox.md §1, D1: the versioned session store
    is the mailbox's ack). Defaults to 0 for sessions predating the mailbox,
    equivalent to "nothing read yet".
    -}
    , continuedFrom :: Maybe SessionId
    {- ^ The archive session holding the turns this session had before its
    newest tail call or compaction (@todos/helper-call-modes.md@ §5.4).
    Archives chain the same way, which gives the whole history in order.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom ToJSON for Session that omits optional fields when Nothing.
instance ToJSON Session where
    toJSON s =
        Aeson.object $
            [ "turns" .= s.turns
            , "sessionId" .= s.sessionId
            , "forkedFromSessionId" .= s.forkedFromSessionId
            , "turnId" .= s.turnId
            ]
                ++ ["sessionVersion" .= v | Just v <- [s.sessionVersion]]
                ++ ["sessionExecutionMode" .= m | Just m <- [s.sessionExecutionMode]]
                ++ ["mailCursor" .= s.mailCursor | s.mailCursor /= 0]
                ++ ["continuedFrom" .= a | Just a <- [s.continuedFrom]]

-- | Custom FromJSON for Session that handles missing fields.
instance FromJSON Session where
    parseJSON = Aeson.withObject "Session" $ \v ->
        Session
            <$> v .: "turns"
            <*> v .: "sessionId"
            <*> v .:? "forkedFromSessionId"
            <*> v .: "turnId"
            <*> v .:? "sessionVersion"
            <*> v .:? "sessionExecutionMode"
            <*> v .:? "mailCursor" .!= 0
            <*> v .:? "continuedFrom"

-------------------------------------------------------------------------------
-- Session Migration
-------------------------------------------------------------------------------

{- | Migrate a session from version 1 to version 2.

Adds async/resumable execution support by:
* Setting version to Just 2
* Defaulting execution mode to Synchronous for existing sessions
-}
migrateSessionV1ToV2 :: Session -> Session
migrateSessionV1ToV2 session =
    session
        { sessionVersion = Just 2
        , sessionExecutionMode = Just Synchronous
        }

-------------------------------------------------------------------------------
-- Session Progress Tracking
-------------------------------------------------------------------------------

{- | Represents the progress of a session through its lifecycle.
This type is used with 'OnSessionProgress' callbacks to track
session state changes in a decoupled manner.
-}
data SessionProgress
    = -- | Emitted when a new session is started
      SessionStarted Session
    | -- | Emitted after each step when the session is updated
      SessionUpdated Session
    | -- | Emitted when the session completes successfully
      SessionCompleted Session
    | -- | Emitted when the session fails with an error message
      SessionFailed Session Text
    deriving (Show, Eq)

{- | Callback type for receiving session progress updates.
This decouples the session storage mechanism from the agent loop logic.
-}
type OnSessionProgress = SessionProgress -> IO ()

-- | A no-op session progress handler for when tracking is not needed.
ignoreSessionProgress :: OnSessionProgress
ignoreSessionProgress = const (pure ())

{- | The hop count for mail a session sends on its own initiative
(@todos/helper-call-modes.md@ §4.3): one more than the highest hop count
among the agent mail ('AgentMessage', 'HelperReport') folded into its turns
since its last message from a user, and 0 when there is none. Together with
the mailbox's hop limit this bounds a parent and a helper that keep
answering each other with nobody else in the loop.
-}
runMailHops :: Session -> Int
runMailHops sess = go 0 False sess.turns
  where
    go :: Int -> Bool -> [Turn] -> Int
    go highest seen [] = if seen then highest + 1 else 0
    go highest seen (turn : older) =
        let mail = case turn of
                UserTurn content _ -> content.userMail
                PartialUserTurn content _ -> content.pUserMail
                LlmTurn _ _ -> []
            agentHops = [e.envHops | e <- mail, isAgentMail e.envBody]
            highest' = maximum (highest : agentHops)
            seen' = seen || not (null agentHops)
            fromUser = case turn of
                UserTurn content _ ->
                    any isUserMail mail
                        || (null mail && null content.userToolResponses && content.userQuery /= Nothing)
                _ -> False
         in if fromUser
                then (if seen' then highest' + 1 else 0)
                else go highest' seen' older

    isAgentMail :: MailBody -> Bool
    isAgentMail body = case body of
        AgentMessage{} -> True
        HelperReport{} -> True
        _ -> False

    isUserMail :: Envelope -> Bool
    isUserMail e = case (e.envFrom, e.envBody) of
        (FromUser _, UserMessage _) -> True
        _ -> False
