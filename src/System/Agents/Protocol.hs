{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

{- | The wire protocol: every type a client and the runner exchange, with
its JSON encoding, in one place.

@AgentsServer.Api@ (the HTTP layer), the in-process runner client, and any
future socket client all speak these types; nothing else in the codebase
defines a JSON shape for a command, an event, or a runner error. The
encodings match what @agents-server@ already emitted before this module
existed, field for field, so nothing that already parses these events (the
chat page, a script watching @tool.started@\/@tool.completed@) breaks: this
module only *adds* fields (@kind@, @seq@) that were implicit in the SSE
@event:@ line before.

This module must not depend on @wai@\/@warp@\/@servant@: it is used from
@agents-lib@ itself (the runner stamps 'Event's), not only from the HTTP
example.
-}
module System.Agents.Protocol (
    -- * Sequence numbers
    EventSeq (..),
    firstEventSeq,
    nextEventSeq,

    -- * Events
    Event (..),
    EventBody (..),
    eventKind,

    -- * Commands' supporting types
    RunMode (..),
    runModeText,
    runModeFromText,
    NewMessage (..),
    RunnerError (..),
    runnerErrorCode,
    runnerErrorMessage,
    runnerErrorFromKnownCode,
    DeleteMode (..),
    DeletionPlan (..),
    SubscribeScope (..),

    -- * Runner stats
    RunnerStats (..),
    SandboxTotals (..),

    -- * Agent descriptors (G6, Phase 3a)
    AgentDescriptor (..),
    ToolDescriptor (..),
    ToolSourceInfo (..),
    AgentParameter (..),
    LlmKeyRequest (..),

    -- * Commands and replies (Phase 3a)
    Command (..),
    ContinueParams (..),
    ContinueReason (..),
    Reply (..),
) where

import System.Agents.AgentAddresses (AgentAddresses)
import System.Agents.Budget.Types (Decision (..))
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime)
import qualified Data.UUID as UUID

import System.Agents.ExpectedAddress (AddressRefusal (..), addressRefusalMessage)
import System.Agents.FailureCause (FailureCause, failureCausePairs, parseFailureCause)
import System.Agents.Media.Types (MediaAttachment (..))
import System.Agents.OS.Events (ToolCallActivity)
import System.Agents.Session.Base (
    ContinueReason (..),
    ContinuationToken (..),
    DeferredCallView,
    Envelope,
    MailBody,
    MessageId (..),
    Priority,
    Receipt,
    Sender,
    Session,
    SessionId (..),
    SessionStatus (..),
    ToolCallId,
    Turn,
    UserToolResponse,
    parseSessionStatus,
    sessionStatusText,
 )
import System.Agents.SessionStore (SessionMeta, SessionQuery, VersionConflict (..))
import System.Agents.Tools.Activation (Activation)
import System.Agents.Tools.Params.Types (ParamName, ParamScope, TemplateParam)

-------------------------------------------------------------------------------
-- Sequence numbers
-------------------------------------------------------------------------------

-- | A total order of events on one server, assigned by the runner at 'emit'.
newtype EventSeq = EventSeq Int64
    deriving (Show, Eq, Ord, Aeson.ToJSON, Aeson.FromJSON)

firstEventSeq :: EventSeq
firstEventSeq = EventSeq 1

nextEventSeq :: EventSeq -> EventSeq
nextEventSeq (EventSeq n) = EventSeq (n + 1)

-------------------------------------------------------------------------------
-- Events
-------------------------------------------------------------------------------

{- | What happened, in the order it happened. 'evSeq' is unique and
increasing per server; 'evSession' names the session the event is about,
when it is about one (every current kind but 'SessionCreated' and
'SessionDeleted', which are server\/owner-wide); 'evOwner' is that
session's recorded owner at the time of the event (or the deleted/created
session's owner for those two), used to filter an owner-scoped
subscription ('SubscribeScope').
-}
data Event = Event
    { evSeq :: EventSeq
    , evSession :: Maybe SessionId
    , evOwner :: Maybe Text
    , evBody :: EventBody
    }
    deriving (Show, Eq)

-- | The event's kind, unchanged from the 'kind' the old @SessionEvent@ used
-- as its SSE @event:@ line.
eventKind :: EventBody -> Text
eventKind = \case
    RunStarted{} -> "run.started"
    SessionUpdated{} -> "session.updated"
    CallsDeferred{} -> "calls.deferred"
    RunStopped{} -> "run.stopped"
    SessionFailed{} -> "session.failed"
    TextDelta{} -> "text.delta"
    ToolCallStarted{} -> "tool.started"
    ToolCallCompleted{} -> "tool.completed"
    SubcallStarted{} -> "subcall.started"
    SubcallCompleted{} -> "subcall.completed"
    SubcallFailed{} -> "subcall.failed"
    ToolCallProgressed{} -> "tool.progressed"
    SessionCreated{} -> "session.created"
    SessionDeleted{} -> "session.deleted"
    HookFailed{} -> "hook.failed"
    SessionContinued{} -> "session.continued"
    CompactionSkipped{} -> "compaction.skipped"
    SandboxChanged k _ -> "sandbox." <> k
    BudgetEvent k _ -> "budget." <> k
    MailDropped{} -> "mail.dropped"

{- | The body of an 'Event'. Every constructor that used to carry a
'SessionId' (the old @SessionEvent@) no longer does: it is 'evSession'
instead.

Phase 2c (@todos/os-as-standalone-server.md@) adds @SubcallStarted@,
@SubcallCompleted@, @SubcallFailed@ and @ToolCallProgressed@: subcall
lifecycle and tool-call activity, forwarded through 'ctxEmit'.
A sub-agent run is not (yet, G10) its own runner session, so these carry
'evSession' set to the *parent*'s id -- the session whose event stream a
client is actually subscribed to -- and name the child by the 'SessionId'
'System.Agents.AgentTree.OneShotTool' already generates for it.

Phase 3c retires 'System.Agents.OS.Events.OSEvent' and @ctxEventQueue@:
'ctxEmit' is the one emission mechanism now. It also adds 'HookFailed': a
tool-call hook (a before\/after command hook) failed outside of the normal
tool-call result path. This is not a session failure -- the run continues --
so it is distinct from 'SessionFailed'.
-}
data EventBody
    = RunStarted RunMode
    | -- | A new version was stored; carries the head turn.
      SessionUpdated SessionMeta (Maybe Turn)
    | -- | The run stopped on deferred calls, which an external worker must complete.
      CallsDeferred [DeferredCallView]
    | RunStopped SessionStatus
    | {- | The run failed: the text of the session's @status_detail@ and the
      cause, which a server from before causes does not say.
      -}
      SessionFailed Text (Maybe FailureCause)
    | -- | A piece of the LLM's answer, when the host streams tokens.
      TextDelta Text
    | -- | A tracked tool call started running.
      ToolCallStarted ToolCallId Text
    | -- | A tracked tool call reached a final state.
      ToolCallCompleted ToolCallId Text Bool
    | -- | A @prompt_agent_*@ call started a sub-agent run: the parent
      -- session id, the child's session id, the helper's slug, and the
      -- call depth (0 = root).
      SubcallStarted SessionId SessionId Text Int
    | -- | A sub-agent run finished: the child's session id and its result
      -- text, when it produced one.
      SubcallCompleted SessionId (Maybe Text)
    | -- | A sub-agent run failed: the child's session id and the error message.
      SubcallFailed SessionId Text
    | -- | A background tool call started, reported progress, or reached a
      -- final state.
      ToolCallProgressed ToolCallActivity
    | -- | A session was created (server\/owner-wide feed only).
      SessionCreated SessionMeta
    | -- | A session was deleted (server\/owner-wide feed only).
      SessionDeleted SessionId
    | -- | A tool-call hook (before\/after command hook) failed. Not a
      -- session failure: the run continues.
      HookFailed Text
    | {- | The session continues in a new frame (@todos/helper-call-modes.md@
      §7.2): the archive holding its earlier turns, the agent it had, the
      agent it has now, and why (a tail call, a compaction, a client's
      request). Followed by the usual 'SessionUpdated' with the new head turn.
      -}
      SessionContinued SessionId (Maybe Text) (Maybe Text) ContinueReason
    | {- | A compaction, a tail call or a client's @continue@ was asked for
      and not done (a summary that failed or came back empty, a target that
      is gone): the run goes on in the frame it had.
      -}
      CompactionSkipped Text
    | {- | The session's sandbox changed (@todos/session-sandbox.md@ §10): the
      event's name after @sandbox.@ (@started@, @snapshotted@, @stopped@,
      @removed@, @failed@) and its fields, which always hold the sandbox
      host id (@host@).
      -}
      SandboxChanged Text Aeson.Object
    | {- | The session's budget did something a client should know
      (@todos/buckette-integration.md@ §4.4): the event's name after
      @budget.@ (@refused@: a run was stopped or paused by the budget, with
      @reason@, @message@ and, for @ask@, @needs_decision@; @decision@: a
      decision was taken) and its fields.
      -}
      BudgetEvent Text Aeson.Object
    | {- | Mail was dropped unread: an operator cancelled it or purged the
      mailbox (@DELETE \/v1\/sessions\/:id\/mail@). The session the mail was
      for, the mail's id, its sequence number, its sender, why
      (@cancelled@ or @purged@) and who dropped it (the owner, when known).
      Emitted on the recipient's stream, and on the sender's when the sender
      is another session, so the sender can see its mail was not delivered.
      -}
      MailDropped SessionId MessageId Int Sender Text (Maybe Text)
    deriving (Show, Eq)

instance Aeson.ToJSON Event where
    toJSON ev = withFields (Aeson.object (bodyPairs ev.evBody)) extra
      where
        extra =
            ["kind" .= eventKind ev.evBody, "seq" .= ev.evSeq]
                <> ["session_id" .= sid | Just sid <- [ev.evSession]]
                <> ["owner" .= o | Just o <- [ev.evOwner]]

instance Aeson.FromJSON Event where
    parseJSON = Aeson.withObject "Event" $ \o -> do
        seq_ <- o .: "seq"
        sid <- o .:? "session_id"
        owner <- o .:? "owner"
        kind <- o .: "kind"
        body <- bodyFromKindAndObject kind o
        pure $ Event seq_ sid owner body

{- | Merge extra fields into a JSON object, the extra fields taking priority
over a same-named field the object already had (used for every event kind:
'SessionMeta' has its own @session_id@\/@owner@ fields, which agree with
'Event'\'s own in practice -- both name the same session -- but the
'Event'-level ones are authoritative).
-}
withFields :: Aeson.Value -> [Aeson.Pair] -> Aeson.Value
withFields (Aeson.Object o) pairs = Aeson.Object (KeyMap.fromList pairs <> o)
withFields other _ = other

bodyPairs :: EventBody -> [Aeson.Pair]
bodyPairs = \case
    RunStarted mode -> ["mode" .= mode]
    SessionUpdated meta turn -> metaPairs meta <> ["head_turn" .= turn]
    CallsDeferred calls -> ["calls" .= calls]
    RunStopped status -> ["status" .= status]
    SessionFailed msg cause -> ["message" .= msg] <> failureCausePairs cause
    TextDelta text -> ["text" .= text]
    ToolCallStarted callId toolName -> ["tool_call_id" .= callId, "tool" .= toolName]
    ToolCallCompleted callId toolName ok -> ["tool_call_id" .= callId, "tool" .= toolName, "succeeded" .= ok]
    -- 'evSession' (the top-level "session_id") is the *parent* -- the
    -- session a 'OneSession' subscriber actually watches, per
    -- 'System.Agents.Host.Runner.matchesScope' -- so the child gets its
    -- own key here rather than colliding with it.
    SubcallStarted parent child slug depth ->
        ["parent_session_id" .= parent, "child_session_id" .= child, "agent" .= slug, "depth" .= depth]
    SubcallCompleted child result -> ["child_session_id" .= child, "result" .= result]
    SubcallFailed child msg -> ["child_session_id" .= child, "message" .= msg]
    ToolCallProgressed activity -> activityPairs activity
    SessionCreated meta -> metaPairs meta
    SessionDeleted sid -> ["session_id" .= sid]
    HookFailed msg -> ["message" .= msg]
    SessionContinued archive fromAgent toAgent reason ->
        ["archive" .= archive, "from_agent" .= fromAgent, "to_agent" .= toAgent, "reason" .= reason]
    CompactionSkipped msg -> ["message" .= msg]
    SandboxChanged _ fields -> [(k, v) | (k, v) <- KeyMap.toList fields]
    BudgetEvent _ fields -> [(k, v) | (k, v) <- KeyMap.toList fields]
    MailDropped to mid n from reason by ->
        ["to_session_id" .= to, "mail_id" .= mid, "mail_seq" .= n, "from" .= from, "reason" .= reason, "by" .= by]
  where
    metaPairs meta = case Aeson.toJSON meta of
        Aeson.Object o -> KeyMap.toList o
        _ -> []
    activityPairs activity = case Aeson.toJSON activity of
        Aeson.Object o -> KeyMap.toList o
        _ -> []

bodyFromKindAndObject :: Text -> Aeson.Object -> Aeson.Parser EventBody
bodyFromKindAndObject kind o = case kind of
    "run.started" -> RunStarted <$> o .: "mode"
    "session.updated" -> SessionUpdated <$> Aeson.parseJSON (Aeson.Object o) <*> o .:? "head_turn"
    "calls.deferred" -> CallsDeferred <$> o .: "calls"
    "run.stopped" -> RunStopped <$> o .: "status"
    "session.failed" -> SessionFailed <$> o .: "message" <*> parseFailureCause o
    "text.delta" -> TextDelta <$> o .: "text"
    "tool.started" -> ToolCallStarted <$> o .: "tool_call_id" <*> o .: "tool"
    "tool.completed" -> ToolCallCompleted <$> o .: "tool_call_id" <*> o .: "tool" <*> o .: "succeeded"
    "subcall.started" -> SubcallStarted <$> o .: "parent_session_id" <*> o .: "child_session_id" <*> o .: "agent" <*> o .: "depth"
    "subcall.completed" -> SubcallCompleted <$> o .: "child_session_id" <*> o .:? "result"
    "subcall.failed" -> SubcallFailed <$> o .: "child_session_id" <*> o .: "message"
    "tool.progressed" -> ToolCallProgressed <$> Aeson.parseJSON (Aeson.Object o)
    "session.created" -> SessionCreated <$> Aeson.parseJSON (Aeson.Object o)
    "session.deleted" -> SessionDeleted <$> o .: "session_id"
    "hook.failed" -> HookFailed <$> o .: "message"
    "session.continued" -> SessionContinued <$> o .: "archive" <*> o .:? "from_agent" <*> o .:? "to_agent" <*> o .: "reason"
    "compaction.skipped" -> CompactionSkipped <$> o .: "message"
    "mail.dropped" -> MailDropped <$> o .: "to_session_id" <*> o .: "mail_id" <*> o .: "mail_seq" <*> o .: "from" <*> o .: "reason" <*> o .:? "by"
    _ | Just k <- Text.stripPrefix "sandbox." kind -> pure (SandboxChanged k (KeyMap.filterWithKey (\key _ -> key `notElem` ["kind", "seq", "session_id", "owner"]) o))
    _ | Just k <- Text.stripPrefix "budget." kind -> pure (BudgetEvent k (KeyMap.filterWithKey (\key _ -> key `notElem` ["kind", "seq", "session_id", "owner"]) o))
    other -> fail ("unknown event kind: " <> Text.unpack other)

-------------------------------------------------------------------------------
-- RunMode
-------------------------------------------------------------------------------

-- | How far a run goes.
data RunMode
    = -- | One step, e.g. one LLM call or one batch of tool calls.
      StepOnce
    | -- | Until the LLM answers, or only deferred calls remain.
      UntilBlocked
    deriving (Show, Eq)

runModeText :: RunMode -> Text
runModeText = \case
    StepOnce -> "step"
    UntilBlocked -> "until_blocked"

runModeFromText :: Text -> Maybe RunMode
runModeFromText = \case
    "step" -> Just StepOnce
    "until_blocked" -> Just UntilBlocked
    _ -> Nothing

instance Aeson.ToJSON RunMode where
    toJSON = Aeson.String . runModeText

instance Aeson.FromJSON RunMode where
    parseJSON = Aeson.withText "RunMode" $ \txt ->
        maybe (fail ("run mode must be \"step\" or \"until_blocked\": " <> Text.unpack txt)) pure (runModeFromText txt)

-------------------------------------------------------------------------------
-- NewMessage
-------------------------------------------------------------------------------

-- | A user message.
data NewMessage = NewMessage
    { nmText :: Text
    , nmMedia :: [MediaAttachment]
    , nmInterrupt :: Bool
    {- ^ Post this as 'Interrupt'-priority mail rather than 'Normal'
    (@todos/session-mailbox.md@ R3a\/R4): a running session's attached tool
    calls are detached and, if @interruptCompletions@ is on, an in-flight
    LLM completion is cancelled, either way asked again with this message
    folded in. Only meaningful for 'acceptAsMail' (a busy session); ignored
    on the idle path, where there is nothing to interrupt.
    -}
    }
    deriving (Show, Eq)

{- | @{prompt, media: [{mime, base64, filename?}], interrupt}@ -- the wire
shape @POST .../messages@ and @POST /v1/sessions@ already used. Note this
is not 'MediaAttachment'\'s own JSON (@mimeType@\/@base64Data@, used when a
'MediaAttachment' is nested in a stored 'Turn'): the request body has
always spelled it @mime@\/@base64@, so the field names here are kept
distinct on purpose.
-}
instance Aeson.ToJSON NewMessage where
    toJSON m =
        Aeson.object
            [ "prompt" .= m.nmText
            , "media" .= map mediaToJSON m.nmMedia
            , "interrupt" .= m.nmInterrupt
            ]

instance Aeson.FromJSON NewMessage where
    parseJSON = Aeson.withObject "NewMessage" $ \o ->
        NewMessage
            <$> o .: "prompt"
            <*> (maybe (pure []) (mapM mediaFromJSON) =<< o .:? "media")
            <*> (maybe (pure False) pure =<< o .:? "interrupt")

mediaToJSON :: MediaAttachment -> Aeson.Value
mediaToJSON m =
    Aeson.object $
        ["mime" .= m.mediaMimeType, "base64" .= m.mediaBase64Data]
            <> ["filename" .= fname | Just fname <- [m.mediaFilename]]

mediaFromJSON :: Aeson.Value -> Aeson.Parser MediaAttachment
mediaFromJSON = Aeson.withObject "media" $ \m ->
    MediaAttachment <$> m .: "mime" <*> m .: "base64" <*> m .:? "filename"

-------------------------------------------------------------------------------
-- RunnerError
-------------------------------------------------------------------------------

data RunnerError
    = UnknownAgent Text
    | UnknownSession SessionId
    | UnknownToken ContinuationToken
    | TokenAlreadyCompleted ContinuationToken
    | -- | A run owns the session (on delete: a session of the tree, or an ancestor).
      RunInProgress SessionId
    | NoActiveRun SessionId
    | NotAcceptingMessages SessionId SessionStatus
    | Conflict VersionConflict
    | -- | Supplied parameter names the agent does not declare.
      UnknownParams [ParamName]
    | -- | Supplied parameter names that are process-scope, or pinned by the operator.
      ForbiddenParams [ParamName]
    | -- | Supplied values for @secret@ parameters that are not JSON strings.
      InvalidParams [ParamName]
    | -- | Required parameters still unbound once caller-supplied values are merged in.
      MissingRequiredParams [ParamName]
    | {- | Parameters the agent's @.tramaj@ template reads, with no value from
      the operator and none in the request's @template_params@.
      -}
      TemplateParamsRequired [ParamName]
    | -- | @template_params@ names the agent's template does not ask for.
      UnknownTemplateParams [ParamName]
    | -- | The agent's template did not load with the values given, and why.
      TemplateFailed Text
    | -- | The session's mailbox refused the message (full, per 'mailboxMaxUnread').
      MailboxRejected SessionId
    | {- | Tools declared for one session (@POST \/v1\/sessions@ @tools@)
      whose names the agent already has, or that are declared twice.
      -}
      ToolNameClash [Text]
    | {- | 'forkSession' (G6): the turn index does not name a turn of this
      session. The sketch in @todos/os-as-standalone-server.md@ Design §1
      spells this as a @TurnId@, but 'Turn' carries no id of its own --
      only 'Session.turnId' does, and that names the latest turn, not a
      historical one. 'forkSession' addresses a turn the same way the
      TUI's own @handleForkAtTurn@ does: a 0-based index into 'turns'
      (newest first), which this carries instead.
      -}
      UnknownTurn SessionId Int
    | {- | The session's narrowing is lost: a helper's secret part went with
      the process that held it (@todos/helper-call-modes.md@ §4.6), or what
      is stored cannot be read. It does not run again, rather than run wider.
      -}
      NarrowingLost SessionId
    | -- | @narrow@ for an agent whose file does not set @sessionNarrowing@.
      NarrowingNotAllowed Text
    | -- | Names in @narrow.without_tools@ that are no tool of the agent, its helpers or the session.
      UnknownTools [Text]
    | -- | A @narrow@ over its size limits, with the reason.
      InvalidNarrow Text
    | {- | The session is an archive (@todos/helper-call-modes.md@ §5.4): the
      turns a tail call or a compaction replaced. It is read-only; fork it
      to get a session that runs.
      -}
      SessionArchived SessionId
    | -- | A @continue@ request that cannot be done, with the reason.
      ContinueRefused Text
    | {- | The session's sandbox (@todos/session-sandbox.md@ §8) could not be
      started or restored (@sandbox_failed@), or lives on another host
      (@sandbox_elsewhere@): the code and the message. Fail closed: the run
      does not happen on the host instead.
      -}
      SandboxUnavailable Text Text
    | {- | The session was created with its first message, but its run did not
      start, and why: the session is there, and can be resumed or deleted.
      -}
      CreatedNotRunning SessionId RunnerError
    | {- | The agent would call its model at another address (second) than
      the session expects (first, "System.Agents.ExpectedAddress"): nothing
      was sent to either. Neither holds credentials.
      -}
      ModelAddressMismatch Text Text
    | {- | The budget a request brings cannot be used, or the session's lacks
      its key: the code (@budget_not_accepted@, @budget_address_refused@,
      @invalid_budget@, @budget_fixed@, @budget_key_required@) and the message.
      -}
      SessionBudgetRefused Text Text
    | -- | A budget decision for a process without buckette configuration.
      BudgetNotConfigured SessionId
    | -- | No pending (unread) mail with this id in the session's mailbox.
      UnknownMail SessionId MessageId
    | {- | A 'RunnerClient' helper ('System.Agents.Host.Client') got a
      'Reply' of the wrong shape for the 'Command' it sent -- a bug in the
      dispatch table ('inProcessClient'\/a future @httpClient@), not
      something a caller can provoke.
      -}
      UnexpectedReply
    | {- | A remote 'RunnerClient' (@System.Agents.Host.Client.Http@) could
      not get an answer: the connection failed, the server answered
      something that does not decode, or with an error that is not a
      runner error (@unauthorized@, @forbidden@, @bad_request@, ...). The
      text says which. Never produced by the runner itself.
      -}
      TransportError Text
    deriving (Show, Eq)

-- | The @error@ code an HTTP answer gives for a 'RunnerError' (matches
-- @AgentsServer.Api.fromRunnerError@'s codes exactly).
runnerErrorCode :: RunnerError -> Text
runnerErrorCode = \case
    UnknownAgent _ -> "unknown_agent"
    UnknownSession _ -> "unknown_session"
    UnknownToken _ -> "unknown_token"
    TokenAlreadyCompleted _ -> "token_already_completed"
    RunInProgress _ -> "run_in_progress"
    NoActiveRun _ -> "no_active_run"
    NotAcceptingMessages{} -> "not_accepting_messages"
    Conflict _ -> "conflict"
    UnknownParams _ -> "unknown_params"
    ForbiddenParams _ -> "forbidden_params"
    InvalidParams _ -> "invalid_params"
    MissingRequiredParams _ -> "params_required"
    TemplateParamsRequired _ -> "template_params_required"
    UnknownTemplateParams _ -> "unknown_template_params"
    TemplateFailed _ -> "template_failed"
    MailboxRejected _ -> "mailbox_full"
    ToolNameClash _ -> "tool_name_clash"
    UnknownTurn{} -> "unknown_turn"
    NarrowingLost _ -> "narrowing_lost"
    NarrowingNotAllowed _ -> "narrowing_not_allowed"
    UnknownTools _ -> "unknown_tools"
    InvalidNarrow _ -> "invalid_narrow"
    SessionArchived _ -> "archived"
    ContinueRefused _ -> "continue_refused"
    SandboxUnavailable code _ -> code
    CreatedNotRunning _ why -> runnerErrorCode why
    ModelAddressMismatch{} -> "model_address_mismatch"
    SessionBudgetRefused code _ -> code
    BudgetNotConfigured _ -> "budget_not_configured"
    UnknownMail{} -> "unknown_mail"
    UnexpectedReply -> "unexpected_reply"
    TransportError _ -> "transport_error"

-- | The human-readable @message@ an HTTP answer gives for a 'RunnerError'.
runnerErrorMessage :: RunnerError -> Text
runnerErrorMessage = \case
    UnknownAgent slug -> "no agent named " <> slug
    UnknownSession sid -> "no session " <> showId sid
    UnknownToken _ -> "no pending call has this continuation token"
    TokenAlreadyCompleted _ -> "this call already has a result, or is not waited for any more"
    RunInProgress sid -> "a run is active on session " <> showId sid
    NoActiveRun sid -> "no run is active on session " <> showId sid
    NotAcceptingMessages _ status -> "the session is " <> sessionStatusText status <> ", not idle" <> if status `elem` [StatusFailed, StatusReady, StatusPaused] then "; resume it first" else ""
    Conflict _ -> "the session was modified by another writer; retry"
    UnknownParams names -> "unknown parameter(s): " <> Text.intercalate ", " names
    ForbiddenParams names -> "process-scope or pinned parameter(s) cannot be set here: " <> Text.intercalate ", " names
    InvalidParams names -> "secret parameter(s) must be given as strings (an LLM key: 8 to 4096 visible ASCII characters, no quotes): " <> Text.intercalate ", " names
    MissingRequiredParams names -> "required parameter(s) not bound: " <> Text.intercalate ", " names <> " (a secret one is kept in the server's memory only: after a restart, a long idle time or a fork, send it again in \"params\")"
    TemplateParamsRequired names -> "the agent's template needs a value for: " <> Text.intercalate ", " names <> " (template_params)"
    UnknownTemplateParams names -> "the agent's template does not ask for: " <> Text.intercalate ", " names
    TemplateFailed why -> "the agent's template did not load with these values: " <> why
    MailboxRejected sid -> "session " <> showId sid <> " has too much unread mail; try again later, or cancel or purge its pending mail"
    ToolNameClash names -> "session tool name(s) already taken by the agent's tools, or declared twice: " <> Text.intercalate ", " names
    UnknownTurn sid idx -> "session " <> showId sid <> " has no turn at index " <> Text.pack (show idx)
    NarrowingLost sid ->
        "session " <> showId sid <> " has lost its narrowing (a helper's secret bindings are lost in a restart; a stored narrowing may be unreadable), so it does not run again: call the helper again, or start a new session"
    NarrowingNotAllowed slug -> "the agent " <> slug <> " does not allow \"narrow\": its file has to set \"sessionNarrowing\": true"
    UnknownTools names -> "narrow.without_tools names no tool of the agent, its helpers or this session: " <> Text.intercalate ", " names
    InvalidNarrow why -> why
    SessionArchived sid ->
        "session " <> showId sid <> " is an archive (the turns a tail call or a compaction replaced): it is read-only, fork it to continue from it"
    ContinueRefused why -> why
    SandboxUnavailable _ msg -> msg
    CreatedNotRunning sid why ->
        runnerErrorMessage why <> ". The session " <> showUuid sid <> " was created, and its message waits: resume it later (POST /v1/sessions/" <> showUuid sid <> "/resume) rather than create another, or delete it"
    ModelAddressMismatch expected actual -> addressRefusalMessage (AddressRefusal expected actual)
    SessionBudgetRefused _ msg -> msg
    BudgetNotConfigured sid -> "session " <> showId sid <> ": this server has no buckette configuration, so there is no budget to decide about"
    UnknownMail sid (MessageId mid) -> "session " <> showId sid <> " has no pending mail " <> UUID.toText mid <> " to drop (already read or dropped; control mail and finished calls are never dropped)"
    UnexpectedReply -> "the runner answered with a reply of the wrong shape for this command"
    TransportError msg -> msg
  where
    showId = Text.pack . show
    showUuid (SessionId uuid) = UUID.toText uuid

{- | @{error, message}@, exactly what @errorResponse@ used to build by hand.
'Aeson.FromJSON' is necessarily lossy: a caller decoding a server's error
answer gets the code and message back, but not the original structured
payload (a 'SessionId', a 'VersionConflict', a parameter list) -- only the
message says what it was. Every reconstructed value uses an empty\/dummy
payload of the right shape; compare by 'runnerErrorCode', not '(==)', after
a round trip.
-}
instance Aeson.ToJSON RunnerError where
    toJSON e = Aeson.object $ ["error" .= runnerErrorCode e, "message" .= runnerErrorMessage e] <> ["session_id" .= sid | CreatedNotRunning sid _ <- [e]] <> mismatch e
      where
        mismatch = \case
            ModelAddressMismatch expected actual -> ["expected" .= expected, "actual" .= actual]
            CreatedNotRunning _ why -> mismatch why
            _ -> []

instance Aeson.FromJSON RunnerError where
    parseJSON = Aeson.withObject "RunnerError" $ \o -> do
        code <- o .: "error"
        msg <- o .: "message"
        case code of
            "model_address_mismatch" -> ModelAddressMismatch <$> o .: "expected" <*> o .: "actual"
            _ -> pure $ runnerErrorFromCode code msg

-- | Reconstruct a placeholder 'RunnerError' from an @{error, message}@ pair.
runnerErrorFromCode :: Text -> Text -> RunnerError
runnerErrorFromCode code msg = fromMaybe (UnknownAgent msg) (runnerErrorFromKnownCode code msg)

{- | Like 'runnerErrorFromCode', but 'Nothing' for a code that is not a
'RunnerError' code at all (@unauthorized@, @bad_request@, ...), which a
remote client reports as 'TransportError' rather than guessing.
-}
runnerErrorFromKnownCode :: Text -> Text -> Maybe RunnerError
runnerErrorFromKnownCode code msg = case code of
    "unknown_agent" -> Just (UnknownAgent msg)
    "unknown_session" -> Just (UnknownSession placeholderSessionId)
    "unknown_token" -> Just (UnknownToken placeholderToken)
    "token_already_completed" -> Just (TokenAlreadyCompleted placeholderToken)
    "run_in_progress" -> Just (RunInProgress placeholderSessionId)
    "no_active_run" -> Just (NoActiveRun placeholderSessionId)
    "not_accepting_messages" -> Just (NotAcceptingMessages placeholderSessionId (fromMaybe placeholderStatus statusSaid))
    "conflict" -> Just (Conflict (VersionConflict placeholderSessionId 0 0))
    "unknown_params" -> Just (UnknownParams [])
    "forbidden_params" -> Just (ForbiddenParams [])
    "invalid_params" -> Just (InvalidParams [])
    "params_required" -> Just (MissingRequiredParams [])
    "template_params_required" -> Just (TemplateParamsRequired [])
    "unknown_template_params" -> Just (UnknownTemplateParams [])
    "template_failed" -> Just (TemplateFailed msg)
    "mailbox_full" -> Just (MailboxRejected placeholderSessionId)
    "tool_name_clash" -> Just (ToolNameClash [])
    "unknown_turn" -> Just (UnknownTurn placeholderSessionId 0)
    "narrowing_lost" -> Just (NarrowingLost placeholderSessionId)
    "narrowing_not_allowed" -> Just (NarrowingNotAllowed "")
    "unknown_tools" -> Just (UnknownTools [])
    "invalid_narrow" -> Just (InvalidNarrow "")
    "archived" -> Just (SessionArchived placeholderSessionId)
    "continue_refused" -> Just (ContinueRefused msg)
    "sandbox_failed" -> Just (SandboxUnavailable code msg)
    "sandbox_elsewhere" -> Just (SandboxUnavailable code msg)
    "sandbox_recover_refused" -> Just (SandboxUnavailable code msg)
    "no_sandbox" -> Just (SandboxUnavailable code msg)
    "agent_without_sandbox" -> Just (SandboxUnavailable code msg)
    "source_without_sandbox" -> Just (SandboxUnavailable code msg)
    "source_sandbox_gone" -> Just (SandboxUnavailable code msg)
    "sandbox_mismatch" -> Just (SandboxUnavailable code msg)
    "sandbox_not_running" -> Just (SandboxUnavailable code msg)
    "sandbox_file_not_found" -> Just (SandboxUnavailable code msg)
    "sandbox_file_wrong_kind" -> Just (SandboxUnavailable code msg)
    "sandbox_file_denied" -> Just (SandboxUnavailable code msg)
    "sandbox_file_too_large" -> Just (SandboxUnavailable code msg)
    "model_address_mismatch" -> Just (ModelAddressMismatch "" "")
    "budget_not_accepted" -> Just (SessionBudgetRefused code msg)
    "budget_address_refused" -> Just (SessionBudgetRefused code msg)
    "invalid_budget" -> Just (SessionBudgetRefused code msg)
    "budget_fixed" -> Just (SessionBudgetRefused code msg)
    "budget_key_required" -> Just (SessionBudgetRefused code msg)
    "budget_not_configured" -> Just (BudgetNotConfigured placeholderSessionId)
    "unknown_mail" -> Just (UnknownMail placeholderSessionId (MessageId UUID.nil))
    "unexpected_reply" -> Just UnexpectedReply
    "transport_error" -> Just (TransportError msg)
    _ -> Nothing
  where
    placeholderSessionId = SessionId UUID.nil
    placeholderToken = ContinuationToken UUID.nil
    placeholderStatus = StatusFailed
    -- 'runnerErrorMessage' names it: "the session is ready, not idle".
    statusSaid = parseSessionStatus . Text.takeWhile (/= ',') =<< Text.stripPrefix "the session is " msg

-------------------------------------------------------------------------------
-- Deletion
-------------------------------------------------------------------------------

{- | How to delete a session. 'DeleteCancellingRuns' is 'DeleteForReal' that
first cancels the runs of the detached helpers below the session instead of
refusing because of them (@todos/helper-call-modes.md@ §4.6,
@cancel_running@).
-}
data DeleteMode = DryRun | DeleteForReal | DeleteCancellingRuns
    deriving (Show, Eq)

instance Aeson.ToJSON DeleteMode where
    toJSON DryRun = Aeson.String "dry_run"
    toJSON DeleteForReal = Aeson.String "delete"
    toJSON DeleteCancellingRuns = Aeson.String "delete_cancel_running"

instance Aeson.FromJSON DeleteMode where
    parseJSON = Aeson.withText "DeleteMode" $ \case
        "dry_run" -> pure DryRun
        "delete" -> pure DeleteForReal
        "delete_cancel_running" -> pure DeleteCancellingRuns
        other -> fail ("unknown delete mode: " <> Text.unpack other)

data DeletionPlan = DeletionPlan
    { dpSessions :: [SessionId]
    -- ^ The session and all its descendants, deepest first.
    , dpContinuations :: Int
    -- ^ Continuation rows removed, or that would be.
    , dpDryRun :: Bool
    , dpSandboxInstances :: Int
    -- ^ Session sandbox instances removed, or that would be.
    , dpSandboxSnapshots :: Int
    -- ^ Session sandbox snapshots dropped, or that would be.
    }
    deriving (Show, Eq)

instance Aeson.ToJSON DeletionPlan where
    toJSON p =
        Aeson.object
            [ "sessions" .= p.dpSessions
            , "continuations" .= p.dpContinuations
            , "dry_run" .= p.dpDryRun
            , "sandbox_instances" .= p.dpSandboxInstances
            , "sandbox_snapshots" .= p.dpSandboxSnapshots
            ]

instance Aeson.FromJSON DeletionPlan where
    parseJSON = Aeson.withObject "DeletionPlan" $ \o ->
        DeletionPlan
            <$> o .: "sessions"
            <*> o .: "continuations"
            <*> o .: "dry_run"
            <*> (fromMaybe 0 <$> o .:? "sandbox_instances")
            <*> (fromMaybe 0 <$> o .:? "sandbox_snapshots")

-------------------------------------------------------------------------------
-- Subscriptions
-------------------------------------------------------------------------------

-- | What a subscriber sees.
data SubscribeScope
    = -- | Events of one session.
      OneSession SessionId
    | -- | Events of every session of one owner (or ownerless sessions, when 'Nothing').
      Owner (Maybe Text)
    | -- | Every session's events, server-wide.
      AllSessions
    deriving (Show, Eq)

instance Aeson.ToJSON SubscribeScope where
    toJSON = \case
        OneSession sid -> Aeson.object ["scope" .= ("one_session" :: Text), "session_id" .= sid]
        Owner o -> Aeson.object ["scope" .= ("owner" :: Text), "owner" .= o]
        AllSessions -> Aeson.object ["scope" .= ("all" :: Text)]

instance Aeson.FromJSON SubscribeScope where
    parseJSON = Aeson.withObject "SubscribeScope" $ \o -> do
        scope <- o .: "scope"
        case (scope :: Text) of
            "one_session" -> OneSession <$> o .: "session_id"
            "owner" -> Owner <$> o .:? "owner"
            "all" -> pure AllSessions
            other -> fail ("unknown subscribe scope: " <> Text.unpack other)

-------------------------------------------------------------------------------
-- Runner stats
-------------------------------------------------------------------------------

-- | A snapshot of a 'System.Agents.Host.Runner.SessionRunner''s load,
-- as @GET \/healthz@ and 'Stats' report it.
data RunnerStats = RunnerStats
    { rsLiveSessions :: Int
    , rsActiveRuns :: Int
    , rsSandboxes :: Maybe SandboxTotals
    -- ^ With @--session-sandbox@: this host's sandboxes and the limits in force.
    }
    deriving (Show, Eq)

instance Aeson.ToJSON RunnerStats where
    toJSON s = Aeson.object (["live_sessions" .= s.rsLiveSessions, "active_runs" .= s.rsActiveRuns] <> ["sandboxes" .= t | Just t <- [s.rsSandboxes]])

instance Aeson.FromJSON RunnerStats where
    parseJSON = Aeson.withObject "RunnerStats" $ \o ->
        RunnerStats <$> o .: "live_sessions" <*> o .: "active_runs" <*> o .:? "sandboxes"

{- | The session sandboxes of this host (@todos/session-sandbox.md@ §6.4):
what runs and what snapshots use, next to the operator's limits and
defaults (an agent file may set its own @keep@, age limit and idle time).
-}
data SandboxTotals = SandboxTotals
    { sbtHost :: Text
    , sbtRunning :: Int
    , sbtMaxRunning :: Int
    , sbtSnapshots :: Int
    , sbtSnapshotBytes :: Integer
    , sbtDiskQuotaMb :: Maybe Int
    , sbtDiskQuotaUsedBytes :: Maybe Integer
    -- ^ What counts against the quota, when there is one: what the snapshots add to their images.
    , sbtDiskMb :: Maybe Int
    -- ^ What one session may write in its container.
    , sbtKeep :: Int
    , sbtSnapshotMaxAgeSeconds :: Maybe Int
    , sbtIdleSeconds :: Int
    }
    deriving (Show, Eq)

instance Aeson.ToJSON SandboxTotals where
    toJSON t =
        Aeson.object
            [ "host" .= t.sbtHost
            , "running" .= t.sbtRunning
            , "max_running" .= t.sbtMaxRunning
            , "snapshots" .= t.sbtSnapshots
            , "snapshot_bytes" .= t.sbtSnapshotBytes
            , "disk_quota_mb" .= t.sbtDiskQuotaMb
            , "disk_quota_used_bytes" .= t.sbtDiskQuotaUsedBytes
            , "disk_mb" .= t.sbtDiskMb
            , "keep" .= t.sbtKeep
            , "snapshot_max_age_seconds" .= t.sbtSnapshotMaxAgeSeconds
            , "idle_seconds" .= t.sbtIdleSeconds
            ]

instance Aeson.FromJSON SandboxTotals where
    parseJSON = Aeson.withObject "SandboxTotals" $ \o ->
        SandboxTotals
            <$> o .: "host"
            <*> o .: "running"
            <*> o .: "max_running"
            <*> o .: "snapshots"
            <*> o .: "snapshot_bytes"
            <*> o .:? "disk_quota_mb"
            <*> o .:? "disk_quota_used_bytes"
            <*> o .:? "disk_mb"
            <*> o .: "keep"
            <*> o .:? "snapshot_max_age_seconds"
            <*> o .: "idle_seconds"

-------------------------------------------------------------------------------
-- Agent descriptors (G6)
-------------------------------------------------------------------------------

{- | One declared parameter of an agent, as the Agents tab and @GET
\/v1\/agents@ show it: never the value (a secret must not leak), only
whether the process already has one bound and whether a client could
override it.
-}
data AgentParameter = AgentParameter
    { apName :: ParamName
    , apDescription :: Maybe Text
    , apSecret :: Bool
    , apScope :: ParamScope
    , apRequired :: Bool
    , apBound :: Bool
    , apPinned :: Bool
    , apType :: Maybe Text
    -- ^ What its value may be: @string@ or @any@ (JSON). 'Nothing' from an older server.
    , apDefault :: Maybe Text
    -- ^ The default written in the agent's file, never that of a secret or one read from elsewhere.
    }
    deriving (Show, Eq)

instance Aeson.ToJSON AgentParameter where
    toJSON p =
        Aeson.object $
            [ "name" .= p.apName
            , "secret" .= p.apSecret
            , "scope" .= p.apScope
            , "required" .= p.apRequired
            , "bound" .= p.apBound
            , "pinned" .= p.apPinned
            ]
                <> ["description" .= d | Just d <- [p.apDescription]]
                <> ["type" .= t | Just t <- [p.apType]]
                <> ["default" .= d | Just d <- [p.apDefault]]

instance Aeson.FromJSON AgentParameter where
    parseJSON = Aeson.withObject "AgentParameter" $ \o ->
        AgentParameter
            <$> o .: "name"
            <*> o .:? "description"
            <*> o .: "secret"
            <*> o .: "scope"
            <*> o .: "required"
            <*> o .: "bound"
            <*> o .: "pinned"
            <*> o .:? "type"
            <*> o .:? "default"

{- | One tool an agent's node currently registers, with the activation the
Agents tab renders as @[A]@\/@[D:group]@\/@[a]@ (Widgets.hs):
'Nothing' is the "no override" default (rendered @[a]@), @Just
'System.Agents.Tools.Activation.AlwaysActivated'@ is @[A]@, and @Just
('System.Agents.Tools.Activation.OnDemandActivated' g)@ is @[D:g]@.
Reusing 'Activation' (rather than a fresh sum type) keeps this in sync
with the toolbox configs that set it.
-}
data ToolDescriptor = ToolDescriptor
    { tdName :: Text
    , tdDescription :: Text
    , tdActivation :: Maybe Activation
    , tdSource :: Maybe ToolSourceInfo
    -- ^ 'Nothing' from an older server.
    }
    deriving (Show, Eq)

{- | Where a tool comes from, as the tool lists say it: a kind (@bash@,
@mcp@, @helper@, ...) and, when there is one, the toolbox, server, script or
helper.
-}
data ToolSourceInfo = ToolSourceInfo
    { tsKind :: Text
    , tsName :: Maybe Text
    }
    deriving (Show, Eq)

instance Aeson.ToJSON ToolSourceInfo where
    toJSON s = Aeson.object ["kind" .= s.tsKind, "name" .= s.tsName]

instance Aeson.FromJSON ToolSourceInfo where
    parseJSON = Aeson.withObject "ToolSource" $ \o -> ToolSourceInfo <$> o .: "kind" <*> o .:? "name"

instance Aeson.ToJSON ToolDescriptor where
    toJSON t =
        Aeson.object $
            [ "name" .= t.tdName
            , "description" .= t.tdDescription
            , "activation" .= t.tdActivation
            ]
                <> ["source" .= s | Just s <- [t.tdSource]]

instance Aeson.FromJSON ToolDescriptor where
    parseJSON = Aeson.withObject "ToolDescriptor" $ \o ->
        ToolDescriptor
            <$> o .: "name"
            <*> o .: "description"
            <*> o .:? "activation"
            <*> o .:? "source"

{- | A root agent, as the Agents tab (G6, the "agent details" gap row) and
@GET \/v1\/agents@\/@GET \/v1\/agents\/:slug@ need it: everything
'System.Agents.AgentTree.OSAgentNode' currently only exposes live, in
this process's memory, made serializable. A superset of the old
@AgentBody@ (@examples\/agents-server\/src\/AgentsServer\/Types.hs@): every
field that shape had is still here under the same name, plus 'adModel',
'adSystemPrompt' and 'adHelpers'. The one shape change is 'adTools':
formerly a bare list of tool names, now a list of 'ToolDescriptor' (name,
description, activation) -- nothing in the codebase (chat page, tests)
read the old shape, so this widens it rather than adding a parallel field.
-}
data AgentDescriptor = AgentDescriptor
    { adSlug :: Text
    , adDescription :: Text
    -- ^ What the agent announces about itself ('Base.announce').
    , adModel :: Text
    , adSystemPrompt :: [Text]
    , adSource :: Text
    -- ^ @file@ or @database@, exactly as the old @AgentBody.abSource@.
    , adTools :: [ToolDescriptor]
    , adParameters :: [AgentParameter]
    , adHelpers :: [Text]
    -- ^ Slugs of this node's sub-agents (helpers), if any.
    , adUpdatedAt :: Maybe UTCTime
    -- ^ 'Just' only for a @database@ agent.
    , adUpdatedBy :: Maybe Text
    -- ^ 'Just' only for a @database@ agent, when it has an owner.
    , adConfig :: Maybe Aeson.Value
    -- ^ The stored configuration, for a @database@ agent.
    , adTemplateParams :: [TemplateParam]
    {- ^ For an agent file that is a @.tramaj@ template reading parameters
    the operator did not supply: what a new session has to supply
    (@template_params@ on @POST \/v1\/sessions@). Empty for any other agent.
    Such an agent lists no tools or helpers: it is only loaded per session.
    -}
    , adLlmKey :: Maybe LlmKeyRequest
    -- ^ The LLM key a person has to type for a session, when the agent asks for one.
    , adModelAddress :: Maybe AgentAddresses
    -- ^ Where it calls its model, and its helpers theirs. 'Nothing' from an older server.
    }
    deriving (Show, Eq)

instance Aeson.ToJSON AgentDescriptor where
    toJSON a =
        Aeson.object $
            [ "slug" .= a.adSlug
            , "description" .= a.adDescription
            , "model" .= a.adModel
            , "system_prompt" .= a.adSystemPrompt
            , "source" .= a.adSource
            , "tools" .= a.adTools
            , "parameters" .= a.adParameters
            , "helpers" .= a.adHelpers
            ]
                <> ["updated_at" .= t | Just t <- [a.adUpdatedAt]]
                <> ["updated_by" .= t | Just t <- [a.adUpdatedBy]]
                <> ["config" .= c | Just c <- [a.adConfig]]
                <> ["template_parameters" .= a.adTemplateParams | not (null a.adTemplateParams)]
                <> ["llm_key" .= k | Just k <- [a.adLlmKey]]
                <> ["model_address" .= m | Just m <- [a.adModelAddress]]

instance Aeson.FromJSON AgentDescriptor where
    parseJSON = Aeson.withObject "AgentDescriptor" $ \o ->
        AgentDescriptor
            <$> o .: "slug"
            <*> o .: "description"
            <*> o .: "model"
            <*> o .: "system_prompt"
            <*> o .: "source"
            <*> o .: "tools"
            <*> o .: "parameters"
            <*> o .: "helpers"
            <*> o .:? "updated_at"
            <*> o .:? "updated_by"
            <*> o .:? "config"
            <*> (fromMaybe [] <$> o .:? "template_parameters")
            <*> o .:? "llm_key"
            <*> o .:? "model_address"

{- | What an agent with an @apiKeyParam@ asks for: the parameter to send the
key as, in @params@, and the endpoint it is used with. Never the key.
-}
data LlmKeyRequest = LlmKeyRequest
    { lkParam :: ParamName
    , lkEndpoint :: Text
    }
    deriving (Show, Eq)

instance Aeson.ToJSON LlmKeyRequest where
    toJSON k = Aeson.object ["param" .= k.lkParam, "endpoint" .= k.lkEndpoint]

instance Aeson.FromJSON LlmKeyRequest where
    parseJSON = Aeson.withObject "LlmKeyRequest" $ \o -> LlmKeyRequest <$> o .: "param" <*> o .: "endpoint"

-------------------------------------------------------------------------------
-- Commands and replies (Phase 3a)
-------------------------------------------------------------------------------

{- | What a client ('System.Agents.Host.Client.RunnerClient') asks the
runner to do. Mirrors "System.Agents.Host.Runner"'s public operations
field for field and argument for argument (so 'inProcessClient' is a
one-to-one dispatch table), plus 'ListAgents'\/'GetAgent' (G6). No
constructor carries an explicit owner for who is /calling/: that is the
client's own identity ('System.Agents.Host.Client.inProcessClient'\'s
first argument), not something a command can spoof. This differs from
the sketch in @todos/os-as-standalone-server.md@ Design §1 in a few
places the runner's actual signatures forced:

* 'ForkSession' carries a 0-based, newest-first turn index ('Maybe Int'),
  not a @TurnId@ -- see 'UnknownTurn'.
* 'SendMail' carries a 'Priority' and a 'MailBody', not the sketch's
  informal @MailBody@ shorthand.
* 'ListMail', 'ListSessions', 'GetSession', 'ListAgents', 'GetAgent' and
  'AwaitRun' are additions the sketch's prose called for but its type
  sketch omitted.
-}
data Command
    = -- | Parent (lineage only, G6), agent slug, first message (G2:
      -- 'Nothing' creates an idle session), run mode, and caller-supplied
      -- parameter values.
      CreateSession (Maybe SessionId) Text (Maybe NewMessage) (Maybe RunMode) (Map ParamName Aeson.Value)
    | -- | @spawn-session@: parent, helper slug, first message.
      SpawnSession SessionId Text NewMessage
    | PostMessage SessionId NewMessage (Maybe RunMode) (Map ParamName Aeson.Value)
    | Resume SessionId RunMode (Map ParamName Aeson.Value)
    | CompleteCall ContinuationToken UserToolResponse Bool (Map ParamName Aeson.Value)
    | CancelRun SessionId
    | CancelAttached SessionId
    | Pause SessionId
    | SendMail SessionId Priority MailBody
    | ListMail SessionId Bool
    | {- | Drop a session's pending mail unread: the one with this id, or
      all of it ('Nothing'). Answers the dropped envelopes ('RMail').
      -}
      DropMail SessionId (Maybe MessageId)
    | -- | Source session, turn index (newest-first, 'Nothing' = whole
      -- session), new agent slug ('Nothing' keeps the source's).
      ForkSession SessionId (Maybe Int) (Maybe Text)
    | {- | Continue a session in a new frame, in place
      (@todos/helper-call-modes.md@ §5.6, §6): with another agent, or
      compacted.
      -}
      ContinueSession SessionId ContinueParams
    | {- | A decision about a run the budget paused under @onRefused: ask@
      (@todos/buckette-integration.md@ §4.4).
      -}
      DecideBudget SessionId Decision
    | {- | What recovering the session's sandbox would do
      (@GET \/v1\/sessions\/:id\/sandbox\/recover@). Answers 'RJson'.
      -}
      SandboxRecoveryPlan SessionId
    | {- | Recover the session's sandbox: the choice (@keep@ or @discard@),
      and the run mode to resume the session in after, if any
      (@POST \/v1\/sessions\/:id\/sandbox\/recover@). Answers 'RJson'.
      -}
      RecoverSandbox SessionId Text (Maybe RunMode)
    | ListSessions SessionQuery
    | GetSession SessionId
    | ListAgents
    | GetAgent Text
    | DeleteSession SessionId DeleteMode
    | AwaitRun SessionId NominalDiffTime
    | Stats
    deriving (Show, Eq)

{- | What a 'ContinueSession' asks (@POST /v1/sessions/:id/continue@):
continue with 'cnAgent' (absent: the same agent) from 'cnPrompt', with
'cnParams' as session parameters; or, with 'cnCompact', replace the
conversation by a summary of it (then 'cnAgent' and 'cnPrompt' are not
used).
-}
data ContinueParams = ContinueParams
    { cnAgent :: Maybe Text
    , cnPrompt :: Maybe Text
    , cnParams :: Map ParamName Aeson.Value
    , cnCompact :: Bool
    }
    deriving (Show, Eq)

-- | The @cmd@ tag a 'Command' encodes and decodes by.
commandTag :: Command -> Text
commandTag = \case
    CreateSession{} -> "create_session"
    SpawnSession{} -> "spawn_session"
    PostMessage{} -> "post_message"
    Resume{} -> "resume"
    CompleteCall{} -> "complete_call"
    CancelRun{} -> "cancel_run"
    CancelAttached{} -> "cancel_attached"
    Pause{} -> "pause"
    SendMail{} -> "send_mail"
    ListMail{} -> "list_mail"
    DropMail{} -> "drop_mail"
    ForkSession{} -> "fork_session"
    ContinueSession{} -> "continue_session"
    DecideBudget{} -> "decide_budget"
    SandboxRecoveryPlan{} -> "sandbox_recovery_plan"
    RecoverSandbox{} -> "recover_sandbox"
    ListSessions{} -> "list_sessions"
    GetSession{} -> "get_session"
    ListAgents -> "list_agents"
    GetAgent{} -> "get_agent"
    DeleteSession{} -> "delete_session"
    AwaitRun{} -> "await_run"
    Stats -> "stats"

instance Aeson.ToJSON Command where
    toJSON cmd = withFields (Aeson.object (commandPairs cmd)) ["cmd" .= commandTag cmd]

commandPairs :: Command -> [Aeson.Pair]
commandPairs = \case
    CreateSession parent agent message mode params ->
        ["parent" .= parent, "agent" .= agent, "message" .= message, "run" .= mode, "params" .= params]
    SpawnSession parent agent message ->
        ["parent" .= parent, "agent" .= agent, "message" .= message]
    PostMessage sid message mode params ->
        ["session_id" .= sid, "message" .= message, "run" .= mode, "params" .= params]
    Resume sid mode params ->
        ["session_id" .= sid, "run" .= mode, "params" .= params]
    CompleteCall token result autoResume params ->
        ["token" .= token, "result" .= result, "resume" .= autoResume, "params" .= params]
    CancelRun sid -> ["session_id" .= sid]
    CancelAttached sid -> ["session_id" .= sid]
    Pause sid -> ["session_id" .= sid]
    SendMail sid priority body -> ["session_id" .= sid, "priority" .= priority, "body" .= body]
    ListMail sid unreadOnly -> ["session_id" .= sid, "unread" .= unreadOnly]
    DropMail sid mid -> ["session_id" .= sid, "mail_id" .= mid]
    ForkSession sid atTurn newAgent -> ["session_id" .= sid, "at_turn" .= atTurn, "agent" .= newAgent]
    ContinueSession sid params ->
        ["session_id" .= sid, "agent" .= params.cnAgent, "prompt" .= params.cnPrompt, "params" .= params.cnParams, "compact" .= params.cnCompact]
    DecideBudget sid decision -> ["session_id" .= sid, "decision" .= decision]
    SandboxRecoveryPlan sid -> ["session_id" .= sid]
    RecoverSandbox sid choice mode -> ["session_id" .= sid, "choice" .= choice, "resume" .= mode]
    ListSessions query -> ["query" .= query]
    GetSession sid -> ["session_id" .= sid]
    ListAgents -> []
    GetAgent slug -> ["agent" .= slug]
    DeleteSession sid mode -> ["session_id" .= sid, "mode" .= mode]
    AwaitRun sid limit -> ["session_id" .= sid, "timeout" .= limit]
    Stats -> []

instance Aeson.FromJSON Command where
    parseJSON = Aeson.withObject "Command" $ \o -> do
        tag <- o .: "cmd"
        case (tag :: Text) of
            "create_session" ->
                CreateSession <$> o .:? "parent" <*> o .: "agent" <*> o .:? "message" <*> o .:? "run" <*> paramsField o
            "spawn_session" -> SpawnSession <$> o .: "parent" <*> o .: "agent" <*> o .: "message"
            "post_message" -> PostMessage <$> o .: "session_id" <*> o .: "message" <*> o .:? "run" <*> paramsField o
            "resume" -> Resume <$> o .: "session_id" <*> o .: "run" <*> paramsField o
            "complete_call" -> CompleteCall <$> o .: "token" <*> o .: "result" <*> o .: "resume" <*> paramsField o
            "cancel_run" -> CancelRun <$> o .: "session_id"
            "cancel_attached" -> CancelAttached <$> o .: "session_id"
            "pause" -> Pause <$> o .: "session_id"
            "send_mail" -> SendMail <$> o .: "session_id" <*> o .: "priority" <*> o .: "body"
            "list_mail" -> ListMail <$> o .: "session_id" <*> o .: "unread"
            "drop_mail" -> DropMail <$> o .: "session_id" <*> o .:? "mail_id"
            "fork_session" -> ForkSession <$> o .: "session_id" <*> o .:? "at_turn" <*> o .:? "agent"
            "continue_session" ->
                ContinueSession
                    <$> o .: "session_id"
                    <*> (ContinueParams <$> o .:? "agent" <*> o .:? "prompt" <*> paramsField o <*> (maybe False id <$> o .:? "compact"))
            "decide_budget" -> DecideBudget <$> o .: "session_id" <*> o .: "decision"
            "sandbox_recovery_plan" -> SandboxRecoveryPlan <$> o .: "session_id"
            "recover_sandbox" -> RecoverSandbox <$> o .: "session_id" <*> o .: "choice" <*> o .:? "resume"
            "list_sessions" -> ListSessions <$> o .: "query"
            "get_session" -> GetSession <$> o .: "session_id"
            "list_agents" -> pure ListAgents
            "get_agent" -> GetAgent <$> o .: "agent"
            "delete_session" -> DeleteSession <$> o .: "session_id" <*> o .: "mode"
            "await_run" -> AwaitRun <$> o .: "session_id" <*> o .: "timeout"
            "stats" -> pure Stats
            other -> fail ("unknown command: " <> Text.unpack other)
      where
        paramsField o = maybe Map.empty id <$> o .:? "params"

{- | What a 'Command' answers with. 'inProcessClient' builds one of these
from every runner call's own return shape; 'System.Agents.Host.Client'\'s
typed helpers unwrap the one they expect, failing with
'UnexpectedReply' otherwise.
-}
data Reply
    = RSessionMeta SessionMeta
    | RSession Session SessionMeta
    | RSessions [SessionMeta]
    | RMail [Envelope]
    | RReceipt Receipt
    | RAgents [AgentDescriptor]
    | RAgent AgentDescriptor
    | RDeletion DeletionPlan
    | RUnit
    | RStats RunnerStats
    | -- | 'awaitRun': the latest metadata, and whether a run is still active.
      RAwait SessionMeta Bool
    | -- | A document the server answers as is (a sandbox recovery's plan or outcome).
      RJson Aeson.Value
    deriving (Show, Eq)

replyTag :: Reply -> Text
replyTag = \case
    RSessionMeta{} -> "session_meta"
    RSession{} -> "session"
    RSessions{} -> "sessions"
    RMail{} -> "mail"
    RReceipt{} -> "receipt"
    RAgents{} -> "agents"
    RAgent{} -> "agent"
    RDeletion{} -> "deletion"
    RUnit -> "unit"
    RStats{} -> "stats"
    RAwait{} -> "await"
    RJson{} -> "json"

instance Aeson.ToJSON Reply where
    toJSON reply = withFields (Aeson.object (replyPairs reply)) ["reply" .= replyTag reply]

replyPairs :: Reply -> [Aeson.Pair]
replyPairs = \case
    RSessionMeta meta -> ["session" .= meta]
    RSession sess meta -> ["turns" .= sess, "session" .= meta]
    RSessions metas -> ["sessions" .= metas]
    RMail envelopes -> ["mail" .= envelopes]
    RReceipt receipt -> ["receipt" .= receipt]
    RAgents agents -> ["agents" .= agents]
    RAgent agent -> ["agent" .= agent]
    RDeletion plan -> ["deletion" .= plan]
    RUnit -> []
    RStats stats -> ["stats" .= stats]
    RAwait meta active -> ["session" .= meta, "active" .= active]
    RJson v -> ["value" .= v]

instance Aeson.FromJSON Reply where
    parseJSON = Aeson.withObject "Reply" $ \o -> do
        tag <- o .: "reply"
        case (tag :: Text) of
            "session_meta" -> RSessionMeta <$> o .: "session"
            "session" -> RSession <$> o .: "turns" <*> o .: "session"
            "sessions" -> RSessions <$> o .: "sessions"
            "mail" -> RMail <$> o .: "mail"
            "receipt" -> RReceipt <$> o .: "receipt"
            "agents" -> RAgents <$> o .: "agents"
            "agent" -> RAgent <$> o .: "agent"
            "deletion" -> RDeletion <$> o .: "deletion"
            "unit" -> pure RUnit
            "stats" -> RStats <$> o .: "stats"
            "await" -> RAwait <$> o .: "session" <*> o .: "active"
            "json" -> RJson <$> o .: "value"
            other -> fail ("unknown reply: " <> Text.unpack other)
