{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Core types for the SystemToolbox module.

This module defines the fundamental types used by the system toolbox,
including trace events, query results, errors, and configuration.
-}
module System.Agents.Tools.SystemToolbox.Types (
    -- * Trace events
    Trace (..),

    -- * Configuration
    SessionIntrospectionConfig (..),
    AskingSession (..),
    LiveSession (..),
    defaultSessionIntrospectionConfig,
    ReadSessionParams (..),
    defaultReadSessionParams,

    -- * Tool descriptions
    ToolDescription (..),

    -- * Toolbox state
    Toolbox (..),

    -- * Query results
    QueryResult (..),
    AttachFileResult (..),

    -- * Async tool-call status
    GetToolCallStatusParams (..),
    ToolCallStatusResult (..),
    ListRunningToolCallsResult (..),
    RunningToolCallInfo (..),
    CancelToolCallParams (..),
    CancelToolCallResult (..),
    WaitParams (..),
    WaitResult (..),
    maxWaitSeconds,
    SendMessageParams (..),
    SendMessageResult (..),
    SendToToolCallParams (..),
    SendToToolCallResult (..),
    SpawnSessionParams (..),
    SpawnSessionResult (..),
    WatchSessionParams (..),
    WatchSessionResult (..),
    UnwatchSessionParams (..),
    UnwatchSessionResult (..),
    maxWatchesPerSession,

    -- * Query errors
    QueryError (..),
    queryErrorText,

    -- * Utilities
    formatExecutionTime,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, (.=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types ((.!=))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime)
import GHC.Generics (Generic)

import System.Agents.Tools.Arguments (invalidArguments, missingArgument, quoted)
import System.Agents.Base (
    ConversationId,
    SessionIntrospectionScope (..),
    SystemToolCapability (..),
    SystemToolboxDescription (..),
 )
import System.Agents.FileSandbox (FileSandbox)
import System.Agents.Media.Types (MediaType (..))
import System.Agents.OS.Conversation.Types (ToolCallProgress)
import System.Agents.Session.Types (SessionId (..))
import qualified System.Agents.SessionStore as SessionStore


-------------------------------------------------------------------------------
-- Trace Events
-------------------------------------------------------------------------------

{- | Trace events for monitoring system toolbox operations.

These events allow tracking of:
* System info requests
* File attachment requests
* Query execution progress
* System info retrieval timing
* Capability errors
* Session introspection operations
-}
data Trace
    = -- | System information was requested for a capability
      SystemInfoRequestedTrace !Text
    | -- | File attachment was requested
      FileAttachRequestedTrace !FilePath
    | -- | File was successfully attached
      FileAttachSuccessTrace !FilePath !MediaType !Int
    | -- | File attachment failed
      FileAttachErrorTrace !FilePath !Text
    | -- | System information was retrieved successfully
      SystemInfoRetrievedTrace !Text !NominalDiffTime
    | -- | Error occurred while retrieving system information
      SystemInfoErrorTrace !Text !Text
    | -- | Session introspection was requested
      SessionIntrospectionRequestedTrace !Text
    | -- | Session introspection succeeded
      SessionIntrospectionSuccessTrace !Text !Int
    | -- | Session introspection failed
      SessionIntrospectionErrorTrace !Text !Text
    deriving (Show)

-------------------------------------------------------------------------------
-- Configuration
-------------------------------------------------------------------------------

{- | Configuration for session introspection capabilities.

This is passed to the toolbox to configure how session introspection
operations should behave (scope, limits, etc.).
-}
data SessionIntrospectionConfig = SessionIntrospectionConfig
    { introspectionCatalog :: SessionStore.SessionCatalog
    -- ^ Sessions the capabilities can list and read
    , introspectionAsking :: Maybe AskingSession
    {- ^ The session that asks, filled in from the context of each call: one
    loaded toolbox serves many sessions at once.
    -}
    , introspectionLive :: [LiveSession]
    -- ^ The sessions that take mail now, for @list-sessions@; per call too.
    , introspectionScope :: SessionIntrospectionScope
    -- ^ Scope of accessible sessions
    , introspectionMaxResults :: Int
    -- ^ Max sessions to return in list operations
    , introspectionIncludeToolOutputs :: Bool
    -- ^ Whether @include_tool_responses@ of @read-session@ gives what the tools answered, or only their names
    }
    deriving (Show)

-- | The session a call comes from.
data AskingSession = AskingSession
    { askConversation :: ConversationId
    -- ^ What it is stored under.
    , askSession :: SessionId
    , askForkedFrom :: Maybe SessionId
    , askInSession :: Bool
    {- ^ Whether the call was made by a session at work. A tool that is
    called outside of one has ids too, but they name nothing, unless the
    store knows them.
    -}
    }
    deriving (Show, Eq)

-- | A session that takes mail now, which may not be stored yet.
data LiveSession = LiveSession
    { liveSession :: SessionId
    , liveParent :: Maybe SessionId
    , liveStatus :: Text
    }
    deriving (Show, Eq)

-- | Default session introspection configuration.
defaultSessionIntrospectionConfig :: SessionStore.SessionCatalog -> SessionIntrospectionConfig
defaultSessionIntrospectionConfig catalog =
    SessionIntrospectionConfig
        { introspectionCatalog = catalog
        , introspectionAsking = Nothing
        , introspectionLive = []
        , introspectionScope = ScopeSubtree
        , introspectionMaxResults = 50
        , introspectionIncludeToolOutputs = True
        }

{- | Parameters for the read-session capability.

Controls slicing and content filtering when reading session data.
-}
data ReadSessionParams = ReadSessionParams
    { rspTakeN :: Maybe Int
    -- ^ Take last N turns (alternative to offset/limit)
    , rspDropN :: Maybe Int
    -- ^ Drop first N turns (alternative to offset)
    , rspOffset :: Maybe Int
    -- ^ Starting turn index (0-based, alternative to drop_n)
    , rspLimit :: Maybe Int
    -- ^ Max turns to return (alternative to take_n)
    , rspIncludeThinking :: Bool
    -- ^ Include LLM thinking/reasoning content (default: false)
    , rspIncludeToolResponses :: Bool
    -- ^ Include tool call responses (default: false)
    }
    deriving (Show, Eq)

-- | Default read session parameters.
defaultReadSessionParams :: ReadSessionParams
defaultReadSessionParams =
    ReadSessionParams
        { rspTakeN = Nothing
        , rspDropN = Nothing
        , rspOffset = Nothing
        , rspLimit = Nothing
        , rspIncludeThinking = False
        , rspIncludeToolResponses = False
        }

-------------------------------------------------------------------------------
-- Tool Description
-------------------------------------------------------------------------------

{- | Description of a system tool.

Contains metadata about a specific system information tool, including
its name, description, and associated toolbox information.
-}
data ToolDescription = ToolDescription
    { toolDescriptionName :: Text
    -- ^ Name of the tool (e.g., "get_date")
    , toolDescriptionDescription :: Text
    -- ^ Human-readable description of what the tool does
    , toolDescriptionToolboxName :: Text
    -- ^ Name of the toolbox this tool belongs to
    }
    deriving (Show)

-------------------------------------------------------------------------------
-- Toolbox State
-------------------------------------------------------------------------------

{- | Runtime state for a system toolbox.

The toolbox maintains:
* Toolbox name and description
* List of enabled capabilities
* Optional environment variable filter pattern
* The original configuration description used to create this toolbox
* Session introspection configuration (for session-related capabilities)
* Optional file sandbox for attach-file capability
-}
data Toolbox = Toolbox
    { toolboxName :: Text
    , toolboxDescription :: Text
    , toolboxCapabilities :: [SystemToolCapability]
    , toolboxEnvVarFilter :: Maybe Text
    , toolboxConfig :: SystemToolboxDescription
    -- ^ Original configuration description used to create this toolbox
    , toolboxSessionIntrospection :: Maybe SessionIntrospectionConfig
    -- ^ Configuration for session introspection capabilities
    , toolboxFileSandbox :: Maybe FileSandbox
    -- ^ Optional file sandbox for attach-file capability
    }

-------------------------------------------------------------------------------
-- Query Results
-------------------------------------------------------------------------------

{- | Result of a system information query.

Contains:
* Capability name
* Data as JSON value
* Execution time
* What the reader has to know about the data, when there is something
-}
data QueryResult = QueryResult
    { resultCapability :: Text
    , resultData :: Aeson.Value
    , resultExecutionTime :: NominalDiffTime
    , resultNote :: Maybe Text
    }
    deriving (Show)

-- | JSON serialization for QueryResult.
instance ToJSON QueryResult where
    toJSON result =
        Aeson.object $
            [ "capability" .= resultCapability result
            , "data" .= resultData result
            , "executionTime" .= formatExecutionTime (resultExecutionTime result)
            ]
                <> ["note" .= note | Just note <- [resultNote result]]

{- | Result of a file attachment operation.

Contains:
* File path
* MIME type
* Base64-encoded file content
* File size in bytes
-}
data AttachFileResult = AttachFileResult
    { attachFilePath :: FilePath
    , attachMimeType :: Text
    , attachBase64Data :: Text
    , attachFileSize :: Int
    }
    deriving (Show)

-- | JSON serialization for AttachFileResult.
instance ToJSON AttachFileResult where
    toJSON result =
        Aeson.object
            [ "path" .= attachFilePath result
            , "mimeType" .= attachMimeType result
            , "base64Data" .= attachBase64Data result
            , "size" .= attachFileSize result
            ]


-------------------------------------------------------------------------------
-- Async Tool-Call Status
-------------------------------------------------------------------------------

{- | Parameters for the @get-tool-call-status@ capability.

All fields except 'toolCallId' are optional and use the documented defaults
when omitted.
-}
data GetToolCallStatusParams = GetToolCallStatusParams
    { toolCallId :: Text
    -- ^ The tool-call id to query
    , includeProgress :: Bool
    -- ^ Whether to include progress entries in the result (default: True)
    , waitForCompletion :: Bool
    -- ^ Whether to block until the call reaches a final state (default: False)
    , timeoutSeconds :: Int
    -- ^ Maximum seconds to wait when 'waitForCompletion' is True (default: 5)
    }
    deriving (Show, Eq, Generic)

instance FromJSON GetToolCallStatusParams where
    parseJSON = Aeson.withObject "GetToolCallStatusParams" $ \v ->
        GetToolCallStatusParams
            <$> v .: "tool_call_id"
            <*> v .:? "include_progress" .!= True
            <*> v .:? "wait_for_completion" .!= False
            <*> v .:? "timeout_seconds" .!= 5

instance ToJSON GetToolCallStatusParams where
    toJSON p =
        Aeson.object
            [ "tool_call_id" .= toolCallId p
            , "include_progress" .= includeProgress p
            , "wait_for_completion" .= waitForCompletion p
            , "timeout_seconds" .= timeoutSeconds p
            ]

{- | Result of a @get-tool-call-status@ query.

Provides a stable view of the tool-call entity, including its current
status, timing, final result (if any), and progress history.
-}
data ToolCallStatusResult = ToolCallStatusResult
    { tcsrToolCallId :: Text
    -- ^ The queried tool-call id
    , tcsrStatus :: Text
    -- ^ Human-readable status: pending, running, completed, failed, cancelled, orphaned
    , tcsrToolName :: Maybe Text
    -- ^ Name of the tool being called, when known
    , tcsrStartedAt :: Maybe UTCTime
    -- ^ When the call started executing
    , tcsrCompletedAt :: Maybe UTCTime
    -- ^ When the call reached a final state
    , tcsrResult :: Maybe Value
    -- ^ Final JSON result, when completed successfully
    , tcsrProgress :: [ToolCallProgress]
    -- ^ Progress updates, newest first
    , tcsrIsFinal :: Bool
    -- ^ Whether the call has reached a terminal state
    }
    deriving (Show, Eq, Generic)

toolCallStatusResultOptions :: Aeson.Options
toolCallStatusResultOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = Aeson.camelTo2 '_' . drop 4
        }

instance ToJSON ToolCallStatusResult where
    toJSON = Aeson.genericToJSON toolCallStatusResultOptions

instance FromJSON ToolCallStatusResult where
    parseJSON = Aeson.genericParseJSON toolCallStatusResultOptions

{- | Result of a @list-running-tool-calls@ query.
-}
newtype ListRunningToolCallsResult = ListRunningToolCallsResult
    { ltcRunning :: [RunningToolCallInfo]
    }
    deriving (Show, Eq, Generic)

instance ToJSON ListRunningToolCallsResult where
    toJSON result =
        Aeson.object ["running" .= ltcRunning result]

instance FromJSON ListRunningToolCallsResult where
    parseJSON = Aeson.withObject "ListRunningToolCallsResult" $ \v ->
        ListRunningToolCallsResult <$> v .: "running"

{- | Description of a single running tool call.
-}
data RunningToolCallInfo = RunningToolCallInfo
    { rtciToolCallId :: Text
    -- ^ Tool-call id
    , rtciToolName :: Text
    -- ^ Name of the tool being called
    , rtciStatus :: Text
    -- ^ Current status: pending or running
    , rtciStartedAt :: Maybe UTCTime
    -- ^ When the call started executing
    }
    deriving (Show, Eq, Generic)

runningToolCallInfoOptions :: Aeson.Options
runningToolCallInfoOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = Aeson.camelTo2 '_' . drop 4
        }

instance ToJSON RunningToolCallInfo where
    toJSON = Aeson.genericToJSON runningToolCallInfoOptions

instance FromJSON RunningToolCallInfo where
    parseJSON = Aeson.genericParseJSON runningToolCallInfoOptions

{- | Parameters for the @cancel-tool-call@ capability.
-}
data CancelToolCallParams = CancelToolCallParams
    { ctpToolCallId :: Text
    -- ^ The tool-call id to cancel
    , ctpReason :: Maybe Text
    -- ^ Optional human-readable reason for cancellation
    }
    deriving (Show, Eq, Generic)

instance FromJSON CancelToolCallParams where
    parseJSON = Aeson.withObject "CancelToolCallParams" $ \v ->
        CancelToolCallParams
            <$> v .: "tool_call_id"
            <*> v .:? "reason"

instance ToJSON CancelToolCallParams where
    toJSON p =
        Aeson.object $
            ["tool_call_id" .= ctpToolCallId p]
                ++ ["reason" .= r | Just r <- [ctpReason p]]

{- | Result of a @cancel-tool-call@ query.
-}
data CancelToolCallResult = CancelToolCallResult
    { ccrToolCallId :: Text
    -- ^ The cancelled tool-call id
    , ccrCancelled :: Bool
    -- ^ Whether the call was actually cancelled
    , ccrPreviousStatus :: Text
    -- ^ Status before the cancellation attempt
    }
    deriving (Show, Eq, Generic)

cancelToolCallResultOptions :: Aeson.Options
cancelToolCallResultOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = Aeson.camelTo2 '_' . drop 3
        }

instance ToJSON CancelToolCallResult where
    toJSON = Aeson.genericToJSON cancelToolCallResultOptions

instance FromJSON CancelToolCallResult where
    parseJSON = Aeson.genericParseJSON cancelToolCallResultOptions

-------------------------------------------------------------------------------
-- wait (todos/session-mailbox.md, Phase 2, §3)
-------------------------------------------------------------------------------

{- | Parameters for the @wait@ capability.

'waitFor' is one of: a specific @tool_call_id@ (the LLM's own provider id,
as shown on a running placeholder or by @list-running-tool-calls@),
@"any-call"@ (any of the caller's own running calls), or @"mail"@ (only
mail). Unlike the spec's @{"for": [...]}@ list form, this accepts a single
target — reporting which one woke the call needs no list disambiguation,
and a caller that wants several calls covered can use @"any-call"@.
-}
data WaitParams = WaitParams
    { waitFor :: Text
    -- ^ A @tool_call_id@, @"any-call"@, or @"mail"@
    , waitTimeoutSeconds :: Int
    -- ^ Maximum seconds to wait, capped by 'maxWaitSeconds' (default 30)
    }
    deriving (Show, Eq, Generic)

instance FromJSON WaitParams where
    parseJSON = Aeson.withObject "WaitParams" $ \v ->
        WaitParams
            <$> v .: "for"
            <*> v .:? "timeout_seconds" .!= 30

instance ToJSON WaitParams where
    toJSON p =
        Aeson.object
            [ "for" .= waitFor p
            , "timeout_seconds" .= waitTimeoutSeconds p
            ]

{- | Result of a @wait@ query: which of the first-to-happen conditions woke
it (@"call"@, @"mail"@, or @"timeout"@), and the specific tool-call id when
woken by a call.
-}
data WaitResult = WaitResult
    { wrWokenBy :: Text
    -- ^ @"call"@, @"mail"@, or @"timeout"@
    , wrToolCallId :: Maybe Text
    -- ^ The tool-call id that became final, when 'wrWokenBy' is @"call"@
    }
    deriving (Show, Eq, Generic)

instance ToJSON WaitResult where
    toJSON r =
        Aeson.object $
            ["woken_by" .= wrWokenBy r]
                ++ ["tool_call_id" .= tid | Just tid <- [wrToolCallId r]]

instance FromJSON WaitResult where
    parseJSON = Aeson.withObject "WaitResult" $ \v ->
        WaitResult
            <$> v .: "woken_by"
            <*> v .:? "tool_call_id"

-- | Hard cap on 'waitTimeoutSeconds', per the spec: "two agents waiting on
-- each other time out instead of deadlocking".
maxWaitSeconds :: Int
maxWaitSeconds = 300

-------------------------------------------------------------------------------
-- send-message (todos/session-mailbox.md, Phase 4, §5)
-------------------------------------------------------------------------------

{- | Parameters for a @send-message@ call: agent-to-agent mail, addressed by
'SessionId' text.
-}
data SendMessageParams = SendMessageParams
    { smpTo :: Text
    -- ^ The recipient session's id, as text
    , smpText :: Text
    , smpInReplyTo :: Maybe Text
    -- ^ A 'System.Agents.Session.Types.MessageId' this message answers, as text
    , smpExpectsReply :: Bool
    , smpInterrupt :: Bool
    }
    deriving (Show, Eq, Generic)

instance FromJSON SendMessageParams where
    parseJSON = Aeson.withObject "SendMessageParams" $ \v ->
        SendMessageParams
            <$> v .: "to"
            <*> v .: "text"
            <*> v .:? "in_reply_to"
            <*> v .:? "expects_reply" .!= False
            <*> v .:? "interrupt" .!= False

instance ToJSON SendMessageParams where
    toJSON p =
        Aeson.object $
            [ "to" .= smpTo p
            , "text" .= smpText p
            , "expects_reply" .= smpExpectsReply p
            , "interrupt" .= smpInterrupt p
            ]
                ++ ["in_reply_to" .= r | Just r <- [smpInReplyTo p]]

-- | Result of a @send-message@ call: the receipt plus the recipient's status.
data SendMessageResult = SendMessageResult
    { smrMessageId :: Text
    , smrSeq :: Int
    , smrDuplicate :: Bool
    , smrRecipientStatus :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON SendMessageResult where
    toJSON r =
        Aeson.object
            [ "message_id" .= smrMessageId r
            , "seq" .= smrSeq r
            , "duplicate" .= smrDuplicate r
            , "recipient_status" .= smrRecipientStatus r
            ]

instance FromJSON SendMessageResult where
    parseJSON = Aeson.withObject "SendMessageResult" $ \v ->
        SendMessageResult
            <$> v .: "message_id"
            <*> v .: "seq"
            <*> v .: "duplicate"
            <*> v .: "recipient_status"

-------------------------------------------------------------------------------
-- send-to-tool-call (todos/session-mailbox.md, §3)
-------------------------------------------------------------------------------

{- | Parameters for a @send-to-tool-call@ call: mail to the child session of
one of the caller's own running sub-agent calls, addressed by the call's id.
-}
data SendToToolCallParams = SendToToolCallParams
    { stpToolCallId :: Text
    -- ^ The id of the call, as for @get-tool-call-status@
    , stpText :: Text
    , stpExpectsReply :: Bool
    , stpInterrupt :: Bool
    }
    deriving (Show, Eq, Generic)

instance FromJSON SendToToolCallParams where
    parseJSON = Aeson.withObject "SendToToolCallParams" $ \v ->
        SendToToolCallParams
            <$> v .: "tool_call_id"
            <*> v .: "text"
            <*> v .:? "expects_reply" .!= False
            <*> v .:? "interrupt" .!= False

instance ToJSON SendToToolCallParams where
    toJSON p =
        Aeson.object
            [ "tool_call_id" .= stpToolCallId p
            , "text" .= stpText p
            , "expects_reply" .= stpExpectsReply p
            , "interrupt" .= stpInterrupt p
            ]

{- | Result of a @send-to-tool-call@ call: the call, the session the mail
went to, and what @send-message@ reports.
-}
data SendToToolCallResult = SendToToolCallResult
    { strToolCallId :: Text
    , strChildSessionId :: Text
    , strSent :: SendMessageResult
    }
    deriving (Show, Eq, Generic)

instance ToJSON SendToToolCallResult where
    toJSON r =
        Aeson.object
            [ "tool_call_id" .= strToolCallId r
            , "child_session_id" .= strChildSessionId r
            , "message_id" .= smrMessageId (strSent r)
            , "seq" .= smrSeq (strSent r)
            , "duplicate" .= smrDuplicate (strSent r)
            , "recipient_status" .= smrRecipientStatus (strSent r)
            ]

-------------------------------------------------------------------------------
-- spawn-session (todos/session-mailbox.md, Phase 4, §5)
-------------------------------------------------------------------------------

{- | Parameters for a @spawn-session@ call: start one of this agent's own
helpers running as a detached child session (not call\/return -- it
outlives this tool call and answers by mail via @send-message@).
-}
data SpawnSessionParams = SpawnSessionParams
    { sspAgent :: Text
    -- ^ One of the caller's helper slugs, as for @prompt_agent_\<slug\>@
    , sspMessage :: Text
    }
    deriving (Show, Eq, Generic)

instance FromJSON SpawnSessionParams where
    parseJSON = Aeson.withObject "SpawnSessionParams" $ \v ->
        SpawnSessionParams
            <$> v .: "agent"
            <*> v .: "message"

instance ToJSON SpawnSessionParams where
    toJSON p =
        Aeson.object
            [ "agent" .= sspAgent p
            , "message" .= sspMessage p
            ]

-- | Result of a @spawn-session@ call: the new session's id.
newtype SpawnSessionResult = SpawnSessionResult
    { ssrSessionId :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON SpawnSessionResult where
    toJSON r = Aeson.object ["session_id" .= ssrSessionId r]

instance FromJSON SpawnSessionResult where
    parseJSON = Aeson.withObject "SpawnSessionResult" $ \v ->
        SpawnSessionResult <$> v .: "session_id"

-------------------------------------------------------------------------------
-- watch-session / unwatch-session (todos/session-mailbox.md, Phase 6, §7)
-------------------------------------------------------------------------------

-- | Hard cap on concurrently active watches per watching session.
maxWatchesPerSession :: Int
maxWatchesPerSession = 32

{- | Parameters for a @watch-session@ call: forward a target session's
matching events into this session's mailbox as 'WatchedEvent' mail.
-}
data WatchSessionParams = WatchSessionParams
    { wspSession :: Text
    -- ^ The session to watch, as text
    , wspEvents :: Maybe [Text]
    -- ^ Event kinds to forward (e.g. @"run.stopped"@, @"tool.completed"@); 'Nothing' forwards all kinds
    , wspTool :: Maybe Text
    -- ^ Glob on the tool name, for @tool.*@ events only; other events always match
    , wspTtlSeconds :: Maybe Int
    -- ^ How long the watch stays active; 'Nothing' uses a default
    }
    deriving (Show, Eq, Generic)

instance FromJSON WatchSessionParams where
    parseJSON = Aeson.withObject "WatchSessionParams" $ \v ->
        WatchSessionParams
            <$> v .: "session"
            <*> v .:? "events"
            <*> v .:? "tool"
            <*> v .:? "ttl_seconds"

instance ToJSON WatchSessionParams where
    toJSON p =
        Aeson.object $
            ["session" .= wspSession p]
                ++ ["events" .= es | Just es <- [wspEvents p]]
                ++ ["tool" .= t | Just t <- [wspTool p]]
                ++ ["ttl_seconds" .= t | Just t <- [wspTtlSeconds p]]

-- | Result of a @watch-session@ call: an id to pass to @unwatch-session@.
newtype WatchSessionResult = WatchSessionResult
    { wsrWatchId :: Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON WatchSessionResult where
    toJSON r = Aeson.object ["watch_id" .= wsrWatchId r]

instance FromJSON WatchSessionResult where
    parseJSON = Aeson.withObject "WatchSessionResult" $ \v ->
        WatchSessionResult <$> v .: "watch_id"

-- | Parameters for an @unwatch-session@ call: the id a @watch-session@ call returned.
newtype UnwatchSessionParams = UnwatchSessionParams
    { uspWatchId :: Text
    }
    deriving (Show, Eq, Generic)

instance FromJSON UnwatchSessionParams where
    parseJSON = Aeson.withObject "UnwatchSessionParams" $ \v ->
        UnwatchSessionParams <$> v .: "watch_id"

instance ToJSON UnwatchSessionParams where
    toJSON p = Aeson.object ["watch_id" .= uspWatchId p]

-- | Result of an @unwatch-session@ call: whether a matching watch was found and stopped.
newtype UnwatchSessionResult = UnwatchSessionResult
    { uwrStopped :: Bool
    }
    deriving (Show, Eq, Generic)

instance ToJSON UnwatchSessionResult where
    toJSON r = Aeson.object ["stopped" .= uwrStopped r]

instance FromJSON UnwatchSessionResult where
    parseJSON = Aeson.withObject "UnwatchSessionResult" $ \v ->
        UnwatchSessionResult <$> v .: "stopped"

-------------------------------------------------------------------------------
-- Query Errors
-------------------------------------------------------------------------------

-- | Errors that can occur during system info queries.
data QueryError
    = -- | The requested capability is not enabled in the toolbox
      CapabilityNotEnabledError !Text
    | -- | Error occurred while gathering system information
      SystemInfoError !Text
    | -- | File not found for attach-file
      FileNotFoundError !FilePath
    | -- | File too large for attachment
      FileTooLargeError !FilePath !Int
    | -- | Unsupported file type
      UnsupportedFileTypeError !FilePath !Text
    | -- | File access denied by sandbox
      FileAccessDeniedError !FilePath !Text
    | -- | Session store not configured for session introspection
      SessionStoreNotConfiguredError
    | -- | The stored sessions could not be read
      SessionStoreUnreadableError !Text
    | -- | The scope is about the session that asks, and there is none
      NoCurrentSessionError !SessionIntrospectionScope
    | -- | Session not found
      SessionNotFoundError !Text
    | -- | Invalid session ID format
      InvalidSessionIdError !Text
    | -- | Access denied based on scope
      SessionAccessDeniedError !Text !SessionIntrospectionScope
    | -- | Missing required parameter
      MissingParameterError !Text
    | -- | Command refused by the configured filter
      CommandRefusedError !Text
    | -- | The configured filter produced invalid output
      InvalidFilterOutputError !Text
    deriving (Show, Eq)

-- | The error as the caller of the tool (a model, a Lua script) reads it.
queryErrorText :: QueryError -> Text
queryErrorText err = case err of
    CapabilityNotEnabledError name -> "the capability " <> quoted name <> " is not enabled in this toolbox"
    SystemInfoError msg -> msg
    FileNotFoundError path -> "no such file: " <> Text.pack path
    FileTooLargeError path limit -> "the file is too large: " <> Text.pack path <> " (the limit is " <> Text.pack (show limit) <> " bytes)"
    UnsupportedFileTypeError path ty -> "files of this type cannot be attached: " <> Text.pack path <> " (" <> ty <> ")"
    FileAccessDeniedError path why -> "access to " <> Text.pack path <> " was refused: " <> why
    SessionStoreNotConfiguredError -> "there is no session store here"
    SessionStoreUnreadableError why -> "the stored sessions could not be read: " <> why
    NoCurrentSessionError _ -> "this call was not made from a session, so there are no parent or child sessions to find. Calling again gives the same answer"
    SessionNotFoundError sid -> "no session " <> quoted sid <> ", or it is being written right now"
    InvalidSessionIdError sid -> "not a session id: " <> quoted sid
    SessionAccessDeniedError sid scope -> "no session " <> quoted sid <> " that you can read: you can only read " <> readable scope
    MissingParameterError name -> invalidArguments (missingArgument name)
    CommandRefusedError why -> "the command was refused: " <> why
    InvalidFilterOutputError why -> "the command was not run, its filter did not work: " <> why

  where
    readable scope = case scope of
        ScopeParentsOnly -> "the sessions that this one comes from (its parents)"
        ScopeChildrenOnly -> "the sessions that come from this one (its children)"
        ScopeSubtree -> "this session, those it comes from (its parents) and those that come from it (its children)"
        ScopeAll -> "the sessions in the store"

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

-- | Format execution time as seconds with 3 decimal places.
formatExecutionTime :: NominalDiffTime -> Double
formatExecutionTime = realToFrac
