{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | Provides a runtime for gathering system information.

This module implements the system toolbox functionality, including:

* System information gathering (date, OS info, environment variables, etc.)
* File attachment capability for multi-modal LLM interactions
* Session introspection capabilities (list-sessions, search-sessions, read-session, get-session-stats)
* Directory listing with metadata, filtering, and scope enforcement
* Arbitrary command execution with optional configured filter/approval
* Capability-based access control
* Result formatting for LLM consumption
* Tracing for debugging and monitoring

The toolbox can be configured to expose different system information capabilities,
providing contextual information about the running environment to agents.

This module re-exports functionality from the submodules for backward compatibility.
For more granular imports, use the submodules directly.

Example usage:

@
import System.Agents.Tools.SystemToolbox as System
import System.Agents.Base (SystemToolCapability(..))

main :: IO ()
main = do
    let desc = SystemToolboxDescription
            { systemToolboxName = "system"
            , systemToolboxDescription = "System information"
            , systemToolboxCapabilities = [SystemToolDate, SystemToolHostname]
            , systemToolboxEnvVarFilter = Nothing
            }
    result <- System.initializeToolbox tracer desc
    case result of
        Right toolbox -> do
            -- Execute a query for the date capability
            result <- System.executeQuery toolbox "date"
            case result of
                Right queryResult -> print queryResult
                Left err -> print err
        Left err -> putStrLn $ "Failed to initialize: " ++ err
@
-}
module System.Agents.Tools.SystemToolbox (
    -- * Core types (re-exported from Types)
    Trace (..),
    Toolbox (..),
    ToolDescription (..),
    QueryError (..),
    queryErrorText,
    checkSystemArguments,
    QueryResult (..),
    AttachFileResult (..),

    -- * Async tool-call introspection (re-exported from ToolCallStatus)
    GetToolCallStatusParams (..),
    ToolCallStatusResult (..),
    ListRunningToolCallsResult (..),
    RunningToolCallInfo (..),
    CancelToolCallParams (..),
    CancelToolCallResult (..),
    WaitParams (..),
    WaitResult (..),
    getToolCallStatus,
    listRunningToolCalls,
    cancelToolCallById,
    waitForCallsOrMail,
    clampWaitSeconds,

    -- * Agent-to-agent mail (re-exported from Mail)
    SendMessageParams (..),
    SendMessageResult (..),
    sendMessageToSession,
    SendToToolCallParams (..),
    SendToToolCallResult (..),
    sendToToolCall,
    SpawnSessionParams (..),
    SpawnSessionResult (..),
    spawnSession,
    WatchSessionParams (..),
    WatchSessionResult (..),
    UnwatchSessionParams (..),
    UnwatchSessionResult (..),
    watchSession,
    unwatchSession,

    -- * Initialization (re-exported from Core)
    initializeToolbox,
    initializeToolboxWithSessionIntrospection,

    -- * Query execution (re-exported from Core)
    executeQuery,
    executeQueryWithParams,

    -- * Command execution (re-exported from Execute)
    executeToolboxCommand,
    executeCommandWithin,
    CommandOutput (..),
    CommandLimits (..),
    toolboxCommandLimits,
    commandTimeoutSeconds,
    maxCommandTimeoutSeconds,
    backgroundExample,
    waitExample,

    -- * File attachment (re-exported from Attachment)
    executeAttachFile,
    maxFileSize,

    -- * Presenting a file to the user (re-exported from ShowFile)
    executeShowFile,
    executeShowFileWith,
    showFileHostMaxBytes,

    -- * Directory listing (re-exported from Directory)
    executeListDirectory,

    -- * Media type detection (re-exported from Media)
    detectMediaType,
    getFileExtension,
    mediaTypeToMime,

    -- * Session introspection helpers (re-exported from Types and Session)
    SessionIntrospectionConfig (..),
    defaultSessionIntrospectionConfig,
    ReadSessionParams (..),
    defaultReadSessionParams,

    -- * Session utilities (re-exported from Session)
    canAccessSession,
    filterSessionsByScope,
    sessionMatchesScope,
    isParentSession,
    isChildSession,
    isCurrentSession,
    parseSessionId,
    sessionIdToConversationId,
    conversationIdToText,
    showScope,
    applySlicing,
    formatSessionAsCondensedText,
    truncateText,
    extractToolCallName,
    isSessionFileLocked,

    -- * Result formatting (re-exported from Formatting)
    formatResults,
) where

-- Re-export all functionality from submodules
-- Re-export all functionality from submodules
import System.Agents.Tools.SystemToolbox.Arguments (checkSystemArguments)
import System.Agents.Tools.SystemToolbox.Attachment
import System.Agents.Tools.SystemToolbox.Core
import System.Agents.Tools.SystemToolbox.Directory
import System.Agents.Tools.SystemToolbox.Execute
import System.Agents.Tools.SystemToolbox.Formatting
import System.Agents.Tools.SystemToolbox.Media
import System.Agents.Tools.SystemToolbox.Session
import System.Agents.Tools.SystemToolbox.ShowFile
import System.Agents.Tools.SystemToolbox.ToolCallStatus
import System.Agents.Tools.SystemToolbox.Mail
import System.Agents.Tools.SystemToolbox.Types
