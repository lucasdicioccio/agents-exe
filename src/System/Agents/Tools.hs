{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PatternSynonyms #-}

{- | Provides some abstraction of tools that agents can use.

To date, there are two ways to provide tools:
* bash tools (arbitrary code running in a separate process, and defined with an external command)
* IO tools (arbitrary code running in the same process, and defined with Haskell code)
* MCP tools (tools exposed via Model Context Protocol)
* OpenAPI tools (tools generated from OpenAPI specifications)
* PostgREST tools (tools generated from PostgREST database APIs)
* System tools (tools providing system information)
* Developer tools (tools for writing/validating agents and tools)

Technically, we could implement bash-tools as a sepecific implementation of
IO-tools however having a separate constructor enables to surface a bit more
information (when announcing a tool to an LLM, when logging etc.).
Thus, a merge may happen at some point, but not just yet.
-}
module System.Agents.Tools (
    -- * Re-exports from Base
    ToolDef (..),
    CallResult (..),
    mapToolResult,
    mapCallResult,
    extractCall,

    -- * Tool builders
    Tool,
    ioTool,
    bashTool,
    mcpTool,
    openapiTool,
    postgrestTool,
    systemTool,
    developerTool,
) where

import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.ByteString.Char8 as CByteString
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as Text
import Prod.Tracer (Tracer, contramap)

-------------------------------------------------------------------------------

import qualified System.Agents.MCP.Client as McpClient
import System.Agents.Tools.Base (CallResult (..), ToolDef (..), extractCall, mapCallResult, mapToolResult)
import qualified System.Agents.Tools.Base as ToolBase
import qualified System.Agents.Tools.Bash as BashTools
import qualified System.Agents.Tools.DeveloperToolbox as DeveloperTools
import qualified System.Agents.Tools.IO as IOTools
import qualified System.Agents.Tools.McpToolbox as McpTools
import qualified System.Agents.Tools.Context as Context
import qualified System.Agents.Tools.OpenAPI.Converter as OpenAPI
import qualified System.Agents.Tools.OpenAPIToolbox as OpenAPIToolbox
import qualified System.Agents.Tools.PostgREST.Converter as PostgREST
import qualified System.Agents.Tools.PostgRESToolbox as PostgRESToolbox
import qualified System.Agents.Tools.SystemToolbox as SystemTools

-------------------------------------------------------------------------------
type Tool call = ToolBase.Tool ToolsTrace call

-- | Trace type for Tools module - renamed to avoid conflicts
newtype ToolsTrace = ToolsTrace
    { unToolsTrace :: TraceInner
    }
    deriving (Show)

-- | Inner trace data type with concrete constructors
data TraceInner
    = BashToolsLoadTraceInner !BashTools.LoadTrace
    | BashToolsRunTraceInner !BashTools.RunTrace
    | IOToolsTraceInner (IOTools.Trace Aeson.Value ByteString)
    | SystemToolsTraceInner !SystemTools.Trace
    | DeveloperToolsTraceInner !DeveloperTools.Trace
    | PostgRESToolboxTraceInner !PostgRESToolbox.Trace
    | OpenAPIToolboxTraceInner !OpenAPIToolbox.Trace
    deriving (Show)

-------------------------------------------------------------------------------

{- | Builder for a tool based on a Bash script-description.

When executed, the script will have access to session context via environment
variables (see 'System.Agents.Tools.Bash.runValue' for details):

* @AGENT_SESSION_ID@ - The current session UUID
* @AGENT_CONVERSATION_ID@ - The conversation UUID
* @AGENT_TURN_ID@ - The current turn UUID
* @AGENT_AGENT_ID@ - The agent UUID (if available)
* @AGENT_SESSION_JSON@ - Full session as JSON (if available)

Scripts can use these variables for logging, audit trails, or context-aware
processing without requiring explicit parameters from the LLM.
-}
bashTool ::
    BashTools.ScriptDescription ->
    Tool ()
bashTool script =
    ToolBase.Tool
        { ToolBase.toolDef = BashTool script
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer ctx v = do
        ret <- BashTools.runValue (contramap (\t -> ToolsTrace (BashToolsRunTraceInner t)) tracer) script (Just ctx) v
        case ret of
            Left err -> pure $ BashToolError call err
            Right rsp -> pure $ BlobToolSuccess call rsp Nothing

-------------------------------------------------------------------------------

{- | Builder for a tool based on an MCP toolbox tool.

MCP tools are exposed via the Model Context Protocol and provide
standardized tool definitions with structured schemas.
-}
mcpTool ::
    McpTools.Toolbox ->
    McpTools.ToolDescription ->
    Tool ()
mcpTool toolbox desc =
    ToolBase.Tool
        { ToolBase.toolDef = MCPTool desc
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run _tracer ctx (Aeson.Object v) = do
        ret <- McpTools.callTool toolbox desc (Just v) (Context.ctxProgressCallback ctx)
        case ret of
            (Just (Right rsp)) -> pure $ extractContentsFromToolCall rsp
            err -> pure $ McpToolError call (mconcat ["calling error: ", show err])
    run _tracer _ctx _ = do
        pure $ McpToolError call ("can only call McpTools with Aeson.Object")
    extractContentsFromToolCall :: McpClient.CallToolResultRsp -> CallResult ()
    extractContentsFromToolCall rsp =
        McpToolResult call rsp.getCallToolResult

-------------------------------------------------------------------------------

{- | Builder for an OpenAPI-based tool.

This creates a tool from an OpenAPI operation that can be executed
against an API endpoint. The tool handles:

* Path parameter substitution (parameters prefixed with 'p_')
* Query parameter construction (parameters prefixed with 'p_')
* Request body serialization (parameter 'b')
* HTTP method execution
* Response parsing

Example usage:

@
let toolbox = ... -- initialized OpenAPI toolbox
let apiTool = head (OpenAPIToolbox.toolboxTools toolbox)
let tool = openapiTool toolbox apiTool
-- Use tool with agent runtime...
@

The tool name and description are derived from the OpenAPI operation,
and the execution uses the HTTP runtime from the toolbox.
-}
openapiTool ::
    OpenAPIToolbox.Toolbox ->
    OpenAPI.InternalTool ->
    Tool ()
openapiTool toolbox apiTool =
    let opId = fromMaybe (OpenAPI.toolName apiTool) (OpenAPIToolbox.getOperationId (OpenAPI.toolOperation apiTool))
     in ToolBase.Tool
            { ToolBase.toolDef = OpenAPITool (OpenAPIToolbox.toolboxName toolbox) opId
            , ToolBase.toolRun = run
            }
  where
    call = ()
    run tracer ctx args = do
        result <- OpenAPIToolbox.handleToolCall (contramap (\t -> ToolsTrace (OpenAPIToolboxTraceInner t)) tracer) toolbox apiTool ctx args
        case result of
            Left err -> do
                pure $ OpenAPIToolError call (Text.unpack err)
            Right (_textResult, toolResult) -> do
                pure $ OpenAPIToolResult call toolResult

-------------------------------------------------------------------------------

{- | Builder for a PostgREST-based tool.

This creates a tool from a PostgREST table endpoint that can be executed
against a PostgREST API. The tool handles:

* Structured query parameters (filters, subset, ranking)
* Column-based row filtering
* Pagination (limit/offset)
* Column selection (select parameter)
* Ordering (order parameter)

Example usage:

@
let toolbox = ... -- initialized PostgREST toolbox
let prTool = head (PostgRESToolbox.toolboxTools toolbox)
let tool = postgrestTool toolbox prTool
-- Use tool with agent runtime...
@

The tool name format is: postgrest_{toolbox}_{table}
-}
postgrestTool ::
    PostgRESToolbox.Toolbox ->
    PostgREST.PostgRESTool ->
    Tool ()
postgrestTool toolbox prTool =
    ToolBase.Tool
        { ToolBase.toolDef = ToolBase.PostgRESTool (PostgRESToolbox.toolboxName toolbox) (PostgREST.prtPath prTool)
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer _ctx args = do
        result <- PostgRESToolbox.handleToolCall (contramap (\t -> ToolsTrace (PostgRESToolboxTraceInner t)) tracer) toolbox prTool args
        case result of
            Left err -> do
                pure $ PostgRESToolError call (Text.unpack err)
            Right (_textResult, toolResult) -> do
                pure $ PostgRESToolResult call toolResult

-------------------------------------------------------------------------------

{- | Builder for a SystemToolbox-based tool.

This creates a tool that provides system information based on configured capabilities.
The tool accepts a single parameter 'capability' specifying which information to retrieve.
-}
systemTool :: SystemTools.Toolbox -> Tool ()
systemTool box =
    ToolBase.Tool
        { ToolBase.toolDef = SystemTool toolDesc
        , ToolBase.toolRun = run
        }
  where
    call = ()
    toolDesc =
        SystemTools.ToolDescription
            { SystemTools.toolDescriptionName = "system_info"
            , SystemTools.toolDescriptionDescription = box.toolboxDescription
            , SystemTools.toolDescriptionToolboxName = box.toolboxName
            }
    run tracer _ctx (Aeson.Object v) = do
        case KeyMap.lookup (AesonKey.fromText "capability") v of
            Just (Aeson.String cap) -> do
                result <- SystemTools.executeQuery (contramap (\t -> ToolsTrace (SystemToolsTraceInner t)) tracer) box cap
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right rsp -> pure $ SystemToolResult call rsp
            _ -> pure $ SystemToolError call (SystemTools.SystemInfoError "Missing 'capability' parameter or invalid type")
    run _tracer _ctx _ = do
        pure $ SystemToolError call (SystemTools.SystemInfoError "Arguments must be a JSON object")

-------------------------------------------------------------------------------

{- | Builder for a DeveloperToolbox-based tool.

This creates a tool that provides developer utilities for writing and validating
agents and tools. The tool accepts parameters based on the capability:

* show-spec: { "spec_name": "bash-tools" }
* read-file-range: { "path": "/path/to/file", "ranges": "1-10,20-30" }
* write-file-range: { "path": "/path/to/file", "ranges": "head,5-10,tail", "contentBlocks": ["new content"] }
* patch-file: { "path": "/path/to/file", "patch": "..." }
-}
developerTool :: Tracer IO ToolsTrace -> DeveloperTools.Toolbox -> Tool ()
developerTool tracer box =
    ToolBase.Tool
        { ToolBase.toolDef = DeveloperTool toolDesc
        , ToolBase.toolRun = run
        }
  where
    call = ()
    toolDesc =
        DeveloperTools.ToolDescription
            { DeveloperTools.toolDescriptionName = "developer_tools"
            , DeveloperTools.toolDescriptionDescription = box.toolboxDescription
            , DeveloperTools.toolDescriptionToolboxName = box.toolboxName
            }
    run _tracer _ctx (Aeson.Object v) = do
        case KeyMap.lookup (AesonKey.fromText "capability") v of
            Just (Aeson.String cap) -> executeDeveloperCapability tracer box cap v
            _ -> pure $ DeveloperToolError call (DeveloperTools.ValidationError "Missing 'capability' parameter or invalid type")
    run _tracer _ctx _ = do
        pure $ DeveloperToolError call (DeveloperTools.ValidationError "Arguments must be a JSON object")

-- | Execute a developer tool capability. A known capability that the
-- toolbox does not enable is refused before its arguments are checked.
executeDeveloperCapability :: Tracer IO ToolsTrace -> DeveloperTools.Toolbox -> Text.Text -> Aeson.Object -> IO (CallResult ())
executeDeveloperCapability tracer box cap params
    | Just _ <- DeveloperTools.disabledCapability (DeveloperTools.toolboxCapabilities box) cap =
        pure $ DeveloperToolError () (DeveloperTools.CapabilityNotEnabledError cap)
    | otherwise = executeEnabledDeveloperCapability tracer box cap params

executeEnabledDeveloperCapability :: Tracer IO ToolsTrace -> DeveloperTools.Toolbox -> Text.Text -> Aeson.Object -> IO (CallResult ())
executeEnabledDeveloperCapability tracer box cap params = case cap of
    "show-spec" -> do
        case KeyMap.lookup (AesonKey.fromText "spec_name") params of
            Just (Aeson.String specName) -> do
                result <- DeveloperTools.executeShowSpec box specName
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right content -> pure $ DeveloperToolSpecResult () content
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'spec_name' parameter")
    "read-file-range" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String filePath) -> do
                let ranges = case KeyMap.lookup (AesonKey.fromText "ranges") params of
                        Just (Aeson.String r) -> r
                        _ -> ""
                result <- DeveloperTools.executeReadFileRange (contramap (\t -> ToolsTrace (DeveloperToolsTraceInner t)) tracer) box (Text.unpack filePath) ranges
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right readResult -> pure $ DeveloperToolReadFileRangeResult () readResult
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'path' parameter")
    "write-file-range" -> do
        let mFilePath = case KeyMap.lookup (AesonKey.fromText "path") params of
                Just (Aeson.String fp) -> Just fp
                _ -> Nothing
        let mSessionId = case KeyMap.lookup (AesonKey.fromText "session_id") params of
                Just (Aeson.String sid) -> Just sid
                _ -> Nothing
        case (mFilePath, mSessionId) of
            -- 'path' is only required to start a session (or for legacy, session-less calls).
            -- Continuing/committing an existing session uses the path it was started with.
            (Nothing, Nothing) -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'path' parameter")
            _ -> do
                let filePath = fromMaybe "" mFilePath
                let ranges = case KeyMap.lookup (AesonKey.fromText "ranges") params of
                        Just (Aeson.String r) -> r
                        _ -> ""
                -- Parse contentBlocks from array
                let contentBlocks = case KeyMap.lookup (AesonKey.fromText "contentBlocks") params of
                        Just (Aeson.Array arr) ->
                            mapMaybe parseTextValue (toList arr)
                        _ -> []
                -- Parse optional expected_snapshot_ref for optimistic locking
                let mExpectedSnapshotRef = case KeyMap.lookup (AesonKey.fromText "expected_snapshot_ref") params of
                        Just (Aeson.String ref) -> Just (DeveloperTools.SnapshotRef ref)
                        _ -> Nothing
                let mCommit = case KeyMap.lookup (AesonKey.fromText "commit") params of
                        Just (Aeson.Bool c) -> Just c
                        _ -> Nothing
                result <- DeveloperTools.executeWriteFileRangeWith (contramap (\t -> ToolsTrace (DeveloperToolsTraceInner t)) tracer) box (Text.unpack filePath) ranges contentBlocks mExpectedSnapshotRef mSessionId mCommit
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right writeResult -> pure $ DeveloperToolWriteFileRangeResult () writeResult
    "patch-file" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String filePath) -> do
                case KeyMap.lookup (AesonKey.fromText "patch") params of
                    Just (Aeson.String patchContent) -> do
                        -- Parse optional expected_snapshot_ref for optimistic locking
                        let mExpectedSnapshotRef = case KeyMap.lookup (AesonKey.fromText "expected_snapshot_ref") params of
                                Just (Aeson.String ref) -> Just (DeveloperTools.SnapshotRef ref)
                                _ -> Nothing
                        result <- DeveloperTools.executePatchFile (contramap (\t -> ToolsTrace (DeveloperToolsTraceInner t)) tracer) box (Text.unpack filePath) patchContent mExpectedSnapshotRef
                        case result of
                            Left err -> pure $ DeveloperToolError () err
                            Right patchResult -> pure $ DeveloperToolPatchResult () patchResult
                    _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'patch' parameter")
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'path' parameter")
    "list-directory" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String dirPath) -> do
                let recursive = fromMaybe False (KeyMap.lookup (AesonKey.fromText "recursive") params >>= parseBoolValue)
                let includeHidden = fromMaybe False (KeyMap.lookup (AesonKey.fromText "include_hidden") params >>= parseBoolValue)
                let namePatterns = fromMaybe [] (KeyMap.lookup (AesonKey.fromText "name_patterns") params >>= parseTextArray)
                result <- DeveloperTools.executeListDirectory box (Text.unpack dirPath) recursive includeHidden namePatterns
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right listingResult -> pure $ DeveloperToolDirectoryListingResult () listingResult
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'path' parameter")
    "traverse-directory" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String dirPath) -> do
                result <- DeveloperTools.executeTraverseDirectory box (Text.unpack dirPath)
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right listingResult -> pure $ DeveloperToolDirectoryListingResult () listingResult
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError "Missing 'path' parameter")
    "search-files" ->
        case DeveloperTools.parseSearchParams params of
            Left msg -> pure $ DeveloperToolError () (DeveloperTools.ValidationError msg)
            Right (searchPath, pat, opts) -> do
                result <- DeveloperTools.executeSearchFiles (contramap (\t -> ToolsTrace (DeveloperToolsTraceInner t)) tracer) box searchPath pat opts
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right searchResult -> pure $ DeveloperToolSearchResult () searchResult
    "build-command" -> do
        result <- DeveloperTools.executeBuildCommand box
        case result of
            Left err -> pure $ DeveloperToolError () err
            Right out -> pure $ DeveloperToolSpecResult () out
    _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError $ "Unknown capability: " <> cap)
  where
    -- Parse a JSON value as Text, returning Nothing for non-string values
    parseTextValue :: Aeson.Value -> Maybe Text.Text
    parseTextValue (Aeson.String t) = Just t
    parseTextValue _ = Nothing

    -- Parse a JSON value as Bool, returning Nothing for non-boolean values
    parseBoolValue :: Aeson.Value -> Maybe Bool
    parseBoolValue (Aeson.Bool b) = Just b
    parseBoolValue _ = Nothing

    -- Parse a JSON array value as a list of Text, returning Nothing for non-array values
    parseTextArray :: Aeson.Value -> Maybe [Text.Text]
    parseTextArray (Aeson.Array arr) = Just $ mapMaybe parseTextValue (toList arr)
    parseTextArray _ = Nothing

-------------------------------------------------------------------------------

{- | Builder for a tool based on an IO-tool script-description.

The IO action receives the full 'ToolExecutionContext', giving it direct access
to session metadata including:

* 'ctxSessionId' - The current session identifier
* 'ctxConversationId' - The conversation identifier
* 'ctxTurnId' - The current turn identifier
* 'ctxAgentId' - Optional agent identifier
* 'ctxFullSession' - Optional complete session data

This is a breaking change from the previous API where IO scripts received a
'ConversationId'. To migrate existing tools:

@
-- Before:
ioRun :: ConversationId -> MyArg -> IO ByteString
ioRun _convId arg = ...

-- After:
ioRun :: ToolExecutionContext -> MyArg -> IO ByteString
ioRun ctx arg = ...
-- Use ctx when needed, or ignore with _ctx if not needed
@

Example tool using context:

@
logTool :: IOScript LogArg ByteString
logTool = IOScript
    { description = IOScriptDescription "log-tool" "Logs with session context"
    , ioRun = \ctx arg -> do
        let sessionId = ctxSessionId ctx
        logWithSession sessionId arg.message
        pure "logged"
    }
@
-}
ioTool ::
    (Aeson.FromJSON llmArg) =>
    IOTools.IOScript llmArg ByteString ->
    Tool ()
ioTool script =
    ToolBase.Tool
        { ToolBase.toolDef = IOTool script.description
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer ctx v = do
        -- we trace the original input object
        let adaptTrace t = IOToolsTraceInner (IOTools.adaptTraceInput (const v) t)
        ret <- IOTools.runValue (contramap (\t -> ToolsTrace (adaptTrace t)) tracer) script ctx v
        case ret of
            Left err -> pure $ IOToolError call err
            Right rsp -> pure $ BlobToolSuccess call rsp Nothing
