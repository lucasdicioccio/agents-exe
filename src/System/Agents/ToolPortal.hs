{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tool Portal implementation for inter-toolbox communication.

This module provides the bridge between the ToolPortal type (defined in
System.Agents.Tools.Context) and the ToolRegistration system. It allows
tools to invoke other tools through a callback mechanism.

The portal is used by:
* Lua scripts via the @tools@ module (tools.call, tools.bash.run, etc.)
* Any other tool that needs to orchestrate multiple tool calls

Usage:

@
-- Create portal from registered tools
let portal = makeToolPortal registrations tracer

-- Create context with portal
let ctx = mkPortalContext
        sessId convId turnId mAgentId mSession
        stack maxDepth (Just portal) allowedTools

-- Now tools can call other tools through ctxToolPortal
@

Security:
* Tool whitelist is enforced at the portal level
* Portal tools execute with a minimal context (no nested portal to prevent loops)
* Execution time is tracked for each portal invocation

Context Propagation:
When a parent context is provided (Just ctx), the nested tool call runs as a
call of the same session: it gets the OS integration fields (ctxWorld,
ctxEmit), the conversation identifiers (ctxSessionId, ctxConversationId,
ctxTurnId, ctxCallStack) and the session's hooks ('portalCallContext'): the
mailbox and mail router, spawn-session and the runner's sub-agent hook,
watch\/unwatch, cancel, the session sandbox, its parameters and bindings, and
the caller's deadline. So @io_prompt_agent_\<slug\>@ with @"mode": "detached"@,
@io_helpers@ and @io_message_parent@ behave from a Lua script as they do when
the model calls them. What belongs to the one call that runs the script (its
progress callback, its child-session report) or to the model's turn (the
tail-call hook) is not carried: a tail call is the model's own.
When called with Nothing, a fresh minimal context is created without OS
integration.
-}
module System.Agents.ToolPortal (
    Trace (..),

    -- * Portal creation
    makeToolPortal,
    clientToolsPortal,

    -- * Portal execution
    callToolViaPortal,
    portalCallContext,

    -- * Utility types
    PortalError (..),
) where

import Control.Exception (SomeException, try)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time (diffUTCTime, getCurrentTime)

import Prod.Tracer (Tracer (..), contramap)

import System.Agents.Base (newConversationId)
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), presentedModelText)
import System.Agents.Session.Types (UserToolResponse (..), newSessionId, newTurnId)
import System.Agents.ToolRegistration (Tool, ToolRegistration (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import qualified System.Agents.MCP.Base as Mcp
import System.Agents.Tools.Base (CallResult (..), callResultIsError, toolRun)
import System.Agents.Tools.Arguments (invalidArguments, quoted)
import System.Agents.Tools.Bash (runScriptErrorText)
import System.Agents.Tools.Context (
    ToolCall (..),
    ToolExecutionContext,
    ToolPortal,
    ToolResult (..),
 )
import qualified System.Agents.Tools.Context as Ctx
import System.Agents.Tools.DeveloperToolbox.Types (developerErrorText)
import System.Agents.Tools.IO (runErrorText)
import qualified System.Agents.Tools.SqliteToolbox as Sqlite
import qualified System.Agents.Tools.SystemToolbox.Types as System

data Trace = PortalCall !ToolCall !ToolRegistration.Trace
    deriving (Show)

-------------------------------------------------------------------------------
-- Portal Error Type
-------------------------------------------------------------------------------

{- | Errors that can occur during portal tool invocation.

These errors are distinct from tool execution errors - they represent
failures in the portal mechanism itself (tool not found, not allowed, etc.).
-}
data PortalError
    = -- | The requested tool is not registered
      PortalToolNotFound Text
    | -- | The tool is not in the allowed list
      PortalToolNotAllowed Text [Text]
    | -- | Failed to construct tool call
      PortalInvalidArguments Text
    | -- | Execution failed with exception
      PortalExecutionError Text
    deriving (Show, Eq)

-- | The error as the caller of the tool (a Lua script) reads it.
portalErrorText :: PortalError -> Text
portalErrorText err = case err of
    PortalToolNotFound name -> "there is no tool " <> quoted name
    PortalToolNotAllowed name allowed -> "the tool " <> quoted name <> " cannot be called from here; allowed: " <> Text.intercalate ", " allowed
    PortalInvalidArguments problem -> invalidArguments problem
    PortalExecutionError problem -> "the tool failed: " <> problem

-------------------------------------------------------------------------------
-- Portal Creation
-------------------------------------------------------------------------------

{- | Create a ToolPortal from a list of tool registrations.

The portal allows tools to invoke other registered tools. Each invocation:
1. Looks up the tool by name
2. Checks against the allowed tools whitelist
3. Constructs a synthetic OpenAI ToolCall for the lookup mechanism
4. Executes the tool with a minimal context (no nested portal to prevent loops)
5. Returns the result as a ToolResult

When called with a parent context (Just ctx), the tool runs as a call of the
caller's session ('portalCallContext').

Example:

@
let portal = makeToolPortal myTracer (readTVarIO agentTools)
let ctx = mkPortalContext sessId convId turnId mAgentId mSession
                    stack maxDepth (Just portal) ["bash", "sqlite"]
@

This variant allows tracing portal invocations for debugging and monitoring.
-}
makeToolPortal ::
    -- | Tracer for tool execution events
    Tracer IO Trace ->
    {- | The tools available through the portal, read at each call: the
    same list the model's own calls see (an agent's node tools and its
    session tools).
    -}
    IO [ToolRegistration] ->
    ToolPortal
makeToolPortal tracer registrations = portal
  where
    portal :: ToolPortal
    -- Nothing is written to stdout here: under @mcp-server@ it carries the
    -- protocol, and the arguments of a call can hold secrets.
    portal mParentCtx toolCall = do
        startTime <- getCurrentTime
        result <- callToolViaPortal (contramap (PortalCall toolCall) tracer) portal registrations mParentCtx toolCall -- TODO(lucas): clarify stack recursion here
        endTime <- getCurrentTime
        let duration = diffUTCTime endTime startTime

        -- Generate a trace ID (simplified - could use UUID)
        let traceId = Text.pack $ show startTime

        case result of
            Left err -> do
                -- Return error as JSON in the result data
                let errData =
                        Aeson.object
                            [ "error" .= portalErrorText err
                            , "toolName" .= callToolName toolCall
                            ]
                pure $ ToolResult errData duration traceId
            Right callResult -> do
                -- Convert CallResult to JSON for ToolResult
                let resData = callResultToJson callResult
                pure $ ToolResult resData duration traceId

-------------------------------------------------------------------------------
-- Portal Execution
-------------------------------------------------------------------------------

{- | Execute a tool call through the portal.

This function handles the core portal logic:
1. Find the tool by name from registrations
2. Check whitelist if parent context has allowed tools
3. Execute with minimal context (no nested portal to prevent loops)
4. Convert the result

When a parent context is provided, its OS integration fields AND conversation
identifiers are propagated to ensure proper conversation tracking.
-}
callToolViaPortal ::
    Tracer IO ToolRegistration.Trace ->
    ToolPortal ->
    IO [ToolRegistration] ->
    -- | Optional parent context for OS field propagation
    Maybe ToolExecutionContext ->
    ToolCall ->
    IO (Either PortalError (CallResult ToolCall))
callToolViaPortal tracer portal registrations mParentCtx toolCall = do
    regs <- registrations
    -- Find tool by name
    case findToolByName regs (callToolName toolCall) of
        Nothing ->
            pure $ Left $ PortalToolNotFound (callToolName toolCall)
        Just _tool -> do
            -- Find the specific tool with the call context
            case findMatchingTool regs toolCall of
                Nothing ->
                    pure $ Left $ PortalToolNotFound (callToolName toolCall)
                Just matchedTool -> do
                    -- Check whitelist if parent context has allowed tools
                    case mParentCtx of
                        Just parentCtx -> do
                            if not (Ctx.isToolAllowed (callToolName toolCall) parentCtx)
                                then pure $ Left $ PortalToolNotAllowed (callToolName toolCall) (Ctx.ctxAllowedTools parentCtx)
                                else do
                                    -- Execute with OS fields and IDs from parent context
                                    execResult <- executeTool tracer portal mParentCtx matchedTool (callArgs toolCall)
                                    pure $ first PortalExecutionError execResult
                        Nothing -> do
                            -- Execute without parent context (no OS fields, fresh IDs)
                            execResult <- executeTool tracer portal Nothing matchedTool (callArgs toolCall)
                            pure $ first PortalExecutionError execResult

{- | Find a tool registration by tool name.

This looks up the tool by comparing the requested name against the
declared tool names in the registrations.
-}
findToolByName ::
    [ToolRegistration] ->
    -- | Tool name to look up
    Text ->
    Maybe ToolRegistration
findToolByName regs name =
    case filter (matchesName name) regs of
        (r : _) -> Just r
        [] -> Nothing
  where
    matchesName :: Text -> ToolRegistration -> Bool
    matchesName n reg =
        n == reg.declareTool.toolDescriptionName.getToolName

findMatchingTool ::
    [ToolRegistration] ->
    ToolCall ->
    Maybe (Tool ToolCall)
findMatchingTool regs call =
    case concatMap (\r -> maybe [] (: []) (r.findTool call)) regs of
        (t : _) -> Just t
        [] -> Nothing

{- | Execute a tool with a minimal context.

The minimal context has no portal to prevent nested portal calls.
This is a safety measure to avoid potential infinite recursion.

When a parent context is provided, the tool runs with 'portalCallContext':
a call of the caller's session, with its identifiers, OS fields and hooks.

When no parent context is available (Nothing), fresh IDs are generated
for the tool execution.
-}
executeTool ::
    Tracer IO ToolRegistration.Trace ->
    ToolPortal ->
    -- | Optional parent context for OS field propagation
    Maybe ToolExecutionContext ->
    Tool ToolCall ->
    Aeson.Value ->
    IO (Either Text (CallResult ToolCall))
executeTool tracer portal mParentCtx tool args =
    case mParentCtx of
        Just parentCtx -> do
            -- Execute the tool as a call of the caller's session
            result <- try $ tool.toolRun tracer (portalCallContext portal parentCtx) args

            case result of
                Left (e :: SomeException) ->
                    pure $ Left $ Text.pack $ show e
                Right callResult ->
                    pure $ Right callResult
        Nothing -> do
            -- No parent context - generate fresh IDs for standalone execution
            sessId <- newSessionId
            convId <- newConversationId
            turnId <- newTurnId

            let minimalCtx = Ctx.mkMinimalContext sessId convId turnId portal

            -- Execute the tool
            result <- try $ tool.toolRun tracer minimalCtx args

            case result of
                Left (e :: SomeException) ->
                    pure $ Left $ Text.pack $ show e
                Right callResult ->
                    pure $ Right callResult

{- | Hand the calls of these tools, which a client runs, to the client
('Ctx.ctxClientPortal') and wait for its answer. Where there is no client to
ask, the tool itself answers with the reason.

The answer reads like any other tool's: its text, or a JSON value. An image
can't go to a script, and a line says what was left out.
-}
clientToolsPortal :: Set Text -> ToolPortal -> ToolPortal
clientToolsPortal tools portal mCtx call = case mCtx >>= Ctx.ctxClientPortal of
    Just client | call.callToolName `Set.member` tools -> do
        start <- getCurrentTime
        answer <- client.cpAsk (Ctx.ClientAsk call.callToolName call.callArgs 3600)
        end <- getCurrentTime
        pure
            ToolResult
                { resultData = case answer of
                    Right given ->
                        Aeson.object ["type" .= ("success" :: Text), "data" .= forScript given, "toolType" .= ("declared" :: Text)]
                    Left refused ->
                        Aeson.object ["error" .= ("Not run: the client can't be asked for " <> call.callToolName <> ": " <> why refused), "toolName" .= call.callToolName]
                , resultDuration = diffUTCTime end start
                , resultTraceId = "client-" <> call.callToolName
                }
    _ -> portal mCtx call
  where
    why = \case
        Ctx.ClientRefused reason -> reason
        Ctx.ClientSilent reason -> reason

    forScript :: UserToolResponse -> Aeson.Value
    forScript = \case
        TextResponse t -> Aeson.String t
        JsonResponse v -> v
        MediaResponse m -> Aeson.String (leftOut m)
        MixedResponse parts -> Aeson.String (Text.intercalate "\n" (map part parts))
    part = \case
        TextPart t -> t
        MediaPart m -> leftOut m
        PresentedPart p -> presentedModelText p
    leftOut :: MediaAttachment -> Text
    leftOut m = "[" <> m.mediaMimeType <> " left out: a script gets text only]"

{- | The context a tool called through the portal runs with: a call of the
caller's session.

It keeps the caller's identifiers and OS fields, and the session's hooks a
helper tool needs (@todos/helper-call-modes.md@): the mailbox
('Ctx.ctxAwaitMail'), the mail router, spawn-session and the runner's
sub-agent hook (detached @prompt_agent@ makes the child a helper of the
calling session, and @maxDetachedHelpers@ counts it), watch\/unwatch and
cancel. It also keeps what narrows the session's tools (its sandbox, its
parameters, its inherited bindings and derived narrowings) so a tool called
from a script is held to the same as when the model calls it, and the
caller's deadline ('Ctx.ctxDeadline').

It leaves out what belongs to the one call that runs the script: its
progress callback, its child-session report, its resource reporter; and
the tail-call hook, which only the model's own turn may use (a tail call
made from a script is refused, as for a helper that runs in-tool). The
nested call is open to every tool the portal resolves ('Ctx.ctxAllowedTools'
empty): the script's own whitelist has been checked by then.
-}
portalCallContext :: ToolPortal -> ToolExecutionContext -> ToolExecutionContext
portalCallContext portal parentCtx =
    parentCtx
        { Ctx.ctxAgentId = Nothing
        , Ctx.ctxFullSession = Nothing
        , Ctx.ctxMaxDepth = Nothing
        , Ctx.ctxToolPortal = portal
        , Ctx.ctxAllowedTools = []
        , Ctx.ctxParentConversation = Just (Ctx.ctxConversationId parentCtx)
        , Ctx.ctxProgressCallback = Nothing
        , Ctx.ctxRecordChildSession = Nothing
        , Ctx.ctxContinueAs = Nothing
        , Ctx.ctxTurnToolCalls = 0
        , Ctx.ctxResourceReporter = Nothing
        , Ctx.ctxClientPortal = Nothing
        , Ctx.ctxClientCalls = Left (either id (const "it runs outside the agent, and a script that another tool started cannot ask for it. Call it from the script that the model runs.") (Ctx.ctxClientCalls parentCtx))
        }

-------------------------------------------------------------------------------
-- Result Conversion
-------------------------------------------------------------------------------

{- | Convert a CallResult to JSON for the ToolResult.

Different tool types have different result shapes, so we normalize them
to JSON for the portal interface.
-}
callResultToJson :: forall a. CallResult a -> Aeson.Value
callResultToJson (BlobToolSuccess _ bs _) =
    Aeson.object
        [ "type" .= ("blob" :: Text)
        , "data" .= decodeUtf8Lenient bs
        ]
callResultToJson (ToolNotFound _ msg) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= msg
        ]
callResultToJson (BashToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= runScriptErrorText err
        , "toolType" .= ("bash" :: Text)
        ]
callResultToJson (IOToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= runErrorText err
        , "toolType" .= ("io" :: Text)
        ]
callResultToJson r@(McpToolResult _ result) =
    Aeson.object $
        -- The whole result stays in @data@, also when the tool failed.
        (if callResultIsError r then ["type" .= ("error" :: Text), "error" .= Mcp.resultErrorText result] else ["type" .= ("success" :: Text)])
            <> [ "data" .= result
               , "toolType" .= ("mcp" :: Text)
               ]
callResultToJson (McpToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= err
        , "toolType" .= ("mcp" :: Text)
        ]
callResultToJson (OpenAPIToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("openapi" :: Text)
        ]
callResultToJson (OpenAPIToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= err
        , "toolType" .= ("openapi" :: Text)
        ]
callResultToJson (PostgRESToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("postgrest" :: Text)
        ]
callResultToJson (PostgRESToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= err
        , "toolType" .= ("postgrest" :: Text)
        ]
callResultToJson (SqliteToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("sqlite" :: Text)
        ]
callResultToJson (SqliteToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= Sqlite.queryErrorText err
        , "toolType" .= ("sqlite" :: Text)
        ]
callResultToJson (SystemToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("system" :: Text)
        ]
callResultToJson (SystemToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= System.queryErrorText err
        , "toolType" .= ("system" :: Text)
        ]
-- Through the portal (a Lua script calling the tool) the file reaches the
-- script, not the user: it gets the line the model would, without the bytes.
callResultToJson (PresentedFileResult _ p) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= presentedModelText p
        , "toolType" .= ("system" :: Text)
        ]
callResultToJson (DeveloperToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool" :: Text)
        ]
callResultToJson (DeveloperToolSpecResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-spec" :: Text)
        ]
callResultToJson (DeveloperToolAgentValidationResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-agent-validation" :: Text)
        ]
callResultToJson (DeveloperToolCreateResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-create" :: Text)
        ]
callResultToJson (DeveloperToolReadFileRangeResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-read-file-range" :: Text)
        ]
callResultToJson (DeveloperToolWriteFileRangeResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-write-file-range" :: Text)
        ]
callResultToJson (DeveloperToolPatchResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-patch" :: Text)
        ]
callResultToJson (DeveloperToolDirectoryListingResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-directory-listing" :: Text)
        ]
callResultToJson (DeveloperToolSearchResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("devtool-search-files" :: Text)
        ]
callResultToJson (DeveloperToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= developerErrorText err
        , "toolType" .= ("devtool-err" :: Text)
        ]
callResultToJson (LuaToolResult _ result) =
    Aeson.object
        [ "type" .= ("success" :: Text)
        , "data" .= result
        , "toolType" .= ("lua" :: Text)
        ]
callResultToJson (LuaToolError _ err) =
    Aeson.object
        [ "type" .= ("error" :: Text)
        , "error" .= err
        , "toolType" .= ("lua" :: Text)
        ]

