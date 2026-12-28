{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tool portal module for LuaToolbox.

This module exposes the ToolPortal to Lua scripts, allowing them to call
other tools (bash, sqlite, http, etc.) directly from within the sandbox.

Security features:
* Tool whitelist enforcement - only allowed tools can be called
* Empty whitelist means NO tools allowed (secure default)
* Portal availability check - returns "not-found" if no portal configured
* All calls are traced for debugging and auditing

Context Propagation:
When a Lua script is executed as part of a tool call, the parent context
(containing OS World and EventQueue for TUI visibility) is captured and
passed through to nested tool calls. This enables subcall conversations
initiated from Lua to be visible in the TUI.

Lua API:

> local tools = require("tools")
> local result = tools.call("bash", {command = "echo hello"})
>
> if result.status ~= "ok" then return {error = result.error} end
> print(result.output)
>
> -- List available tools
> local availableTools = tools.list()
> for i, toolName in ipairs(availableTools) do
>     print("Tool: " .. toolName)
> end

The result table from tools.call has the following structure:
* status: "ok" | "error" | "not-found" | "not-allowed"
* output: what the tool gave, when the status is "ok". For a script tool, the
  table its text stands for when that is a JSON object or array, else the text
  (see 'readyToUse'; 'mcpOutput' for an MCP tool)
* error: the message, when the status is not "ok"
* result_txt: the same as a JSON string, whose @data@ is the output as the tool
  gave it (the exact text of a script tool) and @error@ the message; or the
  plain message when the tool was not called
* duration: execution time in seconds (number, optional)
* trace_id: trace identifier string (optional)

The tools.list() function returns an array of tool name strings.
-}
module System.Agents.Tools.LuaToolbox.Modules.Tools (
    ToolsConfig (..),
    ToolsTrace (..),
    registerToolsModule,
) where

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Text as AesonText
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified HsLua as Lua
import Prod.Tracer (Tracer (..), runTracer)

import qualified System.Agents.MCP.Base as Mcp
import System.Agents.Tools.Context (ToolCall (..), ToolExecutionContext, ToolPortal, ToolResult (..))
import System.Agents.Tools.LuaToolbox.Modules.Json (aesonToLuaValue, decodeJson)
import System.Agents.Tools.LuaToolbox.Stop (Stop, bounded)
import System.Agents.Tools.LuaToolbox.Utils (argText, luaToJsonValue, pushModuleFunction)

stackIdxToInt :: Lua.StackIndex -> Int
stackIdxToInt (Lua.StackIndex n) = fromIntegral n

getStackInt :: Lua.StackIndex -> Int
getStackInt = stackIdxToInt

{- | Trace events for tool portal operations.

These events allow tracking of all tool calls through the portal for
debugging, auditing, and monitoring purposes.
-}
data ToolsTrace
    = -- | Tool call initiated
      ToolsCallTrace !Text !Aeson.Value
    | -- | Tool call completed with result
      ToolsResultTrace !Text !Text !Aeson.Value
    | -- | Tool call blocked (not in whitelist)
      ToolsBlockedTrace !Text ![Text]
    deriving (Show, Eq)

{- | Tools module configuration.

Security defaults:
* Empty allowedTools means NO tools allowed (secure default)

Example:
@
ToolsConfig
    { toolsAllowedTools = ["bash", "sqlite_memory_query", "http_get"]
    }
@
-}
data ToolsConfig = ToolsConfig
    { toolsAllowedTools :: [Text]
    -- ^ Whitelist of allowed tool names. If empty, NO tools are allowed (secure default).
    }
    deriving (Show, Eq)

{- | Register the tools module in the Lua state.

The parent context is captured in the closure and passed to nested tool calls,
enabling OS integration fields (World, EventQueue) to propagate for TUI visibility.
-}
registerToolsModule ::
    Tracer IO ToolsTrace ->
    Stop ->
    Lua.State ->
    ToolsConfig ->
    -- | Parent execution context for OS field propagation
    ToolExecutionContext ->
    ToolPortal ->
    IO ()
registerToolsModule tracer stop lstate config parentCtx portal = Lua.runWith lstate $ do
    Lua.newtable

    Lua.pushName "call"
    pushModuleFunction (luaCall tracer stop config parentCtx portal)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "list"
    pushModuleFunction (luaList config)
    Lua.settable (Lua.nthTop 3)

    Lua.setglobal (Lua.Name "tools")

{- | Lua function to list available tools.
Usage: tools.list() -> array of tool name strings
Returns an array containing all tool names in the allowed whitelist.
-}
luaList ::
    ToolsConfig ->
    Lua.LuaE Lua.Exception Lua.NumResults
luaList config = do
    -- Pop any arguments (ignore them)
    top <- Lua.gettop
    Lua.pop (getStackInt top)

    -- Create result array table
    Lua.newtable

    -- Add each allowed tool to the array
    let allowedTools = toolsAllowedTools config
    mapM_ (\(idx, toolName) -> pushToolName (idx + 1) toolName) (zip [0 ..] allowedTools)

    -- Return the array
    pure 1
  where
    pushToolName :: Int -> Text -> Lua.LuaE Lua.Exception ()
    pushToolName idx toolName = do
        Lua.pushinteger (fromIntegral idx)
        Lua.pushstring (Text.encodeUtf8 toolName)
        Lua.settable (Lua.nthTop 3)

{- | Lua function to call a tool through the portal.
Usage: tools.call(toolName, payload) -> result table

The payload is the tool's arguments, so an empty table is sent as @{}@, and so
is no payload at all ('toolArguments'). An explicit @nil@ is sent as @null@: it
is more often a misspelled variable than a wish to pass nothing.

The parent context is passed to the portal, enabling OS integration fields
(World, EventQueue) to propagate to nested tool calls for TUI visibility.

The call is cancelled when the script is stopped, like a call the model made.
-}
luaCall ::
    Tracer IO ToolsTrace ->
    Stop ->
    ToolsConfig ->
    -- | Parent execution context for OS field propagation
    ToolExecutionContext ->
    ToolPortal ->
    Lua.LuaE Lua.Exception Lua.NumResults
luaCall tracer stop config parentCtx portal = do
    top <- Lua.gettop
    let topInt = getStackInt top

    if topInt < 1
        then do
            Lua.pop topInt
            pushErrorResult "error" "Usage: tools.call(toolName, payload)"
            pure 1
        else do
            -- Get tool name from first argument
            toolName <- argText (Lua.nthBottom 1)
            -- Get payload table from second argument, if there is one
            payloadValue <-
                if topInt < 2
                    then pure (Aeson.object [])
                    else toolArguments <$> luaTableToAeson (Lua.nthBottom 2)
            Lua.pop topInt

            -- Check whitelist (empty list = no tools allowed)
            if not (isToolAllowed config toolName)
                then do
                    liftIO $ runTracer tracer (ToolsBlockedTrace toolName (toolsAllowedTools config))
                    pushErrorResult "not-allowed" (notAllowedMessage config toolName)
                    pure 1
                else do
                    -- Execute the tool call through portal with parent context
                    liftIO $ runTracer tracer (ToolsCallTrace toolName payloadValue)
                    result <- liftIO $ bounded stop $ callToolThroughPortal portal parentCtx toolName payloadValue
                    liftIO $ runTracer tracer (ToolsResultTrace toolName (resultStatus result) (resultData result))
                    pushToolResult result
                    pure 1

{- | A tool's arguments are an object. An empty Lua table says nothing of
being a list or an object, and becomes @[]@ elsewhere; as the arguments it is
@{}@. Tables inside it, and lists with elements, are left as they are.
-}
toolArguments :: Aeson.Value -> Aeson.Value
toolArguments (Aeson.Array items) | null items = Aeson.object []
toolArguments value = value

-- | Why a tool cannot be called, with the names that can.
notAllowedMessage :: ToolsConfig -> Text -> Text
notAllowedMessage config toolName =
    "Tool '" <> toolName <> "' not in allowed whitelist" <> case toolsAllowedTools config of
        [] -> " (no tool is allowed)"
        names -> "; tools you can call: " <> Text.intercalate ", " names

{- | Check if a tool is in the allowed whitelist.
Empty whitelist means NO tools are allowed (secure default).
-}
isToolAllowed :: ToolsConfig -> Text -> Bool
isToolAllowed config toolName =
    -- Empty allowed list means no tools allowed (secure default)
    not (null (toolsAllowedTools config)) && toolName `elem` toolsAllowedTools config

{- | Call a tool through the portal with parent context propagation.

The parent context is passed to the portal, enabling OS integration fields
(World, EventQueue) to propagate to nested tool calls for TUI visibility.
-}
callToolThroughPortal :: ToolPortal -> ToolExecutionContext -> Text -> Aeson.Value -> IO ToolResult
callToolThroughPortal portal parentCtx toolName args = do
    let toolCall =
            ToolCall
                { callToolName = toolName
                , callArgs = args
                }
    -- Pass parent context to portal for OS field propagation
    portal (Just parentCtx) toolCall

-- | Extract result status string from a ToolResult.
resultStatus :: ToolResult -> Text
resultStatus result =
    -- Check if result contains an error indicator
    case resultData result of
        Aeson.Object obj ->
            case KeyMap.lookup "error" obj of
                Just _ -> "error"
                Nothing -> "ok"
        _ -> "ok"

{- | Push the result of a call that reached the tool.

@output@ is there only when the call did not fail, and @error@ only when it
did, so that a script can't take a failure for the tool's output.
-}
pushToolResult :: ToolResult -> Lua.LuaE Lua.Exception ()
pushToolResult result =
    pushResultTable
        [ ("status", pushText (resultStatus result))
        , outcome
        , ("result_txt", pushText (encodeText (resultData result)))
        , ("duration", Lua.pushnumber (realToFrac (resultDuration result)))
        , ("trace_id", pushText (resultTraceId result))
        ]
  where
    outcome = case resultData result of
        Aeson.Object obj
            | Just err <- KeyMap.lookup "error" obj -> ("error", pushText (errorText err))
            | KeyMap.lookup "toolType" obj == Just "mcp"
            , Just (Aeson.Success given) <- Aeson.fromJSON <$> KeyMap.lookup "data" obj ->
                ("output", aesonToLuaValue (mcpOutput given))
            | Just output <- KeyMap.lookup "data" obj -> ("output", aesonToLuaValue (readyToUse output))
        other -> ("output", aesonToLuaValue (readyToUse other))
    errorText (Aeson.String message) = message
    errorText err = encodeText err
    encodeText = LazyText.toStrict . AesonText.encodeToLazyText

{- | A tool's output as a script wants it: when it is the text of a JSON object
or array, that value; anything else as it is.

A text that is another JSON value stays the text the tool printed: a version
@1.10@ or an id @007@ is not a number, @null@ is not a missing output, and Lua
computes with the text of a number anyway.
-}
readyToUse :: Aeson.Value -> Aeson.Value
readyToUse output = case output of
    Aeson.String txt
        | Just (c, _) <- Text.uncons (Text.dropWhile (`elem` (" \t\r\n" :: String)) txt)
        , c == '{' || c == '['
        , Right value <- decodeJson (Text.encodeUtf8 txt) ->
            value
    _ -> output

{- | The output of an MCP tool: the structured content when the server gave
some, else the text, read as any other tool's. A result that holds something
else than text (an image, a resource) is left whole, for the script to pick from.
-}
mcpOutput :: Mcp.CallToolResult -> Aeson.Value
mcpOutput result = case (Mcp.structuredContent result, Mcp.resultText result) of
    (Just structured, _) -> structured
    (Nothing, Just txt) -> readyToUse (Aeson.String txt)
    (Nothing, Nothing) -> Aeson.toJSON result

-- | Push the result of a call that did not reach a tool.
pushErrorResult :: Text -> Text -> Lua.LuaE Lua.Exception ()
pushErrorResult status message =
    pushResultTable
        [ ("status", pushText status)
        , ("error", pushText message)
        , ("result_txt", pushText message)
        ]

-- | Push a table of the given fields, each with what pushes its value.
pushResultTable :: [(Lua.Name, Lua.LuaE Lua.Exception ())] -> Lua.LuaE Lua.Exception ()
pushResultTable fields = do
    Lua.newtable
    forM_ fields $ \(name, pushValue) -> do
        Lua.pushName name
        pushValue
        Lua.settable (Lua.nthTop 3)

pushText :: Text -> Lua.LuaE Lua.Exception ()
pushText = Lua.pushstring . Text.encodeUtf8

-- | Convert a Lua table at the given index to an Aeson Value.
luaTableToAeson :: Lua.StackIndex -> Lua.LuaE Lua.Exception Aeson.Value
luaTableToAeson idx = do
    -- Use the standard luaToJsonValue conversion from Utils
    -- First, we need to push a copy of the table/value to the top
    Lua.pushvalue idx
    ret <- luaToJsonValue
    Lua.pop 1
    pure ret
