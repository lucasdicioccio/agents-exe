{-# LANGUAGE OverloadedRecordDot #-}

module System.Agents.Tools.Base where

-------------------------------------------------------------------------------
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Text as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LText
import qualified Network.JSONRPC as Rpc
import Prod.Tracer (Tracer)

import qualified System.Agents.MCP.Base as Mcp
import qualified System.Agents.MCP.Client as McpClient
import System.Agents.Media.Types (MediaAttachment (..), MediaType, PresentedFile (..))
import qualified System.Agents.Tools.Bash as BashTools
import System.Agents.Tools.Context (ToolExecutionContext)
import qualified System.Agents.Tools.DeveloperToolbox as DeveloperTools
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.LuaToolbox.Catalog (LuaFunction (..), LuaModule (..), LuaToolModules (..), ModuleCall (..), moduleCall)
import qualified System.Agents.Tools.McpToolbox as McpTools
import System.Agents.Tools.OpenAPI.Types (ToolResult)
import qualified System.Agents.Tools.PostgREST.Types as PostgRESTypes
import qualified System.Agents.Tools.SqliteToolbox as SqliteTools
import qualified System.Agents.Tools.SystemToolbox as SystemTools

-------------------------------------------------------------------------------

{- | Definition of a tool, parameterized by the call type.

The 'toolRun' function receives a 'ToolExecutionContext' instead of a generic
runtime value. This provides tools with access to session metadata (session ID,
conversation ID, turn ID, etc.) without exposing these details to the LLM.
-}
data Tool trace call
    = Tool
    { toolDef :: ToolDef
    , toolRun :: Tracer IO trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult call)
    }

{- | Tool definition without the execution function.
Used for identifying and describing the tool.
-}
data ToolDef
    = BashTool !BashTools.ScriptDescription
    | MCPTool !McpTools.ToolDescription
    | IOTool !IOTools.IOScriptDescription
    | -- | Toolbox name and operation ID
      OpenAPITool !Text !Text
    | -- | Toolbox name and table path
      PostgRESTool !Text !Text
    | -- | SQLite tool description
      SqliteTool !SqliteTools.ToolDescription
    | -- | System tool description
      SystemTool !SystemTools.ToolDescription
    | -- | Developer tool description
      DeveloperTool !DeveloperTools.ToolDescription
    | -- | Lua tool: toolbox name (Lua scripts are anonymous) and enabled modules
      LuaTool !Text ![LuaModule]
    | -- | Meta tool: operation type (activate, deactivate, discover, skill-describe, skill-script)
      MetaTool !Text
    | -- | Skill script tool: the script's path and its describe output
      SkillScriptTool !BashTools.ScriptDescription
    | {- | A tool declared by schema only, in the named declared toolbox: its
      calls are always deferred, so it has nothing to run
      ("System.Agents.Base.DeclaredToolboxDescription").
      -}
      DeclaredTool !Text
    deriving (Show)

-------------------------------------------------------------------------------

{- | Result of a tool call.

This type represents the various outcomes that can occur when executing
a tool through the agent system. Each constructor pairs the call context
with the specific result or error type.
-}
data CallResult call
    = -- | Successful execution returning raw bytes with optional media type hint
      BlobToolSuccess call ByteString (Maybe MediaType)
    | -- | Tool was not found in the registered tools; the text is the message
      -- the model gets (see 'toolNotFoundMessage')
      ToolNotFound call Text
    | -- | Bash script execution failed
      BashToolError call BashTools.RunScriptError
    | -- | IO tool execution failed
      IOToolError call IOTools.RunError
    | -- | MCP tool executed successfully with structured result
      McpToolResult call Mcp.CallToolResult
    | -- | MCP tool execution failed
      McpToolError call String
    | -- | OpenAPI tool executed successfully with structured result
      OpenAPIToolResult call ToolResult
    | -- | OpenAPI tool execution failed
      OpenAPIToolError call String
    | -- | PostgREST tool executed successfully with structured result
      PostgRESToolResult call PostgRESTypes.ToolResult
    | -- | PostgREST tool execution failed
      PostgRESToolError call String
    | -- | SQLite tool executed successfully with query results
      SqliteToolResult call SqliteTools.QueryResult
    | -- | SQLite tool execution failed
      SqliteToolError call SqliteTools.QueryError
    | -- | System tool executed successfully with query results
      SystemToolResult call SystemTools.QueryResult
    | -- | System tool execution failed
      SystemToolError call SystemTools.QueryError
    | -- | A file the system toolbox's @show_file@ presented to the user
      PresentedFileResult call PresentedFile
    | -- | Developer tool validation result
      DeveloperToolResult call DeveloperTools.ValidationResult
    | -- | Developer tool spec result
      DeveloperToolSpecResult call Text
    | -- | Developer tool agent validation result
      DeveloperToolAgentValidationResult call DeveloperTools.AgentValidationResult
    | -- | Developer tool create result
      DeveloperToolCreateResult call DeveloperTools.CreateResult
    | -- | Developer tool read file range result
      DeveloperToolReadFileRangeResult call DeveloperTools.ReadFileRangeResult
    | -- | Developer tool write file range result
      DeveloperToolWriteFileRangeResult call DeveloperTools.WriteFileRangeResult
    | -- | Developer tool patch file result
      DeveloperToolPatchResult call DeveloperTools.PatchResult
    | -- | Developer tool directory listing result
      DeveloperToolDirectoryListingResult call DeveloperTools.DirectoryListingResult
    | -- | Developer tool search-files result
      DeveloperToolSearchResult call DeveloperTools.SearchResult
    | -- | Developer tool execution failed
      DeveloperToolError call DeveloperTools.DeveloperToolError
    | -- | Lua tool executed successfully with result
      LuaToolResult call Aeson.Value -- NOTE: the Aeson.Value is an array of results, or when the script printed, an object with that array in @values@ and the text in @printed@
    | -- | Lua tool execution failed
      LuaToolError call Text
    deriving (Show)

-------------------------------------------------------------------------------

-- | What a call of an MCP tool came to.
mcpCallResult :: call -> McpClient.ToolCallResponse -> CallResult call
mcpCallResult call response = case response of
    Just (Right rsp) -> McpToolResult call rsp.getCallToolResult
    Just (Left (Rpc.ErrorObj msg code details)) ->
        McpToolError call $
            mconcat ["the MCP server refused the call: ", msg, " (code ", show code, ")", detailed details]
    Just (Left (Rpc.ErrorVal v)) ->
        McpToolError call $ "the MCP server refused the call" <> detailed v
    Nothing ->
        McpToolError call "no answer from the MCP server: it has stopped, or what it answered is not a tool result"
  where
    detailed v = case v of
        Aeson.Null -> ""
        Aeson.String txt -> ": " <> Text.unpack txt
        _ -> ": " <> LText.unpack (Aeson.encodeToLazyText v)

{- | Whether a result is a failure of the call (any @...Error@, a tool not
found, an MCP result flagged @isError@).
-}
callResultIsError :: CallResult call -> Bool
callResultIsError c = case c of
    BlobToolSuccess{} -> False
    McpToolResult _ r -> r.isError == Just True
    OpenAPIToolResult{} -> False
    PostgRESToolResult{} -> False
    SqliteToolResult{} -> False
    SystemToolResult{} -> False
    PresentedFileResult{} -> False
    DeveloperToolResult{} -> False
    DeveloperToolSpecResult{} -> False
    DeveloperToolAgentValidationResult{} -> False
    DeveloperToolCreateResult{} -> False
    DeveloperToolReadFileRangeResult{} -> False
    DeveloperToolWriteFileRangeResult{} -> False
    DeveloperToolPatchResult{} -> False
    DeveloperToolDirectoryListingResult{} -> False
    DeveloperToolSearchResult{} -> False
    LuaToolResult{} -> False
    _ -> True

-- | Explicit helper to map on the result of a CallResult.
mapCallResult :: (a -> b) -> CallResult a -> CallResult b
mapCallResult f c =
    case c of
        (ToolNotFound v msg) -> ToolNotFound (f v) msg
        (BashToolError v e) -> BashToolError (f v) e
        (IOToolError v e) -> IOToolError (f v) e
        (BlobToolSuccess v b m) -> BlobToolSuccess (f v) b m
        (McpToolResult v b) -> McpToolResult (f v) b
        (McpToolError v b) -> McpToolError (f v) b
        (OpenAPIToolResult v r) -> OpenAPIToolResult (f v) r
        (OpenAPIToolError v e) -> OpenAPIToolError (f v) e
        (PostgRESToolResult v r) -> PostgRESToolResult (f v) r
        (PostgRESToolError v e) -> PostgRESToolError (f v) e
        (SqliteToolResult callCtx r) -> SqliteToolResult (f callCtx) r
        (SqliteToolError callCtx e) -> SqliteToolError (f callCtx) e
        (SystemToolResult v r) -> SystemToolResult (f v) r
        (SystemToolError v e) -> SystemToolError (f v) e
        (PresentedFileResult v p) -> PresentedFileResult (f v) p
        (DeveloperToolResult v r) -> DeveloperToolResult (f v) r
        (DeveloperToolSpecResult v r) -> DeveloperToolSpecResult (f v) r
        (DeveloperToolAgentValidationResult v r) -> DeveloperToolAgentValidationResult (f v) r
        (DeveloperToolCreateResult v r) -> DeveloperToolCreateResult (f v) r
        (DeveloperToolReadFileRangeResult v r) -> DeveloperToolReadFileRangeResult (f v) r
        (DeveloperToolWriteFileRangeResult v r) -> DeveloperToolWriteFileRangeResult (f v) r
        (DeveloperToolPatchResult v r) -> DeveloperToolPatchResult (f v) r
        (DeveloperToolDirectoryListingResult v r) -> DeveloperToolDirectoryListingResult (f v) r
        (DeveloperToolSearchResult v r) -> DeveloperToolSearchResult (f v) r
        (DeveloperToolError v e) -> DeveloperToolError (f v) e
        (LuaToolResult v r) -> LuaToolResult (f v) r
        (LuaToolError v e) -> LuaToolError (f v) e

-- | Explicit helper to map on the results a Tool makes.
mapToolResult :: (a -> b) -> Tool tr a -> Tool tr b
mapToolResult f (Tool d run) =
    Tool d (\tracer ctx v -> fmap (mapCallResult f) (run tracer ctx v))

-------------------------------------------------------------------------------

{- | Extracts the call definition out of a CallResut.
Note that a result is always bound to a CallResut, thus this function is total.
-}
extractCall :: CallResult call -> call
extractCall (ToolNotFound c _) = c
extractCall (BashToolError c _) = c
extractCall (IOToolError c _) = c
extractCall (BlobToolSuccess c _ _) = c
extractCall (McpToolResult c _) = c
extractCall (McpToolError c _) = c
extractCall (OpenAPIToolResult c _) = c
extractCall (OpenAPIToolError c _) = c
extractCall (PostgRESToolResult c _) = c
extractCall (PostgRESToolError c _) = c
extractCall (SqliteToolResult c _) = c
extractCall (SqliteToolError c _) = c
extractCall (SystemToolResult c _) = c
extractCall (SystemToolError c _) = c
extractCall (PresentedFileResult c _) = c
extractCall (DeveloperToolResult c _) = c
extractCall (DeveloperToolSpecResult c _) = c
extractCall (DeveloperToolAgentValidationResult c _) = c
extractCall (DeveloperToolCreateResult c _) = c
extractCall (DeveloperToolReadFileRangeResult c _) = c
extractCall (DeveloperToolWriteFileRangeResult c _) = c
extractCall (DeveloperToolDirectoryListingResult c _) = c
extractCall (DeveloperToolSearchResult c _) = c
extractCall (DeveloperToolPatchResult c _) = c
extractCall (DeveloperToolError c _) = c
extractCall (LuaToolResult c _) = c
extractCall (LuaToolError c _) = c

-------------------------------------------------------------------------------
-- Byte Counting Helpers
-------------------------------------------------------------------------------

{- | Calculate the byte size of a tool response for tracking purposes.

This function converts various tool result types to their JSON representation
and returns the size in bytes. Used for byte usage tracking in sessions.

Note: For BlobToolSuccess, we count the raw ByteString length directly.
For other result types, we encode to JSON and count the bytes.
-}
callResultByteSize :: CallResult call -> Int
callResultByteSize (BlobToolSuccess _ bs _) =
    -- Raw bytes - count the ByteString length directly
    BS.length bs
callResultByteSize (ToolNotFound _ msg) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String msg)))
callResultByteSize (BashToolError _ _) =
    -- Encode error details as JSON and count
    -- The actual error will be serialized when stored
    100 -- Approximate, actual size depends on error details
callResultByteSize (IOToolError _ _) =
    100 -- Approximate
callResultByteSize (McpToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (McpToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (Text.pack err))))
callResultByteSize (OpenAPIToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (OpenAPIToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (Text.pack err))))
callResultByteSize (PostgRESToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (PostgRESToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (Text.pack err))))
callResultByteSize (SqliteToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (SqliteToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (SqliteTools.queryErrorText err))))
callResultByteSize (SystemToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (SystemToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (SystemTools.queryErrorText err))))
callResultByteSize (PresentedFileResult _ p) =
    -- what is stored: the base64 bytes
    Text.length p.presentedMedia.mediaBase64Data
callResultByteSize (DeveloperToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolSpecResult _ content) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String content)))
callResultByteSize (DeveloperToolAgentValidationResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolCreateResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolReadFileRangeResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolWriteFileRangeResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolDirectoryListingResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolSearchResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolPatchResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (DeveloperToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String (DeveloperTools.developerErrorText err))))
callResultByteSize (LuaToolResult _ result) =
    fromIntegral (LByteString.length (Aeson.encode result))
callResultByteSize (LuaToolError _ err) =
    fromIntegral (LByteString.length (Aeson.encode (Aeson.String err)))

{- | Calculate total bytes for a list of tool responses.

Helper function for calculating tool byte usage when processing
multiple tool results in a single step.
-}
sumToolResponseBytes :: [CallResult call] -> Int
sumToolResponseBytes = sum . map callResultByteSize


-------------------------------------------------------------------------------

{- | The message of a 'ToolNotFound' result for a call to @called@, given the
names of the registered tools. It names the closest registered tool (see
'closestToolName'), so the model can correct itself in one step, or lists
the registered tools when none is close.

Models also call a module of a Lua toolbox as if it were a tool (@fs@,
@fs.read@, @fs_read@). For a module of one of the given Lua tools, which are
among the registered ones, the message shows the script to call that tool with.

An agent that calls helpers is not given @describe_agent@ and @derive_agent@
unless its file asks for them: for these two the message names the setting.
-}
toolNotFoundMessage :: [LuaToolModules] -> Text -> [Text] -> Text
toolNotFoundMessage luaTools called registered =
    "Tool not found: " <> called <> ". " <> hint
  where
    asModule = moduleCall luaTools called
    hint
        | called `elem` ["io_describe_agent", "io_derive_agent"]
        , any ("io_prompt_agent_" `Text.isPrefixOf`) registered =
            "Narrowing helpers is off for this agent, unless its file sets \"narrowableHelpers\": true. Call a helper's tool without 'bindings', 'with' and 'as'."
        | otherwise = closest
    closest = case (asModule, closestToolName called registered) of
        (Just (KnownCall tool m f), _) -> isModule m <> ". " <> callWith tool <> ": " <> f.functionExample
        (_, Just best) -> "Did you mean " <> best <> "?"
        (Just (UnknownFunction tool m), Nothing) ->
            registeredTools
                <> " "
                <> isModule m
                <> ", its functions are: "
                <> Text.intercalate ", " (map functionName m.moduleFunctions)
                <> ". "
                <> callWith tool
                <> Text.concat [", for example: " <> f.functionExample | f <- take 1 m.moduleFunctions]
        (Nothing, Nothing)
            | null registered -> "No tools are registered."
            | otherwise -> registeredTools
    registeredTools = "Registered tools: " <> Text.intercalate ", " registered <> "."
    isModule :: LuaModule -> Text
    isModule m = m.moduleName <> " is a module of the Lua toolbox"
    callWith :: LuaToolModules -> Text
    callWith tool = "Call " <> tool.luaToolName <> " with a script"

{- | The registered tool a call to an unknown name most likely meant.

A developer toolbox tool used to be @developer_{Name}_developer_tools@ and
is now @developer_{Name}@ (or @{Name}@ when Name is @developer@ or starts
with @developer_@), so an old name maps to its new one when that is
registered. Otherwise it is the registered name at the smallest edit
distance (ignoring case), if that distance is small for the names' length;
ties go to the first registered.
-}
closestToolName :: Text -> [Text] -> Maybe Text
closestToolName called registered =
    case filter (`elem` registered) renamed of
        (n : _) -> Just n
        [] -> case [n | (d, n) <- scored, d == bestDistance] of
            (n : _) | bestDistance <= threshold n -> Just n
            _ -> Nothing
  where
    renamed = case Text.stripSuffix "_developer_tools" called of
        Nothing -> []
        Just new -> new : maybe [] pure (Text.stripPrefix "developer_" new)
    lowered = Text.toLower called
    scored = [(editDistance lowered (Text.toLower n), n) | n <- registered]
    bestDistance = minimum (maxBound : map fst scored)
    threshold n = max 1 (min (Text.length called) (Text.length n) `div` 3)

-- | Levenshtein distance between two texts.
editDistance :: Text -> Text -> Int
editDistance a b = last (foldl step [0 .. length bs] as)
  where
    as = Text.unpack a
    bs = Text.unpack b
    step prev@(p : ps) x = scanl compute (p + 1) (zip3 bs prev ps)
      where
        compute left (y, diag, up) = minimum [left + 1, up + 1, diag + if x == y then 0 else 1]
    step [] _ = []
