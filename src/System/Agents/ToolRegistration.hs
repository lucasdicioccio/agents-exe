{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Defines an LLM tool registration.

This module provides functionality for registering tools with the LLM system.
It supports registration of various tool types:

* Bash tools - External scripts executed in separate processes
* IO tools - Haskell functions executed in-process
* MCP tools - Tools exposed via Model Context Protocol
* OpenAPI tools - Tools generated from OpenAPI specifications
* PostgREST tools - Tools generated from PostgREST database APIs
* SQLite tools - Tools for executing SQL queries against SQLite databases
* System tools - Tools for gathering system information and file attachment
* Developer tools - Tools for writing/validating agents and tools
* Lua tools - Sandboxed Lua scripts for tool orchestration

For OpenAPI tools, special handling is done for name normalization:
OpenAPI operation IDs may contain invalid characters (dots, slashes, etc.)
which are normalized to LLM-safe names. The 'NameMapping' system maintains bidirectional mapping between normalized and original names.
-}
module System.Agents.ToolRegistration (
    -- * Core types
    Tool,
    Trace (..),
    ToolRegistration (..),
    toolDeclaredBackground,
    toolDeclaredResources,
    toolIsDeclared,

    -- * Registration functions
    registerBashToolInLLM,
    registerBashToolInLLMWith,
    registerBashToolsInLLMWith,
    runOnHost,
    registerCapabilityToolInLLMWith,
    tagBackendResult,
    registerProcessesTool,
    processesToolName,
    registerIOScriptInLLM,
    registerMcpToolInLLM,
    registerOpenAPIToolInLLM,
    registerOpenAPITools,
    registerOpenAPITool,
    registerPostgRESToolInLLM,
    registerPostgRESTools,
    registerPostgRESTool,
    registerSqliteTool,
    registerSqliteTools,
    registerSystemTool,
    registerSystemTools,
    registerDeveloperTool,
    registerDeveloperTools,
    registerLuaTool,
    registerLuaTools,
    registerDeclaredTool,
    registerDeclaredTools,
    declaredToolParams,

    -- * Naming policies
    io2LLMName,
    bash2LLMName,
    mcp2LLMName,
    openapi2LLMName,
    postgrest2LLMName,
    capToolName,
    maxToolNameLength,
    sqlite2LLMName,
    system2LLMName,
    developer2LLMName,
    lua2LLMName,

    -- * Tool builders
    luaTool,

    -- * Schema helpers
    mapArg,
) where

import qualified System.Agents.Tools.DirectoryListing as DirectoryListing
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Crypto.Hash (Digest, SHA256 (..), hashWith)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64 as B64
import Data.ByteString.Lazy (toStrict)
import Data.Foldable (toList)
import qualified Data.List as List
import Data.Foldable.WithIndex (ifoldl')
import qualified Data.Map.Strict as Map
import qualified Data.Scientific as Scientific
import qualified Data.Maybe as Maybe
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import Prod.Tracer (Tracer, contramap)
import qualified Prod.Tracer as Prod
import System.Agents.Base (
    ConversationId (..),
    DeclaredToolSpec (..),
    DeclaredToolboxDescription (..),
    DeveloperToolCapability (..),
    DeveloperToolboxDescription (..),
    LuaHttpMode (..),
    LuaToolboxDescription (..),
    luaToolboxEffectiveDeniedHosts,
    luaToolboxEffectiveHttpMode,
    SqliteSharing (..),
    SqliteToolboxDescription (..),
    SqliteVersioningConfig (..),
    SystemToolCapability (..),
    SystemToolboxDescription (..),
 )
import qualified System.Agents.LLMs.OpenAI as OpenAI
import qualified System.Agents.MCP.Base as Mcp
import System.Agents.Media.Types (decodeMostlyText)
import qualified System.Agents.MCP.Client as McpClient
import System.Agents.ToolSchema
import System.Agents.Tools.Activation (Activation (..))
import System.Agents.Tools.Arguments (Arg, ArgType (..), argsOfProperties, checkArguments, decodeArguments, invalidArguments, missingArgument, optional, quoted, required)
import System.Agents.Tools.Base (
    CallResult (..),
    ToolDef (..),
    mapToolResult,
 )
import qualified System.Agents.Tools.Base as ToolBase
import System.Agents.Tools.Bash (ScriptArg (..), ScriptArgArity (..), ScriptDescription (..))
import qualified System.Agents.Tools.Bash as BashTools
import System.Agents.Tools.ScriptProcess (ProcessBackground)
import System.Agents.Tools.ScriptRuntime (getToolRuntimeConfig)
import System.Agents.Tools.ScriptProcess (ProcessInput (..), ProcessMode (..), ScriptProcess (..))
import qualified System.Agents.Tools.ScriptService as Service
import System.Agents.Tools.ScriptTypes (scriptBackgroundOf, scriptProcessOf)
import System.Agents.Tools.Context (ToolCall, ToolExecutionContext)
import qualified System.Agents.Budget.Run as Budget
import qualified System.Agents.Budget.Session as BudgetSession
import qualified Data.UUID as UUID
import System.Agents.Budget.Types (ResourceDecl, validateResources)
import System.Agents.Tools.ResourceReport (ResourceReporter (..), mcpResourcesKey, mcpResultResources)
import qualified System.Agents.Tools.Context as Context
import qualified System.Agents.Tools.DeveloperToolbox as DeveloperTools
import qualified System.Agents.Tools.ToolFs as ToolFs
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.Tools.IO (IOScript (..), IOScriptDescription (..))
import qualified System.Agents.Tools.IO as IOTools
import qualified System.Agents.Tools.LuaToolbox as LuaTools
import qualified System.Agents.Tools.LuaToolbox.Catalog as LuaCatalog
import System.Agents.Tools.McpToolbox (mcpActivation)
import qualified System.Agents.Tools.McpToolbox as McpTools
import System.Agents.Tools.OpenAPI.Converter (normalizeForLLM)
import qualified System.Agents.Tools.OpenAPI.Converter as OpenAPI
import System.Agents.Tools.OpenAPI.Types (Schema (..))
import System.Agents.Tools.OpenAPIToolbox (createToolHandler)
import qualified System.Agents.Tools.OpenAPIToolbox as OpenAPIToolbox
import System.Agents.Tools.PostgREST.Converter (
    ColumnFilterSchema (..),
    FilterSchema (..),
    PostgRESTool (..),
    RankingSchema (..),
    SubsetSchema (..),
    ToolParameters (..),
    buildToolParameters,
    methodToText,
 )
import qualified System.Agents.Tools.Bindings.Types as Bindings
import qualified System.Agents.Tools.PostgRESToolbox as PostgRESToolbox
import qualified System.Agents.Tools.SqliteToolbox as SqliteTools
import qualified System.Agents.Tools.SystemToolbox as SystemTools
import qualified System.Agents.Tools.SystemToolbox.ToolCallStatus as ToolCallStatus
import qualified System.Agents.Tools.SystemToolbox.Mail as Mail
import qualified System.Agents.Session.Continue as SessionContinue
import qualified System.Agents.Session.Mailbox as SessionMailbox
import qualified System.Agents.Session.Types as SessionTypes
import qualified System.Agents.Tools.TailCall as TailCall

type Tool call = ToolBase.Tool Trace call

data Trace
    = BashToolsRunTrace !BashTools.RunTrace
    | BashToolsLoadTrace !BashTools.LoadTrace
    | IOToolsTrace (IOTools.Trace Aeson.Value ByteString)
    | SqliteToolsTrace !SqliteTools.Trace
    | SystemToolsTrace !SystemTools.Trace
    | DeveloperToolsTrace !DeveloperTools.Trace
    | LuaToolsTrace !LuaTools.Trace
    | OpenAPIToolboxTrace !OpenAPIToolbox.Trace
    | PostgRESToolboxTrace !PostgRESToolbox.Trace
    | BindingsTrace !Bindings.BindingsTrace
    deriving (Show)

-------------------------------------------------------------------------------

{- | We register tools that will take a ToolExecutionContext for execution.

The 'innerTool' field uses 'Tool ()' since the tool execution context
is passed at runtime via 'ToolBase.toolRun', not stored in the tool itself.
-}
data ToolRegistration
    = ToolRegistration
    { innerTool :: Tool ()
    , declareTool :: ToolDescription
    , findTool :: ToolCall -> Maybe (Tool ToolCall)
    , toolActivation :: Maybe Activation
    }

instance Show ToolRegistration where
    show tr =
        Prelude.unwords
            [ "ToolRegistration("
            , show tr.declareTool.toolDescriptionName
            , ", activation ="
            , show tr.toolActivation
            , ")"
            ]

{- | What a registered tool declares about where its calls run, keyed by
the name the LLM calls it by: a v2 bash tool's @process.background@
('scriptBackgroundOf'). Other tools declare nothing.
-}
toolDeclaredBackground :: ToolRegistration -> Maybe (Text, ProcessBackground)
toolDeclaredBackground reg = case reg.innerTool.toolDef of
    BashTool script -> do
        bg <- scriptBackgroundOf script.scriptInfo
        pure (getToolName reg.declareTool.toolDescriptionName, bg)
    _ -> Nothing

{- | What a registered tool declares about the resources of its calls
(@todos/buckette-integration.md@ §6.1, §6.2), keyed by the name the LLM
calls it by: a v2 bash tool's @resources@, an MCP tool's
@_meta["buckette/resources"]@. A declaration that does not parse is a
'Left' with the reason: an MCP server is outside the agent author's
control, so it is ignored with a warning, not a loading error. Other tools
declare nothing.
-}
toolDeclaredResources :: ToolRegistration -> Maybe (Text, Either Text [ResourceDecl])
toolDeclaredResources reg = case reg.innerTool.toolDef of
    BashTool script
        | script.scriptInfo.scriptProtocol >= 2
        , not (null script.scriptInfo.scriptResources) ->
            Just (llmName, Right script.scriptInfo.scriptResources)
    MCPTool desc -> do
        raw <- desc.getToolDescription.meta >>= KeyMap.lookup mcpResourcesKey
        pure $ (,) llmName $ case Aeson.fromJSON raw of
            Aeson.Error why -> Left (Text.pack why)
            Aeson.Success rs -> case validateResources rs of
                [] -> Right rs
                problems -> Left (Text.intercalate "; " problems)
    _ -> Nothing
  where
    llmName = getToolName reg.declareTool.toolDescriptionName

{- | Whether a registered tool is declared by schema only (a
'DeclaredToolbox' tool), so that its calls are always deferred. Keyed by the
name the LLM calls it by.
-}
toolIsDeclared :: ToolRegistration -> Maybe Text
toolIsDeclared reg = case reg.innerTool.toolDef of
    DeclaredTool _ -> Just (getToolName reg.declareTool.toolDescriptionName)
    _ -> Nothing

-- naming policy for IO tools
io2LLMName :: forall a b. IOScript a b -> OpenAI.ToolName
io2LLMName io = OpenAI.ToolName (mconcat ["io_", io.description.ioSlug])

-- naming policy for Bash tools
bash2LLMName :: ScriptDescription -> OpenAI.ToolName
bash2LLMName bash = OpenAI.ToolName (mconcat ["bash_", bash.scriptInfo.scriptSlug])

-- naming policy for MCP tools
mcp2LLMName :: McpTools.Toolbox -> McpTools.ToolDescription -> OpenAI.ToolName
mcp2LLMName box mcp =
    OpenAI.ToolName (mconcat ["mcp_", box.name, "_", mcp.getToolDescription.name])

{- | Convert an OpenAPI operation ID to an LLM tool name.

Names are prefixed with @openapi_@ and include the normalized toolbox name
and normalized operation ID to avoid conflicts and ensure LLM compatibility.

The operation ID is normalized to replace invalid characters:
- Dots (.) become underscores (_)
- Slashes (/) become underscores (_)
- Other invalid characters become underscores
- Names starting with digits are prefixed with 't'

Example:

>>> openapi2LLMName "myApi" "getPet"
ToolName {getToolName = "openapi_myApi_getPet"}

>>> openapi2LLMName "myApi" "pet.findByStatus"
ToolName {getToolName = "openapi_myApi_pet_findByStatus"}

>>> openapi2LLMName "myApi" "2.0/getPet"
ToolName {getToolName = "openapi_myApi_t2_0_getPet"}
-}
openapi2LLMName :: Text -> Text -> OpenAI.ToolName
openapi2LLMName tboxName operationId =
    let normalizedToolbox = normalizeForLLM tboxName
        normalizedOpId = normalizeForLLM operationId
     in OpenAI.ToolName (capToolName ("openapi_" <> normalizedToolbox <> "_" <> normalizedOpId))

-- | The longest tool name providers accept.
maxToolNameLength :: Int
maxToolNameLength = 64

{- | Keep a generated tool name within 'maxToolNameLength': a longer name is
cut and ends with a hash of the whole name, so it stays deterministic and
two names cut at the same place stay distinct.

>>> capToolName "openapi_petstore_getPet"
"openapi_petstore_getPet"
-}
capToolName :: Text -> Text
capToolName name
    | Text.length name <= maxToolNameLength = name
    | otherwise = Text.take (maxToolNameLength - suffixLength - 1) name <> "_" <> Text.take suffixLength digest
  where
    suffixLength = 10
    digest = Text.pack (show (hashWith SHA256 (Text.encodeUtf8 name) :: Digest SHA256))

-- naming policy for PostgREST tools
postgrest2LLMName :: PostgRESToolbox.Toolbox -> PostgRESTool -> OpenAI.ToolName
postgrest2LLMName box tool =
    let normalizedToolbox = normalizeForLLM box.toolboxName
        -- Extract table name from path (e.g., "/users" -> "users")
        tableName = Text.dropWhile (== '/') tool.prtPath
        normalizedTable = normalizeForLLM tableName
        methodPart = Text.toLower $ methodToText tool.prtMethod
     in OpenAI.ToolName (capToolName (mconcat ["postgrest_", normalizedToolbox, "_", methodPart, "_", normalizedTable]))

{- | Naming policy for SQLite tools.

Generates an LLM-safe tool name in the format: @sqlite_{toolboxName}_{toolName}@
-}
sqlite2LLMName :: SqliteTools.Toolbox -> Text -> OpenAI.ToolName
sqlite2LLMName box tName =
    OpenAI.ToolName (mconcat ["sqlite_", box.toolboxName, "_", tName])

{- | Naming policy for System tools.

Generates an LLM-safe tool name in the format: @system_{toolboxName}_{toolName}@
-}
system2LLMName :: SystemTools.Toolbox -> Text -> OpenAI.ToolName
system2LLMName box tName =
    OpenAI.ToolName (mconcat ["system_", box.toolboxName, "_", tName])

{- | Naming policy for Developer tools.

A developer toolbox exposes a single tool, named @developer_{toolboxName}@
(e.g. @developer_fs@). A toolbox name that already is @developer@ or starts
with @developer_@ is used as is, so no segment is repeated (a model often
mistyped the former @developer_developer_developer_tools@).
-}
developer2LLMName :: DeveloperTools.Toolbox -> OpenAI.ToolName
developer2LLMName box
    | name == "developer" || "developer_" `Text.isPrefixOf` name = OpenAI.ToolName name
    | otherwise = OpenAI.ToolName ("developer_" <> name)
  where
    name = box.toolboxName

{- | Naming policy for Lua tools.

Generates an LLM-safe tool name in the format: @lua_{toolboxName}_{toolName}@
-}
lua2LLMName :: LuaTools.Toolbox -> Text -> OpenAI.ToolName
lua2LLMName box toolName =
    OpenAI.ToolName (mconcat ["lua_", box.toolboxName, "_", toolName])

-------------------------------------------------------------------------------

{- | Convert a ScriptArg to a ParamProperty for schema validation.

This function maps bash script arguments to the LLM schema format,
allowing validation of tool call payloads against the defined schema.
-}
mapArg :: ScriptArg -> ParamProperty
mapArg arg =
    ParamProperty
        { propertyKey = arg.argName
        , propertyType = OpaqueParamType arg.argBackingTypeString
        , propertyDescription = arg.argDescription
        , propertyRequired = arg.argTypeArity == Single
        }

{- | Register a bash tool with the LLM system.
The activation is passed from the BashToolboxDescription and applied to all
scripts from that source.
-}
registerBashToolInLLM ::
    Maybe Activation ->
    ScriptDescription ->
    ToolRegistration
registerBashToolInLLM = registerBashToolInLLMWith BashTools.defaultRunOptions

-- | 'registerBashToolInLLM' with the agent's options for running the tool.
registerBashToolInLLMWith ::
    BashTools.RunOptions ->
    Maybe Activation ->
    ScriptDescription ->
    ToolRegistration
registerBashToolInLLMWith opts mbActivation script =
    let
        matchName :: ScriptDescription -> ToolCall -> Bool
        matchName bash call = getToolName (bash2LLMName bash) == call.callToolName

        mapToolDescriptionBash2LLM :: ScriptDescription -> ToolDescription
        mapToolDescriptionBash2LLM bash =
            ToolDescription
                { toolDescriptionName = bash2LLMName bash
                , toolDescriptionText = bash.scriptInfo.scriptDescription
                , toolDescriptionParamProperties = fmap mapArg bash.scriptInfo.scriptArgs
                }

        tool :: Tool ()
        tool = bashTool opts script

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call = if matchName script call then Just (mapToolResult (const call) tool) else Nothing
     in
        ToolRegistration
            { innerTool = tool
            , declareTool = mapToolDescriptionBash2LLM script
            , findTool = find
            , toolActivation = mbActivation
            }

{- | The registrations of a bash tool: the tool itself and, for a @service@
tool (@todos/bash-tools-v2.md@ §2.4), its typed @send@ companion
(@<name>_send@, taking a @process@ handle and an @event@ shaped as the
declared @process.input.event@). The companion exists from load, so the
tool list does not change while processes come and go; a service without
@process.input@ has none (its processes take no events).
-}
registerBashToolsInLLMWith ::
    BashTools.RunOptions ->
    Maybe Activation ->
    ScriptDescription ->
    [ToolRegistration]
registerBashToolsInLLMWith opts mbActivation script =
    registerBashToolInLLMWith opts mbActivation script
        : case scriptProcessOf script.scriptInfo of
            Just p
                | p.processMode == ModeService
                , Just input <- p.processInput ->
                    [registerServiceSendTool mbActivation script input]
            _ -> []

{- | The registration of a capability (@todos/bash-tools-v2.md@ §1.5): the
active backend's tool under the capability's name, given here as the
script (see "System.Agents.Tools.Capability"), whose results name the
backend that served them ('tagBackendResult').
-}
registerCapabilityToolInLLMWith ::
    BashTools.RunOptions ->
    Maybe Activation ->
    -- | The capability.
    Text ->
    -- | The active backend's name.
    Text ->
    ScriptDescription ->
    ToolRegistration
registerCapabilityToolInLLMWith opts mbActivation capability backend script =
    let reg = registerBashToolInLLMWith opts mbActivation script
        tagged :: Tool a -> Tool a
        tagged t = t{ToolBase.toolRun = \tr ctx v -> tagBackendResult capability backend <$> ToolBase.toolRun t tr ctx v}
     in reg{innerTool = tagged reg.innerTool, findTool = fmap tagged . reg.findTool}

{- | Every result of a capability carries the backend that served it: a text
result starts with a @[backend NAME]@ line, an error is wrapped in
'BashTools.ScriptBackendError'. A binary result is left as it is.
-}
tagBackendResult :: Text -> Text -> CallResult a -> CallResult a
tagBackendResult capability backend r = case r of
    BlobToolSuccess c bs Nothing
        | Just _ <- decodeMostlyText bs ->
            BlobToolSuccess c (Text.encodeUtf8 ("[backend " <> backend <> "]\n") <> bs) Nothing
    BashToolError c err -> BashToolError c (BashTools.ScriptBackendError capability backend err)
    other -> other

registerServiceSendTool :: Maybe Activation -> ScriptDescription -> ProcessInput -> ToolRegistration
registerServiceSendTool mbActivation script input =
    let
        family = getToolName (bash2LLMName script)
        llmName = OpenAI.ToolName (capToolName (family <> Service.sendToolSuffix))
        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText =
                    "Sends an event to a running process started by "
                        <> family
                        <> " (by its handle). Answers with the events the process produced in reply, or accepted. "
                        <> script.scriptInfo.scriptDescription
                , toolDescriptionParamProperties =
                    [ ParamProperty
                        { propertyKey = "process"
                        , propertyType = StringParamType
                        , propertyDescription = "The process handle returned when " <> family <> " was started (see the processes tool)"
                        , propertyRequired = True
                        }
                    , ParamProperty
                        { propertyKey = "event"
                        , propertyType = SchemaParamType (Maybe.fromMaybe (Aeson.Bool True) input.inputEvent)
                        , propertyDescription = "The event to send to the process"
                        , propertyRequired = True
                        }
                    ]
                }
        tool :: Tool ()
        tool =
            ToolBase.Tool
                { ToolBase.toolDef = BashTool script
                , ToolBase.toolRun = \_tracer ctx v -> do
                    ret <- Service.sendToService Service.globalProcessRegistry family script ctx v
                    pure $ case ret of
                        Left err -> BashToolError () err
                        Right rsp -> BlobToolSuccess () (toStrict (Aeson.encode rsp)) Nothing
                }
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call = if call.callToolName == getToolName llmName then Just (mapToolResult (const call) tool) else Nothing
     in
        ToolRegistration
            { innerTool = tool
            , declareTool = toolDescription
            , findTool = find
            , toolActivation = mbActivation
            }

-- | The name of the shared @processes@ tool.
processesToolName :: OpenAI.ToolName
processesToolName = OpenAI.ToolName "processes"

{- | The shared @processes@ tool (@todos/bash-tools-v2.md@ §2.4): @list@,
@status@, @tail@ and @stop@ for every process the session started, whatever
its family. Registered once per agent that has a @service@ tool.
-}
registerProcessesTool :: ToolRegistration
registerProcessesTool =
    let
        toolDescription =
            ToolDescription
                { toolDescriptionName = processesToolName
                , toolDescriptionText =
                    "Manages the processes this session started with service tools: list them, see one's status (counters, last events, last stderr lines, accepted input), tail its latest output events, or stop it. Their output also arrives as mail from process:<handle>."
                , toolDescriptionParamProperties =
                    [ ParamProperty "command" (EnumParamType ["list", "status", "tail", "stop"]) "list: every process of this session; status, tail, stop: one process" True
                    , ParamProperty "process" StringParamType "For status, tail and stop: the process handle" False
                    , ParamProperty "n" NumberParamType "For tail: how many of the latest events (default 20)" False
                    , ParamProperty "force" BoolParamType "For stop: kill at once instead of the declared polite stop" False
                    ]
                }
        tool :: Tool ()
        tool =
            ToolBase.Tool
                { ToolBase.toolDef = MetaTool "processes"
                , ToolBase.toolRun = \_tracer ctx v -> case Service.parseProcessesCommand v of
                    Left err -> pure (BashToolError () (BashTools.SerializeArgumentErrors "processes" v err))
                    Right cmd -> do
                        ret <- Service.runProcessesCommand Service.globalProcessRegistry ctx cmd
                        pure $ case ret of
                            Left err -> BashToolError () (BashTools.ScriptServiceError "processes" err)
                            Right rsp -> BlobToolSuccess () (toStrict (Aeson.encode rsp)) Nothing
                }
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call = if call.callToolName == getToolName processesToolName then Just (mapToolResult (const call) tool) else Nothing
     in
        ToolRegistration
            { innerTool = tool
            , declareTool = toolDescription
            , findTool = find
            , toolActivation = Nothing
            }

-------------------------------------------------------------------------------

{- | registers an IO Script, since we have not yet decided on a way to capture the
shape of the tool for IOScript (ideally some generics or something like Data.Aeson.Encoding) we take the whole Tool definition
-}
registerIOScriptInLLM ::
    (Aeson.FromJSON a) =>
    IOScript a ByteString ->
    [ParamProperty] ->
    ToolRegistration
registerIOScriptInLLM script llmProps =
    let
        matchName :: IOScript a b -> ToolCall -> Bool
        matchName io call = getToolName (io2LLMName io) == call.callToolName

        tool :: Tool ()
        tool = ioTool (argsOfProperties llmProps) script

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call = if matchName script call then Just (mapToolResult (const call) tool) else Nothing

        llmTool :: ToolDescription
        llmTool =
            ToolDescription
                { toolDescriptionName = io2LLMName script
                , toolDescriptionText = script.description.ioDescription
                , toolDescriptionParamProperties = llmProps
                }
     in
        ToolRegistration
            { innerTool = tool
            , declareTool = llmTool
            , findTool = find
            , toolActivation = Nothing
            }

-------------------------------------------------------------------------------

{- | Register an MCP tool with the LLM system.

Returns 'Left' if the tool's schema cannot be adapted to the LLM format.

The activation is extracted from the toolbox's 'mcpActivation' field,
allowing per-server progressive disclosure control.
-}
registerMcpToolInLLM ::
    McpTools.Toolbox ->
    McpTools.ToolDescription ->
    Either String ToolRegistration
registerMcpToolInLLM box mcp =
    let
        matchName :: McpTools.ToolDescription -> ToolCall -> Bool
        matchName td call = getToolName (mcp2LLMName box td) == call.callToolName

        llmBasedSchema :: Either String [ParamProperty]
        llmBasedSchema = adaptSchema mcp.getToolDescription.inputSchema

        llmName :: OpenAI.ToolName
        llmName = mcp2LLMName box mcp

        llmDescription :: Text
        llmDescription = Maybe.fromMaybe "" mcp.getToolDescription.description

        mapToolDescriptionMcp2LLM :: [ParamProperty] -> ToolDescription
        mapToolDescriptionMcp2LLM schema =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = llmDescription
                , toolDescriptionParamProperties = schema
                }

        tool :: Tool ()
        tool = mcpTool box mcp

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call = if matchName mcp call then Just (mapToolResult (const call) tool) else Nothing

        -- Extract activation from the toolbox configuration
        mbActivation = mcpActivation box
     in
        case llmBasedSchema of
            Right schema ->
                Right $
                    ToolRegistration
                        { innerTool = tool
                        , declareTool = mapToolDescriptionMcp2LLM schema
                        , findTool = find
                        , toolActivation = mbActivation
                        }
            Left err ->
                Left err

-------------------------------------------------------------------------------
-- OpenAPI Tool Registration
-------------------------------------------------------------------------------

{- | Register a single OpenAPI tool with the LLM system.

This function creates a 'ToolRegistration' from an OpenAPI tool and its
parent toolbox. The tool name is normalized for LLM compatibility.

The name normalization handles OpenAPI operation IDs that may contain
invalid characters (dots, slashes, etc.) by:
1. Replacing invalid characters with underscores
2. Ensuring the name starts with a letter
3. Using the toolbox's name mapping for bidirectional lookup

The activation is extracted from the toolbox's 'openApiActivation' field,
allowing per-toolbox progressive disclosure control.

Returns 'Left' if the tool cannot be registered.

Example:

@
case registerOpenAPITool toolbox apiTool of
    Left err -> putStrLn $ "Failed to register: " ++ err
    Right registration -> useWithAgent registration
@
-}
registerOpenAPITool ::
    OpenAPIToolbox.Toolbox ->
    OpenAPI.InternalTool ->
    Either String ToolRegistration
registerOpenAPITool toolbox tool =
    let
        -- Get the original operation ID
        originalOpId =
            Maybe.fromMaybe
                (OpenAPI.toolName tool)
                (OpenAPIToolbox.getOperationId (OpenAPI.toolOperation tool))

        -- Generate LLM name using the normalized operation ID
        llmName = openapi2LLMName (OpenAPIToolbox.toolboxName toolbox) originalOpId
        -- Convert to OpenAI Tool format with normalized name
        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = OpenAPI.toolDescription tool
                , toolDescriptionParamProperties = OpenAPI.toolParamProperties tool
                }

        -- Create the tool handler that uses the mapping
        runFunc :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
        runFunc tracer ctx argz =
            createToolHandler toolbox tool (contramap OpenAPIToolboxTrace tracer) ctx argz

        -- Create the Tool
        toolDef0 =
            IOTool $
                IOScriptDescription
                    { ioSlug = OpenAI.getToolName llmName
                    , ioDescription = OpenAPI.toolDescription tool
                    }

        tool' =
            ToolBase.Tool
                { ToolBase.toolDef = toolDef0
                , ToolBase.toolRun = runFunc
                }

        -- Find function - matches on the normalized LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing
     in
        Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = OpenAPIToolbox.openApiActivation toolbox
                }

{- | Register all tools from an OpenAPI toolbox.

This function iterates through all tools in the toolbox and attempts to
register each one with normalized names for LLM compatibility.

If any registration fails, the entire operation fails fast with the first
error encountered.

For partial success handling, use 'registerOpenAPITool' on individual tools.

Example:

@
result <- OpenAPI.initializeToolbox tracer config
case result of
    Left err -> print err
    Right toolbox -> do
        regResult <- registerOpenAPITools toolbox
        case regResult of
            Left err -> putStrLn $ "Registration failed: " ++ err
            Right registrations -> do
                -- Use registrations with agent runtime
                mapM_ (addToAgent agent) registrations
@
-}
registerOpenAPITools ::
    OpenAPIToolbox.Toolbox ->
    IO (Either String [ToolRegistration])
registerOpenAPITools toolbox =
    -- Fail fast - return first error encountered
    let registerAll :: [OpenAPI.InternalTool] -> Either String [ToolRegistration] -> Either String [ToolRegistration]
        registerAll [] acc = acc
        registerAll (t : ts) (Right regs) =
            case registerOpenAPITool toolbox t of
                Left err -> Left err
                Right reg -> registerAll ts (Right (reg : regs))
        registerAll _ err = err

        tools = OpenAPIToolbox.toolboxTools toolbox
     in pure $ case registerAll tools (Right []) of
            Left err -> Left err
            Right regs -> Right (reverse regs)

{- | Register an OpenAPI tool in the LLM system (alias for 'registerOpenAPITool').

This is the original function name from the OpenAPIToolbox module,
provided for backward compatibility.
-}
registerOpenAPIToolInLLM ::
    OpenAPIToolbox.Toolbox ->
    OpenAPI.InternalTool ->
    Either String ToolRegistration
registerOpenAPIToolInLLM = registerOpenAPITool

-------------------------------------------------------------------------------
-- PostgREST Tool Registration
-------------------------------------------------------------------------------

{- | Register a single PostgREST tool with the LLM system.

This function creates a 'ToolRegistration' from a PostgREST tool and its
parent toolbox. The tool name follows the format:
postgrest_{toolbox}_{method}_{table}

The tool parameters are structured into groups:
* filters: Column-based row filters (for GET, DELETE, PATCH, PUT)
* subset: Pagination (limit/offset) and column selection (for GET)
* ranking: Ordering clause (for GET)
* body: JSON request body (for POST, PUT, PATCH)

All parameter groups and their sub-properties are marked as optional,
allowing the LLM to provide only the parameters it needs.

The activation is extracted from the toolbox's 'postgrestActivation' field,
allowing per-toolbox progressive disclosure control.

Returns 'Left' if the tool cannot be registered.

Example:

@
case registerPostgRESTool toolbox prTool of
    Left err -> putStrLn $ "Failed to register: " ++ err
    Right registration -> useWithAgent registration
@
-}
registerPostgRESTool ::
    PostgRESToolbox.Toolbox ->
    PostgRESTool ->
    Either String ToolRegistration
registerPostgRESTool toolbox tool =
    let llmName = postgrest2LLMName toolbox tool
        params = buildToolParameters tool

        -- Build parameter properties from structured parameters
        -- All parameters are marked as optional (propertyRequired = False)
        paramProps = buildPostgRESTParamProperties params

        -- Create the OpenAI Tool declaration
        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = prtDescription tool
                , toolDescriptionParamProperties = paramProps
                }

        -- Create the tool handler
        runFunc :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
        runFunc tracer ctx argz =
            PostgRESToolbox.createToolHandler toolbox tool (Prod.contramap PostgRESToolboxTrace tracer) ctx argz

        -- Create the Tool definition
        toolDef0 =
            IOTool $
                IOScriptDescription
                    { ioSlug = OpenAI.getToolName llmName
                    , ioDescription = prtDescription tool
                    }

        tool' =
            ToolBase.Tool
                { ToolBase.toolDef = toolDef0
                , ToolBase.toolRun = runFunc
                }

        -- Find function - matches on the LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing
     in Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = PostgRESToolbox.postgrestActivation toolbox
                }

{- | Build parameter properties for PostgREST tool from structured parameters.

Parameter groups:
* filters: Column-based row filters (for GET, DELETE, PATCH, PUT)
* subset: Pagination (limit/offset) and column selection (for GET)
* ranking: Ordering clause (for GET)
* body: JSON request body (for POST, PUT, PATCH)

All parameter groups and their sub-properties are marked as optional
(propertyRequired = False), allowing the LLM to provide only the
parameters it needs.
-}
buildPostgRESTParamProperties :: ToolParameters -> [ParamProperty]
buildPostgRESTParamProperties params =
    let filterProp = case tpFilters params of
            Just fs ->
                Just $
                    ParamProperty
                        { propertyKey = "filters"
                        , propertyType = ObjectParamType (buildFilterSubProperties fs)
                        , propertyDescription = fsDescription fs
                        , propertyRequired = False -- Optional parameter group
                        }
            Nothing -> Nothing

        subsetProp = case tpSubset params of
            Just ss ->
                Just $
                    ParamProperty
                        { propertyKey = "subset"
                        , propertyType = ObjectParamType (buildSubsetSubProperties ss)
                        , propertyDescription = "Pagination and column selection"
                        , propertyRequired = False -- Optional parameter group
                        }
            Nothing -> Nothing

        rankingProp = case tpRanking params of
            Just rs ->
                Just $
                    ParamProperty
                        { propertyKey = "ranking"
                        , propertyType = ObjectParamType (buildRankingSubProperties rs)
                        , propertyDescription = "Result ordering"
                        , propertyRequired = False -- Optional parameter group
                        }
            Nothing -> Nothing

        -- Request body for write operations (POST, PUT, PATCH)
        bodyProp = case tpRequestBody params of
            Just schema ->
                Just $
                    ParamProperty
                        { propertyKey = "body"
                        , propertyType = buildBodyParamType schema
                        , propertyDescription = buildBodyDescription schema
                        , propertyRequired = False -- Optional - can insert with defaults
                        }
            Nothing -> Nothing
     in Maybe.catMaybes [filterProp, subsetProp, rankingProp, bodyProp]
  where
    buildFilterSubProperties :: FilterSchema -> [ParamProperty]
    buildFilterSubProperties fs =
        map
            ( \(col, schema) ->
                ParamProperty
                    { propertyKey = col
                    , propertyType = OpaqueParamType "string"
                    , propertyDescription = cfsDescription schema
                    , propertyRequired = False -- Optional filter property
                    }
            )
            (Map.toList $ fsProperties fs)

    buildSubsetSubProperties :: SubsetSchema -> [ParamProperty]
    buildSubsetSubProperties ss =
        Maybe.catMaybes
            [ fmap (\desc -> ParamProperty "offset" (OpaqueParamType "string") desc False) (ssOffset ss)
            , fmap (\desc -> ParamProperty "limit" (OpaqueParamType "string") desc False) (ssLimit ss)
            , fmap (\desc -> ParamProperty "columns" (OpaqueParamType "string") desc False) (ssColumns ss)
            ]

    buildRankingSubProperties :: RankingSchema -> [ParamProperty]
    buildRankingSubProperties rs =
        Maybe.catMaybes
            [ fmap (\desc -> ParamProperty "order" (OpaqueParamType "string") desc False) (rsOrder rs)
            ]

    -- Build the parameter type for the request body
    buildBodyParamType :: Schema -> ParamType
    buildBodyParamType schema =
        case schema.schemaType of
            Just "array" ->
                -- For bulk insert (array of objects)
                case schema.schemaItems of
                    Just itemSchema -> ObjectParamType (buildSchemaProperties itemSchema)
                    Nothing -> OpaqueParamType "object"
            Just "object" ->
                -- For single row insert
                ObjectParamType (buildSchemaProperties schema)
            _ -> OpaqueParamType "object"

    -- Build description for the request body parameter
    buildBodyDescription :: Schema -> Text
    buildBodyDescription schema =
        let baseDesc = Maybe.fromMaybe "JSON request body for insert/update operations" schema.schemaDescription
            typeHint = case schema.schemaType of
                Just "array" -> " (provide an array of objects for bulk insert, or a single object)"
                Just "object" -> " (provide a JSON object with column values)"
                _ -> ""
         in baseDesc <> typeHint

    -- Build properties from schema for object validation
    buildSchemaProperties :: Schema -> [ParamProperty]
    buildSchemaProperties schema =
        case schema.schemaProperties of
            Just props -> map (\(k, v) -> schemaToParamProperty k v) (Map.toList props)
            Nothing -> []

    -- Convert a schema property to ParamProperty
    schemaToParamProperty :: Text -> Schema -> ParamProperty
    schemaToParamProperty name schema =
        ParamProperty
            { propertyKey = name
            , propertyType = schemaTypeToParamType schema
            , propertyDescription = Maybe.fromMaybe (name <> " column value") schema.schemaDescription
            , propertyRequired = maybe False (name `elem`) schema.schemaRequired
            }

    -- Convert schema type to ParamType
    schemaTypeToParamType :: Schema -> ParamType
    schemaTypeToParamType schema =
        case schema.schemaType of
            Just "string" -> StringParamType
            Just "integer" -> NumberParamType
            Just "number" -> NumberParamType
            Just "boolean" -> BoolParamType
            Just "array" -> OpaqueParamType "array"
            Just "object" -> ObjectParamType (buildSchemaProperties schema)
            _ -> OpaqueParamType "string"

{- | Register all tools from a PostgREST toolbox.

This function iterates through all tools in the toolbox and attempts to
register each one with normalized names for LLM compatibility.

If any registration fails, the entire operation fails fast with the first
error encountered.

For partial success handling, use 'registerPostgRESTool' on individual tools.

Example:

@
result <- PostgREST.initializeToolbox tracer config
case result of
    Left err -> print err
    Right toolbox -> do
        regResult <- registerPostgRESTools toolbox
        case regResult of
            Left err -> putStrLn $ "Registration failed: " ++ err
            Right registrations -> do
                -- Use registrations with agent runtime
                mapM_ (addToAgent agent) registrations
@
-}
registerPostgRESTools ::
    PostgRESToolbox.Toolbox ->
    IO (Either String [ToolRegistration])
registerPostgRESTools toolbox =
    -- Fail fast - return first error encountered
    let registerAll :: [PostgRESTool] -> Either String [ToolRegistration] -> Either String [ToolRegistration]
        registerAll [] acc = acc
        registerAll (t : ts) (Right regs) =
            case registerPostgRESTool toolbox t of
                Left err -> Left err
                Right reg -> registerAll ts (Right (reg : regs))
        registerAll _ err = err

        tools = PostgRESToolbox.toolboxTools toolbox
     in pure $ case registerAll tools (Right []) of
            Left err -> Left err
            Right regs -> Right (reverse regs)

{- | Register a PostgREST tool in the LLM system (alias for 'registerPostgRESTool').

Provided for consistency with other registration functions.
-}
registerPostgRESToolInLLM ::
    PostgRESToolbox.Toolbox ->
    PostgRESTool ->
    Either String ToolRegistration
registerPostgRESToolInLLM = registerPostgRESTool

-------------------------------------------------------------------------------
-- SQLite Tool Registration
-------------------------------------------------------------------------------

{- | Register a single SQLite tool with the LLM system.

SQLite tools expose a single 'query' function that accepts SQL.
The function name includes the toolbox name for uniqueness.

The activation is extracted from the toolbox configuration's
'sqliteToolboxActivation' field.
-}
registerSqliteTool ::
    SqliteTools.Toolbox ->
    Either String ToolRegistration
registerSqliteTool box =
    let
        -- Tool name is "query" since SQLite toolboxes expose a single query tool
        tName = "query"
        llmName = sqlite2LLMName box tName

        versioning = (SqliteTools.toolboxConfig box).sqliteToolboxVersioning

        isVersioned = case versioning of
            SqliteVersioned{} -> True
            _                 -> False

        paramProps =
            [ ParamProperty
                { propertyKey = "sql"
                , propertyType = StringParamType
                , propertyDescription = "One or more SQL statements, in the SQL of SQLite"
                , propertyRequired = True
                }
            ]
            ++ [ ParamProperty
                    { propertyKey = "restore_from"
                    , propertyType = OpaqueParamType "object"
                    , propertyDescription = "Run the call on this version instead of the current one: the versionHandle object of an earlier write, or {\"original\": true} for the database file"
                    , propertyRequired = False
                    }
               | isVersioned
               ]

        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = SqliteTools.queryToolDescription versioning box.toolboxDescription
                , toolDescriptionParamProperties = paramProps
                }

        -- Create the tool
        tool' = sqliteTool box

        -- Find function - matches on the LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing

        -- Extract activation from toolbox config
        mbActivation = (SqliteTools.toolboxConfig box).sqliteToolboxActivation
     in
        Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = mbActivation
                }

-- | Register the promote tool for a versioned SQLite toolbox.
registerSqlitePromoteTool ::
    SqliteTools.Toolbox ->
    Maybe ToolRegistration
registerSqlitePromoteTool box =
    case (SqliteTools.toolboxConfig box).sqliteToolboxVersioning of
        SqliteVersioned{} -> Just reg
        _                 -> Nothing
  where
    llmName = sqlite2LLMName box "promote"
    paramProps =
        [ ParamProperty
            { propertyKey = "restore_from"
            , propertyType = OpaqueParamType "object"
            , propertyDescription = "Version handle to promote (optional, promotes current head if omitted)"
            , propertyRequired = False
            }
        ]
    toolDescription =
        ToolDescription
            { toolDescriptionName = llmName
            , toolDescriptionText = "Promote a snapshot of " <> box.toolboxDescription <> " to become the new baseline (writes it back to the source path)."
            , toolDescriptionParamProperties = paramProps
            }
    tool' = sqlitePromoteTool box
    find :: ToolCall -> Maybe (Tool ToolCall)
    find call =
        if call.callToolName == getToolName llmName
            then Just $ mapToolResult (const call) tool'
            else Nothing
    mbActivation = (SqliteTools.toolboxConfig box).sqliteToolboxActivation
    reg = ToolRegistration
            { innerTool = mapToolResult (const ()) tool'
            , declareTool = toolDescription
            , findTool = find
            , toolActivation = mbActivation
            }

{- | Register the tool that goes back to the original, for a versioned SQLite
toolbox whose calls share a current version.

It is a tool of its own because a model that has to undo its writes looks for
one: with @restore_from@ alone, a 35B model took the handle of the write it
wanted to undo, or a @SELECT@ on the original for having gone back.
-}
registerSqliteUndoTool ::
    SqliteTools.Toolbox ->
    Maybe ToolRegistration
registerSqliteUndoTool box =
    case (SqliteTools.toolboxConfig box).sqliteToolboxVersioning of
        SqliteVersioned{vSharing = sharing} | sharing /= SharingToolCall -> Just reg
        _ -> Nothing
  where
    llmName = sqlite2LLMName box "undo_all"
    tool' = sqliteUndoTool box
    find :: ToolCall -> Maybe (Tool ToolCall)
    find call =
        if call.callToolName == getToolName llmName
            then Just $ mapToolResult (const call) tool'
            else Nothing
    reg =
        ToolRegistration
            { innerTool = mapToolResult (const ()) tool'
            , declareTool =
                ToolDescription
                    { toolDescriptionName = llmName
                    , toolDescriptionText = "Undo all writes since the last promote, exactly, in " <> box.toolboxDescription
                    , toolDescriptionParamProperties = []
                    }
            , findTool = find
            , toolActivation = (SqliteTools.toolboxConfig box).sqliteToolboxActivation
            }

-- | Register the versions tool for a versioned SQLite toolbox.
registerSqliteVersionsTool ::
    SqliteTools.Toolbox ->
    Maybe ToolRegistration
registerSqliteVersionsTool box =
    case (SqliteTools.toolboxConfig box).sqliteToolboxVersioning of
        SqliteVersioned{} -> Just reg
        _                 -> Nothing
  where
    llmName = sqlite2LLMName box "versions"
    paramProps =
        [ ParamProperty
            { propertyKey = "all_sessions"
            , propertyType = BoolParamType
            , propertyDescription = "List snapshots of every session, not only this one (default false)"
            , propertyRequired = False
            }
        , ParamProperty
            { propertyKey = "limit"
            , propertyType = NumberParamType
            , propertyDescription = "Maximum number of versions to return, most recent first (default 20)"
            , propertyRequired = False
            }
        ]
    toolDescription =
        ToolDescription
            { toolDescriptionName = llmName
            , toolDescriptionText = "List the stored snapshots of " <> box.toolboxDescription <> ", most recent first. Each entry has a versionHandle to pass as restore_from (query or promote) and is_head for the current head."
            , toolDescriptionParamProperties = paramProps
            }
    tool' = sqliteVersionsTool box
    find :: ToolCall -> Maybe (Tool ToolCall)
    find call =
        if call.callToolName == getToolName llmName
            then Just $ mapToolResult (const call) tool'
            else Nothing
    mbActivation = (SqliteTools.toolboxConfig box).sqliteToolboxActivation
    reg = ToolRegistration
            { innerTool = mapToolResult (const ()) tool'
            , declareTool = toolDescription
            , findTool = find
            , toolActivation = mbActivation
            }

{- | Register all tools from a SQLite toolbox. -}
registerSqliteTools ::
    SqliteTools.Toolbox ->
    IO (Either String [ToolRegistration])
registerSqliteTools box =
    pure $ case registerSqliteTool box of
        Left err  -> Left err
        Right reg ->
            let extras =
                    maybe [] (: []) (registerSqliteUndoTool box)
                        ++ maybe [] (: []) (registerSqlitePromoteTool box)
                        ++ maybe [] (: []) (registerSqliteVersionsTool box)
            in Right (reg : extras)

-------------------------------------------------------------------------------
-- System Tool Registration
-------------------------------------------------------------------------------

{- | Register a SystemToolbox tool with the LLM system.

System tools expose functions based on configured capabilities.
The tool accepts a 'capability' parameter to select which information to retrieve,
and optional parameters:
- 'filepath' for the 'attach-file' capability
- 'session_id' for the 'read-session' capability
- 'query' for the 'search-sessions' capability
- 'take_n', 'drop_n', 'offset', 'limit' for session slicing (read-session)
- 'include_thinking', 'include_tool_responses' for content filtering (read-session)
- 'path', 'recursive', 'include_hidden', 'name_patterns' for the 'list-directory' capability

The activation is extracted from the toolbox configuration's
'systemToolboxActivation' field.
-}
registerSystemTool ::
    SystemTools.Toolbox ->
    Either String ToolRegistration
registerSystemTool box =
    let
        tName = "system_info"
        llmName = system2LLMName box tName

        -- Build parameter properties based on enabled capabilities
        paramProps = buildSystemToolParams box

        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = systemToolText box
                , toolDescriptionParamProperties = paramProps
                }

        -- Create the tool
        tool' = systemTool box

        -- Find function - matches on the LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing

        -- Extract activation from toolbox config
        mbActivation = (SystemTools.toolboxConfig box).systemToolboxActivation
     in
        Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = mbActivation
                }

{- | What the model reads about the tool: the agent file's description, then
what the results of the enabled capabilities don't say by themselves. It names
no capability that is not enabled.
-}
systemToolText :: SystemTools.Toolbox -> Text
systemToolText box =
    Text.unwords . filter (not . Text.null) $
        sentence box.toolboxDescription
            : concat
                [ [ "date has the weekday." | has SystemToolDate ]
                , [ "attach-file only takes images, audio, video, PDF, and files ending in .json, .xml, .txt, .md or .csv."
                  | has SystemToolAttachFile
                  ]
                , [ "Sessions are listed with the most recently used first." | has SystemToolListSessions ]
                ]
  where
    has cap = cap `elem` box.toolboxCapabilities
    sentence t =
        let s = Text.strip t
         in if Text.null s || Text.last s `elem` (".!?:;" :: String) then s else s <> "."

-- | Build parameter properties for system tools based on enabled capabilities.
buildSystemToolParams :: SystemTools.Toolbox -> [ParamProperty]
buildSystemToolParams box =
    let
        baseParams =
            [ ParamProperty
                { propertyKey = "capability"
                , propertyType = EnumParamType (map capabilityToText (systemInfoCapabilities box))
                , propertyDescription = "What to get or do"
                , propertyRequired = True
                }
            ]

        -- filepath parameter for attach-file capability
        filepathParam =
            ParamProperty
                { propertyKey = "filepath"
                , propertyType = StringParamType
                , propertyDescription = "For attach-file: Path of the file to attach"
                , propertyRequired = False
                }

        -- session_id parameter for read-session capability
        sessionIdParam =
            ParamProperty
                { propertyKey = "session_id"
                , propertyType = StringParamType
                , propertyDescription = "For read-session: Session ID (UUID) to read"
                , propertyRequired = False
                }

        -- query parameter for search-sessions capability
        queryParam =
            ParamProperty
                { propertyKey = "query"
                , propertyType = StringParamType
                , propertyDescription = "For search-sessions: Words to look for in what was said. Finds the other sessions that have at least one of them, those with the most first"
                , propertyRequired = False
                }

        -- Slicing parameters for read-session capability
        takeNParam =
            ParamProperty
                { propertyKey = "take_n"
                , propertyType = NumberParamType
                , propertyDescription = "For read-session: Take last N turns (alternative to offset/limit)"
                , propertyRequired = False
                }

        dropNParam =
            ParamProperty
                { propertyKey = "drop_n"
                , propertyType = NumberParamType
                , propertyDescription = "For read-session: Drop first N turns (alternative to offset)"
                , propertyRequired = False
                }

        offsetParam =
            ParamProperty
                { propertyKey = "offset"
                , propertyType = NumberParamType
                , propertyDescription = "For read-session: How many turns to skip from the start (alternative to drop_n). To go on after \"Turn 20\", pass 20"
                , propertyRequired = False
                }

        limitParam =
            ParamProperty
                { propertyKey = "limit"
                , propertyType = NumberParamType
                , propertyDescription = "For read-session: Max turns to return (alternative to take_n)"
                , propertyRequired = False
                }

        -- Content control parameters for read-session capability
        includeThinkingParam =
            ParamProperty
                { propertyKey = "include_thinking"
                , propertyType = BoolParamType
                , propertyDescription = "For read-session: Include LLM thinking/reasoning content (default: false)"
                , propertyRequired = False
                }

        includeToolResponsesParam =
            ParamProperty
                { propertyKey = "include_tool_responses"
                , propertyType = BoolParamType
                , propertyDescription = if maybe True SystemTools.introspectionIncludeToolOutputs (SystemTools.toolboxSessionIntrospection box)
                        then "For read-session: Show what the tools answered in each turn, the first 500 characters of each answer (default: false)"
                        else "For read-session: Name the tools that answered in each turn, without what they answered (default: false)"
                , propertyRequired = False
                }
        -- command parameter for execute-command capability
        commandParam =
            ParamProperty
                { propertyKey = "command"
                , propertyType = StringParamType
                , propertyDescription =
                    "For execute-command: The shell command. It gets no input, and is stopped after "
                        <> tshow commands.limitDefault
                        <> " seconds"
                        <> (if moreTime then ", or after timeout_seconds when you pass it (at most " <> tshow commands.limitMax <> ")" else "")
                        <> "; start one that takes longer in the background, with its output in a file ("
                        <> SystemTools.backgroundExample
                        <> "), and wait for it in later calls ("
                        <> SystemTools.waitExample commands
                        <> ")"
                , propertyRequired = False
                }

        -- tool_call_id parameter for async tool-call introspection capabilities
        toolCallIdParam =
            ParamProperty
                { propertyKey = "tool_call_id"
                , propertyType = StringParamType
                , propertyDescription = "For get-tool-call-status, cancel-tool-call and send-to-tool-call: The id of the tool call to inspect, cancel or write to (the tool_call_id of one of your earlier calls, as shown in running placeholders or list-running-tool-calls)"
                , propertyRequired = False
                }

        -- get-tool-call-status tuning parameters
        includeProgressParam =
            ParamProperty
                { propertyKey = "include_progress"
                , propertyType = BoolParamType
                , propertyDescription = "For get-tool-call-status: Include progress entries in the result (default: true)"
                , propertyRequired = False
                }

        waitForCompletionParam =
            ParamProperty
                { propertyKey = "wait_for_completion"
                , propertyType = BoolParamType
                , propertyDescription = "For get-tool-call-status: Block until the call reaches a final state (default: false)"
                , propertyRequired = False
                }

        timeoutSecondsParam =
            ParamProperty
                { propertyKey = "timeout_seconds"
                , propertyType = NumberParamType
                , propertyDescription =
                    Text.intercalate ". " $
                        concat
                            [ [ "For execute-command: how many seconds the command may run, from 1 to "
                                    <> tshow commands.limitMax
                                    <> " (default: "
                                    <> tshow commands.limitDefault
                                    <> ")"
                                    <> (if moreTime then "; pass more than the default for one that takes long, such as a build" else "")
                              | hasCapability SystemToolExecuteCommand
                              ]
                            , [ "For get-tool-call-status: Maximum seconds to wait when wait_for_completion is true (default: 5)"
                              | hasCapability SystemToolGetToolCallStatus
                              ]
                            , [ "For wait: maximum seconds to block, capped at 300 (default: 30)"
                              | hasCapability SystemToolWait
                              ]
                            ]
                , propertyRequired = False
                }

        -- wait target parameter
        waitForTargetParam =
            ParamProperty
                { propertyKey = "for"
                , propertyType = StringParamType
                , propertyDescription = "For wait: What to wait for - a specific tool_call_id, \"any-call\" (any of your own running calls), or \"mail\" (only mail; peeked, not consumed - it still arrives normally in your next reply)"
                , propertyRequired = False
                }

        -- send-message parameters
        sendMessageToParam =
            ParamProperty
                { propertyKey = "to"
                , propertyType = StringParamType
                , propertyDescription = "For send-message: The recipient session's id"
                , propertyRequired = False
                }
        sendMessageTextParam =
            ParamProperty
                { propertyKey = "text"
                , propertyType = StringParamType
                , propertyDescription = "For send-message and send-to-tool-call: The message text"
                , propertyRequired = False
                }
        sendMessageInReplyToParam =
            ParamProperty
                { propertyKey = "in_reply_to"
                , propertyType = StringParamType
                , propertyDescription = "For send-message: Optional id of the mail this message answers"
                , propertyRequired = False
                }
        sendMessageExpectsReplyParam =
            ParamProperty
                { propertyKey = "expects_reply"
                , propertyType = BoolParamType
                , propertyDescription = "For send-message and send-to-tool-call: Hint that the recipient is expected to reply (default: false)"
                , propertyRequired = False
                }
        sendMessageInterruptParam =
            ParamProperty
                { propertyKey = "interrupt"
                , propertyType = BoolParamType
                , propertyDescription = "For send-message and send-to-tool-call: Send as Interrupt priority (default: false)"
                , propertyRequired = False
                }

        -- spawn-session parameters
        spawnSessionAgentParam =
            ParamProperty
                { propertyKey = "agent"
                , propertyType = StringParamType
                , propertyDescription = "For spawn-session: One of your own helper agent slugs, as for prompt_agent_<slug>"
                , propertyRequired = False
                }
        spawnSessionMessageParam =
            ParamProperty
                { propertyKey = "message"
                , propertyType = StringParamType
                , propertyDescription = "For spawn-session: The initial message to start the new session with"
                , propertyRequired = False
                }

        -- compact parameters (todos/helper-call-modes.md §6)
        compactSummaryParam =
            ParamProperty
                { propertyKey = "summary"
                , propertyType = StringParamType
                , propertyDescription =
                    "For compact: everything you need to keep to go on (goal, decisions, findings, open tasks, exact names). "
                        <> "Your conversation is replaced by it, so call compact alone in its turn"
                , propertyRequired = False
                }
        sandboxOpParam =
            ParamProperty
                { propertyKey = "sandbox_op"
                , propertyType = EnumParamType ["status", "snapshot"]
                , propertyDescription =
                    "For sandbox: status (the state of your session's sandbox, its snapshots and limits) or snapshot "
                        <> "(a restore point of its files before a risky step; forking the session at it is the undo)"
                , propertyRequired = False
                }
        sandboxLabelParam =
            ParamProperty
                { propertyKey = "label"
                , propertyType = StringParamType
                , propertyDescription = "For sandbox snapshot: a short label for the restore point"
                , propertyRequired = False
                }
        compactAbandonParam =
            ParamProperty
                { propertyKey = "abandon_calls"
                , propertyType = BoolParamType
                , propertyDescription = "For compact: cancel the tool calls still running in the background instead of refusing (default: false)"
                , propertyRequired = False
                }

        -- watch-session / unwatch-session parameters
        watchSessionSessionParam =
            ParamProperty
                { propertyKey = "session"
                , propertyType = StringParamType
                , propertyDescription = "For watch-session: The session to watch"
                , propertyRequired = False
                }
        watchSessionEventsParam =
            ParamProperty
                { propertyKey = "events"
                , propertyType = OpaqueParamType "array"
                , propertyDescription = "For watch-session: JSON array of event kinds to forward (e.g. [\"run.stopped\",\"tool.completed\"]); omit to forward every kind"
                , propertyRequired = False
                }
        watchSessionToolParam =
            ParamProperty
                { propertyKey = "tool"
                , propertyType = StringParamType
                , propertyDescription = "For watch-session: Glob on the tool name, for tool.* events only (e.g. \"deploy_*\")"
                , propertyRequired = False
                }
        watchSessionTtlParam =
            ParamProperty
                { propertyKey = "ttl_seconds"
                , propertyType = NumberParamType
                , propertyDescription = "For watch-session: How long the watch stays active (default: 600)"
                , propertyRequired = False
                }
        watchIdParam =
            ParamProperty
                { propertyKey = "watch_id"
                , propertyType = StringParamType
                , propertyDescription = "For unwatch-session: The id a watch-session call returned"
                , propertyRequired = False
                }

        -- cancel-tool-call optional reason
        cancelReasonParam =
            ParamProperty
                { propertyKey = "reason"
                , propertyType = StringParamType
                , propertyDescription = "For cancel-tool-call: Optional reason for cancellation"
                , propertyRequired = False
                }

        hasCapability cap = cap `elem` box.toolboxCapabilities
        commands = SystemTools.toolboxCommandLimits box
        moreTime = commands.limitMax > commands.limitDefault
        tshow = Text.pack . show :: Int -> Text

        -- list-directory parameters
        -- list-directory parameters
        listDirParams =
            if hasCapability SystemToolListDirectory
                then
                    [ ParamProperty
                        { propertyKey = "path"
                        , propertyType = StringParamType
                        , propertyDescription = "For list-directory: Directory path to list (default: '.', the current directory)"
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "recursive"
                        , propertyType = BoolParamType
                        , propertyDescription = "For list-directory: Include subdirectories recursively (default: false)"
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "include_hidden"
                        , propertyType = BoolParamType
                        , propertyDescription = "For list-directory: Include hidden files/dotfiles (default: false)"
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "name_patterns"
                        , propertyType = OpaqueParamType "array"
                        , propertyDescription =
                            "For list-directory: only entries whose file NAME (not path) matches one of these glob patterns, "
                                <> "e.g. [\"*.md\"] or [\"*Test*\"]; with recursive=true this finds files by name in a whole tree. "
                                <> "Entries are sorted by path."
                        , propertyRequired = False
                        }
                    ]
                        ++ listingOutputParams "For list-directory: "
                else []

        -- Add optional parameters only if their respective capabilities are enabled
        -- Add optional parameters only if their respective capabilities are enabled
        optionalParams =
            (if hasCapability SystemToolAttachFile then [filepathParam] else [])
                ++ ( if hasCapability SystemToolReadSession
                        then
                            [ sessionIdParam
                            , takeNParam
                            , dropNParam
                            , offsetParam
                            , limitParam
                            , includeThinkingParam
                            , includeToolResponsesParam
                            ]
                        else []
                   )
                ++ (if hasCapability SystemToolSearchSessions then [queryParam] else [])
                ++ listDirParams
                ++ (if hasCapability SystemToolExecuteCommand then [commandParam] else [])
                ++ ( if hasCapability SystemToolGetToolCallStatus
                        || hasCapability SystemToolCancelToolCall
                        || hasCapability SystemToolSendToToolCall
                        then [toolCallIdParam]
                        else []
                   )
                ++ ( if hasCapability SystemToolGetToolCallStatus
                        then
                            [ includeProgressParam
                            , waitForCompletionParam
                            ]
                        else []
                   )
                ++ ( if hasCapability SystemToolExecuteCommand || hasCapability SystemToolGetToolCallStatus || hasCapability SystemToolWait
                        then [timeoutSecondsParam]
                        else []
                   )
                ++ (if hasCapability SystemToolCancelToolCall then [cancelReasonParam] else [])
                ++ (if hasCapability SystemToolWait then [waitForTargetParam] else [])
                ++ (if hasCapability SystemToolSendMessage then [sendMessageToParam] else [])
                ++ ( if hasCapability SystemToolSendMessage || hasCapability SystemToolSendToToolCall
                        then [sendMessageTextParam]
                        else []
                   )
                ++ (if hasCapability SystemToolSendMessage then [sendMessageInReplyToParam] else [])
                ++ ( if hasCapability SystemToolSendMessage || hasCapability SystemToolSendToToolCall
                        then [sendMessageExpectsReplyParam, sendMessageInterruptParam]
                        else []
                   )
                ++ ( if hasCapability SystemToolSpawnSession
                        then [spawnSessionAgentParam, spawnSessionMessageParam]
                        else []
                   )
                ++ (if hasCapability SystemToolCompact then [compactSummaryParam, compactAbandonParam] else [])
                ++ (if hasCapability SystemToolSandbox then [sandboxOpParam, sandboxLabelParam] else [])
                ++ ( if hasCapability SystemToolWatchSession
                        then [watchSessionSessionParam, watchSessionEventsParam, watchSessionToolParam, watchSessionTtlParam]
                        else []
                   )
                ++ (if hasCapability SystemToolUnwatchSession then [watchIdParam] else [])
     in
        baseParams ++ optionalParams

-- Helper to convert capability to text
capabilityToText :: SystemToolCapability -> Text
capabilityToText SystemToolDate = "date"
capabilityToText SystemToolOperatingSystem = "operating-system"
capabilityToText SystemToolEnvVars = "env-vars"
capabilityToText SystemToolRunningUser = "running-user"
capabilityToText SystemToolHostname = "hostname"
capabilityToText SystemToolWorkingDirectory = "working-directory"
capabilityToText SystemToolProcessInfo = "process-info"
capabilityToText SystemToolUptime = "uptime"
capabilityToText SystemToolAttachFile = "attach-file"
capabilityToText SystemToolListSessions = "list-sessions"
capabilityToText SystemToolSearchSessions = "search-sessions"
capabilityToText SystemToolReadSession = "read-session"
capabilityToText SystemToolGetSessionStats = "get-session-stats"
capabilityToText SystemToolListDirectory = "list-directory"
capabilityToText SystemToolExecuteCommand = "execute-command"
capabilityToText SystemToolGetToolCallStatus = "get-tool-call-status"
capabilityToText SystemToolListRunningToolCalls = "list-running-tool-calls"
capabilityToText SystemToolCancelToolCall = "cancel-tool-call"
capabilityToText SystemToolWait = "wait"
capabilityToText SystemToolSendMessage = "send-message"
capabilityToText SystemToolSendToToolCall = "send-to-tool-call"
capabilityToText SystemToolSpawnSession = "spawn-session"
capabilityToText SystemToolWatchSession = "watch-session"
capabilityToText SystemToolUnwatchSession = "unwatch-session"
capabilityToText SystemToolCompact = "compact"
capabilityToText SystemToolSandbox = "sandbox"
capabilityToText SystemToolBudget = "budget"
capabilityToText SystemToolShowFile = "show-file"

{- | The capabilities the @system_info@ tool takes: all but @show-file@,
which is a tool of its own (@show_file@).
-}
systemInfoCapabilities :: SystemTools.Toolbox -> [SystemToolCapability]
systemInfoCapabilities box = filter (/= SystemToolShowFile) box.toolboxCapabilities

{- | Register all tools from a System toolbox: @system_info@ for its
capabilities, and @show_file@ when @show-file@ is one of them (a toolbox
with only @show-file@ has no @system_info@).
-}
registerSystemTools ::
    SystemTools.Toolbox ->
    IO (Either String [ToolRegistration])
registerSystemTools box =
    pure $ do
        info <-
            if null (systemInfoCapabilities box)
                then Right []
                else (: []) <$> registerSystemTool box
        let showFile = [registerShowFileTool box | SystemToolShowFile `elem` box.toolboxCapabilities]
        Right (info ++ showFile)

{- | The @show_file@ tool of a system toolbox with the @show-file@
capability: present a file to the user in the turn.
-}
registerShowFileTool :: SystemTools.Toolbox -> ToolRegistration
registerShowFileTool box =
    ToolRegistration
        { innerTool = mapToolResult (const ()) tool'
        , declareTool = toolDescription
        , findTool = \call ->
            if call.callToolName == getToolName llmName
                then Just (mapToolResult (const call) tool')
                else Nothing
        , toolActivation = (SystemTools.toolboxConfig box).systemToolboxActivation
        }
  where
    llmName = system2LLMName box "show_file"
    tool' = showFileTool box
    toolDescription =
        ToolDescription
            { toolDescriptionName = llmName
            , toolDescriptionText =
                "Show a file to the user: it appears in the conversation, rendered (image, SVG, CSV table, text or code, HTML) with a download link. "
                    <> "You are only told that it was shown, not its contents, so read the file another way if you need them. "
                    <> box.toolboxDescription
            , toolDescriptionParamProperties =
                [ ParamProperty
                    { propertyKey = "path"
                    , propertyType = StringParamType
                    , propertyDescription = "Path of the file to show (a relative path is read from the working directory)"
                    , propertyRequired = True
                    }
                , ParamProperty
                    { propertyKey = "caption"
                    , propertyType = StringParamType
                    , propertyDescription = "Optional caption shown with the file"
                    , propertyRequired = False
                    }
                ]
            }

-- | The tool behind 'registerShowFileTool'.
showFileTool :: SystemTools.Toolbox -> Tool ()
showFileTool box =
    ToolBase.Tool
        { ToolBase.toolDef =
            SystemTool
                SystemTools.ToolDescription
                    { SystemTools.toolDescriptionName = "show_file"
                    , SystemTools.toolDescriptionDescription = box.toolboxDescription
                    , SystemTools.toolDescriptionToolboxName = box.toolboxName
                    }
        , ToolBase.toolRun = run
        }
  where
    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run _tracer ctx args = case checkArguments [required "path" FilledText, optional "caption" TextArg] args of
        Left problem -> pure $ SystemToolError () (SystemTools.SystemInfoError (invalidArguments problem))
        Right v -> do
            let text key = case KeyMap.lookup key v of
                    Just (Aeson.String t) -> Just t
                    _ -> Nothing
                path = Text.unpack (Maybe.fromMaybe "" (text "path"))
            r <- SystemTools.executeShowFile box ctx.ctxSessionSandbox path (text "caption")
            pure $ either (SystemToolError ()) (PresentedFileResult ()) r

-------------------------------------------------------------------------------
-- Developer Tool Registration
-------------------------------------------------------------------------------

{- | Register a DeveloperToolbox tool with the LLM system.

Developer tools expose functions based on configured capabilities:
* show-spec: Display specification documentation
* read-file-range: Read specific line ranges from a file
* write-file-range: Replace line ranges in a file with new content
* patch-file: Apply a unified diff patch to a file
* help: Get detailed help for all activated capabilities
* snapshot: Deprecated, no-op (snapshots are now always taken for write-file-range/patch-file)
* restore-file: Restore a file from a snapshot

The tool accepts a 'capability' parameter to select which operation to perform.

The activation is extracted from the toolbox configuration's
'developerToolboxActivation' field.
-}
registerDeveloperTool ::
    DeveloperTools.Toolbox ->
    Either String ToolRegistration
registerDeveloperTool box =
    let
        llmName = developer2LLMName box

        -- Build parameter properties based on enabled capabilities
        paramProps = buildDeveloperToolParams box

        -- Say up front that this is also the file read/edit tool, so a model
        -- looking for "read a file" or "edit a file" finds it on the first try.
        hasCap c = c `elem` box.toolboxCapabilities
        fileToolsHint =
            if hasCap DevToolReadFileRange || hasCap DevToolWriteFileRange || hasCap DevToolPatchFile || hasCap DevToolSearchFiles
                then
                    "Also the tool to read and edit files: "
                        <> Text.intercalate
                            "; "
                            ( [ "search-files finds the lines matching a pattern (pattern='myFunction') in a file or directory and gives their line numbers, so find what you need before reading"
                              | hasCap DevToolSearchFiles
                              ]
                                ++ [ "read-file-range reads a few lines (ranges='120-180'), so read only the part you need"
                                   | hasCap DevToolReadFileRange
                                   ]
                                ++ [ "write-file-range replaces, inserts or deletes line ranges (contentBlocks: one string per range), so change a few lines without rewriting the file"
                                   | hasCap DevToolWriteFileRange
                                   ]
                                ++ [ "patch-file applies a unified diff"
                                   | hasCap DevToolPatchFile
                                   ]
                            )
                        <> ". "
                else ""

        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText =
                    "Developer tools for writing and validating agents and tools. "
                        <> fileToolsHint
                        <> (if hasCap DevToolHelp then "Use the 'help' capability to get detailed documentation for all available capabilities. " else "")
                        <> box.toolboxDescription
                , toolDescriptionParamProperties = paramProps
                }

        -- Create the tool
        tool' = developerTool box

        -- Find function - matches on the LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing

        -- Extract activation from toolbox config
        mbActivation = (DeveloperTools.toolboxConfig box).developerToolboxActivation
     in
        Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = mbActivation
                }

{- | Build parameter properties for developer tools based on enabled capabilities.

Every parameter, and every capability a description names, comes from the
enabled capabilities only: a model that reads about a capability calls it,
so a disabled one must not appear anywhere in the schema.
-}
buildDeveloperToolParams :: DeveloperTools.Toolbox -> [ParamProperty]
buildDeveloperToolParams box =
    let hasCapability cap = cap `elem` box.toolboxCapabilities
        hasAny = any hasCapability
        -- "For a, b: " naming the enabled capabilities among the given ones.
        forCaps caps =
            "For "
                <> Text.intercalate ", " [devCapabilityToText c | c <- caps, hasCapability c]
                <> ": "
        -- A sentence that only holds when a capability is enabled.
        whenCap cap t = if hasCapability cap then t else ""

        capabilityParam =
            ParamProperty
                { propertyKey = "capability"
                , propertyType = StringParamType
                , propertyDescription =
                    "Capability to execute: "
                        <> Text.intercalate ", " (map devCapabilityToText box.toolboxCapabilities)
                        <> ( if hasCapability DevToolTraverseDirectory
                                then
                                    ". traverse-directory lists a whole tree (capped at max_entries)"
                                        <> whenCap DevToolListDirectory "; to find files by name, prefer list-directory with recursive=true and name_patterns"
                                        <> whenCap DevToolSearchFiles "; to find text in files, prefer search-files"
                                else ""
                           )
                , propertyRequired = True
                }

        specNameParam =
            [ ParamProperty
                { propertyKey = "spec_name"
                , propertyType = StringParamType
                , propertyDescription = "For show-spec: Spec name (bash-tools)"
                , propertyRequired = False
                }
            | hasCapability DevToolShowSpec
            ]

        snapshotRefParam =
            [ ParamProperty
                { propertyKey = "snapshot_ref"
                , propertyType = StringParamType
                , propertyDescription = "For restore-file: MD5 hash reference of the snapshot to restore from"
                , propertyRequired = False
                }
            | hasCapability DevToolRestoreFile
            ]

        wholeReadCapText =
            let cap = DeveloperTools.toolboxWholeReadCap box
                parts =
                    [Text.pack (show n) <> " lines" | Just n <- [DeveloperTools.capMaxLines cap]]
                        <> [Text.pack (show n) <> " bytes" | Just n <- [DeveloperTools.capMaxBytes cap]]
             in if null parts then "no limit" else Text.intercalate " / " parts

        pathCaps =
            [ DevToolReadFileRange
            , DevToolWriteFileRange
            , DevToolPatchFile
            , DevToolRestoreFile
            , DevToolListDirectory
            , DevToolTraverseDirectory
            , DevToolSearchFiles
            ]
        sharedPathParam =
            [ ParamProperty
                { propertyKey = "path"
                , propertyType = StringParamType
                , propertyDescription =
                    forCaps pathCaps
                        <> "Path to the file or directory"
                        <> ( case [devCapabilityToText c | c <- [DevToolListDirectory, DevToolSearchFiles], hasCapability c] of
                                [] -> ""
                                names ->
                                    " ("
                                        <> Text.intercalate " and " names
                                        <> (if length names > 1 then " default" else " defaults")
                                        <> " to '.', the current directory"
                                        <> whenCap DevToolSearchFiles ": omit it to search the whole tree"
                                        <> ")"
                           )
                , propertyRequired = False
                }
            | hasAny pathCaps
            ]

        rangesParam =
            [ ParamProperty
                { propertyKey = "ranges"
                , propertyType = StringParamType
                , propertyDescription =
                    "1-based line ranges, comma-separated (e.g. '10-20,40'). "
                        <> whenCap
                            DevToolReadFileRange
                            ( "For read-file-range: 'N' reads line N, 'N-M' reads lines N to M; omit to read the whole file, capped at "
                                <> wholeReadCapText
                                <> " (past the cap the result has truncated=true and a hint naming the next range; explicit ranges are never capped). "
                                <> "On a large file, read with metadata_only=true first to get totalLineCount, then read the range you need. "
                            )
                        <> whenCap
                            DevToolWriteFileRange
                            ( "For write-file-range: 'N' REPLACES line N, 'N-M' REPLACES lines N to M, 'N+' INSERTS after line N, "
                                <> "'head' inserts before line 1 (use it to CREATE a new file), 'tail' appends after the last line, 'whole' replaces the entire file. "
                                <> "Use '54+' to insert after line 54; '54' would replace line 54. "
                                <> "write-file-range always needs contentBlocks too, one string per range: the new text, or \"\" to delete the lines."
                            )
                , propertyRequired = False
                }
            | hasAny [DevToolReadFileRange, DevToolWriteFileRange]
            ]

        metadataOnlyParam =
            [ ParamProperty
                { propertyKey = "metadata_only"
                , propertyType = BoolParamType
                , propertyDescription =
                    "For read-file-range: If true, return only metadata (path, totalLineCount, totalFileSize, snapshotRef, rangesParsed) "
                        <> "without the file content. Useful for a cheap status/snapshot check."
                , propertyRequired = False
                }
            | hasCapability DevToolReadFileRange
            ]

        writeFileRangeParams =
            if hasCapability DevToolWriteFileRange
                then
                    [ ParamProperty
                        { propertyKey = "contentBlocks"
                        , propertyType = OpaqueParamType "array"
                        , propertyDescription =
                            "REQUIRED for write-file-range, also to delete lines: a JSON array of strings, one per range in 'ranges', e.g. [\"new line 5\"] or [\"a\\nb\", \"c\"]. "
                                <> "A block may hold several lines separated by \\n. To delete the range's lines, pass an empty string, e.g. [\"\"]. "
                                <> "Pass an array even for a single range, not a bare string."
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "session_id"
                        , propertyType = StringParamType
                        , propertyDescription =
                            whenCap
                                DevToolReadFileRange
                                ( "For read-file-range: read from an in-progress write-file-range session's staged buffer instead of disk "
                                    <> "('path' is still required). "
                                )
                                <> "For write-file-range: Continue a multi-turn edit session (from a previous call's sessionId). "
                                <> "While a session is active, 'ranges' always refers to line numbers in the ORIGINAL file "
                                <> "(the snapshot the session started from), even after earlier edits in the session have "
                                <> "shifted line numbers around. This avoids line-number drift when making several edits to "
                                <> "the same file across separate tool calls. Omit to start a new session (requires "
                                <> "expected_snapshot_ref) or to make a normal one-shot edit (omit 'commit' too)."
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "commit"
                        , propertyType = BoolParamType
                        , propertyDescription =
                            "For write-file-range: Set to true to write a session's accumulated edits to disk and end the "
                                <> "session (returns a new afterSnapshotRef). Set to false (or omit session_id) while making "
                                <> "intermediate edits within a session; nothing is written to disk until commit=true. "
                                <> "Omit both 'commit' and 'session_id' for the original immediate single-edit behavior."
                        , propertyRequired = False
                        }
                    ]
                else []

        lockingCaps = [DevToolWriteFileRange, DevToolPatchFile]
        expectedSnapshotRefParam =
            [ ParamProperty
                { propertyKey = "expected_snapshot_ref"
                , propertyType = StringParamType
                , propertyDescription = forCaps lockingCaps <> "Optional MD5 hash for optimistic locking. Operation fails if current file content doesn't match this hash. Use value from previous operation's beforeSnapshotRef or afterSnapshotRef."
                , propertyRequired = False
                }
            | hasAny lockingCaps
            ]

        patchParam =
            [ ParamProperty
                { propertyKey = "patch"
                , propertyType = StringParamType
                , propertyDescription =
                    "For patch-file: a unified diff. Each hunk starts with '@@ -START,COUNT +START,COUNT @@', where START is the 1-based "
                        <> "line number of the hunk's first context or removed line ("
                        <> whenCap DevToolReadFileRange "read it with read-file-range first; "
                        <> "if the hunk does not match there, the nearest exact match is used). "
                        <> "Then one line per file line: ' ' (a space) + text for unchanged context, '-' + text for a removed line, '+' + text for an added line. "
                        <> "Context and removed lines must match the file exactly, including indentation and blank lines, so copy them from lines you actually read: "
                        <> "never guess a line just outside the range you read (read a wider range, or use less context). "
                        <> "A first or last context line that does not match is ignored and reported in hunkFuzz."
                , propertyRequired = False
                }
            | hasCapability DevToolPatchFile
            ]

        -- recursive, include_hidden and name_patterns are list-directory's;
        -- traverse-directory takes only a path.
        hasListing = hasCapability DevToolListDirectory
        hasSearch = hasCapability DevToolSearchFiles

        directoryParams =
            if hasListing
                then
                    [ ParamProperty
                        { propertyKey = "recursive"
                        , propertyType = BoolParamType
                        , propertyDescription = "For list-directory: Include subdirectories recursively (default: false). Entries are sorted by path."
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "include_hidden"
                        , propertyType = BoolParamType
                        , propertyDescription = "For list-directory: Include hidden files/dotfiles (default: false)"
                        , propertyRequired = False
                        }
                    ]
                else []

        listingCaps = [DevToolListDirectory, DevToolTraverseDirectory]
        listingOutParams =
            if hasAny listingCaps then listingOutputParams (forCaps listingCaps) else []

        namePatternsParam =
            [ ParamProperty
                { propertyKey = "name_patterns"
                , propertyType = OpaqueParamType "array"
                , propertyDescription =
                    "For "
                        <> Text.intercalate " and " (["list-directory" | hasListing] ++ ["search-files on a directory" | hasSearch])
                        <> ": glob patterns matched against each file NAME, not its path, e.g. [\"*.hs\"] or [\"*Test*\"] "
                        <> "(a pattern with a '/' such as 'src/*.hs' never matches: narrow the directory with 'path' instead)"
                        <> whenCap DevToolListDirectory "; with list-directory recursive=true it finds files by name in a whole tree"
                , propertyRequired = False
                }
            | hasListing || hasSearch
            ]

        ignoredCaps = [DevToolListDirectory, DevToolTraverseDirectory, DevToolSearchFiles]
        includeIgnoredParam =
            [ ParamProperty
                { propertyKey = "include_ignored"
                , propertyType = BoolParamType
                , propertyDescription =
                    forCaps ignoredCaps
                        <> "a recursive listing or a directory search leaves out what .gitignore ignores "
                        <> "(outside a git work tree: dist-newstyle, node_modules, target, _build, __pycache__) and says so in 'ignored'. "
                        <> "true includes them (default: false); to look inside one ignored directory, give it as 'path' instead"
                , propertyRequired = False
                }
            | hasAny ignoredCaps
            ]

        searchParams =
            if hasSearch
                then
                    [ ParamProperty
                        { propertyKey = "pattern"
                        , propertyType = StringParamType
                        , propertyDescription =
                            "REQUIRED for search-files: the text to look for, as a literal substring (e.g. 'hasCapability'). "
                                <> "Returns the matching lines with their line numbers ('N<TAB>text' for a file, 'path:N<TAB>text' for a directory), "
                                <> "capped at "
                                <> Text.pack (show DeveloperTools.defaultSearchMaxResults)
                                <> " matches by default"
                                <> whenCap DevToolReadFileRange "; then read-file-range a range around a match"
                                <> "."
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "regex"
                        , propertyType = BoolParamType
                        , propertyDescription = "For search-files: treat 'pattern' as a POSIX extended regex (default: false, literal text)"
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "ignore_case"
                        , propertyType = BoolParamType
                        , propertyDescription = "For search-files: match regardless of case (default: false)"
                        , propertyRequired = False
                        }
                    , ParamProperty
                        { propertyKey = "max_results"
                        , propertyType = NumberParamType
                        , propertyDescription =
                            "For search-files: matches returned at most (default: "
                                <> Text.pack (show DeveloperTools.defaultSearchMaxResults)
                                <> ", max: "
                                <> Text.pack (show DeveloperTools.maxSearchMaxResults)
                                <> ")"
                        , propertyRequired = False
                        }
                    ]
                else []
     in [capabilityParam]
            ++ specNameParam
            ++ snapshotRefParam
            ++ sharedPathParam
            ++ rangesParam
            ++ metadataOnlyParam
            ++ writeFileRangeParams
            ++ expectedSnapshotRefParam
            ++ patchParam
            ++ directoryParams
            ++ listingOutParams
            ++ namePatternsParam
            ++ includeIgnoredParam
            ++ searchParams

{- | The @max_entries@ and @details@ parameters of a directory listing
(list-directory, traverse-directory), each description starting with the
given prefix ("For list-directory: ").
-}
listingOutputParams :: Text -> [ParamProperty]
listingOutputParams prefix =
    [ ParamProperty
        { propertyKey = "max_entries"
        , propertyType = NumberParamType
        , propertyDescription =
            prefix
                <> "entries returned at most (default: "
                <> Text.pack (show DirectoryListing.defaultListingMaxEntries)
                <> ", max: "
                <> Text.pack (show DirectoryListing.maxListingMaxEntries)
                <> "). A longer listing says truncated=true, how many entries matched (entryCount) and where they are: "
                <> "narrow 'path' or filter with name_patterns rather than listing a whole tree"
        , propertyRequired = False
        }
    , ParamProperty
        { propertyKey = "details"
        , propertyType = BoolParamType
        , propertyDescription =
            prefix
                <> "false (default) returns 'listing', one line per entry: a directory ends with '/', "
                <> "a file is followed by a tab and its size in bytes. "
                <> "true returns 'entries' instead, one object per entry with type, size, modification time and permissions (larger)"
        , propertyRequired = False
        }
    ]

-- Helper to convert developer capability to text
devCapabilityToText :: DeveloperToolCapability -> Text
devCapabilityToText DevToolShowSpec = "show-spec"
devCapabilityToText DevToolValidateAgent = "validate-agent"
devCapabilityToText DevToolCreateAgent = "create-agent"
devCapabilityToText DevToolCreateTool = "create-tool"
devCapabilityToText DevToolReadFileRange = "read-file-range"
devCapabilityToText DevToolWriteFileRange = "write-file-range"
devCapabilityToText DevToolPatchFile = "patch-file"
devCapabilityToText DevToolHelp = "help"
devCapabilityToText DevToolSnapshot = "snapshot"
devCapabilityToText DevToolRestoreFile = "restore-file"
devCapabilityToText DevToolListDirectory = "list-directory"
devCapabilityToText DevToolTraverseDirectory = "traverse-directory"
devCapabilityToText DevToolBuildCommand = "build-command"
devCapabilityToText DevToolSearchFiles = "search-files"

{- | Register all tools from a Developer toolbox.

Currently Developer toolboxes expose a single tool, named by 'developer2LLMName'.
-}
registerDeveloperTools ::
    DeveloperTools.Toolbox ->
    IO (Either String [ToolRegistration])
registerDeveloperTools box =
    pure $ case registerDeveloperTool box of
        Left err -> Left err
        Right reg -> Right [reg]

-------------------------------------------------------------------------------
-- Lua Tool Registration
-------------------------------------------------------------------------------

{- | Build a dynamic tool description for a Lua toolbox based on its configuration.

This generates a comprehensive description that includes:
* The user-provided short description
* What a script gives back
* The signatures of the available modules, based on configuration
* Security restrictions
* An example that calls an allowed tool, when there is one
-}
buildLuaToolDescription :: LuaToolboxDescription -> Text
buildLuaToolDescription config =
    let
        -- Check which modules have actual functionality enabled
        hasFileAccess = LuaCatalog.hasFileAccess config
        deniedHosts = luaToolboxEffectiveDeniedHosts config
        httpApi = "http: get(url, options), post(url, body, options), request({method = 'PUT', url = ..., body = ..., headers = {...}}) -> {status, headers, body}, header names in lowercase. options is {headers = {['Accept'] = 'text/plain'}}, body is a string " :: Text
        httpModuleLine = case luaToolboxEffectiveHttpMode config of
            LuaHttpDenylist
                | null deniedHosts -> httpApi <> "(any host)"
                | otherwise -> httpApi <> "(any host except: " <> Text.intercalate ", " deniedHosts <> ")"
            LuaHttpAllowlist
                | not (LuaCatalog.hasHttpAccess config) -> "http (disabled - no allowed hosts configured)"
                | null deniedHosts -> httpApi <> "(host restricted to: " <> Text.intercalate ", " config.luaToolboxAllowedHosts <> ")"
                | otherwise -> httpApi <> "(host restricted to: " <> Text.intercalate ", " config.luaToolboxAllowedHosts <> "; never: " <> Text.intercalate ", " deniedHosts <> ")"
        hasToolAccess = LuaCatalog.hasToolAccess config

        -- Build module list dynamically
        coreModules :: [Text]
        coreModules =
            [ "json: encode(value) -> string; decode(string) -> value"
            , "text (exact text, never patterns): text.split(s, sep) -> array, so: for _, line in ipairs(text.split(s, '\\n')) do; text.find(s, sub) -> first, last; text.startswith(s, x); text.endswith(s, x); text.trim(s); text.sub, text.len, text.lower and text.upper are those of string, for UTF-8. To replace or match use Lua's string library, with patterns: string.gsub(s, '%s+$', ''), string.match(s, '%d+')"
            , "time: now() -> seconds since 1970; format(seconds, '%Y-%m-%d'); diff(a, b); sleep(seconds)"
            ]

        optionalModules :: [Text]
        optionalModules =
            [ if hasFileAccess
                then "fs: to look at or change part of a file, start with search, not read. search(path, text) -> array of {line, text}, the lines that contain the exact text (never a pattern), in a file or in the files of a directory (each then has path too); search(path, text, n) adds around, the text with n more lines on each side; read(path, first, last) -> string, only those lines; read(path) -> string, the whole file, for the script to work on; write(path, content) -> true (replaces the file); patch(path, old, new) -> ok, error, diff (replaces every occurrence of the exact text old, use it for a small change); list(dir) -> array of names; exists(path), isdir(path), isfile(path), mkdir(path). Paths outside the file sandbox are refused"
                else "fs (disabled - no file sandbox configured)"
            , httpModuleLine
            , if hasToolAccess
                then "tools: call(name, arguments) -> {status, output, error}; status is 'ok', 'error', 'not-found' or 'not-allowed'. When it is 'ok', output is what the tool gave, ready to use: for SQLite {columns, rows}, each row an array in the order of columns; for a script or MCP tool its text, or a table when that text is a JSON object or array (already decoded: use output.some_field). Otherwise error is the message. Tools you can call: " <> Text.intercalate ", " config.luaToolboxAllowedTools
                else "tools (disabled - no allowed tools configured)"
            ]

        allModules = coreModules ++ optionalModules
        moduleList = " " <> Text.intercalate "\n- " allModules

        -- What a tool gives back depends on its kind, so the example reads
        -- the output of a SQLite query and of a script tool when both can be
        -- called.
        exampleScript = case config.luaToolboxAllowedTools of
            names@(firstTool : _) ->
                let queryName = List.find (\name -> "sqlite_" `Text.isPrefixOf` name && "_query" `Text.isSuffixOf` name) names
                    scriptName = List.find ("bash_" `Text.isPrefixOf`) names
                    call var name =
                        "local " <> var <> " = tools.call('" <> name <> "', {--[[ the arguments of that tool ]]})\n"
                            <> "if " <> var <> ".status ~= 'ok' then return {error = " <> var <> ".error} end\n"
                    readRows =
                        "local firsts = {}\n"
                            <> "for i, row in ipairs(found.output.rows) do firsts[i] = row[1] end -- a row is an array: row[1] is its first column\n"
                 in case (queryName, scriptName) of
                        (Just query, Just script) ->
                            call "found" query <> readRows <> call "ran" script
                                <> "return {firsts = firsts, output = ran.output} -- a table when the script tool prints JSON: ran.output.some_field"
                        (Just query, Nothing) -> call "found" query <> readRows <> "return firsts"
                        (Nothing, Just script) -> call "ran" script <> "return ran.output -- a table when the script tool prints JSON: ran.output.some_field"
                        (Nothing, Nothing) -> call "result" firstTool <> "return result.output"
            []
                | hasFileAccess -> fileExampleScript
                | otherwise -> "return {parts = text.split('a,b', ',')}"

        -- Shown also next to the example of a tool call: without it, a 35B
        -- model returned a whole file to change one line of it.
        fileExampleScript :: Text
        fileExampleScript =
            "-- Change one setting of a large file. First script: find it, do not return the whole file\n"
                <> "local found, err = fs.search('server.ini', 'timeout', 3)\n"
                <> "if not found then return {error = err} end\n"
                <> "return found -- [{line = 120, text = 'timeout = 5', around = ...}]\n"
                <> "-- Second script: return fs.patch('server.ini', 'timeout = 5', 'timeout = 9')"

        -- The tool example comes first: with the file example before it, the
        -- same model decoded the output of a script tool a second time.
        examples = [exampleScript] <> [fileExampleScript | hasFileAccess && hasToolAccess]
     in
        config.luaToolboxDescription
            <> "\n\nRuns the Lua 5.4 source code in 'script' (Lua has no 'continue' statement: use if), from a clean state each time, for at most "
            <> Text.pack (show config.luaToolboxMaxExecutionTimeSeconds)
            <> " seconds. A script that takes longer is stopped and returns nothing; what it did until then (files, tool calls) stays.\n\n"
            <> "RESULT: a JSON array of the values the script returns, in order. "
            <> "Example: return {status='ok', data=123} -> [{\"status\":\"ok\",\"data\":123}]. "
            <> "When the script prints (print, io.write), the result is {\"values\": that array, \"printed\": the text}; an error also shows what was printed before it.\n\n"
            <> "MODULES (globals in the script, no require needed; not tools of their own). A function that fails returns nil or false, then the error message:\n-"
            <> moduleList
            <> Text.concat ["\n\nEXAMPLE SCRIPT:\n" <> example | example <- examples]

{- | Register a Lua toolbox with the LLM system.

Lua toolboxes expose:
* execute: Execute arbitrary Lua code

The 'execute' tool is always available.

The activation is extracted from the toolbox configuration's
'luaToolboxActivation' field.

Returns 'Left' if the tool cannot be registered.
-}
registerLuaTool ::
    LuaTools.Toolbox ->
    Either String ToolRegistration
registerLuaTool box =
    let
        toolName = "execute"
        llmName = lua2LLMName box toolName

        paramProps =
            [ ParamProperty
                { propertyKey = "script"
                , propertyType = StringParamType
                , propertyDescription = "Lua script source code to execute"
                , propertyRequired = True
                }
            , ParamProperty
                { propertyKey = "timeout"
                , propertyType = NumberParamType
                , propertyDescription = "Time limit of this call in seconds, to stop the script earlier than the " <> Text.pack (show config.luaToolboxMaxExecutionTimeSeconds) <> " seconds it has otherwise. It cannot give it more"
                , propertyRequired = False
                }
            ]

        -- Build dynamic description based on configuration
        config = LuaTools.toolboxConfig box
        luaDescription = buildLuaToolDescription config

        toolDescription =
            ToolDescription
                { toolDescriptionName = llmName
                , toolDescriptionText = luaDescription
                , toolDescriptionParamProperties = paramProps
                }

        -- Create the tool
        tool' = luaTool box

        -- Find function - matches on the LLM name
        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool'
                else Nothing

        -- Extract activation from toolbox config
        mbActivation = config.luaToolboxActivation
     in
        Right $
            ToolRegistration
                { innerTool = mapToolResult (const ()) tool'
                , declareTool = toolDescription
                , findTool = find
                , toolActivation = mbActivation
                }

{- | Register all tools from a Lua toolbox.

Lua toolboxes expose a single execute tool.
-}
registerLuaTools ::
    LuaTools.Toolbox ->
    IO (Either String [ToolRegistration])
registerLuaTools box =
    pure $ case registerLuaTool box of
        Left err -> Left err
        Right reg -> Right [reg]

{- | Builder for a Lua toolbox tool.

This creates a tool that executes Lua scripts in a sandboxed environment.
The tool accepts a 'script' parameter containing the Lua source code.

The tool execution:
1. Extracts the script, and its optional time limit, from the arguments
2. Gets the tool portal from the execution context
3. Executes the script with portal access, passing the parent context for
   OS integration field propagation (World, EventQueue) to enable TUI
   visibility for nested subcalls
4. Returns the values as a JSON array; next to what the script printed, if it did

Errors are properly caught and returned as LuaToolError.
-}
luaTool :: LuaTools.Toolbox -> Tool ()
luaTool box =
    ToolBase.Tool
        { ToolBase.toolDef = LuaTool box.toolboxName (LuaCatalog.enabledModules (LuaTools.toolboxConfig box))
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer ctx args =
        case checkArguments [required "script" TextArg, optional "timeout" (PositiveNumber "a number of seconds")] args of
            Left problem -> pure $ LuaToolError call (invalidArguments problem)
            Right v -> do
                let limit = callTimeout v
                    script = case KeyMap.lookup "script" v of
                        Just (Aeson.String txt) -> txt
                        _ -> ""
                -- Execute script with portal, passing the parent context and tracer
                -- The parent context enables OS integration fields to propagate
                -- to nested subcalls for TUI visibility
                (result, printed) <-
                    LuaTools.executeScriptWithin
                        (contramap LuaToolsTrace tracer)
                        box
                        limit
                        script
                        ctx
                        (Context.ctxToolPortal ctx)

                -- What the script asked the client for, which a failed one left unsaid.
                asked <- maybe (pure Nothing) Context.cpEnded (Context.ctxClientPortal ctx)

                case result of
                    Left err ->
                        pure $
                            LuaToolError call $
                                LuaTools.scriptErrorMessage err
                                    <> maybe "" ("\n\nPrinted before the error:\n" <>) printed
                                    <> maybe "" ("\n\n" <>) asked
                    Right execResult ->
                        pure $
                            LuaToolResult call $
                                case printed of
                                    Nothing -> Aeson.toJSON values
                                    Just txt -> Aeson.object ["values" Aeson..= values, "printed" Aeson..= txt]
                      where
                        values = LuaTools.resultValues execResult

    -- The time limit the call asks for, in whole seconds
    callTimeout :: KeyMap.KeyMap Aeson.Value -> Maybe Int
    callTimeout v = case KeyMap.lookup (AesonKey.fromText "timeout") v of
        Just (Aeson.Number n) -> Just (max 1 (ceiling (min 1e9 (Scientific.toRealFloat n :: Double))))
        _ -> Nothing

-------------------------------------------------------------------------------
-- Internal tool builders (copied from Tools to avoid import cycle)
-------------------------------------------------------------------------------

-- | Builder for a tool based on a Bash script-description.
bashTool ::
    BashTools.RunOptions ->
    ScriptDescription ->
    Tool ()
bashTool opts script =
    ToolBase.Tool
        { ToolBase.toolDef = BashTool script
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer ctx v = do
        cfg <- getToolRuntimeConfig
        case scriptProcessOf script.scriptInfo of
            -- A service is started, not run to completion: the result is its handle.
            Just p | p.processMode == ModeService -> do
                let svcOpts = Service.defaultServiceOptions{Service.svcRingEvents = opts.runStreamResultEvents}
                ret <- Service.startService svcOpts cfg Service.globalProcessRegistry (getToolName (bash2LLMName script)) script ctx v
                case ret of
                    Left err -> pure $ BashToolError call err
                    Right started -> pure $ BlobToolSuccess call (toStrict (Aeson.encode started)) Nothing
            _ -> do
                ret <- BashTools.runValueWithOptions opts cfg (contramap BashToolsRunTrace tracer) script (Just ctx) v
                case ret of
                    Left err -> pure $ BashToolError call err
                    Right rsp -> pure $ BlobToolSuccess call rsp Nothing

-- | Builder for a tool based on an MCP toolbox tool.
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
        -- @todos/session-sandbox.md@ §9.2: a per-session server is the
        -- session's own, started inside its sandbox at its first call.
        target <- case toolbox.sessionResolver of
            Nothing -> pure (Right toolbox)
            Just resolve -> resolve (Context.ctxSessionSandbox ctx) (Context.ctxSessionId ctx)
        case target of
            Left why -> pure $ McpToolError call (Text.unpack why)
            Right box -> do
                ret <- McpTools.callTool box desc (Just v) (Context.ctxProgressCallback ctx)
                reportMcpResources ctx ret
                pure $ ToolBase.mcpCallResult call ret
    run _tracer _ctx other =
        pure $ McpToolError call (either (Text.unpack . invalidArguments) (const "") (checkArguments [] other))

{- | §6.2: what an MCP call result says it used
(@_meta["buckette/resources"]@), and whether it failed, to the budget of
the call, when it has one.
-}
reportMcpResources :: ToolExecutionContext -> McpClient.ToolCallResponse -> IO ()
reportMcpResources ctx ret = case Context.ctxResourceReporter ctx of
    Nothing -> pure ()
    Just reporter -> case ret of
        Just (Right rsp) -> do
            mapM_ reporter.rrReported (mcpResultResources rsp.getCallToolResult.meta)
            case rsp.getCallToolResult.isError of
                Just True -> reporter.rrFailed
                _ -> pure ()
        _ -> reporter.rrFailed

-- | Builder for a tool based on an IO-tool script-description.
ioTool ::
    (Aeson.FromJSON a) =>
    -- | The arguments the tool declares; none: they are not checked
    [Arg] ->
    IOScript a ByteString ->
    Tool ()
ioTool declared script =
    ToolBase.Tool
        { ToolBase.toolDef = IOTool script.description
        , ToolBase.toolRun = run
        }
  where
    call = ()
    run tracer ctx v = do
        let adaptTrace = IOToolsTrace . IOTools.adaptTraceInput (const v)
        ret <- IOTools.runValue declared (contramap adaptTrace tracer) script ctx v
        case ret of
            Left err -> pure $ IOToolError call err
            Right rsp -> pure $ BlobToolSuccess call rsp Nothing

-- | Builder for the SQLite promote tool.
sqlitePromoteTool ::
    SqliteTools.Toolbox ->
    Tool ()
sqlitePromoteTool box =
    ToolBase.Tool
        { ToolBase.toolDef = SqliteTool toolDesc
        , ToolBase.toolRun = run
        }
  where
    call = ()

    toolDesc =
        SqliteTools.ToolDescription
            { SqliteTools.toolDescriptionName = "promote"
            , SqliteTools.toolDescriptionDescription = box.toolboxDescription
            , SqliteTools.toolDescriptionToolboxName = box.toolboxName
            }

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run _tracer ctx v =
        case checkArguments SqliteTools.promoteArguments v >>= decodeArguments . Aeson.Object of
            Left problem -> pure $ SqliteToolError call (SqliteTools.SqlError (invalidArguments problem))
            Right input -> do
                result <- SqliteTools.promoteSnapshot box ctx input
                case result of
                    Left err  -> pure $ SqliteToolError call err
                    Right rsp ->
                        let bs = toStrict $ Aeson.encode rsp
                        in pure $ BlobToolSuccess call bs Nothing

-- | Builder for the SQLite tool that goes back to the original.
sqliteUndoTool ::
    SqliteTools.Toolbox ->
    Tool ()
sqliteUndoTool box =
    ToolBase.Tool
        { ToolBase.toolDef =
            SqliteTool
                SqliteTools.ToolDescription
                    { SqliteTools.toolDescriptionName = "undo_all"
                    , SqliteTools.toolDescriptionDescription = box.toolboxDescription
                    , SqliteTools.toolDescriptionToolboxName = box.toolboxName
                    }
        , ToolBase.toolRun = run
        }
  where
    call = ()

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run _tracer ctx v =
        case checkArguments [] v of
            Left problem -> pure $ SqliteToolError call (SqliteTools.SqlError (invalidArguments problem))
            Right _ ->
                either (SqliteToolError call) (\r -> BlobToolSuccess call (toStrict (Aeson.encode r)) Nothing)
                    <$> SqliteTools.undoAll box ctx

-- | Builder for the SQLite versions tool.
sqliteVersionsTool ::
    SqliteTools.Toolbox ->
    Tool ()
sqliteVersionsTool box =
    ToolBase.Tool
        { ToolBase.toolDef = SqliteTool toolDesc
        , ToolBase.toolRun = run
        }
  where
    call = ()

    toolDesc =
        SqliteTools.ToolDescription
            { SqliteTools.toolDescriptionName = "versions"
            , SqliteTools.toolDescriptionDescription = box.toolboxDescription
            , SqliteTools.toolDescriptionToolboxName = box.toolboxName
            }

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run _tracer ctx v =
        case checkArguments SqliteTools.versionsArguments v >>= decodeArguments . Aeson.Object of
            Left problem -> pure $ SqliteToolError call (SqliteTools.SqlError (invalidArguments problem))
            Right input -> do
                result <- SqliteTools.listVersions box ctx input
                case result of
                    Left err  -> pure $ SqliteToolError call err
                    Right rsp ->
                        let bs = toStrict $ Aeson.encode rsp
                        in pure $ BlobToolSuccess call bs Nothing

-- | Builder for a tool based on a SQLite toolbox.
sqliteTool ::
    SqliteTools.Toolbox ->
    Tool ()
sqliteTool box =
    ToolBase.Tool
        { ToolBase.toolDef = SqliteTool toolDesc
        , ToolBase.toolRun = run
        }
  where
    call = ()

    -- Build tool description from toolbox
    -- Build tool description from toolbox
    toolDesc =
        SqliteTools.ToolDescription
            { SqliteTools.toolDescriptionName = "query"
            , SqliteTools.toolDescriptionDescription = box.toolboxDescription
            , SqliteTools.toolDescriptionToolboxName = box.toolboxName
            }

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run tracer ctx v =
        case checkArguments SqliteTools.queryArguments v >>= decodeArguments . Aeson.Object of
            Left problem -> pure $ SqliteToolError call (SqliteTools.SqlError (invalidArguments problem))
            Right input -> do
                result <- SqliteTools.executeQuery (Prod.contramap SqliteToolsTrace tracer) box ctx input
                case result of
                    Left err  -> pure $ SqliteToolError call err
                    Right rsp -> pure $ SqliteToolResult call rsp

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
    declared = map propertyKey (buildSystemToolParams box)

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run tracer ctx args =
        case SystemTools.checkSystemArguments box declared args of
            Left err -> pure $ SystemToolError call err
            Right (cap, v) -> do
                -- Route based on capability
                if cap == "attach-file"
                    then handleAttachFile tracer v
                    else if cap == "list-directory"
                        then handleListDirectory tracer v
                        else if cap == "execute-command"
                            then handleExecuteCommand ctx v
                            else if cap == "get-tool-call-status"
                                then handleGetToolCallStatus ctx v
                                else if cap == "list-running-tool-calls"
                                    then handleListRunning ctx
                                    else if cap == "cancel-tool-call"
                                        then handleCancel ctx v
                                        else if cap == "wait"
                                            then handleWait ctx v
                                            else if cap == "send-message"
                                                then handleSendMessage ctx v
                                                else if cap == "send-to-tool-call"
                                                  then handleSendToToolCall ctx v
                                                  else if cap == "spawn-session"
                                                    then handleSpawnSession ctx v
                                                    else if cap == "watch-session"
                                                        then handleWatchSession ctx v
                                                        else if cap == "unwatch-session"
                                                            then handleUnwatchSession ctx v
                                                          else if cap == "compact"
                                                            then handleCompact ctx v
                                                          else if cap == "sandbox"
                                                            then handleSandbox ctx v
                                                          else if cap == "budget"
                                                            then handleBudget ctx
                                                            else if cap == "list-sessions"
                                                                then handleListSessions tracer ctx
                                                                else do
                                            -- Extract optional parameters for session introspection capabilities
                                            let mSessionId = case KeyMap.lookup (AesonKey.fromText "session_id") v of
                                                    Just (Aeson.String sid) -> Just sid
                                                    _ -> Nothing
                                            let mQuery = case KeyMap.lookup (AesonKey.fromText "query") v of
                                                    Just (Aeson.String q) -> Just q
                                                    _ -> Nothing

                                            -- Extract read-session parameters
                                            let mReadParams =
                                                    if cap == "read-session"
                                                        then Just $ extractReadSessionParams v
                                                        else Nothing

                                            result <- SystemTools.executeQueryWithParams (Prod.contramap SystemToolsTrace tracer) (askedFrom ctx []) cap mSessionId mQuery mReadParams
                                            case result of
                                                Left err -> pure $ SystemToolError call err
                                                Right rsp -> pure $ SystemToolResult call rsp

    -- The session that asks is the call's, never one the model names.
    askedFrom :: ToolExecutionContext -> [SystemTools.LiveSession] -> SystemTools.Toolbox
    askedFrom ctx live =
        box
            { SystemTools.toolboxSessionIntrospection =
                fmap (\c -> c{SystemTools.introspectionAsking = Just asking, SystemTools.introspectionLive = live}) (SystemTools.toolboxSessionIntrospection box)
            }
      where
        asking =
            SystemTools.AskingSession
                { SystemTools.askConversation = Context.ctxConversationId ctx
                , SystemTools.askSession = Context.ctxSessionId ctx
                , SystemTools.askForkedFrom = Context.ctxSessionSoFar ctx >>= SessionTypes.forkedFromSessionId
                , SystemTools.askInSession = Maybe.isJust (Context.ctxSessionSoFar ctx)
                }

    -- Handle the get-tool-call-status capability
    handleGetToolCallStatus :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleGetToolCallStatus ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (statusParams :: SystemTools.GetToolCallStatusParams) -> do
                result <- ToolCallStatus.getToolCallStatus ctx statusParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right statusResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "get-tool-call-status" (Aeson.toJSON statusResult) 0 Nothing

    -- Handle the list-running-tool-calls capability
    handleListRunning :: ToolExecutionContext -> IO (CallResult ())
    handleListRunning ctx = do
        result <- ToolCallStatus.listRunningToolCalls ctx
        case result of
            Left err -> pure $ SystemToolError call err
            Right listResult ->
                pure $ SystemToolResult call $ SystemTools.QueryResult "list-running-tool-calls" (Aeson.toJSON listResult) 0 Nothing

    -- Handle the wait capability (todos/session-mailbox.md, Phase 2)
    handleWait :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleWait ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (waitParams :: SystemTools.WaitParams) -> do
                result <- ToolCallStatus.waitForCallsOrMail ctx waitParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right waitResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "wait" (Aeson.toJSON waitResult) 0 Nothing

    -- Handle the send-message capability (todos/session-mailbox.md, Phase 4)
    handleSendMessage :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleSendMessage ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (sendParams :: SystemTools.SendMessageParams) -> do
                result <- Mail.sendMessageToSession ctx sendParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right sendResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "send-message" (Aeson.toJSON sendResult) 0 Nothing

    -- Handle the send-to-tool-call capability (todos/session-mailbox.md, §3)
    handleSendToToolCall :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleSendToToolCall ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (sendParams :: SystemTools.SendToToolCallParams) -> do
                result <- Mail.sendToToolCall ctx sendParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right sendResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "send-to-tool-call" (Aeson.toJSON sendResult) 0 Nothing

    -- Handle the spawn-session capability (todos/session-mailbox.md, Phase 4)
    handleSpawnSession :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleSpawnSession ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (spawnParams :: SystemTools.SpawnSessionParams) -> do
                result <- Mail.spawnSession ctx spawnParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right spawnResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "spawn-session" (Aeson.toJSON spawnResult) 0 Nothing

    -- Handle the watch-session capability (todos/session-mailbox.md, Phase 6)
    handleWatchSession :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleWatchSession ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (watchParams :: SystemTools.WatchSessionParams) -> do
                result <- Mail.watchSession ctx watchParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right watchResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "watch-session" (Aeson.toJSON watchResult) 0 Nothing

    -- Handle the compact capability (todos/helper-call-modes.md §6): a tail
    -- call of the agent into itself, with the model's summary as the prompt.
    handleCompact :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleCompact ctx params =
        case KeyMap.lookup "summary" params of
            Just (Aeson.String summary) | not (Text.null (Text.strip summary)) -> do
                let abandon = KeyMap.lookup "abandon_calls" params == Just (Aeson.Bool True)
                    request =
                        SessionMailbox.ContinueCall
                            { SessionMailbox.ccTarget = Nothing
                            , SessionMailbox.ccPrompt = SessionContinue.compactionPrompt summary Nothing
                            , SessionMailbox.ccReason = SessionTypes.ContinueCompaction
                            , SessionMailbox.ccNarrowing = SessionMailbox.noNarrowing
                            }
                continued <- TailCall.requestContinue ctx abandon request
                case continued of
                    Left err -> pure $ SystemToolError call (SystemTools.SystemInfoError err)
                    Right requestId ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "compact" (TailCall.compactResult requestId) 0 Nothing
            _ -> pure $ SystemToolError call (SystemTools.MissingParameterError "summary")

    -- Handle the budget capability (todos/buckette-integration.md §9): what
    -- the session's run, or the share its caller gave it, may still use.
    -- Amounts only: no bucket, no class, nothing about the key.
    handleBudget :: ToolExecutionContext -> IO (CallResult ())
    handleBudget ctx = do
        let ConversationId u = ctx.ctxConversationId
        mEnv <- BudgetSession.getBudgetEnvFor (UUID.toText u)
        view <- case mEnv of
            Nothing -> pure Nothing
            Just env ->
                Budget.sessionBudgetView env False (UUID.toText u)
        pure $ SystemToolResult call $ SystemTools.QueryResult "budget" (Maybe.fromMaybe (Aeson.object ["budgeted" Aeson..= False]) view) 0 Nothing

    -- Handle the sandbox capability (todos/session-sandbox.md §10): the
    -- session's sandbox status, or a snapshot with a label.
    handleSandbox :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleSandbox ctx params = case ctx.ctxSessionSandbox of
        Nothing -> pure $ SystemToolError call (SystemTools.SystemInfoError "this session has no sandbox")
        Just hook -> case KeyMap.lookup "sandbox_op" params of
            Just (Aeson.String "snapshot") -> do
                let label = case KeyMap.lookup "label" params of
                        Just (Aeson.String l) | not (Text.null (Text.strip l)) -> Just l
                        _ -> Nothing
                r <- hook.sshSnapshot label
                case r of
                    Left err -> pure $ SystemToolError call (SystemTools.SystemInfoError err)
                    Right row -> pure $ SystemToolResult call $ SystemTools.QueryResult "sandbox" row 0 Nothing
            op
                | op `elem` [Nothing, Just (Aeson.String "status")] ->
                    hook.sshStatus >>= \mst -> case mst of
                        Nothing -> pure $ SystemToolError call (SystemTools.SystemInfoError "this session has no sandbox")
                        Just st -> pure $ SystemToolResult call $ SystemTools.QueryResult "sandbox" st 0 Nothing
                | otherwise -> pure $ SystemToolError call (SystemTools.SystemInfoError "sandbox_op is status or snapshot")

    -- Handle the unwatch-session capability (todos/session-mailbox.md, Phase 6)
    handleUnwatchSession :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleUnwatchSession ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (unwatchParams :: SystemTools.UnwatchSessionParams) -> do
                result <- Mail.unwatchSession ctx unwatchParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right unwatchResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "unwatch-session" (Aeson.toJSON unwatchResult) 0 Nothing

    -- Handle the list-sessions capability, with the live sessions of the
    -- mail router: one that was spawned just now may not be stored yet
    -- (@todos/session-mailbox.md@, Phase 4, §5).
    handleListSessions :: Tracer IO Trace -> ToolExecutionContext -> IO (CallResult ())
    handleListSessions tracer ctx = do
        live <- maybe (pure []) SessionMailbox.mrList (Context.ctxMailRouter ctx)
        let sessions = [SystemTools.LiveSession sid (SessionMailbox.miParent info) (SessionMailbox.miStatus info) | (sid, info) <- live]
        either (SystemToolError call) (SystemToolResult call)
            <$> SystemTools.executeQueryWithParams (Prod.contramap SystemToolsTrace tracer) (askedFrom ctx sessions) "list-sessions" Nothing Nothing Nothing

    -- Handle the cancel-tool-call capability
    handleCancel :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleCancel ctx params =
        case decodeArguments (Aeson.Object params) of
            Left problem ->
                pure $ SystemToolError call (SystemTools.SystemInfoError (invalidArguments problem))
            Right (cancelParams :: SystemTools.CancelToolCallParams) -> do
                result <- ToolCallStatus.cancelToolCallById ctx cancelParams
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right cancelResult ->
                        pure $ SystemToolResult call $ SystemTools.QueryResult "cancel-tool-call" (Aeson.toJSON cancelResult) 0 Nothing


    -- Handle the attach-file capability
    handleAttachFile :: Tracer IO Trace -> Aeson.Object -> IO (CallResult ())
    handleAttachFile tracer params = do
        case KeyMap.lookup (AesonKey.fromText "filepath") params of
            Just (Aeson.String filePath) -> do
                result <- SystemTools.executeAttachFile (Prod.contramap SystemToolsTrace tracer) box (Text.unpack filePath)
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right attachResult -> do
                        -- Convert AttachFileResult to MediaAttachment and return as BlobToolSuccess
                        let mediaType = SystemTools.detectMediaType (Text.unpack filePath)
                        case mediaType of
                            Nothing -> pure $ SystemToolError call (SystemTools.SystemInfoError "Could not detect media type")
                            Just mt -> do
                                -- Decode base64 data back to raw bytes for BlobToolSuccess
                                let base64Data = SystemTools.attachBase64Data attachResult
                                case B64.decode (Text.encodeUtf8 base64Data) of
                                    Left err ->
                                        pure $ SystemToolError call (SystemTools.SystemInfoError $ "Failed to decode base64: " <> Text.pack err)
                                    Right bytes ->
                                        pure $ BlobToolSuccess call bytes (Just mt)
            _ -> pure $ SystemToolError call (SystemTools.MissingParameterError "filepath")

    -- Handle the list-directory capability
    handleListDirectory :: Tracer IO Trace -> Aeson.Object -> IO (CallResult ())
    handleListDirectory tracer params =
        case DirectoryListing.parseListingArgs params of
            Left msg -> pure $ SystemToolError call (SystemTools.SystemInfoError msg)
            Right args -> do
                result <-
                    SystemTools.executeListDirectory
                        (Prod.contramap SystemToolsTrace tracer)
                        box
                        args
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right listResult -> pure $ SystemToolResult call (SystemTools.QueryResult "list-directory" listResult 0 Nothing)

    -- Handle the execute-command capability
    handleExecuteCommand :: ToolExecutionContext -> Aeson.Object -> IO (CallResult ())
    handleExecuteCommand ctx params = do
        case KeyMap.lookup (AesonKey.fromText "command") params of
            Just (Aeson.String command) -> do
                result <- SystemTools.executeToolboxCommand box (Context.ctxDeadline ctx) (parseIntParam "timeout_seconds" params) command
                case result of
                    Left err -> pure $ SystemToolError call err
                    Right output -> do
                        let response =
                                Text.unlines
                                    [ "Command: " <> command
                                    , "Exit code: " <> Text.pack (show (SystemTools.commandOutputExitCode output))
                                    , ""
                                    , "--- stdout ---"
                                    , SystemTools.commandOutputStdout output
                                    , ""
                                    , "--- stderr ---"
                                    , SystemTools.commandOutputStderr output
                                    ]
                        pure $ BlobToolSuccess call (Text.encodeUtf8 response) Nothing
            _ -> pure $ SystemToolError call (SystemTools.MissingParameterError "command")

    -- Extract read-session parameters from the tool call arguments
    extractReadSessionParams :: Aeson.Object -> SystemTools.ReadSessionParams
    extractReadSessionParams v =
        SystemTools.ReadSessionParams
            { SystemTools.rspTakeN = parseIntParam "take_n" v
            , SystemTools.rspDropN = parseIntParam "drop_n" v
            , SystemTools.rspOffset = parseIntParam "offset" v
            , SystemTools.rspLimit = parseIntParam "limit" v
            , SystemTools.rspIncludeThinking = parseBoolParam "include_thinking" v
            , SystemTools.rspIncludeToolResponses = parseBoolParam "include_tool_responses" v
            }

    -- Parse an optional integer parameter from the JSON object
    parseIntParam :: Text -> Aeson.Object -> Maybe Int
    parseIntParam key obj =
        case KeyMap.lookup (AesonKey.fromText key) obj of
            Just (Aeson.Number n) -> Just (round n)
            _ -> Nothing

    -- Parse an optional boolean parameter from the JSON object
    parseBoolParam :: Text -> Aeson.Object -> Bool
    parseBoolParam key obj =
        case KeyMap.lookup (AesonKey.fromText key) obj of
            Just (Aeson.Bool b) -> b
            _ -> False


{- | A tool whose processes run on the host even in a session with a
sandbox (@"runs": "host"@, @todos/session-sandbox.md@ §9): its calls do not
see the session's sandbox.
-}
runOnHost :: ToolRegistration -> ToolRegistration
runOnHost reg =
    reg
        { innerTool = onHost reg.innerTool
        , findTool = fmap onHost . reg.findTool
        }
  where
    onHost :: Tool a -> Tool a
    onHost t = t{ToolBase.toolRun = \tr ctx v -> ToolBase.toolRun t tr ctx{Context.ctxSessionSandbox = Nothing} v}

-- | Builder for a DeveloperToolbox-based tool.
developerTool :: DeveloperTools.Toolbox -> Tool ()
developerTool box =
    developerToolWith sessionToolbox box
  where
    sessionToolbox ctx = do
        fs <- contextToolFs ctx
        pure box{DeveloperTools.toolboxFs = fs}

{- | The filesystem a tool call works on (@todos/session-sandbox.md@ §9):
its session's sandbox when it has one, the host otherwise.
-}
contextToolFs :: ToolExecutionContext -> IO ToolFs.ToolFs
contextToolFs ctx = ToolFs.toolFsFor ctx.ctxSessionSandbox

developerToolWith :: (ToolExecutionContext -> IO DeveloperTools.Toolbox) -> DeveloperTools.Toolbox -> Tool ()
developerToolWith sessionToolbox box =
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
    declared = map propertyKey (buildDeveloperToolParams box)

    run :: Tracer IO Trace -> ToolExecutionContext -> Aeson.Value -> IO (CallResult ())
    run tracer ctx args =
        case DeveloperTools.checkDeveloperArguments box declared args of
            Left err -> pure $ DeveloperToolError call err
            Right (cap, v) -> do
                -- @todos/session-sandbox.md@ §9: in a session with a sandbox,
                -- the files are the instance's.
                box' <- sessionToolbox ctx
                executeDeveloperCapability tracer box' cap v

-- | Execute an enabled capability, with arguments that were checked.
executeDeveloperCapability :: Tracer IO Trace -> DeveloperTools.Toolbox -> Text -> Aeson.Object -> IO (CallResult ())
executeDeveloperCapability tracer box cap params = case cap of
    "show-spec" -> do
        case KeyMap.lookup (AesonKey.fromText "spec_name") params of
            Just (Aeson.String specName) -> do
                result <- DeveloperTools.executeShowSpec box specName
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right content -> pure $ DeveloperToolSpecResult () content
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "spec_name")))
    "read-file-range" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String filePath) -> do
                let ranges = case KeyMap.lookup (AesonKey.fromText "ranges") params of
                        Just (Aeson.String r) -> r
                        _ -> ""
                let mSessionId = case KeyMap.lookup (AesonKey.fromText "session_id") params of
                        Just (Aeson.String sid) -> Just sid
                        _ -> Nothing
                let metadataOnly = case KeyMap.lookup (AesonKey.fromText "metadata_only") params of
                        Just (Aeson.Bool b) -> b
                        _ -> False
                result <- DeveloperTools.executeReadFileRangeWith (Prod.contramap DeveloperToolsTrace tracer) box (Text.unpack filePath) ranges mSessionId metadataOnly
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right readResult -> pure $ DeveloperToolReadFileRangeResult () readResult
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "path")))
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
            (Nothing, Nothing) -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "path")))
            _ -> do
                let filePath = Maybe.fromMaybe "" mFilePath
                let ranges = case KeyMap.lookup (AesonKey.fromText "ranges") params of
                        Just (Aeson.String r) -> r
                        _ -> ""
                let contentBlocks = case KeyMap.lookup (AesonKey.fromText "contentBlocks") params of
                        Just (Aeson.Array arr) -> Maybe.mapMaybe parseTextValue (toList arr)
                        -- only when continuing a session
                        _ -> []
                -- Parse optional expected_snapshot_ref for optimistic locking
                let mExpectedSnapshotRef = case KeyMap.lookup (AesonKey.fromText "expected_snapshot_ref") params of
                        Just (Aeson.String ref) -> Just (DeveloperTools.SnapshotRef ref)
                        _ -> Nothing
                let mCommit = case KeyMap.lookup (AesonKey.fromText "commit") params of
                        Just (Aeson.Bool c) -> Just c
                        _ -> Nothing
                result <- DeveloperTools.executeWriteFileRangeWith (Prod.contramap DeveloperToolsTrace tracer) box (Text.unpack filePath) ranges contentBlocks mExpectedSnapshotRef mSessionId mCommit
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
                        result <- DeveloperTools.executePatchFile (Prod.contramap DeveloperToolsTrace tracer) box (Text.unpack filePath) patchContent mExpectedSnapshotRef
                        case result of
                            Left err -> pure $ DeveloperToolError () err
                            Right patchResult -> pure $ DeveloperToolPatchResult () patchResult
                    _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "patch")))
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "path")))
    "restore-file" -> do
        case KeyMap.lookup (AesonKey.fromText "path") params of
            Just (Aeson.String filePath) -> do
                case KeyMap.lookup (AesonKey.fromText "snapshot_ref") params of
                    Just (Aeson.String refText) -> do
                        let ref = DeveloperTools.SnapshotRef refText
                        result <- DeveloperTools.executeRestoreFile (Prod.contramap DeveloperToolsTrace tracer) box (Text.unpack filePath) ref
                        case result of
                            Left err -> pure $ DeveloperToolError () err
                            Right restoreResult ->
                                pure $
                                    DeveloperToolResult
                                        ()
                                        ( DeveloperTools.ValidationResult
                                            { DeveloperTools.validationPath = DeveloperTools.restoreFilePath restoreResult
                                            , DeveloperTools.validationValid = DeveloperTools.restoreSuccess restoreResult
                                            , DeveloperTools.validationSlug = Just $ DeveloperTools.unSnapshotRef $ DeveloperTools.restoreSnapshotRef restoreResult
                                            , DeveloperTools.validationError = DeveloperTools.restoreError restoreResult
                                            }
                                        )
                    _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "snapshot_ref")))
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "path")))
    "help" -> do
        -- Generate and return the help message based on activated capabilities
        let helpText = generateDeveloperToolboxHelp box
        pure $ DeveloperToolSpecResult () helpText
    "list-directory" ->
        case DirectoryListing.parseListingArgs params of
            Left msg -> pure $ DeveloperToolError () (DeveloperTools.ValidationError msg)
            Right args -> do
                result <- DeveloperTools.executeListDirectory box args
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right listingResult -> pure $ DeveloperToolDirectoryListingResult () listingResult
    "traverse-directory" -> do
        case (KeyMap.lookup (AesonKey.fromText "path") params, DirectoryListing.parseListingArgs params) of
            (Just (Aeson.String dirPath), Right args) | not (Text.null dirPath) -> do
                result <- DeveloperTools.executeTraverseDirectory box args
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right listingResult -> pure $ DeveloperToolDirectoryListingResult () listingResult
            _ -> pure $ DeveloperToolError () (DeveloperTools.ValidationError (invalidArguments (missingArgument "path")))
    "search-files" ->
        case DeveloperTools.parseSearchParams params of
            Left msg -> pure $ DeveloperToolError () (DeveloperTools.ValidationError msg)
            Right (searchPath, pat, opts) -> do
                result <- DeveloperTools.executeSearchFiles (Prod.contramap DeveloperToolsTrace tracer) box searchPath pat opts
                case result of
                    Left err -> pure $ DeveloperToolError () err
                    Right searchResult -> pure $ DeveloperToolSearchResult () searchResult
    "build-command" -> do
        result <- DeveloperTools.executeBuildCommand box
        case result of
            Left err -> pure $ DeveloperToolError () err
            Right out -> pure $ DeveloperToolSpecResult () out
    _ ->
        pure $
            DeveloperToolError
                ()
                ( DeveloperTools.ValidationError $
                    "This capability cannot be called: "
                        <> quoted cap
                        <> ". Enabled capabilities: "
                        <> Text.intercalate ", " (map devCapabilityToText box.toolboxCapabilities)
                )
  where
    -- Parse a JSON value as Text, returning Nothing for non-string values
    parseTextValue :: Aeson.Value -> Maybe Text
    parseTextValue (Aeson.String t) = Just t
    parseTextValue _ = Nothing


-- | Generate a comprehensive help message for the Developer Toolbox based on activated capabilities.
generateDeveloperToolboxHelp :: DeveloperTools.Toolbox -> Text
generateDeveloperToolboxHelp box =
    let
        capabilities = DeveloperTools.toolboxCapabilities box
        capabilityHelp = Text.intercalate "\n\n" $ map formatCapabilityHelp capabilities
        header =
            Text.unlines
                [ "================================================================================"
                , "                     DEVELOPER TOOLBOX - HELP DOCUMENTATION"
                , "================================================================================"
                , ""
                , "This developer toolbox provides utilities for writing, validating, and"
                , "writing and validating agents and tools. Each capability is described below with"
                , "its parameters and usage examples."
                , ""
                , "IMPORTANT TIPS:"
                , "- All file operations respect the configured file sandbox"
                , "- Use 'help' capability anytime to see this documentation"
                , "- Line numbers in ranges are 1-based (first line is line 1)"
                , ""
                , "Activated capabilities: " <> Text.intercalate ", " (map devCapabilityToText capabilities)
                , ""
                , "================================================================================"
                , ""
                ]
        footer =
            Text.unlines
                [ ""
                , "================================================================================"
                , "                              END OF HELP"
                , "================================================================================"
                ]
     in
        header <> capabilityHelp <> footer

-- | Format help text for a single capability.
formatCapabilityHelp :: DeveloperToolCapability -> Text
formatCapabilityHelp DevToolHelp =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: help"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Returns this detailed help documentation for all activated"
        , "             developer toolbox capabilities."
        , ""
        , "Parameters: None required"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"help\""
        , "  }"
        , ""
        , "Returns: This comprehensive help text with all capability documentation."
        ]
formatCapabilityHelp DevToolShowSpec =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: show-spec"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Displays specification documentation for bash-tools protocol."
        , "             Useful for understanding how to write proper tool scripts."
        , ""
        , "Parameters:"
        , "  - spec_name (string, required): Name of spec to show - 'bash-tools'"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"show-spec\","
        , "    \"spec_name\": \"bash-tools\""
        , "  }"
        , ""
        , "Returns: Full specification documentation as text."
        ]
formatCapabilityHelp DevToolValidateAgent =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: validate-agent"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Validates an agent JSON configuration file. Checks that the"
        , "Description: Validates an agent JSON configuration file. Checks that the"
        , "             file is valid JSON and conforms to the agent schema. The file must use the standard agent configuration format (with an 'OpenAIAgentDescription' tag wrapper)."
        , ""
        , "Parameters:"
        , "  - file_path (string, required): Path to the agent JSON file"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"validate-agent\","
        , "    \"file_path\": \"./agents/my-agent.json\""
        , "  }"
        , ""
        , "Returns: Validation result indicating if the agent config is valid."
        ]
formatCapabilityHelp DevToolCreateAgent =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: create-agent"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Creates a new agent configuration from scratch or from a"
        , "             reference agent. Interactive capability for agent creation."
        , ""
        , "Parameters:"
        , "  - file_path (string, optional): Output file path for the new agent"
        , "  - force     (boolean, optional): Overwrite existing file (default: false)"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"create-agent\","
        , "    \"file_path\": \"./agents/new-agent.json\""
        , "  }"
        , ""
        , "Returns: Success message with created agent details."
        ]
formatCapabilityHelp DevToolCreateTool =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: create-tool"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Creates a new tool script from scratch or from a reference."
        , "             Interactive capability for tool creation."
        , ""
        , "Parameters:"
        , "  - file_path (string, optional): Output file path for the new tool"
        , "  - force     (boolean, optional): Overwrite existing file (default: false)"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"create-tool\","
        , "    \"file_path\": \"./tools/new-tool.sh\""
        , "  }"
        , ""
        , "Returns: Success message with created tool details."
        ]
formatCapabilityHelp DevToolReadFileRange =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: read-file-range"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Reads specific line ranges from a file. Returns content with"
        , "             line numbers prepended. Useful for examining code without"
        , "             loading entire large files. Can also return only metadata"
        , "             or inspect a write-file-range session's staged buffer."
        , ""
        , "Parameters:"
        , "  - path          (string, required): Path to the file to read"
        , "  - ranges        (string, optional): Line ranges to read. Formats:"
        , "                    - 'N'       - Single line (e.g., '5')"
        , "                    - 'N-M'     - Line range (e.g., '1-10')"
        , "                    - 'N,M,P'   - Multiple lines (e.g., '2,5,8')"
        , "                    - Omit      - Read entire file (capped, see below; on a"
        , "                                  large file, ask metadata_only first and"
        , "                                  read a range)"
        , "  - session_id    (string, optional): Read from an in-progress write-file-range"
        , "                    session's staged buffer instead of disk. The path is still"
        , "                    required for sandbox validation."
        , "  - metadata_only (boolean, optional): If true, return only metadata (path,"
        , "                    totalLineCount, totalFileSize, snapshotRef, rangesParsed)"
        , "                    without the file content."
        , ""
        , "Usage Examples:"
        , "  Read lines 1-10:"
        , "    {"
        , "      \"capability\": \"read-file-range\","
        , "      \"path\": \"./src/File.hs\","
        , "      \"ranges\": \"1-10\""
        , "    }"
        , ""
        , "  Read specific lines:"
        , "    {"
        , "      \"capability\": \"read-file-range\","
        , "      \"path\": \"./src/File.hs\","
        , "      \"ranges\": \"5,10,15\""
        , "    }"
        , ""
        , "  Read entire file:"
        , "    {"
        , "      \"capability\": \"read-file-range\","
        , "      \"path\": \"./src/File.hs\""
        , "    }"
        , ""
        , "  Cheap status/snapshot check:"
        , "    {"
        , "      \"capability\": \"read-file-range\","
        , "      \"path\": \"./src/File.hs\","
        , "      \"metadata_only\": true"
        , "    }"
        , ""
        , "  Inspect a staged session without committing:"
        , "    {"
        , "      \"capability\": \"read-file-range\","
        , "      \"path\": \"./src/File.hs\","
        , "      \"session_id\": \"sess-abc\""
        , "    }"
        , ""
        , "Returns: File content with line numbers in format 'N\\t<content>', or"
        , "         metadata only when metadata_only is true."
        , ""
        , "Whole-file cap: when ranges is omitted, empty or 'whole', the read returns"
        , "at most the toolbox's WholeReadMaxLines (default 400) lines and"
        , "WholeReadMaxBytes (default 32768) bytes. Past the cap the result has"
        , "truncated: true and a hint such as \"file has 2134 lines; showing lines"
        , "1-400 ... Pass ranges='401-800' to read more\". Explicit ranges are never"
        , "capped: page through a large file with them, or check totalLineCount"
        , "first with metadata_only."
        ]
formatCapabilityHelp DevToolWriteFileRange =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: write-file-range"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Replaces specific lines in a file with new content. Supports"
        , "             multiple edits in a single call with automatic position tracking."
        , "             CRITICAL: Use ranges='head' to CREATE new files!"
        , ""
        , "Parameters:"
        , "  - path          (string, required): Path to the file to modify"
        , "  - ranges        (string, required): Line ranges. Formats:"
        , "                   - 'N'       - REPLACE line N (e.g., '5' replaces line 5)"
        , "                   - 'N-M'     - REPLACE lines N through M (e.g., '1-10')"
        , "                   - 'N,M,P'   - Multiple individual lines to REPLACE"
        , "                   - 'head'    - PREPEND before line 1 (use to CREATE files!)"
        , "                   - 'tail'    - APPEND after last line"
        , "                   - 'N+'      - INSERT AFTER line N"
        , "                   - 'whole'   - Replace entire file"
        , "                   WARNING: 'N' and 'N+' are different. Use '54+' to insert"
        , "                   after line 54; using '54' will replace line 54."
        , "  - contentBlocks (array of strings, required): one string per range, even"
        , "                   for a single range (a bare string is refused). A string"
        , "                   may hold several lines separated by \\n. Use an empty"
        , "                   string '' to delete the range's lines."
        , "  - expected_snapshot_ref (string, optional): MD5 hash for optimistic locking."
        , "                   Operation fails if current file content doesn't match."
        , ""
        , "CRITICAL USAGE NOTES:"
        , ""
        , "  1. CREATING NEW FILES: Always use ranges='head' for new files!"
        , "     Trying to write to specific line numbers on a non-existent file will fail."
        , ""
        , "  2. Line numbers are 1-based (first line is line 1)."
        , ""
        , "  3. After each edit, subsequent ranges automatically adjust for line count changes."
        , ""
        , "  4. Number of contentBlocks MUST match number of ranges."
        , ""
        , "  5. OPTIMISTIC LOCKING: Pass expected_snapshot_ref from a previous operation's"
        , "     beforeSnapshotRef/afterSnapshotRef to prevent editing stale content."
        , "     Snapshot refs are always returned, no separate capability needed."
        , ""
        , "Usage Examples:"
        , ""
        , "  CREATE a new file (IMPORTANT - use 'head'):"
        , "    {"
        , "      \"capability\": \"write-file-range\","
        , "      \"path\": \"./new-file.txt\","
        , "      \"ranges\": \"head\","
        , "      \"contentBlocks\": [\"Line 1\\nLine 2\\nLine 3\"]"
        , "    }"
        , ""
        , "  Replace single line:"
        , "    {"
        , "      \"capability\": \"write-file-range\","
        , "      \"path\": \"./file.txt\","
        , "      \"ranges\": \"5\","
        , "      \"contentBlocks\": [\"new content for line 5\"]"
        , "    }"
        , ""
        , "  Delete lines (empty content):"
        , "    {"
        , "      \"capability\": \"write-file-range\","
        , "      \"path\": \"./file.txt\","
        , "      \"ranges\": \"3,7\","
        , "      \"contentBlocks\": [\"\", \"\"]"
        , "    }"
        , ""
        , "  Safe edit with optimistic locking:"
        , "    {"
        , "      \"capability\": \"write-file-range\","
        , "      \"path\": \"./file.txt\","
        , "      \"ranges\": \"5\","
        , "      \"contentBlocks\": [\"new line\"],"
        , "      \"expected_snapshot_ref\": \"a1b2c3d4e5f6...\""
        , "    }"
        , ""
        , "  MULTI-TURN EDIT SESSIONS: When you need to make several edits to the same"
        , "  file across separate tool calls, use session_id/commit instead of plain"
        , "  expected_snapshot_ref calls. Within a session, 'ranges' ALWAYS refers to"
        , "  line numbers in the ORIGINAL file (the snapshot the session started from),"
        , "  even after earlier edits in the session have shifted lines around. This"
        , "  avoids line-number drift, which is a common source of file corruption when"
        , "  making multiple write-file-range calls without session_id."
        , ""
        , "    Turn 1 (start a session, don't write to disk yet):"
        , "      {"
        , "        \"capability\": \"write-file-range\","
        , "        \"path\": \"./file.txt\","
        , "        \"ranges\": \"45-50\","
        , "        \"contentBlocks\": [\"new code...\"],"
        , "        \"expected_snapshot_ref\": \"a1b2c3d4e5f6...\","
        , "        \"commit\": false"
        , "      }"
        , "      -> returns sessionId, e.g. \"sess-abc\"; sessionStatus is \"staged\""
        , ""
        , "    Turn 2 (continue, still using ORIGINAL line numbers, e.g. 100-110):"
        , "      {"
        , "        \"capability\": \"write-file-range\","
        , "        \"session_id\": \"sess-abc\","
        , "        \"ranges\": \"100-110\","
        , "        \"contentBlocks\": [\"more code...\"],"
        , "        \"commit\": false"
        , "      }"
        , "      -> sessionStatus is still \"staged\" (not on disk yet)"
        , ""
        , "    Turn N (commit: write everything to disk and end the session):"
        , "      {"
        , "        \"capability\": \"write-file-range\","
        , "        \"session_id\": \"sess-abc\","
        , "        \"ranges\": \"190-200\","
        , "        \"contentBlocks\": [\"final code...\"],"
        , "        \"commit\": true"
        , "      }"
        , "      -> writes to disk, sessionStatus is \"committed\", returns a new afterSnapshotRef"
        , ""
        , "  Edits within a session must not overlap each other (in original coordinates)"
        , "  and 'whole' is not supported while a session is open. Sessions expire after"
        , "  1 hour of inactivity, and commit fails if the file changed on disk since the"
        , "  session started. Reusing a session_id after commit returns an"
        , "  'already committed' error."
        , ""
        , "Returns: Result with lines written, final line count, beforeSnapshotRef,"
        , "         and afterSnapshotRef (always returned, for use with restore-file or"
        , "         as expected_snapshot_ref on a later call). Session calls also return"
        , "         sessionId, sessionNetDelta, sessionCommitted, and sessionStatus"
        , "         (\"staged\" means buffered in memory only; \"committed\" means on disk)."
        ]
formatCapabilityHelp DevToolPatchFile =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: patch-file"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Applies a unified diff patch to a file atomically with"
        , "             context validation. Safer than write-file-range when you"
        , "             need to ensure the file hasn't changed."
        , ""
        , "Parameters:"
        , "  - path  (string, required): Path to the file to patch"
        , "  - patch (string, required): Unified diff patch content"
        , "  - expected_snapshot_ref (string, optional): MD5 hash for optimistic locking."
        , "                   Operation fails if current file content doesn't match."
        , ""
        , "Patch Format (Unified Diff):"
        , "  - File headers (--- and +++) are optional and ignored"
        , "  - Each hunk starts with @@ -START,COUNT +START,COUNT @@ (e.g., @@ -10,3 +10,4 @@)"
        , "    START should be the 1-based line number of the hunk's first context"
        , "    or removed line; if the hunk does not match there, the nearest place"
        , "    where its context and removed lines match exactly is used."
        , "    Read the lines with read-file-range first to get the numbers."
        , "  - Context lines start with a single space, then the file's text unchanged"
        , "    (keep the space even when the line itself is indented)"
        , "  - Removed lines start with -"
        , "  - Added lines start with +"
        , "  - Context and removed lines must match the file exactly (indentation,"
        , "    trailing text, blank lines). Copy them from lines you actually read:"
        , "    never guess a line just outside the range you read; read a wider range"
        , "    or use less context instead."
        , "  - Fuzz: if the hunk still does not match, its first context line, then"
        , "    its last, then both are ignored (left in the file as they are)."
        , "    hunkFuzz in the result says how many were ignored per hunk."
        , ""
        , "Usage (file lines 10-12 are 'import Foo', 'import Bar', '' and we add a line"
        , "after 'import Bar'):"
        , "  {"
        , "    \"capability\": \"patch-file\","
        , "    \"path\": \"./src/File.hs\","
        , "    \"patch\": \"@@ -10,3 +10,4 @@\\n import Foo\\n import Bar\\n+import Data.Text (Text)\\n \""
        , "  }"
        , ""
        , "Features:"
        , "  - Atomic: All hunks validated before any changes applied"
        , "  - Context validation: Each hunk's context must match exactly"
        , "  - Overlap detection: Rejects overlapping hunks"
        , "  - Bottom-to-top: Applied in reverse order to avoid line shifts"
        , "  - Rich errors: Context-mismatch errors include expected/actual lines"
        , ""
        , "Returns: Result with hunks applied/rejected counts, beforeSnapshotRef,"
        , "         and afterSnapshotRef (always returned)."
        ]
formatCapabilityHelp DevToolSnapshot =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: snapshot (deprecated, no-op)"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Snapshotting is now always on for write-file-range and patch-file;"
        , "             listing this capability is no longer required and has no effect."
        , "             It's kept only so existing configurations that still list it"
        , "             continue to load. File content is always stored in RAM before"
        , "             and after every edit, allowing rollback via restore-file using"
        , "             the returned snapshot reference (MD5 hash)."
        , ""
        , "Snapshot references are returned in:"
        , "  - write-file-range: beforeSnapshotRef and afterSnapshotRef fields"
        , "  - patch-file: beforeSnapshotRef and afterSnapshotRef fields"
        , ""
        , "Use the snapshot reference with restore-file to roll back changes, or"
        , "pass it as expected_snapshot_ref to subsequent operations for optimistic locking."
        ]
formatCapabilityHelp DevToolRestoreFile =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: restore-file"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Restores a file to a previous version using a snapshot"
        , "             reference (MD5 hash) returned by write-file-range or patch-file."
        , ""
        , "Parameters:"
        , "  - path        (string, required): Path to the file to restore"
        , "  - snapshot_ref (string, required): MD5 hash reference of the snapshot"
        , ""
        , "Usage:"
        , "  {"
        , "    \"capability\": \"restore-file\","
        , "    \"path\": \"./src/File.hs\","
        , "    \"snapshot_ref\": \"d41d8cd98f00b204e9800998ecf8427e\""
        , "  }"
        , ""
        , "Returns: Success confirmation with the snapshot reference used."
        , ""
        , "Note: The snapshot reference is obtained from a previous write-file-range"
        , "      or patch-file operation's beforeSnapshotRef/afterSnapshotRef field."
        ]
formatCapabilityHelp DevToolListDirectory =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: list-directory"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Lists directory contents sorted by path, one compact line per"
        , "             entry ('dir/' or 'file<TAB>size'), capped at max_entries."
        , "             Supports filtering by name."
        , ""
        , "Parameters:"
        , "  - path           (string, optional): Directory to list (default: '.')"
        , "  - recursive      (bool, optional):   Recurse into subdirectories (default: false)"
        , "  - include_hidden (bool, optional):   Include hidden files/dotfiles (default: false)"
        , "  - name_patterns  (array, optional):  Glob patterns matched against file NAMES, not"
        , "                                       paths, e.g. [\"*.md\"]. With recursive=true,"
        , "                                       finds files by name in a whole tree."
        , "  - max_entries    (number, optional): Entries returned at most (default: 200,"
        , "                                       max: 1000)"
        , "  - details        (bool, optional):   Full metadata objects (type, size,"
        , "                                       modification time, permissions) instead"
        , "                                       of compact lines (default: false)"
        , ""
        , "Returns: DirectoryListingResult with path, recursive, entryCount (all matches),"
        , "shown, truncated, listing (or entries with details=true), and a hint on how to"
        , "narrow the call when truncated."
        , ""
        , "Example (every Markdown file under docs):"
        , "  {\"capability\": \"list-directory\", \"path\": \"docs\", \"recursive\": true, \"name_patterns\": [\"*.md\"]}"
        , ""
        ]
formatCapabilityHelp DevToolTraverseDirectory =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: traverse-directory"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Recursively traverses a directory tree and returns its entries"
        , "             within the configured scope, sorted by path, capped at"
        , "             max_entries. To find files by name use list-directory with"
        , "             recursive=true and name_patterns; to find text use search-files."
        , ""
        , "Parameters:"
        , "  - path        (string, required): Root directory path to traverse"
        , "  - max_entries (number, optional): Entries returned at most (default: 200, max: 1000)"
        , "  - details     (bool, optional):   Full metadata objects instead of compact lines"
        , ""
        , "Returns: DirectoryListingResult, as for list-directory (recursive is always true)."
        , ""
        ]
formatCapabilityHelp DevToolBuildCommand =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: build-command"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Runs the build command configured for this toolbox (argv, no shell)"
        , "             and returns its exit code and captured output."
        , ""
        , "Parameters: none"
        , ""
        , "Returns: text with the command, exit code, and combined stdout/stderr."
        , ""
        ]
formatCapabilityHelp DevToolSearchFiles =
    Text.unlines
        [ "--------------------------------------------------------------------------------"
        , "CAPABILITY: search-files"
        , "--------------------------------------------------------------------------------"
        , ""
        , "Description: Finds the lines matching a pattern in a file, or in every file"
        , "             under a directory (hidden entries, binary files and files outside"
        , "             the sandbox are skipped). Use it to locate a symbol, then read or"
        , "             edit a range around it, instead of paging through the file."
        , ""
        , "Parameters:"
        , "  - path          (string, optional): File or directory to search (default: '.')"
        , "  - pattern       (string, required): Text to look for (literal substring)"
        , "  - regex         (bool, optional):   Treat pattern as a POSIX extended regex (default: false)"
        , "  - ignore_case   (bool, optional):   Match regardless of case (default: false)"
        , "  - max_results   (number, optional): Matches returned at most (default: 50, max: 200)"
        , "  - name_patterns (array, optional):  For a directory, glob patterns on file NAMES"
        , "                                      (not paths), e.g. [\"*.hs\"]"
        , ""
        , "Returns: SearchResult with matches (one per line: 'N<TAB>text' for a file,"
        , "         'path:N<TAB>text' for a directory), matchCount, totalMatches,"
        , "         filesSearched, filesWithMatches, filesSkipped, truncated and hint."
        , "         The matches are capped at max_results and 16 KB."
        , ""
        , "Example:"
        , "  {\"capability\": \"search-files\", \"path\": \"src/Main.hs\", \"pattern\": \"hasCapability\"}"
        , ""
        ]

-------------------------------------------------------------------------------
-- Declared Tool Registration
-------------------------------------------------------------------------------

{- | Register the tools of a declared toolbox, in the order declared.
-}
registerDeclaredTools :: DeclaredToolboxDescription -> [ToolRegistration]
registerDeclaredTools box = map (registerDeclaredTool box.declaredToolboxName) box.declaredToolboxTools

{- | Register a tool declared by schema only, under its own name.

The tool has no implementation: the agent's policy defers every call to it
('System.Agents.Session.AgentConfig.withForcedDeferrals'), and a
script's call goes to the client too ('System.Agents.ToolPortal.clientToolsPortal').
So its run function is only reached where nobody can be asked, such as a
one-shot @run@, and then answers an error the model can read, saying why.
-}
registerDeclaredTool :: Text -> DeclaredToolSpec -> ToolRegistration
registerDeclaredTool boxName spec =
    let
        llmName :: OpenAI.ToolName
        llmName = OpenAI.ToolName spec.declaredToolName

        tool :: Tool ()
        tool =
            ToolBase.Tool
                { ToolBase.toolDef = DeclaredTool boxName
                , ToolBase.toolRun = \_ ctx _ ->
                    pure $
                        ToolNotFound () $
                            "The tool "
                                <> spec.declaredToolName
                                <> " is declared by schema only (toolbox "
                                <> boxName
                                <> "): "
                                <> either id (const Context.noClientHere) (Context.ctxClientCalls ctx)
                }

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if spec.declaredToolName == call.callToolName
                then Just (mapToolResult (const call) tool)
                else Nothing
     in
        ToolRegistration
            { innerTool = tool
            , declareTool =
                ToolDescription
                    { toolDescriptionName = llmName
                    , toolDescriptionText = spec.declaredToolDescription
                    , toolDescriptionParamProperties = declaredToolParams spec
                    }
            , findTool = find
            , toolActivation = Nothing
            }

{- | The parameters of a declared tool, from its input schema: one per entry
of @properties@, in order, its schema passed verbatim, required when
@required@ names it.
-}
declaredToolParams :: DeclaredToolSpec -> [ParamProperty]
declaredToolParams spec = case spec.declaredToolInputSchema of
    Aeson.Object o ->
        let requiredNames = case KeyMap.lookup "required" o of
                Just (Aeson.Array xs) -> [r | Aeson.String r <- toList xs]
                _ -> []
            props = case KeyMap.lookup "properties" o of
                Just (Aeson.Object ps) -> KeyMap.toList ps
                _ -> []
         in [ ParamProperty
                { propertyKey = AesonKey.toText k
                , propertyType = SchemaParamType v
                , propertyDescription = propDescription v
                , propertyRequired = AesonKey.toText k `elem` requiredNames
                }
            | (k, v) <- props
            ]
    _ -> []
  where
    propDescription (Aeson.Object p) | Just (Aeson.String d) <- KeyMap.lookup "description" p = d
    propDescription _ = ""

-------------------------------------------------------------------------------
-- Schema adaptation helpers
-------------------------------------------------------------------------------

adaptSchema :: Mcp.InputSchema -> Either String [ParamProperty]
adaptSchema schema =
    case schema.properties of
        Nothing -> Right []
        Just obj -> ifoldl' f (Right []) obj
  where
    f :: Aeson.Key -> Either String [ParamProperty] -> Aeson.Value -> Either String [ParamProperty]
    f _ err@(Left _) _ = err
    f k (Right xs) v =
        case adaptProperty k v of
            Left err -> Left err
            Right x -> Right (x : xs)

adaptProperty :: Aeson.Key -> Aeson.Value -> Either String ParamProperty
adaptProperty k val =
    case propMappingResult of
        Aeson.Success prop ->
            Right $
                ParamProperty
                    (AesonKey.toText k)
                    (OpaqueParamType prop._type)
                    prop._description
                    True -- MCP properties are required by default
        Aeson.Error err -> Left err
  where
    propMappingResult :: Aeson.Result PropertyHelper
    propMappingResult = Aeson.fromJSON val

data PropertyHelper
    = PropertyHelper {_type :: Text, _description :: Text}

instance Aeson.FromJSON PropertyHelper where
    parseJSON = Aeson.withObject "PropertyHelper" $ \o ->
        PropertyHelper <$> o Aeson..: "type" <*> o Aeson..: "description"

