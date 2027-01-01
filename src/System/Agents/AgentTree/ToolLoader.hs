{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

{- | Tool loading for agent trees.

This module provides functions to load and register tools from various
sources (bash toolboxes, MCP servers, OpenAPI toolboxes, PostgREST toolboxes,
builtin toolboxes, skills toolboxes) into OS-native agent nodes.

This is a crucial part of agent initialization that was missing from the
OS migration - the wireToolReferences function only loaded helper agent
tools, but not the actual toolboxes configured in the agent.

Note: This module does not import System.Agents.AgentTree to avoid cyclic
imports.
-}
module System.Agents.AgentTree.ToolLoader (
    Trace (..),
    buildSessionIntrospectionConfig,

    -- * Tool loading
    loadAgentTools,

    -- * MCP servers
    loadMcpServers,
    resolveMcpEnv,
    mergeMcpEnv,

    -- * Loading errors
    LoadingError (..),
) where

import Control.Concurrent.Async (async)
import Control.Concurrent.MVar (newMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (unless)
import qualified Data.Aeson as Aeson
import Data.Either (partitionEithers)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import qualified Data.ByteString.Lazy.Char8 as LChar8
import System.Environment (getEnvironment)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..), contramap, runTracer)
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))
import qualified System.FilePath as FilePath
import qualified System.Process

import System.Agents.Base (
    Agent (..),
    BashToolboxDescription (..),
    BuiltinToolboxDescription (..),
    CapabilityDescription (..),
    DeveloperToolboxDescription (..),
    FileSystemDirectoryDescription (..),
    LuaToolboxDescription (..),
    McpServerDescription (..),
    McpSimpleBinaryConfiguration (..),
    OpenAPIServerDescription (..),
    OpenAPIServerOnDisk (..),
    OpenAPIToolboxDescription (..),
    PostgRESTServerDescription (..),
    PostgRESTServerOnDisk (..),
    PostgRESTToolboxDescription (..),
    SessionIntrospectionScope (..),
    SingleToolDescription (..),
    SqliteToolboxDescription (..),
    SystemToolCapability (..),
    SystemToolboxDescription (..),
    capabilityIsRequired,
    resolveBuiltinToolboxSandboxes,
 )
import qualified System.Agents.AgentTree.ToolPaths as ToolPaths
import System.Agents.SessionStore (SessionCatalog)
import qualified System.Agents.SessionSandbox.Mcp as SessionMcp
import System.Agents.SessionSandbox.Spec (SandboxSpec, ToolRuns (..))
import System.Agents.Tools.Bindings.Types (BindingValue (..))
import System.Agents.ToolRegistration (ToolRegistration (..))
import qualified System.Agents.ToolRegistration as ToolReg
import System.Agents.ToolSchema (getToolName, toolDescriptionName)
import qualified System.Agents.Tools.Bindings as Bindings
import qualified System.Agents.Tools.Bash as BashTools
import qualified System.Agents.Tools.BashToolbox as BashToolbox
import qualified System.Agents.Tools.Capability as Capability
import System.Agents.Tools.ScriptRuntime (ToolRuntimeConfig (..), getToolRuntimeConfig)
import System.Agents.Tools.ScriptProcess (ProcessMode (..), ScriptProcess (..))
import System.Agents.Tools.ScriptTypes (scriptProcessOf)
import System.Agents.Tools.Activation (Activation (..))
import qualified System.Agents.Tools.Params as ParamsResolve
import System.Agents.Tools.Params.Types (ParamValue (..), ParameterDecl (..), Params, ProcessParams)
import qualified System.Agents.Tools.DeveloperToolbox as DeveloperToolbox
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import qualified System.Agents.Tools.OpenAPIToolbox as OpenAPIToolbox
import qualified System.Agents.Tools.PostgRESToolbox as PostgRESToolbox
import qualified System.Agents.Tools.Skills.Source as SkillsSource
import qualified System.Agents.Tools.Skills.Toolbox as SkillsToolbox
import System.Agents.Tools.Skills.Types (
    Skill (..),
    SkillMetadata (..),
    SkillSource (..),
    allSkills,
    lookupSkill,
    skillNameToText,
 )
import qualified System.Agents.Tools.SqliteToolbox as SqliteToolbox
import qualified System.Agents.Tools.SystemToolbox as SystemToolbox

data Trace
    = SkillsSourceTrace !SkillsSource.Trace
    | -- | Tools of the agent of this slug that do not come from where its file says.
      ToolPathTrace !Text.Text !ToolPaths.ToolPathWarning
    | BashToolboxTrace !BashToolbox.Trace
    | McpToolboxTrace !McpToolbox.Trace
    | OpenAPIToolboxTrace !OpenAPIToolbox.Trace
    | PostgRESToolboxTrace !PostgRESToolbox.Trace
    | SqliteToolboxTrace !SqliteToolbox.Trace
    | SystemToolboxTrace !SystemToolbox.Trace
    | DeveloperToolboxTrace !DeveloperToolbox.Trace
    | LuaToolboxTrace LuaToolbox.Trace
    deriving (Show)

-- | Loading error type
data LoadingError
    = OtherError String
    | BashLoadingError String
    | McpLoadingError String
    | OpenAPILoadingError String
    | PostgRESTLoadingError String
    | SqliteLoadingError String
    | SystemLoadingError String
    | DeveloperLoadingError String
    | LuaLoadingError String
    | SkillsLoadingError String
    | ParameterLoadingError String
    | FileSandboxLoadingError String
    deriving (Show)

-------------------------------------------------------------------------------
-- Main Tool Loading Entry Point
-------------------------------------------------------------------------------

{- | Load all tools for an agent from its configuration.

This function loads tools from configured sources:
- Bash toolboxes (bashToolboxes field + legacy toolDirectory)
- MCP servers (mcpServers field)
- OpenAPI toolboxes (openApiToolboxes field)
- PostgREST toolboxes (postgrestToolboxes field)
- Builtin toolboxes (builtinToolboxes field): SQLite, System, Developer, Lua, Declared
- Skills toolboxes (skillSources field): Skills with progressive disclosure

Tools are loaded and appended to the node's tools TVar.

Returns a list of loading errors (empty if all tools loaded successfully).

Note: Skills directories are resolved relative to the execution's current
working directory, everything else relative to the agent file's directory.

The SessionCatalog is passed for configuring session introspection capabilities
in the SystemToolbox (e.g., @list-sessions@, @search-sessions@).
-}
loadAgentTools ::
    Tracer IO Trace ->
    -- | The directory of the agent file, for its relative paths
    FilePath ->
    -- | Path to API keys file (for resolving ApiKey secret sources)
    FilePath ->
    -- | Session store for session introspection capabilities
    SessionCatalog ->
    -- | Operator-supplied parameter values (@--set@/@--pin@/etc.)
    ProcessParams ->
    -- | The agent configuration
    Agent ->
    -- | The agent node's tools TVar
    TVar [ToolRegistration] ->
    -- | Where to add the actions that stop what the toolboxes started (MCP servers)
    TVar [IO ()] ->
    -- | Where to add the MCP servers started, to read what they list later
    TVar [McpToolbox.Toolbox] ->
    {- | Returns the agent's resolved parameters (for the node's params TVar),
    the toolbox-level bindings with @whenUnbound: "expose"@ (§7, for the
    node's expose-bindings TVar) alongside any loading errors.
    -}
    IO (Params, [Bindings.Binding], [LoadingError])
loadAgentTools tracer baseDir apiKeysFile sessionStore processParams agent toolsTVar releaseTVar serversTVar = do
    let decls = fromMaybe [] agent.parameters
    (resolvedParams, missingRequired) <- ParamsResolve.resolveProcessParameters apiKeysFile processParams decls
    let paramError =
            [ ParameterLoadingError $
                "required parameter(s) not bound: " <> Text.unpack (Text.intercalate ", " missingRequired)
            | not (null missingRequired)
            ]
    (bashErr, bashExpose) <- loadBashTools tracer baseDir resolvedParams agent toolsTVar
    mcpErr <- loadMcpServers tracer resolvedParams agent toolsTVar releaseTVar serversTVar
    (openApiErr, openApiExpose) <- loadOpenAPIToolboxes tracer baseDir apiKeysFile resolvedParams agent toolsTVar
    (postgrestErr, postgrestExpose) <- loadPostgRESToolboxes tracer baseDir apiKeysFile resolvedParams agent toolsTVar
    builtinErr <- loadBuiltinToolboxes tracer sessionStore agent toolsTVar
    skillsErr <- loadSkillsTools tracer agent toolsTVar
    let errors = catMaybes [bashErr, mcpErr, openApiErr, postgrestErr, builtinErr, skillsErr]
        exposeBindings = bashExpose ++ openApiExpose ++ postgrestExpose
    pure (resolvedParams, exposeBindings, paramError ++ errors)

-------------------------------------------------------------------------------
-- Bash Tool Loading
-------------------------------------------------------------------------------

{- | Load bash tools from the agent configuration.

Loads tools from:
1. The legacy toolDirectory field (if present)
2. The new bashToolboxes field (if present)

Relative paths start from the agent file's directory
("System.Agents.AgentTree.ToolPaths").

The activation configuration from each BashToolboxDescription is applied to
all scripts loaded from that source. This allows per-toolbox activation
control (e.g., progressive disclosure via on-demand activation).
-}
loadBashTools ::
    Tracer IO Trace ->
    -- | The directory of the agent file
    FilePath ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadBashTools tracer baseDir resolvedParams agent toolsTVar = do
    (sourcesErr, sourcesExpose) <- loadBashSources tracer baseDir resolvedParams agent toolsTVar
    (capErrs, capExpose) <- loadCapabilities tracer baseDir resolvedParams agent toolsTVar
    let err = case (sourcesErr, capErrs) of
            (Just e, _) -> Just e
            (Nothing, []) -> Nothing
            (Nothing, errs) -> Just (BashLoadingError (List.intercalate "\n" errs))
    pure (err, sourcesExpose <> capExpose)

{- | The bash tools of the directories and single tools of the agent, found
as "System.Agents.AgentTree.ToolPaths" says.
-}
loadBashSources ::
    Tracer IO Trace ->
    FilePath ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadBashSources tracer baseDir resolvedParams agent toolsTVar = do
    paths <- ToolPaths.resolveToolPaths baseDir agent
    mapM_ warn paths.tpWarnings
    own <- loadSources (map (.tspDescription) paths.tpSources)
    case (paths.tpMissing, own) of
        (missing@(_ : _), _) -> failed (List.intercalate "; " (map Text.unpack missing))
        ([], Left why) -> failed ("some tools do not load: " <> why)
        ([], Right loaded) -> do
            let ownTools = concat (zipWith (makeRegistrations . (.tspDescription)) paths.tpSources loaded)
                named = Set.fromList (concatMap (map registeredName . snd) ownTools)
            added <- addedTools named [(s, d) | s <- paths.tpSources, Just d <- [s.tspAlso]]
            let hasService =
                    or
                        [ maybe False (\p -> p.processMode == ModeService) (scriptProcessOf script.scriptInfo)
                        | (script, _) <- ownTools <> added
                        ]
                -- A service tool also brings its typed send companion, and
                -- any service the shared processes tool, once
                -- (todos/bash-tools-v2.md §2.4).
                registrations = concatMap snd (ownTools <> added) <> [ToolReg.registerProcessesTool | hasService]
                exposeBindings = concatMap (\(_, toolBindings, _) -> filter ((== Bindings.Expose) . Bindings.bindWhenUnbound) toolBindings) loaded
            atomically $ modifyTVar' toolsTVar (<> registrations)
            pure (Nothing, exposeBindings)
  where
    warn = runTracer tracer . ToolPathTrace agent.slug
    failed why = pure (Just (BashLoadingError ("agent " <> Text.unpack agent.slug <> ": " <> why)), [])
    runOptions = maybe BashTools.defaultRunOptions BashTools.RunOptions agent.streamResultEvents
    secretParamNames = Set.fromList [p.paramName | p <- fromMaybe [] agent.parameters, p.paramSecret]
    registeredName :: ToolRegistration -> Text.Text
    registeredName reg = getToolName (toolDescriptionName reg.declareTool)

    -- The tools of each source, with its activation and its bindings; or why
    -- some do not load.
    loadSources [] = pure (Right [])
    loadSources descriptions = do
        result <- try (BashToolbox.initializeMultiSourceToolbox (contramap BashToolboxTrace tracer) descriptions)
        case result of
            Left e -> pure (Left (show (e :: IOException)))
            Right (Left (BashToolbox.LoadingError msg [])) -> pure (Left msg)
            Right (Left (BashToolbox.LoadingError _ errs)) -> pure (Left (List.intercalate "; " (map BashTools.invalidScriptMessage errs)))
            Right (Right multiSourceTools) -> do
                loaded <- BashToolbox.readMultiSourceTools multiSourceTools
                pure $ case concatMap (checkSecretBindingModes secretParamNames) loaded of
                    (err : _) -> Left err
                    [] -> Right loaded

    -- For each script: the script's tool, with the source's
    -- activation and any partial-application bindings
    -- (todos/tool-partial-application.md), then its companions.
    -- @"runs": "host"@ keeps a source's tools out of the session sandbox
    -- (todos/session-sandbox.md §9).
    makeRegistrations d (mbActivation, toolBindings, scripts) =
        let specialized = Bindings.specializeProcessParams resolvedParams toolBindings
            runs = case d of
                FileSystemDirectory fd -> fd.fsDirRuns
                SingleTool sd -> sd.singleToolRuns
                Capability _ -> Nothing
            placed = if runs == Just RunsHost then map ToolReg.runOnHost else id
         in [ (script,) $ placed $ case ToolReg.registerBashToolsInLLMWith runOptions mbActivation script of
                (start : companions) -> Bindings.applyBindings specialized start : companions
                [] -> []
            | script <- scripts
            ]

    -- The tools that the agent had from the working directory, but for the
    -- names it has already.
    addedTools _ [] = pure []
    addedTools named ((source, d) : rest) =
        loadSources [d] >>= \case
            Left why -> do
                warn (ToolPaths.NotAddedFromWorkingDirectory source.tspField source.tspWritten (ToolPaths.sourcePath d) (Text.pack why))
                addedTools named rest
            Right loaded -> do
                let tools = concatMap (makeRegistrations d) loaded
                    (hidden, new) = List.partition (any ((`Set.member` named) . registeredName) . snd) tools
                    names = map registeredName . concatMap (take 1 . snd)
                unless (null tools) $ ToolPaths.addedWarning baseDir source d (names new) (names hidden) >>= warn
                (new <>) <$> addedTools (named <> Set.fromList (concatMap (map registeredName . snd) new)) rest

{- | The capabilities of the agent (@todos/bash-tools-v2.md@ §1.5): for each
one, its backends are loaded and probed in order, and the active one is
registered under the capability's name. A configuration error, or a
required capability without an active backend, is an error; an optional
one without an active backend is left out (traced).
-}
loadCapabilities ::
    Tracer IO Trace ->
    FilePath ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    IO ([String], [Bindings.Binding])
loadCapabilities tracer baseDir resolvedParams agent toolsTVar = do
    let caps = [c | Capability c <- fromMaybe [] agent.bashToolboxes]
        runOptions = maybe BashTools.defaultRunOptions BashTools.RunOptions agent.streamResultEvents
        secretParamNames = Set.fromList [p.paramName | p <- fromMaybe [] agent.parameters, p.paramSecret]
    if null caps
        then pure ([], [])
        else do
            cfg <- getToolRuntimeConfig
            results <- mapM (loadCapability cfg runOptions secretParamNames) caps
            let (errs, loaded) = partitionEithers results
                registrations = concat [regs | Just (regs, _) <- loaded]
                exposed = concat [ex | Just (_, ex) <- loaded]
            atomically $ modifyTVar' toolsTVar (\existing -> existing ++ registrations)
            pure (errs, exposed)
  where
    loadCapability cfg runOptions secretParamNames written = do
        (cap, missing, warnings) <- ToolPaths.resolveBackends baseDir written
        mapM_ (runTracer tracer . ToolPathTrace agent.slug) warnings
        let capability = cap.capName
            paths = cap.capBackends
            bashTracer = contramap BashToolboxTrace tracer
        backends <- Capability.loadBackendsWith cfg (contramap BashToolbox.BashToolsLoadingTrace bashTracer) paths
        case Capability.validateBackends capability backends of
            Left problem -> pure (Left problem)
            Right () -> do
                let ordered = Capability.orderBackends cfg.backendOverrides capability backends
                (active, probes) <- Capability.selectActiveBackend cfg capability ordered
                runTracer bashTracer (BashToolbox.CapabilitySelected capability (fmap ((.backendName) . fst) active) probes)
                case active of
                    Nothing
                        | capabilityIsRequired cap -> pure (Left (List.intercalate "; " (Capability.noActiveBackendMessage capability probes : map Text.unpack missing)))
                        | otherwise -> pure (Right Nothing)
                    Just (backend, desc) -> do
                        let script = Capability.capabilityTool capability desc
                            toolBindings = fromMaybe [] cap.capBindings
                        case checkSecretBindingModes secretParamNames (cap.capActivation, toolBindings, [script]) of
                            (problem : _) -> pure (Left problem)
                            [] -> do
                                let specialized = Bindings.specializeProcessParams resolvedParams toolBindings
                                    reg = ToolReg.registerCapabilityToolInLLMWith runOptions cap.capActivation capability backend.backendName script
                                    exposed = filter ((== Bindings.Expose) . Bindings.bindWhenUnbound) toolBindings
                                pure (Right (Just ([Bindings.applyBindings specialized reg], exposed)))

{- | Load-time guard against a secret parameter binding to a bash argument
whose calling mode is not @env@: a positional/@--foo@/@--foo=@ argument
shows up in @ps@ and in traces, so a secret bound there would leak
regardless of how carefully the model is kept from seeing it.
-}
checkSecretBindingModes :: Set.Set Text.Text -> (Maybe Activation, [Bindings.Binding], [BashTools.ScriptDescription]) -> [String]
checkSecretBindingModes secretParamNames (_, toolBindings, scripts) =
    [ "secret parameter '"
      <> Text.unpack p
      <> "' is bound to argument '"
      <> Text.unpack b.bindArg
      <> "' of bash tool '"
      <> Text.unpack toolName
      <> "', whose calling mode is not 'env' (it would leak via `ps` and traces)"
    | script <- scripts
    , let toolName = getToolName (ToolReg.bash2LLMName script)
    , let relevant = Bindings.bindingsForTool toolName toolBindings
    , let argModeByName = Map.fromList [(a.argName, a.argCallingMode) | a <- script.scriptInfo.scriptArgs]
    , b <- relevant
    , Bindings.Param p <- [b.bindValue]
    , p `Set.member` secretParamNames
    , Just mode <- [Map.lookup b.bindArg argModeByName]
    , mode /= BashTools.Env
    ]

-------------------------------------------------------------------------------
-- MCP Server Loading
-------------------------------------------------------------------------------

-- | Timeout for MCP server initialization (30 seconds in microseconds)
mcpInitTimeoutMicros :: Int
mcpInitTimeoutMicros = 30 * 1000 * 1000

{- | Load MCP servers from the agent configuration.

Each MCP server is started and its tools are registered.
If a server fails to start or times out, an error is returned
but processing continues for other servers.

The activation from McpSimpleBinaryConfiguration is propagated to the Toolbox
and applied to all tools from that server via registerMcpToolInLLM.
-}
loadMcpServers ::
    Tracer IO Trace ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    TVar [IO ()] ->
    TVar [McpToolbox.Toolbox] ->
    IO (Maybe LoadingError)
loadMcpServers tracer resolvedParams agent toolsTVar releaseTVar serversTVar = do
    let servers = fromMaybe [] (mcpServers agent)

    if null servers
        then pure Nothing
        else do
            errors <- mapM (loadMcpServer (contramap McpToolboxTrace tracer) resolvedParams agent toolsTVar releaseTVar serversTVar) servers
            pure $ collectFirstError errors

{- | Load a single MCP server and register its tools.
Catches exceptions during initialization and returns a graceful error.
-}
loadMcpServer ::
    Tracer IO McpToolbox.Trace ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    TVar [IO ()] ->
    TVar [McpToolbox.Toolbox] ->
    McpServerDescription ->
    IO (Maybe LoadingError)
loadMcpServer tracer resolvedParams agent toolsTVar releaseTVar serversTVar (McpSimpleBinary config) =
    case resolveMcpEnv resolvedParams (fromMaybe Map.empty config.env) of
        Left msg -> pure $ Just $ McpLoadingError (Text.unpack config.name ++ ": " ++ Text.unpack msg)
        -- @todos/session-sandbox.md@ §9.2: where the server runs
        Right extraEnv -> case (agent.sessionSandbox, config.mcpRuns) of
            (Nothing, Just RunsSandbox) ->
                pure $ Just $ McpLoadingError (Text.unpack config.name ++ ": runs: \"sandbox\" needs a sessionSandbox on the agent")
            (Just spec, runs)
                | runs /= Just RunsHost -> startSessionMcpServer tracer toolsTVar serversTVar spec config extraEnv
            _ -> startMcpServer tracer toolsTVar releaseTVar serversTVar config extraEnv

{- | A server that runs per session inside its sandbox (§9.2): its tools are
listed from a probe instance of the agent's image now, and each call goes
to the session's own server, started at its first call.
-}
startSessionMcpServer ::
    Tracer IO McpToolbox.Trace ->
    TVar [ToolRegistration] ->
    TVar [McpToolbox.Toolbox] ->
    SandboxSpec ->
    McpSimpleBinaryConfiguration ->
    [(String, String)] ->
    IO (Maybe LoadingError)
startSessionMcpServer tracer toolsTVar serversTVar spec config extraEnv = do
    let entry = SessionMcp.McpServerEntry config.name config.executable (map Text.unpack config.args) extraEnv
    listed <- SessionMcp.probeMcpTools tracer spec entry
    case listed of
        Left why -> pure $ Just $ McpLoadingError (Text.unpack why)
        Right tools -> do
            toolsVar <- newTVarIO tools
            done <- newMVar ()
            idle <- async (pure ())
            let box =
                    McpToolbox.Toolbox
                        { McpToolbox.name = config.name
                        , McpToolbox.job = idle
                        , McpToolbox.toolsList = toolsVar
                        , McpToolbox.callTool = \_ _ _ -> pure Nothing
                        , McpToolbox.initialDiscoveryDone = done
                        , McpToolbox.mcpActivation = config.mcpActivation
                        , McpToolbox.stopToolbox = pure ()
                        , McpToolbox.sessionResolver = Just (\hook sid -> SessionMcp.sessionMcpToolbox tracer hook sid entry)
                        }
                (errs, regs) = partitionEithers (map (ToolReg.registerMcpToolInLLM box) tools)
            atomically $ do
                modifyTVar' toolsTVar (\existing -> existing ++ regs)
                modifyTVar' serversTVar (++ [box])
            pure $ case errs of
                (e : _) -> Just $ McpLoadingError e
                [] -> Nothing

{- | Resolve the @env@ of an MCP server to process environment entries.

The server starts once per agent tree, so only literals and parameters
resolved at load time (process scope) are accepted; anything else is an
error saying why. The error never carries a value.
-}
resolveMcpEnv :: Params -> Map.Map Text.Text BindingValue -> Either Text.Text [(String, String)]
resolveMcpEnv params = mapM resolveOne . Map.toList
  where
    resolveOne (var, Literal v) = Right (Text.unpack var, valueText v)
    resolveOne (var, Param p) = case Map.lookup p params of
        Just pv -> Right (Text.unpack var, valueText pv.pvValue)
        Nothing ->
            Left $
                "env variable '" <> var <> "' is bound to parameter '" <> p
                    <> "', which has no value at load time (an MCP server starts once per agent tree, so only process-scope parameters can be used; set it with --set or give it a default)"
    valueText (Aeson.String t) = Text.unpack t
    valueText v = LChar8.unpack (Aeson.encode v)

-- | The configured variables added on top of the inherited environment (they win on a clash).
mergeMcpEnv :: [(String, String)] -> [(String, String)] -> [(String, String)]
mergeMcpEnv extra inherited = Map.toList (Map.fromList extra `Map.union` Map.fromList inherited)

startMcpServer ::
    Tracer IO McpToolbox.Trace ->
    TVar [ToolRegistration] ->
    TVar [IO ()] ->
    TVar [McpToolbox.Toolbox] ->
    McpSimpleBinaryConfiguration ->
    [(String, String)] ->
    IO (Maybe LoadingError)
startMcpServer tracer toolsTVar releaseTVar serversTVar config extraEnv = do
    let baseProc = System.Process.proc config.executable (map Text.unpack config.args)
    -- The inherited environment, with the configured variables added on top.
    -- Only set when there is something to add, so the default is unchanged.
    proc <-
        if null extraEnv
            then pure baseProc
            else do
                inherited <- getEnvironment
                pure baseProc{System.Process.env = Just (mergeMcpEnv extraEnv inherited)}

    -- Try to initialize the MCP toolbox with activation from config
    initResult <- try $ McpToolbox.initializeMcpToolbox tracer config.name proc config.mcpActivation

    case initResult of
        Left (e :: SomeException) -> do
            -- Initialization failed (e.g., executable not found)
            let errMsg = Text.unpack config.name ++ ": Failed to initialize MCP server: " ++ show e
            pure $ Just $ McpLoadingError errMsg
        Right toolbox -> do
            -- The server runs until the node is released (or right away, when
            -- it never becomes usable).
            atomically $ modifyTVar' releaseTVar (McpToolbox.stopMcpToolbox toolbox :)
            -- Wait for initial tool discovery with timeout
            discoveryResult <- McpToolbox.waitForInitialDiscoveryTimeout mcpInitTimeoutMicros toolbox

            if not discoveryResult
                then do
                    -- Timeout waiting for tool discovery
                    let errMsg = Text.unpack config.name ++ ": Timeout waiting for MCP server tool discovery (" ++ show (mcpInitTimeoutMicros `div` 1000000) ++ "s)"
                    pure $ Just $ McpLoadingError errMsg
                else do
                    -- Get discovered tools
                    tools <- readTVarIO $ McpToolbox.toolsList toolbox

                    -- Register each tool with activation from toolbox
                    let registrations = map (ToolReg.registerMcpToolInLLM toolbox) tools
                    let (errs, regs) = partitionEithers registrations

                    -- Add successful registrations to the tools TVar, and the
                    -- server to the node's list, so what it lists later can be read
                    atomically $ do
                        modifyTVar' toolsTVar (\existing -> existing ++ regs)
                        modifyTVar' serversTVar (++ [toolbox])

                    -- Return first error if any registration failed
                    pure $ case errs of
                        (e : _) -> Just $ McpLoadingError e
                        [] -> Nothing
  where
    readTVarIO tvar = atomically $ readTVar tvar

-------------------------------------------------------------------------------
-- OpenAPI Toolbox Loading
-------------------------------------------------------------------------------

{- | Load OpenAPI toolboxes from the agent configuration.

Each OpenAPI toolbox fetches its spec and registers converted tools.

The activation from OpenAPIServerDescription is propagated to the Toolbox
and applied to all tools from that toolbox via registerOpenAPITool.
-}
loadOpenAPIToolboxes ::
    Tracer IO Trace ->
    FilePath ->
    FilePath ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadOpenAPIToolboxes tracer baseDir apiKeysFile resolvedParams agent toolsTVar = do
    let toolboxes = fromMaybe [] (openApiToolboxes agent)

    if null toolboxes
        then pure (Nothing, [])
        else do
            results <- mapM (loadOpenAPIToolbox (contramap OpenAPIToolboxTrace tracer) baseDir apiKeysFile resolvedParams toolsTVar) toolboxes
            pure (collectFirstError (map fst results), concatMap snd results)

-- | Load a single OpenAPI toolbox and register its tools.
loadOpenAPIToolbox ::
    Tracer IO OpenAPIToolbox.Trace ->
    FilePath ->
    FilePath ->
    Params ->
    TVar [ToolRegistration] ->
    OpenAPIToolboxDescription ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadOpenAPIToolbox tracer baseDir apiKeysFile resolvedParams toolsTVar description = do
    -- Resolve the description to get the actual config
    configResult <- resolveOpenAPIDescription baseDir description

    case configResult of
        Left err -> pure (Just $ OpenAPILoadingError err, [])
        Right (config, toolBindings) -> do
            -- Initialize the toolbox with API keys file for secret resolution
            initResult <- OpenAPIToolbox.initializeToolbox apiKeysFile tracer config

            case initResult of
                Left err -> pure (Just $ OpenAPILoadingError (show err), [])
                Right toolbox -> do
                    -- Register all tools from the toolbox
                    -- Activation is extracted from openApiActivation in registerOpenAPITool
                    regResult <- ToolReg.registerOpenAPITools toolbox

                    case regResult of
                        Left err -> pure (Just $ OpenAPILoadingError err, [])
                        Right registrations -> do
                            -- Argument bindings work through the generic combinator (todos/tool-partial-application.md, §3.3)
                            let specialized = Bindings.specializeProcessParams resolvedParams toolBindings
                                bound = map (Bindings.applyBindings specialized) registrations
                                exposeBindings = filter ((== Bindings.Expose) . Bindings.bindWhenUnbound) toolBindings
                            atomically $ modifyTVar' toolsTVar (\existing -> existing ++ bound)
                            pure (Nothing, exposeBindings)

-- | Resolve an OpenAPI description to its configuration and its argument bindings.
resolveOpenAPIDescription ::
    FilePath ->
    OpenAPIToolboxDescription ->
    IO (Either String (OpenAPIToolbox.Config, [Bindings.Binding]))
resolveOpenAPIDescription _baseDir (OpenAPIServer desc) =
    pure $
        Right
            ( OpenAPIToolbox.Config
                { OpenAPIToolbox.configUrl = openApiSpecUrl desc
                , OpenAPIToolbox.configBaseUrl = openApiBaseUrl desc
                , OpenAPIToolbox.configHeaders = fromMaybe mempty (openApiHeaders desc)
                , OpenAPIToolbox.configToken = openApiToken desc
                , OpenAPIToolbox.configFilter = openApiFilter desc
                , OpenAPIToolbox.configSecrets = fromMaybe [] (openApiSecrets desc)
                , OpenAPIToolbox.configActivation = openApiActivation desc
                }
            , fromMaybe [] (openApiBindings desc)
            )
resolveOpenAPIDescription baseDir (OpenAPIServerOnDiskDescription (OpenAPIServerOnDisk path)) = do
    let fullPath = if FilePath.isRelative path then baseDir </> path else path
    result <- Aeson.eitherDecodeFileStrict' fullPath
    case result of
        Left err -> pure $ Left $ "Failed to load OpenAPI config from " ++ fullPath ++ ": " ++ err
        Right desc -> resolveOpenAPIDescription baseDir (OpenAPIServer desc)

-------------------------------------------------------------------------------
-- PostgREST Toolbox Loading
-------------------------------------------------------------------------------

{- | Load PostgREST toolboxes from the agent configuration.

Each PostgREST toolbox fetches its spec and registers converted tools.

The activation from PostgRESTServerDescription is propagated to the Toolbox
and applied to all tools from that toolbox via registerPostgRESTool.
-}
loadPostgRESToolboxes ::
    Tracer IO Trace ->
    FilePath ->
    FilePath ->
    Params ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadPostgRESToolboxes tracer baseDir apiKeysFile resolvedParams agent toolsTVar = do
    let toolboxes = fromMaybe [] (postgrestToolboxes agent)

    if null toolboxes
        then pure (Nothing, [])
        else do
            results <- mapM (loadPostgRESTToolbox (contramap PostgRESToolboxTrace tracer) baseDir apiKeysFile resolvedParams toolsTVar) toolboxes
            pure (collectFirstError (map fst results), concatMap snd results)

-- | Load a single PostgREST toolbox and register its tools.
loadPostgRESTToolbox ::
    Tracer IO PostgRESToolbox.Trace ->
    FilePath ->
    FilePath ->
    Params ->
    TVar [ToolRegistration] ->
    PostgRESTToolboxDescription ->
    IO (Maybe LoadingError, [Bindings.Binding])
loadPostgRESTToolbox tracer baseDir apiKeysFile resolvedParams toolsTVar description = do
    -- Resolve the description to get the actual config
    configResult <- resolvePostgRESTDescription baseDir description

    case configResult of
        Left err -> pure (Just $ PostgRESTLoadingError err, [])
        Right (config, toolBindings) -> do
            -- Initialize the toolbox with API keys file for secret resolution
            initResult <- PostgRESToolbox.initializeToolbox apiKeysFile tracer config

            case initResult of
                Left err -> pure (Just $ PostgRESTLoadingError (show err), [])
                Right toolbox -> do
                    -- Register all tools from the toolbox
                    -- Activation is extracted from postgrestActivation in registerPostgRESTool
                    regResult <- ToolReg.registerPostgRESTools toolbox

                    case regResult of
                        Left err -> pure (Just $ PostgRESTLoadingError err, [])
                        Right registrations -> do
                            let specialized = Bindings.specializeProcessParams resolvedParams toolBindings
                                bound = map (Bindings.applyBindings specialized) registrations
                                exposeBindings = filter ((== Bindings.Expose) . Bindings.bindWhenUnbound) toolBindings
                            atomically $ modifyTVar' toolsTVar (\existing -> existing ++ bound)
                            pure (Nothing, exposeBindings)

-- | Resolve a PostgREST description to its configuration and its argument bindings.
resolvePostgRESTDescription ::
    FilePath ->
    PostgRESTToolboxDescription ->
    IO (Either String (PostgRESToolbox.Config, [Bindings.Binding]))
resolvePostgRESTDescription _baseDir (PostgRESTServer desc) =
    pure $
        Right
            ( PostgRESToolbox.Config
                { PostgRESToolbox.configUrl = postgrestSpecUrl desc
                , PostgRESToolbox.configBaseUrl = postgrestBaseUrl desc
                , PostgRESToolbox.configHeaders = fromMaybe mempty (postgrestHeaders desc)
                , PostgRESToolbox.configToken = postgrestToken desc
                , PostgRESToolbox.configAllowedMethods = fromMaybe [] (postgrestAllowedMethods desc)
                , PostgRESToolbox.configFilter = postgrestFilter desc
                , PostgRESToolbox.configSecrets = fromMaybe [] (postgrestSecrets desc)
                , PostgRESToolbox.configActivation = postgrestActivation desc
                }
            , fromMaybe [] (postgrestBindings desc)
            )
resolvePostgRESTDescription baseDir (PostgRESTServerOnDiskDescription (PostgRESTServerOnDisk path)) = do
    let fullPath = if FilePath.isRelative path then baseDir </> path else path
    result <- Aeson.eitherDecodeFileStrict' fullPath
    case result of
        Left err -> pure $ Left $ "Failed to load PostgREST config from " ++ fullPath ++ ": " ++ err
        Right desc -> resolvePostgRESTDescription baseDir (PostgRESTServer desc)

-------------------------------------------------------------------------------
-- Builtin Toolbox Loading
-------------------------------------------------------------------------------

{- | Load builtin toolboxes from the agent configuration.

Builtin toolboxes include:
- SQLite databases
- System information tools
- Developer tools
- Lua sandbox

These toolboxes support activation via their configuration fields:
- sqliteToolboxActivation
- systemToolboxActivation
- developerToolboxActivation
- luaToolboxActivation

The SessionCatalog is passed to configure session introspection capabilities
in the SystemToolbox (e.g., @list-sessions@, @search-sessions@).
-}
loadBuiltinToolboxes ::
    Tracer IO Trace ->
    -- | Session store for session introspection capabilities
    SessionCatalog ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError)
loadBuiltinToolboxes tracer sessionStore agent toolsTVar = do
    -- A toolbox may name one of the agent's @fileSandboxes@ instead of
    -- carrying its sandbox inline: toolboxes are initialized with the
    -- sandbox itself, and an undeclared name stops the load.
    case resolveBuiltinToolboxSandboxes agent of
        Left errs -> pure $ Just $ FileSandboxLoadingError (Text.unpack (Text.intercalate "; " errs))
        Right toolboxes
            | null toolboxes -> pure Nothing
            | otherwise -> do
                errors <- mapM (loadBuiltinToolbox tracer sessionStore toolsTVar) toolboxes
                pure $ collectFirstError errors

-- | Load a single builtin toolbox.
loadBuiltinToolbox ::
    Tracer IO Trace ->
    SessionCatalog ->
    TVar [ToolRegistration] ->
    BuiltinToolboxDescription ->
    IO (Maybe LoadingError)
loadBuiltinToolbox tracer _sessionStore toolsTVar (SqliteToolbox desc) = loadSqliteToolbox tracer toolsTVar desc
loadBuiltinToolbox tracer sessionStore toolsTVar (SystemToolbox desc) = loadSystemToolbox tracer sessionStore toolsTVar desc
loadBuiltinToolbox tracer _sessionStore toolsTVar (DeveloperToolbox desc) = loadDeveloperToolbox tracer toolsTVar desc
loadBuiltinToolbox tracer _sessionStore toolsTVar (LuaToolbox desc) = loadLuaToolbox tracer toolsTVar desc
loadBuiltinToolbox _tracer _sessionStore toolsTVar (DeclaredToolbox desc) = do
    -- Schema-only tools: nothing to start, their calls are always deferred.
    atomically $ modifyTVar' toolsTVar (++ ToolReg.registerDeclaredTools desc)
    pure Nothing

-------------------------------------------------------------------------------
-- SQLite Toolbox Loading
-------------------------------------------------------------------------------

-- | Load a SQLite toolbox and register its tools.
loadSqliteToolbox ::
    Tracer IO Trace ->
    TVar [ToolRegistration] ->
    SqliteToolboxDescription ->
    IO (Maybe LoadingError)
loadSqliteToolbox tracer toolsTVar desc = do
    -- Initialize the toolbox
    initResult <- SqliteToolbox.initializeToolbox (contramap SqliteToolboxTrace tracer) desc

    case initResult of
        Left err -> pure $ Just $ SqliteLoadingError err
        Right toolbox -> do
            -- Register all tools from the toolbox
            -- Activation is extracted from sqliteToolboxActivation in registerSqliteTool
            regResult <- ToolReg.registerSqliteTools toolbox

            case regResult of
                Left err -> pure $ Just $ SqliteLoadingError err
                Right registrations -> do
                    atomically $ modifyTVar' toolsTVar (\existing -> existing ++ registrations)
                    pure Nothing

-------------------------------------------------------------------------------
-- System Toolbox Loading
-------------------------------------------------------------------------------

-- | Load a System toolbox and register its tools.
loadSystemToolbox ::
    Tracer IO Trace ->
    -- | Session store for session introspection capabilities
    SessionCatalog ->
    TVar [ToolRegistration] ->
    SystemToolboxDescription ->
    IO (Maybe LoadingError)
loadSystemToolbox tracer sessionStore toolsTVar desc = do
    -- Build session introspection config from the toolbox description
    let mSessionConfig = buildSessionIntrospectionConfig sessionStore desc

    -- Initialize the toolbox with session introspection config
    initResult <- SystemToolbox.initializeToolboxWithSessionIntrospection (contramap SystemToolboxTrace tracer) desc mSessionConfig

    case initResult of
        Left err -> pure $ Just $ SystemLoadingError err
        Right toolbox -> do
            -- Register all tools from the toolbox
            -- Activation is extracted from systemToolboxActivation in registerSystemTool
            regResult <- ToolReg.registerSystemTools toolbox

            case regResult of
                Left err -> pure $ Just $ SystemLoadingError err
                Right registrations -> do
                    atomically $ modifyTVar' toolsTVar (\existing -> existing ++ registrations)
                    pure Nothing

{- | Build session introspection configuration from the toolbox description.

Returns @Just config@ if the toolbox has any session introspection capabilities
enabled, otherwise returns @Nothing@.
-}
buildSessionIntrospectionConfig :: SessionCatalog -> SystemToolboxDescription -> Maybe SystemToolbox.SessionIntrospectionConfig
buildSessionIntrospectionConfig store desc =
    let caps = desc.systemToolboxCapabilities
        hasSessionCaps = any isSessionCapability caps
     in if hasSessionCaps
            then
                Just $
                    SystemToolbox.SessionIntrospectionConfig
                        { SystemToolbox.introspectionCatalog = store
                        , -- The toolbox serves many sessions: each call says which one asks.
                          SystemToolbox.introspectionAsking = Nothing
                        , SystemToolbox.introspectionLive = []
                        , SystemToolbox.introspectionScope = fromMaybe ScopeSubtree desc.systemToolboxSessionIntrospectionScope
                        , SystemToolbox.introspectionMaxResults = fromMaybe 50 desc.systemToolboxSessionIntrospectionMaxResults
                        , SystemToolbox.introspectionIncludeToolOutputs = fromMaybe True desc.systemToolboxSessionIntrospectionIncludeToolOutputs
                        }
            else Nothing
  where
    isSessionCapability cap =
        cap
            `elem` [ SystemToolListSessions
                   , SystemToolSearchSessions
                   , SystemToolReadSession
                   , SystemToolGetSessionStats
                   ]

-------------------------------------------------------------------------------
-- Developer Toolbox Loading
-------------------------------------------------------------------------------

-- | Load a Developer toolbox and register its tools.
loadDeveloperToolbox ::
    Tracer IO Trace ->
    TVar [ToolRegistration] ->
    DeveloperToolboxDescription ->
    IO (Maybe LoadingError)
loadDeveloperToolbox tracer toolsTVar desc = do
    -- Initialize the toolbox
    initResult <- DeveloperToolbox.initializeToolbox (contramap DeveloperToolboxTrace tracer) desc

    case initResult of
        Left err -> pure $ Just $ DeveloperLoadingError err
        Right toolbox -> do
            -- Register all tools from the toolbox
            -- Activation is extracted from developerToolboxActivation in registerDeveloperTool
            regResult <- ToolReg.registerDeveloperTools toolbox

            case regResult of
                Left err -> pure $ Just $ DeveloperLoadingError err
                Right registrations -> do
                    atomically $ modifyTVar' toolsTVar (\existing -> existing ++ registrations)
                    pure Nothing

-------------------------------------------------------------------------------
-- Lua Toolbox Loading
-------------------------------------------------------------------------------

-- | Load a Lua toolbox and register its tools.
loadLuaToolbox ::
    Tracer IO Trace ->
    TVar [ToolRegistration] ->
    LuaToolboxDescription ->
    IO (Maybe LoadingError)
loadLuaToolbox tracer toolsTVar desc = do
    -- Initialize the toolbox with a dummy portal
    -- The actual portal is passed at execution time
    initResult <- LuaToolbox.initializeToolbox (contramap LuaToolboxTrace tracer) desc

    case initResult of
        Left err -> pure $ Just $ LuaLoadingError err
        Right toolbox -> do
            -- Register all tools from the toolbox
            -- Activation is extracted from luaToolboxActivation in registerLuaTool
            regResult <- ToolReg.registerLuaTools toolbox

            case regResult of
                Left err -> pure $ Just $ LuaLoadingError err
                Right registrations -> do
                    atomically $ modifyTVar' toolsTVar (\existing -> existing ++ registrations)
                    pure Nothing

-------------------------------------------------------------------------------
-- Skills Toolbox Loading
-------------------------------------------------------------------------------

{- | Load skills toolboxes from the agent configuration.

Skills provide procedural knowledge and executable capabilities via
the ProgressiveDisclosure framework. This function:
1. Loads skills from configured sources (directories, git repos)
2. Registers skill tools with OnDemandActivated "skill:{name}" activation
3. Skills start hidden and must be activated via meta_activate_tool, except
   those of autoEnableSkills, which are on until the session turns them off

The meta_discover_tools, meta_activate_tool, and meta_deactivate_tool tools
are provided by the ProgressiveDisclosure combinator, not by this module.

Note: SkillDirectory paths are resolved relative to the execution's current
working directory.
-}
loadSkillsTools ::
    Tracer IO Trace ->
    Agent ->
    TVar [ToolRegistration] ->
    IO (Maybe LoadingError)
loadSkillsTools tracer agent toolsTVar = do
    let sources = fromMaybe [] (skillSources agent)
        enabledNames = fromMaybe [] (autoEnableSkills agent)

    if null sources && null enabledNames
        then pure Nothing
        else do
            -- Resolve relative paths in skill sources to current working directory
            resolvedSources <- mapM resolveSkillSource sources

            -- Load skills from all sources
            result <- SkillsSource.loadSkillsFromSources (contramap SkillsSourceTrace tracer) resolvedSources

            case result of
                Left err -> pure $ Just $ SkillsLoadingError (Text.unpack err)
                Right skillsStore | missing@(_ : _) <- filter (isNothing . lookupSkill skillsStore) enabledNames ->
                    pure $ Just $ SkillsLoadingError $ Text.unpack $ missingSkills missing (allSkills skillsStore)
                Right skillsStore -> do
                    -- Register all skill tool registrations with ProgressiveDisclosure activation
                    -- Each skill becomes a toolgroup "skill:{name}" with describe + script tools
                    let allSkillTools = concatMap SkillsToolbox.skillToToolRegistrations (allSkills skillsStore)

                    -- Add to tools TVar
                    -- The other toolboxes are there already: a tool that shares the
                    -- toolgroup of an enabled skill is on with it.
                    let enabled = map SkillsToolbox.skillToToolgroupName enabledNames
                    atomically $ modifyTVar' toolsTVar (\existing -> map (enableAtStart enabled) (existing ++ allSkillTools))

                    pure Nothing
  where
    enableAtStart enabled reg = case reg.toolActivation of
        Just (OnDemandActivated toolgroup) | toolgroup `elem` enabled -> reg{toolActivation = Just (OnDemandEnabled toolgroup)}
        _ -> reg

    missingSkills missing found =
        "autoEnableSkills: no skill named "
            <> names missing
            <> " in the agent's skillSources"
            <> (if null found then ", which have no skill" else ", which have " <> names (map (smName . skillMetadata) found))
    names = Text.intercalate ", " . map skillNameToText

{- | Resolve relative paths in skill sources to absolute paths.
Note: SkillDirectory paths are resolved relative to the execution's current
working directory.
-}
resolveSkillSource :: SkillSource -> IO SkillSource
resolveSkillSource (SkillDirectory path) = do
    cwd <- getCurrentDirectory
    pure $ SkillDirectory $ if FilePath.isRelative path then cwd </> path else path
resolveSkillSource gitRepo@(SkillGitRepo _ _) = pure gitRepo

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

-- | Collect the first error from a list of Maybe errors.
collectFirstError :: [Maybe LoadingError] -> Maybe LoadingError
collectFirstError = foldl go Nothing
  where
    go acc@(Just _) _ = acc
    go Nothing (Just err) = Just err
    go Nothing Nothing = Nothing
