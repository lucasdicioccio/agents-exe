{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | OS-native agent tree management.

This module provides agent discovery, configuration loading, and tree
building using the OS-native ECS architecture. It replaces the legacy
Runtime-per-agent model with pure OS-native operations.
-}
module System.Agents.AgentTree (
    -- * Registry types and operations
    AgentRegistry,
    newAgentRegistry,
    registerAgent,
    lookupAgent,
    lookupAgentBySlug,

    -- * Props and configuration
    Props (..),
    LoadedApiKeys (..),

    -- * Agent tree types
    OSAgentTree (..),
    OSAgentNode (..),
    AgentConfigTree (..),
    agentRootDir,

    -- * Configuration graph types
    AgentConfigGraph (..),
    AgentConfigNode (..),
    ReferenceError (..),
    formatReferenceError,
    ReferenceValidationTrace (..),

    -- * Loading and initialization
    loadAgentTreeConfig,
    loadAgentTree,
    loadAgentTreeOf,
    loadAgentTreeFromConfig,
    loadAgentTreeFromConfigs,
    releaseAgentNode,
    LoadAgentResult (..),
    withAgentTree,
    LoadingError (..),
    formatLoadingError,
    formatLoadingErrors,

    -- * Two-phase loading algorithm
    discoverAgentConfigs,
    discoverAgentConfigsOf,
    templateEvaluate,
    validateGraph,
    agentHasSpawnSession,
    validateReferences,
    validateApiKeys,
    createAgents,
    wireToolReferences,
    buildAgentTree,
    detectCycles,

    -- * Tracing
    TreeTrace (..),
    treeWarning,
    tellingWarnings,

    -- * Utility functions
    readOpenApiKeysFile,

    -- * Re-export Agent type for field access (without constructor to avoid name shadowing)
    Agent,
    -- Re-export field accessors individually (avoiding those that conflict with ApiKey)
    slug,
    announce,
    systemPrompt,
    flavor,
    modelUrl,
    modelName,
    -- apiKeyId is excluded due to conflict with ApiKey.apiKeyId - use .apiKeyId instead
    toolDirectory,
    bashToolboxes,
    mcpServers,
    openApiToolboxes,
    postgrestToolboxes,
    builtinToolboxes,
    extraAgents,
    skillSources,
    autoEnableSkills,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, swapTVar, writeTVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as CByteString
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Either as Either
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Maybe
import Data.Proxy (Proxy (..))
import Data.Semigroup (sconcat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Prod.Tracer (Tracer (..), contramap, runTracer)
import System.Directory (canonicalizePath, doesFileExist)
import System.FilePath ((</>))
import qualified System.FilePath as FilePath

-- Import ToolLoader qualified to avoid name collisions with LoadingError
import System.Agents.Tools.Arguments (quoted)
import qualified System.Agents.AgentTree.ToolLoader as ToolLoader
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.AgentTree.Trace
import System.Agents.Session.Types (CallMode (..), HelperReportMode (..))
import qualified System.Agents.Tools.Bindings as Bindings
import qualified System.Agents.Tools.Helpers as Helpers
import System.Agents.Tools.Bindings.Types (AgentAddress (..), BindingValue, ScopedBinding (..))
import System.Agents.Tools.Context (ToolExecutionContext (..))
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.Params.Types (ParamName, ParamScope (..), ParameterDecl (..), Params, ProcessParams, ProcessValue (..))
import System.Agents.TypedKey (keyParamErrors)
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..), ToolName (..), toJsonSchemaPair)
import System.Agents.ApiKeys (
    LoadedApiKeys (..),
    lookupApiKey,
    missingApiKeyMessage,
    readOpenApiKeysFile,
 )
import System.Agents.Base (
    AgentDescription (..),
    AgentId (..),
    AgentSlug,
    ExtraAgentRef (..),
    FileSystemDirectoryDescription (..),
 )
import qualified System.Agents.Base as AgentsBase
import qualified System.Agents.FileLoader as FileLoader
import qualified System.Agents.FileLoader.Template as Template
import System.Agents.SessionStore (SessionCatalog)
import System.Agents.SessionValues (Evaluate, SessionValues (..), checkAgentValue)

-- OS Core imports

import qualified System.Agents.OS.Core as OS
import System.Agents.OS.Core.Types (EntityId (..))
import qualified System.Agents.OS.Core.Types as OSTypes
import qualified System.Agents.OS.Core.World as OSWorld

import System.Agents.ToolRegistration

-------------------------------------------------------------------------------
-- Agent Registry (OS-Native)
-------------------------------------------------------------------------------

{- | Agent registry using the OS ECS model.

This registry uses the Entity-Component-System architecture for
agent management, providing thread-safe STM operations and efficient lookups.
-}
data AgentRegistry = AgentRegistry
    { registryWorld :: TVar OS.World
    -- ^ The ECS world containing agent components
    , registrySlugIndex :: TVar (HashMap AgentSlug OSTypes.EntityId)
    -- ^ Index mapping slugs to entity IDs for O(1) lookups
    }

{- | Create a new empty OS-based agent registry.

This initializes a new ECS world with the required component stores
registered for agent configuration and state.
-}
newAgentRegistry :: IO AgentRegistry
newAgentRegistry = do
    world <- atomically $ do
        w <- OS.newWorld
        w' <- OSWorld.registerComponentStore w (Proxy @OS.AgentConfig)
        OSWorld.registerComponentStore w' (Proxy @OS.AgentState)
    worldTVar <- newTVarIO world
    slugIndex <- newTVarIO HashMap.empty
    pure $ AgentRegistry worldTVar slugIndex

{- | Register an agent in the OS registry.

Creates a new entity for the agent, attaches the AgentConfig component,
and updates the slug index.
-}
registerAgent :: AgentRegistry -> AgentSlug -> OS.AgentConfig -> IO AgentId
registerAgent registry agentSlug config = do
    -- Generate a new agent ID
    entityId <- OSTypes.newEntityId
    let theNewAgentId = AgentId (unEntityId entityId)

    -- Update the world with the agent's config
    atomically $ do
        world <- readTVar (registryWorld registry)
        OSWorld.setComponent world entityId config
        writeTVar (registryWorld registry) world

        -- Update the slug index
        modifyTVar' (registrySlugIndex registry) (HashMap.insert agentSlug entityId)

    pure theNewAgentId

-- | Result of the discovery phase - represents the agent reference graph
data AgentConfigGraph = AgentConfigGraph
    { graphNodes :: Map.Map AgentSlug AgentConfigNode
    -- ^ All agents by slug, with their file paths and configs
    , graphEdges :: Map.Map AgentSlug [AgentSlug]
    -- ^ References from each agent to others (children + extra-agents)
    , graphRootSlug :: AgentSlug
    -- ^ The slug of the root agent (from rootAgentFile)
    }
    deriving (Show)

lookupAgent :: AgentRegistry -> AgentId -> IO (Maybe OS.AgentConfig)
lookupAgent registry (AgentId uuid) = do
    let entityId = EntityId uuid
    world <- readTVarIO (registryWorld registry)
    atomically $ OSWorld.getComponent world entityId

{- | Lookup an agent by its slug in the OS registry.

This uses the slug index for O(1) lookup.
-}
lookupAgentBySlug :: AgentRegistry -> AgentSlug -> IO (Maybe (AgentId, OS.AgentConfig))
lookupAgentBySlug registry agentSlug = do
    mEntityId <- HashMap.lookup agentSlug <$> readTVarIO (registrySlugIndex registry)
    case mEntityId of
        Nothing -> pure Nothing
        Just entityId -> do
            mConfig <- lookupAgent registry (AgentId (unEntityId entityId))
            case mConfig of
                Nothing -> pure Nothing
                Just config -> pure $ Just (AgentId (unEntityId entityId), config)

-------------------------------------------------------------------------------
-- OS Agent Tree Types
-------------------------------------------------------------------------------

{- | An agent node in the OS-native tree.
Contains references to OS entities and their associated data.
-}
data OSAgentNode = OSAgentNode
    { osNodeFile :: FilePath
    , osNodeConfig :: Agent
    , osNodeAgentId :: AgentId
    , osNodeChildren :: [OSAgentNode]
    , osNodeTools :: TVar [ToolRegistration]
    -- ^ Mutable tools for this agent (OS-native via STM)
    , osNodeParams :: TVar Params
    {- ^ This agent's parameters, resolved against process-level values and
    declared defaults (see @todos/tool-partial-application.md@). Written
    once by 'loadAgentToolboxes'; empty until then.
    -}
    , osNodeExposeBindings :: TVar [Bindings.Binding]
    {- ^ This node's own @whenUnbound: "expose"@ bindings (toolbox-level and
    agent-level, §7): the ones whose argument reappears in the schema when
    the parameter is unbound for the current session. Written once by
    'loadAgentToolboxes', alongside 'osNodeParams'; empty until then.
    -}
    , osNodeRelease :: TVar [IO ()]
    {- ^ Actions that stop what loading this node's toolboxes started (MCP
    server processes). Run once by 'releaseAgentNode'.
    -}
    , osNodeMcpServers :: TVar [McpToolbox.Toolbox]
    {- ^ The MCP servers this node's toolboxes started, in load order. Their
    'McpToolbox.toolsList' is what each server listed last (it follows
    @notifications/tools/list_changed@ and polling), while 'osNodeTools'
    keeps the tools registered at load: read both to see how they differ
    ("System.Agents.Host.ToolList").
    -}
    , osNodeTypedUrl :: Bool
    {- ^ Whether a session typed the address of this agent's model
    ("System.Agents.SessionValues"): no stored key is sent there, and no
    redirect followed from there.
    -}
    }

{- | The OS-native agent tree.
Contains the world, registry, and tree structure for OS-native agent management.
-}
data OSAgentTree = OSAgentTree
    { osTreeWorld :: OS.World
    , osTreeRegistry :: AgentRegistry
    , osTreeNodes :: Map AgentSlug OSAgentNode
    , osTreeRoot :: OSAgentNode
    , osTreeRootDir :: FilePath
    }

-------------------------------------------------------------------------------
-- Configuration Graph Types
-------------------------------------------------------------------------------

-- | A node in the configuration graph
data AgentConfigNode = AgentConfigNode
    { nodeFile :: FilePath
    , nodeConfig :: Agent
    , nodeChildren :: [AgentSlug]
    {- ^ The agents found in this agent's directories of tools
    ('discoverChildFiles'), but for those that 'nodeExtraRefs' names too:
    what the reference says holds. Read both with 'nodeHelpers'.
    -}
    , nodeExtraRefs :: [AgentSlug]
    -- ^ Extra agents referenced via extra-agents config
    , nodeExtraWith :: Map AgentSlug (Map ParamName BindingValue)
    {- ^ The @with@ of each extra-agents entry, keyed by the referenced
    agent's slug (@todos/tool-partial-application.md@, §7, Phase 5). A
    child reached only through 'nodeChildren' (a toolDirectory) has no
    entry here: it gets process values and defaults only.
    -}
    , nodeExtraNarrowable :: Map AgentSlug Bool
    {- ^ The @narrowable@ of each extra-agents entry
    (@todos/tool-partial-application.md@, §8, Phase 6), keyed by the
    referenced agent's slug. Absent for an entry without one, and for a
    child reached through 'nodeChildren'. Read it with 'helperNarrowable'.
    -}
    , nodeTypedUrl :: Bool
    -- ^ See 'osNodeTypedUrl'.
    }
    deriving (Show)

{- | The helpers of a node, each once: those found in its directories of
tools, then those it references. Itself, if it references itself.
-}
nodeHelpers :: AgentConfigNode -> [AgentSlug]
nodeHelpers node = List.nub (node.nodeChildren ++ node.nodeExtraRefs)

{- | Whether a node's helper may be narrowed: as its reference says, else as
the node's agent says for all its helpers (@narrowableHelpers@).
-}
helperNarrowable :: AgentConfigNode -> AgentSlug -> AgentsBase.HelperNarrowing
helperNarrowable node helperSlug =
    AgentsBase.resolveNarrowable
        (Map.lookup helperSlug node.nodeExtraNarrowable)
        (AgentsBase.narrowableHelpers node.nodeConfig)

-- | Validation error types
data ReferenceError
    = {- | Agent in file references missing slug
      (referrer slug, referrer file, missing slug)
      -}
      MissingAgentReference AgentSlug FilePath AgentSlug
    | -- | Same slug defined in multiple files
      DuplicateAgentSlug AgentSlug [FilePath]
    deriving (Show)

-- | Format a ReferenceError into a helpful user-facing message
formatReferenceError :: ReferenceError -> Map.Map AgentSlug AgentConfigNode -> Text
formatReferenceError (DuplicateAgentSlug dupSlug files) _ =
    Text.unlines
        [ "ReferenceError: Duplicate agent slug '" <> dupSlug <> "'"
        , "  This slug is defined in multiple files:"
        , Text.unlines ["    - " <> Text.pack f | f <- files]
        , "  Solution: Use unique slugs for each agent configuration."
        ]
formatReferenceError (MissingAgentReference referrerSlug referrerFile missingSlug) allNodes =
    let
        -- Get all available slugs and their files for suggestions
        availableAgents = Map.toList allNodes

        -- Find agents defined in the same directory as the referrer
        referrerDir = FilePath.takeDirectory referrerFile
        sameDirAgents =
            [ (s, node.nodeFile)
            | (s, node) <- availableAgents
            , FilePath.takeDirectory node.nodeFile == referrerDir
            , s /= referrerSlug
            ]

        -- Build suggestion message
        suggestionMsg =
            if null sameDirAgents
                then ""
                else
                    Text.unlines
                        [ ""
                        , "  Did you mean to reference one of these agents?"
                        , Text.unlines
                            [ "    - '" <> s <> "' (defined in " <> Text.pack f <> ")"
                            | (s, f) <- sameDirAgents
                            ]
                        ]

        -- Find agents with similar slugs (simple case-insensitive contains check)
        similarSlugs =
            [ s
            | (s, _) <- availableAgents
            , Text.toLower missingSlug `Text.isInfixOf` Text.toLower s
                || Text.toLower s `Text.isInfixOf` Text.toLower missingSlug
            , s /= missingSlug
            ]

        similarMsg =
            if null similarSlugs
                then ""
                else
                    Text.unlines
                        [ ""
                        , "  Similar slugs found:"
                        , Text.unlines ["    - '" <> s <> "'" | s <- similarSlugs]
                        ]
     in
        Text.unlines
            [ "ReferenceError: Missing agent reference '" <> missingSlug <> "'"
            , "  Referrer: '" <> referrerSlug <> "' in file: " <> Text.pack referrerFile
            , ""
            , "  Hint: The slug '" <> missingSlug <> "' was not found in any loaded agent configuration."
            , suggestionMsg
            , similarMsg
            , "  Remember: The 'slug' in extraAgents must match the target agent's actual slug,"
            , "  not an arbitrary name. Check that your extraAgents configuration uses the"
            , "  correct slug from the target file."
            , ""
            , "  For more information, see: documentation/advanced-configuration.md"
            ]

data LoadingError
    = AgentLoadingError FileLoader.InvalidAgentError
    | RefLoadingError ReferenceError
    | -- | Description and error message
      OpenAPIInitError Text String
    | -- | Description and error message
      PostgRESTInitError Text String
    | -- | Path and error message
      ConfigFileError FilePath String
    | ToolLoaderError ToolLoader.LoadingError
    | -- | A @whenUnbound: "expose"@ binding (§7) referencing a @secret@
      -- parameter (argument, parameter name): exposing it back to the model
      -- would let it simply retype the secret in plain text.
      ExposedSecretParameter Text ParamName
    | -- | An agent (slug, file) whose @apiKeyId@ is not in the API keys file.
      MissingApiKey AgentSlug FilePath Text
    | -- | An agent (slug, file) whose @apiKeyParam@ is refused, and why.
      InvalidKeyParam AgentSlug FilePath Text
    | -- | An agent (slug) that a session's typed value may not decide about, and why.
      SessionValueRefused AgentSlug Text
    | OtherError String
    deriving (Show)

-- | Convert ToolLoader error to LoadingError
convertToolLoaderError :: ToolLoader.LoadingError -> LoadingError
convertToolLoaderError = ToolLoaderError

-- | Format a LoadingError into a user-facing message
formatLoadingError :: LoadingError -> Map.Map AgentSlug AgentConfigNode -> Text
formatLoadingError (AgentLoadingError err) _ = Text.pack $ show err
formatLoadingError (RefLoadingError err) allNodes = formatReferenceError err allNodes
formatLoadingError (OpenAPIInitError desc msg) _ =
    "OpenAPI Initialization Error for " <> desc <> ": " <> Text.pack msg
formatLoadingError (PostgRESTInitError desc msg) _ =
    "PostgREST Initialization Error for " <> desc <> ": " <> Text.pack msg
formatLoadingError (ConfigFileError path msg) _ =
    "Configuration File Error in " <> Text.pack path <> ": " <> Text.pack msg
formatLoadingError (ToolLoaderError toolErr) _ = formatToolLoaderError toolErr
formatLoadingError (ExposedSecretParameter arg pName) _ =
    "argument '" <> arg <> "' is bound with whenUnbound: \"expose\" to secret parameter '" <> pName <> "': a secret cannot be exposed back to the model"
formatLoadingError (MissingApiKey agentSlug file keyId) _ =
    missingApiKeyMessage agentSlug keyId <> " (in " <> Text.pack file <> ")"
formatLoadingError (InvalidKeyParam agentSlug file why) _ =
    "agent '" <> agentSlug <> "': " <> why <> " (in " <> Text.pack file <> ")"
formatLoadingError (SessionValueRefused agentSlug why) _ = "agent '" <> agentSlug <> "': " <> why
formatLoadingError (OtherError msg) _ = Text.pack msg

-- | The errors of a tree that did not load, for the user.
formatLoadingErrors :: NonEmpty.NonEmpty LoadingError -> Text
formatLoadingErrors = Text.intercalate "; " . map (`formatLoadingError` Map.empty) . NonEmpty.toList

-- | Format ToolLoader errors
formatToolLoaderError :: ToolLoader.LoadingError -> Text
formatToolLoaderError (ToolLoader.OtherError msg) = Text.pack msg
formatToolLoaderError (ToolLoader.BashLoadingError msg) = "Bash Tool Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.McpLoadingError msg) = "MCP Server Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.OpenAPILoadingError msg) = "OpenAPI Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.PostgRESTLoadingError msg) = "PostgREST Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.SqliteLoadingError msg) = "SQLite Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.SystemLoadingError msg) = "System Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.DeveloperLoadingError msg) = "Developer Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.LuaLoadingError msg) = "Lua Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.SkillsLoadingError msg) = "Skills Toolbox Loading Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.ParameterLoadingError msg) = "Parameter Error: " <> Text.pack msg
formatToolLoaderError (ToolLoader.FileSandboxLoadingError msg) = "File Sandbox Error: " <> Text.pack msg

data LoadAgentResult
    = Errors (NonEmpty.NonEmpty LoadingError)
    | Initialized OSAgentTree

-------------------------------------------------------------------------------
-- Props Configuration
-------------------------------------------------------------------------------

data Props = Props
    { apiKeys :: LoadedApiKeys
    {- ^ The keys the agents' @apiKeyId@ are checked against at load
    ('MissingApiKey'), and the LLM keys of the one-shot and MCP front-ends.
    -}
    , apiKeysFile :: FilePath
    -- ^ Path to API keys file (for resolving ApiKey secret sources)
    , rootAgentFile :: FilePath
    , interactiveTracer :: Tracer IO TreeTrace
    , agentToTool :: OSAgentNode -> AgentSlug -> AgentId -> AgentsBase.HelperRef -> ToolRegistration
    {- ^ Function to create a tool registration from an agent node, given
    what the reference to it says ('AgentsBase.HelperRef'): its @with@
    (@todos/tool-partial-application.md@, §7; none for a child reached
    through a toolDirectory), whether it is narrowable (§8, Phase 6), and
    its call modes (@todos/helper-call-modes.md@ §2).
    -}
    , sessionCatalog :: SessionCatalog
    -- ^ Sessions visible to session introspection capabilities (e.g., @list-sessions@)
    , processParams :: ProcessParams
    -- ^ Operator-supplied parameter values (@--set@/@--set-json@/@--pin@/@--pin-json@/
    -- @--params-file@), resolved against each agent's declared parameters
    -- (see @todos/tool-partial-application.md@). Defaults to empty.
    , templateLibraries :: FileLoader.TemplateLibraries
    -- ^ Libraries a @.tramaj@ agent file may import; at least
    -- 'FileLoader.standardLibraries'. A template's @$ctx@ is 'processParams'.
    , sessionValues :: Maybe SessionValues
    {- ^ The values a session gave, which are among 'processParams', and the
    rules they are under. 'Nothing': no session gave any, or there are no rules.
    -}
    }

-- | What 'Props' evaluates a @.tramaj@ agent file with.
templateEnv :: Props -> FileLoader.TemplateEnv
templateEnv props = FileLoader.TemplateEnv props.templateLibraries props.processParams

-- | What a template gives for a session's values, over those of the environment.
templateEvaluate :: FileLoader.TemplateEnv -> Text -> Evaluate
templateEvaluate env source values =
    either (Left . Text.pack . Template.renderTemplateError) (Right . snd) $
        Template.evalTemplate env{FileLoader.teParams = Map.union (Map.map (`ProcessValue` False) values) env.teParams} source

-------------------------------------------------------------------------------
-- Phase 0: Configuration Discovery
-------------------------------------------------------------------------------

{- | Discover all agents starting from root using BFS traversal.

This function collects all agent configurations without creating any runtimes.
It follows both toolDirectory (children) and extra-agents references.

Returns a graph of all discovered agents, or errors if loading fails.
-}
discoverAgentConfigs ::
    Props ->
    IO (Either (NonEmpty.NonEmpty LoadingError) AgentConfigGraph)
discoverAgentConfigs props = discoverAgentConfigsOf props Nothing

-- | 'discoverAgentConfigs', with the root's description when it is at hand.
discoverAgentConfigsOf ::
    Props ->
    Maybe AgentDescription ->
    IO (Either (NonEmpty.NonEmpty LoadingError) AgentConfigGraph)
discoverAgentConfigsOf props root = do
    let normalizedRoot = FilePath.normalise props.rootAgentFile
        given = (,) normalizedRoot <$> root
    -- Use BFS to discover all agents starting from root
    result <- bfsDiscovery props given [(normalizedRoot, Named)] (FilesRead Map.empty Set.empty) Map.empty
    case result of
        Left errs -> pure $ Left errs
        Right nodes -> do
            -- Build edges map from nodes
            let edges = Map.map (\n -> n.nodeExtraRefs) nodes
            -- The root is read first, so its node has its path as given here
            case List.find ((== normalizedRoot) . nodeFile . snd) (Map.toList nodes) of
                Nothing ->
                    pure $
                        Left $
                            NonEmpty.singleton $
                                OtherError $
                                    "Root agent file not found in discovered nodes: " ++ props.rootAgentFile
                Just (rootSlug, _) ->
                    pure $ Right $ AgentConfigGraph nodes edges rootSlug

-- | The agent files to visit, each with who found it.
type DiscoveryQueue = [(FilePath, FoundBy)]

-- | How the traversal came to an agent file.
data FoundBy
    = -- | It is in a directory of tools of this agent, which gets it as a helper.
      InDirectoryOf AgentSlug
    | {- | It is the root, or the target of a reference: the agent that
      references it has it in its 'nodeExtraRefs' already.
      -}
      Named

-- | What the traversal has been to.
data FilesRead = FilesRead
    { frAgents :: Map.Map FilePath AgentSlug
    -- ^ The agent of each file, by 'fileIdentity'.
    , frPaths :: Set.Set FilePath
    -- ^ Every path that led to one of them.
    }

{- | BFS traversal to discover all agents.

We track visited files ('fileIdentity') to avoid reloading the same config: a
file that several paths lead to is one agent, read by the first of them.
We track loaded slugs to detect duplicates.
-}
bfsDiscovery ::
    Props ->
    -- | The description of one file, when it is not to be read.
    Maybe (FilePath, AgentDescription) ->
    DiscoveryQueue ->
    FilesRead ->
    Map.Map AgentSlug AgentConfigNode ->
    IO (Either (NonEmpty.NonEmpty LoadingError) (Map.Map AgentSlug AgentConfigNode))
bfsDiscovery _ _ [] _ visited = pure $ Right visited
bfsDiscovery props given ((filePath, foundBy) : queue) files visited = do
    identity <- fileIdentity filePath
    -- Check if we've already loaded this file
    case identity >>= (`Map.lookup` files.frAgents) of
        Just foundSlug -> do
            unless (Set.member filePath files.frPaths) $
                forM_ (Map.lookup foundSlug visited) (warnOtherDirectory foundSlug . nodeFile)
            -- File already loaded: another agent may have found it now
            bfsDiscovery props given queue files{frPaths = Set.insert filePath files.frPaths} (addFound foundSlug visited)
        Nothing -> do
            -- Load the agent config
            loadResult <- case (given, props.sessionValues) of
                (Just (path, description), Nothing) | path == filePath -> pure (Right (description, False))
                (Just (path, _), Just sv) | path == filePath -> pure (underRules sv (Right sv.svRootSource))
                (_, Just sv) | FileLoader.isTemplateFile filePath -> do
                    -- Read once: what is checked is what is loaded.
                    source <- try (Text.readFile filePath)
                    pure $ underRules sv (either (\e -> Left (show (e :: IOException))) Right source)
                (_, mRules) -> do
                    loaded <- FileLoader.loadAgentFile (contramap DataLoadingTrace tracer) (templateEnv props) filePath
                    pure $ case (loaded, mRules) of
                        (Left err, _) -> Left (AgentLoadingError err)
                        (Right description, Just sv) -> checked sv (const (Right (Aeson.toJSON description))) (Aeson.toJSON description) description
                        (Right description, Nothing) -> Right (description, False)
            case loadResult of
                Left err -> pure $ Left (NonEmpty.singleton err)
                Right (AgentDescription agent, typedUrl) -> do
                    let agentSlug = slug agent

                    -- Check for duplicate slug
                    case Map.lookup agentSlug visited of
                        Just existingNode ->
                            -- Duplicate slug detected
                            let err =
                                    DuplicateAgentSlug
                                        agentSlug
                                        [existingNode.nodeFile, filePath]
                             in pure $ Left (NonEmpty.singleton $ RefLoadingError err)
                        Nothing -> do
                            -- Discover children from toolDirectory (if specified)
                            let rootDir = FilePath.takeDirectory filePath
                            childFiles <- discoverChildFiles rootDir agent

                            -- Get extra agent refs
                            let refs = maybe [] id (extraAgents agent)
                            let extraRefs = map extraAgentSlug refs
                            let extraPaths = map extraAgentPath refs
                            let extraWith = Map.fromList [(r.extraAgentSlug, w) | r <- refs, Just w <- [r.extraAgentWith]]
                            let extraNarrowable = Map.fromList [(r.extraAgentSlug, n) | r <- refs, Just n <- [r.extraAgentNarrowable]]

                            -- Resolve extra agent paths to absolute/normalized paths
                            let resolvedExtraPaths = map (\p -> FilePath.normalise (rootDir </> p)) extraPaths

                            -- Create node
                            let node =
                                    AgentConfigNode
                                        { nodeFile = filePath
                                        , nodeConfig = agent
                                        , nodeChildren = [] -- 'addFound' adds each one as its file is visited
                                        , nodeExtraRefs = extraRefs
                                        , nodeExtraWith = extraWith
                                        , nodeExtraNarrowable = extraNarrowable
                                        , nodeTypedUrl = typedUrl
                                        }

                            let visited' = addFound agentSlug (Map.insert agentSlug node visited)

                            -- Add children to queue (with this slug as parent)
                            let childQueue = [(f, InDirectoryOf agentSlug) | f <- childFiles]

                            -- Add extra agents to queue
                            -- Pass the resolved absolute paths for proper file matching
                            let extraQueue = [(f, Named) | f <- resolvedExtraPaths]

                            let files' =
                                    FilesRead
                                        { frAgents = maybe id (`Map.insert` agentSlug) identity files.frAgents
                                        , frPaths = Set.insert filePath files.frPaths
                                        }

                            bfsDiscovery props given (queue ++ childQueue ++ extraQueue) files' visited'
  where
    tracer = props.interactiveTracer

    -- A template, evaluated and looked at under the rules for a session's values.
    underRules :: SessionValues -> Either String Text -> Either LoadingError (AgentDescription, Bool)
    underRules sv source = do
        text <- failed source
        (value, description) <- failed (either (Left . Template.renderTemplateError) Right (Template.evalAgentTemplate (templateEnv props) text))
        checked sv (templateEvaluate (templateEnv props) text) value description
      where
        failed = either (Left . AgentLoadingError . FileLoader.LoadFailure filePath) Right

    checked :: SessionValues -> Evaluate -> Aeson.Value -> AgentDescription -> Either LoadingError (AgentDescription, Bool)
    checked sv evaluate value description@(AgentDescription agent) =
        either (Left . SessionValueRefused (slug agent) . Text.intercalate "; ") (Right . (,) description) (checkAgentValue sv evaluate value)

    -- A symbolic link can lead to the file from another directory, which the
    -- relative paths in it would then be relative to.
    warnOtherDirectory :: AgentSlug -> FilePath -> IO ()
    warnOtherDirectory foundSlug readFrom = do
        dirs <- mapM (try . canonicalizePath . FilePath.takeDirectory) [readFrom, filePath]
        case dirs :: [Either IOException FilePath] of
            [Right a, Right b]
                | a /= b ->
                    runTracer tracer $
                        ReferenceValidationTrace $
                            LinkedFromOtherDirectory foundSlug readFrom filePath
            _ -> pure ()

    -- The agent just visited is a helper of the one that found it, unless
    -- that one references it.
    addFound :: AgentSlug -> Map.Map AgentSlug AgentConfigNode -> Map.Map AgentSlug AgentConfigNode
    addFound foundSlug = case foundBy of
        InDirectoryOf parentSlug -> Map.adjust add parentSlug
        Named -> id
      where
        add n
            | foundSlug `elem` nodeHelpers n = n
            | otherwise = n{nodeChildren = n.nodeChildren ++ [foundSlug]}

{- | Discover child agent files from an agent configuration.
This looks at the legacy 'toolDirectory' field and any 'FileSystemDirectory'
entries in 'bashToolboxes' to find sub-agent JSON files.
-}
discoverChildFiles :: FilePath -> Agent -> IO [FilePath]
discoverChildFiles rootDir agent = do
    -- Collect all directories to scan for sub-agents
    let legacyDir = fmap (rootDir </>) (toolDirectory agent)
    let bashToolboxDirs =
            [ rootDir </> desc.fsDirPath
            | AgentsBase.FileSystemDirectory desc <- Maybe.fromMaybe [] (bashToolboxes agent)
            ]

    -- Also look in bashToolboxes directories for sub-agents
    let allDirs = maybeToList legacyDir ++ bashToolboxDirs

    -- Scan all directories for JSON files
    allFiles <- mapM FileLoader.listAgentDirectory allDirs
    pure $ concat allFiles

maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just x) = [x]

{- | What two paths of the same file have in common: its path without @..@ and
symbolic links. None for a path that leads to no file, even where dropping
its @..@ would (@missing/../bob.json@): reading it says what is wrong.
-}
fileIdentity :: FilePath -> IO (Maybe FilePath)
fileIdentity path = do
    exists <- doesFileExist path
    if exists
        then Just . either (\(_ :: IOException) -> FilePath.normalise path) id <$> try (canonicalizePath path)
        else pure Nothing

-------------------------------------------------------------------------------
-- Phase 1: Reference Validation
-------------------------------------------------------------------------------

{- | Validate the configuration graph.

Checks that:
1. All edges point to existing nodes (no missing references)
2. No duplicate slugs exist

Note: Cycles are allowed but detected and logged separately via 'detectCycles'.
-}
validateReferences ::
    AgentConfigGraph ->
    Either (NonEmpty.NonEmpty LoadingError) ()
validateReferences graph =
    let allEdges = Map.toList graph.graphEdges

        -- Check for missing references
        missingErrors =
            concatMap
                (\(from, tos) -> checkMissingReferences graph from tos)
                allEdges
     in case NonEmpty.nonEmpty missingErrors of
            Just errs -> Left errs
            Nothing -> Right ()

-- | What is wrong with the agents found, before any of them is started.
validateGraph :: Props -> AgentConfigGraph -> Either (NonEmpty.NonEmpty LoadingError) ()
validateGraph props graph = validateReferences graph >> validateApiKeys props.apiKeys graph >> validateKeyParams props.processParams graph

{- | Every agent of the graph, helpers included, has its API key: none is
named, or the keys file has it ('lookupApiKey').
-}
validateApiKeys ::
    LoadedApiKeys ->
    AgentConfigGraph ->
    Either (NonEmpty.NonEmpty LoadingError) ()
validateApiKeys keys graph =
    maybe (Right ()) Left $
        NonEmpty.nonEmpty
            [ MissingApiKey nodeSlug node.nodeFile keyId
            | (nodeSlug, node) <- Map.toList graph.graphNodes
            , Left keyId <- [lookupApiKey keys node.nodeConfig.apiKeyId]
            ]

-- | Every @apiKeyParam@ of the graph names a parameter only a person fills ('keyParamErrors').
validateKeyParams ::
    ProcessParams ->
    AgentConfigGraph ->
    Either (NonEmpty.NonEmpty LoadingError) ()
validateKeyParams params graph =
    maybe (Right ()) Left $
        NonEmpty.nonEmpty
            [ InvalidKeyParam nodeSlug node.nodeFile why
            | (nodeSlug, node) <- Map.toList graph.graphNodes
            , why <- keyParamErrors params node.nodeConfig
            ]

-- | Check if any references from a node are missing
checkMissingReferences ::
    AgentConfigGraph ->
    AgentSlug ->
    [AgentSlug] ->
    [LoadingError]
checkMissingReferences graph fromSlug refs =
    case Map.lookup fromSlug graph.graphNodes of
        Nothing -> [] -- Should not happen if graph is consistent
        Just node ->
            Maybe.catMaybes $
                map
                    ( \ref ->
                        if Map.member ref graph.graphNodes
                            then Nothing
                            else
                                Just $
                                    RefLoadingError $
                                        MissingAgentReference fromSlug node.nodeFile ref
                    )
                    refs

-------------------------------------------------------------------------------
-- Phase 2: Agent Creation
-------------------------------------------------------------------------------

{- | Create OS agents for all configurations.

For each agent in the graph:
1. Create OS agent entity
2. Register in AgentRegistry
3. Store in result map
-}
createAgents ::
    Props ->
    AgentConfigGraph ->
    AgentRegistry ->
    IO (Either (NonEmpty.NonEmpty LoadingError) (Map.Map AgentSlug OSAgentNode))
createAgents props graph registry = do
    -- Process nodes in dependency order
    results <- mapM (createSingleAgent props graph registry) (Map.toList graph.graphNodes)

    let (errs, nodes) = Either.partitionEithers results
    case NonEmpty.nonEmpty errs of
        Just someErrs -> pure $ Left someErrs
        Nothing -> do
            -- Build slug -> node map
            let nodeMap = Map.fromList [(slug (osNodeConfig node), node) | node <- nodes]
            pure $ Right nodeMap

-- | Create a single OS agent from a config node
createSingleAgent ::
    Props ->
    AgentConfigGraph ->
    AgentRegistry ->
    (AgentSlug, AgentConfigNode) ->
    IO (Either LoadingError OSAgentNode)
createSingleAgent _props _graph registry (_agentSlug, node) = do
    let agent = node.nodeConfig
    let _rootDir = FilePath.takeDirectory node.nodeFile

    -- Create OS AgentConfig
    let osConfig =
            OS.AgentConfig
                { OS.agentName = slug agent
                , OS.agentModel =
                    OS.ModelConfig
                        { OS.modelFlavor = flavor agent
                        , OS.modelUrl = modelUrl agent
                        , OS.modelName = modelName agent
                        , OS.modelApiKeyId = agent.apiKeyId -- use record dot syntax to avoid ambiguity
                        }
                , OS.agentSystemPrompt = Text.unlines (systemPrompt agent)
                , OS.agentToolboxBindings = [] -- To be set up separately
                }

    -- Create OS agent entity and register
    agentId <- registerAgent registry (slug agent) osConfig

    -- Create mutable tools TVar for this agent
    toolsTVar <- newTVarIO []
    paramsTVar <- newTVarIO Map.empty
    exposeBindingsTVar <- newTVarIO []
    releaseTVar <- newTVarIO []
    mcpServersTVar <- newTVarIO []

    -- Create node
    let osNode =
            OSAgentNode
                { osNodeFile = node.nodeFile
                , osNodeConfig = agent
                , osNodeAgentId = agentId
                , osNodeChildren = [] -- Populated separately
                , osNodeTools = toolsTVar
                , osNodeParams = paramsTVar
                , osNodeExposeBindings = exposeBindingsTVar
                , osNodeRelease = releaseTVar
                , osNodeMcpServers = mcpServersTVar
                , osNodeTypedUrl = node.nodeTypedUrl
                }

    pure $ Right osNode

-------------------------------------------------------------------------------
-- Phase 3: Tool Wiring
-------------------------------------------------------------------------------

{- | Wire up tool references for all agents.

This function:
1. Loads configured toolboxes (bash, builtin, MCP, OpenAPI, PostgREST, Skills) for all agents
2. Wires helper agent tools (child agents and extra-agents references)

Returns a list of loading errors from toolbox loading (empty if all succeeded).
-}
wireToolReferences ::
    Props ->
    AgentConfigGraph ->
    Map.Map AgentSlug OSAgentNode ->
    IO [LoadingError]
wireToolReferences props graph nodeMap = do
    -- First load configured toolboxes for all agents
    toolboxErrors <- mapM (loadAgentToolboxes props nodeMap) (Map.toList graph.graphNodes)
    -- Then wire helper agent tools (needs every node's osNodeParams already
    -- resolved above, to check a 'with' against the child's own defaults)
    wiringErrors <- mapM (wireAgentTools props graph nodeMap) (Map.toList graph.graphNodes)
    pure (concat toolboxErrors ++ concat wiringErrors)

{- | Load toolboxes for a single agent.

Loads bash tools, builtin toolboxes, MCP servers, OpenAPI, PostgREST,
and Skills toolboxes configured in the agent's configuration.
-}
loadAgentToolboxes ::
    Props ->
    Map.Map AgentSlug OSAgentNode ->
    (AgentSlug, AgentConfigNode) ->
    IO [LoadingError]
loadAgentToolboxes props nodeMap (nodeSlug, node) =
    case Map.lookup nodeSlug nodeMap of
        Nothing -> pure []
        Just osNode -> do
            let baseDir = FilePath.takeDirectory node.nodeFile
            let agent = node.nodeConfig
            (resolvedParams, toolboxExposeBindings, toolLoaderErrors) <-
                ToolLoader.loadAgentTools
                    (contramap ToolLoaderTrace props.interactiveTracer)
                    baseDir
                    props.apiKeysFile -- Pass the API keys file path for secret resolution
                    props.sessionCatalog -- Sessions for session introspection
                    props.processParams
                    agent
                    (osNodeTools osNode)
                    (osNodeRelease osNode)
                    (osNodeMcpServers osNode)
            atomically $ writeTVar (osNodeParams osNode) resolvedParams
            -- Agent-level bindings (§8.1, Phase 6): applied after every
            -- toolbox has registered its tools, since @tool@ here matches
            -- the LLM-visible name directly, across toolboxes.
            let agentBindings = Maybe.fromMaybe [] (AgentsBase.bindings agent)
            case agentBindings of
                [] -> pure ()
                _ -> do
                    let specialized = Bindings.specializeProcessParams resolvedParams agentBindings
                    atomically $ modifyTVar' (osNodeTools osNode) (map (Bindings.applyBindings specialized))
            -- Every whenUnbound: "expose" binding for this node (§7), toolbox-
            -- and agent-level: kept aside (not baked into the shared schema,
            -- see 'Bindings.narrowExposedSchema') for a per-session re-read.
            let agentExposeBindings = filter ((== Bindings.Expose) . Bindings.bindWhenUnbound) agentBindings
                exposeBindings = toolboxExposeBindings ++ agentExposeBindings
            atomically $ writeTVar (osNodeExposeBindings osNode) exposeBindings
            let secretParamNames = Set.fromList [p.paramName | p <- Maybe.fromMaybe [] (AgentsBase.parameters agent), p.paramSecret]
                exposedSecretErrors =
                    [ ExposedSecretParameter b.bindArg p
                    | b <- Bindings.exposedSecretBindings secretParamNames exposeBindings
                    , Bindings.Param p <- [b.bindValue]
                    ]
            pure $ exposedSecretErrors ++ map convertToolLoaderError toolLoaderErrors

{- | Wire tools for a single agent by appending sub-agent tools to the TVar.

Each helper of 'nodeHelpers' is one tool. An agent that references itself in
extraAgents gets its own @prompt_agent_\<slug\>@ like any other.
-}
wireAgentTools ::
    Props ->
    AgentConfigGraph ->
    Map.Map AgentSlug OSAgentNode ->
    (AgentSlug, AgentConfigNode) ->
    IO [LoadingError]
wireAgentTools props graph nodeMap (nodeSlug, node) =
    case Map.lookup nodeSlug nodeMap of
        Nothing -> pure [] -- Should not happen
        Just osNode -> do
            -- Log self-references for debugging
            when (nodeSlug `elem` node.nodeExtraRefs) $
                runTracer props.interactiveTracer $
                    ReferenceValidationTrace $
                        SelfReferenceDetected nodeSlug node.nodeFile nodeSlug

            -- All helper nodes, each with its 'with' (none for one that no
            -- reference names) and narrowable flag
            let allHelpers =
                    [ (helperNode, Map.lookup helperSlug node.nodeExtraWith, helperNarrowable node helperSlug)
                    | helperSlug <- nodeHelpers node
                    , Just helperNode <- [Map.lookup helperSlug nodeMap]
                    ]

            withErrors <- concat <$> mapM (\(n, mw, _) -> checkWith node n mw) allHelpers

            -- Call modes (@todos/helper-call-modes.md@ §2): the reference's
            -- @call-modes@, else this agent's @helperCallModes@, else
            -- @["return"]@.
            let refs = Maybe.fromMaybe [] (extraAgents node.nodeConfig)
                refFor helperSlug = List.find (\r -> r.extraAgentSlug == helperSlug) refs
                helperRef helperNode mWith narrowable =
                    let mRef = refFor (slug (osNodeConfig helperNode))
                     in AgentsBase.HelperRef
                            { AgentsBase.hrWith = mWith
                            , AgentsBase.hrNarrowable = narrowable
                            , AgentsBase.hrCallModes =
                                AgentsBase.resolveCallModes
                                    (mRef >>= AgentsBase.extraAgentCallModes)
                                    (AgentsBase.helperCallModes node.nodeConfig)
                            , AgentsBase.hrReport = Maybe.fromMaybe ReportFinal (mRef >>= AgentsBase.extraAgentReport)
                            , AgentsBase.hrSandbox = mRef >>= AgentsBase.extraAgentSandbox
                            }
                helperRefs = [(helperNode, helperRef helperNode mWith narrowable) | (helperNode, mWith, narrowable) <- allHelpers]

            -- Create tool registrations for helper agents
            let helperTools =
                    [ props.agentToTool helperNode nodeSlug (osNodeAgentId osNode) ref
                    | (helperNode, ref) <- helperRefs
                    ]

            -- The @helpers@ tool (§4.3) comes with the detached mode: an
            -- agent gets it when one of its helpers may be called detached,
            -- or when it has the @spawn-session@ capability.
            let canDetach =
                    any (\(_, ref) -> CallDetached `elem` ref.hrCallModes) helperRefs
                        || agentHasSpawnSession node.nodeConfig
                detachedTools = [Helpers.helpersTool | canDetach]

            -- describe_agent (§8.2, Phase 6): one tool per agent that has
            -- a helper it may narrow, letting its own model discover what is
            -- still open below any one of them. An agent with none, which is
            -- the default, gets neither this tool nor derive_agent.
            let directHelpers =
                    Map.fromList
                        [ (slug (osNodeConfig helperNode), (narrowable == AgentsBase.NarrowingOffered, mWith))
                        | (helperNode, mWith, narrowable) <- allHelpers
                        ]
                canNarrow = any fst directHelpers
            let describeTools =
                    [ describeAgentTool graph.graphNodes nodeMap directHelpers
                    | canNarrow
                    ]

            -- derive_agent (§8.4): sugar over the same helpers, letting the
            -- model save a narrowing under a name for the rest of the session.
            let deriveTools =
                    [ deriveAgentTool directHelpers
                    | canNarrow
                    ]

            -- Atomically append helper tools to the node's tools TVar
            atomically $ modifyTVar' (osNodeTools osNode) (\existingTools -> existingTools ++ helperTools ++ describeTools ++ deriveTools ++ detachedTools)

            pure withErrors

-- | Whether an agent lists the @spawn-session@ System Toolbox capability.
agentHasSpawnSession :: Agent -> Bool
agentHasSpawnSession agent =
    or
        [ AgentsBase.SystemToolSpawnSession `elem` box.systemToolboxCapabilities
        | AgentsBase.SystemToolbox box <- Maybe.fromMaybe [] (builtinToolboxes agent)
        ]

{- | Checks one extra-agents reference's @with@ (§7, Phase 5): every key
must be a parameter the child declares, and every required session-scope
parameter of the child must be covered, either by @with@ or by the child's
own process value/default (already resolved into its 'osNodeParams' by the
time this runs, see 'wireToolReferences').
-}
checkWith :: AgentConfigNode -> OSAgentNode -> Maybe (Map ParamName BindingValue) -> IO [LoadingError]
checkWith _ _ Nothing = pure []
checkWith parentNode childNode (Just withMap) = do
    resolved <- readTVarIO (osNodeParams childNode)
    let childSlug = slug (osNodeConfig childNode)
        decls = Maybe.fromMaybe [] (AgentsBase.parameters (osNodeConfig childNode))
        declNames = Set.fromList (map paramName decls)
        -- The person's key is no value a caller may pass ('apiKeyParam').
        isKey n = (osNodeConfig childNode).apiKeyParam == Just n
        unknown = [n | n <- Map.keys withMap, not (Set.member n declNames) || isKey n]
        uncovered =
            [ paramName d
            | d <- decls
            , paramScope d == ScopeSession
            , paramRequired d
            , not (isKey (paramName d))
            , not (Map.member (paramName d) withMap)
            , not (Map.member (paramName d) resolved)
            ]
        errs =
            [ "'with' for extra agent '" <> childSlug <> "' in " <> Text.pack parentNode.nodeFile <> " names unknown parameter(s): " <> Text.intercalate ", " unknown
            | not (null unknown)
            ]
                ++ [ "'with' for extra agent '" <> childSlug <> "' in " <> Text.pack parentNode.nodeFile <> " does not cover required parameter(s): " <> Text.intercalate ", " uncovered
                   | not (null uncovered)
                   ]
    pure [OtherError (Text.unpack e) | e <- errs]

-------------------------------------------------------------------------------
-- Narrowing helpers, down the call chain (§8, Phase 6)
-------------------------------------------------------------------------------

-- | Recursion cutoff for 'describeAgentTool', mirroring the call-stack depth guard.
maxDescribeDepth :: Int
maxDescribeDepth = 8

-- | Argument to the @describe_agent@ tool.
newtype DescribeAgentArg = DescribeAgentArg AgentSlug

instance Aeson.FromJSON DescribeAgentArg where
    parseJSON = Aeson.withObject "DescribeAgentArg" $ \o -> DescribeAgentArg <$> o Aeson..: "slug"

{- | Builds the @describe_agent@ tool for one agent (§8.2, Phase 6): given
one of this agent's own helper slugs, describes that helper's open
parameters and tool arguments, and its own helpers, recursively, as seen
from this agent's position in the call chain (any binding this agent's
ancestors placed on that helper or below it is already accounted for, via
the caller's 'ctxInheritedBindings').
-}
describeAgentTool ::
    Map.Map AgentSlug AgentConfigNode ->
    Map.Map AgentSlug OSAgentNode ->
    -- | This agent's own direct helpers: slug, narrowable, and the @with@ of the reference (if any)
    Map.Map AgentSlug (Bool, Maybe (Map ParamName BindingValue)) ->
    ToolRegistration
describeAgentTool configNodes osNodes directHelpers =
    registerIOScriptInLLM io props
  where
    props =
        [ ParamProperty
            { propertyKey = "slug"
            , propertyType = StringParamType
            , propertyDescription = "the slug of one of this agent's own helpers, as named by its prompt_agent_<slug> tool"
            , propertyRequired = True
            }
        ]

    io =
        IOTools.IOScript
            ( IOTools.IOScriptDescription
                "describe_agent"
                "only needed to narrow a helper: describes its open (not yet bound) parameters and tool arguments, and its own helpers below it, recursively"
            )
            runDescribe

    runDescribe :: ToolExecutionContext -> DescribeAgentArg -> IO CByteString.ByteString
    runDescribe ctx (DescribeAgentArg targetSlug) =
        case Map.lookup targetSlug directHelpers of
            Nothing ->
                pure $
                    Text.encodeUtf8 $
                        "unknown helper " <> quoted targetSlug <> "; this agent's helpers are: "
                            <> Text.intercalate ", " (Map.keys directHelpers)
            Just (narrowable, mWith)
                | not narrowable ->
                    pure $ render $ notNarrowableJSON targetSlug
                | otherwise -> do
                    json <- describeNode (ctxRemovedTools ctx) Set.empty 0 targetSlug mWith (Bindings.reRootBindings targetSlug (ctxInheritedBindings ctx))
                    pure $ render json

    render :: Aeson.Value -> CByteString.ByteString
    render = LBS.toStrict . Aeson.encode

    osConfigOf :: AgentSlug -> Maybe Agent
    osConfigOf s = osNodeConfig <$> Map.lookup s osNodes

    notNarrowableJSON :: AgentSlug -> Aeson.Value
    notNarrowableJSON s =
        Aeson.object
            [ "slug" .= s
            , "announce" .= maybe "" announce (osConfigOf s)
            , "narrowable" .= False
            ]

    describeNode :: Set.Set Text -> Set.Set AgentSlug -> Int -> AgentSlug -> Maybe (Map ParamName BindingValue) -> [ScopedBinding] -> IO Aeson.Value
    describeNode removed visited depth nodeSlug mWith inherited
        | depth > maxDescribeDepth || Set.member nodeSlug visited =
            pure $ Aeson.object ["slug" .= nodeSlug, "cut" .= True]
        | otherwise = case (Map.lookup nodeSlug configNodes, Map.lookup nodeSlug osNodes) of
            (Just cfgNode, Just osNode) -> do
                resolvedParams <- readTVarIO (osNodeParams osNode)
                toolRegs <- readTVarIO (osNodeTools osNode)
                let agentCfg = osNodeConfig osNode
                    hereBindings = [sb | sb <- inherited, sbAddress sb == AgentHere]
                    declaredParams = Maybe.fromMaybe [] (AgentsBase.parameters agentCfg)
                    isBound p = Map.member (paramName p) resolvedParams || maybe False (Map.member (paramName p)) mWith
                    paramsJSON =
                        [ Aeson.object $
                            ["name" .= paramName p, "bound" .= isBound p]
                                ++ maybe [] (\d -> ["description" .= d]) (paramDescription p)
                        | p <- declaredParams
                        ]
                    isHidden toolNameText argKey =
                        any (\sb -> maybe True (`Bindings.globMatches` toolNameText) (sbTool sb) && sbArg sb == argKey) hereBindings
                    toolsJSON =
                        [ Aeson.object
                            [ "name" .= toolNameText
                            , "description" .= toolDescriptionText td
                            , "open" .=
                                [ Aeson.object ["arg" .= propertyKey p, "schema" .= snd (toJsonSchemaPair p)]
                                | p <- toolDescriptionParamProperties td
                                , not (isHidden toolNameText (propertyKey p))
                                ]
                            ]
                        | reg <- toolRegs
                        , let td = declareTool reg
                              ToolName toolNameText = toolDescriptionName td
                        , not
                            ( "io_prompt_agent_" `Text.isPrefixOf` toolNameText
                                || toolNameText == "io_describe_agent"
                                || toolNameText == "io_derive_agent"
                            )
                        , toolNameText `Set.notMember` removed
                        ]
                    childSlugs = filter (\s -> s /= nodeSlug && ("io_prompt_agent_" <> s) `Set.notMember` removed) (nodeHelpers cfgNode)
                helpersJSON <-
                    mapM
                        ( \childSlug ->
                            let childNarrowable = helperNarrowable cfgNode childSlug
                                childWith = Map.lookup childSlug cfgNode.nodeExtraWith
                             in if childNarrowable == AgentsBase.NarrowingClosed
                                    then pure $ notNarrowableJSON childSlug
                                    else
                                        describeNode
                                            removed
                                            (Set.insert nodeSlug visited)
                                            (depth + 1)
                                            childSlug
                                            childWith
                                            (Bindings.reRootBindings childSlug inherited)
                        )
                        childSlugs
                pure $
                    Aeson.object
                        [ "slug" .= nodeSlug
                        , "announce" .= announce agentCfg
                        , "parameters" .= paramsJSON
                        , "tools" .= toolsJSON
                        , "helpers" .= helpersJSON
                        ]
            _ -> pure $ Aeson.object ["slug" .= nodeSlug, "error" .= ("not loaded" :: Text)]

{- | Builds the @derive_agent@ tool for one agent (§8.4): saves a
@bindings@/@with@ narrowing — the same shape a @prompt_agent_\<from\>@ call
could carry directly (§8.3) — under a name, for the rest of the session.
Nothing is stored beyond the session's own history: this tool only checks
that @from@ names a valid, narrowable helper and echoes back what it
saved; 'Bindings.deriveAgentTable' folds the session's turns to
reconstruct the table later, when @prompt_agent_\<from\>@ is called with
@"as": "\<slug\>"@ ('System.Agents.AgentTree.OneShotTool.turnAgentRuntimeIntoIOTool').
-}
deriveAgentTool ::
    -- | This agent's own direct helpers: slug, narrowable, and the @with@ of the reference (if any)
    Map.Map AgentSlug (Bool, Maybe (Map ParamName BindingValue)) ->
    ToolRegistration
deriveAgentTool directHelpers =
    registerIOScriptInLLM io props
  where
    props =
        [ ParamProperty
            { propertyKey = "from"
            , propertyType = StringParamType
            , propertyDescription = "the slug of one of this agent's own helpers, as named by its prompt_agent_<slug> tool"
            , propertyRequired = True
            }
        , ParamProperty
            { propertyKey = "slug"
            , propertyType = StringParamType
            , propertyDescription = "the name to save this narrowing under; prompt_agent_<from> accepts it back as \"as\""
            , propertyRequired = True
            }
        , ParamProperty
            { propertyKey = "bindings"
            , propertyType = OpaqueParamType "array"
            , propertyDescription = "same shape as prompt_agent_<from>'s own \"bindings\" argument"
            , propertyRequired = False
            }
        , ParamProperty
            { propertyKey = "with"
            , propertyType = OpaqueParamType "object"
            , propertyDescription = "same shape as prompt_agent_<from>'s own \"with\" argument"
            , propertyRequired = False
            }
        ]

    io =
        IOTools.IOScript
            ( IOTools.IOScriptDescription
                "derive_agent"
                "only needed to repeat the same bindings/with in several calls of a helper: saves them under a name for the rest of this session; prompt_agent_<from> accepts it back with \"as\": \"<slug>\""
            )
            runDerive

    runDerive :: ToolExecutionContext -> Bindings.DeriveAgentArgs -> IO CByteString.ByteString
    runDerive _ctx args =
        case Map.lookup (Bindings.daFrom args) directHelpers of
            Nothing ->
                pure $
                    Text.encodeUtf8 $
                        "unknown helper " <> quoted (Bindings.daFrom args) <> "; this agent's helpers are: "
                            <> Text.intercalate ", " (Map.keys directHelpers)
            Just (narrowable, _mWith)
                | not narrowable ->
                    pure $
                        Text.encodeUtf8 $
                            "agent '" <> Bindings.daFrom args <> "' is not narrowable: derive_agent is refused; call prompt_agent_" <> Bindings.daFrom args <> " with \"what\" alone"
                | otherwise ->
                    pure $
                        LBS.toStrict $
                            Aeson.encode $
                                Aeson.object
                                    [ "stored" .= True
                                    , "from" .= Bindings.daFrom args
                                    , "slug" .= Bindings.daSlug args
                                    ]

-------------------------------------------------------------------------------
-- Phase 4: Build Agent Tree
-------------------------------------------------------------------------------

{- | Build the tree from the graph and initialized nodes.

Finds the root agent and recursively builds the tree structure using graphEdges.
-}
buildAgentTree ::
    AgentConfigGraph ->
    Map.Map AgentSlug OSAgentNode ->
    Either (NonEmpty.NonEmpty LoadingError) OSAgentTree
buildAgentTree graph nodeMap =
    -- Find root agent using the stored root slug from graph discovery
    case Map.lookup graph.graphRootSlug graph.graphNodes of
        Nothing ->
            Left $
                NonEmpty.singleton $
                    OtherError $
                        "Root agent not found in graph: " ++ Text.unpack graph.graphRootSlug
        Just rootNode ->
            case buildSubtree graph nodeMap Set.empty graph.graphRootSlug rootNode of
                Left errs -> Left errs
                Right (rootOSNode, _) ->
                    let rootDir = FilePath.takeDirectory rootNode.nodeFile
                     in Right $
                            OSAgentTree
                                { osTreeWorld = error "World not yet initialized" -- Will be populated from registry
                                , osTreeRegistry = error "Registry not yet stored" -- Caller must set this
                                , osTreeNodes = nodeMap
                                , osTreeRoot = rootOSNode
                                , osTreeRootDir = rootDir
                                }

{- | Recursively build a subtree with cycle detection.

The 'visited' set tracks slugs in the current path.
-}
buildSubtree ::
    AgentConfigGraph ->
    Map.Map AgentSlug OSAgentNode ->
    -- | Slugs in the current path (for cycle detection)
    Set.Set AgentSlug ->
    AgentSlug ->
    AgentConfigNode ->
    Either (NonEmpty.NonEmpty LoadingError) (OSAgentNode, Set.Set AgentSlug)
buildSubtree graph nodeMap visited nodeSlug node =
    if Set.member nodeSlug visited
        then -- Cycle detected - return node without children
            case Map.lookup nodeSlug nodeMap of
                Nothing -> Left $ NonEmpty.singleton $ OtherError $ "Node not found for slug: " ++ Text.unpack nodeSlug
                Just osNode -> Right (osNode{osNodeChildren = []}, visited)
        else case Map.lookup nodeSlug nodeMap of
            Nothing -> Left $ NonEmpty.singleton $ OtherError $ "Node not found for slug: " ++ Text.unpack nodeSlug
            Just osNode -> do
                let newVisited = Set.insert nodeSlug visited
                -- Build children
                let childSlugs = nodeHelpers node
                (children, finalVisited) <-
                    foldlM
                        ( \(acc, v) childSlug ->
                            case Map.lookup childSlug graph.graphNodes of
                                Nothing -> pure (acc, v) -- Skip missing children
                                Just childNode ->
                                    case buildSubtree graph nodeMap v childSlug childNode of
                                        Left errs -> Left errs
                                        Right (childOSNode, v') -> pure (childOSNode : acc, v')
                        )
                        ([], newVisited)
                        childSlugs
                Right (osNode{osNodeChildren = reverse children}, finalVisited)

-- Helper for Either with accumulator
foldlM :: (b -> a -> Either e b) -> b -> [a] -> Either e b
foldlM _ acc [] = Right acc
foldlM f acc (x : xs) = case f acc x of
    Left e -> Left e
    Right acc' -> foldlM f acc' xs

-------------------------------------------------------------------------------
-- Cycle Detection
-------------------------------------------------------------------------------

{- | Detect cycles for warning purposes (doesn't prevent loading).

Uses DFS with three-color marking to detect all cycles in the graph.
Returns a list of all cycles found (each cycle is a list of slugs).
-}
detectCycles :: AgentConfigGraph -> [[AgentSlug]]
detectCycles graph =
    let allSlugs = Map.keys graph.graphNodes
        -- DFS from each unvisited node
        (_, cycles) = foldl (dfsFromNode graph) (Set.empty, []) allSlugs
     in cycles

-- | DFS state: (visited, recStack, cycles)
type DFSState = (Set.Set AgentSlug, Set.Set AgentSlug, [[AgentSlug]])

-- | DFS from a specific node
dfsFromNode ::
    AgentConfigGraph ->
    (Set.Set AgentSlug, [[AgentSlug]]) ->
    AgentSlug ->
    (Set.Set AgentSlug, [[AgentSlug]])
dfsFromNode graph (visited, cycles) nodeSlug
    | Set.member nodeSlug visited = (visited, cycles)
    | otherwise =
        let (_, _, newCycles) = dfsVisit graph (visited, Set.empty, cycles) nodeSlug
         in (Set.insert nodeSlug visited, newCycles)

-- | DFS visit a node
dfsVisit ::
    AgentConfigGraph ->
    DFSState ->
    AgentSlug ->
    DFSState
dfsVisit graph (visited, recStack, cycles) nodeSlug
    | Set.member nodeSlug recStack =
        -- Cycle detected! Extract the cycle
        let cyclePath = extractCycle nodeSlug recStack
         in (visited, recStack, cyclePath : cycles)
    | Set.member nodeSlug visited = (visited, recStack, cycles)
    | otherwise =
        case Map.lookup nodeSlug graph.graphEdges of
            Nothing -> (Set.insert nodeSlug visited, recStack, cycles)
            Just neighbors ->
                let newRecStack = Set.insert nodeSlug recStack
                    (visited', recStack', cycles') =
                        foldl
                            (dfsVisit graph)
                            (visited, newRecStack, cycles)
                            neighbors
                 in (Set.insert nodeSlug visited', Set.delete nodeSlug recStack', cycles')

-- | Extract the cycle from the recursion stack
extractCycle :: AgentSlug -> Set.Set AgentSlug -> [AgentSlug]
extractCycle nodeSlug recStack =
    -- The cycle contains the slug and all nodes in the recursion stack
    nodeSlug : Set.toList recStack

-------------------------------------------------------------------------------
-- Loading Functions
-------------------------------------------------------------------------------

{- | Load agent configuration tree from file.
This is a legacy compatibility function that loads the tree structure
without creating OS entities.
-}
loadAgentTreeConfig ::
    Props ->
    IO (Either (NonEmpty.NonEmpty LoadingError) AgentConfigTree)
loadAgentTreeConfig props = do
    let tracer = props.interactiveTracer
    boss <- FileLoader.loadAgentFile (contramap DataLoadingTrace tracer) (templateEnv props) props.rootAgentFile
    case boss of
        Left err ->
            pure $ Left (NonEmpty.singleton (AgentLoadingError err))
        Right (AgentDescription agent) -> do
            let rootdir = FilePath.takeDirectory props.rootAgentFile
            let legacyToolDirs = maybeToList $ fmap (rootdir </>) (toolDirectory agent)
            let bashToolboxDirs =
                    [ rootdir </> desc.fsDirPath
                    | AgentsBase.FileSystemDirectory desc <- Maybe.fromMaybe [] (bashToolboxes agent)
                    ]
            let allDirs = legacyToolDirs ++ bashToolboxDirs

            -- Collect child configs from all directories
            subConfigs <- concat <$> mapM FileLoader.listAgentDirectory allDirs

            let propz = [props{rootAgentFile = c} | c <- subConfigs]
            (kos, oks) <- fmap Either.partitionEithers $ traverse loadAgentTreeConfig propz
            case NonEmpty.nonEmpty kos of
                Just errs -> do
                    pure $ Left $ sconcat errs
                Nothing -> do
                    pure $ Right $ AgentConfigTree props.rootAgentFile agent oks

{- | Main entry point for loading agent trees (OS-native).

Phase 0: Discover all configs via BFS traversal
Phase 1: Validate all references
Phase 2: Create OS agents
Phase 3: Wire tool references (includes loading toolboxes + helper agents)
Phase 4: Build final tree
-}
loadAgentTree :: Props -> IO LoadAgentResult
loadAgentTree props = loadAgentTreeOf props Nothing

{- | 'loadAgentTree' with the root's description given: 'rootAgentFile' then
only says where it is from, and is not read.
-}
loadAgentTreeOf :: Props -> Maybe AgentDescription -> IO LoadAgentResult
loadAgentTreeOf props given = do
    -- Create the agent registry
    registry <- newAgentRegistry

    -- Phase 0: Discover all configs
    graphResult <- discoverAgentConfigsOf props given
    case graphResult of
        Left errs -> pure $ Errors errs
        Right graph -> do
            -- Log discovery
            runTracer props.interactiveTracer $
                ReferenceValidationTrace $
                    ValidationStarted (Map.keysSet graph.graphNodes)

            -- Phase 1: Validate references
            case validateGraph props graph of
                Left errs -> pure $ Errors errs
                Right () -> do
                    runTracer props.interactiveTracer (ReferenceValidationTrace ValidationComplete)

                    -- Detect and warn about cycles (cycles are allowed)
                    let cycles = detectCycles graph
                    unless (null cycles) $
                        runTracer props.interactiveTracer (CyclicReferencesWarning cycles)

                    -- Phase 2: Create OS agents
                    agentsResult <- createAgents props graph registry
                    case agentsResult of
                        Left errs -> pure $ Errors errs
                        Right nodeMap -> do
                            -- Phase 3: Wire tool references (now includes loading toolboxes)
                            toolErrors <- wireToolReferences props graph nodeMap
                            case NonEmpty.nonEmpty toolErrors of
                                -- What did load is stopped again: a server that
                                -- rereads its agent files goes on after this.
                                Just errs -> mapM_ releaseAgentNode nodeMap >> pure (Errors errs)
                                Nothing -> do
                                    -- Phase 4: Build final tree
                                    case buildAgentTree graph nodeMap of
                                        Left errs -> mapM_ releaseAgentNode nodeMap >> pure (Errors errs)
                                        Right tree -> do
                                            -- Store registry in tree
                                            let finalTree = tree{osTreeRegistry = registry}
                                            pure $ Initialized finalTree

{- | Load a tree of one agent from a configuration held in memory (e.g. read
from a database) instead of a file. Nothing is discovered on disk: the agent
has no sub-agents, and any file-based tools it names resolve against the
given directory. 'props.rootAgentFile' is not read.
-}
loadAgentTreeFromConfig :: Props -> FilePath -> Agent -> IO LoadAgentResult
loadAgentTreeFromConfig props baseDir agent = loadAgentTreeFromConfigs props (baseDir, agent) []

{- | Like 'loadAgentTreeFromConfig', for a root agent and the agents it
reaches through @extraAgents@, all held in memory, each with its directory.
A reference is resolved by slug among the given agents (its @path@ is not
read), and a slug that is not among them is an error.
-}
loadAgentTreeFromConfigs :: Props -> (FilePath, Agent) -> [(FilePath, Agent)] -> IO LoadAgentResult
loadAgentTreeFromConfigs props root helpers = do
    registry <- newAgentRegistry
    let rootSlug = AgentsBase.slug (snd root)
        toNode (baseDir, agent) =
            let refs = Maybe.fromMaybe [] (extraAgents agent)
             in AgentConfigNode
                    { nodeFile = baseDir </> (Text.unpack (AgentsBase.slug agent) <> ".json")
                    , nodeConfig = agent
                    , nodeChildren = []
                    , nodeExtraRefs = map extraAgentSlug refs
                    , nodeExtraWith = Map.fromList [(r.extraAgentSlug, w) | r <- refs, Just w <- [r.extraAgentWith]]
                    , nodeExtraNarrowable = Map.fromList [(r.extraAgentSlug, n) | r <- refs, Just n <- [r.extraAgentNarrowable]]
                    , nodeTypedUrl = False
                    }
        -- The root wins over a helper with its slug.
        nodes = Map.fromList [(AgentsBase.slug (snd a), toNode a) | a <- helpers ++ [root]]
        graph = AgentConfigGraph nodes (Map.map (.nodeExtraRefs) nodes) rootSlug
    case validateReferences graph >> validateApiKeys props.apiKeys graph >> validateKeyParams props.processParams graph of
        Left errs -> pure $ Errors errs
        Right () -> do
            agentsResult <- createAgents props graph registry
            case agentsResult of
                Left errs -> pure $ Errors errs
                Right nodeMap -> do
                    toolErrors <- wireToolReferences props graph nodeMap
                    case NonEmpty.nonEmpty toolErrors of
                        Just errs -> mapM_ releaseAgentNode nodeMap >> pure (Errors errs)
                        Nothing -> case buildAgentTree graph nodeMap of
                            Left errs -> mapM_ releaseAgentNode nodeMap >> pure (Errors errs)
                            Right tree -> pure $ Initialized tree{osTreeRegistry = registry}

{- | Stop what loading a node (and its helpers) started: its MCP servers.
Each action runs once; releasing again does nothing. Sessions still using
the node lose those tools, so release it only once none does.
-}
releaseAgentNode :: OSAgentNode -> IO ()
releaseAgentNode node = do
    actions <- atomically $ swapTVar (osNodeRelease node) []
    sequence_ actions
    mapM_ releaseAgentNode (osNodeChildren node)

-- | Run an action with a loaded agent tree.
withAgentTree :: Props -> (LoadAgentResult -> IO a) -> IO a
withAgentTree props continue = do
    loadAgentTree props >>= continue
