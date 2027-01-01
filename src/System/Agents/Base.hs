{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module System.Agents.Base where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.UUID (UUID)
import qualified Data.UUID.V4 as UUID
import GHC.Generics (Generic)

import System.Agents.Tools.Activation (Activation)
import System.Agents.Tools.Bindings.Types (Binding, BindingValue)
import System.Agents.Tools.Params.Types (ParamName, ParameterDecl)
import System.Agents.Tools.EndpointPredicate (EndpointPredicate)
import System.Agents.Tools.PostgREST.Types (HttpMethod (..))
import System.Agents.Tools.Secrets (Secret)
import System.Agents.Tools.Skills.Types (SkillName, SkillSource)
import System.Agents.Session.Types (AsyncYieldStrategy, CallMode (..), Decorator, ExecutionMode, HelperReportMode (..), MailScope, ToolCallDisposition, WakeOnKind)

-- Import FileSandbox types for unified sandboxing
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import System.Agents.Budget.Types (BudgetConfig, RunLimits (..))
import System.Agents.SessionSandbox.Spec (HelperSandbox, SandboxSpec, ToolRuns)

-- Note: FileSandboxConfig is defined here to avoid circular dependencies
-- The full implementation is in System.Agents.FileSandbox

{- | Configuration for a file sandbox.
This is a simplified version; the full implementation is in FileSandbox module.
-}
data FileSandboxConfig = FileSandboxConfig
    { fsbPredicate :: PathPredicate
    -- ^ The predicate defining allowed file access
    , fsbMaxFileSize :: Maybe Integer
    -- ^ Maximum file size in bytes (Nothing = no limit)
    , fsbName :: Maybe Text
    -- ^ Optional human-readable name for the sandbox
    }
    deriving (Show, Ord, Eq, Generic)

instance FromJSON FileSandboxConfig
instance ToJSON FileSandboxConfig

-- | Default sandbox configuration (denies all access).
defaultFileSandboxConfig :: FileSandboxConfig
defaultFileSandboxConfig =
    FileSandboxConfig
        { fsbPredicate = AlwaysDeny
        , fsbMaxFileSize = Just (50 * 1024 * 1024) -- 50MB default
        , fsbName = Nothing
        }

{- | The file sandbox of a toolbox: either written in place, or the name of
one declared once in the agent's @fileSandboxes@ map.

JSON forms:

@
{"fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./src"}}   -- inline
{"ref": "project"}                                                      -- by name
@

A reference is replaced by the sandbox it names when the agent's toolboxes
are loaded ('resolveBuiltinToolboxSandboxes'); a name that is not declared is
a loading error.
-}
data FileSandboxSpec
    = InlineFileSandbox FileSandboxConfig
    | NamedFileSandbox Text
    deriving (Show, Ord, Eq, Generic)

instance ToJSON FileSandboxSpec where
    toJSON (InlineFileSandbox cfg) = toJSON cfg
    toJSON (NamedFileSandbox ref) = Aeson.object ["ref" .= ref]

instance FromJSON FileSandboxSpec where
    parseJSON = Aeson.withObject "FileSandboxSpec" $ \v ->
        case KeyMap.lookup "ref" v of
            Nothing -> InlineFileSandbox <$> parseJSON (Aeson.Object v)
            Just refValue
                | KeyMap.size v == 1 -> NamedFileSandbox <$> parseJSON refValue
                | otherwise ->
                    fail "a file sandbox is either {\"ref\": name} or an inline definition, not both"

{- | The sandbox a toolbox enforces: the inline one, or the given default when
the toolbox has none. A reference that was never resolved denies everything,
so that a toolbox initialized outside of the loader fails closed.
-}
effectiveFileSandbox :: FileSandboxConfig -> Maybe FileSandboxSpec -> FileSandboxConfig
effectiveFileSandbox def Nothing = def
effectiveFileSandbox _ (Just (InlineFileSandbox cfg)) = cfg
effectiveFileSandbox _ (Just (NamedFileSandbox ref)) =
    FileSandboxConfig
        { fsbPredicate = AlwaysDeny
        , fsbMaxFileSize = Just 0
        , fsbName = Just ("unresolved:" <> ref)
        }

{- | Replace a reference by the sandbox it names. The resolved sandbox takes
the reference as its @fsbName@ unless the definition sets one.
-}
resolveFileSandboxSpec :: Map Text FileSandboxConfig -> FileSandboxSpec -> Either Text FileSandboxSpec
resolveFileSandboxSpec _ spec@(InlineFileSandbox _) = Right spec
resolveFileSandboxSpec named (NamedFileSandbox ref) =
    case Map.lookup ref named of
        Just cfg -> Right (InlineFileSandbox cfg{fsbName = Just (fromMaybe ref (fsbName cfg))})
        Nothing ->
            Left $
                "unknown file sandbox '"
                    <> ref
                    <> "' (declared in fileSandboxes: "
                    <> (if Map.null named then "none" else Text.intercalate ", " (Map.keys named))
                    <> ")"

type AgentSlug = Text
type AgentAnnounce = Text

newtype AgentId = AgentId UUID
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

newAgentId :: IO AgentId
newAgentId =
    AgentId <$> UUID.nextRandom

-------------------------------------------------------------------------------
newtype ConversationId = ConversationId UUID
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

newConversationId :: IO ConversationId
newConversationId =
    ConversationId <$> UUID.nextRandom

-------------------------------------------------------------------------------
newtype StepId = StepId UUID
    deriving (Show, Ord, Eq, FromJSON, ToJSON)

newStepId :: IO StepId
newStepId =
    StepId <$> UUID.nextRandom

-------------------------------------------------------------------------------
-- Note: SessionId and TurnId are defined in System.Agents.Session.Types
-- to avoid circular dependencies between Session.Base and Tools.Context.
-- They are re-exported from Session.Base for convenience.
-------------------------------------------------------------------------------

{- | Reference to an additional agent outside the toolDirectory hierarchy

This enables agents to reference other agents explicitly, supporting
self-references and mutual recursion in the agent tree.
-}
data ExtraAgentRef
    = ExtraAgentRef
    { extraAgentSlug :: AgentSlug
    -- ^ The slug to use when referring to this agent
    , extraAgentPath :: FilePath
    -- ^ Path to the agent's JSON configuration file. Empty for an agent
    -- stored in a database, whose helpers are found by slug.
    , extraAgentWith :: Maybe (Map ParamName BindingValue)
    {- ^ Fills the referenced agent's parameters for every call made through
    this reference (@todos/tool-partial-application.md@, §7, Phase 5). Keys
    are the *child's* parameter names; values are resolved against the
    *calling* agent's 'ctxParams' at call time, lexically, so a message-scope
    value of the caller is passed like any other. Secrecy travels with the
    resolved value. The child's own process values and defaults still apply
    underneath.
    -}
    , extraAgentNarrowable :: Maybe Bool
    {- ^ Whether an ancestor above the agent that owns this reference may
    narrow this helper (or anything below it) via @describe_agent@ /
    @bindings@ on @prompt_agent_*@ (@todos/tool-partial-application.md@, §8,
    Phase 6). Default: the referring agent's @narrowableHelpers@, see
    'HelperNarrowing' for what each answer means, and an absent one.
    -}
    , extraAgentCallModes :: Maybe [CallMode]
    {- ^ @call-modes@ (@todos/helper-call-modes.md@ §2): what a call to this
    helper may mean, among @return@, @detached@ and @tail@. The first one
    is the default; with more than one, @prompt_agent_\<slug\>@ takes a
    @mode@ argument. Absent: the referring agent's @helperCallModes@, else
    @["return"]@. An empty list is refused.
    -}
    , extraAgentReport :: Maybe HelperReportMode
    {- ^ @report@ (§4.5): whether this helper, called @detached@, mails its
    parent each time one of its runs stops. Default @"final"@.
    -}
    , extraAgentSandbox :: Maybe HelperSandbox
    {- ^ @sandbox@ (@todos/session-sandbox.md@ §5.2): which session sandbox
    the helper's session uses when the caller has one. Default @"share"@.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

{- | The call modes of a helper: its reference's @call-modes@, else the
referring agent's @helperCallModes@, else @["return"]@. Never empty.
-}
resolveCallModes :: Maybe [CallMode] -> Maybe [CallMode] -> [CallMode]
resolveCallModes fromRef fromAgent = case (fromRef, fromAgent) of
    (Just modes@(_ : _), _) -> modes
    (_, Just modes@(_ : _)) -> modes
    _ -> [CallReturn]

{- | Whether a helper may be narrowed (@todos/tool-partial-application.md@,
§8, Phase 6), by the agent that calls it and by the ones further up.
-}
data HelperNarrowing
    = {- | Asked for (@true@): @prompt_agent_\<slug\>@ takes @bindings@, @with@
      and @as@, and the calling agent has @describe_agent@ and @derive_agent@.
      -}
      NarrowingOffered
    | {- | Nothing said, the default: the calling agent is offered none of
      these, and a call that passes one all the same is refused. A binding
      that an agent further up addressed at the helper, or below it, applies:
      that agent asked for narrowing, and dropping its binding would leave the
      helper with more than it meant to give.
      -}
      NarrowingNotOffered
    | {- | Switched off (@false@): as 'NarrowingNotOffered', and a binding
      from further up stops here as well. @describe_agent@ of an agent above
      shows only the helper's announce.
      -}
      NarrowingClosed
    deriving (Show, Eq)

{- | How a helper may be narrowed: as its reference's @narrowable@ says, else
as the referring agent's @narrowableHelpers@ does.
-}
resolveNarrowable :: Maybe Bool -> Maybe Bool -> HelperNarrowing
resolveNarrowable fromRef fromAgent = case fromRef <|> fromAgent of
    Just True -> NarrowingOffered
    Just False -> NarrowingClosed
    Nothing -> NarrowingNotOffered

{- | What one agent's reference to a helper says about calling it, as the
@prompt_agent_\<slug\>@ tool needs it.
-}
data HelperRef = HelperRef
    { hrWith :: Maybe (Map ParamName BindingValue)
    {- ^ The reference's @with@ (@todos/tool-partial-application.md@, §7).
    'Nothing' for a child reached through a toolDirectory.
    -}
    , hrNarrowable :: HelperNarrowing
    -- ^ Whether this helper may be narrowed (§8, Phase 6), see 'resolveNarrowable'.
    , hrCallModes :: [CallMode]
    -- ^ The allowed call modes, default first; never empty ('resolveCallModes').
    , hrReport :: HelperReportMode
    -- ^ Whether the helper, called detached, reports its run ends to its parent.
    , hrSandbox :: Maybe HelperSandbox
    -- ^ @sandbox@ (@todos/session-sandbox.md@ §5.2); 'Nothing' is @share@.
    }
    deriving (Show, Eq)

-- | A helper called the way every helper was before call modes: for its answer.
plainHelperRef :: Maybe (Map ParamName BindingValue) -> Bool -> HelperRef
plainHelperRef with narrowable = HelperRef with (resolveNarrowable (Just narrowable) Nothing) [CallReturn] ReportFinal Nothing

-- | How many live detached helpers one session may have, by default (§4.6).
defaultMaxDetachedHelpers :: Int
defaultMaxDetachedHelpers = 8

-- | How long a Lua script waits for a client's answer when 'luaToolboxMaxClientWaitSeconds' is not set.
defaultMaxClientWaitSeconds :: Int
defaultMaxClientWaitSeconds = 3600

-- | Custom JSON options for ExtraAgentRef to use hyphenated field names
extraAgentRefOptions :: Aeson.Options
extraAgentRefOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = kebabCase . dropPrefix "extraAgent"
        , Aeson.omitNothingFields = True
        }
  where
    -- Convert camelCase to kebab-case
    kebabCase [] = []
    kebabCase (c : cs) = toLower c : go cs
      where
        go [] = []
        go (x : xs)
            | x `elem` ['A' .. 'Z'] = '-' : toLower x : go xs
            | otherwise = x : go xs
    -- Drop the "extraAgent" prefix from field names
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

-- An empty path is left out: see 'FromJSON'.
instance ToJSON ExtraAgentRef where
    toJSON ref = case Aeson.genericToJSON extraAgentRefOptions ref of
        Aeson.Object o | null ref.extraAgentPath -> Aeson.Object (KeyMap.delete "path" o)
        value -> value
    toEncoding ref
        | null ref.extraAgentPath = Aeson.toEncoding (toJSON ref)
        | otherwise = Aeson.genericToEncoding extraAgentRefOptions ref

{- | @path@ may be absent, and is then empty: an agent stored in a database
names its helpers by slug alone (see "System.Agents.AgentStore"). An agent
file still needs it.
-}
instance FromJSON ExtraAgentRef where
    parseJSON = Aeson.withObject "ExtraAgentRef" $ \o -> do
        ref <-
            Aeson.genericParseJSON extraAgentRefOptions $
                Aeson.Object (KeyMap.insertWith (\_ given -> given) "path" (Aeson.String "") o)
        case extraAgentCallModes ref of
            Just [] -> fail "call-modes must list at least one of: return, detached, tail"
            _ -> pure ref

-------------------------------------------------------------------------------
-- Bash Toolbox Configuration
-------------------------------------------------------------------------------

{- | Configuration for a filesystem directory as a bash tool source.

Describes a directory containing executable bash tools that follow
the standard bash-tool protocol (describe|run).

Example configuration:

@
{
  "tag": "FileSystemDirectory",
  "contents": {
    "path": "./tools",
    "basenameFilter": null,
    "lifetime": "conversation",
    "activation": "always"
  }
}
@

The optional 'basenameFilter' field allows filtering tools by their
filename. If specified, only executables whose names contain the
filter string will be loaded.

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').

Relative paths start from the directory of the agent file
("System.Agents.AgentTree.ToolPaths").
-}
data FileSystemDirectoryDescription
    = FileSystemDirectoryDescription
    { fsDirRoot :: Maybe FilePath
    -- ^ Root path, this field is here to support legacy tools definitions
    , fsDirPath :: FilePath
    -- ^ Path to the directory containing bash tools
    , fsDirBasenameFilter :: Maybe Text
    -- ^ Optional filter for tool filenames (e.g., ".sh" to load only .sh files)
    , fsDirActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , fsDirBindings :: Maybe [Binding]
    , fsDirRuns :: Maybe ToolRuns
    {- ^ @runs@ (@todos/session-sandbox.md@ §9): @"host"@ keeps these tools
    on the host in a session with a sandbox.
    -}
    -- ^ Optional partial application of tool arguments (see @todos/tool-partial-application.md@)
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for FileSystemDirectoryDescription
fsDirOptions :: Aeson.Options
fsDirOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = runsKey . dropPrefix "fsDir"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON FileSystemDirectoryDescription where
    toJSON = Aeson.genericToJSON fsDirOptions
    toEncoding = Aeson.genericToEncoding fsDirOptions

instance FromJSON FileSystemDirectoryDescription where
    parseJSON = Aeson.genericParseJSON fsDirOptions

{- | Configuration for a single tool executable.

Describes a single executable file to be loaded as a bash tool.
This is useful when you want to add a specific tool without loading
an entire directory.

Example configuration:

@
{
  "tag": "SingleTool",
  "contents": {
    "path": "/path/to/my-tool.sh",
    "lifetime": "conversation",
    "activation": "always"
  }
}
@

Relative paths start from the directory of the agent file
("System.Agents.AgentTree.ToolPaths").
-}
data SingleToolDescription = SingleToolDescription
    { singleToolPath :: FilePath
    -- ^ Path to the single executable tool
    , singleToolActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , singleToolBindings :: Maybe [Binding]
    , singleToolRuns :: Maybe ToolRuns
    -- ^ @runs@, as for 'fsDirRuns'.
    -- ^ Optional partial application of tool arguments (see @todos/tool-partial-application.md@)
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for SingleToolDescription
singleToolOptions :: Aeson.Options
singleToolOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = runsKey . dropPrefix "singleTool"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON SingleToolDescription where
    toJSON = Aeson.genericToJSON singleToolOptions
    toEncoding = Aeson.genericToEncoding singleToolOptions

instance FromJSON SingleToolDescription where
    parseJSON = Aeson.genericParseJSON singleToolOptions

{- | A capability served by an ordered list of bash tool binaries, its
backends (@todos/bash-tools-v2.md@ §1.5). The model sees one tool, named
after the capability (@bash_<capability>@); the binary serving it, the
/active backend/, is the first backend whose @check@ probe is @ok@, else the
first one that cannot be checked (@unverified@), else none.

Example configuration:

@
{
  "tag": "Capability",
  "contents": {
    "capability": "web_read",
    "backends": ["tools/web/read-jina", "tools/web/read-curl"],
    "required": true
  }
}
@

Every backend must be a single-command tool (no @commands@), not a
@service@, and declare the same @args@ (names, types and arity). A backend
is named by its file name (@read-jina@), which is what the operator's
@--backend web_read=read-curl@ and the tool results refer to.

Relative paths start from the directory of the agent file
("System.Agents.AgentTree.ToolPaths").
-}
data CapabilityDescription = CapabilityDescription
    { capName :: Text
    -- ^ The capability, which is also the tool's slug (@[a-zA-Z0-9_-]+@).
    , capBackends :: [FilePath]
    -- ^ The tool binaries that can serve it, preferred first.
    , capRequired :: Maybe Bool
    {- ^ Whether the agent fails to load when no backend is active (default
    'True'); an optional capability is omitted with a warning instead.
    -}
    , capActivation :: Maybe Activation
    , capBindings :: Maybe [Binding]
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON CapabilityDescription where
    toJSON c =
        Aeson.object $
            [ "capability" .= capName c
            , "backends" .= capBackends c
            ]
                <> maybe [] (\r -> ["required" .= r]) (capRequired c)
                <> maybe [] (\a -> ["activation" .= a]) (capActivation c)
                <> maybe [] (\b -> ["bindings" .= b]) (capBindings c)

instance FromJSON CapabilityDescription where
    parseJSON = Aeson.withObject "CapabilityDescription" $ \v ->
        CapabilityDescription
            <$> v .: "capability"
            <*> v .: "backends"
            <*> v .:? "required"
            <*> v .:? "activation"
            <*> v .:? "bindings"

-- | Whether a capability must have an active backend for its agent to load.
capabilityIsRequired :: CapabilityDescription -> Bool
capabilityIsRequired c = fromMaybe True (capRequired c)

{- | Wrapper type for bash toolbox descriptions with tag-based JSON serialization.

This is a tagged union type that allows extensible bash toolbox types.
New bash toolbox types can be added in the future without breaking
existing configurations.

Example configuration:

@
{
  "bashToolboxes": [
    {"tag": "FileSystemDirectory", "contents": {"Path": "./tools", "BasenameFilter": null}},
    {"tag": "FileSystemDirectory", "contents": {"Path": "./extra-tools", "BasenameFilter": ".sh"}},
    {"tag": "SingleTool", "contents": {"Path": "/path/to/special-tool.sh"}}
  ]
}
@

The old 'tools' key (singular directory path) is still supported for
backward compatibility. If both 'tools' and 'bashToolboxes' are specified,
both will be used.

Relative paths start from the directory of the agent file
("System.Agents.AgentTree.ToolPaths").
-}
data BashToolboxDescription
    = FileSystemDirectory FileSystemDirectoryDescription
    | SingleTool SingleToolDescription
    | -- | One tool served by the first working of several binaries (@todos/bash-tools-v2.md@ §1.5).
      Capability CapabilityDescription
    deriving (Show, Ord, Eq, Generic)

instance ToJSON BashToolboxDescription where
    toJSON (FileSystemDirectory val) =
        Aeson.object
            [ "tag" .= ("FileSystemDirectory" :: Text)
            , "contents" .= val
            ]
    toJSON (SingleTool val) =
        Aeson.object
            [ "tag" .= ("SingleTool" :: Text)
            , "contents" .= val
            ]
    toJSON (Capability val) =
        Aeson.object
            [ "tag" .= ("Capability" :: Text)
            , "contents" .= val
            ]

instance FromJSON BashToolboxDescription where
    parseJSON = Aeson.withObject "BashToolboxDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "FileSystemDirectory" ->
                FileSystemDirectory <$> v .: "contents"
            "SingleTool" ->
                SingleTool <$> v .: "contents"
            "Capability" ->
                Capability <$> v .: "contents"
            _ -> fail "expecting 'FileSystemDirectory', 'SingleTool' or 'Capability' tag"

-------------------------------------------------------------------------------
-- OpenAPI Toolbox Configuration
-------------------------------------------------------------------------------

{- | Configuration for an OpenAPI toolbox.

This describes an OpenAPI specification to load as a toolbox.
The toolbox will fetch the spec from 'openApiSpecUrl' and make
all operations available as tools to the agent.

The spec URL can be either:
* An HTTP/HTTPS URL (e.g., "https://api.example.com/openapi.json")
* A file URL (e.g., "file:///path/to/openapi.json")

Example configuration:

@
{
  "tag": "OpenAPIServer",
  "contents": {
    "specUrl": "https://api.example.com/openapi.json",
    "baseUrl": "https://api.example.com",
    "headers": {"X-API-Version": "v1"},
    "token": "${API_TOKEN}",
    "filter": {"tag": "PathPrefix", "contents": "/api/v1"},
    "lifetime": "conversation",
    "activation": "always",
    "secrets": [
      {
        "source": {"tag": "EnvVar", "contents": "API_KEY"},
        "decoder": {"tag": "Clear", "contents": true},
        "serializer": {"tag": "Header", "contents": ["X-API-Key", null]}
      }
    ]
  }
}
@

The 'secrets' field allows flexible secret management with support for
multiple sources (environment variables, files, commands), encodings
(Base64, hex), and serialization locations (headers, query string).

The optional 'filter' field allows restricting which endpoints are
exposed as tools. See 'EndpointPredicate' for the available filter
predicates. If no filter is specified, all endpoints are included.

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').
-}
data OpenAPIServerDescription
    = OpenAPIServerDescription
    { openApiSpecUrl :: Text
    -- ^ URL to fetch the OpenAPI specification from (can be http/https or file://)
    , openApiBaseUrl :: Text
    -- ^ Base URL for API calls (can be different from spec URL)
    , openApiHeaders :: Maybe (Map Text Text)
    -- ^ Optional static headers to include in all requests
    , openApiToken :: Maybe Text
    -- ^ Optional Bearer token for authentication (legacy, prefer using 'secrets')
    , openApiFilter :: Maybe EndpointPredicate
    -- ^ Optional filter to restrict which endpoints are exposed as tools
    , openApiSecrets :: Maybe [Secret]
    -- ^ Optional list of secrets to resolve and include in requests
    , openApiActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , openApiBindings :: Maybe [Binding]
    -- ^ Optional partial application of tool arguments (see @todos/tool-partial-application.md@)
    }
    deriving (Show, Ord, Eq, Generic)

{- | Custom JSON options for OpenAPIServerDescription to use camelCase field names
(matching the existing Agent JSON style)
-}
openApiServerOptions :: Aeson.Options
openApiServerOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "openApi"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON OpenAPIServerDescription where
    toJSON = Aeson.genericToJSON openApiServerOptions
    toEncoding = Aeson.genericToEncoding openApiServerOptions

instance FromJSON OpenAPIServerDescription where
    parseJSON = Aeson.genericParseJSON openApiServerOptions

{- | Reference to an OpenAPI server configuration stored on disk.

This allows the entire OpenAPI server configuration to be stored in a file
rather than embedded directly in the agent configuration. The file should
contain a JSON object matching the 'OpenAPIServerDescription' structure.

Example configuration:

@
{
  "tag": "OpenAPIServerOnDisk",
  "contents": "/path/to/openapi-config.json"
}
@

The referenced file should contain:

@
{
  "specUrl": "https://api.example.com/openapi.json",
  "baseUrl": "https://api.example.com",
  "headers": {"X-API-Version": "v1"},
  "token": "${API_TOKEN}",
  "filter": {"tag": "PathPrefix", "contents": "/api/v1"},
  "lifetime": "conversation",
  "activation": "always",
  "secrets": []
}
@
-}
newtype OpenAPIServerOnDisk = OpenAPIServerOnDisk
    { openApiConfigPath :: FilePath
    -- ^ Path to the JSON file containing the OpenAPI server configuration
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON OpenAPIServerOnDisk where
    toJSON (OpenAPIServerOnDisk path) = Aeson.toJSON path

instance FromJSON OpenAPIServerOnDisk where
    parseJSON v = OpenAPIServerOnDisk <$> Aeson.parseJSON v

{- | Wrapper type for JSON serialization with tag.
Similar to McpServerDescription, this allows extensible toolbox types.
-}
data OpenAPIToolboxDescription
    = OpenAPIServer OpenAPIServerDescription
    | OpenAPIServerOnDiskDescription OpenAPIServerOnDisk
    deriving (Show, Ord, Eq, Generic)

instance ToJSON OpenAPIToolboxDescription where
    toJSON (OpenAPIServer val) =
        Aeson.object
            [ "tag" .= ("OpenAPIServer" :: Text)
            , "contents" .= val
            ]
    toJSON (OpenAPIServerOnDiskDescription val) =
        Aeson.object
            [ "tag" .= ("OpenAPIServerOnDisk" :: Text)
            , "contents" .= val
            ]

instance FromJSON OpenAPIToolboxDescription where
    parseJSON = Aeson.withObject "OpenAPIToolboxDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "OpenAPIServer" ->
                OpenAPIServer <$> v .: "contents"
            "OpenAPIServerOnDisk" ->
                OpenAPIServerOnDiskDescription <$> v .: "contents"
            _ -> fail "expecting 'OpenAPIServer' or 'OpenAPIServerOnDisk' tag"

-------------------------------------------------------------------------------
-- PostgREST Toolbox Configuration
-------------------------------------------------------------------------------

{- | Configuration for a PostgREST toolbox.

This describes a PostgREST API to load as a toolbox.
PostgREST exposes PostgreSQL databases as REST APIs and provides
an OpenAPI/Swagger spec at the root endpoint.

The spec URL can be either:
* An HTTP/HTTPS URL (e.g., "http://localhost:3000/")
* A file URL (e.g., "file:///path/to/postgrest-spec.json")

By default, only read-only methods (GET, HEAD, OPTIONS) are exposed
for safety. Use 'allowedMethods' to enable write operations.

Example configuration:

@
{
  "tag": "PostgRESTServer",
  "contents": {
    "specUrl": "http://localhost:3000/",
    "baseUrl": "http://localhost:3000",
    "headers": {"Accept-Profile": "myschema"},
    "token": "${POSTGREST_TOKEN}",
    "allowedMethods": ["GET", "POST", "PATCH"],
    "filter": {"tag": "PathPrefix", "contents": "/public"},
    "lifetime": "conversation",
    "activation": "always",
    "secrets": [
      {
        "source": {"tag": "FileSystem", "contents": "/run/secrets/jwt_token"},
        "decoder": {"tag": "Clear", "contents": true},
        "serializer": {"tag": "Header", "contents": ["Authorization", "Bearer {{secret}}"]}
      }
    ]
  }
}
@

The 'secrets' field allows flexible secret management with support for
multiple sources (environment variables, files, commands), encodings
(Base64, hex), and serialization locations (headers, query string).

The optional 'filter' field allows restricting which tables are
exposed as tools. See 'EndpointPredicate' for the available filter
predicates. If no filter is specified, all tables are included.

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').
-}
data PostgRESTServerDescription
    = PostgRESTServerDescription
    { postgrestSpecUrl :: Text
    {- ^ URL to fetch the PostgREST OpenAPI specification from
    (usually the root endpoint, e.g., "http://localhost:3000/")
    -}
    , postgrestBaseUrl :: Text
    -- ^ Base URL for API calls (can be different from spec URL)
    , postgrestHeaders :: Maybe (Map Text Text)
    {- ^ Optional static headers to include in all requests
    (e.g., for schema selection via Accept-Profile)
    -}
    , postgrestToken :: Maybe Text
    -- ^ Optional Bearer token for JWT authentication (legacy, prefer using 'secrets')
    , postgrestAllowedMethods :: Maybe [HttpMethod]
    {- ^ Optional list of HTTP methods to expose as tools.
    Default: read-only methods [GET, HEAD, OPTIONS] for safety.
    To enable full CRUD: ["GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS"]
    -}
    , postgrestFilter :: Maybe EndpointPredicate
    -- ^ Optional filter to restrict which tables/endpoints are exposed as tools
    , postgrestSecrets :: Maybe [Secret]
    -- ^ Optional list of secrets to resolve and include in requests
    , postgrestActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , postgrestBindings :: Maybe [Binding]
    -- ^ Optional partial application of tool arguments (see @todos/tool-partial-application.md@)
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for PostgRESTServerDescription to use camelCase field names
postgrestServerOptions :: Aeson.Options
postgrestServerOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "postgrest"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON PostgRESTServerDescription where
    toJSON = Aeson.genericToJSON postgrestServerOptions
    toEncoding = Aeson.genericToEncoding postgrestServerOptions

instance FromJSON PostgRESTServerDescription where
    parseJSON = Aeson.genericParseJSON postgrestServerOptions

{- | Reference to a PostgREST server configuration stored on disk.

This allows the entire PostgREST server configuration to be stored in a file
rather than embedded directly in the agent configuration. The file should
contain a JSON object matching the 'PostgRESTServerDescription' structure.

Example configuration:

@
{
  "tag": "PostgRESTServerOnDisk",
  "contents": "/path/to/postgrest-config.json"
}
@

The referenced file should contain:

@
{
  "specUrl": "http://localhost:3000/",
  "baseUrl": "http://localhost:3000",
  "headers": {"Accept-Profile": "myschema"},
  "token": "${POSTGREST_TOKEN}",
  "allowedMethods": ["GET", "POST", "PATCH"],
  "filter": {"tag": "Not", "contents": {"tag": "PathContains", "contents": "_internal"}},
  "lifetime": "conversation",
  "activation": "always",
  "secrets": []
}
@
-}
newtype PostgRESTServerOnDisk = PostgRESTServerOnDisk
    { postgrestConfigPath :: FilePath
    -- ^ Path to the JSON file containing the PostgREST server configuration
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON PostgRESTServerOnDisk where
    toJSON (PostgRESTServerOnDisk path) = Aeson.toJSON path

instance FromJSON PostgRESTServerOnDisk where
    parseJSON v = PostgRESTServerOnDisk <$> Aeson.parseJSON v

{- | Wrapper type for JSON serialization with tag.
Similar to OpenAPIToolboxDescription, this allows extensible toolbox types.
-}
data PostgRESTToolboxDescription
    = PostgRESTServer PostgRESTServerDescription
    | PostgRESTServerOnDiskDescription PostgRESTServerOnDisk
    deriving (Show, Ord, Eq, Generic)

instance ToJSON PostgRESTToolboxDescription where
    toJSON (PostgRESTServer val) =
        Aeson.object
            [ "tag" .= ("PostgRESTServer" :: Text)
            , "contents" .= val
            ]
    toJSON (PostgRESTServerOnDiskDescription val) =
        Aeson.object
            [ "tag" .= ("PostgRESTServerOnDisk" :: Text)
            , "contents" .= val
            ]

instance FromJSON PostgRESTToolboxDescription where
    parseJSON = Aeson.withObject "PostgRESTToolboxDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "PostgRESTServer" ->
                PostgRESTServer <$> v .: "contents"
            "PostgRESTServerOnDisk" ->
                PostgRESTServerOnDiskDescription <$> v .: "contents"
            _ -> fail "expecting 'PostgRESTServer' or 'PostgRESTServerOnDisk' tag"

-------------------------------------------------------------------------------
-- Builtin Toolbox Configuration
-------------------------------------------------------------------------------

{- | Sharing scope for versioned SQLite databases.

Controls at what granularity the "current head" (latest written snapshot) is shared:
* 'SharingGlobal': One persistent chain shared across all conversations — never resets
* 'SharingConversation': One chain per conversation — resets to basePath each new session
* 'SharingTurn': One chain per turn — resets to basePath each new turn
* 'SharingToolCall': Fully isolated per tool call — always starts from basePath, no chaining
-}
data SqliteSharing
    = SharingGlobal
    | SharingConversation
    | SharingTurn
    | SharingToolCall
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SqliteSharing where
    toJSON SharingGlobal       = Aeson.String "global"
    toJSON SharingConversation = Aeson.String "conversation"
    toJSON SharingTurn         = Aeson.String "turn"
    toJSON SharingToolCall     = Aeson.String "tool-call"

instance FromJSON SqliteSharing where
    parseJSON = Aeson.withText "SqliteSharing" $ \txt ->
        case txt of
            "global"       -> return SharingGlobal
            "conversation" -> return SharingConversation
            "turn"         -> return SharingTurn
            "tool-call"    -> return SharingToolCall
            other -> fail $ "Invalid SqliteSharing: " ++ Text.unpack other ++ ". Expected 'global', 'conversation', 'turn', or 'tool-call'."

{- | Version handle for restoration (serializable to JSON).

A version handle uniquely identifies a specific database state that
can be restored in subsequent tool calls. This enables LLMs to:
* Branch from specific database states
* Rollback to previous states
* Reference immutable snapshots
-}
data SqliteVersionHandle = SqliteVersionHandle
    { vhSessionId :: !Text
    -- ^ Session UUID as text
    , vhTurnId :: !Text
    -- ^ Turn UUID as text
    , vhToolCallIndex :: !Int
    -- ^ Index within turn (0, 1, 2...)
    , vhToolboxName :: !Text
    -- ^ Toolbox identifier
    , vhTimestamp :: !Text
    -- ^ ISO8601 timestamp for debugging
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SqliteVersionHandle where
    toJSON h = Aeson.object
        [ "session_id"       .= vhSessionId h
        , "turn_id"          .= vhTurnId h
        , "tool_call_index"  .= vhToolCallIndex h
        , "toolbox_name"     .= vhToolboxName h
        , "timestamp"        .= vhTimestamp h
        ]

instance FromJSON SqliteVersionHandle where
    parseJSON = Aeson.withObject "SqliteVersionHandle" $ \v ->
        SqliteVersionHandle
            <$> v .:  "session_id"
            <*> v .:  "turn_id"
            <*> v .:  "tool_call_index"
            <*> v .:  "toolbox_name"
            <*> (v .:? "timestamp" Aeson..!= "")

{- | Enhanced SQLite versioning configuration.

Replaces the old 'SqliteAccessMode' with hierarchical versioning support.

* 'SqliteReadOnly': Direct read-only access, no versioning - only what reads runs
* 'SqliteReadWrite': Direct read-write access, no versioning - all queries allowed
* 'SqliteVersioned': Versioned with hierarchical storage and restoration capabilities
-}
data SqliteVersioningConfig
    = -- | Direct read-only access - only what reads runs; the file has to exist
      SqliteReadOnly !FilePath
    | -- | Direct read-write access - all queries allowed
      SqliteReadWrite !FilePath
    | SqliteVersioned
        { vSharing :: !SqliteSharing
        -- ^ Sharing scope — determines when the write chain resets to basePath
        , vStorageRoot :: !(Maybe FilePath)
        -- ^ Optional custom storage root. Default: ~/.agents/sqlite-versions (or XDG equivalent)
        , vBasePath :: !FilePath
        -- ^ Template/source database path - the original database to copy from
        , vRetention :: !SqliteRetention
        -- ^ Which snapshots to keep; 'keepAllSnapshots' (the default) never deletes any
        }
    deriving (Show, Eq, Ord, Generic)

{- | Retention policy for the snapshots of a 'SqliteVersioned' toolbox.

Every write of a versioned toolbox copies the whole database into a new
snapshot. With a limit set, the toolbox deletes, after each write, the
snapshots of this toolbox (across all sessions under the storage root) that
fall outside it:

* 'retentionMaxSnapshots': keep at most this many, the most recent ones
* 'retentionMaxAgeDays': drop those whose file is older than this many days

A snapshot that is the current head of a sharing scope, or the one just
written, is never deleted, so the count can exceed the limit by the number of
live heads. Both 'Nothing' ('keepAllSnapshots', the default) keeps every
snapshot. A deleted snapshot's version handle no longer resolves.

JSON: @{"maxSnapshots": 100, "maxAgeDays": 30}@, both optional.
-}
data SqliteRetention = SqliteRetention
    { retentionMaxSnapshots :: !(Maybe Int)
    , retentionMaxAgeDays :: !(Maybe Double)
    }
    deriving (Show, Eq, Ord, Generic)

-- | Keep every snapshot (no pruning).
keepAllSnapshots :: SqliteRetention
keepAllSnapshots = SqliteRetention Nothing Nothing

instance ToJSON SqliteRetention where
    toJSON (SqliteRetention mCount mAge) =
        Aeson.object $
            ["maxSnapshots" .= n | Just n <- [mCount]]
                ++ ["maxAgeDays" .= d | Just d <- [mAge]]

instance FromJSON SqliteRetention where
    parseJSON = Aeson.withObject "SqliteRetention" $ \v -> do
        mCount <- v .:? "maxSnapshots"
        mAge <- v .:? "maxAgeDays"
        case mCount of
            Just n | n < (1 :: Int) -> fail "SqliteRetention: maxSnapshots must be at least 1"
            _ -> pure ()
        case mAge of
            Just d | not (d > (0 :: Double)) -> fail "SqliteRetention: maxAgeDays must be positive"
            _ -> pure ()
        pure (SqliteRetention mCount mAge)

instance ToJSON SqliteVersioningConfig where
    toJSON (SqliteReadOnly path) = Aeson.object ["tag" .= ("SqliteReadOnly" :: Text), "path" .= path]
    toJSON (SqliteReadWrite path) = Aeson.object ["tag" .= ("SqliteReadWrite" :: Text), "path" .= path]
    toJSON (SqliteVersioned sharing mRoot base retention) =
        Aeson.object $
            [ "tag" .= ("SqliteVersioned" :: Text)
            , "shared" .= sharing
            , "storageRoot" .= mRoot
            , "basePath" .= base
            ]
                ++ ["retention" .= retention | retention /= keepAllSnapshots]

instance FromJSON SqliteVersioningConfig where
    parseJSON = Aeson.withObject "SqliteVersioningConfig" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "SqliteReadOnly"     -> SqliteReadOnly  <$> v .: "path"
            "SqliteReadWrite"    -> SqliteReadWrite <$> v .: "path"
            "SqliteNoVersioning" -> SqliteReadWrite <$> v .: "path"
            "SqliteVersioned"    ->
                SqliteVersioned
                    <$> v .: "shared"
                    <*> v .:? "storageRoot"
                    <*> v .: "basePath"
                    <*> (v .:? "retention" .!= keepAllSnapshots)
            other -> fail $ "Unknown SqliteVersioningConfig tag: " ++ Text.unpack other

{- | Configuration for a SQLite builtin toolbox.

This describes a SQLite database to load as a builtin toolbox.
The toolbox provides tools for querying and optionally modifying
the SQLite database with optional hierarchical versioning.

Example configuration (versioned with conversation lifetime):

@
{
  "tag": "SqliteToolbox",
  "contents": {
    "Name": "memory",
    "Description": "a set of memories",
    "Versioning": {
      "tag": "SqliteVersioned",
      "shared": "conversation",
      "storageRoot": null,
      "basePath": "/path/to/memories.sqlite",
      "retention": {"maxSnapshots": 100, "maxAgeDays": 30}
    },
    "Activation": "always"
  }
}
@

Example configuration (read-only direct access):

@
{
  "tag": "SqliteToolbox",
  "contents": {
    "Name": "analytics",
    "Description": "Analytics database",
    "Versioning": {
      "tag": "SqliteReadOnly",
      "path": "/path/to/analytics.sqlite"
    },
    "Activation": "always"
  }
}
@

Migration from old 'access' field:
- "access": "read-only" -> SqliteReadOnly with path
- "access": "read-write" -> SqliteReadWrite with path
- "access": "snapshot" -> SqliteVersioned with LifetimeConversation

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').
-}
data SqliteToolboxDescription = SqliteToolboxDescription
    { sqliteToolboxName :: !Text
    -- ^ Unique name for this toolbox instance (used as tool prefix)
    , sqliteToolboxDescription :: !Text
    -- ^ Human-readable description of the database contents/purpose
    , sqliteToolboxVersioning :: !SqliteVersioningConfig
    -- ^ Versioning configuration - replaces the old 'sqliteToolboxAccess' field
    , sqliteToolboxActivation :: !(Maybe Activation)
    -- ^ Optional activation mode (default: AlwaysActivated)
    }
    deriving (Show, Eq, Ord, Generic)

-- | Custom JSON options for SqliteToolboxDescription to use camelCase field names
sqliteToolboxOptions :: Aeson.Options
sqliteToolboxOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "sqliteToolbox"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON SqliteToolboxDescription where
    toJSON = Aeson.genericToJSON sqliteToolboxOptions
    toEncoding = Aeson.genericToEncoding sqliteToolboxOptions

instance FromJSON SqliteToolboxDescription where
    parseJSON = Aeson.genericParseJSON sqliteToolboxOptions

-------------------------------------------------------------------------------
-- System Toolbox Configuration
-------------------------------------------------------------------------------

{- | Enumeration of available system information capabilities.

Each capability represents a category of system information that
can be exposed to agents through the system toolbox.
-}
data SystemToolCapability
    = -- | Current date/time information
      SystemToolDate
    | -- | OS name and version
      SystemToolOperatingSystem
    | -- | Environment variables (with optional filtering)
      SystemToolEnvVars
    | -- | Current user information
      SystemToolRunningUser
    | -- | Machine hostname
      SystemToolHostname
    | -- | Current working directory
      SystemToolWorkingDirectory
    | -- | Process ID and other process information
      SystemToolProcessInfo
    | -- | System uptime
      SystemToolUptime
    | -- | Attach a file to the conversation
      SystemToolAttachFile
    | -- | List accessible sessions
      SystemToolListSessions
    | -- | Full-text search across sessions
      SystemToolSearchSessions
    | -- | Read session content
      SystemToolReadSession
    | -- | Get session statistics
      SystemToolGetSessionStats
    | -- | List directory contents with metadata
      SystemToolListDirectory
    | -- | Execute an arbitrary shell command (optionally filtered by a
      -- configured approval command)
      SystemToolExecuteCommand
    | -- | Query the status of a running or completed async tool call
      SystemToolGetToolCallStatus
    | -- | List async tool calls that are still running
      SystemToolListRunningToolCalls
    | -- | Cancel a running async tool call
      SystemToolCancelToolCall
    | -- | Block until a named call is final, any call is final, mail
      -- arrives, or a timeout elapses (@todos/session-mailbox.md@ §3)
      SystemToolWait
    | -- | Send agent-to-agent mail to another session by id
      -- (@todos/session-mailbox.md@ §5, Phase 4)
      SystemToolSendMessage
    | -- | Send mail to the child session of a running sub-agent call,
      -- addressed by the call's id (@todos/session-mailbox.md@ §3)
      SystemToolSendToToolCall
    | -- | Start one of this agent's own helpers running as a detached
      -- child session (@todos/session-mailbox.md@ §5, Phase 4)
      SystemToolSpawnSession
    | -- | Watch another session's events, forwarded as mail
      -- (@todos/session-mailbox.md@ §7, Phase 6)
      SystemToolWatchSession
    | -- | Stop a previously registered watch (@todos/session-mailbox.md@ §7, Phase 6)
      SystemToolUnwatchSession
    | -- | Replace the session's conversation by a summary the model writes
      -- (@todos/helper-call-modes.md@ §6)
      SystemToolCompact
    | -- | The session's sandbox: its status, or a snapshot with a label
      -- (@todos/session-sandbox.md@ §10)
      SystemToolSandbox
    | -- | The session's budget, amounts only (@todos/buckette-integration.md@ §9)
      SystemToolBudget
    | -- | Present a file to the user in the turn: the tool @show_file@
      -- (the web UI renders it; the model gets a short line, not the bytes)
      SystemToolShowFile
    deriving (Show, Ord, Eq, Generic)

-- | Serialize SystemToolCapability as kebab-case strings.
instance ToJSON SystemToolCapability where
    toJSON SystemToolDate = Aeson.String "date"
    toJSON SystemToolOperatingSystem = Aeson.String "operating-system"
    toJSON SystemToolEnvVars = Aeson.String "env-vars"
    toJSON SystemToolRunningUser = Aeson.String "running-user"
    toJSON SystemToolHostname = Aeson.String "hostname"
    toJSON SystemToolWorkingDirectory = Aeson.String "working-directory"
    toJSON SystemToolProcessInfo = Aeson.String "process-info"
    toJSON SystemToolUptime = Aeson.String "uptime"
    toJSON SystemToolAttachFile = Aeson.String "attach-file"
    toJSON SystemToolListSessions = Aeson.String "list-sessions"
    toJSON SystemToolSearchSessions = Aeson.String "search-sessions"
    toJSON SystemToolReadSession = Aeson.String "read-session"
    toJSON SystemToolGetSessionStats = Aeson.String "get-session-stats"
    toJSON SystemToolListDirectory = Aeson.String "list-directory"
    toJSON SystemToolExecuteCommand = Aeson.String "execute-command"
    toJSON SystemToolGetToolCallStatus = Aeson.String "get-tool-call-status"
    toJSON SystemToolListRunningToolCalls = Aeson.String "list-running-tool-calls"
    toJSON SystemToolCancelToolCall = Aeson.String "cancel-tool-call"
    toJSON SystemToolWait = Aeson.String "wait"
    toJSON SystemToolSendMessage = Aeson.String "send-message"
    toJSON SystemToolSendToToolCall = Aeson.String "send-to-tool-call"
    toJSON SystemToolSpawnSession = Aeson.String "spawn-session"
    toJSON SystemToolWatchSession = Aeson.String "watch-session"
    toJSON SystemToolUnwatchSession = Aeson.String "unwatch-session"
    toJSON SystemToolCompact = Aeson.String "compact"
    toJSON SystemToolSandbox = Aeson.String "sandbox"
    toJSON SystemToolBudget = Aeson.String "budget"
    toJSON SystemToolShowFile = Aeson.String "show-file"

-- | Parse SystemToolCapability from kebab-case strings.
instance FromJSON SystemToolCapability where
    parseJSON = Aeson.withText "SystemToolCapability" $ \txt ->
        case txt of
            "date" -> return SystemToolDate
            "operating-system" -> return SystemToolOperatingSystem
            "env-vars" -> return SystemToolEnvVars
            "running-user" -> return SystemToolRunningUser
            "hostname" -> return SystemToolHostname
            "working-directory" -> return SystemToolWorkingDirectory
            "process-info" -> return SystemToolProcessInfo
            "uptime" -> return SystemToolUptime
            "attach-file" -> return SystemToolAttachFile
            "list-sessions" -> return SystemToolListSessions
            "search-sessions" -> return SystemToolSearchSessions
            "read-session" -> return SystemToolReadSession
            "get-session-stats" -> return SystemToolGetSessionStats
            "list-directory" -> return SystemToolListDirectory
            "execute-command" -> return SystemToolExecuteCommand
            "get-tool-call-status" -> return SystemToolGetToolCallStatus
            "list-running-tool-calls" -> return SystemToolListRunningToolCalls
            "cancel-tool-call" -> return SystemToolCancelToolCall
            "wait" -> return SystemToolWait
            "send-message" -> return SystemToolSendMessage
            "send-to-tool-call" -> return SystemToolSendToToolCall
            "spawn-session" -> return SystemToolSpawnSession
            "watch-session" -> return SystemToolWatchSession
            "unwatch-session" -> return SystemToolUnwatchSession
            "compact" -> return SystemToolCompact
            "sandbox" -> return SystemToolSandbox
            "budget" -> return SystemToolBudget
            "show-file" -> return SystemToolShowFile
            other -> fail $ "Invalid SystemToolCapability: " ++ Text.unpack other ++ ". Expected one of: date, operating-system, env-vars, running-user, hostname, working-directory, process-info, uptime, attach-file, list-sessions, search-sessions, read-session, get-session-stats, list-directory, execute-command, get-tool-call-status, list-running-tool-calls, cancel-tool-call, wait, send-message, send-to-tool-call, spawn-session, watch-session, unwatch-session, compact, sandbox, budget, show-file."

{- | Scope of accessible sessions for session introspection capabilities.

Controls which sessions can be accessed when using session introspection
capabilities like 'list-sessions', 'search-sessions', 'read-session', etc.
-}
data SessionIntrospectionScope
    = {- | The sessions the asking one comes from, at any distance: those it
      was forked from, and those that called it as a helper
      -}
      ScopeParentsOnly
    | -- | The sessions that come from the asking one, in the same two ways
      ScopeChildrenOnly
    | -- | Parents + current + children (default scope)
      ScopeSubtree
    | -- | All sessions of the store, of any owner (requires explicit opt-in)
      ScopeAll
    deriving (Show, Ord, Eq, Generic)

-- | Serialize SessionIntrospectionScope as kebab-case strings.
instance ToJSON SessionIntrospectionScope where
    toJSON ScopeParentsOnly = Aeson.String "parents-only"
    toJSON ScopeChildrenOnly = Aeson.String "children-only"
    toJSON ScopeSubtree = Aeson.String "subtree"
    toJSON ScopeAll = Aeson.String "all"

-- | Parse SessionIntrospectionScope from kebab-case strings.
instance FromJSON SessionIntrospectionScope where
    parseJSON = Aeson.withText "SessionIntrospectionScope" $ \txt ->
        case txt of
            "parents-only" -> return ScopeParentsOnly
            "children-only" -> return ScopeChildrenOnly
            "subtree" -> return ScopeSubtree
            "all" -> return ScopeAll
            other -> fail $ "Invalid SessionIntrospectionScope: " ++ Text.unpack other ++ ". Expected one of: parents-only, children-only, subtree, all."

{- | Configuration for the system toolbox.

This describes which system information capabilities should be
made available to an agent. The system toolbox provides contextual
information about the running environment.

Example configuration:

@
{
  "tag": "SystemToolbox",
  "contents": {
    "name": "system",
    "description": "System information and context",
    "capabilities": ["date", "operating-system", "running-user", "hostname"],
    "envVarFilter": null,
    "lifetime": "conversation",
    "activation": "always"
  }
}
@

The 'envVarFilter' field is an optional regex/pattern to filter
environment variables when the 'env-vars' capability is enabled.
If not specified, all environment variables are exposed.

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').

Session introspection configuration:
The optional session introspection fields control access to session history:
- 'sessionIntrospectionScope': Which sessions are accessible (default: ScopeSubtree)
- 'sessionIntrospectionMaxResults': Max sessions to return (default: 50)
- 'sessionIntrospectionIncludeToolOutputs': Whether @read-session@ gives the tools' answers when asked for them (default: True)

Command execution configuration:
The optional 'commandFilter' field configures an approval command for the
'execute-command' capability. When set, every requested command is passed on
stdin to this filter command. The filter must print a JSON object on stdout:
  {"acceptance":"allowed", "note":"optional explanation"}
  {"acceptance":"refused", "note":"reason for refusal"}
Any other output (malformed JSON, missing fields, unknown acceptance value, or
non-zero exit code) rejects the tool call with an invalid filter output error.

'commandTimeoutSeconds' is how long a command of 'execute-command' may run when
the call asks for nothing (default: 30), 'maxCommandTimeoutSeconds' the most a
call can ask for with its @timeout_seconds@ (default: 300).
-}
data SystemToolboxDescription
    = SystemToolboxDescription
    { systemToolboxName :: Text
    -- ^ Unique name for this toolbox instance (used as tool prefix)
    , systemToolboxDescription :: Text
    -- ^ Human-readable description of the toolbox purpose
    , systemToolboxCapabilities :: [SystemToolCapability]
    -- ^ List of system information capabilities to expose
    , systemToolboxEnvVarFilter :: Maybe Text
    -- ^ Optional regex/pattern to filter environment variables
    , systemToolboxActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , systemToolboxSessionIntrospectionScope :: Maybe SessionIntrospectionScope
    -- ^ Scope of accessible sessions (default: ScopeSubtree)
    , systemToolboxSessionIntrospectionMaxResults :: Maybe Int
    -- ^ Max sessions to return in list operations (default: 50)
    , systemToolboxSessionIntrospectionIncludeToolOutputs :: Maybe Bool
    -- ^ Whether to include tool outputs in read operations (default: True)
    , systemToolboxFileSandbox :: Maybe FileSandboxSpec
    -- ^ File sandbox for attach-file and show-file (default: deny all), inline
    -- or a reference to one of the agent's @fileSandboxes@
    , systemToolboxCommandFilter :: Maybe Text
    -- ^ Optional hardcoded filter command. When set, the command is run with
    -- the requested command on stdin and must print a JSON acceptance object.
    , systemToolboxCommandTimeoutSeconds :: Maybe Int
    -- ^ How long a command may run when the call does not say (default: 30)
    , systemToolboxMaxCommandTimeoutSeconds :: Maybe Int
    -- ^ The most seconds a call can ask for with @timeout_seconds@ (default: 300)
    , systemToolboxShowFileToModel :: Maybe Bool
    {- ^ For @show-file@: also send a presented raster image to the model
    (default: no, the model gets one line naming the file). Text, SVG and
    other files are never sent.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for SystemToolboxDescription to use camelCase field names
systemToolboxOptions :: Aeson.Options
systemToolboxOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "systemToolbox"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON SystemToolboxDescription where
    toJSON = Aeson.genericToJSON systemToolboxOptions
    toEncoding = Aeson.genericToEncoding systemToolboxOptions

instance FromJSON SystemToolboxDescription where
    parseJSON = Aeson.genericParseJSON systemToolboxOptions

-- | Default system file sandbox (denies all access).
defaultSystemFileSandbox :: FileSandboxConfig
defaultSystemFileSandbox =
    FileSandboxConfig
        { fsbPredicate = AlwaysDeny
        , fsbMaxFileSize = Just (50 * 1024 * 1024) -- 50MB default
        , fsbName = Just "system-attach-sandbox"
        }

-------------------------------------------------------------------------------
-- Lua Toolbox Configuration
-------------------------------------------------------------------------------

{- | Configuration for a Lua builtin toolbox.

This describes a sandboxed Lua interpreter that can orchestrate other tools
through the tool portal mechanism. Each tool call creates a fresh, isolated
Lua state that is destroyed immediately after execution.

== Calling Convention

The tool accepts a JSON object with:

* @script@ (string, required): Lua source code to execute
* @timeout@ (integer, optional): Override timeout in seconds

The script's return value(s) are automatically converted to JSON:

> -- Single return value
> return 42  -- Returns: {"values": [42], "executionTime": 0.001}
>
> -- Multiple return values
> return "status", {count = 5}  -- Returns: {"values": ["status", {"count": 5}], ...}
>
> -- Table/object return
> return {name = "Alice", tags = {"a", "b"}}

== Available Modules

Six standard library modules are pre-registered and available via @require()@:

* __json__: JSON encoding/decoding
    * @json.encode(value)@ - Encode to JSON string
    * @json.encode_pretty(value)@ - Pretty-print JSON
    * @json.decode(str)@ - Decode JSON to Lua value

* __text__: UTF-8 string utilities
    * @text.split(str, delim)@, @text.find(str, sub)@, @text.gsub(str, old, new)@: exact text, not patterns
    * @text.trim(str)@, @text.startswith(str, prefix)@, @text.endswith(str, suffix)@
    * @text.lower(str)@, @text.upper(str)@, @text.len(str)@, @text.sub(str, start, end)@

* __time__: Time functions
    * @time.now()@ - Current timestamp (seconds since epoch)
    * @time.sleep(seconds)@ - Sleep for specified duration
    * @time.format(timestamp, format)@ - Format timestamp (e.g., "%Y-%m-%d %H:%M:%S")
    * @time.diff(t1, t2)@ - Calculate difference in seconds

* __fs__: Sandboxed filesystem (path-restricted by fileSandbox config)
    * @fs.read(path)@, @fs.write(path, content)@, @fs.exists(path)@
    * @fs.read(path, first, last)@ - Lines first to last
    * @fs.search(path, text)@ - The lines that contain an exact text, in a file or a directory
    * @fs.list(path)@, @fs.mkdir(path)@, @fs.isdir(path)@, @fs.isfile(path)@
    * @fs.patch(path, search, replace)@ - Search and replace in file

* __http__: HTTP requests, restricted by @HttpMode@ (an @AllowedHosts@
  allowlist by default, or every host except @DeniedHosts@)
    * @http.get(url, [options])@, @http.post(url, body, [options])@
    * @http.request({method, url, body, headers})@ - Generic request
    * Returns: @{status, headers, body}@ table

* __tools__: Tool portal for calling other tools (tool-whitelisted by allowedTools config)
    * @tools.list()@ - Returns array of available tool names
    * @tools.call(tool_name, args_table)@ - Call a tool, returns result table

== Example Script

> local json = require("json")
> local tools = require("tools")
>
> local result = tools.call("bash_read_file", {filepath = "/path/to/file"})
> if result.status == "ok" then
>     return {content = result.output, timestamp = time.now()}
> else
>     return {error = result.error}
> end

Example configuration:

@
{
  "tag": "LuaToolbox",
  "contents": {
    "Name": "lua",
    "Description": "Sandboxed Lua interpreter for tool orchestration",
    "MaxMemoryMB": 256,
    "MaxExecutionTimeSeconds": 300,
    "AllowedTools": ["bash_read_file", "sqlite_memory_query"],
    "AllowedHosts": ["localhost", "127.0.0.1"],
    "FileSandbox": {
      "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./repro"},
      "fsbMaxFileSize": 10485760,
      "fsbName": "lua-sandbox"
    },
    "Activation": "always"
  }
}
@

Keys are the field names without the @luaToolbox@ prefix, capitalized as
written above ('luaToolboxOptions'); lowercase keys fail to parse.
@AllowedTools@ entries are exact tool names as the model sees them (e.g.
@sqlite_<toolbox>_query@), and @AllowedHosts@ entries are exact host names:
neither list matches prefixes or wildcards, and an empty list allows nothing.

== HTTP access: allowlist or denylist

@HttpMode@ chooses how the @http@ module decides which hosts a script may
reach. It is optional and defaults to @"allowlist"@, so a config without it
behaves as before:

* @"allowlist"@ (default): only the hosts in @AllowedHosts@ are reachable,
  and an empty @AllowedHosts@ means no network access.
* @"denylist"@: every host is reachable except those in @DeniedHosts@.
  @AllowedHosts@ must then be empty or left out; a non-empty one is a parse
  error rather than a silently ignored list.

@DeniedHosts@ (optional, default empty) applies in both modes and always
wins over @AllowedHosts@. Its entries follow the same rule as @AllowedHosts@
(an exact host, no port, no prefix or wildcard), compared case-insensitively
and ignoring a trailing dot. An entry that is an IP literal (e.g.
@169.254.169.254@ or @fd00:ec2::254@) also denies any host name, or other
spelling of the address, that resolves to it: the host is resolved before the
request and the request is refused if any address matches (or if it cannot be
resolved). Redirects are followed up to 10 hops, and each hop's target is
checked again, in both modes. A denylist is a convenience, not a sandbox: it
cannot see addresses a host name resolves to between the check and the
connection.

A denylist config that keeps scripts away from cloud instance metadata:

@
{
  "tag": "LuaToolbox",
  "contents": {
    "Name": "lua",
    "Description": "Lua with open web access, minus instance metadata",
    "MaxMemoryMB": 256,
    "MaxExecutionTimeSeconds": 300,
    "AllowedTools": [],
    "HttpMode": "denylist",
    "DeniedHosts": ["169.254.169.254", "fd00:ec2::254", "metadata.google.internal"]
  }
}
@
@FileSandbox@ is inline (@fsbPredicate@, @fsbMaxFileSize@, @fsbName@) or a
reference @{"ref": "<name>"}@ to one of the agent's @fileSandboxes@.

The 'Activation' field controls progressive disclosure (default: 'AlwaysActivated').
-}
data LuaToolboxDescription = LuaToolboxDescription
    { luaToolboxName :: Text
    -- ^ Unique name for this toolbox instance (used as tool prefix)
    , luaToolboxDescription :: Text
    -- ^ Human-readable description of the toolbox purpose
    , luaToolboxMaxMemoryMB :: Int
    -- ^ Maximum Lua heap memory in megabytes
    , luaToolboxMaxExecutionTimeSeconds :: Int
    -- ^ Maximum script execution time in seconds
    , luaToolboxMaxClientWaitSeconds :: Maybe Int
    {- ^ How long a script waits for the client's answer to one call of a
    tool that the client runs ('DeclaredToolbox'), before it is stopped.
    Default: 'defaultMaxClientWaitSeconds'. This wait does not count towards
    'luaToolboxMaxExecutionTimeSeconds'.
    -}
    , luaToolboxAllowedTools :: [Text]
    -- ^ Whitelist of tool names that Lua scripts can call via the portal
    , luaToolboxAllowedHosts :: [Text]
    -- ^ Whitelist of network hosts accessible to Lua HTTP module (allowlist
    -- mode); must be empty in denylist mode. Defaults to @[]@ when omitted.
    , luaToolboxHttpMode :: Maybe LuaHttpMode
    -- ^ How the HTTP module filters hosts (default: 'LuaHttpAllowlist')
    , luaToolboxDeniedHosts :: Maybe [Text]
    -- ^ Hosts the HTTP module never reaches, in either mode (default: none)
    , luaToolboxActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , luaToolboxFileSandbox :: Maybe FileSandboxSpec
    -- ^ File sandbox configuration for Lua file system operations, inline
    -- or a reference to one of the agent's @fileSandboxes@
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for LuaToolboxDescription to use camelCase field names
luaToolboxOptions :: Aeson.Options
luaToolboxOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "luaToolbox"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON LuaToolboxDescription where
    toJSON = Aeson.genericToJSON luaToolboxOptions
    toEncoding = Aeson.genericToEncoding luaToolboxOptions

instance FromJSON LuaToolboxDescription where
    parseJSON = Aeson.withObject "LuaToolboxDescription" $ \o -> do
        -- AllowedHosts may be left out (a denylist config has no use for it).
        let o' =
                if KeyMap.member "AllowedHosts" o
                    then o
                    else KeyMap.insert "AllowedHosts" (Aeson.Array mempty) o
        desc <- Aeson.genericParseJSON luaToolboxOptions (Aeson.Object o')
        case luaToolboxEffectiveHttpMode desc of
            LuaHttpDenylist
                | not (null desc.luaToolboxAllowedHosts) ->
                    fail "LuaToolbox: AllowedHosts must be empty when HttpMode is \"denylist\" (list the hosts to refuse in DeniedHosts)"
            _ -> pure desc

{- | How the Lua @http@ module decides which hosts a script may reach.

Encoded in JSON as @"allowlist"@ or @"denylist"@.
-}
data LuaHttpMode
    = -- | Only @AllowedHosts@ are reachable (minus @DeniedHosts@).
      LuaHttpAllowlist
    | -- | Every host is reachable except @DeniedHosts@.
      LuaHttpDenylist
    deriving (Show, Ord, Eq, Generic)

instance ToJSON LuaHttpMode where
    toJSON LuaHttpAllowlist = Aeson.String "allowlist"
    toJSON LuaHttpDenylist = Aeson.String "denylist"

instance FromJSON LuaHttpMode where
    parseJSON = Aeson.withText "LuaHttpMode" $ \case
        "allowlist" -> pure LuaHttpAllowlist
        "denylist" -> pure LuaHttpDenylist
        other -> fail $ "LuaToolbox HttpMode: expecting \"allowlist\" or \"denylist\", got " <> show other

-- | The HTTP mode of a Lua toolbox, with the default applied.
luaToolboxEffectiveHttpMode :: LuaToolboxDescription -> LuaHttpMode
luaToolboxEffectiveHttpMode d = fromMaybe LuaHttpAllowlist d.luaToolboxHttpMode

-- | The denied hosts of a Lua toolbox, with the default applied.
luaToolboxEffectiveDeniedHosts :: LuaToolboxDescription -> [Text]
luaToolboxEffectiveDeniedHosts d = fromMaybe [] d.luaToolboxDeniedHosts

-------------------------------------------------------------------------------
-- Developer Toolbox Configuration
-------------------------------------------------------------------------------

{- | Enumeration of available developer tools capabilities.

Each capability represents a tool that can help developers write
and validate agents and tools.
-}
data DeveloperToolCapability
    = -- | Show bash-tools specification
      DevToolShowSpec
    | -- | Validate an agent JSON file
      DevToolValidateAgent
    | -- | Create a new agent configuration
      DevToolCreateAgent
    | -- | Create a new tool script
      DevToolCreateTool
    | -- | Read specific line ranges from a file
      DevToolReadFileRange
    | -- | Replace line ranges in a file with new content
      DevToolWriteFileRange
    | -- | Apply a unified diff patch to a file
      DevToolPatchFile
    | -- | Get detailed help for developer tools
      DevToolHelp
    | -- | Enable snapshot functionality for file edits
      DevToolSnapshot
    | -- | Restore a file from a snapshot
      DevToolRestoreFile
    | -- | List directory contents with metadata
      DevToolListDirectory
    | -- | Traverse directory tree recursively
      DevToolTraverseDirectory
    | -- | Run the configured build command and capture its output
      DevToolBuildCommand
    | -- | Find the lines matching a pattern in a file or directory tree
      DevToolSearchFiles
    deriving (Show, Ord, Eq, Generic)

-- | Serialize DeveloperToolCapability as kebab-case strings.
instance ToJSON DeveloperToolCapability where
    toJSON DevToolShowSpec = Aeson.String "show-spec"
    toJSON DevToolValidateAgent = Aeson.String "validate-agent"
    toJSON DevToolCreateAgent = Aeson.String "create-agent"
    toJSON DevToolCreateTool = Aeson.String "create-tool"
    toJSON DevToolReadFileRange = Aeson.String "read-file-range"
    toJSON DevToolWriteFileRange = Aeson.String "write-file-range"
    toJSON DevToolPatchFile = Aeson.String "patch-file"
    toJSON DevToolHelp = Aeson.String "help"
    toJSON DevToolSnapshot = Aeson.String "snapshot"
    toJSON DevToolRestoreFile = Aeson.String "restore-file"
    toJSON DevToolListDirectory = Aeson.String "list-directory"
    toJSON DevToolTraverseDirectory = Aeson.String "traverse-directory"
    toJSON DevToolBuildCommand = Aeson.String "build-command"
    toJSON DevToolSearchFiles = Aeson.String "search-files"

-- | Parse DeveloperToolCapability from kebab-case strings.
instance FromJSON DeveloperToolCapability where
    parseJSON = Aeson.withText "DeveloperToolCapability" $ \txt ->
        case txt of
            "show-spec" -> return DevToolShowSpec
            "validate-agent" -> return DevToolValidateAgent
            "create-agent" -> return DevToolCreateAgent
            "create-tool" -> return DevToolCreateTool
            "read-file-range" -> return DevToolReadFileRange
            "write-file-range" -> return DevToolWriteFileRange
            "patch-file" -> return DevToolPatchFile
            "help" -> return DevToolHelp
            "snapshot" -> return DevToolSnapshot
            "restore-file" -> return DevToolRestoreFile
            "list-directory" -> return DevToolListDirectory
            "traverse-directory" -> return DevToolTraverseDirectory
            "build-command" -> return DevToolBuildCommand
            "search-files" -> return DevToolSearchFiles
            other -> fail $ "Invalid DeveloperToolCapability: " ++ Text.unpack other ++ ". Expected one of: show-spec, validate-agent, create-agent, create-tool, read-file-range, write-file-range, patch-file, help, snapshot, restore-file, list-directory, traverse-directory, build-command, search-files."
{- | Configuration for the developer toolbox.

This describes which developer tools should be made available to an agent.
These tools help with writing and validating agents and tools.

Example configuration:

@
{
  "tag": "DeveloperToolbox",
  "contents": {
    "name": "fs",
    "description": "Tools for developing agents and tools",
    "capabilities": ["show-spec", "validate-agent", "create-agent", "create-tool", "read-file-range", "write-file-range", "patch-file", "help", "snapshot", "restore-file"],
    "lifetime": "conversation",
    "activation": "always"
  }
}
@

The 'activation' field controls progressive disclosure (default: 'AlwaysActivated').
-}
data DeveloperToolboxDescription
    = DeveloperToolboxDescription
    { developerToolboxName :: Text
    -- ^ Unique name for this toolbox instance (used as tool prefix)
    , developerToolboxDescription :: Text
    -- ^ Human-readable description of the toolbox purpose
    , developerToolboxCapabilities :: [DeveloperToolCapability]
    -- ^ List of developer tool capabilities to expose
    , developerToolboxActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , developerToolboxFileSandbox :: Maybe FileSandboxSpec
    {- ^ File sandbox for read-file-range, write-file-range, patch-file
    Default: deny all (secure by default). Inline, or a reference to one
    of the agent's @fileSandboxes@.
    -}
    , developerToolboxBuildCommand :: Maybe [Text]
    {- ^ Argv (program then arguments, no shell) run by the opt-in
    build-command capability, in the agent's working directory.
    Required when build-command is enabled; ignored otherwise.
    -}
    , developerToolboxWholeReadMaxLines :: Maybe Int
    {- ^ Cap on the lines a whole-file read-file-range returns (ranges
    omitted, empty or @whole@). Explicit line ranges are never capped.
    Default: 400 when absent; 0 disables the cap.
    -}
    , developerToolboxWholeReadMaxBytes :: Maybe Int
    {- ^ Cap on the bytes of file content a whole-file read-file-range
    returns. Default: 32768 when absent; 0 disables the cap.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

-- | Custom JSON options for DeveloperToolboxDescription to use camelCase field names
developerToolboxOptions :: Aeson.Options
developerToolboxOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = dropPrefix "developerToolbox"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON DeveloperToolboxDescription where
    toJSON = Aeson.genericToJSON developerToolboxOptions
    toEncoding = Aeson.genericToEncoding developerToolboxOptions

instance FromJSON DeveloperToolboxDescription where
    parseJSON = Aeson.genericParseJSON developerToolboxOptions

-- | Default developer file sandbox (denies all access).
defaultDeveloperFileSandbox :: FileSandboxConfig
defaultDeveloperFileSandbox =
    FileSandboxConfig
        { fsbPredicate = AlwaysDeny
        , fsbMaxFileSize = Nothing
        , fsbName = Just "developer-sandbox"
        }

-------------------------------------------------------------------------------
-- Declared Toolbox Configuration
-------------------------------------------------------------------------------

{- | A tool declared by its schema only: what the model sees, with no
implementation behind it. A call to a declared tool is always deferred (see
'DeclaredToolbox'): whoever drives the session runs it and posts the result
back.

JSON, the shape of an MCP @tools/list@ entry:

@
{"name": "get_weather", "description": "Current weather for a city", "inputSchema": {"type": "object", "properties": {"city": {"type": "string", "description": "City name"}}, "required": ["city"]}}
@

The model calls the tool by 'declaredToolName' as given (no prefix), so a
dispatcher matches the pending call's @tool@ against the names it declared.
-}
data DeclaredToolSpec = DeclaredToolSpec
    { declaredToolName :: Text
    -- ^ The name the model calls the tool by: 1 to 64 of @[A-Za-z0-9_-]@
    , declaredToolDescription :: Text
    -- ^ What the model is told the tool does
    , declaredToolInputSchema :: Aeson.Value
    {- ^ A JSON Schema of @"type": "object"@ for the arguments. Each entry of
    @properties@ is passed to the model verbatim; @required@ lists the
    properties the model must send.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON DeclaredToolSpec where
    toJSON t =
        Aeson.object
            [ "name" .= t.declaredToolName
            , "description" .= t.declaredToolDescription
            , "inputSchema" .= t.declaredToolInputSchema
            ]

instance FromJSON DeclaredToolSpec where
    parseJSON = Aeson.withObject "DeclaredToolSpec" $ \v -> do
        toolName <- v .: "name"
        desc <- v .:? "description" .!= ""
        schema <- v .:? "inputSchema" .!= Aeson.object ["type" .= ("object" :: Text)]
        either fail pure (validateDeclaredTool (DeclaredToolSpec toolName desc schema))

{- | Check a declared tool: its name is one the model can call, and its
input schema is an object schema whose @required@ entries name properties.
-}
validateDeclaredTool :: DeclaredToolSpec -> Either String DeclaredToolSpec
validateDeclaredTool t
    | Text.null toolName || Text.length toolName > 64 || not (Text.all validChar toolName) =
        Left ("declared tool " <> show toolName <> ": the name must be 1 to 64 letters, digits, '_' or '-'")
    | otherwise = case t.declaredToolInputSchema of
        Aeson.Object o -> do
            case KeyMap.lookup "type" o of
                Nothing -> pure ()
                Just (Aeson.String "object") -> pure ()
                Just _ -> Left (prefix <> "inputSchema must have \"type\": \"object\"")
            props <- case KeyMap.lookup "properties" o of
                Nothing -> pure KeyMap.empty
                Just (Aeson.Object ps) -> pure ps
                Just _ -> Left (prefix <> "inputSchema.properties must be an object")
            required <- case KeyMap.lookup "required" o of
                Nothing -> pure []
                Just (Aeson.Array xs) -> traverse requiredName (foldr (:) [] xs)
                Just _ -> Left (prefix <> "inputSchema.required must be an array of property names")
            case [r | r <- required, not (KeyMap.member (AesonKey.fromText r) props)] of
                [] -> pure t
                missing -> Left (prefix <> "inputSchema.required names unknown properties: " <> show missing)
        _ -> Left (prefix <> "inputSchema must be a JSON object")
  where
    toolName = t.declaredToolName
    prefix = "declared tool " <> Text.unpack toolName <> ": "
    validChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '-'
    requiredName (Aeson.String s) = Right s
    requiredName _ = Left (prefix <> "inputSchema.required must be an array of property names")

{- | A toolbox of tools declared by schema only ('DeclaredToolSpec').

The server never runs these tools: every call to one is deferred, whatever
the agent's @toolCallPolicyConfig@ says, and surfaces as a pending call
(status @waiting_external@, the @calls.deferred@ event, @GET
\/v1\/sessions\/:id\/pending@) for the client to run and complete with @POST
\/v1\/continuations\/:token@. Outside a host with a continuation store (a
one-shot @run@, a Lua script calling it through the portal), a call answers
an error saying so.

Example configuration:

@
{"tag": "DeclaredToolbox", "contents": {"Name": "weather", "Description": "Tools the client runs", "Tools": [{"name": "get_weather", "description": "Current weather for a city", "inputSchema": {"type": "object", "properties": {"city": {"type": "string", "description": "City name"}}, "required": ["city"]}}]}}
@
-}
data DeclaredToolboxDescription = DeclaredToolboxDescription
    { declaredToolboxName :: Text
    -- ^ Names the toolbox (the tools keep their own names)
    , declaredToolboxDescription :: Text
    -- ^ Human-readable description of the toolbox purpose
    , declaredToolboxTools :: [DeclaredToolSpec]
    -- ^ The declared tools, with distinct names
    }
    deriving (Show, Ord, Eq, Generic)

instance ToJSON DeclaredToolboxDescription where
    toJSON d =
        Aeson.object
            [ "Name" .= d.declaredToolboxName
            , "Description" .= d.declaredToolboxDescription
            , "Tools" .= d.declaredToolboxTools
            ]

instance FromJSON DeclaredToolboxDescription where
    parseJSON = Aeson.withObject "DeclaredToolboxDescription" $ \v -> do
        d <-
            DeclaredToolboxDescription
                <$> v .: "Name"
                <*> v .:? "Description" .!= ""
                <*> v .: "Tools"
        let names = map (.declaredToolName) d.declaredToolboxTools
        case [n | (n, i) <- zip names [0 :: Int ..], n `elem` take i names] of
            [] -> pure d
            dups -> fail ("DeclaredToolbox " <> Text.unpack d.declaredToolboxName <> ": duplicate tool names " <> show dups)

{- | The reason recorded on the deferral of a declared tool's call: what a
pending call's @disposition@ shows (@{"tag": "defer", "reason": "declared"}@).
-}
declaredToolDeferReason :: Text
declaredToolDeferReason = "declared"

{- | Wrapper type for builtin toolbox descriptions with tag-based JSON serialization.

This is a tagged union type that allows extensible builtin toolbox types.
New builtin toolbox types can be added in the future without breaking
existing configurations.

Example configuration:

@
{
  "builtinToolboxes": [
    {"tag": "SqliteToolbox", "contents": {"Name": "memory", "Description": "a set of memories", "Versioning": {"tag": "SqliteReadWrite", "path": "/path/to/memories.sqlite"}}},
    {"tag": "SqliteToolbox", "contents": {"Name": "guidelines", "Description": "a set of guidelines", "Versioning": {"tag": "SqliteReadOnly", "path": "/path/to/guidelines.sqlite"}}},
    {"tag": "SystemToolbox", "contents": {"Name": "system", "Description": "System context", "Capabilities": ["date", "hostname"], "EnvVarFilter": null}},
    {"tag": "DeveloperToolbox", "contents": {"Name": "fs", "Description": "Development tools", "Capabilities": ["show-spec", "validate-agent", "create-agent", "create-tool", "read-file-range", "write-file-range", "patch-file", "help", "snapshot", "restore-file"]}},
    {"tag": "LuaToolbox", "contents": {"Name": "lua", "Description": "Lua orchestration", "MaxMemoryMB": 256, "MaxExecutionTimeSeconds": 300, "AllowedTools": ["sqlite_memory_query"], "AllowedHosts": [], "FileSandbox": {"fsbPredicate": {"tag": "AlwaysAllow"}, "fsbMaxFileSize": 10485760, "fsbName": "lua-sandbox"}}},
    {"tag": "DeclaredToolbox", "contents": {"Name": "client", "Description": "Tools the client runs", "Tools": [{"name": "get_weather", "description": "Current weather for a city", "inputSchema": {"type": "object", "properties": {"city": {"type": "string", "description": "City name"}}, "required": ["city"]}}]}}
  ]
}
@
-}
data BuiltinToolboxDescription
    = SqliteToolbox SqliteToolboxDescription
    | SystemToolbox SystemToolboxDescription
    | DeveloperToolbox DeveloperToolboxDescription
    | LuaToolbox LuaToolboxDescription
    | DeclaredToolbox DeclaredToolboxDescription
    deriving (Show, Ord, Eq, Generic)

instance ToJSON BuiltinToolboxDescription where
    toJSON (SqliteToolbox val) =
        Aeson.object
            [ "tag" .= ("SqliteToolbox" :: Text)
            , "contents" .= val
            ]
    toJSON (SystemToolbox val) =
        Aeson.object
            [ "tag" .= ("SystemToolbox" :: Text)
            , "contents" .= val
            ]
    toJSON (DeveloperToolbox val) =
        Aeson.object
            [ "tag" .= ("DeveloperToolbox" :: Text)
            , "contents" .= val
            ]
    toJSON (LuaToolbox val) =
        Aeson.object
            [ "tag" .= ("LuaToolbox" :: Text)
            , "contents" .= val
            ]
    toJSON (DeclaredToolbox val) =
        Aeson.object
            [ "tag" .= ("DeclaredToolbox" :: Text)
            , "contents" .= val
            ]

instance FromJSON BuiltinToolboxDescription where
    parseJSON = Aeson.withObject "BuiltinToolboxDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "SqliteToolbox" ->
                SqliteToolbox <$> v .: "contents"
            "SystemToolbox" ->
                SystemToolbox <$> v .: "contents"
            "DeveloperToolbox" ->
                DeveloperToolbox <$> v .: "contents"
            "LuaToolbox" ->
                LuaToolbox <$> v .: "contents"
            "DeclaredToolbox" ->
                DeclaredToolbox <$> v .: "contents"
            _ -> fail "expecting 'SqliteToolbox', 'SystemToolbox', 'LuaToolbox', 'DeveloperToolbox', or 'DeclaredToolbox' tag"

-- | The file sandbox of a builtin toolbox, when its kind has one.
builtinToolboxFileSandbox :: BuiltinToolboxDescription -> Maybe FileSandboxSpec
builtinToolboxFileSandbox (SqliteToolbox _) = Nothing
builtinToolboxFileSandbox (SystemToolbox d) = systemToolboxFileSandbox d
builtinToolboxFileSandbox (DeveloperToolbox d) = developerToolboxFileSandbox d
builtinToolboxFileSandbox (LuaToolbox d) = luaToolboxFileSandbox d
builtinToolboxFileSandbox (DeclaredToolbox _) = Nothing

-- | The name of a builtin toolbox.
builtinToolboxName :: BuiltinToolboxDescription -> Text
builtinToolboxName (SqliteToolbox d) = sqliteToolboxName d
builtinToolboxName (SystemToolbox d) = systemToolboxName d
builtinToolboxName (DeveloperToolbox d) = developerToolboxName d
builtinToolboxName (LuaToolbox d) = luaToolboxName d
builtinToolboxName (DeclaredToolbox d) = declaredToolboxName d

{- | Replace the file sandbox reference of a builtin toolbox, if it has one,
by the named sandbox. Inline sandboxes and toolboxes without a sandbox are
returned unchanged.
-}
resolveBuiltinToolboxSandbox ::
    Map Text FileSandboxConfig ->
    BuiltinToolboxDescription ->
    Either Text BuiltinToolboxDescription
resolveBuiltinToolboxSandbox named toolbox =
    case toolbox of
        SqliteToolbox _ -> Right toolbox
        DeclaredToolbox _ -> Right toolbox
        SystemToolbox d ->
            (\sb -> SystemToolbox d{systemToolboxFileSandbox = sb}) <$> resolve d.systemToolboxFileSandbox
        DeveloperToolbox d ->
            (\sb -> DeveloperToolbox d{developerToolboxFileSandbox = sb}) <$> resolve d.developerToolboxFileSandbox
        LuaToolbox d ->
            (\sb -> LuaToolbox d{luaToolboxFileSandbox = sb}) <$> resolve d.luaToolboxFileSandbox
  where
    resolve :: Maybe FileSandboxSpec -> Either Text (Maybe FileSandboxSpec)
    resolve Nothing = Right Nothing
    resolve (Just spec) =
        either
            (\err -> Left ("toolbox '" <> builtinToolboxName toolbox <> "': " <> err))
            (Right . Just)
            (resolveFileSandboxSpec named spec)

-------------------------------------------------------------------------------
-- Skills Toolbox Configuration
-------------------------------------------------------------------------------

{- | Configuration for skills toolboxes per agentskills.io specification.

Skills provide procedural knowledge and executable capabilities via
progressive disclosure. The agent configuration specifies:
- skillSources: Where to load skills from (local directories, git repos)
- autoEnableSkills: Skills that are on from a session's first request, until the
  model turns them off; one that no source has is a loading error

Example configuration:

@
{
  "skillSources": [
    {"tag": "SkillDirectory", "contents": "./skills"},
    {"tag": "SkillGitRepo", "contents": {"url": "https://github.com/example/shared-skills.git"}}
  ],
  "autoEnableSkills": ["pdf-processing", "code-review"]
}
@

Progressive disclosure:
- Each skill is a toolgroup named "skill:{name}", off at first unless
  autoEnableSkills names it
- After meta_activate_tool is called with that toolgroup, skill_describe_{name}
  and the script tools (skill_{name}_{script}) become available
- Tool availability is computed as a pure function of Session history
-}

-------------------------------------------------------------------------------
-- MCP Server Configuration
-------------------------------------------------------------------------------

{- | Configuration for an MCP server.

MCP servers provide tools via the Model Context Protocol.
They run as external processes and communicate via JSON-RPC.

Example configuration:

@
{
  "tag": "McpSimpleBinary",
  "contents": {
    "name": "filesystem",
    "executable": "/usr/bin/mcp-filesystem",
    "args": ["--readonly"],
    "env": {"API_TOKEN": {"tag": "Param", "contents": "api_token"}, "MODE": {"tag": "Literal", "contents": "ro"}},
    "lifetime": "conversation",
    "activation": {"tag": "first-n-steps", "steps": 5, "sticky": "sticky-if-used"}
  }
}
@
-}
data McpSimpleBinaryConfiguration
    = McpSimpleBinaryConfiguration
    { name :: Text
    -- ^ Name for this MCP server instance
    , executable :: FilePath
    -- ^ Path to the MCP server executable
    , args :: [Text]
    -- ^ Command-line arguments for the executable
    , mcpActivation :: Maybe Activation
    -- ^ Optional activation mode (default: AlwaysActivated)
    , mcpRuns :: Maybe ToolRuns
    {- ^ @runs@ (@todos/session-sandbox.md@ §9.2): @"sandbox"@ starts one
    server per session inside its sandbox (the default for an agent with a
    @sessionSandbox@); @"host"@ one per agent tree on the host, as always.
    -}
    , env :: Maybe (Map Text BindingValue)
    {- ^ Extra environment variables for the server process, added to (and
    overriding) the inherited environment. Values are 'Literal's or
    'Param's; the server starts once per agent tree, so a 'Param' must be
    resolvable at load time (process scope), and secret values never
    appear in argv or traces.
    -}
    }
    deriving (Show, Ord, Eq, Generic)

-- | The JSON key of a @runs@ field is @runs@, whatever the record's other keys look like.
runsKey :: String -> String
runsKey "Runs" = "runs"
runsKey k = k

-- | Custom JSON options for McpSimpleBinaryConfiguration
mcpSimpleBinaryOptions :: Aeson.Options
mcpSimpleBinaryOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = runsKey . dropPrefix "mcp"
        , Aeson.omitNothingFields = True
        }
  where
    dropPrefix prefix str
        | take (length prefix) str == prefix = drop (length prefix) str
        | otherwise = str

instance ToJSON McpSimpleBinaryConfiguration where
    toJSON = Aeson.genericToJSON mcpSimpleBinaryOptions
    toEncoding = Aeson.genericToEncoding mcpSimpleBinaryOptions

instance FromJSON McpSimpleBinaryConfiguration where
    parseJSON = Aeson.genericParseJSON mcpSimpleBinaryOptions

data McpServerDescription
    = McpSimpleBinary McpSimpleBinaryConfiguration
    deriving (Show, Ord, Eq, Generic)

instance ToJSON McpServerDescription where
    toJSON (McpSimpleBinary val) =
        Aeson.object
            [ "tag" .= ("McpSimpleBinary" :: Text)
            , "contents" .= val
            ]

instance FromJSON McpServerDescription where
    parseJSON = Aeson.withObject "McpServerDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "McpSimpleBinary" ->
                McpSimpleBinary <$> v .: "contents"
            _ -> fail "expecting McpSimpleBinary 'tag'"
-------------------------------------------------------------------------------
-- Tool-Call Policy Configuration
-------------------------------------------------------------------------------

{- | Per-agent configuration for tool-call disposition policy.

This optional configuration lets an agent declare a default disposition
for all tool calls and a list of per-tool rules. When present it is used
by the runtime to decide how each tool call should be executed.
-}
data ToolCallPolicyConfig = ToolCallPolicyConfig
    { tpcDefaultDisposition :: ToolCallDisposition
    -- ^ Default disposition when no rule matches
    , tpcRules :: [ToolCallPolicyRule]
    -- ^ Per-tool disposition rules
    , tpcWrappers :: [ToolCallWrapperRule]
    -- ^ Decorators contributed by every matching wrapper rule, applied
    -- outermost-first in file order, composed onto whichever disposition
    -- 'tpcRules' \/ 'tpcDefaultDisposition' picked. Unlike 'tpcRules'
    -- (first match wins), every matching wrapper rule applies.
    }
    deriving (Show, Eq, Generic)

instance ToJSON ToolCallPolicyConfig where
    toJSON cfg =
        Aeson.object
            [ "default" .= tpcDefaultDisposition cfg
            , "rules" .= tpcRules cfg
            , "wrappers" .= tpcWrappers cfg
            ]

instance FromJSON ToolCallPolicyConfig where
    parseJSON = Aeson.withObject "ToolCallPolicyConfig" $ \v ->
        ToolCallPolicyConfig
            <$> v .: "default"
            <*> v .: "rules"
            <*> v .:? "wrappers" .!= []

{- | A single rule mapping a tool name to a disposition.
-}
data ToolCallPolicyRule = ToolCallPolicyRule
    { tprToolName :: Text
    -- ^ Name of the tool this rule applies to
    , tprDisposition :: ToolCallDisposition
    -- ^ Disposition to use for this tool
    }
    deriving (Show, Eq, Generic)

instance ToJSON ToolCallPolicyRule where
    toJSON rule =
        Aeson.object
            [ "tool" .= tprToolName rule
            , "disposition" .= tprDisposition rule
            ]

instance FromJSON ToolCallPolicyRule where
    parseJSON = Aeson.withObject "ToolCallPolicyRule" $ \v ->
        ToolCallPolicyRule
            <$> v .: "tool"
            <*> v .: "disposition"

{- | A wrapper rule: every tool call whose name matches 'wmTool' (a glob)
gets 'twrDecorators' composed onto its disposition, in addition to whatever
'tpcRules' \/ 'tpcDefaultDisposition' picked as the base. All matching
wrapper rules apply (unlike 'ToolCallPolicyRule', where the first match
wins), which is what lets a decorator (a timeout, a retry policy, a
truncation cap) reach many tools without repeating it in every rule.
-}
data ToolCallWrapperRule = ToolCallWrapperRule
    { twrMatch :: WrapperMatch
    -- ^ Which tool calls this rule contributes decorators to
    , twrDecorators :: [Decorator]
    -- ^ Decorators contributed by this rule, outermost-first
    }
    deriving (Show, Eq, Generic)

instance ToJSON ToolCallWrapperRule where
    toJSON rule =
        Aeson.object
            [ "match" .= twrMatch rule
            , "decorators" .= twrDecorators rule
            ]

instance FromJSON ToolCallWrapperRule where
    parseJSON = Aeson.withObject "ToolCallWrapperRule" $ \v ->
        ToolCallWrapperRule
            <$> v .: "match"
            <*> v .: "decorators"

{- | Predicate selecting which tool calls a 'ToolCallWrapperRule' applies to.

'wmTool' is a glob on the LLM-visible tool name (e.g. @"http_*"@); 'wmArgs'
is a predicate on the arguments of the call. Both must hold; an absent one
holds for every call. A toolbox-name predicate is part of the spec but has
no runtime source to match against yet; add 'wmToolbox' matching once a
call's toolbox identity is threaded through 'ToolExecutionContext'.
-}
data WrapperMatch = WrapperMatch
    { wmTool :: Maybe Text
    -- ^ Glob on the LLM-visible tool name; 'Nothing' matches every tool
    , wmArgs :: Maybe ArgPredicate
    -- ^ Predicate on the call's arguments; 'Nothing' matches every call
    }
    deriving (Show, Eq, Generic)

instance ToJSON WrapperMatch where
    toJSON m = Aeson.object $ catMaybes [("tool" .=) <$> wmTool m, ("args" .=) <$> wmArgs m]

instance FromJSON WrapperMatch where
    parseJSON = Aeson.withObject "WrapperMatch" $ \v ->
        WrapperMatch <$> v .:? "tool" <*> v .:? "args"

{- | A predicate on the arguments of a tool call, as the LLM sent them:
values a binding adds are not seen, the same rule as for hooks.

A path is a dot-separated list of object keys and array indices
(@"options.targets.0"@); the empty path is the whole arguments object.

@
{"path": "command", "glob": "rm *"}
{"path": "env", "equals": "production"}
{"path": "force", "exists": true}
{"all": [p1, p2]}   {"any": [p1, p2]}   {"not": p}
@

See 'System.Agents.Session.AgentConfig.argPredicateHolds' for how each form
is evaluated.
-}
data ArgPredicate
    = -- | The value at the path equals this JSON value
      ArgEquals Text Aeson.Value
    | -- | The value at the path is a string matching this glob (@*@ only)
      ArgGlob Text Text
    | -- | Whether there is a value at the path (@null@ counts as a value)
      ArgExists Text Bool
    | -- | Every predicate holds (true when empty)
      ArgAll [ArgPredicate]
    | -- | At least one predicate holds (false when empty)
      ArgAny [ArgPredicate]
    | -- | The predicate does not hold
      ArgNot ArgPredicate
    deriving (Show, Eq, Generic)

instance ToJSON ArgPredicate where
    toJSON predicate = case predicate of
        ArgEquals path val -> Aeson.object ["path" .= path, "equals" .= val]
        ArgGlob path glob -> Aeson.object ["path" .= path, "glob" .= glob]
        ArgExists path wanted -> Aeson.object ["path" .= path, "exists" .= wanted]
        ArgAll ps -> Aeson.object ["all" .= ps]
        ArgAny ps -> Aeson.object ["any" .= ps]
        ArgNot p -> Aeson.object ["not" .= p]

{- | Exactly one of @equals@, @glob@, @exists@ (each with a @path@), @all@,
@any@, @not@. Anything else is a loading error rather than a predicate that
silently never matches: a rule guarding a tool must not be dropped by a typo.
-}
instance FromJSON ArgPredicate where
    parseJSON = Aeson.withObject "ArgPredicate" $ \v -> do
        let operators = ["equals", "glob", "exists", "all", "any", "not"] :: [Text]
            keys = map AesonKey.toText (KeyMap.keys v)
            present = filter (`elem` keys) operators
            unknown = filter (`notElem` ("path" : operators)) keys
            noPath
                | "path" `elem` keys = fail "ArgPredicate: path is only used with equals, glob and exists"
                | otherwise = pure ()
        case (unknown, present) of
            (k : _, _) -> fail $ "ArgPredicate: unknown key " ++ Text.unpack k
            ([], ["equals"]) -> ArgEquals <$> v .: "path" <*> v .: "equals"
            ([], ["glob"]) -> ArgGlob <$> v .: "path" <*> v .: "glob"
            ([], ["exists"]) -> ArgExists <$> v .: "path" <*> v .: "exists"
            ([], ["all"]) -> noPath >> ArgAll <$> v .: "all"
            ([], ["any"]) -> noPath >> ArgAny <$> v .: "any"
            ([], ["not"]) -> noPath >> ArgNot <$> v .: "not"
            ([], []) -> fail "ArgPredicate: expected one of equals, glob, exists, all, any, not"
            ([], _) -> fail $ "ArgPredicate: more than one of " ++ Text.unpack (Text.intercalate ", " present)


-------------------------------------------------------------------------------
-- Agent Definition
-------------------------------------------------------------------------------

{- | Agent definition.

An agent can load tools from multiple sources:

1. The legacy @tools@ field (optional) - a single directory of bash tools.
2. The new @bashToolboxes@ field (optional) - a list of bash tool sources
   including directories with optional filters and single executable tools.
3. MCP servers from @mcpServers@.
4. OpenAPI toolboxes from @openApiToolboxes@.
5. PostgREST toolboxes from @postgrestToolboxes@.
6. Builtin toolboxes (SQLite, System, Developer, Lua) from @builtinToolboxes@.

If both @tools@ and @bashToolboxes@ are specified, both will be used.
This maintains backward compatibility while allowing gradual migration.

Example configuration:

@
{
  "slug": "my-agent",
  "apiKeyId": "openai",
  "flavor": "openai",
  "modelUrl": "https://api.openai.com/v1",
  "modelName": "gpt-4",
  "announce": "A helpful assistant",
  "systemPrompt": ["You are a helpful assistant."],
  "tools": "tools",
  "bashToolboxes": [
    {"tag": "FileSystemDirectory", "contents": {"Path": "./extra-tools"}},
    {"tag": "SingleTool", "contents": {"Path": "/path/to/special-tool.sh"}}
  ],
  "mcpServers": [...],
  "openApiToolboxes": [...],
  "builtinToolboxes": [...]
}
@

Relative paths start from the directory of the agent file
("System.Agents.AgentTree.ToolPaths").
-}
data Agent
    = Agent
    { slug :: Text
    , apiKeyId :: Text
    , flavor :: Text
    , modelUrl :: Text
    , modelName :: Text
    , announce :: Text
    , systemPrompt :: [Text]
    , toolDirectory :: Maybe FilePath
    -- ^ Legacy single tool directory (optional for backward compatibility)
    , bashToolboxes :: Maybe [BashToolboxDescription]
    -- ^ New multiple bash tool sources
    , mcpServers :: Maybe [McpServerDescription]
    , openApiToolboxes :: Maybe [OpenAPIToolboxDescription]
    , postgrestToolboxes :: Maybe [PostgRESTToolboxDescription]
    , builtinToolboxes :: Maybe [BuiltinToolboxDescription]
    , fileSandboxes :: Maybe (Map Text FileSandboxConfig)
    {- ^ File sandboxes declared once, by name, for the builtin toolboxes
    of this agent to share: a toolbox refers to one with
    @"FileSandbox": {"ref": "name"}@ instead of an inline definition.
    -}
    , extraAgents :: Maybe [ExtraAgentRef]
    , skillSources :: Maybe [SkillSource]
    -- ^ Sources to load skills from (directories, git repos)
    , autoEnableSkills :: Maybe [SkillName]
    -- ^ Skills to enable automatically at session start
    , executionMode :: Maybe ExecutionMode
    -- ^ Optional execution mode override for this agent
    , toolCallPolicyConfig :: Maybe ToolCallPolicyConfig
    -- ^ Optional tool-call policy configuration for this agent
    , asyncYieldStrategy :: Maybe AsyncYieldStrategy
    -- ^ When to hand control back to the LLM while async tool calls run
    -- (only used when @executionMode@ is asynchronous)
    , maxConcurrency :: Maybe Int
    -- ^ Maximum number of async tool calls running at once for this agent
    , asyncCallTimeoutSeconds :: Maybe Int
    -- ^ Give up on an async tool call that has run for this long
    , parameters :: Maybe [ParameterDecl]
    -- ^ Named holes this agent's tool bindings may refer to (see
    -- @todos/tool-partial-application.md@).
    , bindings :: Maybe [Binding]
    {- ^ Agent-level bindings (@todos/tool-partial-application.md@, §8.1):
    like toolbox-level bindings, but @tool@ matches the LLM-visible tool
    name directly, so bindings can target tools from any toolbox,
    including bash tools (which have no toolbox name to hang a
    toolbox-level binding on). Applied after toolbox-level bindings.
    -}
    , pauseCancelsCalls :: Maybe Bool
    -- ^ @todos/session-mailbox.md@ §4: whether a 'Control' 'Pause' also
    -- cancels this session's attached/running tool calls. Default 'False':
    -- they keep running, orphaned, the same as any other detached call.
    , resumeOnAnyMail :: Maybe Bool
    {- ^ @todos/session-mailbox.md@ §4: whether any mail (not only an
    explicit 'Control' 'Resume') is enough for 'postMessage' to accept a
    message into a paused session and run again. Default 'False'.
    -}
    , interruptCompletions :: Maybe Bool
    {- ^ @todos/session-mailbox.md@ R4/D5: whether an 'Interrupt'-priority
    envelope arriving while this agent's 'complete' is in flight cancels
    that completion and amends the head turn with the mail instead of
    waiting for it to finish. Opt-in: default 'False' leaves an in-flight
    completion running and the mail is picked up at the next R1\/R2.
    -}
    , mailInToolResult :: Maybe Bool
    {- ^ @todos/os-as-standalone-server.md@ Design §5 "What the LLM sees":
    for a provider that rejects a user message directly after tool
    results, R1 appends the folded mail as a trailing text block of the
    last tool result of a round of attached (sync) tool calls instead of
    a separate user message, with the same @[mail ...]@ header. Applies
    only when the turn being built follows tool calls; a plain user turn
    (no tool results) is unaffected, and detached\/deferred results
    already arrive as mail of their own. Default 'False'.
    -}
    , mailScope :: Maybe MailScope
    {- ^ @todos/session-mailbox.md@ §5 "Permissions": how far this agent's
    mail may reach, relative to its own place in session lineage. Default
    'MailScopeSubtree' when unset.
    -}
    , interruptScope :: Maybe MailScope
    {- ^ @todos/session-mailbox.md@ §5 "Permissions": how far this agent's
    'Interrupt' priority may reach. Default 'MailScopeChildren' when unset.
    -}
    , wakeOn :: Maybe [WakeOnKind]
    {- ^ @todos/session-mailbox.md@ §5 "Scheduling rule": which senders'
    mail alone may make this session runnable again when it is otherwise
    idle (paused, today, via @resumeOnAnyMail@ -- mail is still queued
    either way, this only gates whether it wakes the session by itself).
    Default @[\"user\", \"tool\", \"parent\", \"child\"]@ when unset.
    -}
    , streamResultEvents :: Maybe Int
    {- ^ @todos/bash-tools-v2.md@ §2.2: how many of its latest events the
    result of a @stream@ bash tool keeps (the count of the earlier ones is
    stated). Default 200 when unset.
    -}
    , helperCallModes :: Maybe [CallMode]
    {- ^ @todos/helper-call-modes.md@ §2: the call modes of every helper of
    this agent that does not say otherwise (a helper found through
    @toolDirectory@ has no reference to carry @call-modes@). Default
    @["return"]@ when unset.
    -}
    , maxDetachedHelpers :: Maybe Int
    {- ^ @todos/helper-call-modes.md@ §4.6: how many live (not deleted)
    detached helper sessions one session of this agent may have. Default 8.
    -}
    , narrowableHelpers :: Maybe Bool
    {- ^ Whether every helper of this agent whose reference has no
    @narrowable@ may be narrowed ('resolveNarrowable'). 'True' puts the
    narrowing arguments on the helpers' tools and gives the agent
    @describe_agent@ and @derive_agent@. Unset, the agent is offered none of
    it; 'False' also stops the bindings of an agent further up
    ('HelperNarrowing').
    -}
    , compaction :: Maybe CompactionConfig
    {- ^ @todos/helper-call-modes.md@ §6: when and how the runner compacts a
    session of this agent by itself. Unset: never by itself (the model's
    @compact@ capability and the user's request still work).
    -}
    , sessionSandbox :: Maybe SandboxSpec
    {- ^ @todos/session-sandbox.md@ §3: the execution environment each
    session of this agent carries (a podman container), whose life follows
    the session's. An agent that declares one fails to load on a host
    without a session sandbox backend (@--session-sandbox@).
    -}
    , budget :: Maybe BudgetConfig
    {- ^ @todos/buckette-integration.md@ §2.3: what this agent reports to
    buckette and, in @reserve@ mode, what each run holds. Unset: no budget
    code runs. An agent that declares one fails to load on a process
    without buckette configuration, unless @--no-budget@.
    -}
    , toolResultMaxBytes :: Maybe Int
    {- ^ The most UTF-8 bytes of one tool result's text that a request to
    the LLM carries. A longer one is sent as its first and last halves of
    that budget around a line saying how much was left out. The session
    keeps the whole result: the cut is made each time a request is built,
    so it also applies to results stored before it was set. Unset:
    'defaultToolResultMaxBytes'. @0@: no cap. See
    'effectiveToolResultMaxBytes'.
    -}
    , sendImages :: Maybe Bool
    {- ^ Whether requests to the LLM carry images (a tool's, or one the user
    attached). @false@, for a model that takes none: each is replaced by a
    short text. Unset or @true@: they are sent, and when the provider refuses
    the request it is made once more with the texts
    ("System.Agents.Session.OpenAI").
    -}
    , apiKeyParam :: Maybe Text
    {- ^ The LLM key is the one the person starting the session types: the
    name of a declared parameter (@secret@, @session@ scope, no default),
    instead of a key of the API keys file ('apiKeyId' is then @""@). Kept in
    the server's memory only and read by nothing but the call to the model
    ("System.Agents.TypedKey"). Works on @agents-server@ / @serve@ only.
    -}
    , runLimits :: Maybe RunLimits
    {- ^ What one run of this agent may do at most: completions, tokens,
    calls of a tool, tokens of one answer. Counted by this process, without
    buckette ("System.Agents.Budget.RunLimits"). Unset: no limit.
    -}
    , sessionNarrowing :: Maybe Bool
    {- ^ Whether who creates a session of this agent on @agents-server@ may
    take tools from it and add text after its system prompt, for that session
    only (@narrow@ on @POST \/v1\/sessions@, "System.Agents.Session.Narrow").
    Unset or @false@: such a request is refused.
    -}
    , modelTimeoutSeconds :: Maybe Int
    {- ^ How many seconds this agent's model may leave a request without an
    answer: the whole answer when it is not streamed; the first piece, then
    each next one, when it is ('System.Agents.HttpClient.newRuntimeWithin').
    Unset: 10 minutes for the answer to begin, and no limit after that. A
    helper has its own, from its own file.
    -}
    }
    deriving (Show, Eq, Generic)

{- | The cap on one tool result's text in an LLM request when an agent sets
no @toolResultMaxBytes@: 32 KiB, about 8k tokens of English or code. One
result then takes at most an eighth of a 64k-token context.
-}
defaultToolResultMaxBytes :: Int
defaultToolResultMaxBytes = 32768

-- | The most seconds @modelTimeoutSeconds@ may be: a day.
maxModelTimeoutSeconds :: Int
maxModelTimeoutSeconds = 86400

{- | The thinking the @claude-v1@ flavor asks for in every request. The
provider refuses a request whose cap on the answer is not above it.
-}
claudeThinkingTokens :: Int
claudeThinkingTokens = 10000

-- | An agent's cap on one tool result's text in an LLM request; 'Nothing' is no cap.
effectiveToolResultMaxBytes :: Agent -> Maybe Int
effectiveToolResultMaxBytes agent = case agent.toolResultMaxBytes of
    Nothing -> Just defaultToolResultMaxBytes
    Just 0 -> Nothing
    Just n -> Just n

{- | An agent's @compaction@ option (@todos/helper-call-modes.md@ §6):

> "compaction": { "trigger": { "contextBytes": 400000 },
>                 "summarizer": "self",
>                 "instructions": "Keep decisions, open tasks, file paths." }

'compactionContextBytes' is compared to the session's measured bytes
('System.Agents.Session.Types.sessionTotalBytes') before an LLM completion.
'compactionSummarizer' is @"self"@ (one completion of the agent itself, with
no tools; the default) or the slug of one of its helpers, called for its
answer.

Compaction works on the session as a whole and can't shrink one tool result
that is bigger than the model's context: the agent's @toolResultMaxBytes@
('effectiveToolResultMaxBytes') caps each result in the request instead.
-}
data CompactionConfig = CompactionConfig
    { compactionContextBytes :: Maybe Int
    , compactionSummarizer :: Maybe Text
    , compactionInstructions :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON CompactionConfig where
    toJSON cfg =
        Aeson.object $
            ["trigger" .= Aeson.object ["contextBytes" .= n] | Just n <- [cfg.compactionContextBytes]]
                ++ ["summarizer" .= s | Just s <- [cfg.compactionSummarizer]]
                ++ ["instructions" .= i | Just i <- [cfg.compactionInstructions]]

instance FromJSON CompactionConfig where
    parseJSON = Aeson.withObject "CompactionConfig" $ \v -> do
        trigger <- v .:? "trigger"
        bytes <- maybe (pure Nothing) (Aeson.withObject "CompactionConfig.trigger" (.:? "contextBytes")) trigger
        case bytes of
            Just n | n <= (0 :: Int) -> fail "compaction.trigger.contextBytes must be positive"
            _ -> pure ()
        CompactionConfig bytes <$> v .:? "summarizer" <*> v .:? "instructions"

-- | The summariser of an agent's compactions: 'Nothing' is the agent itself.
compactionSummarizerSlug :: Maybe CompactionConfig -> Maybe Text
compactionSummarizerSlug cfg = case cfg >>= (.compactionSummarizer) of
    Just "self" -> Nothing
    other -> other

-- | Custom JSON options for Agent - uses camelCase to match existing format
agentOptions :: Aeson.Options
agentOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = id
        , Aeson.omitNothingFields = True
        }

instance ToJSON Agent where
    toJSON = Aeson.genericToJSON agentOptions
    toEncoding = Aeson.genericToEncoding agentOptions

instance FromJSON Agent where
    parseJSON v = do
        agent <- Aeson.genericParseJSON agentOptions v
        case agent.toolResultMaxBytes of
            Just n | n < 0 -> fail "toolResultMaxBytes must be 0 (no cap) or positive"
            _ -> pure ()
        case agent.runLimits >>= (.rlMaxOutputTokens) of
            Just n
                | n <= claudeThinkingTokens
                , agent.flavor `elem` ["claude-v1", "ClaudeV1"] ->
                    fail ("runLimits.maxOutputTokens must be over " <> show claudeThinkingTokens <> " with flavor " <> Text.unpack agent.flavor <> ", which asks for that many tokens of thinking")
            _ -> pure ()
        case agent.modelTimeoutSeconds of
            Just n
                | n < 1 || n > maxModelTimeoutSeconds ->
                    fail ("modelTimeoutSeconds must be from 1 to " <> show maxModelTimeoutSeconds <> " (a day): it is " <> show n <> ". Leave it out for 10 minutes")
            _ -> pure ()
        pure agent

instance Ord Agent where
    compare a1 a2 = compare (slug a1) (slug a2)

{- | The builtin toolboxes of an agent with every file sandbox reference
replaced by the sandbox the agent declares under that name in
@fileSandboxes@. Every unknown reference is reported.
-}
resolveBuiltinToolboxSandboxes :: Agent -> Either [Text] [BuiltinToolboxDescription]
resolveBuiltinToolboxSandboxes agent =
    case [err | Left err <- results] of
        [] -> Right [tb | Right tb <- results]
        errs -> Left errs
  where
    named = fromMaybe Map.empty (fileSandboxes agent)
    results = map (resolveBuiltinToolboxSandbox named) (fromMaybe [] (builtinToolboxes agent))

data AgentDescription
    = AgentDescription Agent
    deriving (Show, Ord, Eq, Generic)

instance ToJSON AgentDescription where
    toJSON (AgentDescription val) =
        Aeson.object
            [ "tag" .= ("OpenAIAgentDescription" :: Text)
            , "contents" .= val
            ]

instance FromJSON AgentDescription where
    parseJSON = Aeson.withObject "AgentDescription" $ \v -> do
        tag <- v .: "tag"
        case (tag :: Text) of
            "OpenAIAgentDescription" ->
                AgentDescription <$> v .: "contents"
            _ -> fail "expecting OpenAIAgentDescription 'tag'"

