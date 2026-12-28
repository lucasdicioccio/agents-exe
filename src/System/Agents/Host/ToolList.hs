{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The tools an agent, or one session of it, can call right now: what
@GET \/v1\/agents\/:slug\/tools@ and @GET \/v1\/sessions\/:id\/tools@ answer,
and what the serve web UI's Tools panel draws.

Everything is read at the time of the call, nothing is cached:

* the node's registered tools ('osNodeTools'), which a toolbox still
  loading or a stored agent replaced over the API changes;
* for a session, the tools it declared for itself, its activation state
  (@meta_activate_tool@ / @meta_deactivate_tool@ calls in its turns) and
  its parameter values, which hide again an @whenUnbound: "expose"@
  argument once bound ("System.Agents.Combinators.ProgressiveDisclosure");
* each MCP server's tool list as the server last gave it ('osNodeMcpServers'),
  which follows @notifications/tools/list_changed@ (or a poll every 30
  seconds for a server that does not announce changes). The agent keeps
  the tools registered when it was loaded, so a tool the server added since
  is listed under 'mstNotRegistered', and one it dropped under
  'mstNoLongerListed'; neither is hidden.
-}
module System.Agents.Host.ToolList (
    ToolList (..),
    ToolEntry (..),
    McpServerTools (..),
    agentToolList,
    sessionToolList,

    -- * Building blocks
    ToolContext (..),
    describeTools,
    toolSource,
) where

import Control.Concurrent.Async (poll)
import Control.Concurrent.STM (readTVarIO)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Digest.Pure.MD5 (md5)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import System.FilePath (takeFileName)

import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import qualified System.Agents.Budget.Run as Budget
import System.Agents.Budget.Types (ResourceDecl (..))
import System.Agents.Combinators.ProgressiveDisclosure (Disclosure (..), discloseTools)
import System.Agents.Host (Host (..), lookupAgent)
import System.Agents.AgentFactory (AgentDeps (..))
import System.Agents.Host.Runner (RunnerError (..), SessionRunner, SessionToolSetup (..), sessionToolSetup)
import System.Agents.Session.Base (Session (..), SessionId (..), TurnId (..))
import qualified System.Agents.SessionSandbox.Mcp as SessionMcp
import System.Agents.SessionSandbox.Spec (SandboxSpec (..))
import System.Agents.SessionStore (SessionMeta (..))
import System.Agents.ToolRegistration (ToolRegistration (..), mcp2LLMName, toolDeclaredBackground, toolDeclaredResources)
import System.Agents.ToolSchema (ParamProperty (..), ToolDescription (..), ToolName (..), jsonSchema)
import System.Agents.Tools.Activation (Activation)
import System.Agents.Tools.Base (Tool (..), ToolDef (..))
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.Isolated (isolatesToolDef)
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.Tools.Params.Types (Params)
import System.Agents.Tools.ScriptRuntime (RunAs (..), ScriptRuntime (..))
import System.Agents.Tools.ScriptTypes (ScriptDescription (..), scriptRuntimeOf)

-- | One agent's or one session's tools, as of 'tlAt'.
data ToolList = ToolList
    { tlAgent :: Text
    , tlSession :: Maybe SessionId
    , tlAt :: UTCTime
    , tlTools :: [ToolEntry]
    -- ^ The meta tools first, then the registrations in load order.
    , tlMcpServers :: [McpServerTools]
    , tlSandbox :: Maybe Text
    -- ^ The image of the agent's session sandbox, if it has one.
    , tlLive :: Bool
    {- ^ For a session: whether this process holds its built agent now
    (otherwise the list is what the next run would build). Always 'False'
    for an agent.
    -}
    }

-- | One tool.
data ToolEntry = ToolEntry
    { teName :: Text
    -- ^ The name the model calls it by.
    , teDescription :: Text
    , teSourceKind :: Text
    {- ^ @bash@, @mcp@, @openapi@, @postgrest@, @helper@ (a sub-agent),
    @builtin@, @lua@, @skill@, @declared@, @session@ (declared on the
    session) or @meta@ (progressive disclosure).
    -}
    , teSourceName :: Maybe Text
    -- ^ The toolbox, MCP server, script file or helper slug, when there is one.
    , teParameters :: Aeson.Value
    -- ^ The JSON Schema of its arguments, as the model is given it.
    , teActivation :: Maybe Activation
    , teActive :: Bool
    {- ^ Whether the model is given it now: 'False' for a tool of an
    on-demand toolgroup that is not activated (for an agent: in a new
    session).
    -}
    , teIsolated :: Bool
    -- ^ Its calls run outside the server process (@--isolate-tools@).
    , teRunAs :: Maybe Text
    -- ^ @runtime.run_as@ of a bash tool: @user@ or @user:group@.
    , teBudgeted :: Bool
    -- ^ Its calls go through the agent's budget (the agent has one and buckette is on).
    , teResources :: [Text]
    -- ^ The resources the tool declares for its calls (bash @resources@, MCP @_meta@).
    , teBackground :: Bool
    -- ^ A bash tool declaring @process.background@: its calls run asynchronously.
    , teDeferred :: Bool
    -- ^ Declared by schema only: its calls always wait for a continuation.
    }

-- | One MCP server of the agent, and its tool list as the server last gave it.
data McpServerTools = McpServerTools
    { mstName :: Text
    , mstRuns :: Text
    -- ^ @host@ (one server for the agent) or @sandbox@ (one per session, in its sandbox).
    , mstRunning :: Maybe Bool
    {- ^ A host server: whether its connection is up. A sandbox server, for a
    session: whether that session's own server runs. 'Nothing' for a
    sandbox server of an agent (no session, no server).
    -}
    , mstListed :: [Text]
    -- ^ The names the model would call the listed tools by.
    , mstNotRegistered :: [Text]
    -- ^ Listed by the server since the agent was loaded: the agent does not have them.
    , mstNoLongerListed :: [Text]
    -- ^ Registered when the agent was loaded, and no longer listed by the server.
    }

instance Aeson.ToJSON ToolList where
    toJSON t =
        Aeson.object
            [ "agent" .= t.tlAgent
            , "session_id" .= fmap (\(SessionId u) -> UUID.toText u) t.tlSession
            , "at" .= t.tlAt
            , "live" .= t.tlLive
            , "sandbox" .= t.tlSandbox
            , "tools" .= t.tlTools
            , "mcp_servers" .= t.tlMcpServers
            , "fingerprint" .= fingerprint t
            ]

instance Aeson.ToJSON ToolEntry where
    toJSON e =
        Aeson.object
            [ "name" .= e.teName
            , "description" .= e.teDescription
            , "source" .= Aeson.object ["kind" .= e.teSourceKind, "name" .= e.teSourceName]
            , "parameters" .= e.teParameters
            , "activation" .= e.teActivation
            , "active" .= e.teActive
            , "isolated" .= e.teIsolated
            , "run_as" .= e.teRunAs
            , "budgeted" .= e.teBudgeted
            , "resources" .= e.teResources
            , "background" .= e.teBackground
            , "deferred" .= e.teDeferred
            ]

instance Aeson.ToJSON McpServerTools where
    toJSON m =
        Aeson.object
            [ "name" .= m.mstName
            , "runs" .= m.mstRuns
            , "running" .= m.mstRunning
            , "listed" .= m.mstListed
            , "not_registered" .= m.mstNotRegistered
            , "no_longer_listed" .= m.mstNoLongerListed
            ]

{- | A digest of everything but the time: equal fingerprints, equal lists.
A client polling the list redraws only when it changes.
-}
fingerprint :: ToolList -> Text
fingerprint t =
    Text.pack . show . md5 . Aeson.encode $
        Aeson.object ["tools" .= t.tlTools, "mcp_servers" .= t.tlMcpServers, "live" .= t.tlLive, "sandbox" .= t.tlSandbox]

-------------------------------------------------------------------------------
-- Reading
-------------------------------------------------------------------------------

-- | A root agent's tools, as a new session of it would get them; 'Nothing' for an unknown slug.
agentToolList :: Host -> Text -> IO (Maybe ToolList)
agentToolList host slug =
    lookupAgent host slug >>= \case
        Nothing -> pure Nothing
        Just node -> do
            params <- readTVarIO node.osNodeParams
            Just <$> buildToolList host node Nothing emptySession params [] False

-- | A session's tools now: its agent's, its own, as its turns and parameters leave them.
sessionToolList :: Host -> SessionRunner -> SessionId -> IO (Either RunnerError ToolList)
sessionToolList host runner sid =
    sessionToolSetup runner sid >>= \case
        Left err -> pure (Left err)
        Right setup -> Right <$> buildToolList host setup.stsNode (Just (sid, setup.stsMeta)) setup.stsSession setup.stsParams setup.stsSessionTools setup.stsLive

buildToolList :: Host -> OSAgentNode -> Maybe (SessionId, SessionMeta) -> Session -> Params -> [ToolRegistration] -> Bool -> IO ToolList
buildToolList host node mSession session params sessionTools live = do
    nodeRegs <- readTVarIO node.osNodeTools
    exposeBindings <- readTVarIO node.osNodeExposeBindings
    servers <- readTVarIO node.osNodeMcpServers
    budgetOn <-
        Budget.getBudgetSetting >>= \case
            Budget.BudgetOn _ -> pure True
            _ -> pure False
    -- As 'System.Agents.AgentFactory.buildAgent': a session tool whose name
    -- the node already has is left out.
    let nodeNames = Set.fromList (map registrationName nodeRegs)
        regs = nodeRegs <> filter (\r -> not (registrationName r `Set.member` nodeNames)) sessionTools
        disclosure = discloseTools session params exposeBindings regs
        cfg = node.osNodeConfig
        ctx =
            ToolContext
                { tcIsolated = isJust host.hostDeps.adToolIsolation
                , tcBudgeted = budgetOn && isJust (Base.budget cfg)
                , tcMcpServers = map (.name) servers
                }
    mcp <- mapM (describeServer (fst <$> mSession) nodeRegs) servers
    now <- getCurrentTime
    pure
        ToolList
            { tlAgent = maybe (Base.slug cfg) (fromMaybe (Base.slug cfg) . (.smAgent) . snd) mSession
            , tlSession = fst <$> mSession
            , tlAt = now
            , tlTools = describeTools ctx disclosure
            , tlMcpServers = mcp
            , tlSandbox = (.specImage) <$> Base.sessionSandbox cfg
            , tlLive = live
            }

describeServer :: Maybe SessionId -> [ToolRegistration] -> McpToolbox.Toolbox -> IO McpServerTools
describeServer mSid regs box = do
    listedNow <- readTVarIO box.toolsList
    running <- case (box.sessionResolver, mSid) of
        (Nothing, _) -> Just . isNothing <$> poll box.job
        (Just _, Just sid) -> Just . (box.name `elem`) <$> SessionMcp.runningSessionMcp sid
        (Just _, Nothing) -> pure Nothing
    let listed = map (getToolName . mcp2LLMName box) listedNow
        registered = [n | r <- regs, MCPTool _ <- [r.innerTool.toolDef], let n = registrationName r, ownedBy n]
        ownedBy n = ("mcp_" <> box.name <> "_") `Text.isPrefixOf` n
    pure
        McpServerTools
            { mstName = box.name
            , mstRuns = if isJust box.sessionResolver then "sandbox" else "host"
            , mstRunning = running
            , mstListed = listed
            , mstNotRegistered = filter (`notElem` registered) listed
            , mstNoLongerListed = filter (`notElem` listed) registered
            }

-------------------------------------------------------------------------------
-- Describing
-------------------------------------------------------------------------------

-- | What decides the flags of a tool, beyond the tool itself.
data ToolContext = ToolContext
    { tcIsolated :: Bool
    -- ^ The host runs bash and MCP tool calls outside its process.
    , tcBudgeted :: Bool
    -- ^ The agent has a budget, and the process has buckette on.
    , tcMcpServers :: [Text]
    -- ^ The names of the agent's MCP servers, to tell which one a tool is from.
    }

-- | The entries of a 'Disclosure': its meta tools, then every registration.
describeTools :: ToolContext -> Disclosure -> [ToolEntry]
describeTools ctx d =
    [describeTool ctx True r | r <- d.disclosedMeta]
        <> [describeTool ctx active r | (r, active) <- d.disclosedTools]

describeTool :: ToolContext -> Bool -> ToolRegistration -> ToolEntry
describeTool ctx active reg =
    ToolEntry
        { teName = name
        , teDescription = reg.declareTool.toolDescriptionText
        , teSourceKind = kind
        , teSourceName = source
        , teParameters = schemaOf reg.declareTool.toolDescriptionParamProperties
        , teActivation = reg.toolActivation
        , teActive = active
        , teIsolated = ctx.tcIsolated && isolatesToolDef def
        , teRunAs = runAs
        , teBudgeted = ctx.tcBudgeted
        , teResources = case toolDeclaredResources reg of
            Just (_, Right decls) -> map (.rdName) decls
            _ -> []
        , teBackground = isJust (toolDeclaredBackground reg)
        , teDeferred = case def of
            DeclaredTool _ -> True
            _ -> False
        }
  where
    name = registrationName reg
    def = reg.innerTool.toolDef
    (kind, source) = toolSource ctx.tcMcpServers name def
    runAs = case def of
        BashTool script -> do
            rt <- scriptRuntimeOf script.scriptInfo
            ra <- rt.runtimeRunAs
            pure (ra.runAsUser <> maybe "" (":" <>) ra.runAsGroup)
        _ -> Nothing

{- | Where a tool comes from: a kind and, when there is one, the toolbox,
server, script or helper. Tools built as IO scripts (OpenAPI and PostgREST
operations, helpers, the helper-management tools) are told apart by the
prefix of their name, which their toolbox sets.
-}
toolSource :: [Text] -> Text -> ToolDef -> (Text, Maybe Text)
toolSource servers name = \case
    BashTool script -> ("bash", Just (Text.pack (takeFileName script.scriptPath)))
    MCPTool _ ->
        -- The longest server name that prefixes the tool's: "a_b" wins over "a".
        case sortOn (Down . Text.length) [s | s <- servers, ("mcp_" <> s <> "_") `Text.isPrefixOf` name] of
            (s : _) -> ("mcp", Just s)
            [] -> ("mcp", Nothing)
    IOTool io
        | Just slug <- Text.stripPrefix "prompt_agent_" io.ioSlug -> ("helper", Just slug)
        | "openapi_" `Text.isPrefixOf` io.ioSlug -> ("openapi", Nothing)
        | "postgrest_" `Text.isPrefixOf` io.ioSlug -> ("postgrest", Nothing)
        | otherwise -> ("builtin", Just io.ioSlug)
    OpenAPITool box _ -> ("openapi", Just box)
    PostgRESTool box _ -> ("postgrest", Just box)
    SqliteTool _ -> ("builtin", Just "sqlite")
    SystemTool _ -> ("builtin", Just "system")
    DeveloperTool _ -> ("builtin", Just "developer")
    LuaTool box _ -> ("lua", Just box)
    MetaTool op -> ("meta", Just op)
    SkillScriptTool _ -> ("skill", Nothing)
    DeclaredTool box
        | box == "session" -> ("session", Nothing)
        | otherwise -> ("declared", Just box)

-- | The JSON Schema of a tool's arguments, as 'jsonSchema' gives it to the model.
schemaOf :: [ParamProperty] -> Aeson.Value
schemaOf props =
    Aeson.object
        [ "type" .= ("object" :: Text)
        , "properties" .= Map.fromList [(p.propertyKey, Aeson.object (jsonSchema p)) | p <- props]
        , "required" .= [p.propertyKey | p <- props, p.propertyRequired]
        ]

registrationName :: ToolRegistration -> Text
registrationName r = getToolName r.declareTool.toolDescriptionName

-- | A session with no turns: what an agent's new session starts from.
emptySession :: Session
emptySession = Session [] (SessionId UUID.nil) Nothing (TurnId UUID.nil) (Just 1) Nothing 0 Nothing
