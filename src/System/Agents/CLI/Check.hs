{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Module for the 'check' command handler.

The check command validates agent configuration files and displays
information about loaded agents including their tools.

With @--probe@ (@todos/bash-tools-v2.md@ §1.5) it also runs the @check@ verb
of every bash tool the agents load, under the tool's real @runtime@, and
reports each one as @ok@, @failed@, @unverified@ or @skipped@, with what the
operator's @--sandbox@ resolved to for it; @--json@ prints that report as
JSON. A capability (§1.5) is reported with every backend probed, in the
order they are tried (after the operator's @--backend@), and its active
backend; any other bash tool binary is a capability of its own.

Exit codes: 1 when an agent does not load (the others are still reported);
with @--probe@, 2 when they load but a tool, or a required capability, has no
active backend; 0 otherwise.

This module uses OS-native structures for agent management.
-}
module System.Agents.CLI.Check (
    Trace (..),
    handleCheck,
    narrowingNeeds,
    printAgentCheck,
    ToolsOutputMode (..),
    CheckOptions (..),
) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (SomeAsyncException, SomeException (..), displayException, fromException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Foldable (for_)
import System.Agents.Budget.Agents (checkBudgetNeeds, probeAgents)
import System.Agents.Budget.Probe (ProbeAgent (..))
import qualified System.Agents.Budget.Probe as Budget
import qualified System.Agents.Budget.Run as Budget
import System.Agents.Budget.Types (RunLimits (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encode.Pretty as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text

import qualified Prod.Tracer as Prod
import qualified System.Agents.AgentTree as AgentTree
import qualified System.Agents.AgentTree.ToolPaths as ToolPaths
import qualified System.Agents.AgentFactory as AgentFactory
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import qualified System.Agents.FileLoader as FileLoader
import System.Agents.Session.AgentConfig (matchGlob)
import System.Agents.Session.Types (Decorator (..), GivenAddresses (..))
import qualified System.Agents.SessionStore as SessionStore
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.Base (Tool (..), ToolDef (..))
import qualified System.Agents.Tools.Bash as Bash
import qualified System.Agents.Tools.Params.Types as Params
import qualified System.Agents.Tools.ScriptCheck as ScriptCheck
import qualified System.Agents.Base as Base
import qualified System.Agents.Tools.Capability as Capability
import System.Agents.Tools.ScriptRuntime (ToolRuntimeConfig (..), getToolRuntimeConfig)
import System.FilePath (takeDirectory)
import qualified Data.List as List
import Data.Text (Text)
import System.Process (readProcessWithExitCode)
import qualified System.Agents.SessionSandbox.Backend as SandboxBackend
import qualified System.Agents.SessionSandbox.Podman as Podman
import qualified System.Agents.SessionSandbox.Spec as SandboxSpec

data Trace
    = AgentTreeTrace !AgentTree.TreeTrace
    | OneShotToolTrace !OneShotTool.Trace
    deriving (Show)

-- | How to display tool information in the check output
data ToolsOutputMode
    = -- | No tool information (default)
      ToolsNone
    | -- | List tool names in textual form
      ToolsList
    | -- | Show the JSON description of the internal representation
      ToolsAgentsExe
    | -- | Show the OpenAI.LLM JSON representation sent to LLM completion calls
      ToolsOpenAI
    deriving (Show, Eq)

-- | Options for the check command
data CheckOptions = CheckOptions
    { toolsOutputMode :: ToolsOutputMode
    , showConfig :: Bool
    -- ^ Print the agent file's JSON; for a @.tramaj@ template, the JSON it evaluates to.
    , probe :: Bool
    -- ^ Run every bash tool's @check@ verb and report it (@--probe@).
    , probeJson :: Bool
    -- ^ Print the probe report as JSON (@--json@, with @--probe@).
    }
    deriving (Show, Eq)

-- | Handle the check command: validate and display agent configuration
handleCheck ::
    Prod.Tracer IO Trace ->
    -- | Check options
    CheckOptions ->
    -- | Path to the API keys file
    FilePath ->
    -- | Operator-supplied parameter values (@--set@/@--pin@)
    Params.ProcessParams ->
    -- | Libraries @.tramaj@ agent files may import
    FileLoader.TemplateLibraries ->
    -- | List of agent files to check
    [FilePath] ->
    IO ()
handleCheck tracer opts apiKeysFile processParams templateLibraries agentFiles = do
    apiKeys <- AgentTree.readOpenApiKeysFile apiKeysFile
    loadFailed <- newIORef False
    scripts <- newIORef []
    capabilities <- newIORef []
    sandboxes <- newIORef []
    budgets <- newIORef []
    budgetSetting <- Budget.getBudgetSetting
    let quiet = opts.probe && opts.probeJson
        say = if quiet then Text.hPutStrLn stderr else Text.putStrLn
        loadError agentFile msg = do
            modifyIORef' loadFailed (const True)
            say (Text.pack agentFile <> ": error: " <> msg)

    forM_ agentFiles $ \agentFile -> reportingFailure (loadError agentFile) $ do
        when opts.showConfig $ printEvaluatedConfig (FileLoader.TemplateEnv templateLibraries processParams) agentFile
        AgentTree.withAgentTree
            AgentTree.Props
                { AgentTree.apiKeys = apiKeys
                , AgentTree.apiKeysFile = apiKeysFile
                , AgentTree.rootAgentFile = agentFile
                , AgentTree.interactiveTracer = AgentTree.tellingWarnings (\w -> say (Text.pack agentFile <> ": warning: " <> w)) (Prod.contramap AgentTreeTrace tracer)
                , AgentTree.agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool (Prod.contramap OneShotToolTrace tracer) (AgentFactory.fileAgentDeps SessionStore.defaultSessionStore apiKeys)
                , AgentTree.sessionCatalog = SessionStore.fileCatalog SessionStore.defaultSessionStore
                , AgentTree.processParams = processParams
                , AgentTree.templateLibraries = templateLibraries
                , AgentTree.sessionValues = Nothing
                }
            $ \result -> case result of
                AgentTree.Errors errs ->
                    mapM_ (\e -> loadError agentFile (AgentTree.formatLoadingError e Map.empty)) errs
                AgentTree.Initialized tree -> do
                    -- @todos/buckette-integration.md@ §8.1: a budget that
                    -- cannot work on this process is a load error.
                    budgetErrors <- checkBudgetNeeds (AgentTree.osTreeRoot tree)
                    mapM_ (\e -> loadError agentFile ("budget: " <> e)) budgetErrors
                    let root = AgentTree.osTreeRoot tree
                    unmatched <- (<>) <$> unmatchedRunLimits root <*> unmatchedAddressRules root
                    narrowing <- narrowingNeeds root
                    forM_ (unmatched <> narrowing) $ \w -> say (Text.pack agentFile <> ": warning: " <> w)
                    -- Print agent check information
                    unless quiet $ printAgentCheckOS opts tree
                    when opts.probe $ do
                        found <- treeBashScripts tree
                        modifyIORef' scripts (<> found)
                        declared <- treeCapabilities tree
                        modifyIORef' capabilities (<> declared)
                        modifyIORef' sandboxes (<> treeSandboxes tree)
                        case budgetSetting of
                            Budget.BudgetOn env -> do
                                found' <- probeAgents env (AgentTree.osTreeRoot tree)
                                modifyIORef' budgets (<> found')
                            _ -> pure ()

    when opts.probe $ do
        failed <- readIORef loadFailed
        found <- readIORef scripts
        caps <- List.nub <$> readIORef capabilities
        binaryReports <- forM (ScriptCheck.toolBinaries found) $ \(desc, names) -> do
            r <- ScriptCheck.probeScript names desc
            pure (ScriptCheck.capabilityReport r.probeName [r])
        capReports <- forM caps probeCapabilityDescription
        let reports = binaryReports <> map snd capReports
        -- §8.2: the budgets, asked of buckette (only when it is configured).
        budgetFindings <- case budgetSetting of
            Budget.BudgetOn env -> do
                agents <- List.nubBy (\a b -> a.paSlug == b.paSlug) <$> readIORef budgets
                Just <$> Budget.probe env.beLedger env.beConfig agents
            _ -> pure Nothing
        if opts.probeJson
            then case budgetFindings of
                Nothing -> LBS8.putStrLn (Aeson.encodePretty reports)
                Just fs -> LBS8.putStrLn (Aeson.encodePretty (Aeson.object ["tools" Aeson..= reports, "budgets" Aeson..= fs]))
            else do
                printProbeReport binaryReports capReports
                for_ budgetFindings $ \fs -> do
                    Text.putStrLn ""
                    Text.putStrLn "**Budgets:**"
                    Text.putStr (Budget.renderFindings fs)
        sandboxReport <- probeSessionSandboxes . List.nub =<< readIORef sandboxes
        let sandboxLines = [(ok, line) | (ok, line) <- sandboxReport]
        unless (null sandboxLines) $
            if opts.probeJson
                then forM_ sandboxLines $ \(_, line) -> Text.hPutStrLn stderr line
                else do
                    Text.putStrLn ""
                    Text.putStrLn "**Session sandboxes:**"
                    forM_ sandboxLines $ \(_, line) -> Text.putStrLn ("- " <> line)
        let missing =
                not (all fst sandboxLines)
                    || not (all ScriptCheck.hasActiveBackend binaryReports)
                    || or [Base.capabilityIsRequired c && not (ScriptCheck.hasActiveBackend r) | (c, r) <- capReports]
                    || maybe False Budget.probeFailed budgetFindings
        if failed
            then exitWith (ExitFailure 1)
            else when missing $ exitWith (ExitFailure 2)

    failed <- readIORef loadFailed
    when failed $ exitWith (ExitFailure 1)
  where
    -- An exception while loading one file must not hide the other files.
    reportingFailure :: (Text -> IO ()) -> IO () -> IO ()
    reportingFailure report act =
        try act >>= \case
            Right () -> pure ()
            Left e@(SomeException err)
                | Just (async :: SomeAsyncException) <- fromException e -> throwIO async
                | otherwise -> report (Text.pack (displayException err))

-- | Probes every backend (an absolute path) of a capability, in the order they are tried.
probeCapabilityDescription :: Base.CapabilityDescription -> IO (Base.CapabilityDescription, ScriptCheck.CapabilityReport)
probeCapabilityDescription cap = do
    cfg <- getToolRuntimeConfig
    backends <- Capability.loadBackendsWith cfg Prod.silent cap.capBackends
    report <- Capability.probeCapability cfg cap.capName (Capability.orderBackends cfg.backendOverrides cap.capName backends)
    pure (cap, report)

-- | The images every agent of the tree declares in @sessionSandbox@, with the agent.
treeSandboxes :: AgentTree.OSAgentTree -> [(Text, Text)]
treeSandboxes tree =
    [ (Base.slug node.osNodeConfig, spec.specImage)
    | node <- Map.elems (AgentTree.osTreeNodes tree)
    , Just spec <- [Base.sessionSandbox node.osNodeConfig]
    ]

{- | @todos/session-sandbox.md@ §10, @check --probe@: the podman backend
(available, rootless) and each declared image, present in the local store.
A line per item; 'False' fails the probe (exit 2).
-}
probeSessionSandboxes :: [(Text, Text)] -> IO [(Bool, Text)]
probeSessionSandboxes [] = pure []
probeSessionSandboxes declared = do
    let backend = Podman.podmanBackend (Podman.defaultPodmanConfig (SandboxBackend.SandboxHostId "check"))
    support <- SandboxBackend.sbProbe backend
    let rootless = maybe "" (\r -> if r then ", rootless" else ", rootful") support.bsRootless
        backendLine = case support.bsAvailable of
            Right () -> (True, "backend podman: ok" <> rootless <> ", snapshots " <> Text.intercalate "," [Text.toLower (Text.drop (Text.length "Snapshot") (Text.pack (show k))) | k <- support.bsSnapshotKinds])
            Left why -> (False, "backend podman: unavailable: " <> why)
    imageLines <- case support.bsAvailable of
        Left _ -> pure []
        Right () -> forM declared $ \(agent, image) -> do
            (code, _, _) <- readProcessWithExitCode "podman" ["image", "exists", Text.unpack image] ""
            pure $ case code of
                ExitSuccess -> (True, "agent " <> agent <> ": image " <> image <> " present")
                ExitFailure _ -> (False, "agent " <> agent <> ": image " <> image <> " not in the local store (podman pull " <> image <> ")")
    pure (backendLine : imageLines)

-- | Every capability declared by any agent of the tree, its backends by absolute paths.
treeCapabilities :: AgentTree.OSAgentTree -> IO [Base.CapabilityDescription]
treeCapabilities tree =
    sequence
        [ (\(cap, _, _) -> cap) <$> ToolPaths.resolveBackends (takeDirectory node.osNodeFile) c
        | node <- Map.elems (AgentTree.osTreeNodes tree)
        , Base.Capability c <- maybe [] id (Base.bashToolboxes node.osNodeConfig)
        ]

{- | Every bash tool loaded by any agent of the tree, except the active
backends of capabilities, which are reported with their capability.
-}
treeBashScripts :: AgentTree.OSAgentTree -> IO [Bash.ScriptDescription]
treeBashScripts tree = do
    perNode <- forM (Map.elems (AgentTree.osTreeNodes tree)) $ \node -> do
        tools <- readTVarIO (AgentTree.osNodeTools node)
        let capNames = [c.capName | Base.Capability c <- maybe [] id (Base.bashToolboxes node.osNodeConfig)]
        pure
            [ script
            | tool <- tools
            , BashTool script <- [tool.innerTool.toolDef]
            , script.scriptInfo.scriptSlug `notElem` capNames
            ]
    pure (concat perNode)

printProbeReport :: [ScriptCheck.CapabilityReport] -> [(Base.CapabilityDescription, ScriptCheck.CapabilityReport)] -> IO ()
printProbeReport binaries caps = do
    Text.putStrLn ""
    Text.putStrLn "**Probes:**"
    when (null binaries && null caps) $ Text.putStrLn "(no bash tools)"
    forM_ binaries $ \c -> forM_ c.capabilityBackends $ \p ->
        Text.putStrLn ("- " <> ScriptCheck.renderProbeLine p)
    forM_ caps $ \(cap, c) -> do
        Text.putStrLn $
            "- capability "
                <> c.capabilityName
                <> (if Base.capabilityIsRequired cap then "" else " (optional)")
                <> ": "
                <> maybe "no active backend" ("active " <>) c.capabilityActive
        forM_ c.capabilityBackends $ \p ->
            Text.putStrLn ("  - " <> ScriptCheck.renderProbeLine p)

{- | Print the JSON an agent file holds, as loading sees it: a @.tramaj@
template is evaluated first. A file that does not load prints nothing here;
loading reports the error.
-}
printEvaluatedConfig :: FileLoader.TemplateEnv -> FilePath -> IO ()
printEvaluatedConfig env agentFile = do
    result <- FileLoader.readAgentValueFile env agentFile
    case result of
        Left _ -> pure ()
        Right (value, _) -> LBS8.putStrLn (Aeson.encodePretty value)

{- | The tools that @runLimits.toolCalls@ names and the agent does not have: a
misspelled name limits nothing. A tool that a client declares for its session
is not known here, so this is no error.
-}
unmatchedRunLimits :: AgentTree.OSAgentNode -> IO [Text]
unmatchedRunLimits node = do
    tools <- readTVarIO (AgentTree.osNodeTools node)
    let cfg = AgentTree.osNodeConfig node
        known = [(declareTool t).toolDescriptionName.getToolName | t <- tools]
        limited = maybe [] (Map.keys . (.rlToolCalls)) (Base.runLimits cfg)
        own = ["agent " <> cfg.slug <> ": runLimits.toolCalls." <> name <> ": the agent has no tool of that name (fine when a client declares it for its sessions)" | name <- limited, name `notElem` known]
    (own <>) . concat <$> mapM unmatchedRunLimits (AgentTree.osNodeChildren node)

{- | The @givenAddresses@ rules that match no tool of their agent, or name a
source it does not have: a misspelled name guards nothing, or refuses all. A
tool that a client declares for its session is not known here, so this is no
error.
-}
unmatchedAddressRules :: AgentTree.OSAgentNode -> IO [Text.Text]
unmatchedAddressRules node = do
    tools <- readTVarIO (AgentTree.osNodeTools node)
    let cfg = AgentTree.osNodeConfig node
        known = [name | t <- tools, let ToolName name = (declareTool t).toolDescriptionName]
        warn what = "agent " <> Base.slug cfg <> ": givenAddresses: " <> what <> " (fine when a client declares it for its sessions)"
        own =
            concat
                [ [warn ("no tool of the agent matches \"" <> glob <> "\"") | Just glob <- [Base.wmTool (Base.twrMatch w)], not (any (matchGlob glob) known)]
                    <> [warn ("\"from\" names " <> name <> ", which the agent does not have") | name <- gaFrom rule, name `notElem` known]
                | Just policy <- [Base.toolCallPolicyConfig cfg]
                , w <- Base.tpcWrappers policy
                , WithGivenAddresses rule <- Base.twrDecorators w
                ]
    (own <>) . concat <$> mapM unmatchedAddressRules (AgentTree.osNodeChildren node)

{- | The agents that look written for narrowing their helpers and do not ask
for it, which is off unless @narrowableHelpers@ or a reference's @narrowable@
says otherwise:

* the agent's file names @describe_agent@ or @derive_agent@, and it has
  neither;
* a helper has a required parameter without a value: without a @with@ in the
  reference, only a @with@ in the model's own call would fill it.

An agent whose files say @false@ themselves is left alone.
-}
narrowingNeeds :: AgentTree.OSAgentNode -> IO [Text]
narrowingNeeds root = List.nub <$> go root
  where
    go node = do
        tools <- readTVarIO (AgentTree.osNodeTools node)
        let cfg = AgentTree.osNodeConfig node
            helpers = [(child, refTo cfg child) | child <- AgentTree.osNodeChildren node]
            unsaid = [(child, ref) | (child, ref) <- helpers, Base.resolveNarrowable (Base.extraAgentNarrowable =<< ref) (Base.narrowableHelpers cfg) == Base.NarrowingNotOffered]
            known = [name | t <- tools, let ToolName name = (declareTool t).toolDescriptionName]
            written = Text.decodeUtf8Lenient (LBS8.toStrict (Aeson.encode cfg))
            named = [name | name <- ["describe_agent", "derive_agent"], name `Text.isInfixOf` written, ("io_" <> name) `notElem` known]
            warn what = "agent " <> cfg.slug <> ": " <> what <> "; narrowing helpers is off unless the agent file sets \"narrowableHelpers\": true"
            unknownTools = [warn ("it names " <> Text.intercalate " and " named <> ", which it does not have") | not (null named), not (null unsaid)]
        unfilled <- forM [child | (child, ref) <- unsaid, Nothing <- [Base.extraAgentWith =<< ref]] $ \child -> do
            resolved <- readTVarIO (AgentTree.osNodeParams child)
            let childCfg = AgentTree.osNodeConfig child
                open =
                    [ Params.paramName d
                    | d <- maybe [] id (Base.parameters childCfg)
                    , Params.paramRequired d
                    , Params.paramScope d == Params.ScopeSession
                    , Base.apiKeyParam childCfg /= Just (Params.paramName d)
                    , not (Map.member (Params.paramName d) resolved)
                    ]
            pure [warn ("nothing fills the required parameter(s) " <> Text.intercalate ", " open <> " of its helper " <> childCfg.slug <> " (a \"with\" in the reference would)") | not (null open)]
        below <- mapM go (AgentTree.osNodeChildren node)
        pure (unknownTools <> concat unfilled <> concat below)
    refTo cfg child = List.find (\r -> Base.extraAgentSlug r == Base.slug (AgentTree.osNodeConfig child)) (maybe [] id (Base.extraAgents cfg))

-- | Print agent check information using OS-native structures
printAgentCheckOS :: CheckOptions -> AgentTree.OSAgentTree -> IO ()
printAgentCheckOS opts tree = do
    let rootNode = AgentTree.osTreeRoot tree

    -- Get tools from OS-native TVar
    tools <- readTVarIO (AgentTree.osNodeTools rootNode)
    let toolCount = length tools

    -- Access agent info from the node
    let agent = rootNode.osNodeConfig
    Text.putStrLn $
        agent.slug
            <> ": "
            <> agent.announce
            <> " ("
            <> Text.pack (show toolCount)
            <> " tools"
            <> (if agent.sessionNarrowing == Just True then ", a session may be narrowed" else "")
            <> maybe "" (\s -> ", " <> Text.pack (show s) <> " s for the model to answer") agent.modelTimeoutSeconds
            <> ")"

    -- Print tool information based on the selected mode
    case opts.toolsOutputMode of
        ToolsNone -> pure ()
        ToolsList -> printToolsList tools
        ToolsAgentsExe -> printToolsAgentsExe tools
        ToolsOpenAI -> printToolsOpenAI tools

-- | Display agent check information (public API preserved for compatibility)
printAgentCheck :: CheckOptions -> AgentTree.AgentConfigTree -> IO ()
printAgentCheck opts configTree = do
    -- For backward compatibility, use a minimal display
    let agent = configTree.agentConfig
    Text.putStrLn $ agent.slug <> ": " <> agent.announce

    case opts.toolsOutputMode of
        ToolsNone -> pure ()
        _ -> Text.putStrLn "(Tool details require full agent loading)"

-- | Print tools as a simple list
printToolsList :: [ToolRegistration] -> IO ()
printToolsList tools = do
    Text.putStrLn ""
    Text.putStrLn "**Tools:**"
    forM_ tools $ \tool -> do
        let toolDecl = declareTool tool
        let name = toolDecl.toolDescriptionName.getToolName
        let desc = toolDecl.toolDescriptionText
        Text.putStrLn $ "- **" <> name <> "**: " <> desc
    Text.putStrLn ""

-- | Print tools as agents-exe JSON representation
printToolsAgentsExe :: [ToolRegistration] -> IO ()
printToolsAgentsExe tools = do
    Text.putStrLn ""
    Text.putStrLn "<details>"
    Text.putStrLn "<summary>agents-exe tool representation</summary>"
    Text.putStrLn ""
    Text.putStrLn "```json"
    forM_ tools $ \tool -> do
        let toolDecl = declareTool tool
        let jsonVal =
                Aeson.object
                    [ "name" Aeson..= toolDecl.toolDescriptionName.getToolName
                    , "description" Aeson..= toolDecl.toolDescriptionText
                    , "paramProperties" Aeson..= toolDecl.toolDescriptionParamProperties
                    ]
        LBS8.putStrLn $ Aeson.encodePretty jsonVal
    Text.putStrLn "```"
    Text.putStrLn "</details>"
    Text.putStrLn ""

-- | Print tools as OpenAI LLM JSON representation
printToolsOpenAI :: [ToolRegistration] -> IO ()
printToolsOpenAI tools = do
    Text.putStrLn ""
    Text.putStrLn "<details>"
    Text.putStrLn "<summary>OpenAI LLM tool representation</summary>"
    Text.putStrLn ""
    Text.putStrLn "```json"
    let openAiTools = map declareTool tools
    LBS8.putStrLn $ Aeson.encodePretty openAiTools
    Text.putStrLn "```"
    Text.putStrLn "</details>"
    Text.putStrLn ""
