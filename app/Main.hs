{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Main entry point for the agents-exe executable.

This module handles command-line argument parsing and dispatches to
the appropriate command handlers. The actual command logic is implemented
in separate modules under 'System.Agents.CLI'.
-}
module Main where

import System.Agents.Budget.Options (BudgetCommand (..), parseBudgetCommand, parseBudgetFlags, runBudgetInit, runBudgetStatus, setupBudget, shutdownBudget)
import System.Agents.Budget.Types (BucketteConfig, BudgetFlags)
import Control.Exception (SomeException, displayException, finally, handle, try)
import Control.Monad (unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encode.Pretty as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Functor.Contravariant.Divisible (choose)
import Data.Map (Map)
import Data.Maybe (isJust)
import System.Environment (getArgs)
import qualified Data.Map as Map
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.Text.IO as Text
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Options.Applicative
import qualified Prod.Tracer as Prod
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hPutStr, hPutStrLn, hSetBuffering, stderr, stdout)

import System.Agents.ApiKeys (ApiKeysFileError (..))
import System.Agents.Base (Agent (..), AgentDescription (..), ExtraAgentRef (..))
import System.Agents.Tools.Params.Types (ProcessParams, ProcessValue (..))
import qualified System.Agents.Tools.ScriptRuntime as ScriptRuntime
import System.Agents.Tools.ScriptRuntime.Options (parseToolRuntimeOptions)
import qualified System.Agents.Tools.Landlock as Landlock
import System.Agents.CLI.Aliases (AliasDefinition)
import System.Agents.CLI.Base (makeFileJsonTracer, makeShowLogFileTracer)
import qualified System.Agents.CLI.Check as CheckCmd
import qualified System.Agents.CLI.CheckToolCall as CheckToolCallCmd
import qualified System.Agents.CLI.Config as ConfigCmd
import qualified System.Agents.CLI.ConfigLoader as ConfigLoader
import qualified System.Agents.CLI.Cowsay as CowsayCmd
import qualified System.Agents.CLI.DescribeTool as DescribeToolCmd
import qualified System.Agents.CLI.EchoPrompt as EchoPromptCmd
import qualified System.Agents.CLI.Initialize as InitializeCmd
import qualified System.Agents.CLI.McpServer as McpServerCmd
import qualified System.Agents.CLI.New as NewCmd
import qualified System.Agents.CLI.OneShot as OneShotCmd
import qualified System.Agents.CLI.Paths as PathsCmd
import qualified System.Agents.CLI.ReplayToolCall as ReplayToolCallCmd
import qualified System.Agents.CLI.SelfDescribe as SelfDescribeCmd
import qualified System.Agents.CLI.SessionEdit as SessionEditCmd
import qualified System.Agents.CLI.SessionIndex as SessionIndexCmd
import qualified System.Agents.CLI.SessionSearch as SessionSearchCmd
import qualified System.Agents.CLI.SessionDurable as SessionDurableCmd
import qualified System.Agents.CLI.Spec as SpecCmd
import qualified System.Agents.CLI.Spectate as SpectateCmd
import qualified System.Agents.CLI.TUI as TUICmd
import qualified System.Agents.CLI.ToolCall as ToolCallCmd
import qualified System.Agents.FileLoader as FileLoader
import qualified AgentsServer.Log as SrvLog
import qualified AgentsServer.Server as Srv
import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.HttpLogger as HttpLogger
import System.Agents.Session.Search.Types (DateFilter (..), IndexOperation (..))
import System.Agents.Session.Base (ContinuationToken (..), SessionId (..))
import qualified Data.UUID as UUID
import System.Agents.SessionPrint (PrintAmount (..), PrintVisibility (..))
import qualified System.Agents.SessionPrint as SessionPrint
import qualified System.Agents.SessionStore as SessionStore
import qualified System.Agents.Spectate.Layout as SpectateLayout

import System.Agents.CLI (Trace (..), toJsonTrace)

-------------------------------------------------------------------------------
-- Default Configuration
-------------------------------------------------------------------------------

-- | Default API keys configuration template
defaultApiKeysContent :: LByteString.ByteString
defaultApiKeysContent =
    Aeson.encodePretty $
        Aeson.object
            [ "keys"
                .= [ Aeson.object
                        [ "id" .= ("main-key" :: Text)
                        , "value" .= ("<insert-your-openai-api-key-here>" :: Text)
                        ]
                   , Aeson.object
                        [ "id" .= ("mistral-key" :: Text)
                        , "value" .= ("<insert-your-mistral-api-key-here>" :: Text)
                        ]
                   , Aeson.object
                        [ "id" .= ("kimi-key" :: Text)
                        , "value" .= ("<insert-your-moonshot-api-key-here>" :: Text)
                        ]
                   ]
            ]

-- | Default OpenAI agent configuration
defaultOpenAIAgent :: Agent
defaultOpenAIAgent =
    Agent
        { slug = "openai-assistant"
        , apiKeyId = "main-key"
        , flavor = "OpenAIv1"
        , modelUrl = "https://api.openai.com/v1"
        , modelName = "gpt-4-turbo-preview"
        , announce = "a helpful assistant powered by OpenAI GPT-4"
        , systemPrompt =
            [ "You are a helpful assistant."
            , "You provide clear, accurate, and concise responses."
            , "When using tools, you explain your actions to the user."
            ]
        , toolDirectory = Just "tools"
        , bashToolboxes = Nothing
        , mcpServers = Just []
        , openApiToolboxes = Nothing
        , postgrestToolboxes = Nothing
        , builtinToolboxes = Just []
        , fileSandboxes = Nothing
        , extraAgents = Nothing
        , skillSources = Nothing
        , autoEnableSkills = Nothing
        , executionMode = Nothing
        , toolCallPolicyConfig = Nothing
        , asyncYieldStrategy = Nothing
        , maxConcurrency = Nothing
        , asyncCallTimeoutSeconds = Nothing
        , bindings = Nothing
        , parameters = Nothing
        , narrowableHelpers = Nothing
        , pauseCancelsCalls = Nothing
        , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
        }

-- | Mistral AI agent configuration
mistralAgent :: Agent
mistralAgent =
    Agent
        { slug = "mistral-assistant"
        , apiKeyId = "mistral-key"
        , flavor = "OpenAIv1"
        , modelUrl = "https://api.mistral.ai/v1"
        , modelName = "mistral-large-latest"
        , announce = "a helpful assistant powered by Mistral AI"
        , systemPrompt =
            [ "You are a helpful assistant powered by Mistral AI."
            , "You provide clear, accurate, and concise responses."
            , "You excel at reasoning and following instructions precisely."
            ]
        , toolDirectory = Just "tools"
        , bashToolboxes = Nothing
        , mcpServers = Just []
        , openApiToolboxes = Nothing
        , postgrestToolboxes = Nothing
        , builtinToolboxes = Just []
        , fileSandboxes = Nothing
        , extraAgents = Nothing
        , skillSources = Nothing
        , autoEnableSkills = Nothing
        , executionMode = Nothing
        , toolCallPolicyConfig = Nothing
        , asyncYieldStrategy = Nothing
        , maxConcurrency = Nothing
        , asyncCallTimeoutSeconds = Nothing
        , bindings = Nothing
        , parameters = Nothing
        , narrowableHelpers = Nothing
        , pauseCancelsCalls = Nothing
        , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
        }

-- | Ollama local LLM agent configuration
ollamaAgent :: Agent
ollamaAgent =
    Agent
        { slug = "ollama-assistant"
        , apiKeyId = "" -- a local Ollama needs no key
        , flavor = "OpenAIv1"
        , modelUrl = "http://localhost:11434/v1"
        , modelName = "llama3.2"
        , announce = "a helpful assistant running locally via Ollama"
        , systemPrompt =
            [ "You are a helpful assistant running locally on the user's machine."
            , "You provide clear and accurate responses while respecting privacy."
            , "Note: You are running on local hardware, which may limit capabilities."
            ]
        , toolDirectory = Just "tools"
        , bashToolboxes = Nothing
        , mcpServers = Just []
        , openApiToolboxes = Nothing
        , postgrestToolboxes = Nothing
        , builtinToolboxes = Just []
        , fileSandboxes = Nothing
        , extraAgents = Nothing
        , skillSources = Nothing
        , autoEnableSkills = Nothing
        , executionMode = Nothing
        , toolCallPolicyConfig = Nothing
        , asyncYieldStrategy = Nothing
        , maxConcurrency = Nothing
        , asyncCallTimeoutSeconds = Nothing
        , bindings = Nothing
        , parameters = Nothing
        , narrowableHelpers = Nothing
        , pauseCancelsCalls = Nothing
        , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
        }

-- | Orchestrator agent that can delegate to other agents
orchestratorAgent :: Agent
orchestratorAgent =
    Agent
        { slug = "orchestrator"
        , apiKeyId = "main-key"
        , flavor = "OpenAIv1"
        , modelUrl = "https://api.openai.com/v1"
        , modelName = "gpt-4-turbo-preview"
        , announce = "a puppet-master capable of orchestrating other agents"
        , systemPrompt =
            [ "You are a helpful software agent trying to solve user requests."
            , "Your preferred action mode is to act as a puppet master capable of driving other agents."
            , "You can prompt other agents via tools by passing them a prompt using a JSON payload."
            , "You efficiently single-shot prompt other agents to efficiently use your token budget."
            , "You only provide prompt examples when you think other agents may benefit."
            , "You notify users as you progress."
            , "If an agent fails, do not retry and abdicate."
            ]
        , toolDirectory = Just "tools"
        , bashToolboxes = Nothing
        , mcpServers = Just []
        , openApiToolboxes = Nothing
        , postgrestToolboxes = Nothing
        , builtinToolboxes = Just []
        , fileSandboxes = Nothing
        , extraAgents =
            Just
                [ ExtraAgentRef "openai-assistant" "openai-assistant.json" Nothing Nothing Nothing Nothing Nothing
                , ExtraAgentRef "mistral-assistant" "mistral-assistant.json" Nothing Nothing Nothing Nothing Nothing
                , ExtraAgentRef "ollama-assistant" "ollama-assistant.json" Nothing Nothing Nothing Nothing Nothing
                ]
        , skillSources = Nothing
        , autoEnableSkills = Nothing
        , executionMode = Nothing
        , toolCallPolicyConfig = Nothing
        , asyncYieldStrategy = Nothing
        , maxConcurrency = Nothing
        , asyncCallTimeoutSeconds = Nothing
        , bindings = Nothing
        , parameters = Nothing
        , narrowableHelpers = Nothing
        , pauseCancelsCalls = Nothing
        , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
        }

-- | Ensure the config directory structure exists with default files
ensureConfigStructure :: FilePath -> FilePath -> IO ()
ensureConfigStructure cfgDir secretKeysPath = do
    -- What is created is said on stderr: stdout belongs to the command, and
    -- under 'mcp-server' to the protocol.
    -- Create config directory
    createDirectoryIfMissing True cfgDir

    -- Create default agents directory
    let defaultAgentsDir = cfgDir </> "default"
    createDirectoryIfMissing True defaultAgentsDir

    -- Create API keys file if it doesn't exist
    keysExist <- doesFileExist secretKeysPath
    unless keysExist $ do
        LByteString.writeFile secretKeysPath defaultApiKeysContent
        hPutStrLn stderr $ "Created API keys template at: " ++ secretKeysPath
        hPutStrLn stderr "Please edit this file and add your actual API keys."

    -- Create example agent files if the default directory is empty
    defaultDirContents <- FileLoader.listAgentDirectory defaultAgentsDir
    when (null defaultDirContents) $ do
        createExampleAgents defaultAgentsDir
        hPutStrLn stderr $ "Created example agent configurations in: " ++ defaultAgentsDir

-- | Create example agent configuration files
createExampleAgents :: FilePath -> IO ()
createExampleAgents agentsDir = do
    -- Write OpenAI agent
    LByteString.writeFile (agentsDir </> "openai-assistant.json") $
        Aeson.encodePretty (AgentDescription defaultOpenAIAgent)

    -- Write Mistral agent
    LByteString.writeFile (agentsDir </> "mistral-assistant.json") $
        Aeson.encodePretty (AgentDescription mistralAgent)

    -- Write Ollama agent
    LByteString.writeFile (agentsDir </> "ollama-assistant.json") $
        Aeson.encodePretty (AgentDescription ollamaAgent)

    -- Write orchestrator agent
    LByteString.writeFile (agentsDir </> "orchestrator.json") $
        Aeson.encodePretty (AgentDescription orchestratorAgent)

    -- Create tools directory for orchestrator
    createDirectoryIfMissing True (agentsDir </> "tools")

-------------------------------------------------------------------------------
-- CLI Argument Parsing
-------------------------------------------------------------------------------

-- | Arguments needed to initialize the argument parser
data ArgParserArgs = ArgParserArgs
    { configdir :: FilePath
    , defaultAgentFiles :: [FilePath]
    , defaultLogJsonHttpEndpoint :: Maybe String
    , defaultLogJsonFilepath :: Maybe FilePath
    , defaultLogRawFilepath :: Maybe FilePath
    , defaultSessionStore :: SessionStore.SessionStore
    , argPromptAliases :: Map Text AliasDefinition
    , defaultSelfDescribeSlug :: Maybe String
    , defaultSelfDescribeDescription :: Maybe String
    , defaultKeymapPath :: Maybe FilePath
    , defaultTemplateLibraries :: FileLoader.TemplateLibraries
    , defaultBuckette :: Maybe BucketteConfig
    }

-- | Get the path to the secrets key file
secretsKeyFile :: ArgParserArgs -> FilePath
secretsKeyFile pargs = ConfigLoader.secretKeysFileIn pargs.configdir

-- | Helper to make agent-file entirely optional whilst using the 'many' combinator
addDefaultAgentFiles :: ArgParserArgs -> [FilePath] -> [FilePath]
addDefaultAgentFiles pargs [] = pargs.defaultAgentFiles
addDefaultAgentFiles _ xs = xs

-- | Initialize the argument parser with configuration
initArgParserArgs :: IO ArgParserArgs
initArgParserArgs = do
    defaultConfigDir <- defaultConfigDirectory

    let secretKeysPath = defaultConfigDir </> "secret-keys"

    -- Phase 5 leftover from Phase 4 (@todos/os-as-standalone-server.md@):
    -- 'tui --attach' drives a remote server and opens nothing locally, so
    -- it must not need (or create) a local agents-exe config directory,
    -- example agent files or an API-keys template either -- the raw argv
    -- is checked here, ahead of full option parsing, since the structure
    -- is otherwise ensured before the parser (which needs its defaults)
    -- ever sees the command.
    args <- getArgs
    unless ("--attach" `elem` args) $
        ensureConfigStructure defaultConfigDir secretKeysPath

    rc <- ConfigLoader.loadAgentsExeConfig defaultConfigDir
    pure $
        ArgParserArgs
            rc.rcConfigDir
            rc.rcAgentFiles
            rc.rcLogJsonHttpEndpoint
            rc.rcLogJsonFilepath
            rc.rcLogRawFilepath
            rc.rcSessionStore
            rc.rcPromptAliases
            rc.rcSelfDescribeSlug
            rc.rcSelfDescribeDescription
            rc.rcKeymapPath
            rc.rcTemplateLibraries
            rc.rcBuckette

{- | Parser arguments that take nothing from the disk: what the command line
says by itself, before any configuration is read or created.
-}
bareArgParserArgs :: ArgParserArgs
bareArgParserArgs =
    ArgParserArgs
        { configdir = ""
        , defaultAgentFiles = []
        , defaultLogJsonHttpEndpoint = Nothing
        , defaultLogJsonFilepath = Nothing
        , defaultLogRawFilepath = Nothing
        , defaultSessionStore = SessionStore.mkSimpleSessionStore ""
        , argPromptAliases = Map.empty
        , defaultSelfDescribeSlug = Nothing
        , defaultSelfDescribeDescription = Nothing
        , defaultKeymapPath = Nothing
        , defaultTemplateLibraries = FileLoader.standardLibraries
        , defaultBuckette = Nothing
        }

{- | @init@ refuses when neither @--agent-file@ nor an @agents-exe.cfg.json@
names an agent file: the default agents directory only holds agents that
exist, never one to write. Checked ahead of 'initArgParserArgs', which
creates the config directory, so that a refusal writes nothing.
-}
refuseInitWithoutAgentFile :: IO ()
refuseInitWithoutAgentFile = do
    args <- getArgs
    case execParserPure defaultPrefs (info (parseProgOptions bareArgParserArgs <**> helper) fullDesc) args of
        Success Prog{mainCommand = Initialize, agentFiles = []} -> do
            configured <- ConfigLoader.projectAgentFiles
            when (null configured) $ do
                hPutStr stderr InitializeCmd.missingAgentFileMessage
                exitFailure
        _ -> pure ()

-- | Main program configuration
data Prog = Prog
    { configDir :: FilePath
    , apiKeysFile :: FilePath
    , logFile :: FilePath
    , logHttp :: Maybe String
    , logJsonFile :: Maybe FilePath
    , agentFiles :: [FilePath]
    , selectedAgentSlug :: Maybe Text
    , progPromptAliases :: Map Text AliasDefinition
    , mainCommand :: Command
    , progSessionStore :: SessionStore.SessionStore
    , progParams :: ProcessParams
    -- ^ Operator-supplied parameter values from @--set@/@--set-json@/@--pin@/@--pin-json@
    -- (see @todos/tool-partial-application.md@).
    , progParamsFiles :: [FilePath]
    -- ^ @--params-file@ paths, read and merged into 'progParams' at
    -- startup (flags win over a file's values on conflict).
    , progTemplateLibraries :: FileLoader.TemplateLibraries
    -- ^ Libraries @.tramaj@ agent files may import (@tramajLibraries@ in
    -- @agents-exe.cfg.json@, over the standard library).
    , progToolRuntime :: ScriptRuntime.ToolRuntimeConfig
    -- ^ How bash tools' v2 @runtime@ is enforced (@--envdir-root@,
    -- @--run-as-mechanism@, @--sandbox@; @todos/bash-tools-v2.md@ §1.2).
    , progBuckette :: Maybe BucketteConfig
    -- ^ The @buckette@ block of @agents-exe.cfg.json@ (@todos/buckette-integration.md@ §2.2).
    , progBudgetFlags :: BudgetFlags
    -- ^ @--buckette-url@, @--no-budget@, ... (§2.3).
    }

-- | Available commands
data Command
    = Check CheckCmd.CheckOptions
    | CheckToolCall CheckToolCallCmd.CheckToolCallOptions
    | Config ConfigCmd.ConfigOptions
    | ListToolCalls ReplayToolCallCmd.ListToolCallsOptions
    | ReplayToolCall ReplayToolCallCmd.ReplayToolCallOptions
    | TerminalUI TUICmd.TuiOptions
    | OneShot OneShotCmd.OneShotOptions
    | EchoPrompt EchoPromptCmd.EchoPromptOptions
    | SelfDescribe SelfDescribeCmd.SelfDescribeOptions
    | DescribeTool DescribeToolCmd.DescribeToolOptions
    | Initialize
    | McpServer
    | SessionPrint SessionPrint.SessionPrintOptions
    | SessionEdit SessionEditCmd.SessionEditOptions
    | SessionIndex SessionIndexCmd.SessionIndexOptions
    | SessionSearch SessionSearchCmd.SessionSearchOptions
    | Paths PathsCmd.PathsOptions
    | Cowsay CowsayCmd.CowsayOptions
    | Spec SpecCmd.SpecOptions
    | New NewCmd.NewOptions
    | ToolCall ToolCallCmd.ToolCallOptions
    | SessionDurable SessionDurableCmd.SessionDurableOptions
    | Serve ServeOptions
    | Spectate SpectateCmd.SpectateOptions
    | Budget BudgetCommand

instance Show Command where
    show (Check _) = "Check"
    show (Budget _) = "Budget"
    show (CheckToolCall _) = "CheckToolCall"
    show (Config _) = "Config"
    show (ListToolCalls _) = "ListToolCalls"
    show (ReplayToolCall _) = "ReplayToolCall"
    show (TerminalUI _) = "TerminalUI"
    show (OneShot _) = "OneShot"
    show (EchoPrompt _) = "EchoPrompt"
    show (SelfDescribe _) = "SelfDescribe"
    show (DescribeTool _) = "DescribeTool"
    show Initialize = "Initialize"
    show McpServer = "McpServer"
    show (SessionPrint _) = "SessionPrint"
    show (SessionEdit _) = "SessionEdit"
    show (SessionIndex _) = "SessionIndex"
    show (SessionSearch _) = "SessionSearch"
    show (Paths _) = "Paths"
    show (Cowsay _) = "Cowsay"
    show (Spec _) = "Spec"
    show (New _) = "New"
    show (ToolCall _) = "ToolCall"
    show (SessionDurable _) = "SessionDurable"
    show (Serve _) = "Serve"
    show (Spectate _) = "Spectate"

-------------------------------------------------------------------------------
-- Parsers
-------------------------------------------------------------------------------

-- | Parse the --tools option for the check command
parseToolsOption :: Parser CheckCmd.ToolsOutputMode
parseToolsOption =
    option
        (maybeReader parseMode)
        ( long "tools"
            <> metavar "MODE"
            <> help "Tool display mode: none, list, agents-exe, openai (default: none)"
            <> value CheckCmd.ToolsNone
            <> showDefaultWith showMode
        )
  where
    parseMode :: String -> Maybe CheckCmd.ToolsOutputMode
    parseMode "none" = Just CheckCmd.ToolsNone
    parseMode "list" = Just CheckCmd.ToolsList
    parseMode "agents-exe" = Just CheckCmd.ToolsAgentsExe
    parseMode "openai" = Just CheckCmd.ToolsOpenAI
    parseMode _ = Nothing

    showMode :: CheckCmd.ToolsOutputMode -> String
    showMode CheckCmd.ToolsNone = "none"
    showMode CheckCmd.ToolsList = "list"
    showMode CheckCmd.ToolsAgentsExe = "agents-exe"
    showMode CheckCmd.ToolsOpenAI = "openai"

parseCheckCommand :: Parser Command
parseCheckCommand = Check <$> parseCheckOptions

parseCheckOptions :: Parser CheckCmd.CheckOptions
parseCheckOptions =
    CheckCmd.CheckOptions
        <$> parseToolsOption
        <*> switch
            ( long "show-config"
                <> help "Print each agent file's JSON configuration; for a .tramaj template, the JSON it evaluates to"
            )
        <*> switch
            ( long "probe"
                <> help "Run every bash tool's check verb under its runtime and report ok/failed/unverified/skipped and the sandbox mechanism used; exits 2 when a tool has no active backend"
            )
        <*> switch
            ( long "json"
                <> help "With --probe, print the probe report as JSON"
            )

-- | Parse the check-tool-call command
parseCheckToolCallCommand :: Parser Command
parseCheckToolCallCommand = CheckToolCall <$> parseCheckToolCallOptions

parseCheckToolCallOptions :: Parser CheckToolCallCmd.CheckToolCallOptions
parseCheckToolCallOptions =
    CheckToolCallCmd.CheckToolCallOptions
        <$> strOption
            ( long "tool"
                <> short 't'
                <> metavar "TOOLPATH"
                <> help "Path to the tool script to validate against"
            )
        <*> optional
            ( strOption
                ( long "command"
                    <> metavar "SUBCOMMAND"
                    <> help "Subcommand to validate against, for a tool whose describe lists commands"
                )
            )

-- | Parse the config command and its subcommands
parseConfigCommand :: ArgParserArgs -> Parser Command
parseConfigCommand argArgs = Config <$> parseConfigOptions argArgs

parseConfigOptions :: ArgParserArgs -> Parser ConfigCmd.ConfigOptions
parseConfigOptions argArgs =
    ConfigCmd.ConfigOptions
        <$> parseConfigSubcommand argArgs
        <*> switch
            ( long "force"
                <> short 'f'
                <> help "Overwrite existing files"
            )

parseConfigSubcommand :: ArgParserArgs -> Parser ConfigCmd.ConfigCommand
parseConfigSubcommand argArgs =
    subparser
        ( command "local" (info (parseConfigLocalCommand argArgs) (progDesc "Manage local agents-exe.cfg.json"))
            <> command "keymap" (info parseConfigKeymapCommand (progDesc "Manage keymap configuration"))
            <> command "api-key" (info (parseConfigApiKeyCommand argArgs) (progDesc "Manage API keys"))
        )

parseConfigLocalCommand :: ArgParserArgs -> Parser ConfigCmd.ConfigCommand
parseConfigLocalCommand _argArgs =
    ConfigCmd.ConfigLocal . ConfigCmd.LocalConfigOptions
        <$> subparser
            (command "init" (info (pure ConfigCmd.LocalInit) (progDesc "Initialize a new agents-exe.cfg.json file")))

parseConfigKeymapCommand :: Parser ConfigCmd.ConfigCommand
parseConfigKeymapCommand =
    ConfigCmd.ConfigKeymap
        <$> subparser
            (command "init" (info parseKeymapInitOptions (progDesc "Initialize a new keymap file with default bindings")))

parseKeymapInitOptions :: Parser ConfigCmd.KeymapConfigOptions
parseKeymapInitOptions =
    ConfigCmd.KeymapConfigOptions
        <$> pure ConfigCmd.KeymapInit
        <*> strArgument
            ( metavar "FILE"
                <> help "Path where the keymap file will be created"
            )

parseConfigApiKeyCommand :: ArgParserArgs -> Parser ConfigCmd.ConfigCommand
parseConfigApiKeyCommand argArgs =
    ConfigCmd.ConfigApiKey
        <$> subparser
            ( command "list" (info parseApiKeyListOptions (progDesc "List all configured API key names"))
                <> command "create" (info parseApiKeyCreateOptions (progDesc "Create a new API key entry"))
            )
  where
    parseApiKeyListOptions :: Parser ConfigCmd.ApiKeyConfigOptions
    parseApiKeyListOptions =
        ConfigCmd.ApiKeyConfigOptions
            <$> pure ConfigCmd.ApiKeyList
            <*> pure (secretsKeyFile argArgs)

    parseApiKeyCreateOptions :: Parser ConfigCmd.ApiKeyConfigOptions
    parseApiKeyCreateOptions =
        ConfigCmd.ApiKeyConfigOptions
            <$> (ConfigCmd.ApiKeyCreate <$> strArgument (metavar "NAME" <> help "Name for the new API key"))
            <*> pure (secretsKeyFile argArgs)

-- | Parse the list-tool-calls command
parseListToolCallsCommand :: Parser Command
parseListToolCallsCommand = ListToolCalls <$> parseListToolCallsOptions

parseListToolCallsOptions :: Parser ReplayToolCallCmd.ListToolCallsOptions
parseListToolCallsOptions =
    ReplayToolCallCmd.ListToolCallsOptions
        <$> strArgument
            ( metavar "SESSIONFILE"
                <> help "Path to the session JSON file to extract tool calls from"
            )
        <*> parseListFormatOption

parseListFormatOption :: Parser ReplayToolCallCmd.ListFormat
parseListFormatOption =
    option
        (maybeReader parseFormat)
        ( long "format"
            <> short 'f'
            <> metavar "FORMAT"
            <> help "Output format: human, json, or brief (default: human)"
            <> value ReplayToolCallCmd.ListFormatHuman
            <> showDefaultWith showFormat
        )
  where
    parseFormat :: String -> Maybe ReplayToolCallCmd.ListFormat
    parseFormat "human" = Just ReplayToolCallCmd.ListFormatHuman
    parseFormat "json" = Just ReplayToolCallCmd.ListFormatJson
    parseFormat "brief" = Just ReplayToolCallCmd.ListFormatBrief
    parseFormat _ = Nothing

    showFormat :: ReplayToolCallCmd.ListFormat -> String
    showFormat ReplayToolCallCmd.ListFormatHuman = "human"
    showFormat ReplayToolCallCmd.ListFormatJson = "json"
    showFormat ReplayToolCallCmd.ListFormatBrief = "brief"

-- | Parse the replay-tool-call command
parseReplayToolCallCommand :: Parser Command
parseReplayToolCallCommand = ReplayToolCall <$> parseReplayToolCallOptions

parseReplayToolCallOptions :: Parser ReplayToolCallCmd.ReplayToolCallOptions
parseReplayToolCallOptions =
    ReplayToolCallCmd.ReplayToolCallOptions
        <$> strOption
            ( long "session"
                <> short 's'
                <> metavar "SESSIONFILE"
                <> help "Path to the session file containing the tool call"
            )
        <*> option
            auto
            ( long "tool-call"
                <> short 'i'
                <> metavar "INDEX"
                <> help "Index of the tool call to replay (0-based)"
            )
        <*> strOption
            ( long "tool"
                <> short 't'
                <> metavar "TOOLPATH"
                <> help "Path to the tool script to execute"
            )
        <*> switch
            ( long "validate-only"
                <> help "Only validate the tool call arguments, don't execute"
            )
        <*> switch
            ( long "raw"
                <> help "Show raw output instead of formatted"
            )

parseTuiChatCommand :: ArgParserArgs -> Parser Command
parseTuiChatCommand argArgs = TerminalUI <$> parseTuiOptions argArgs

parseOneShotTextualCommand :: Parser Command
parseOneShotTextualCommand = OneShot <$> parseOneShotOptions

parseEchoPromptCommand :: Parser Command
parseEchoPromptCommand = EchoPrompt <$> parseEchoPromptOptions

parseSpectateCommand :: Parser Command
parseSpectateCommand = Spectate <$> parseSpectateOptions

parseSpectateOptions :: Parser SpectateCmd.SpectateOptions
parseSpectateOptions =
    SpectateCmd.SpectateOptions
        <$> strOption
            ( long "attach"
                <> metavar "URL|PATH"
                <> help "The running `agents-exe serve`/agents-server to watch: http://HOST:PORT, https://..., unix:///PATH/TO.sock, or a socket path"
            )
        <*> optional
            ( strOption
                ( long "token"
                    <> metavar "TOKEN"
                    <> help "Bearer token (a server started with --auth-tokens)"
                )
            )
        <*> optional
            ( strOption
                ( long "token-file"
                    <> metavar "FILE"
                    <> help "Read the bearer token from FILE"
                )
            )
        <*> optional
            ( option
                (eitherReader (first Text.unpack . SpectateLayout.parsePanels . Text.pack))
                ( long "panels"
                    <> metavar "SPEC"
                    <> help "Panels to show (tree, tools, text): ',' separates columns, '+' stacks panels in a column, ':N' is a panel's height share and '/N' a column's width share. Default: tree:60+tools:40/45,text/55"
                )
            )
        <*> optional
            ( option
                (eitherReader (first Text.unpack . SpectateLayout.parseRefresh . Text.pack))
                ( long "refresh"
                    <> metavar "SECONDS"
                    <> help "Time between two refreshes of the screen, from 0.1 to 60 (default: 1)"
                )
            )
        <*> optional
            ( strOption
                ( long "layout-file"
                    <> metavar "FILE"
                    <> help "Saved layout: read at start when it exists, written by the W key (default: ~/.config/agents-exe/spectate-layout)"
                )
            )

parseTuiOptions :: ArgParserArgs -> Parser TUICmd.TuiOptions
parseTuiOptions argArgs =
    TUICmd.TuiOptions
        <$> optional
            ( strOption
                ( long "keymap"
                    <> short 'k'
                    <> metavar "KEYMAPFILE"
                    <> help "Path to keymap configuration JSON file"
                    <> maybe mempty value argArgs.defaultKeymapPath
                )
            )
        <*> optional
            ( strOption
                ( long "db"
                    <> metavar "PATH"
                    <> help "SQLite database for the TUI's embedded session runner (default: next to the resolved sessions directory); not with --attach"
                )
            )
        <*> optional
            ( strOption
                ( long "attach"
                    <> metavar "URL|PATH"
                    <> help "Drive a running `agents-exe serve`/agents-server instead of an embedded runner: http://HOST:PORT, https://..., unix:///PATH/TO.sock, or a socket path"
                )
            )
        <*> optional
            ( strOption
                ( long "token"
                    <> metavar "TOKEN"
                    <> help "Bearer token for --attach (a server started with --auth-tokens)"
                )
            )
        <*> optional
            ( strOption
                ( long "token-file"
                    <> metavar "FILE"
                    <> help "Read the --attach bearer token from FILE"
                )
            )
        <*> Srv.sessionSandboxFlags


parseOneShotOptions :: Parser OneShotCmd.OneShotOptions
parseOneShotOptions =
    OneShotCmd.OneShotOptions
        <$> optional
            ( strOption
                ( long "session-file"
                    <> metavar "SESSIONFILE"
                    <> help "extra session-file to resume/store"
                )
            )
        <*> OneShotCmd.parsePromptScriptOptions
        <*> Srv.sessionSandboxFlags

parseEchoPromptOptions :: Parser EchoPromptCmd.EchoPromptOptions
parseEchoPromptOptions =
    EchoPromptCmd.EchoPromptOptions
        <$> optional
            ( strOption
                ( long "session-file"
                    <> metavar "SESSIONFILE"
                    <> help "extra session-file for alias input mode"
                )
            )
        <*> OneShotCmd.parsePromptScriptInput


parseMcpServer :: Parser Command
parseMcpServer = pure McpServer

parseVisibilityOption :: String -> String -> Parser PrintVisibility
parseVisibilityOption optName helpText =
    option
        (maybeReader parseVisibility)
        ( long optName
            <> metavar "MODE"
            <> help (helpText <> ": hidden, shown, or elided (default: hidden)")
            <> value Hidden
            <> showDefaultWith showVisibility
        )
  where
    parseVisibility :: String -> Maybe PrintVisibility
    parseVisibility "hidden" = Just Hidden
    parseVisibility "shown" = Just ShownFull
    parseVisibility "elided" = Just (Elided (Lines 10) (Lines 10))
    parseVisibility _ = Nothing

    showVisibility :: PrintVisibility -> String
    showVisibility Hidden = "hidden"
    showVisibility ShownFull = "shown"
    showVisibility (Elided _ _) = "elided"

parseSessionPrintCommand :: Parser Command
parseSessionPrintCommand =
    SessionPrint <$> parseSessionPrintOptions

parseSessionPrintOptions :: Parser SessionPrint.SessionPrintOptions
parseSessionPrintOptions =
    SessionPrint.SessionPrintOptions
        <$> strArgument
            ( metavar "SESSIONFILE"
                <> help "Path to the session JSON file to print"
            )
        <*> parseVisibilityOption "show-tool-call-results" "How to display tool call results"
        <*> parseVisibilityOption "show-tool-call-arguments" "How to display tool call arguments"
        <*> optional
            ( option
                auto
                ( long "n-turns"
                    <> metavar "N"
                    <> help "Limit output to the first N turns (no limit if not specified)"
                    <> showDefault
                )
            )
        <*> switch
            ( long "repeat-system-prompt"
                <> help "Repeat the system prompt at each turn (default: False, always shown in first turn)"
            )
        <*> switch
            ( long "repeat-tools"
                <> help "Repeat the available tools at each turn (default: False, always shown in first turn)"
            )
        <*> flag
            SessionPrint.Chronological
            SessionPrint.Antichronological
            ( long "antichronological"
                <> help "Display session steps in antichronological order (newest first). Default is chronological (oldest first)."
            )
        <*> switch
            ( long "no-funny-stamp"
                <> help "Skip the ASCII art logo stamp in the header (default: show logo)"
            )
        <*> switch
            ( long "with-archives"
                <> help "Also print the session's archives, oldest first: the turns its tail calls and compactions replaced (looked for next to SESSIONFILE)"
            )

parseInitializeCommand :: Parser Command
parseInitializeCommand = pure Initialize

parseSelfDescribeCommand :: ArgParserArgs -> Parser Command
parseSelfDescribeCommand argArgs = SelfDescribe <$> parseSelfDescribeOptions argArgs

parseSelfDescribeOptions :: ArgParserArgs -> Parser SelfDescribeCmd.SelfDescribeOptions
parseSelfDescribeOptions argArgs =
    SelfDescribeCmd.SelfDescribeOptions
        <$> optional
            ( strOption
                ( long "self-describe-slug"
                    <> metavar "NAME"
                    <> help "The name/slug field for self-describe output"
                    <> maybe mempty value argArgs.defaultSelfDescribeSlug
                )
            )
        <*> optional
            ( strOption
                ( long "self-describe-description"
                    <> metavar "DESC"
                    <> help "The description/announce for self-describe output"
                    <> maybe mempty value argArgs.defaultSelfDescribeDescription
                )
            )

-- | Parse the describe-tool command
parseDescribeToolCommand :: Parser Command
parseDescribeToolCommand = DescribeTool <$> parseDescribeToolOptions

parseDescribeToolOptions :: Parser DescribeToolCmd.DescribeToolOptions
parseDescribeToolOptions =
    DescribeToolCmd.DescribeToolOptions
        <$> strArgument
            ( metavar "TOOLPATH"
                <> help "Path to the tool script to describe"
            )
        <*> ( option
                (maybeReader parseFormat)
                ( long "format"
                    <> short 'f'
                    <> metavar "FORMAT"
                    <> help "Output format: json or pretty (default: json)"
                    <> value DescribeToolCmd.FormatJson
                    <> showDefaultWith showFormat
                )
            )
        <*> switch
            ( long "check-only"
                <> help "Only check validity, don't output full description"
            )
  where
    parseFormat "json" = Just DescribeToolCmd.FormatJson
    parseFormat "pretty" = Just DescribeToolCmd.FormatPretty
    parseFormat _ = Nothing
    showFormat DescribeToolCmd.FormatJson = "json"
    showFormat DescribeToolCmd.FormatPretty = "pretty"

parsePathsCommand :: Parser Command
parsePathsCommand = Paths <$> parsePathsOptions

parsePathsOptions :: Parser PathsCmd.PathsOptions
parsePathsOptions =
    PathsCmd.PathsOptions
        <$> ( flag
                PathsCmd.PathsOutputHuman
                PathsCmd.PathsOutputJson
                ( long "json"
                    <> help "Output in JSON format"
                )
            )

parseSessionEditCommand :: Parser Command
parseSessionEditCommand = SessionEdit <$> parseSessionEditOptions

parseSessionEditOptions :: Parser SessionEditCmd.SessionEditOptions
parseSessionEditOptions = SessionEditCmd.SessionEditOptions <$> many parseSessionEditOp

parseSessionEditOp :: Parser SessionEditCmd.SessionEditOp
parseSessionEditOp = asum [parseTake, parseTakeTail, parseDrop, parseDropTail, parseCensorToolCalls, parseCensorThinking]
  where
    parseTake = flag' () (long "take" <> help "Take first N turns (use --count N)") *> (SessionEditCmd.SessionEditTake <$> parseCountOption)
    parseTakeTail = flag' () (long "take-tail" <> help "Take last N turns (use --count N)") *> (SessionEditCmd.SessionEditTakeTail <$> parseCountOption)
    parseDrop = flag' () (long "drop" <> help "Drop first N turns (use --count N)") *> (SessionEditCmd.SessionEditDrop <$> parseCountOption)
    parseDropTail = flag' () (long "drop-tail" <> help "Drop last N turns (use --count N)") *> (SessionEditCmd.SessionEditDropTail <$> parseCountOption)
    parseCensorToolCalls = flag' SessionEditCmd.SessionEditCensorToolCalls (long "censor-tool-calls" <> help "Remove all tool calls from the session")
    parseCensorThinking = flag' SessionEditCmd.SessionEditCensorThinking (long "censor-thinking" <> help "Remove all thinking content from the session")
    parseCountOption = option auto (long "count" <> short 'n' <> metavar "N" <> help "Number of turns" <> value 1 <> showDefault)

-- | Parse the session-index command
parseSessionIndexCommand :: SessionStore.SessionStore -> Parser Command
parseSessionIndexCommand sessionStore = SessionIndex <$> parseSessionIndexOptions sessionStore

parseSessionIndexOptions :: SessionStore.SessionStore -> Parser SessionIndexCmd.SessionIndexOptions
parseSessionIndexOptions sessionStore =
    SessionIndexCmd.SessionIndexOptions
        <$> parseIndexOperation
        <*> optional (strOption (long "db-path" <> metavar "PATH" <> help "Path to search index database"))
        <*> pure sessionStore
        <*> optional (strOption (long "sessions-db" <> metavar "PATH" <> help "SQLite sessions database to include (default: agents-server.db next to the sessions directory, when it exists)"))
        <*> switch (long "include-tool-outputs" <> help "Include tool outputs in the index")

parseIndexOperation :: Parser IndexOperation
parseIndexOperation =
    asum
        [ flag' IndexBuild (long "build" <> help "Build the search index from scratch")
        , flag' IndexUpdate (long "update" <> help "Incrementally update the search index")
        , flag' IndexStatus (long "status" <> help "Show index status")
        , flag' IndexClean (long "clean" <> help "Remove the search index")
        , pure IndexStatus -- Default to status
        ]

-- | Parse the session-search command
parseSessionSearchCommand :: SessionStore.SessionStore -> Parser Command
parseSessionSearchCommand sessionStore = SessionSearch <$> parseSessionSearchOptions sessionStore

parseSessionSearchOptions :: SessionStore.SessionStore -> Parser SessionSearchCmd.SessionSearchOptions
parseSessionSearchOptions sessionStore =
    SessionSearchCmd.SessionSearchOptions
        <$> strArgument (metavar "QUERY" <> help "Search query text")
        <*> optional (strOption (long "db-path" <> metavar "PATH" <> help "Path to search index database"))
        <*> pure sessionStore
        <*> optional (strOption (long "sessions-db" <> metavar "PATH" <> help "SQLite sessions database to include (default: agents-server.db next to the sessions directory, when it exists)"))
        <*> optional parseDateFilter
        <*> many (strOption (long "tool" <> metavar "TOOL" <> help "Filter by tool name (can be specified multiple times)"))
        <*> optional (strOption (long "agent" <> metavar "AGENT" <> help "Filter by agent slug"))
        <*> switch (long "include-tool-outputs" <> help "Include tool outputs in search")
        <*> switch (long "json" <> help "Output results as JSON")
        <*> option auto (long "preview" <> metavar "N" <> help "Show N lines of context" <> value 0 <> showDefault)
        <*> optional (option auto (long "limit" <> metavar "N" <> help "Limit to N results"))
        <*> switch (long "auto" <> help "Auto-update index if stale before searching")

parseDateFilter :: Parser DateFilter
parseDateFilter =
    asum
        [ AfterDate <$> option (maybeReader parseDate) (long "after" <> metavar "DATE" <> help "Filter sessions after date (YYYY-MM-DD)")
        , BeforeDate <$> option (maybeReader parseDate) (long "before" <> metavar "DATE" <> help "Filter sessions before date (YYYY-MM-DD)")
        ]

parseCowsayCommand :: Parser Command
parseCowsayCommand = Cowsay <$> parseCowsayOptions

parseCowsayOptions :: Parser CowsayCmd.CowsayOptions
parseCowsayOptions =
    CowsayCmd.CowsayOptions
        <$> optional
            ( strArgument
                ( metavar "MESSAGE"
                    <> help "Message to display (reads from stdin if not provided)"
                )
            )
        <*> option
            auto
            ( long "width"
                <> short 'W'
                <> metavar "WIDTH"
                <> help "Maximum width of the speech bubble"
                <> value 40
                <> showDefault
            )

-- | Parse the spec command
parseSpecCommand :: Parser Command
parseSpecCommand = Spec <$> parseSpecOptions

parseSpecOptions :: Parser SpecCmd.SpecOptions
parseSpecOptions =
    SpecCmd.SpecOptions
        <$> subparser
            ( command
                "bash-tools"
                ( info
                    (pure SpecCmd.BashToolsSpec)
                    (progDesc "Display the bash-tools specification documentation")
                )
            )

-- | Parse the new command
parseNewCommand :: ArgParserArgs -> Parser Command
parseNewCommand argArgs = New <$> parseNewOptions argArgs

parseNewOptions :: ArgParserArgs -> Parser NewCmd.NewOptions
parseNewOptions argArgs =
    NewCmd.NewOptions
        <$> subparser
            ( command
                "agent"
                (info parseNewAgentCommand (progDesc "Create a new agent configuration"))
                <> command
                    "tool"
                    (info parseNewToolCommand (progDesc "Create a new tool script"))
                <> command
                    "models"
                    (info (parseNewModelsCommand argArgs) (progDesc "Manage the model catalog"))
            )
        <*> switch
            ( long "force"
                <> short 'f'
                <> help "Overwrite existing files"
            )

parseNewModelsCommand :: ArgParserArgs -> Parser NewCmd.NewCommand
parseNewModelsCommand argArgs =
    NewCmd.NewModels <$> parseNewModelsOptions argArgs

parseNewModelsOptions :: ArgParserArgs -> Parser NewCmd.NewModelsOptions
parseNewModelsOptions argArgs =
    NewCmd.NewModelsOptions
        <$> pure argArgs.configdir
        <*> subparser
            ( command
                "list"
                ( info
                    (pure NewCmd.ListModels)
                    (progDesc "List known model patterns and their preset")
                )
                <> command
                    "init"
                    ( info
                        (pure NewCmd.InitModels)
                        (progDesc "Initialize a local model catalog from built-in defaults")
                    )
                <> command
                    "update"
                    ( info
                        parseUpdateModelsOptions
                        (progDesc "Download model catalog from a remote source")
                    )
            )

parseUpdateModelsOptions :: Parser NewCmd.NewModelsSubcommand
parseUpdateModelsOptions =
    NewCmd.UpdateModels
        <$> optional
            ( strOption
                ( long "url"
                    <> short 'u'
                    <> metavar "URL"
                    <> help "URL to download the model catalog from"
                )
            )

parseNewAgentCommand :: Parser NewCmd.NewCommand
parseNewAgentCommand =
    NewCmd.NewAgent <$> parseNewAgentOptions

parseNewAgentOptions :: Parser NewCmd.NewAgentOptions
parseNewAgentOptions =
    NewCmd.NewAgentOptions
        <$> strArgument
            ( metavar "SLUG"
                <> help "Unique identifier for the agent"
            )
        <*> strArgument
            ( metavar "FILE"
                <> help "Path where agent configuration will be written"
            )
        <*> optional
            ( strArgument
                ( metavar "MODEL"
                    <> help "Model name (e.g., gpt-4o, mistral-large, kimi-k2.5). The provider preset is inferred from the model catalog."
                )
            )
        <*> ( flag'
                NewCmd.ConfigUpdateAlways
                ( long "add-to-config"
                    <> help "Add the agent to the agentsFiles of agents-exe.cfg.json when it is not listed there, without asking"
                )
                <|> flag'
                    NewCmd.ConfigUpdateNever
                    ( long "no-add-to-config"
                        <> help "Never modify agents-exe.cfg.json"
                    )
                <|> pure NewCmd.ConfigUpdateAsk
            )

parseNewToolCommand :: Parser NewCmd.NewCommand
parseNewToolCommand =
    NewCmd.NewTool <$> parseNewToolOptions

{- | Parse the new tool command options
Format: agents-exe new tool <slug> <language> <file>
-}
parseNewToolOptions :: Parser NewCmd.NewToolOptions
parseNewToolOptions =
    NewCmd.NewToolOptions
        <$> strArgument
            ( metavar "SLUG"
                <> help "Unique identifier for the tool (used in describe output)"
            )
        <*> argument
            parseLanguage
            ( metavar "LANGUAGE"
                <> help "Programming language (bash, python, haskell, node)"
            )
        <*> strArgument
            ( metavar "FILE"
                <> help "Path where tool script will be written (without extension)"
            )
  where
    parseLanguage :: ReadM NewCmd.ToolLanguage
    parseLanguage = eitherReader $ \lang ->
        case Map.lookup (Text.toLower $ Text.pack lang) NewCmd.supportedLanguages of
            Just l -> Right l
            Nothing -> Left $ "Unknown language: " <> lang <> ". Supported: bash, python, haskell, node"

-- | Parse the tool-call command
parseToolCallCommand :: Parser Command
parseToolCallCommand = ToolCall <$> parseToolCallOptions

parseToolCallOptions :: Parser ToolCallCmd.ToolCallOptions
parseToolCallOptions =
    ToolCallCmd.ToolCallOptions
        <$> strArgument
            ( metavar "TOOLNAME"
                <> help "Name of the tool to call"
            )
        <*> optional
            ( strOption
                ( long "log-file"
                    <> short 'l'
                    <> metavar "LOGFILE"
                    <> help "Optional log file for tracing tool execution"
                )
            )
-- | Parse the session durable-workflow command and its subcommands.
parseSessionDurableCommand :: Parser Command
parseSessionDurableCommand = SessionDurable <$> parseSessionDurableOptions

parseSessionDurableOptions :: Parser SessionDurableCmd.SessionDurableOptions
parseSessionDurableOptions =
    SessionDurableCmd.SessionDurableOptions
        <$> subparser
            ( command "start" (info parseSessionStartCommand (progDesc "Create a new durable session from a prompt"))
                <> command "step" (info parseSessionStepCommand (progDesc "Run exactly one scheduling step on a session"))
                <> command "pause" (info parseSessionPauseCommand (progDesc "Run one async step and yield"))
                <> command "resume" (info parseSessionResumeCommand (progDesc "Continue execution until completion or next yield"))
                <> command "pending" (info parseSessionPendingCommand (progDesc "List deferred calls and continuation tokens"))
                <> command "complete" (info parseSessionCompleteCommand (progDesc "Inject an external result for a continuation token"))
                <> command "run-isolated" (info parseSessionRunIsolatedCommand (progDesc "Execute deferred RunIsolated calls"))
            )

parseSessionStartCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionStartCommand =
    SessionDurableCmd.SessionStart
        <$> OneShotCmd.parsePromptScriptOptions
        <*> switch
            ( long "step"
                <> help "Run one scheduling step immediately after creating the session"
            )

parseSessionStepCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionStepCommand =
    SessionDurableCmd.SessionStep <$> parseSessionIdArgument

parseSessionPauseCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionPauseCommand =
    SessionDurableCmd.SessionPause <$> parseSessionIdArgument

parseSessionResumeCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionResumeCommand =
    SessionDurableCmd.SessionResume <$> parseSessionIdArgument

parseSessionPendingCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionPendingCommand =
    SessionDurableCmd.SessionPending <$> parseSessionIdArgument

parseSessionCompleteCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionCompleteCommand =
    SessionDurableCmd.SessionComplete
        <$> parseContinuationTokenArgument
        <*> strArgument (metavar "RESULTFILE" <> help "Path to a JSON or plain-text result file")
        <*> optional (strOption (long "sessions-db" <> metavar "PATH" <> help "SQLite sessions database to look in (default: agents-server.db next to the sessions directory, when it exists)"))

parseSessionRunIsolatedCommand :: Parser SessionDurableCmd.SessionDurableCommand
parseSessionRunIsolatedCommand =
    SessionDurableCmd.SessionRunIsolated <$> parseSessionIdArgument

-------------------------------------------------------------------------------
-- serve: agents-server over the agents-exe config (§6, G7)
-------------------------------------------------------------------------------

{- | @agents-exe serve@'s own options: the server flags 'AgentsServer.Server'
does not already share with agents-exe's global @--agent-file@\/@--agent@,
@--api-keys@, @--set@\/@--pin@ and @--params-file@ (see 'Prog' and 'runCommand').
-}
newtype ServeOptions = ServeOptions
    { serveFlags :: Srv.ServerFlags
    }

parseServeCommand :: ArgParserArgs -> Parser Command
parseServeCommand argArgs = Serve <$> parseServeOptions argArgs

parseServeOptions :: ArgParserArgs -> Parser ServeOptions
parseServeOptions argArgs =
    ServeOptions
        <$> Srv.serverFlags defaultDb
  where
    -- Next to the resolved sessions directory, not ./agents-server.db as
    -- plain `agents-server` defaults to (todos/os-as-standalone-server.md, §6).
    defaultDb = argArgs.defaultSessionStore.sessionWritePrefix </> "agents-server.db"

-- | Parse a session id argument (UUID).
parseSessionIdArgument :: Parser SessionId
parseSessionIdArgument =
    argument
        (maybeReader parseSessionId)
        ( metavar "SESSION-ID"
            <> help "Session UUID"
        )
  where
    parseSessionId :: String -> Maybe SessionId
    parseSessionId = fmap SessionId . UUID.fromString

-- | Parse a continuation token argument (UUID).
parseContinuationTokenArgument :: Parser ContinuationToken
parseContinuationTokenArgument =
    argument
        (maybeReader parseToken)
        ( metavar "TOKEN"
            <> help "Continuation token UUID"
        )
  where
    parseToken :: String -> Maybe ContinuationToken
    parseToken = fmap ContinuationToken . UUID.fromString

parseProgOptions :: ArgParserArgs -> Parser Prog
parseProgOptions argparserargs =
    Prog
        <$> pure argparserargs.configdir
        <*> strOption
            ( long "api-keys"
                <> metavar "AGENTS-KEY"
                <> help "path to json-file containing API keys"
                <> showDefault
                <> value (secretsKeyFile argparserargs)
            )
        <*> strOption
            ( long "log-file"
                <> metavar "LOGFILE"
                <> help "raw log file"
                <> showDefault
                <> value "agents-logfile"
            )
        <*> optional
            ( strOption
                ( long "log-http"
                    <> metavar "LOGHTTP"
                    <> help "http log sink"
                    <> showDefault
                    <> (maybe mempty value argparserargs.defaultLogJsonHttpEndpoint)
                )
            )
        <*> optional
            ( strOption
                ( long "log-json-file"
                    <> metavar "JSONFILE"
                    <> help "local JSON file log sink"
                    <> (maybe mempty value argparserargs.defaultLogJsonFilepath)
                )
            )
        <*> fmap
            (addDefaultAgentFiles argparserargs)
            ( many
                ( strOption
                    ( long "agent-file"
                        <> metavar "AGENTFILE"
                        <> help (unlines ["root agent(s) description files", "defaults to the agents of agents-exe.cfg.json, or without one to those in ~/.config/agents-exe/default ('init' does not use the latter)", "multi-support vary from command to command"])
                    )
                )
            )
        <*> optional
            ( strOption
                ( long "agent"
                    <> short 'a'
                    <> metavar "SLUG"
                    <> help "Select agent by slug instead of file path"
                )
            )
        <*> pure argparserargs.argPromptAliases
        <*> hsubparser
            ( command "check" (info parseCheckCommand (progDesc "Validate agent configurations and optionally dump tool schemas"))
                <> command "check-tool-call" (info parseCheckToolCallCommand (progDesc "Validate a tool call payload against a tool schema (reads JSON from stdin)"))
                <> command "config" (info (parseConfigCommand argparserargs) (progDesc "Configure agents-exe (git-config style)"))
                <> command "list-tool-calls" (info parseListToolCallsCommand (progDesc "List all tool calls from a session file"))
                <> command "replay-tool-call" (info parseReplayToolCallCommand (progDesc "Replay a tool call from a session file, validating and optionally executing"))
                <> command "tui" (info (parseTuiChatCommand argparserargs) (progDesc "Interactive terminal UI, over an embedded runner or, with --attach, a running server"))
                <> command "budget" (info (Budget <$> parseBudgetCommand) (progDesc "The fleet's buckette budget: status (read only) and init (tenant setup from an admin key)"))
                <> command "spectate" (info parseSpectateCommand (progDesc "Read-only live dashboard of a running server: session tree, tool calls and model text"))
                <> command "run" (info parseOneShotTextualCommand (idm))
                <> command "echo-prompt" (info parseEchoPromptCommand (idm))
                <> command "describe" (info (parseSelfDescribeCommand argparserargs) (idm))
                <> command "describe-tool" (info parseDescribeToolCommand (progDesc "Validate and describe a tool script without agent context"))
                <> command "init" (info parseInitializeCommand (progDesc "Write a new agent file, and its tools directory: agents-exe init --agent-file agent.json. Without --agent-file, takes the first agent file of agents-exe.cfg.json, and refuses when there is none"))
                <> command "mcp-server" (info parseMcpServer (idm))
                <> command "session-print" (info parseSessionPrintCommand (progDesc "Print a session file in markdown format"))
                <> command "session-edit" (info parseSessionEditCommand (progDesc "Edit a session file (reads JSON from STDIN, writes JSON to STDOUT)"))
                <> command "session-index" (info (parseSessionIndexCommand argparserargs.defaultSessionStore) (progDesc "Manage the session search index"))
                <> command "session-search" (info (parseSessionSearchCommand argparserargs.defaultSessionStore) (progDesc "Search session files with fuzzy matching"))
                <> command
                    "paths"
                    ( info
                        parsePathsCommand
                        (progDesc "Show important configuration paths")
                    )
                <> command
                    "cowsay"
                    ( info
                        parseCowsayCommand
                        (progDesc "Display a message with the agents-exe mascot")
                    )
                <> command
                    "spec"
                    ( info
                        parseSpecCommand
                        (progDesc "Display specification documentation (e.g., bash-tools)")
                    )
                <> command
                    "new"
                    ( info
                        (parseNewCommand argparserargs)
                        (progDesc "Create new agent or tool scaffolding")
                    )
                <> command
                    "session"
                    ( info
                        parseSessionDurableCommand
                        (progDesc "Operate durable sessions: start, step, pause, resume, pending, complete, run-isolated")
                    )
                <> command
                    "tool-call"
                    ( info
                        parseToolCallCommand
                        (progDesc "Call a tool from the first loaded agent with JSON payload from stdin")
                    )
                <> command
                    "serve"
                    ( info
                        (parseServeCommand argparserargs)
                        (progDesc "Run agents over HTTP (like agents-server), loading agents-exe.cfg.json like the TUI does")
                    )
            )
        <*> pure argparserargs.defaultSessionStore
        <*> parseProcessParamsOptions
        <*> many
            ( strOption
                ( long "params-file"
                    <> metavar "FILE"
                    <> help "JSON file of {\"name\": value, ...} parameter values; repeatable. Flags win over a file's values."
                )
            )
        <*> pure argparserargs.defaultTemplateLibraries
        <*> parseToolRuntimeOptions
        <*> pure argparserargs.defaultBuckette
        <*> parseBudgetFlags

{- | Parse @--set@/@--set-json@/@--pin@/@--pin-json@ (all repeatable) into
'ProcessParams'. The @-json@ variant accepts any JSON value; the plain
variant always produces a string. @--pin@ marks the value so a future
session/message-scope override cannot replace it (see
@todos/tool-partial-application.md@, §4).
-}
parseProcessParamsOptions :: Parser ProcessParams
parseProcessParamsOptions =
    Map.fromList . concat
        <$> sequenceA
            [ many (parseOneParam False "set" "NAME=VALUE" "Set a parameter value; repeatable" parseStringValue)
            , many (parseOneParam True "pin" "NAME=VALUE" "Set a parameter value that cannot be overridden; repeatable" parseStringValue)
            , many (parseOneParam False "set-json" "NAME=JSON" "Set a parameter to any JSON value; repeatable" parseJsonValue)
            , many (parseOneParam True "pin-json" "NAME=JSON" "Set a JSON parameter value that cannot be overridden; repeatable" parseJsonValue)
            ]
  where
    parseOneParam :: Bool -> String -> String -> String -> (String -> Either String Aeson.Value) -> Parser (Text, ProcessValue)
    parseOneParam pinned longName meta helpText parseVal =
        option
            (eitherReader (parseNameValue pinned parseVal))
            (long longName <> metavar meta <> help helpText)

    parseNameValue :: Bool -> (String -> Either String Aeson.Value) -> String -> Either String (Text, ProcessValue)
    parseNameValue pinned parseVal raw = case break (== '=') raw of
        (name, '=' : val) | not (null name) -> do
            v <- parseVal val
            Right (Text.pack name, ProcessValue v pinned)
        _ -> Left ("expected NAME=VALUE, got: " <> raw)

    parseStringValue :: String -> Either String Aeson.Value
    parseStringValue = Right . Aeson.String . Text.pack

    parseJsonValue :: String -> Either String Aeson.Value
    parseJsonValue raw = case Aeson.eitherDecodeStrict (TextEnc.encodeUtf8 (Text.pack raw)) of
        Left err -> Left ("invalid JSON: " <> err)
        Right v -> Right v

-------------------------------------------------------------------------------
-- Main Entry Point
-------------------------------------------------------------------------------

main :: IO ()
main = do
    -- Started as the Landlock launcher of a sandboxed bash tool: confine
    -- and exec it, never returning (System.Agents.Tools.Landlock).
    Landlock.landlockLauncherHook
    hSetBuffering stderr LineBuffering
    hSetBuffering stdout LineBuffering
    refuseInitWithoutAgentFile
    argzparam <- initArgParserArgs
    (prog =<< execParser (infoProg argzparam)) `finally` shutdownBudget
  where
    infoProg argzparam =
        info
            (parseProgOptions argzparam <**> helper)
            ( fullDesc
                <> progDesc "Your favorite agent framework."
                <> header "hi"
            )

    traceExtra :: Prod.Tracer IO a -> Maybe (Prod.Tracer IO a) -> Prod.Tracer IO a
    traceExtra t1 Nothing = t1
    traceExtra t1 (Just t2) = Prod.traceBoth t1 t2

    prog :: Prog -> IO ()
    prog pargs = do
        ScriptRuntime.setToolRuntimeConfig pargs.progToolRuntime
        showFileTracer <- makeShowLogFileTracer pargs.logFile
        baseJsonFileTracer1 <- traverse makeFileJsonTracer pargs.logJsonFile
        let logFileJsonTracer =
                case baseJsonFileTracer1 of
                    Nothing -> Nothing
                    Just t -> Just $ choose (maybeToEither . toJsonTrace) Prod.silent t
        baseHttpTracer1 <- traverse (makeHttpJsonTrace Prod.silent . Text.pack) pargs.logHttp
        let logHttpTracer =
                case baseHttpTracer1 of
                    Nothing -> Nothing
                    Just t -> Just $ choose (maybeToEither . toJsonTrace) Prod.silent t

        let baseTracer = showFileTracer `traceExtra` logHttpTracer `traceExtra` logFileJsonTracer

        -- @todos/buckette-integration.md@ §2.4 (slice 15): the tenant's setup
        -- comes before there is a run-time key to set the budget up with.
        case pargs.mainCommand of
            Budget (BudgetInit spec keyVar keyId mint) ->
                runBudgetInit pargs.apiKeysFile pargs.progBuckette pargs.progBudgetFlags spec keyVar keyId mint >>= exitWith
            _ -> pure ()

        -- @todos/buckette-integration.md@ §2: the process's budget, before any agent loads.
        budgetSetup <- setupBudget pargs.apiKeysFile pargs.progBuckette pargs.progBudgetFlags (Prod.contramap BudgetTrace baseTracer)
        case budgetSetup of
            Right () -> pure ()
            Left errs -> do
                mapM_ (Text.hPutStrLn stderr) errs
                exitWith (ExitFailure 2)

        -- Use the SessionStore from program configuration
        let sessionStore = pargs.progSessionStore

        -- Merge --params-file values under the flag-supplied ones (flags win)
        fileParams <- mapM readParamsFile pargs.progParamsFiles
        let mergedParams = Map.union pargs.progParams (Map.unions fileParams)
            pargs' = pargs{progParams = mergedParams}

        -- Phase 5 leftover from Phase 4 (@todos/os-as-standalone-server.md@):
        -- with 'tui --attach', the server owns the agents -- a '--agent
        -- SLUG' the attached server knows but this machine has no local
        -- file for must not fail startup here. Skip local resolution
        -- entirely for that case; every other command keeps resolving
        -- against local agent files as before.
        case pargs'.mainCommand of
            TerminalUI tuiOpts | isJust tuiOpts.tuiAttach ->
                runCommand pargs' baseTracer sessionStore []
            -- 'budget' reads the tenant only.
            Budget (BudgetStatus asJson) -> runBudgetStatus asJson >>= exitWith
            Budget BudgetInit{} -> pure ()
            -- 'spectate' only ever watches a server: nothing local to resolve.
            Spectate _ ->
                runCommand pargs' baseTracer sessionStore []
            _ -> do
                resolvedAgentFiles <- ConfigLoader.resolveAgentFiles (FileLoader.TemplateEnv pargs'.progTemplateLibraries pargs'.progParams) pargs'.agentFiles pargs'.selectedAgentSlug
                case resolvedAgentFiles of
                    Left err -> do
                        Text.hPutStrLn stderr err
                        exitFailure
                    Right agentFiles' -> do
                        requireNamedKeysFile pargs'
                        handle (\(e :: ApiKeysFileError) -> hPutStrLn stderr (displayException e) >> exitFailure) $
                            runCommand pargs' baseTracer sessionStore agentFiles'

    readParamsFile :: FilePath -> IO ProcessParams
    readParamsFile path = do
        result <- ConfigLoader.loadParamsFile path
        case result of
            Left err -> do
                Text.hPutStrLn stderr err
                exitFailure
            Right params -> pure params

{- | A keys file named with @--api-keys@ must exist for the commands that load
agents: a wrong path must not turn into calls without authentication. The
default one (@<config-dir>/secret-keys@) is optional.
-}
requireNamedKeysFile :: Prog -> IO ()
requireNamedKeysFile pargs = when (loadsAgents && pargs.apiKeysFile /= ConfigLoader.secretKeysFileIn pargs.configDir) $ do
    exists <- doesFileExist pargs.apiKeysFile
    unless exists $ do
        Text.hPutStrLn stderr $ "--api-keys " <> Text.pack pargs.apiKeysFile <> ": no such file"
        exitFailure
  where
    loadsAgents = case pargs.mainCommand of
        Check _ -> True
        TerminalUI _ -> True
        OneShot _ -> True
        McpServer -> True
        ToolCall _ -> True
        SessionDurable _ -> True
        Serve _ -> True
        _ -> False

-- | Run the selected command
runCommand :: Prog -> Prod.Tracer IO Trace -> SessionStore.SessionStore -> [FilePath] -> IO ()
runCommand pargs baseTracer sessionStore files =
    case pargs.mainCommand of
        Check checkOpts ->
            CheckCmd.handleCheck (Prod.contramap CheckCmdTrace baseTracer) checkOpts pargs.apiKeysFile pargs.progParams pargs.progTemplateLibraries files
        CheckToolCall opts ->
            CheckToolCallCmd.handleCheckToolCall Prod.silent opts
        Config opts ->
            ConfigCmd.handleConfig pargs.configDir opts
        ListToolCalls opts ->
            ReplayToolCallCmd.handleListToolCalls opts
        ReplayToolCall opts ->
            ReplayToolCallCmd.handleReplayToolCall Prod.silent opts
        TerminalUI tuiOpts ->
            let rc =
                    ConfigLoader.ResolvedConfig
                        { ConfigLoader.rcConfigDir = pargs.configDir
                        , ConfigLoader.rcAgentFiles = files
                        , ConfigLoader.rcLogJsonHttpEndpoint = Nothing
                        , ConfigLoader.rcLogJsonFilepath = pargs.logJsonFile
                        , ConfigLoader.rcLogRawFilepath = Nothing
                        , ConfigLoader.rcSessionStore = sessionStore
                        , ConfigLoader.rcPromptAliases = pargs.progPromptAliases
                        , ConfigLoader.rcSelfDescribeSlug = Nothing
                        , ConfigLoader.rcSelfDescribeDescription = Nothing
                        , ConfigLoader.rcKeymapPath = Nothing
                        , ConfigLoader.rcTemplateLibraries = pargs.progTemplateLibraries
                        , ConfigLoader.rcBuckette = pargs.progBuckette
                        }
             in TUICmd.handleTUI
                    (Prod.contramap TUICmdTrace baseTracer)
                    rc
                    pargs.apiKeysFile
                    tuiOpts
                    files
                    pargs.progParams
        EchoPrompt opts ->
            EchoPromptCmd.handleEchoPrompt pargs.progPromptAliases opts
        OneShot opts ->
            OneShotCmd.handleOneShot (Prod.contramap OneShotCmdTrace baseTracer) sessionStore pargs.apiKeysFile pargs.progParams pargs.progTemplateLibraries files pargs.progPromptAliases opts
        SelfDescribe opts ->
            SelfDescribeCmd.handleSelfDescribe opts pargs.apiKeysFile
        DescribeTool opts ->
            DescribeToolCmd.handleDescribeTool Prod.silent opts
        Initialize ->
            InitializeCmd.handleInitialize pargs.apiKeysFile files
        McpServer ->
            McpServerCmd.handleMcpServer (Prod.contramap McpServerCmdTrace baseTracer) sessionStore pargs.apiKeysFile pargs.progTemplateLibraries files
        SessionPrint opts ->
            SessionPrint.handleSessionPrint opts
        SessionEdit opts ->
            SessionEditCmd.handleSessionEdit opts
        SessionIndex opts ->
            SessionIndexCmd.handleSessionIndex opts
        SessionSearch opts ->
            SessionSearchCmd.handleSessionSearch opts
        Paths opts ->
            PathsCmd.handlePaths opts pargs.configDir files pargs.apiKeysFile sessionStore
        Cowsay opts ->
            CowsayCmd.handleCowsay opts
        Spec opts ->
            SpecCmd.handleSpec opts
        New opts ->
            NewCmd.handleNew pargs.configDir opts
        ToolCall opts ->
            ToolCallCmd.handleToolCall (Prod.contramap ToolCallTrace baseTracer) opts pargs.apiKeysFile pargs.progTemplateLibraries files
        SessionDurable opts ->
            SessionDurableCmd.handleSessionDurable sessionStore pargs.apiKeysFile files pargs.progPromptAliases opts
        Serve opts ->
            handleServe pargs sessionStore files opts
        Spectate opts ->
            SpectateCmd.handleSpectate opts
        -- Handled before the agents load.
        Budget _ -> pure ()

{- | @agents-exe serve@: like @agents-server@, but with the agent files,
API keys and process parameters agents-exe already resolved from
@agents-exe.cfg.json@, @--agent-file@\/@--agent@, @--api-keys@,
@--set@\/@--pin@ and @--params-file@.
-}
handleServe :: Prog -> SessionStore.SessionStore -> [FilePath] -> ServeOptions -> IO ()
handleServe pargs sessionStore files opts = do
    logger <- SrvLog.newHandleLogger stderr
    keysFile <- serveApiKeysFile logger pargs
    named <- agentFilesAreNamed
    let serverOpts =
            (Srv.serverOptionsFromFlags files keysFile opts.serveFlags pargs.progParams)
                { Srv.soLegacySessionDirs = sessionStore.sessionReadPrefixes
                , Srv.soTemplateLibraries = pargs.progTemplateLibraries
                , -- The files of the configuration are looked for again: one
                  -- may have been added. Those of the command line are these.
                  Srv.soCurrentAgentFiles =
                    if named || isJust pargs.selectedAgentSlug
                        then pure files
                        else ConfigLoader.currentAgentFiles =<< defaultConfigDirectory
                }
    result <- try (Srv.runServer serverOpts logger)
    case result of
        Right () -> pure ()
        Left (e :: SomeException) -> do
            SrvLog.logLine logger "server.failed" ["message" .= displayException e]
            exitFailure

-- | Whether the command line names the agent files (@--agent-file@), rather than the configuration.
agentFilesAreNamed :: IO Bool
agentFilesAreNamed = do
    args <- getArgs
    pure $ case execParserPure defaultPrefs (info (parseProgOptions bareArgParserArgs <**> helper) fullDesc) args of
        Success Prog{agentFiles = []} -> False
        _ -> True

-- | Where agents-exe keeps its configuration when nothing says otherwise.
defaultConfigDirectory :: IO FilePath
defaultConfigDirectory = (</> ".config/agents-exe") <$> getHomeDirectory

{- | The API keys file @serve@ hands the server. The default one
(@<config-dir>/secret-keys@) is optional: when it does not exist, the server
starts without keys and calls the LLM endpoints without authentication, for
endpoints that need none (a llama.cpp or ollama server on the LAN). A file
named with @--api-keys@ is used as given, so a wrong path still fails.
-}
serveApiKeysFile :: SrvLog.Logger -> Prog -> IO (Maybe FilePath)
serveApiKeysFile logger pargs
    | pargs.apiKeysFile /= ConfigLoader.secretKeysFileIn pargs.configDir = pure (Just pargs.apiKeysFile)
    | otherwise = do
        exists <- doesFileExist pargs.apiKeysFile
        if exists
            then pure (Just pargs.apiKeysFile)
            else do
                SrvLog.logLine logger "server.no-api-keys" ["path" .= pargs.apiKeysFile, "message" .= ("no API keys file: LLM endpoints are called without authentication" :: Text)]
                pure Nothing

-- | Create HTTP JSON tracer
makeHttpJsonTrace :: (Aeson.ToJSON a) => Prod.Tracer IO HttpClient.Trace -> Text -> IO (Prod.Tracer IO a)
makeHttpJsonTrace baseTracer url = do
    rt <- HttpLogger.Runtime <$> HttpClient.newRuntime HttpClient.NoToken <*> pure url
    pure $ HttpLogger.httpTracer rt baseTracer

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

maybeToEither :: Maybe a -> Either () a
maybeToEither Nothing = Left ()
maybeToEither (Just v) = Right v

-- | Parse a date string in YYYY-MM-DD format
parseDate :: String -> Maybe UTCTime
parseDate = parseTimeM True defaultTimeLocale "%Y-%m-%d"

