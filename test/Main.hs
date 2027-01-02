{-# LANGUAGE OverloadedStrings #-}

module Main where

import System.Agents.LLMs.OpenAI as OpenAI hiding (SystemPrompt)
import System.Agents.Base as Base
import System.Agents.Tools.Context as Context
import qualified System.Agents.Session.Types as SessionTypes
import System.Agents.Session.Types (Session(..), Turn(..), UserTurnContent(..), LlmTurnContent(..),
                                    SystemPrompt(..), UserQuery(..), LlmResponse(..),
                                    StepByteUsage(..), SystemTool(..), SystemToolDefinition(..),
                                    LlmToolCall(..), UserToolResponse(..))
import qualified System.Agents.Session.Base as SessionBase
import qualified System.Agents.AgentTree as AgentTree
import System.Agents.Tools.OpenAPI.Types as OpenAPI hiding (object, (.=))
import System.Agents.Tools.OpenAPI.Resolver as Resolver
import System.Agents.Tools.OpenAPI.Converter as Converter

import Data.Aeson (decode, encode, Value(..), object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Test.Tasty
import Test.Tasty.HUnit

-- Import Phase 8 durable-workflow determinism tests
import qualified DurableWorkflowDeterminismTests
-- Import the comprehensive OpenAPI Toolbox tests
import qualified OpenAPIToolboxTests
-- Import PostgREST parsing tests
import qualified PostgRESTParseTest
-- Import Session Edit tests
import qualified SessionEditTests
-- Import Session Durable CLI tests
import qualified SessionDurableTests
import qualified SessionSearchBackendTests
import qualified AsyncToolCallsTests
import qualified AsyncEngineTraceTests
-- Import SessionPrint tests
import qualified ReloadSignalTests
import qualified RunSessionFileTests
import qualified SessionNarrowTests
import qualified SessionPrintTests
-- Import EndpointPredicate tests
import qualified EndpointPredicateTests
import qualified BindingsTests
import qualified BashSubcommandsTests
import qualified ScriptArgumentTests
import qualified ScriptEnvironmentTests
import qualified BashToolsV2Tests
import qualified BashToolsServiceTests
import qualified BashToolsRuntimeTests
import qualified BashToolsCheckTests
import qualified BashToolsCapabilityTests
-- Import Skills tests
-- Import FileSandbox predicate tests
import qualified FileSandboxPredicateTests
import qualified FileSandboxRefTests
import qualified SkillSourcesTests
import qualified SkillsTests
import qualified BudgetTests
import qualified ContainerBudgetTests
import SessionBudgetTests (sessionBudgetTests)
import qualified DelegationTests
import qualified ToolBudgetTests
import qualified RunLimitsTests
import qualified ScriptClientCallsTests
-- Import MCP Implementation tests
import qualified McpEnvTests
import qualified McpImplementationTests
import qualified McpProgressTests
-- Import ToolPortal tests
import qualified ToolNotFoundTests
import qualified ToolPortalTests
-- Import LuaToolbox security tests
import qualified LuaToolboxSecurityTests
-- Import ModelCatalog tests
import qualified ModelCatalogTests
-- Import 'new agent' bootstrap tests
import qualified NewAgentTests
-- Import LuaToolbox comprehensive tests
import qualified LuaToolboxTests
-- Import luaToJsonValue specific tests
-- Import official feature-test agent validation
import qualified OfficialAgentsTests
import qualified LuaToolboxJsonValueTests
import qualified SqliteBlobTests
import qualified SqliteChangedRowsTests
import qualified SqliteQueryDescriptionTests
import qualified SystemToolDescriptionTests
import qualified SqliteReadOnlyTests
import qualified SqliteOwnConnectionTests
import qualified SqlitePromoteTests
import qualified SqliteSeveralStatementsTests
import qualified SqliteRealTests
import qualified SqliteRestoreFromTests
-- Import LuaToolbox HTTP module tests
import qualified LuaToolboxHttpTests
import qualified LuaToolboxHttpDenylistTests
import qualified LuaToolboxArgumentTests
import qualified LuaToolboxFileLinesTests
import qualified LuaToolboxOutputTests
import qualified LuaToolboxTimeLimitTests
-- Import OS Core ECS tests
import qualified OS.CoreTests
-- Import OS Conversation tests
import qualified OS.ConversationTests
-- Import OS Resources tests
import qualified OS.ResourcesTests
-- Import OS Concurrent tests
import qualified OS.ConcurrentTests
-- Import OS Integration tests
import qualified OS.IntegrationTests
-- Import Activation Session tests
import qualified ActivationSessionTests
-- Import DeveloperToolbox tests
import qualified DeveloperToolboxTests
-- Import DeveloperToolbox write-range specific tests
-- Import DeveloperToolbox write-range specific tests
import qualified DeveloperToolboxSearchTests
import qualified DeveloperToolboxWriteRangeTests
-- Import DeveloperToolbox patch-file specific tests
import qualified DeveloperToolboxPatchTests
-- Import durable workflow (Phase 2) tests
import qualified ActivationStepTests
import qualified AgentFactoryTests
import qualified GivenAddressesTests
import qualified SessionIntrospectionTests
import qualified SessionMetadataTests
import qualified ContinuationConsistencyTests
import qualified MediaContentPartTests
import qualified BuiltinToolArgumentTests
import qualified HttpFailureTests
import qualified ModelTimeoutTests
import qualified ToolOutputUtf8Tests
import qualified ToolResultCapTests
import qualified OpenAIStreamTests
import qualified ProtocolTests
import qualified RunnerCoordinationTests
import qualified SandboxClaimTests
import qualified MessageAfterAnswerTests
import qualified ResumeAfterPauseTests
import qualified ServiceMailTests
import qualified RunnerTests
import qualified HelperCallModesTests
import qualified HelperDiscoveryTests
import qualified ToolPathsTests
import qualified SessionSandboxLimitsTests
import qualified SessionSandboxExportTests
import qualified SessionSandboxOwnershipTests
import qualified SessionSandboxStartTests
import qualified SessionSandboxTests
import qualified SessionSandboxRunnerTests
import qualified TailCallTests
import qualified McpImageTests
import qualified ShowFileTests
import qualified OwnerIsolationTests
import qualified System.Environment as Env
import qualified HostClientTests
import qualified HttpClientTests
import qualified InitCommandTests
import qualified ApiKeysTests
import qualified HostLegacySessionTests
import qualified DurableWorkflowTests
import qualified NarrowingTests
import qualified MailboxTests
import qualified ConfigLoaderTests
import qualified TemplateTests
import qualified TuiDraftTests
import qualified TuiFileBrowserTests
import qualified SpectateTests
import qualified TuiPendingTests
import qualified SqliteVersionsTests
import qualified SqliteVersionedBehaviourTests
import qualified ModelAddressTests
import qualified TypedKeyTests
import qualified SessionValuesTests
import qualified System.Agents.Tools.Landlock as Landlock

{- | Run sequentially unless asked otherwise: several tests change the
process working directory, and tasty >=1.5.4 turns its default @-j@ into
real parallelism (@+RTS -N@), which makes them race.
-}
main :: IO ()
main = do
    -- The Landlock tests run tools through this binary as the launcher.
    Landlock.landlockLauncherHook
    ToolPortalTests.portalStdoutProbeHook
    threads <- Env.lookupEnv "TASTY_NUM_THREADS"
    case threads of
        Nothing -> Env.setEnv "TASTY_NUM_THREADS" "1"
        Just _ -> pure ()
    defaultMain tests

tests :: TestTree
tests =
    testGroup
        "All Tests"
        [ openAIRateLimitTests
        , OfficialAgentsTests.officialAgentsTestSuite
        , extraAgentRefTests
        , agentSerializationTests
        , bashToolboxTests
        , turnRetroCompatibilityTests
        , turnRoundTripTests
        , OS.CoreTests.coreTests
        , OS.ConversationTests.conversationTests
        , OS.ResourcesTests.resourcesTests
        , OS.ConcurrentTests.concurrentTests
        , OS.IntegrationTests.integrationTests
        , OpenAPIToolboxTests.tests
        , PostgRESTParseTest.tests
        , SessionEditTests.tests
        , SessionEditTests.tests
        , SessionDurableTests.tests
        , SessionSearchBackendTests.tests
        , AsyncToolCallsTests.tests
        , AsyncEngineTraceTests.tests
        , RunSessionFileTests.tests
        , ReloadSignalTests.tests
        , SessionNarrowTests.tests
        , SessionPrintTests.tests
        , EndpointPredicateTests.tests
        , BindingsTests.tests
        , BashSubcommandsTests.tests
        , ScriptArgumentTests.tests
        , ScriptEnvironmentTests.tests
        , BashToolsV2Tests.tests
        , BashToolsServiceTests.tests
        , BashToolsRuntimeTests.tests
        , BashToolsCheckTests.tests
        , BashToolsCapabilityTests.tests
        , NarrowingTests.tests
        , SkillsTests.skillsTestSuite
        , SkillSourcesTests.tests
        , BudgetTests.budgetTestSuite
        , ContainerBudgetTests.tests
        , sessionBudgetTests
        , DelegationTests.delegationTestSuite
        , ToolBudgetTests.toolBudgetTestSuite
        , RunLimitsTests.tests
        , ScriptClientCallsTests.tests
        , FileSandboxPredicateTests.tests
        , FileSandboxRefTests.tests
        , ActivationSessionTests.activationSessionTestSuite
        , ActivationStepTests.tests
        , ModelCatalogTests.tests
        , NewAgentTests.tests
        , McpImplementationTests.mcpImplementationTestSuite
        , McpProgressTests.tests
        , McpEnvTests.tests
        , ToolNotFoundTests.toolNotFoundTestSuite
        , ToolPortalTests.toolPortalTestSuite
        , LuaToolboxSecurityTests.tests
        , LuaToolboxTests.luaToolboxTests
        , LuaToolboxJsonValueTests.luaToJsonValueTests
        , SqliteBlobTests.tests
        , SqliteChangedRowsTests.tests
        , SqliteQueryDescriptionTests.tests
        , SystemToolDescriptionTests.tests
        , SqliteReadOnlyTests.tests
        , SqliteOwnConnectionTests.tests
        , SqlitePromoteTests.tests
        , SqliteSeveralStatementsTests.tests
        , SqliteRealTests.tests
        , SqliteRestoreFromTests.tests
        , LuaToolboxHttpTests.luaToolboxHttpTests
        , LuaToolboxHttpDenylistTests.luaToolboxHttpDenylistTests
        , LuaToolboxArgumentTests.luaToolboxArgumentTests
        , LuaToolboxTimeLimitTests.luaToolboxTimeLimitTests
        , LuaToolboxFileLinesTests.tests
        , LuaToolboxOutputTests.luaToolboxOutputTests
        , DeveloperToolboxTests.tests
        , DeveloperToolboxWriteRangeTests.tests
        , DeveloperToolboxSearchTests.tests
        , DeveloperToolboxPatchTests.tests
        , DurableWorkflowDeterminismTests.tests
        , DurableWorkflowTests.tests
        , AgentFactoryTests.tests
        , GivenAddressesTests.tests
        , SessionIntrospectionTests.tests
        , SessionMetadataTests.tests
        , ContinuationConsistencyTests.tests
        , MediaContentPartTests.tests
        , BuiltinToolArgumentTests.tests
        , ToolOutputUtf8Tests.tests
        , HttpFailureTests.tests
        , ModelTimeoutTests.tests
        , ToolResultCapTests.tests
        , OpenAIStreamTests.tests
        , ProtocolTests.tests
        , RunnerTests.tests
        , MessageAfterAnswerTests.tests
        , ServiceMailTests.tests
        , ResumeAfterPauseTests.tests
        , HelperCallModesTests.tests
        , HelperDiscoveryTests.tests
        , ToolPathsTests.tests
        , SessionSandboxTests.tests
        , SessionSandboxLimitsTests.tests
        , SessionSandboxExportTests.tests
        , SessionSandboxOwnershipTests.tests
        , SessionSandboxStartTests.tests
        , SessionSandboxRunnerTests.tests
        , TailCallTests.tests
        , McpImageTests.tests
        , ShowFileTests.tests
        , OwnerIsolationTests.tests
        , RunnerCoordinationTests.tests
        , SandboxClaimTests.tests
        , HostClientTests.tests
        , HttpClientTests.tests
        , InitCommandTests.tests
        , ApiKeysTests.tests
        , TypedKeyTests.tests
        , ModelAddressTests.tests
        , SessionValuesTests.tests
        , HostLegacySessionTests.tests
        , MailboxTests.tests
        , ConfigLoaderTests.tests
        , TemplateTests.tests
        , TuiDraftTests.tests
        , TuiFileBrowserTests.tests
        , TuiPendingTests.tests
        , SqliteVersionsTests.tests
        , SqliteVersionedBehaviourTests.tests
        , SpectateTests.tests
        ]

openAIRateLimitTests :: TestTree
openAIRateLimitTests =
    testGroup
        "OpenAI rate-limits"
        [ testCase "1d1h1m1s" $
            parseRateLimitDelay "1d1h1m1s" @?= 1 + 60 + 3600 + 86400
        , testCase "1h1m1s" $
            parseRateLimitDelay "1h1m1s" @?= 1 + 60 + 3600
        , testCase "1m1s" $
            parseRateLimitDelay "1m1s" @?= 1 + 60
        , testCase "1s" $
            parseRateLimitDelay "1s" @?= 1
        , testCase "1.376s" $
            parseRateLimitDelay "1.376s" @?= 2
        , testCase "120ms" $
            parseRateLimitDelay "120ms" @?= 1
        , testCase "26.001s" $
            parseRateLimitDelay "26.001s" @?= 27
        ]

extraAgentRefTests :: TestTree
extraAgentRefTests =
    testGroup
        "ExtraAgentRef JSON serialization"
        [ testCase "serialize to JSON" $ do
            let ref = Base.ExtraAgentRef { Base.extraAgentSlug = "helper-bot", Base.extraAgentPath = "./helpers/bot.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Nothing, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing }
            let json = encode ref
            Text.unpack (decodeUtf8 json) @?= "{\"slug\":\"helper-bot\",\"path\":\"./helpers/bot.json\"}"
        , testCase "deserialize from JSON" $ do
            let json = "{\"slug\":\"helper-bot\",\"path\":\"./helpers/bot.json\"}"
            let mRef = decode (encodeUtf8 json) :: Maybe Base.ExtraAgentRef
            mRef @?= Just (Base.ExtraAgentRef { Base.extraAgentSlug = "helper-bot", Base.extraAgentPath = "./helpers/bot.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Nothing, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing })
        , testCase "round-trip" $ do
            let ref = Base.ExtraAgentRef { Base.extraAgentSlug = "superb-agent", Base.extraAgentPath = "../superb/agent.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Nothing, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing }
            let json = encode ref
            let mRef = decode json :: Maybe Base.ExtraAgentRef
            mRef @?= Just ref
        , testCase "narrowable: false round-trips (§8, Phase 6)" $ do
            let ref = Base.ExtraAgentRef { Base.extraAgentSlug = "diff-reviewer", Base.extraAgentPath = "./diff-reviewer.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Just False, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing }
            let json = encode ref
            Text.unpack (decodeUtf8 json) @?= "{\"slug\":\"diff-reviewer\",\"path\":\"./diff-reviewer.json\",\"narrowable\":false}"
            let mRef = decode json :: Maybe Base.ExtraAgentRef
            mRef @?= Just ref
        ]
  where
    encodeUtf8 = LBS.fromStrict . Text.encodeUtf8
    decodeUtf8 = Text.decodeUtf8 . LBS.toStrict

agentSerializationTests :: TestTree
agentSerializationTests =
    testGroup
        "Agent JSON serialization"
        [ testCase "backward compatibility - agent without extra-agents" $ do
            let json = Text.unlines
                    [ "{"
                    , "  \"slug\": \"test-agent\","
                    , "  \"apiKeyId\": \"openai\","
                    , "  \"flavor\": \"openai\","
                    , "  \"modelUrl\": \"https://api.openai.com/v1\","
                    , "  \"modelName\": \"gpt-4\","
                    , "  \"announce\": \"A test agent\","
                    , "  \"systemPrompt\": [\"You are helpful\"],"
                    , "  \"toolDirectory\": \"tools\""
                    , "}"
                    ]
            let mAgent = decode (encodeUtf8 json) :: Maybe Base.Agent
            case mAgent of
                Nothing -> assertFailure "Failed to parse agent without extra-agents"
                Just agent -> do
                    Base.slug agent @?= "test-agent"
                    Base.extraAgents agent @?= Nothing
                    Base.builtinToolboxes agent @?= Nothing
                    Base.toolDirectory agent @?= Just "tools"
        , testCase "agent with optional toolDirectory omitted" $ do
            let json = Text.unlines
                    [ "{"
                    , "  \"slug\": \"test-agent\","
                    , "  \"apiKeyId\": \"openai\","
                    , "  \"flavor\": \"openai\","
                    , "  \"modelUrl\": \"https://api.openai.com/v1\","
                    , "  \"modelName\": \"gpt-4\","
                    , "  \"announce\": \"A test agent\","
                    , "  \"systemPrompt\": [\"You are helpful\"]"
                    , "}"
                    ]
            let mAgent = decode (encodeUtf8 json) :: Maybe Base.Agent
            case mAgent of
                Nothing -> assertFailure "Failed to parse agent without toolDirectory"
                Just agent -> do
                    Base.slug agent @?= "test-agent"
                    Base.toolDirectory agent @?= Nothing
        , testCase "agent with extra-agents" $ do
            let json = Text.unlines
                    [ "{"
                    , "  \"slug\": \"boss-kimi\","
                    , "  \"apiKeyId\": \"openrouter\","
                    , "  \"flavor\": \"openai\","
                    , "  \"modelUrl\": \"https://openrouter.ai/api/v1\","
                    , "  \"modelName\": \"moonshot-ai/kimi-k2\","
                    , "  \"toolDirectory\": \"tools\","
                    , "  \"extraAgents\": ["
                    , "    {\"slug\": \"superb-agent\", \"path\": \"../superb/agent.json\"},"
                    , "    {\"slug\": \"helper-bot\", \"path\": \"./helpers/bot.json\"}"
                    , "  ],"
                    , "  \"announce\": \"The agent\","
                    , "  \"systemPrompt\": [\"You are a helpful software agent\"]"
                    , "}"
                    ]
            let mAgent = decode (encodeUtf8 json) :: Maybe Base.Agent
            case mAgent of
                Nothing -> assertFailure "Failed to parse agent with extra-agents"
                Just agent -> do
                    Base.slug agent @?= "boss-kimi"
                    Base.apiKeyId agent @?= "openrouter"
                    case Base.extraAgents agent of
                        Nothing -> assertFailure "extraAgents should not be Nothing"
                        Just refs -> length refs @?= 2
        , testCase "round-trip with extra-agents" $ do
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Nothing
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Just
                        [ Base.ExtraAgentRef { Base.extraAgentSlug = "helper", Base.extraAgentPath = "./helper.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Nothing, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing }
                        ]
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "round-trip without extra-agents" $ do
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Nothing
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "AgentDescription round-trip" $ do
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Just []
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Nothing
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Just
                        [ Base.ExtraAgentRef { Base.extraAgentSlug = "helper", Base.extraAgentPath = "./helper.json", Base.extraAgentWith = Nothing, Base.extraAgentNarrowable = Nothing, Base.extraAgentCallModes = Nothing, Base.extraAgentReport = Nothing, Base.extraAgentSandbox = Nothing }
                        ]
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let desc = Base.AgentDescription agent
            let json = encode desc
            let mDesc = decode json :: Maybe Base.AgentDescription
            mDesc @?= Just desc
        , testCase "round-trip with builtin toolboxes" $ do
            let sqliteDesc = Base.SqliteToolboxDescription
                    { Base.sqliteToolboxName = "memory"
                    , Base.sqliteToolboxDescription = "a set of memories"
                    , Base.sqliteToolboxVersioning = Base.SqliteVersioned Base.SharingConversation Nothing "/path/to/memories.sqlite" Base.keepAllSnapshots
                    , Base.sqliteToolboxActivation = Nothing
                    }
            let builtinToolbox = Base.SqliteToolbox sqliteDesc
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Just [builtinToolbox]
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "round-trip with multiple builtin toolboxes" $ do
            let sqliteDesc1 = Base.SqliteToolboxDescription
                    { Base.sqliteToolboxName = "memory"
                    , Base.sqliteToolboxDescription = "a set of memories"
                    , Base.sqliteToolboxVersioning = Base.SqliteVersioned Base.SharingConversation Nothing "/path/to/memories.sqlite" Base.keepAllSnapshots
                    , Base.sqliteToolboxActivation = Nothing
                    }
            let sqliteDesc2 = Base.SqliteToolboxDescription
                    { Base.sqliteToolboxName = "guidelines"
                    , Base.sqliteToolboxDescription = "a set of guidelines"
                    , Base.sqliteToolboxVersioning = Base.SqliteReadOnly "/path/to/guidelines.sqlite"
                    , Base.sqliteToolboxActivation = Nothing
                    }
            let builtinToolboxes = [Base.SqliteToolbox sqliteDesc1, Base.SqliteToolbox sqliteDesc2]
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Just builtinToolboxes
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "round-trip with LuaToolbox" $ do
            let luaDesc = Base.LuaToolboxDescription
                    { Base.luaToolboxName = "lua"
                    , Base.luaToolboxDescription = "Lua interpreter"
                    , Base.luaToolboxFileSandbox = Nothing
                    , Base.luaToolboxMaxMemoryMB = 256
                    , Base.luaToolboxMaxExecutionTimeSeconds = 300
                    , Base.luaToolboxMaxClientWaitSeconds = Nothing
                    , Base.luaToolboxAllowedTools = ["bash", "sqlite"]
                    , Base.luaToolboxAllowedHosts = ["localhost"]
                    , Base.luaToolboxHttpMode = Nothing
                    , Base.luaToolboxDeniedHosts = Nothing
                    , Base.luaToolboxActivation = Nothing
                    }
            let builtinToolbox = Base.LuaToolbox luaDesc
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.builtinToolboxes = Just [builtinToolbox]
                    , Base.fileSandboxes = Nothing
                    , Base.bashToolboxes = Nothing
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    , Base.extraAgents = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "SqliteSharing round-trip" $ do
            let sharingConv = Base.SharingConversation
            let jsonConv = encode sharingConv
            let mSharingConv = decode jsonConv :: Maybe Base.SqliteSharing
            mSharingConv @?= Just Base.SharingConversation

            let sharingTurn = Base.SharingTurn
            let jsonTurn = encode sharingTurn
            let mSharingTurn = decode jsonTurn :: Maybe Base.SqliteSharing
            mSharingTurn @?= Just Base.SharingTurn

            let sharingToolCall = Base.SharingToolCall
            let jsonToolCall = encode sharingToolCall
            let mSharingToolCall = decode jsonToolCall :: Maybe Base.SqliteSharing
            mSharingToolCall @?= Just Base.SharingToolCall

            let sharingGlobal = Base.SharingGlobal
            let jsonGlobal = encode sharingGlobal
            let mSharingGlobal = decode jsonGlobal :: Maybe Base.SqliteSharing
            mSharingGlobal @?= Just Base.SharingGlobal
        , testCase "SqliteVersioningConfig round-trip" $ do
            let noVersioning = Base.SqliteReadWrite "/path/to/db.sqlite"
            let jsonNoVer = encode noVersioning
            let mNoVer = decode jsonNoVer :: Maybe Base.SqliteVersioningConfig
            mNoVer @?= Just (Base.SqliteReadWrite "/path/to/db.sqlite")
            
            let versioned = Base.SqliteVersioned Base.SharingConversation Nothing "/path/to/db.sqlite" Base.keepAllSnapshots
            let jsonVer = encode versioned
            let mVer = decode jsonVer :: Maybe Base.SqliteVersioningConfig
            mVer @?= Just (Base.SqliteVersioned Base.SharingConversation Nothing "/path/to/db.sqlite" Base.keepAllSnapshots)

            let limited = Base.SqliteVersioned Base.SharingConversation Nothing "/path/to/db.sqlite" (Base.SqliteRetention (Just 10) (Just 7))
            (decode (encode limited) :: Maybe Base.SqliteVersioningConfig) @?= Just limited
        , testCase "SqliteVersioned retention: absent keeps all, invalid limits are rejected" $ do
            let parse :: LBS.ByteString -> Maybe Base.SqliteVersioningConfig
                parse = decode
            fmap Base.vRetention (parse "{\"tag\":\"SqliteVersioned\",\"shared\":\"conversation\",\"basePath\":\"/db\"}")
                @?= Just Base.keepAllSnapshots
            fmap Base.vRetention (parse "{\"tag\":\"SqliteVersioned\",\"shared\":\"conversation\",\"basePath\":\"/db\",\"retention\":{\"maxSnapshots\":5}}")
                @?= Just (Base.SqliteRetention (Just 5) Nothing)
            parse "{\"tag\":\"SqliteVersioned\",\"shared\":\"conversation\",\"basePath\":\"/db\",\"retention\":{\"maxSnapshots\":0}}" @?= Nothing
            parse "{\"tag\":\"SqliteVersioned\",\"shared\":\"conversation\",\"basePath\":\"/db\",\"retention\":{\"maxAgeDays\":-1}}" @?= Nothing
        ]
  where
    encodeUtf8 = LBS.fromStrict . Text.encodeUtf8

bashToolboxTests :: TestTree
bashToolboxTests =
    testGroup
        "Bash Toolbox Descriptions"
        [ testCase "FileSystemDirectory serialization" $ do
            let desc = Base.FileSystemDirectoryDescription
                    { Base.fsDirRoot = Nothing
                    , Base.fsDirPath = "./tools"
                    , Base.fsDirBasenameFilter = Nothing
                    , Base.fsDirActivation = Nothing
                    , Base.fsDirBindings = Nothing
                    , Base.fsDirRuns = Nothing
                    }
            let json = encode desc
            let mDesc = decode json :: Maybe Base.FileSystemDirectoryDescription
            mDesc @?= Just desc
        , testCase "FileSystemDirectory with filter serialization" $ do
            let desc = Base.FileSystemDirectoryDescription
                    { Base.fsDirRoot = Nothing
                    , Base.fsDirPath = "./extra-tools"
                    , Base.fsDirBasenameFilter = Just ".sh"
                    , Base.fsDirActivation = Nothing
                    , Base.fsDirBindings = Nothing
                    , Base.fsDirRuns = Nothing
                    }
            let json = encode desc
            let mDesc = decode json :: Maybe Base.FileSystemDirectoryDescription
            mDesc @?= Just desc
        , testCase "SingleTool serialization" $ do
            let desc = Base.SingleToolDescription
                    { Base.singleToolPath = "/path/to/special-tool.sh"
                    , Base.singleToolActivation = Nothing
                    , Base.singleToolBindings = Nothing
                    , Base.singleToolRuns = Nothing
                    }
            let json = encode desc
            let mDesc = decode json :: Maybe Base.SingleToolDescription
            mDesc @?= Just desc
        , testCase "BashToolboxDescription FileSystemDirectory wrapper" $ do
            let desc = Base.FileSystemDirectoryDescription
                    { Base.fsDirRoot = Nothing
                    , Base.fsDirPath = "./tools"
                    , Base.fsDirBasenameFilter = Just ".sh"
                    , Base.fsDirActivation = Nothing
                    , Base.fsDirBindings = Nothing
                    , Base.fsDirRuns = Nothing
                    }
            let wrapped = Base.FileSystemDirectory desc
            let json = encode wrapped
            let mWrapped = decode json :: Maybe Base.BashToolboxDescription
            mWrapped @?= Just wrapped
        , testCase "BashToolboxDescription SingleTool wrapper" $ do
            let desc = Base.SingleToolDescription
                    { Base.singleToolPath = "/path/to/tool.sh"
                    , Base.singleToolActivation = Nothing
                    , Base.singleToolBindings = Nothing
                    , Base.singleToolRuns = Nothing
                    }
            let wrapped = Base.SingleTool desc
            let json = encode wrapped
            let mWrapped = decode json :: Maybe Base.BashToolboxDescription
            mWrapped @?= Just wrapped
        , testCase "agent with bashToolboxes" $ do
            let fsDir = Base.FileSystemDirectory $ Base.FileSystemDirectoryDescription Nothing "./tools" Nothing Nothing Nothing Nothing
            let single = Base.SingleTool $ Base.SingleToolDescription "/path/to/special.sh" Nothing Nothing Nothing
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Nothing
                    , Base.bashToolboxes = Just [fsDir, single]
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Nothing
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        , testCase "agent with both legacy toolDirectory and bashToolboxes" $ do
            let fsDir = Base.FileSystemDirectory $ Base.FileSystemDirectoryDescription Nothing "./extra-tools" Nothing Nothing Nothing Nothing
            let agent = Base.Agent
                    { Base.slug = "test-agent"
                    , Base.apiKeyId = "openai"
                    , Base.flavor = "openai"
                    , Base.modelUrl = "https://api.openai.com/v1"
                    , Base.modelName = "gpt-4"
                    , Base.announce = "A test agent"
                    , Base.systemPrompt = ["You are helpful"]
                    , Base.toolDirectory = Just "tools"
                    , Base.bashToolboxes = Just [fsDir]
                    , Base.mcpServers = Nothing
                    , Base.openApiToolboxes = Nothing
                    , Base.postgrestToolboxes = Nothing
                    , Base.builtinToolboxes = Nothing
                    , Base.fileSandboxes = Nothing
                    , Base.extraAgents = Nothing
                    , Base.skillSources = Nothing
                    , Base.autoEnableSkills = Nothing
                    , Base.executionMode = Nothing
                    , Base.toolCallPolicyConfig = Nothing
                    , Base.asyncYieldStrategy = Nothing
                    , Base.maxConcurrency = Nothing
                    , Base.asyncCallTimeoutSeconds = Nothing
                    , bindings = Nothing
                    , Base.parameters = Nothing
                    , Base.narrowableHelpers = Nothing
                    , pauseCancelsCalls = Nothing
                    , resumeOnAnyMail = Nothing
                , interruptCompletions = Nothing
                , mailInToolResult = Nothing
                , mailScope = Nothing
                , interruptScope = Nothing, wakeOn = Nothing, streamResultEvents = Nothing, helperCallModes = Nothing, maxDetachedHelpers = Nothing, compaction = Nothing, sessionSandbox = Nothing, budget = Nothing, toolResultMaxBytes = Nothing, sendImages = Nothing, apiKeyParam = Nothing, runLimits = Nothing, sessionNarrowing = Nothing, modelTimeoutSeconds = Nothing
                    }
            let json = encode agent
            let mAgent = decode json :: Maybe Base.Agent
            mAgent @?= Just agent
        ]

turnRetroCompatibilityTests :: TestTree
turnRetroCompatibilityTests =
    testGroup
        "Turn Retro-compatibility"
        [ testCase "parse old session format (turn-v0.001.json) without byteUsage" $ do
            jsonContent <- LBS.readFile "test/data/turn-v0.001.json"
            let mSession = decode jsonContent :: Maybe Session
            case mSession of
                Nothing -> assertFailure "Failed to parse turn-v0.001.json - retro-compatibility broken"
                Just session -> do
                    length (turns session) @?= 2
                    mapM_ (\turn -> turnByteUsage turn @?= Nothing) (turns session)
        ]
  where
    turnByteUsage :: Turn -> Maybe ()
    turnByteUsage (UserTurn _ usage) = fmap (const ()) usage
    turnByteUsage (LlmTurn _ usage) = fmap (const ()) usage

turnRoundTripTests :: TestTree
turnRoundTripTests =
    testGroup
        "Turn Round-trip Tests"
        [ testCase "UserTurn round-trip without byteUsage" $ do
            let userContent = UserTurnContent
                    { userPrompt = SystemPrompt "You are helpful"
                    , userTools = []
                    , userQuery = Just (UserQuery "Hello" [])
                    , userToolResponses = []
                    , userMail = []
                    }
            let turn = UserTurn userContent Nothing
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "UserTurn round-trip with byteUsage" $ do
            let userContent = UserTurnContent
                    { userPrompt = SystemPrompt "You are helpful"
                    , userTools = []
                    , userQuery = Just (UserQuery "Hello" [])
                    , userToolResponses = []
                    , userMail = []
                    }
            let byteUsage = StepByteUsage 1000 500 300 100 100 Nothing
            let turn = UserTurn userContent (Just byteUsage)
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "LlmTurn round-trip without byteUsage" $ do
            let llmResp = SessionTypes.LlmResponse
                    { SessionTypes.responseText = Just "Hello!"
                    , SessionTypes.responseThinking = Just "Thinking..."
                    , SessionTypes.rawResponse = object ["model" .= ("gpt-4" :: Text)]
                    , SessionTypes.responseTokenUsage = Nothing
                    }
            let llmContent = LlmTurnContent
                    { llmResponse = llmResp
                    , llmToolCalls = []
                    }
            let turn = LlmTurn llmContent Nothing
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "LlmTurn round-trip with byteUsage" $ do
            let llmResp = SessionTypes.LlmResponse
                    { SessionTypes.responseText = Just "Hello!"
                    , SessionTypes.responseThinking = Just "Thinking..."
                    , SessionTypes.rawResponse = object ["model" .= ("gpt-4" :: Text)]
                    , SessionTypes.responseTokenUsage = Nothing
                    }
            let llmContent = LlmTurnContent
                    { llmResponse = llmResp
                    , llmToolCalls = []
                    }
            let byteUsage = StepByteUsage 2000 800 700 300 200 Nothing
            let turn = LlmTurn llmContent (Just byteUsage)
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "UserTurn with tool responses round-trip" $ do
            let toolCall = LlmToolCall (object ["id" .= ("call-1" :: Text)])
            let toolResponse = JsonResponse (object ["result" .= ("success" :: Text)])
            let userContent = UserTurnContent
                    { userPrompt = SystemPrompt "You are helpful"
                    , userTools = []
                    , userQuery = Nothing
                    , userToolResponses = [(toolCall, toolResponse)]
                    , userMail = []
                    }
            let turn = UserTurn userContent Nothing
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "LlmTurn with tool calls round-trip" $ do
            let llmResp = SessionTypes.LlmResponse
                    { SessionTypes.responseText = Just "I'll help you"
                    , SessionTypes.responseThinking = Nothing
                    , SessionTypes.rawResponse = object ["choices" .= ([] :: [Value])]
                    , SessionTypes.responseTokenUsage = Nothing
                    }
            let toolCall1 = LlmToolCall (object ["id" .= ("call-1" :: Text)])
            let toolCall2 = LlmToolCall (object ["id" .= ("call-2" :: Text)])
            let llmContent = LlmTurnContent
                    { llmResponse = llmResp
                    , llmToolCalls = [toolCall1, toolCall2]
                    }
            let turn = LlmTurn llmContent Nothing
            let json = encode turn
            let mDecoded = decode json :: Maybe Turn
            mDecoded @?= Just turn
        , testCase "Session round-trip with mixed turns" $ do
            sessionId <- SessionBase.newSessionId
            turnId' <- SessionBase.newTurnId
            
            let userTurn1 = UserTurn
                    (UserTurnContent
                        { userPrompt = SystemPrompt "You are helpful"
                        , userTools = []
                        , userQuery = Just (UserQuery "First query" [])
                        , userToolResponses = []
                        , userMail = []
                        })
                    Nothing
            
            let llmTurn = LlmTurn
                    (LlmTurnContent
                        { llmResponse = SessionTypes.LlmResponse
                            { SessionTypes.responseText = Just "Response"
                            , SessionTypes.responseThinking = Nothing
                            , SessionTypes.rawResponse = object ["model" .= ("gpt-4" :: Text)]
                            , SessionTypes.responseTokenUsage = Nothing
                            }
                        , llmToolCalls = []
                        })
                    (Just (StepByteUsage 1000 400 400 100 100 Nothing))
            
            let userTurn2 = UserTurn
                    (UserTurnContent
                        { userPrompt = SystemPrompt "You are helpful"
                        , userTools = []
                        , userQuery = Just (UserQuery "Second query" [])
                        , userToolResponses = []
                        , userMail = []
                        })
                    Nothing
            
            let session = Session
                    { turns = [userTurn1, llmTurn, userTurn2]
                    , sessionId = sessionId
                    , forkedFromSessionId = Nothing
                    , continuedFrom = Nothing
                    , turnId = turnId'
                    , sessionVersion = Nothing
                    , sessionExecutionMode = Nothing
                    , mailCursor = 0
                    }
            
            let json = encode session
            let mDecoded = decode json :: Maybe Session
            mDecoded @?= Just session
        , testCase "Session round-trip with fork info" $ do
            origSessionId <- SessionBase.newSessionId
            forkedFromId <- SessionBase.newSessionId
            turnId' <- SessionBase.newTurnId
            
            let session = Session
                    { turns = []
                    , sessionId = origSessionId
                    , forkedFromSessionId = Just forkedFromId
                    , continuedFrom = Nothing
                    , turnId = turnId'
                    , sessionVersion = Nothing
                    , sessionExecutionMode = Nothing
                    , mailCursor = 0
                    }
            
            let json = encode session
            let mDecoded = decode json :: Maybe Session
            mDecoded @?= Just session
        , testCase "encoded Turn has correct structure" $ do
            let userContent = UserTurnContent
                    { userPrompt = SystemPrompt "Test"
                    , userTools = []
                    , userQuery = Nothing
                    , userToolResponses = []
                    , userMail = []
                    }
            let turn = UserTurn userContent (Just (StepByteUsage 100 50 30 10 10 Nothing))
            let json = encode turn
            let jsonStr = Text.unpack . Text.decodeUtf8 . LBS.toStrict $ json
            assertBool "JSON should contain tag field" ("\"tag\"" `Text.isInfixOf` Text.pack jsonStr)
            assertBool "JSON should contain contents field" ("\"contents\"" `Text.isInfixOf` Text.pack jsonStr)
            assertBool "JSON should contain byteUsage field" ("\"byteUsage\"" `Text.isInfixOf` Text.pack jsonStr)
            assertBool "JSON should contain UserTurn tag" ("\"UserTurn\"" `Text.isInfixOf` Text.pack jsonStr)
        , testCase "UserTurn without byteUsage omits byteUsage field" $ do
            let userContent = UserTurnContent
                    { userPrompt = SystemPrompt "Test"
                    , userTools = []
                    , userQuery = Nothing
                    , userToolResponses = []
                    , userMail = []
                    }
            let turn = UserTurn userContent Nothing
            let json = encode turn
            let jsonStr = Text.unpack . Text.decodeUtf8 . LBS.toStrict $ json
            assertBool "JSON should contain tag field" ("\"tag\"" `Text.isInfixOf` Text.pack jsonStr)
            assertBool "JSON should contain contents field" ("\"contents\"" `Text.isInfixOf` Text.pack jsonStr)
            let mDecoded = decode json :: Maybe Turn
            assertBool "Should decode successfully" (isJust mDecoded)
        , testCase "decode from new format produces correct Turn" $ do
            let json = "{\"tag\":\"UserTurn\",\"contents\":{\"userPrompt\":\"Test\",\"userTools\":[],\"userQuery\":null,\"userToolResponses\":[]}}"
            let mTurn = decode (LBS.fromStrict $ Text.encodeUtf8 json) :: Maybe Turn
            case mTurn of
                Nothing -> assertFailure "Failed to decode UserTurn from new format"
                Just (UserTurn content Nothing) -> do
                    let SystemPrompt prompt = userPrompt content
                    prompt @?= "Test"
                Just _ -> assertFailure "Expected UserTurn with Nothing byteUsage"
        , testCase "decode from new format with byteUsage" $ do
            let json = "{\"tag\":\"LlmTurn\",\"contents\":{\"llmResponse\":{\"responseText\":\"Hi\",\"responseThinking\":null,\"rawResponse\":{},\"responseTokenUsage\":null},\"llmToolCalls\":[]},\"byteUsage\":{\"stepTotalBytes\":100,\"stepInputBytes\":50,\"stepOutputBytes\":30,\"stepReasoningBytes\":10,\"stepToolBytes\":10,\"stepTokenUsage\":null}}"
            let mTurn = decode (LBS.fromStrict $ Text.encodeUtf8 json) :: Maybe Turn
            case mTurn of
                Nothing -> assertFailure "Failed to decode LlmTurn with byteUsage"
                Just (LlmTurn _ (Just usage)) -> do
                    stepTotalBytes usage @?= 100
                    stepInputBytes usage @?= 50
                    stepOutputBytes usage @?= 30
                    stepReasoningBytes usage @?= 10
                    stepToolBytes usage @?= 10
                Just _ -> assertFailure "Expected LlmTurn with Just byteUsage"
        ]

