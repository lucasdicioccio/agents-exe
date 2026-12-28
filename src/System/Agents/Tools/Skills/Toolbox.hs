{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Skills toolbox with ProgressiveDisclosure framework integration.

This module provides skill tool registration using the generic ProgressiveDisclosure
framework. Each skill becomes a toolgroup, and skill management uses the standard
meta tools (meta_activate_tool, meta_deactivate_tool, meta_discover_tools).

Progressive disclosure:
- Skills are initially hidden (OnDemandActivated "skill:{name}")
- After meta_activate_tool("skill:{name}"), describe and script tools become available
- After meta_deactivate_tool("skill:{name}"), tools are hidden again
- meta_discover_tools lists all available skill toolgroups

This replaces the old custom skill management (skill_list, skill_enable_{name}, etc.)
with the generic framework from System.Agents.Combinators.ProgressiveDisclosure.
-}
module System.Agents.Tools.Skills.Toolbox (
    -- * Trace
    Trace (..),

    -- * Script Name
    ScriptName (..),

    -- * Tool Registration
    skillToToolRegistrations,
    makeDescribeTool,
    makeScriptTool,

    -- * Toolgroup Utilities
    getSkillToolgroups,
    skillToToolgroupName,

    -- * Session sandboxes
    skillDirectoryOfScript,

    -- * Skill Store Operations
    SkillsStore,
    loadSkillsFromSources,
    emptySkillsStore,

    -- * Naming Utilities
    skill2LLMName,
) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import Prod.Tracer (Tracer)
import System.Directory (canonicalizePath)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName, takeDirectory, takeFileName, (</>))
import System.Process (CreateProcess (..), proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.SessionSandbox.Backend (plainExec)
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.ToolRegistration (Tool, ToolRegistration (..))
import qualified System.Agents.ToolRegistration as ToolRegistration
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..), ToolName (..))
import System.Agents.Tools.Activation (Activation (..))
import System.Agents.Tools.Base (CallResult (..), ToolDef (..), mapToolResult)
import qualified System.Agents.Tools.Base as ToolBase
import System.Agents.Tools.Bash (buildToolEnvironment, prepareToolLaunch, runProcessReportingOutput, runScriptErrorText)
import System.Agents.Tools.ScriptRuntime (Launch (..), getToolRuntimeConfig, setVariables)
import System.Agents.Tools.Context (ToolCall (..), ToolExecutionContext (..))
import qualified System.Agents.Tools.ScriptTypes as ST
import System.Agents.Tools.Skills.Source (loadSkillsFromSources)
import System.Agents.Tools.Skills.Types

-------------------------------------------------------------------------------
-- Trace Events
-------------------------------------------------------------------------------

{- | Trace events for monitoring skills toolbox operations.

These events allow tracking of:
* Skill loading
* Script execution
-}
data Trace
    = -- | Started loading skills from sources
      SkillsLoadingTrace ![SkillSource]
    | -- | Skill loaded successfully
      SkillLoadedTrace !SkillName !FilePath
    | -- | Error loading skill
      SkillLoadErrorTrace !FilePath !Text
    | -- | Script executed successfully
      ScriptExecutedTrace !SkillName !ScriptName !Int
    | -- | Script execution failed
      ScriptExecutionErrorTrace !SkillName !ScriptName !Text
    deriving (Show)

-------------------------------------------------------------------------------
-- Tool Registration
-------------------------------------------------------------------------------

newtype ScriptName = ScriptName {unScriptName :: FilePath}
    deriving (Show, Aeson.ToJSON, Aeson.FromJSON)

scriptName :: ST.ScriptDescription -> ScriptName
scriptName sd = ScriptName $ takeBaseName sd.scriptPath

{- | Convert a skill to its tool registrations with ProgressiveDisclosure activation.

Each skill becomes a toolgroup "skill:{name}" with:
- A describe tool (shows skill metadata and instructions)
- Script tools for each script in the skill

All tools are marked with OnDemandActivated so they only appear after
meta_activate_tool("skill:{name}") is called.
-}
skillToToolRegistrations :: Skill -> [ToolRegistration]
skillToToolRegistrations skill =
    let skillToolgroup = skillToToolgroupName (skillMetadata skill).smName
        -- Describe tool for the skill
        describeTool = (makeDescribeTool skill){toolActivation = Just $ OnDemandActivated skillToolgroup}
        -- Script tools (all share same toolgroup - enabling skill enables all scripts)
        scriptTools = map (\s -> (makeScriptTool skill s){toolActivation = Just $ OnDemandActivated skillToolgroup}) (skillScripts skill)
     in describeTool : scriptTools

{- | Get all skill toolgroup names for use with meta_discover_tools.

Returns a Set of toolgroup names in the format "skill:{name}" for all skills
in the store.
-}
getSkillToolgroups :: SkillsStore -> Set Text
getSkillToolgroups store =
    Set.fromList $ map (skillToToolgroupName . smName . skillMetadata) (allSkills store)

{- | Convert a skill name to its toolgroup name.

Format: "skill:{skill_name}"
Example: skillToToolgroupName (SkillName "pdf-processing") = "skill:pdf-processing"
-}
skillToToolgroupName :: SkillName -> Text
skillToToolgroupName skillName = "skill:" <> skillNameToText skillName

-------------------------------------------------------------------------------
-- Tool Builders
-------------------------------------------------------------------------------

{- | Make the skill_describe_{name} tool.

Returns skill metadata, instructions, and available scripts.
This tool is activated on-demand via the ProgressiveDisclosure framework.
-}
makeDescribeTool :: Skill -> ToolRegistration
makeDescribeTool skill =
    let llmName = skill2LLMName "describe" (skillMetadata skill).smName
        llmDesc = "Get metadata and instructions for skill: " <> (skillMetadata skill).smDescription
        -- Build the response structure
        responseObj =
            Aeson.object
                [ "name" Aeson..= (skillMetadata skill).smName
                , "description" Aeson..= (skillMetadata skill).smDescription
                , "license" Aeson..= (skillMetadata skill).smLicense
                , "compatibility" Aeson..= (skillMetadata skill).smCompatibility
                , "metadata" Aeson..= (skillMetadata skill).smMetadata
                , "instructions" Aeson..= skillInstructions skill
                , "scripts"
                    Aeson..= [ scriptName sd
                             | sd <- skillScripts skill
                             ]
                , "references"
                    Aeson..= [ name
                             | ReferenceInfo{riName = name} <- skillReferences skill
                             ]
                ]
        responseBytes = LByteString.toStrict $ Aeson.encode responseObj

        tool :: Tool ()
        tool =
            ToolBase.Tool
                { ToolBase.toolDef = MetaTool "skill-describe"
                , ToolBase.toolRun = \_tracer _ctx _args ->
                    pure $ BlobToolSuccess () responseBytes Nothing
                }

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool
                else Nothing
     in ToolRegistration tool (makeToolDecl llmName llmDesc []) find Nothing

{- | Make a script execution tool for a skill.

Script tools are activated on-demand along with their parent skill via
the ProgressiveDisclosure framework.
-}
makeScriptTool :: Skill -> ST.ScriptDescription -> ToolRegistration
makeScriptTool skill script =
    let llmName = makeScriptToolName (skillMetadata skill).smName (scriptName script)
        -- Use the description from describe output, with fallback
        llmDesc = script.scriptInfo.scriptDescription
        -- Build parameter properties from the script's describe output (siArgs)
        paramProps = map scriptArgToParam script.scriptInfo.scriptArgs

        tool :: Tool ()
        tool =
            ToolBase.Tool
                { -- Store the script's path and describe result in toolDef, like BashTool does
                  ToolBase.toolDef = SkillScriptTool script
                , ToolBase.toolRun = runScriptTool script
                }

        find :: ToolCall -> Maybe (Tool ToolCall)
        find call =
            if call.callToolName == getToolName llmName
                then Just $ mapToolResult (const call) tool
                else Nothing
     in ToolRegistration tool (makeToolDecl llmName llmDesc paramProps) find Nothing

{- | Execute a skill script with the provided arguments.

Implements the describe/run protocol:

1. Pair the script's declared arguments (siArgs from describe) with the values
   of the call, as 'System.Agents.Tools.Bash.runValue' does
2. Run @script run@ with the command line arguments, standard input and
   @env@-mode variables these make
3. Return the result

In a session with a sandbox the script runs inside it, like a bash tool
('runInSandbox'). Otherwise it runs on the host, as follows.

The script inherits this process's environment. Its @env@-mode arguments and
the session's identifiers replace what it holds under the same names, as for a
bash tool ('buildToolEnvironment'); @AGENT_SESSION_JSON@ is left out.
-}
runScriptTool ::
    ST.ScriptDescription ->
    Tracer IO ToolRegistration.Trace ->
    ToolExecutionContext ->
    Aeson.Value ->
    IO (CallResult ())
runScriptTool script _tracer ctx args = do
    case ST.collectArguments script.scriptInfo args of
        Left err ->
            return $ BlobToolSuccess () (Text.encodeUtf8 $ "Argument parsing error: " <> Text.pack err) Nothing
        Right values -> do
            let cmdArgs = "run" : map Text.unpack (ST.flattenArguments values)
            let stdin = Text.encodeUtf8 (ST.flattenInput values)
            -- Skills' scripts never got the whole session, which can be too
            -- large for an environment variable and stop the script starting.
            let sessionIds = ctx{ctxFullSession = Nothing}
            -- Asked once: from here on, a script that has to run in the
            -- sandbox runs there or not at all.
            sandbox <- case ctx.ctxSessionSandbox of
                Nothing -> pure Nothing
                Just hook -> (\active -> if active then Just hook else Nothing) <$> hook.sshActive
            result <- case sandbox of
                Just hook -> runInSandbox hook sessionIds script cmdArgs (ST.flattenEnv values) stdin
                Nothing -> do
                    baseEnv <- getEnvironment
                    let toolEnv = setVariables (buildToolEnvironment (Just sessionIds) baseEnv) (ST.flattenEnv values)
                    let process = (proc script.scriptPath cmdArgs){env = Just toolEnv}
                    onIOError (readCreateProcessWithExitCode process stdin)
            case result of
                Left problem ->
                    return $ BlobToolSuccess () (Text.encodeUtf8 $ "Script execution error: " <> problem) Nothing
                Right (exitCode, stdout, stderr) -> case exitCode of
                    ExitSuccess ->
                        return $ BlobToolSuccess () stdout Nothing
                    ExitFailure code ->
                        let errorOutput =
                                Text.encodeUtf8 $
                                    Text.unlines
                                        [ "Script failed with exit code " <> Text.pack (show code)
                                        , "stdout: " <> Text.decodeUtf8With lenientDecode stdout
                                        , "stderr: " <> Text.decodeUtf8With lenientDecode stderr
                                        ]
                         in return $ BlobToolSuccess () errorOutput Nothing

onIOError :: IO a -> IO (Either Text a)
onIOError action = either (\(e :: IOException) -> Left (Text.pack (show e))) Right <$> try action

{- | Run a skill's script inside the session's sandbox
(@todos/session-sandbox.md@ §9), launched as a bash tool is
('prepareToolLaunch'): in the sandbox's @workdir@, with none of the host's
variables, and with a cancel that reaches the process inside. The skill's
directory is mounted there read-only ('System.Agents.Host.nodeSandboxNeeds').

Fails closed: whatever goes wrong is the call's error, and the script never
runs on the host instead.
-}
runInSandbox ::
    SessionSandboxHook ->
    ToolExecutionContext ->
    ST.ScriptDescription ->
    [String] ->
    [(String, String)] ->
    ByteString ->
    IO (Either Text (ExitCode, ByteString, ByteString))
runInSandbox hook ctx script args argEnv stdin = do
    cfg <- getToolRuntimeConfig
    path <- pathInSandbox script
    -- The sandbox was there when asked. If it is gone by now, 'sshWrap' says
    -- so, where asking again would give a launch for the host.
    let inside = ctx{ctxSessionSandbox = Just hook{sshActive = pure True}}
    prepared <- prepareToolLaunch cfg (Just inside) path Nothing args [] argEnv
    case prepared of
        Left err -> pure (Left ("the script was not run: " <> runScriptErrorText err))
        Right launch -> do
            result <- onIOError (runProcessReportingOutput (const (pure ())) (processOf launch) stdin)
            case result of
                Right (ExitFailure code, _, _) | code == 126 || code == 127 -> do
                    there <- isThere path
                    pure $ if there then result else Left (missing path)
                _ -> pure result
  where
    processOf :: Launch -> CreateProcess
    processOf launch = (proc launch.launchCommand launch.launchArgs){env = Just launch.launchEnv, cwd = launch.launchCwd}

    -- 126 and 127 are the shell's "cannot run it" and "not found", for the
    -- script itself or for a command it calls: only the first gets our message.
    isThere path = do
        wrapped <- hook.sshExec (plainExec ["test", "-x", path])
        case wrapped of
            Left _ -> pure True
            Right launch -> do
                r <- onIOError (readCreateProcessWithExitCode (processOf launch) "")
                pure $ case r of
                    Right (ExitFailure 1, _, _) -> False
                    _ -> True

    missing path =
        "the script was not run: "
            <> Text.pack path
            <> " is not an executable file in this session's sandbox. The directory of a skill is mounted when the session is created: a session created before this skill was added, or by an agent without it, does not have it. Start a new session to use this skill."

{- | The directory of the skill a script belongs to (@SKILL_DIR\/scripts\/NAME@),
without symbolic links: what a session's sandbox mounts, at the same path.
-}
skillDirectoryOfScript :: ST.ScriptDescription -> IO FilePath
skillDirectoryOfScript script =
    either (const dir) id <$> onIOError (canonicalizePath dir)
  where
    dir = takeDirectory (takeDirectory script.scriptPath)

-- | Where a script is inside a sandbox that mounts its skill's directory.
pathInSandbox :: ST.ScriptDescription -> IO FilePath
pathInSandbox script =
    (\dir -> dir </> takeFileName (takeDirectory script.scriptPath) </> takeFileName script.scriptPath) <$> skillDirectoryOfScript script

-------------------------------------------------------------------------------
-- Helper Functions
-------------------------------------------------------------------------------

{- | Naming policy for skill tools.

Format: skill_{action}_{skill_name}
Examples:
- skill_describe_pdf-processing
- skill_pdf-processing_extract-text
-}
skill2LLMName :: Text -> SkillName -> OpenAI.ToolName
skill2LLMName action skillName =
    OpenAI.ToolName $ "skill_" <> action <> "_" <> skillNameToText skillName

{- | Make a script tool name.

Format: skill_{skill_name}_{script_name}
-}
makeScriptToolName :: SkillName -> ScriptName -> OpenAI.ToolName
makeScriptToolName skillName name =
    OpenAI.ToolName $
        "skill_"
            <> skillNameToText skillName
            <> "_"
            <> (Text.pack $ unScriptName name)

-- | Convert a script arg to a ParamProperty for schema.
scriptArgToParam :: ST.ScriptArg -> ParamProperty
scriptArgToParam arg =
    ParamProperty
        { propertyKey = ST.argName arg
        , propertyType = OpaqueParamType (ST.argTypeString arg)
        , propertyDescription = ST.argDescription arg
        , propertyRequired = ST.argTypeArity arg == ST.Single
        }

-- | Make a tool declaration for OpenAI.
makeToolDecl :: OpenAI.ToolName -> Text -> [ParamProperty] -> ToolDescription
makeToolDecl name desc props =
    ToolDescription
        { toolDescriptionName = name
        , toolDescriptionText = desc
        , toolDescriptionParamProperties = props
        }
