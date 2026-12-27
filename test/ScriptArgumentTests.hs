{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The values a call may give to a script's arguments: strings, numbers and
booleans, passed as plain text in every @mode@, for bash tools and for the
scripts of skills. Arrays and objects are refused with a readable message.
-}
module ScriptArgumentTests (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import Prod.Tracer (Tracer (..))
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnv)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..))
import System.Agents.Session.Base (SessionId (..), TurnId (..))
import System.Agents.Session.Compat (callResultToUserToolResponse)
import System.Agents.Session.Types (UserToolResponse (..))
import System.Agents.ToolPortal (makeToolPortal)
import System.Agents.ToolRegistration (ToolRegistration (..), registerBashToolInLLM)
import System.Agents.Tools.Base (CallResult (..), Tool (..))
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Context (ToolCall (..), ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.ScriptTypes (collectArguments, scriptArgumentText)
import System.Agents.Tools.Skills.Toolbox (makeScriptTool)
import System.Agents.Tools.Skills.Types (Skill (..), SkillMetadata (..), SkillName (..))

tests :: TestTree
tests =
    testGroup
        "Script arguments"
        [ testGroup
            "text of a value"
            [ testCase (json <> " is " <> show expected) $
                fmap scriptArgumentText (Aeson.decode (LBS8.pack json)) @?= Just expected
            | (json, expected) <- texts
            ]
        , testGroup
            "bash tool, by mode"
            [ testCase (mode <> ", " <> json) $
                withTool (describeWith "number" "string" mode) $ \tool -> do
                    r <- Bash.runValue nullTracer tool Nothing (payload json)
                    fmap Text.decodeUtf8 (either (Left . show) Right r) @?= Right (seen mode text)
            | mode <- ["positional", "dashdashspace", "dashdashequal", "env", "stdin"]
            , (json, text) <- samples
            ]
        , testGroup
            "script of a skill, by mode"
            [ testCase (mode <> ", " <> json) $
                withTool (describeWith "number" "string" mode) $ \tool -> do
                    r <- runSkillScript tool (payload json)
                    r @?= seen mode text
            | mode <- ["positional", "dashdashspace", "dashdashequal", "env", "stdin"]
            , (json, text) <- samples
            ]
        , testCase "a skill's script inherits the environment and gets the session's identifiers" $
            withScript (describeWith "string" "string" "env") environmentLines $ \tool -> do
                inherited <- getEnv "PATH"
                r <- runSkillScript tool (payload "\"v\"")
                let nil = UUID.toText UUID.nil
                Text.lines r
                    @?= [ "path=" <> Text.pack inherited
                        , "arg=v"
                        , "session=" <> nil
                        , "conversation=" <> nil
                        , "turn=" <> nil
                        , "json=unset"
                        ]
        , testCase "an absent env argument sets no variable for a skill's script" $
            withScript (describeWith "string" "string" "env") ["echo \"arg=${THE_ARG-unset}\""] $ \tool -> do
                r <- runSkillScript tool (payload "null")
                r @?= "arg=unset\n"
        , testCase "the declared type and backing_type do not matter" $
            sequence_
                [ withTool (describeWith ty backing "positional") $ \tool -> do
                    r <- Bash.runValue nullTracer tool Nothing (payload json)
                    fmap Text.decodeUtf8 (either (Left . show) Right r) @?= Right (seen "positional" text)
                | ty <- ["string", "integer"]
                , backing <- ["string", "number", "boolean"]
                , (json, text) <- [("3", "3"), ("true", "true"), ("\"a b\"", "a b")]
                ]
        , testCase "null counts as absent" $
            withTool (describeWith "number" "number" "positional") $ \tool ->
                fmap (fmap snd) (collectArguments tool.scriptInfo (payload "null")) @?= Right [Nothing]
        , testCase "arrays and objects are refused, naming the argument and what it takes" $
            withTool (describeWith "number" "string" "positional") $ \tool -> do
                fmap (fmap snd) (collectArguments tool.scriptInfo (payload "[1]"))
                    @?= Left "argument 'the-arg': expected a string, a number or a boolean (declared type: number), but got an array"
                fmap (fmap snd) (collectArguments tool.scriptInfo (payload "{\"a\": 1}"))
                    @?= Left "argument 'the-arg': expected a string, a number or a boolean (declared type: number), but got an object"
        , testCase "the refusal reads as a sentence for a model and for tools.call" $
            withTool (describeWith "number" "string" "positional") $ \tool -> do
                r <- Bash.runValue nullTracer tool Nothing (payload "[1]")
                err <- either pure (const (assertFailure "expected a refusal")) r
                let sentence = "invalid arguments: argument 'the-arg': expected a string, a number or a boolean (declared type: number), but got an array" :: Text
                Bash.runScriptErrorText err @?= sentence
                Bash.runScriptErrorText (Bash.ScriptBackendError "cap" "b1" err) @?= "cap (backend b1): " <> sentence
                case callResultToUserToolResponse () (BashToolError () err) of
                    JsonResponse v -> v @?= Aeson.object ["error" Aeson..= ("Bash tool error: " <> sentence)]
                    _ -> assertFailure "expected a JSON response"
                -- tools.call from a Lua script goes through the portal.
                let portal = makeToolPortal nullTracer (pure [registerBashToolInLLM Nothing tool])
                called <- portal Nothing (ToolCall "bash_t" (payload "[1]"))
                called.resultData
                    @?= Aeson.object ["type" Aeson..= ("error" :: Text), "toolType" Aeson..= ("bash" :: Text), "error" Aeson..= sentence]
        , testCase "a skill's script refuses an array the same way" $
            withTool (describeWith "number" "string" "positional") $ \tool -> do
                r <- runSkillScript tool (payload "[1]")
                r @?= "Argument parsing error: argument 'the-arg': expected a string, a number or a boolean (declared type: number), but got an array"
        ]

texts :: [(String, Maybe Text)]
texts =
    [ ("3", Just "3")
    , ("3.0", Just "3")
    , ("-7", Just "-7")
    , ("0", Just "0")
    , ("0e1000000000", Just "0")
    , ("1.5", Just "1.5")
    , ("-0.25", Just "-0.25")
    , ("0.00001", Just "0.00001")
    , ("1e3", Just "1000")
    , ("12345678901234567890", Just "12345678901234567890")
    , ("1e1000000000", Just "1.0e1000000000")
    , ("1e-1000000000", Just "1.0e-1000000000")
    , ("true", Just "true")
    , ("false", Just "false")
    , ("\"3.0\"", Just "3.0")
    , ("\"\"", Just "")
    , ("null", Nothing)
    , ("[]", Nothing)
    , ("{}", Nothing)
    ]

-- | JSON values, and the text the script gets.
samples :: [(String, Text)]
samples = [("3", "3"), ("3.0", "3"), ("1.5", "1.5"), ("true", "true"), ("false", "false"), ("\"3.0\"", "3.0")]

-- | What the fixture prints when it got this text in this mode.
seen :: String -> Text -> Text
seen mode text = case mode of
    "positional" -> out text "" ""
    "dashdashspace" -> out ("--the-arg|" <> text) "" ""
    "dashdashequal" -> out ("--the-arg=" <> text) "" ""
    "env" -> out "" text ""
    _ -> out "" "" text
  where
    out argv env stdin = Text.unlines ["argv=" <> argv, "env=" <> env, "stdin=" <> stdin]

payload :: String -> Aeson.Value
payload json = maybe Aeson.Null id (Aeson.decode (LBS8.pack ("{\"the-arg\": " <> json <> "}")))

describeWith :: String -> String -> String -> String
describeWith ty backing mode =
    "{\"slug\": \"t\", \"description\": \"d\", \"args\": [{\"name\": \"the-arg\", \"description\": \"d\", \"type\": \""
        <> ty
        <> "\", \"backing_type\": \""
        <> backing
        <> "\", \"arity\": \"single\", \"mode\": \""
        <> mode
        <> "\"}]}"

-- | A script that prints its arguments, @THE_ARG@ and its standard input.
withTool :: String -> (Bash.ScriptDescription -> IO a) -> IO a
withTool describe =
    withScript
        describe
        [ "(IFS='|'; echo \"argv=$*\")"
        , "echo \"env=$THE_ARG\""
        , "echo \"stdin=$(cat)\""
        ]

environmentLines :: [String]
environmentLines =
    [ "echo \"path=$PATH\""
    , "echo \"arg=$THE_ARG\""
    , "echo \"session=$AGENT_SESSION_ID\""
    , "echo \"conversation=$AGENT_CONVERSATION_ID\""
    , "echo \"turn=$AGENT_TURN_ID\""
    , "echo \"json=${AGENT_SESSION_JSON-unset}\""
    ]

-- | A script that answers @describe@ and runs these lines on @run@.
withScript :: String -> [String] -> (Bash.ScriptDescription -> IO a) -> IO a
withScript describe body k =
    withSystemTempDirectory "script-arguments" $ \dir -> do
        let path = dir <> "/t"
        writeFile path $
            unlines $
                [ "#!/usr/bin/env bash"
                , "if [[ \"$1\" == \"describe\" ]]; then"
                , "  echo '" <> describe <> "'"
                , "  exit 0"
                , "fi"
                , "shift"
                ]
                    <> body
        perms <- getPermissions path
        setPermissions path (setOwnerExecutable True perms)
        r <- Bash.loadScript nullTracer path
        either (assertFailure . ("failed to load fixture: " <>) . show) k r

runSkillScript :: Bash.ScriptDescription -> Aeson.Value -> IO Text
runSkillScript script args = case makeScriptTool skill script of
    ToolRegistration{innerTool = tool} -> do
        r <- toolRun tool nullTracer context args
        case r of
            BlobToolSuccess _ bytes _ -> pure (Text.decodeUtf8 bytes)
            _ -> assertFailure "expected the script's output"
  where
    skill =
        Skill
            { skillMetadata = SkillMetadata (SkillName "s") "d" Nothing Nothing Map.empty
            , skillInstructions = ""
            , skillPath = ""
            , skillScripts = [script]
            , skillReferences = []
            }

context :: ToolExecutionContext
context = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) (\_ _ -> pure (ToolResult Aeson.Null 0 ""))

nullTracer :: Tracer IO a
nullTracer = Tracer (\_ -> pure ())
