{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Wrong arguments to a built-in tool are answered with a sentence that names
the argument, for the model and for a script ('System.Agents.Tools.Arguments').

The tools are the ones of a real agent file that has every built-in toolbox, so
that a tool added later is covered by the sweep.
-}
module BuiltinToolArgumentTests (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (SomeException, displayException, throwIO, try)
import Control.Monad (forM, forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.List (find, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.UUID (nil)
import Prod.Tracer (Tracer (..), silent)
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentFactory (defaultAgentDeps)
import System.Agents.AgentTree (LoadAgentResult (..), LoadedApiKeys (..), OSAgentNode (..), OSAgentTree (..), Props (..), withAgentTree)
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (ConversationId (..))
import System.Agents.FileLoader (standardLibraries)
import System.Agents.Session.Base (LlmToolCall (..), UserToolResponse (..))
import System.Agents.Session.Compat (callResultToUserToolResponse, parseToolCallFromLlmToolCall)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.SessionStore (SessionCatalog (..))
import System.Agents.ToolPortal (makeToolPortal)
import System.Agents.ToolRegistration (ToolRegistration (..), registerProcessesTool)
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..), ToolName (..))
import System.Agents.Tools.Activation.Session (makeActivateTool, makeDeactivateTool, makeDiscoverTools)
import System.Agents.Tools.Arguments
import System.Agents.Tools.Bindings.Types (BindingValue)
import System.Agents.Tools.Context (ToolCall (..), ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.ExecuteToolCall (executeLlmToolCall)
import System.Agents.Tools.Helpers (helpersTool, messageParentTool)

tests :: TestTree
tests =
    testGroup
        "Wrong arguments to built-in tools"
        [ sentenceTests
        , answerTests
        , sweepTests
        ]

-------------------------------------------------------------------------------
-- The sentences
-------------------------------------------------------------------------------

sentenceTests :: TestTree
sentenceTests =
    testGroup
        "sentences"
        [ testGroup
            "checkArguments"
            [ testCase (Text.unpack expected) $ fmap Aeson.Object (checkArguments spec v) @?= Left expected
            | (v, expected) <-
                [ (obj [], "missing argument 'path' (a string that is not empty)")
                , (obj ["Path" .= str "x"], "missing argument 'path' (a string that is not empty); there is no argument 'Path', did you mean 'path'?")
                , (obj ["path" .= Aeson.Null], "argument 'path': expected a string that is not empty, but got null")
                , (obj ["path" .= str " "], "argument 'path': expected a string that is not empty, but got an empty string")
                , (obj ["path" .= int 3], "argument 'path': expected a string that is not empty, but got a number: put it in quotes")
                , (ok ["limit" .= str "5"], "argument 'limit': expected a whole number from 0, but got a string: send the number without quotes")
                , (ok ["limit" .= int (-1)], "argument 'limit': expected a whole number from 0, but got a number below 0")
                , (ok ["limit" .= Aeson.Number 1.5], "argument 'limit': expected a whole number from 0, but got a number with a fraction")
                , (ok ["limit" .= (Aeson.decode "1e1000000000" :: Maybe Aeson.Value)], "argument 'limit': expected a whole number from 0, but got a number that is too large")
                , (ok ["deep" .= str "true"], "argument 'deep': expected true or false, but got a string: send true or false without quotes")
                , (ok ["names" .= str "a"], "argument 'names': expected an array of strings, but got a string: send [\"...\"], an array with the string in it")
                , (ok ["names" .= str "[\"a\"]"], "argument 'names': expected an array of strings, but got a string: send the array itself, not a string that holds it")
                , (ok ["names" .= [str "a", int 1]], "argument 'names[1]': expected a string, but got a number: put it in quotes")
                , (ok ["kind" .= str "smal"], "argument 'kind': expected one of 'small', 'large', but got another string: did you mean 'small'?")
                , (ok ["with" .= str "{\"what\": \"x\"}"], "argument 'with': expected an object, but got a string: send the object itself, not a string that holds it")
                , (ok ["with" .= obj []], "missing argument 'with.what' (a string)")
                , (ok ["with" .= obj ["what" .= [int 1]]], "argument 'with.what': expected a string, but got an array")
                , (ok ["limt" .= int 5], "there is no argument 'limt', did you mean 'limit'?")
                , (Aeson.toJSON [int 1], "the arguments must be a JSON object like {\"path\": ...}, but got an array")
                , (str "{\"path\": \"x\"}", "the arguments must be a JSON object like {\"path\": ...}, but got a string: send the object itself, not a string that holds it")
                ]
            ]
        , testCase "what a call leaves out: null, and an empty string where no string belongs" $
            checkArguments spec (ok ["limit" .= Aeson.Null, "deep" .= str "", "names" .= Aeson.Null])
                @?= Right (KeyMap.fromList ["path" .= str "x"])
        , testCase "an argument that resembles none passes" $
            checkArguments spec (ok ["comment" .= str "why"]) @?= Right (KeyMap.fromList ["path" .= str "x", "comment" .= str "why"])
        , testCase "an argument of another capability is neither used nor refused" $
            either Text.unpack (const "passes") (checkArgumentsAmong ["limits"] spec (ok ["limits" .= int 1])) @?= "passes"
        , testCase "no value of the call is in a sentence, and a long name is cut" $ do
            let secret = "s3cr3t-" <> Text.replicate 500 "x"
                calls =
                    [ob [k .= v] | k <- ["path", "limit", "deep", "names", "kind", "with"], v <- [str secret, Aeson.toJSON [[secret]], obj ["what" .= [secret]], obj ["what" .= int 1, "k" .= secret]], let ob = ok]
            forM_ calls $ \c -> either (assertNot "s3cr3t") (const (pure ())) (checkArguments spec c)
            quoted (Text.replicate 500 "k\n") @?= "'" <> Text.replicate 30 "k " <> "...'"
        , testGroup
            "decodeArguments"
            [ testCase (show (Aeson.encode v)) $ either id (const "") (decodeArguments v :: Either Text (Map.Map Text BindingValue)) @?= expected
            | (v, expected) <-
                [ (obj ["a" .= obj ["tag" .= str "Param"]], "missing argument 'a.contents'")
                , (obj ["a" .= obj ["tag" .= int 1, "contents" .= int 1]], "argument 'a.tag': expected a string, but got a number: put it in quotes")
                , (obj ["a" .= obj ["tag" .= str "Value", "contents" .= int 1]], "argument 'a': 'tag' must be 'Literal' or 'Param'")
                , (str "x", "the arguments must be a JSON object, but got a string")
                ]
            ]
        , testGroup
            "unreadableArguments"
            [ testCase (show raw) $ maybe "" (Text.take (Text.length start)) (unreadableArguments raw) @?= start
            | (raw, start) <-
                [ ("{}", "")
                , ("", "the arguments are empty")
                , ("{\"path\": \"x", "the arguments are not valid JSON: they stop before the end, after 11 characters")
                , ("{'path': 'x'}", "the arguments are not valid JSON: send one JSON object")
                , ("path=x", "the arguments are not valid JSON: send one JSON object")
                ]
            ]
        ]
  where
    ok more = obj ("path" .= str "x" : more)
    spec =
        [ required "path" FilledText
        , optional "limit" (wholeFrom 0)
        , optional "deep" BoolArg
        , optional "names" (ListOf TextArg)
        , optional "kind" (OneOf ["small", "large"])
        , optional "with" (ObjectWith [required "what" TextArg])
        ]

-------------------------------------------------------------------------------
-- The answers of the tools
-------------------------------------------------------------------------------

-- | A call and the start of its answer, without the name of the kind of tool.
answerTests :: TestTree
answerTests =
    testCase "each tool names the argument, to the model and to a script" $
        withEveryTool $ \regs -> do
            wrong <- forM calls $ \(tool, args, expected) -> do
                reg <- maybe (assertFailure ("no tool " <> Text.unpack tool <> " among " <> show (map nameOf regs))) pure (find ((== tool) . nameOf) regs)
                (model, script) <- answers reg args
                pure
                    [ tool <> " " <> jsonText args <> " gives " <> t <> "\n  not " <> expected
                    | t <- [model, script]
                    , not (("invalid arguments: " <> expected) `Text.isInfixOf` t)
                    ]
            noneOf (concat wrong)
  where
    calls =
        [ ("io_prompt_agent_helper", obj [], "missing argument 'what' (a string)")
        , ("io_prompt_agent_helper", obj ["prompt" .= str "do it"], "missing argument 'what' (a string); there is no argument 'prompt'")
        , ("io_prompt_agent_helper", obj ["what" .= obj ["text" .= str "x"]], "argument 'what': expected a string, but got an object")
        , ("io_prompt_agent_helper", obj ["what" .= str "x", "with" .= str "topic"], "argument 'with': expected an object, but got a string")
        , ("io_prompt_agent_helper", obj ["what" .= str "x", "with" .= obj ["topic" .= str "x"]], "argument 'with.topic': expected an object")
        , ("io_describe_agent", obj [], "missing argument 'slug' (a string)")
        , ("io_derive_agent", obj ["from" .= str "helper"], "missing argument 'slug' (a string)")
        , ("io_helpers", obj [], "missing argument 'op'")
        , ("io_helpers", obj ["op" .= str "lst"], "argument 'op': expected one of 'list'")
        , ("io_message_parent", obj ["text" .= int 1], "argument 'text': expected a string, but got a number: put it in quotes")
        , ("sqlite_db_query", obj ["query" .= str "SELECT 1"], "missing argument 'sql' (a string); there is no argument 'query'")
        , ("sqlite_db_query", obj ["sql" .= str "SELECT 1", "restore_from" .= str "x"], "argument 'restore_from': expected an object, but got a string")
        , ("sqlite_db_query", obj ["sql" .= str "SELECT 1", "restore_from" .= obj ["session_id" .= nil]], "missing argument 'restore_from.turn_id'")
        , ("sqlite_db_query", obj ["sql" .= str "SELECT 1", "restore_from" .= obj ["original" .= False]], "argument 'restore_from': expected {\"original\": true} alone, or the versionHandle of a write")
        , ("sqlite_db_promote", obj ["restore_from" .= int 1], "argument 'restore_from': expected an object, but got a number")
        , ("sqlite_db_versions", obj ["limit" .= str "3"], "argument 'limit': expected a whole number, but got a string: send the number without quotes")
        , ("lua_box_execute", obj ["code" .= str "return 1"], "missing argument 'script' (a string); there is no argument 'code'")
        , ("lua_box_execute", obj ["script" .= str "return 1", "timeout" .= int 0], "argument 'timeout': expected a number of seconds above 0, but got 0")
        , ("system_sys_show_file", obj [], "missing argument 'path' (a string that is not empty)")
        , ("processes", obj ["command" .= str "kill"], "argument 'command': expected one of 'list', 'status', 'tail', 'stop', but got another string")
        , ("processes", obj ["command" .= str "tail"], "missing argument 'process' (a string)")
        , ("processes", obj ["command" .= str "tail", "process" .= str "p", "n" .= str "3"], "argument 'n': expected a whole number, but got a string")
        , ("openapi_openapi_getPetById", obj [], "missing argument 'p_petId' (a string, a number or a boolean)")
        , ("openapi_openapi_getPetById", obj ["p_petId" .= [int 1]], "argument 'p_petId': expected a string, a number or a boolean, but got an array")
        , ("postgrest_postgrest_get_users", obj ["filters" .= str "id=eq.1"], "argument 'filters': expected an object, but got a string")
        , ("postgrest_postgrest_get_users", obj ["filters" .= obj ["id" .= Aeson.Null]], "argument 'filters.id': expected a string, a number or a boolean, but got null")
        , ("postgrest_postgrest_get_users", obj ["id" .= str "eq.1"], "there is no argument 'id', the arguments are 'filters'")
        ]
            <> [ (system, capability name args, expected)
               | (name, args, expected) <-
                    [ ("attach-file", [], "missing argument 'filepath'")
                    , ("read-session", [], "missing argument 'session_id'")
                    , ("read-session", ["session_id" .= nil, "limit" .= int (-1)], "argument 'limit': expected a whole number from 0, but got a number below 0")
                    , ("search-sessions", ["query" .= int 1], "argument 'query': expected a string")
                    , ("list-directory", ["max_entries" .= str "lots"], "argument 'max_entries': expected a whole number, but got a string")
                    , ("list-directory", ["recursive" .= str "yes"], "argument 'recursive': expected true or false, but got a string")
                    , ("execute-command", ["cmd" .= str "ls"], "missing argument 'command'")
                    , ("execute-command", ["command" .= str "true", "timeout_seconds" .= str "60"], "argument 'timeout_seconds': expected a whole number from 1, but got a string: send the number without quotes")
                    , ("execute-command", ["command" .= str "true", "timeout_seconds" .= int 0], "argument 'timeout_seconds': expected a whole number from 1, but got 0")
                    , ("execute-command", ["command" .= str "true", "timeout_seconds" .= int 301], "argument 'timeout_seconds': a command may run for at most 300 seconds here")
                    , ("get-tool-call-status", [], "missing argument 'tool_call_id'")
                    , ("cancel-tool-call", ["tool_call_id" .= int 1], "argument 'tool_call_id': expected a string")
                    , ("wait", ["for" .= str "any", "timeout_seconds" .= str "5"], "argument 'timeout_seconds': expected a whole number from 0")
                    , ("send-message", ["to" .= nil], "missing argument 'text' (a string)")
                    , ("send-message", [], "missing arguments 'to' (a string) and 'text' (a string)")
                    , ("send-to-tool-call", ["text" .= str "x"], "missing argument 'tool_call_id'")
                    , ("spawn-session", ["agent" .= str "helper"], "missing argument 'message'")
                    , ("watch-session", ["session" .= nil, "events" .= str "mail"], "argument 'events': expected an array of strings, but got a string")
                    , ("unwatch-session", [], "missing argument 'watch_id'")
                    , ("compact", ["summary" .= str " "], "argument 'summary': expected a string that is not empty")
                    , ("sandbox", ["sandbox_op" .= str "delete"], "argument 'sandbox_op': expected one of 'status', 'snapshot'")
                    , ("dat", [], "argument 'capability': expected one of")
                    ]
               ]
            <> [(system, obj [], "missing argument 'capability' (one of 'date'")]
            <> [ (developer, capability name args, expected)
               | (name, args, expected) <-
                    [ ("show-spec", [], "missing argument 'spec_name'")
                    , ("read-file-range", ["file" .= str "x"], "missing argument 'path' (a string that is not empty); there is no argument 'file'")
                    , ("read-file-range", ["path" .= str "x", "ranges" .= [int 1]], "argument 'ranges': expected a string, but got an array")
                    , ("read-file-range", ["path" .= str "x", "range" .= str "1-2"], "there is no argument 'range', did you mean 'ranges'?")
                    , ("write-file-range", ["path" .= str "x", "ranges" .= str "1", "contentBlocks" .= str "x"], "argument 'contentBlocks': expected an array of strings, but got a string")
                    , ("write-file-range", ["path" .= str "x", "ranges" .= str "1", "contentBlocks" .= [int 1]], "argument 'contentBlocks[0]': expected a string")
                    , ("write-file-range", ["path" .= str "x", "ranges" .= str "1"], "missing argument 'contentBlocks'")
                    , ("patch-file", ["path" .= str "x"], "missing argument 'patch'")
                    , ("restore-file", ["path" .= str "x"], "missing argument 'snapshot_ref'")
                    , ("list-directory", ["name_patterns" .= [int 1]], "argument 'name_patterns[0]': expected a string")
                    , ("traverse-directory", [], "missing argument 'path'")
                    , ("search-files", ["query" .= str "x"], "missing argument 'pattern' (a string); there is no argument 'query'")
                    , ("search-files", ["pattern" .= str "x", "max_result" .= int 1], "there is no argument 'max_result', did you mean 'max_results'?")
                    , ("read-file", [], "argument 'capability': expected one of")
                    ]
               ]

    system = "system_sys_system_info"
    developer = "developer_dev"

capability :: Text -> [(Key.Key, Aeson.Value)] -> Aeson.Value
capability name args = obj ("capability" .= name : args)

-------------------------------------------------------------------------------
-- Every tool, every argument, every kind of wrong value
-------------------------------------------------------------------------------

sweepTests :: TestTree
sweepTests =
    testGroup
        "every tool"
        [ testCase "each tool of the built-in toolboxes is here" $
            withEveryTool $ \regs -> do
                let names = map nameOf regs
                forM_ ["io_", "sqlite_", "lua_", "system_sys_show_file", "processes", "openapi_", "postgrest_", "system_", "developer_", "meta_"] $ \prefix ->
                    assertBool (Text.unpack prefix <> " in " <> show names) (any (prefix `Text.isPrefixOf`) names)
        , testCase "arguments that are not an object" $
            withEveryTool $ \regs -> forM_ [r | r <- regs, nameOf r /= "meta_discover_tools"] $ \reg ->
                forM_ [Aeson.toJSON [int 1], int 1, Aeson.Null, Aeson.Bool True] $ \v -> do
                    (model, script) <- answers reg v
                    forM_ [model, script] $ \t ->
                        assertBool (Text.unpack (nameOf reg <> ": " <> t)) ("the arguments must be a JSON object" `Text.isInfixOf` t)
        , testCase "arguments that are not JSON" $
            withEveryTool $ \regs -> forM_ regs $ \reg -> do
                t <- rendered <$> asModel regs (nameOf reg) "{\"path\": \"x"
                assertBool (Text.unpack t) ("invalid arguments: the arguments are not valid JSON: they stop before the end" `Text.isInfixOf` t)
        , testCase "a missing argument is named" $
            withEveryTool $ \regs -> do
                wrong <- forM [(reg, needed) | reg <- regs, needed <- [[p.propertyKey | p <- props reg, p.propertyRequired]], not (null needed)] $ \(reg, needed) -> do
                    (model, _) <- answers reg (obj [])
                    pure [nameOf reg <> " gives " <> model | not (all (\k -> ("'" <> k <> "'") `Text.isInfixOf` model) needed)]
                noneOf (concat wrong)
        , testCase "a wrong value for each declared argument is answered in plain words" $
            withEveryTool $ \regs -> do
                wrong <-
                    sequence
                        [ unreadable reg (Aeson.Object (KeyMap.insert (Key.fromText p.propertyKey) v base))
                        | reg <- regs
                        , base <- basesOf reg
                        , p <- props reg
                        , p.propertyKey /= "capability"
                        , v <- wrongValues
                        ]
                noneOf (concat wrong)
        ]
  where
    props :: ToolRegistration -> [ParamProperty]
    props reg = reg.declareTool.toolDescriptionParamProperties

    -- A call per capability for the tools that have some.
    basesOf :: ToolRegistration -> [Aeson.Object]
    basesOf reg = case [names | p <- props reg, p.propertyKey == "capability", EnumParamType names <- [p.propertyType]] of
        (names : _) -> [KeyMap.fromList ["capability" .= n] | n <- names]
        [] -> [KeyMap.empty]

    wrongValues = [Aeson.toJSON [[int 1]], obj ["zz" .= obj []], int (-1), Aeson.Number 1.5, str "", str "zz", Aeson.Bool True, Aeson.Null]

noneOf :: [Text] -> Assertion
noneOf wrong = assertBool (Text.unpack (Text.intercalate "\n" (Text.pack (show (length wrong)) : map (Text.take 700) wrong))) (null wrong)

{- | The answers to a wrong call that have a word of the program in them. A call
that was right after all is of no interest, nor is one that went out: the
APIs of the HTTP tools are not there.
-}
unreadable :: ToolRegistration -> Aeson.Value -> IO [Text]
unreadable reg args =
    try (answers reg args) >>= \case
        Left e
            | "could not reach 127.0.0.1:9" `Text.isInfixOf` Text.pack (displayException e) -> pure []
            | otherwise -> throwIO (e :: SomeException)
        Right (model, script) ->
            pure [nameOf reg <> " " <> jsonText args <> " gives " <> t <> "\n  with " <> w | t <- [model, script], w <- internalWords, w `Text.isInfixOf` t]

{- | Words of the program: constructor names, the types of its decoders, aeson's
messages and paths.
-}
internalWords :: [Text]
internalWords =
    [ "SerializeArgumentErrors"
    , "InvalidArguments"
    , "Error in $"
    , "key \\\""
    , "parsing "
    , "but encountered"
    , "constructor"
    , "fromList"
    , "Just "
    , "Nothing"
    , "Left "
    , "Aeson"
    , "ParameterError"
    , "SystemInfoError"
    , "ValidationError"
    , "NotEnabledError"
    , "NotConfiguredError"
    , "SqlError"
    , "NotFoundError"
    , "DeniedError"
    , "ScopeError"
    , "PathNotAllowed"
    , "PathOutside"
    , "PathDoesNotExist"
    , "RangeError"
    , "BoundsError"
    ]

-------------------------------------------------------------------------------
-- Calling
-------------------------------------------------------------------------------

nameOf :: ToolRegistration -> Text
nameOf reg = reg.declareTool.toolDescriptionName.getToolName

-- | What a call answers to the model, and to a script ('tools.call').
answers :: ToolRegistration -> Aeson.Value -> IO (Text, Text)
answers reg args = do
    model <- asModel [reg] (nameOf reg) (jsonText args)
    script <- makeToolPortal silent (pure [reg]) (Just context) (ToolCall (nameOf reg) args)
    pure (rendered model, plain script.resultData)

asModel :: [ToolRegistration] -> Text -> Text -> IO UserToolResponse
asModel regs name raw =
    executeLlmToolCall silent (pure regs) (parseToolCallFromLlmToolCall, callResultToUserToolResponse) context $
        LlmToolCall (obj ["id" .= str "c1", "type" .= str "function", "function" .= obj ["name" .= name, "arguments" .= raw]])

rendered :: UserToolResponse -> Text
rendered = \case
    TextResponse t -> t
    JsonResponse v -> plain v
    other -> Text.pack (show other)

-- | The strings of a JSON value, as whoever reads it gets them.
plain :: Aeson.Value -> Text
plain = \case
    Aeson.String t -> t
    Aeson.Object o -> Text.intercalate "\n" (map plain (KeyMap.elems o))
    Aeson.Array xs -> Text.intercalate "\n" (map plain (foldr (:) [] xs))
    v -> jsonText v

context :: ToolExecutionContext
context =
    mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) $ \_ _ ->
        pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"}

{- | The tools of an agent with every built-in toolbox and every capability, and
those a front-end or a session adds.
-}
withEveryTool :: ([ToolRegistration] -> IO a) -> IO a
withEveryTool action =
    withSystemTempDirectory "builtin-arguments" $ \dir -> do
        petstore <- makeAbsolute "test/data/petstore-v2.json"
        tables <- makeAbsolute "test/data/toy-postgrest-body.json"
        let write name v = LByteString.writeFile (dir </> name) (Aeson.encode v)
            agent slug more =
                obj
                    [ "tag" .= str "OpenAIAgentDescription"
                    , "contents"
                        .= obj
                            ( [ "slug" .= str slug
                              , "apiKeyId" .= str "none"
                              , "flavor" .= str "openai"
                              , "modelUrl" .= str "http://127.0.0.1:9"
                              , "modelName" .= str "m"
                              , "announce" .= str slug
                              , "systemPrompt" .= [slug]
                              ]
                                <> more
                            )
                    ]
            box tag contents = obj ["tag" .= str tag, "contents" .= obj contents]
            sandbox = obj ["fsbPredicate" .= obj ["tag" .= str "DirectoryRecursive", "contents" .= dir]]
            named n = ["Name" .= str n, "Description" .= str n]
        write "helper.json" (agent "helper" ["parameters" .= [obj ["name" .= str "topic", "scope" .= str "session", "required" .= False]]])
        write "root.json" $
            agent
                "root"
                [ "narrowableHelpers" .= True
                , "extraAgents" .= [obj ["slug" .= str "helper", "path" .= str "./helper.json"]]
                , "openApiToolboxes" .= [box "OpenAPIServer" ["SpecUrl" .= ("file://" <> petstore), "BaseUrl" .= str "http://127.0.0.1:9"]]
                , "postgrestToolboxes" .= [box "PostgRESTServer" ["SpecUrl" .= ("file://" <> tables), "BaseUrl" .= str "http://127.0.0.1:9"]]
                , "builtinToolboxes"
                    .= [ box "SqliteToolbox" (named "db" <> ["Versioning" .= obj ["tag" .= str "SqliteVersioned", "shared" .= str "conversation", "storageRoot" .= (dir </> "versions"), "basePath" .= (dir </> "base.sqlite")]])
                       , box "LuaToolbox" (named "box" <> ["MaxMemoryMB" .= int 64, "MaxExecutionTimeSeconds" .= int 5, "AllowedTools" .= ([] :: [Text]), "AllowedHosts" .= ([] :: [Text])])
                       , box "SystemToolbox" (named "sys" <> ["Capabilities" .= systemCapabilities, "FileSandbox" .= sandbox])
                       , box "DeveloperToolbox" (named "dev" <> ["BuildCommand" .= [str "true"], "Capabilities" .= developerCapabilities, "FileSandbox" .= sandbox])
                       ]
                ]
        let deps = defaultAgentDeps NoApiKeysFile
            props =
                Props
                    { apiKeys = NoApiKeysFile
                    , apiKeysFile = "/nonexistent-api-keys-file.json"
                    , rootAgentFile = dir </> "root.json"
                    , interactiveTracer = quiet
                    , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool quiet deps
                    , sessionCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}
                    , processParams = Map.empty
                    , templateLibraries = standardLibraries
                    }
            groups = Set.fromList ["a", "b"]
        withAgentTree props $ \case
            Errors errs -> assertFailure ("expected the tree to load, got: " <> show errs)
            Initialized tree -> do
                own <- readTVarIO tree.osTreeRoot.osNodeTools
                let session = [helpersTool, messageParentTool, registerProcessesTool, makeActivateTool groups, makeDeactivateTool groups, makeDiscoverTools groups]
                    new = [r | r <- session, nameOf r `notElem` map nameOf own]
                    names = map nameOf (own <> new)
                sort names @?= nub (sort names)
                action (own <> new)
  where
    quiet :: Tracer IO a
    quiet = Tracer (const (pure ()))

    systemCapabilities, developerCapabilities :: [Text]
    systemCapabilities =
        ["date", "attach-file", "list-sessions", "search-sessions", "read-session", "get-session-stats", "list-directory", "execute-command"]
            <> ["get-tool-call-status", "list-running-tool-calls", "cancel-tool-call", "wait", "send-message", "send-to-tool-call", "spawn-session"]
            <> ["watch-session", "unwatch-session", "compact", "sandbox", "budget", "show-file"]
    developerCapabilities =
        ["show-spec", "validate-agent", "create-agent", "create-tool", "read-file-range", "write-file-range", "patch-file", "help", "snapshot"]
            <> ["restore-file", "list-directory", "traverse-directory", "build-command", "search-files"]

-------------------------------------------------------------------------------
-- JSON
-------------------------------------------------------------------------------

(.=) :: (Aeson.ToJSON v) => Key.Key -> v -> (Key.Key, Aeson.Value)
k .= v = (k, Aeson.toJSON v)

obj :: [(Key.Key, Aeson.Value)] -> Aeson.Value
obj = Aeson.object

str :: Text -> Aeson.Value
str = Aeson.String

int :: Int -> Aeson.Value
int = Aeson.toJSON

jsonText :: Aeson.Value -> Text
jsonText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

assertNot :: Text -> Text -> Assertion
assertNot w t = assertBool (Text.unpack (Text.take 300 t)) (not (w `Text.isInfixOf` t))
