{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The "Tool not found" message names the closest registered tool, or how to
use the Lua module that was called as if it were a tool.
-}
module ToolNotFoundTests (toolNotFoundTestSuite) where

import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Prod.Tracer (silent)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), FileSandboxConfig (..), FileSandboxSpec (..), LuaHttpMode (..), LuaToolboxDescription (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import System.Agents.Session.Base (LlmToolCall (..), UserToolResponse (..))
import qualified System.Agents.Session.Compat as SessionCompat
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerIOScriptInLLM, registerLuaTool)
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.Base (CallResult (..), Tool (..), closestToolName, editDistance, toolNotFoundMessage)
import System.Agents.Tools.Bindings (applyBindings)
import System.Agents.Tools.Bindings.Types (Binding (..), BindingValue (..), WhenUnbound (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.ExecuteToolCall (executeLlmToolCall)
import qualified System.Agents.Tools.IO as IOTools
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import System.Agents.Tools.LuaToolbox.Catalog (LuaFunction (..), LuaModule (..), enabledModules)

registered :: [Text]
registered = ["bash_ls", "developer_fs", "developer", "sqlite_query"]

toolNotFoundTestSuite :: TestTree
toolNotFoundTestSuite =
    testGroup
        "Tool not found"
        [ testCase "editDistance" $ do
            editDistance "kitten" "sitting" @?= 3
            editDistance "" "abc" @?= 3
            editDistance "same" "same" @?= 0
        , testCase "a typo names the closest tool" $
            closestToolName "sqlite_qeury" registered @?= Just "sqlite_query"
        , testCase "case is ignored" $
            closestToolName "Bash_LS" registered @?= Just "bash_ls"
        , testCase "an old developer_X_developer_tools name maps to developer_X" $
            closestToolName "developer_fs_developer_tools" registered @?= Just "developer_fs"
        , testCase "an old developer_developer_developer_tools name maps to developer" $
            closestToolName "developer_developer_developer_tools" registered @?= Just "developer"
        , testCase "nothing close gives no suggestion" $
            closestToolName "weather" registered @?= Nothing
        , testCase "message with a suggestion" $
            toolNotFoundMessage [] "bash_sl" registered
                @?= "Tool not found: bash_sl. Did you mean bash_ls?"
        , testCase "message lists the registered tools when nothing is close" $
            toolNotFoundMessage [] "weather" registered
                @?= "Tool not found: weather. Registered tools: bash_ls, developer_fs, developer, sqlite_query."
        , testCase "message with no registered tools" $
            toolNotFoundMessage [] "weather" [] @?= "Tool not found: weather. No tools are registered."
        , luaModuleTests
        ]

-- | An agent's answer to a call of a Lua module, with real registrations.
luaModuleTests :: TestTree
luaModuleTests =
    testGroup
        "a Lua module called as a tool"
        [ testGroup
            "every form"
            [ gives (lua full) "fs" "fs is a module of the Lua toolbox. Call lua_box_execute with a script: return fs.read('path')"
            , gives (lua full) "fs.read" "fs is a module of the Lua toolbox. Call lua_box_execute with a script: return fs.read('path')"
            , gives (lua full) "fs_write" "fs is a module of the Lua toolbox. Call lua_box_execute with a script: return fs.write('path', 'content')"
            , gives (lua full) "FS.Read" "fs is a module of the Lua toolbox. Call lua_box_execute with a script: return fs.read('path')"
            , gives (lua full) "http_get" "http is a module of the Lua toolbox. Call lua_box_execute with a script: return http.get('url')"
            , gives (lua full) "tools" "tools is a module of the Lua toolbox. Call lua_box_execute with a script: return tools.call('bash_ls', {--[[ the arguments of that tool ]]})"
            , gives (lua full) "json.decode" "json is a module of the Lua toolbox. Call lua_box_execute with a script: return json.decode('{\"a\": 1}')"
            , gives (lua full) "time.now" "time is a module of the Lua toolbox. Call lua_box_execute with a script: return time.now()"
            ]
        , gives
            (lua full)
            "fs_edit"
            "Registered tools: lua_box_execute. fs is a module of the Lua toolbox, its functions are: read, search, write, patch, list, exists, isdir, isfile, mkdir. Call lua_box_execute with a script, for example: return fs.read('path')"
        , testCase "a module wins over a close name, a close name over an unknown function" $ do
            regs <- (<> [io "x", (io "x"){declareTool = (io "x").declareTool{toolDescriptionName = ToolName "texts"}}]) <$> lua full
            text <- answer regs "text"
            assertBool (Text.unpack text) ("Tool not found: text. text is a module" `Text.isPrefixOf` text)
            close <- answer regs "text_s"
            close @?= "Tool not found: text_s. Did you mean texts?"
        , testGroup
            "a module that is not enabled is not suggested"
            [ gives (lua bare) called "Registered tools: lua_box_execute."
            | called <- ["fs", "fs.read", "fs_read", "http", "http_get", "tools", "tools.call"]
            ]
        , gives (lua bare{luaToolboxFileSandbox = sandbox AlwaysDeny}) "fs" "Registered tools: lua_box_execute."
        , gives (lua bare{luaToolboxHttpMode = Just LuaHttpDenylist}) "http" "http is a module of the Lua toolbox. Call lua_box_execute with a script: return http.get('url')"
        , gives (lua bare) "text" "text is a module of the Lua toolbox. Call lua_box_execute with a script: return text.split('a,b', ',')"
        , gives
            ((<>) <$> lua bare <*> lua full{luaToolboxName = "files"})
            "fs"
            "fs is a module of the Lua toolbox. Call lua_files_execute with a script: return fs.read('path')"
        , testGroup
            "without a Lua toolbox"
            [ gives (pure [io "x"]) called "Registered tools: io_x."
            | called <- ["fs", "fs.read", "fs_read"]
            ]
        , gives (pure []) "fs" "No tools are registered."
        , gives (map (applyBindings [Binding Nothing "script" (Literal "return 1") Fail]) <$> lua full) "fs" "Registered tools: lua_box_execute."
        , gives (lua full) "fsread" "Registered tools: lua_box_execute."
        , testCase "the catalog has the functions of the real modules" $
            forM_ (enabledModules full) $ \m -> do
                r <- runLua ("local names = {} for name in pairs(" <> m.moduleName <> ") do names[#names + 1] = name end table.sort(names) return names")
                r @?= Right (Aeson.toJSON [sort (map functionName m.moduleFunctions)])
        , testCase "every example runs" $
            forM_ [(m, f) | m <- enabledModules full, m.moduleName `notElem` ["fs", "http"], f <- m.moduleFunctions] $ \(_, f) -> do
                r <- runLua f.functionExample
                case r of
                    Right (Aeson.Array vals) | v : _ <- foldr (:) [] vals, v /= Aeson.Null -> pure ()
                    other -> assertFailure (Text.unpack f.functionExample <> " gives " <> show other)
        , testCase "the fs and http examples are Lua" $
            forM_ [f | m <- enabledModules full, m.moduleName `elem` ["fs", "http"], f <- m.moduleFunctions] $ \f -> do
                -- not called: 'if false' only compiles it
                r <- runLua ("if false then " <> f.functionExample <> " end return 1")
                r @?= Right (Aeson.toJSON [1 :: Int])
        ]
  where
    gives mkRegs called expected = testCase (Text.unpack (called <> ": " <> Text.take 60 expected)) $ do
        regs <- mkRegs
        answer regs called >>= (@?= "Tool not found: " <> called <> ". " <> expected)

    full = bare{luaToolboxAllowedTools = ["bash_ls"], luaToolboxAllowedHosts = ["example.com"], luaToolboxFileSandbox = sandbox AlwaysAllow}
    sandbox p = Just (InlineFileSandbox FileSandboxConfig{fsbPredicate = p, fsbMaxFileSize = Nothing, fsbName = Just "files"})
    bare =
        LuaToolboxDescription
            { luaToolboxName = "box"
            , luaToolboxDescription = "Lua"
            , luaToolboxMaxMemoryMB = 64
            , luaToolboxMaxExecutionTimeSeconds = 10
            , luaToolboxMaxClientWaitSeconds = Nothing
            , luaToolboxAllowedTools = []
            , luaToolboxAllowedHosts = []
            , luaToolboxHttpMode = Nothing
            , luaToolboxDeniedHosts = Nothing
            , luaToolboxActivation = Nothing
            , luaToolboxFileSandbox = Nothing
            }

    lua :: LuaToolboxDescription -> IO [ToolRegistration]
    lua desc = do
        box <- LuaToolbox.initializeToolbox silent desc >>= either assertFailure pure
        pure <$> either assertFailure pure (registerLuaTool box)

    io :: Text -> ToolRegistration
    io name = registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription name "a tool") (\_ (_ :: Aeson.Value) -> pure "ran")) []

    -- what the model gets for a call
    answer :: [ToolRegistration] -> Text -> IO Text
    answer regs called = do
        r <-
            executeLlmToolCall silent (pure regs) (SessionCompat.parseToolCallFromLlmToolCall, SessionCompat.callResultToUserToolResponse) context $
                LlmToolCall $
                    Aeson.object
                        [ "id" Aeson..= ("c1" :: Text)
                        , "type" Aeson..= ("function" :: Text)
                        , "function" Aeson..= Aeson.object ["name" Aeson..= called, "arguments" Aeson..= ("{}" :: Text)]
                        ]
        case r of
            JsonResponse (Aeson.Object o) | [("error", Aeson.String t)] <- KeyMap.toList o -> pure t
            other -> assertFailure (show other)

    runLua :: Text -> IO (Either Text Aeson.Value)
    runLua script = do
        regs <- lua full
        case regs of
            [reg] ->
                reg.innerTool.toolRun silent context (Aeson.object ["script" Aeson..= script]) >>= \r -> case r of
                    LuaToolResult _ v -> pure (Right v)
                    LuaToolError _ msg -> pure (Left msg)
                    other -> assertFailure (show other)
            _ -> assertFailure "one Lua tool"

    context :: ToolExecutionContext
    context =
        mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) $ \_ _ ->
            pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"}
