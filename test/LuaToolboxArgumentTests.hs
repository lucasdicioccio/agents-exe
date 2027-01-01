{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- | What the Lua module functions do with their arguments, checked on their
effects (the file written, the request received), and what the tool
description tells the model about them.
-}
module LuaToolboxArgumentTests (luaToolboxArgumentTests) where

import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (newMVar)
import Control.Concurrent.STM (newTVarIO)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import Network.HTTP.Types (status200)
import qualified Network.JSONRPC as Rpc
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Prod.Tracer (silent)
import System.Directory (getPermissions, listDirectory, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), FileSandboxConfig (..), FileSandboxSpec (..), LuaToolboxDescription (..), SqliteToolboxDescription (..), SqliteVersioningConfig (..))
import System.Agents.FileSandbox.Predicate (fromPathList)
import System.Agents.Session.Types (SessionId (..), TurnId (..), UserToolResponse (..))
import System.Agents.ToolPortal (makeToolPortal)
import System.Agents.ToolRegistration (ToolRegistration (..), registerBashToolInLLM, registerLuaTool, registerMcpToolInLLM, registerSqliteTool)
import System.Agents.ToolSchema (ToolDescription (..))
import System.Agents.Tools.Context (ToolCall (..), ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.MCP.Base as Mcp
import qualified System.Agents.MCP.Client as McpClient
import System.Agents.Session.Compat (callResultToUserToolResponse)
import qualified System.Agents.Tools.Base as ToolBase
import qualified System.Agents.Tools.Bash as Bash
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import qualified System.Agents.Tools.SqliteToolbox as SqliteToolbox

luaToolboxArgumentTests :: TestTree
luaToolboxArgumentTests =
    testGroup
        "LuaToolbox module arguments"
        [ fsTests
        , textTests
        , httpTests
        , toolsTests
        , outputTests
        , mcpOutputTests
        , valueTests
        , descriptionTests
        ]

mkDesc :: [FilePath] -> [Text] -> LuaToolboxDescription
mkDesc dirs tools =
    LuaToolboxDescription
        { luaToolboxName = "test"
        , luaToolboxDescription = "Test toolbox"
        , luaToolboxMaxMemoryMB = 64
        , luaToolboxMaxExecutionTimeSeconds = 10
        , luaToolboxMaxClientWaitSeconds = Nothing
        , luaToolboxAllowedTools = tools
        , luaToolboxAllowedHosts = ["127.0.0.1"]
        , luaToolboxHttpMode = Nothing
        , luaToolboxDeniedHosts = Nothing
        , luaToolboxActivation = Nothing
        , luaToolboxFileSandbox =
            if null dirs
                then Nothing
                else Just (InlineFileSandbox FileSandboxConfig{fsbPredicate = fromPathList dirs, fsbMaxFileSize = Nothing, fsbName = Nothing})
        }

mkBox :: LuaToolboxDescription -> IO LuaToolbox.Toolbox
mkBox desc = LuaToolbox.initializeToolbox silent desc >>= either (assertFailure . ("init: " <>)) pure

runScript :: LuaToolboxDescription -> ToolPortal -> Text -> IO [Aeson.Value]
runScript desc portal script = do
    box <- mkBox desc
    let ctx = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) portal
    LuaToolbox.executeScriptWithPortal silent box script ctx portal
        >>= either (assertFailure . ("script: " <>) . show) (pure . (.resultValues))

-- | Echoes the call it gets.
echoPortal :: ToolPortal
echoPortal _ call =
    pure ToolResult{resultData = Aeson.object ["data" Aeson..= [Aeson.String call.callToolName, call.callArgs]], resultDuration = 0.1, resultTraceId = "t"}

-- | The JSON value a script returns.
returns :: Text -> Aeson.Value -> TestTree
returns script expected =
    testCase (Text.unpack script) $ runScript (mkDesc [] ["echo"]) echoPortal ("return " <> script) >>= (@?= [expected])

json :: LBS.ByteString -> Aeson.Value
json = maybe (error "test JSON") id . Aeson.decode

fsTests :: TestTree
fsTests =
    testGroup
        "fs"
        [ testCase "write puts the content in the file of that path" $ inDir $ \dir run -> do
            run ("return fs.write(" <> path dir "a.txt" <> ", 'hello')") >>= (@?= [Aeson.Bool True])
            listDirectory dir >>= (@?= ["a.txt"])
            BS.readFile (dir </> "a.txt") >>= (@?= "hello")
            run ("return fs.read(" <> path dir "a.txt" <> ")") >>= (@?= [Aeson.String "hello"])
        , testCase "write ignores extra arguments and keeps bytes that are not UTF-8" $ inDir $ \dir run -> do
            run ("return fs.write(" <> path dir "a.bin" <> ", string.char(255, 0, 65), 'w')") >>= (@?= [Aeson.Bool True])
            BS.readFile (dir </> "a.bin") >>= (@?= BS.pack [255, 0, 65])
        , testCase "patch replaces the searched text" $ inDir $ \dir run -> do
            BS.writeFile (dir </> "a.txt") "ttl = 300\nmax = 5\n"
            vals <- run ("local ok, err = fs.patch(" <> path dir "a.txt" <> ", 'ttl = 300', 'ttl = 900') return {ok, err}")
            vals @?= [json "[true, \"\"]"]
            BS.readFile (dir </> "a.txt") >>= (@?= "ttl = 900\nmax = 5\n")
        , testCase "read, list and the checks ignore extra arguments" $ inDir $ \dir run -> do
            BS.writeFile (dir </> "a.txt") "abc"
            run ("return {fs.read(" <> path dir "a.txt" <> ", nil, nil, 'r'), fs.isfile(" <> path dir "a.txt" <> ", 1), fs.exists(" <> path dir "a.txt" <> ", 1), fs.isdir(" <> path dir "" <> ", 1), fs.list(" <> path dir "" <> ", '*')}")
                >>= (@?= [json "[\"abc\",true,true,true,[\"a.txt\"]]"])
        , testCase "patch refuses an empty search text and a file that is not UTF-8" $ inDir $ \dir run -> do
            BS.writeFile (dir </> "a.txt") "abc"
            BS.writeFile (dir </> "a.bin") (BS.pack [255, 97])
            run ("return (fs.patch(" <> path dir "a.txt" <> ", '', 'x'))") >>= (@?= [Aeson.Bool False])
            run ("return (fs.patch(" <> path dir "a.bin" <> ", 'a', 'x'))") >>= (@?= [Aeson.Bool False])
            BS.readFile (dir </> "a.bin") >>= (@?= BS.pack [255, 97])
        ]
  where
    inDir act = withSystemTempDirectory "lua-args" $ \dir -> act dir (runScript (mkDesc [dir] []) echoPortal)
    path dir name = "'" <> Text.pack (dir </> name) <> "'"

textTests :: TestTree
textTests =
    testGroup
        "text"
        [ returns "text.split('a,b,c', ',')" (json "[\"a\",\"b\",\"c\"]")
        , returns "{text.find('a.b', '.', 1, true)}" (json "[2,2]")
        , returns "{text.gsub('a-b-c', '-', '+')}" (json "[\"a+b+c\",2]")
        , testGroup
            "exact text and pattern give the same"
            [ returns "{text.gsub('search-1.log', '.log', '')}" (json "[\"search-1\",1]")
            , returns "{text.gsub('done', '%s+$', '')}" (json "[\"done\",0]")
            , returns "{text.gsub('f(x)', '(', '[')}" (json "[\"f[x)\",1]")
            , returns "{text.gsub('a b', ' ', '%20')}" (json "[\"a%20b\",1]")
            , returns "{text.gsub('50 pct', ' pct', '%')}" (json "[\"50%\",1]")
            , returns "{text.gsub('a\\195\\169.b', '.b', '')}" (json "[\"a\\u00e9\",1]")
            , returns "{text.gsub(string.char(255) .. '.b', '.b', '')}" (json "[\"\\ufffd\",1]")
            , returns "{text.gsub(12, 1, true)}" (json "[\"true2\",1]")
            , returns "{text.find('\\195\\169\\195\\169 a.b', 'a.b')}" (json "[4,6]")
            , returns "{text.find('a[0]', '[')}" (json "[2,2]")
            , returns "text.find('abc', '%d') == nil" (Aeson.Bool True)
            ]
        , testGroup
            "exact text and pattern differ"
            [ refused "text.gsub('search-1.log', '-.*$', '')" ["'-.*$'", "string.gsub(s, '-.*$', '')", "text.gsub(s, '-.*$', '', nil, true)"]
            , refused "text.gsub('a.b', '.', ',')" ["string.gsub(s, '.', ',')"]
            , refused "text.gsub('axb a.b', 'a.b', '')" ["string.gsub"]
            , refused "text.gsub('a1', '%d', '100%')" ["string.gsub"]
            , refused "text.gsub('a1', '(%d)', '%2')" ["string.gsub"]
            , refused "text.gsub('100', '00', '%%')" ["text.gsub(s, '00', '%%', nil, true)"]
            , refused "text.gsub('a', 'a', '<%0>')" ["string.gsub"]
            , refused "text.gsub('a\\nb', '%s', \"'\")" ["string.gsub(s, '%s', '\\'')"]
            , refused "text.find('a.b', '.')" ["string.find(s, '.')", "text.find(s, '.', 1, true)"]
            , refused "text.find('id: 42', '%d+')" ["string.find(s, '%d+')"]
            , refused "text.find('(.*)', '(.*)')" ["string.find"]
            , refused "text.find('\\195\\169 1', '%d')" ["string.find"]
            , refused "text.find('ab 1', '%d', -1)" ["string.find"]
            ]
        , testGroup
            "the other arguments of Lua's functions"
            [ returns "{text.gsub('a-a-a', 'a', 'b', 2)}" (json "[\"b-b-a\",2]")
            , returns "{text.gsub('aaa', 'a', 'b', 0)}" (json "[\"aaa\",0]")
            , returns "{text.gsub('a1b2', '%d', function(d) return d + 1 end)}" (json "[\"a2b3\",2]")
            , returns "{text.gsub('a1', '%w', {a = 'x'})}" (json "[\"x1\",2]")
            , returns "{text.find('\\195\\169a\\195\\169a', 'a', 3)}" (json "[4,4]")
            , returns "{text.find('abca', 'a', -2)}" (json "[4,4]")
            , returns "{text.find('abc', 'a', -9)}" (json "[1,1]")
            , returns "text.find('abc', 'c', 9) == nil" (Aeson.Bool True)
            , returns "text.find('abc', '.', 9) == nil" (Aeson.Bool True)
            , failing "text.gsub(nil, 'a', 'b')" ["text.gsub: argument 1 must be a string, not nil"]
            , failing "text.gsub('a', 'a')" ["text.gsub: argument 3 must be a string, not nil"]
            , failing "text.find('a', {})" ["text.find: argument 2 must be a string, not table"]
            , failing "text.find('a', 'a', 'x')" ["text.find: argument 3 must be a whole number"]
            ]
        , testGroup
            "plain"
            [ returns "{text.gsub('a.b.c', '.', '%0', nil, true)}" (json "[\"a%0b%0c\",2]")
            , returns "{text.gsub('a.b.c', '.', '', 1, true)}" (json "[\"ab.c\",1]")
            , returns "{text.gsub('\\195\\169+', '+', '\\195\\168', nil, true)}" (json "[\"\\u00e9\\u00e8\",1]")
            , returns "{text.gsub('a.b', 'a.b', '', nil, false)}" (json "[\"\",1]")
            , failing "text.gsub('a', 'a', {}, nil, true)" ["text.gsub: argument 3 must be a string, not table"]
            ]
        , testCase "the error has the line of the script" $
            runScript (mkDesc [] []) echoPortal "local ok, err = pcall(function()\n text.gsub('a.b', '.', '')\nend)\nreturn err" >>= \vals -> case vals of
                [Aeson.String msg] -> assertBool (Text.unpack msg) (":2: text.gsub takes exact text" `Text.isInfixOf` msg)
                _ -> assertFailure (show vals)
        , testCase "a script that replaces string.gsub does not change text.gsub" $
            runScript (mkDesc [] []) echoPortal "string.gsub = nil; string.find = nil; return (text.gsub('a.b', '.b', ''))" >>= (@?= [Aeson.String "a"])
        , testCase "a pattern that takes for ever is stopped at the time limit" $ do
            box <- mkBox (mkDesc [] []){luaToolboxMaxExecutionTimeSeconds = 1}
            let ctx = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) echoPortal
            res <- LuaToolbox.executeScriptWithPortal silent box "return text.find(string.rep('a', 100000), '.-.-.-.-x')" ctx echoPortal
            case res of
                Left err -> assertBool (show err) ("time limit" `Text.isInfixOf` LuaToolbox.scriptErrorMessage err)
                Right _ -> assertFailure "the script ended"
        , returns "{text.startswith('abc', 'ab'), text.startswith('abc', 'bc')}" (json "[true,false]")
        , returns "{text.endswith('abc', 'bc'), text.endswith('abc', 'ab')}" (json "[true,false]")
        , returns "{text.sub('abcdef', 2, 4), text.sub('abcdef', -2), text.sub('abcdef', 2, -2)}" (json "[\"bcd\",\"ef\",\"bcde\"]")
        , returns "(text.sub('abc'))" Aeson.Null
        , returns "{text.sub('abc', 0, 2), text.sub('abc', -9, 2), text.sub('abc', 4)}" (json "[\"ab\",\"ab\",\"\"]")
        , returns "select(2, text.split('abc', ''))" (Aeson.String "text.split: the separator must not be empty")
        , returns "select(2, text.find('abc', ''))" (Aeson.String "text.find: the text to find must not be empty")
        , returns "select(2, text.gsub('abc', '', 'x'))" (Aeson.String "text.gsub: the text to replace must not be empty")
        , returns "{text.trim(' a ', 'x'), text.upper('a', 'x'), text.lower('A', 'X'), text.len('abc', 'x')}" (json "[\"a\",\"A\",\"a\",3]")
        , returns "text.trim(' ' .. string.char(255) .. ' ')" (Aeson.String "\xFFFD")
        ]
  where
    refused call parts = failing call ("takes exact text" : parts)
    failing call parts = testCase (Text.unpack call <> " is an error") $
        runScript (mkDesc [] []) echoPortal ("local ok, err = pcall(function() return " <> call <> " end) return {ok, err}") >>= \vals -> case vals of
            [Aeson.Array (toList -> [Aeson.Bool False, Aeson.String msg])] ->
                forM_ parts $ \part -> assertBool (Text.unpack msg) (part `Text.isInfixOf` msg)
            _ -> assertFailure (show vals)

httpTests :: TestTree
httpTests =
    testGroup
        "http"
        [ request "get" "http.get(URL)" ("GET", Nothing, "")
        , request "get with headers" "http.get(URL, {headers = {['X-Key'] = 'k'}})" ("GET", Just "k", "")
        , request "get with a nil second argument" "http.get(URL, nil)" ("GET", Nothing, "")
        , request "post" "http.post(URL, 'the body')" ("POST", Nothing, "the body")
        , request "post with headers" "http.post(URL, 'the body', {headers = {['X-Key'] = 'k'}})" ("POST", Just "k", "the body")
        , request "request" "http.request({method = 'PUT', url = URL, body = 'the body', headers = {['X-Key'] = 'k'}})" ("PUT", Just "k", "the body")
        , request "request without a method is a GET" "http.request({url = URL})" ("GET", Nothing, "")
        , refused "headers next to the headers option" "http.post(URL, '{}', {['Content-Type'] = 'application/json'})" "unknown option 'Content-Type', the options are: headers."
        , refused "get with headers next to the headers option" "http.get(URL, {['X-Key'] = 'k'})" "unknown option 'X-Key', the options are: headers."
        , refused "request with an unknown option" "http.request({method = 'POST', url = URL, data = 'x'})" "unknown option 'data', the options are: method, url, body, headers."
        , refused "options that are not a table" "http.post(URL, '{}', 'Content-Type: application/json')" "the options must be a table"
        , refused "headers as a list" "http.post(URL, '{}', {headers = {'Content-Type: application/json'}})" "headers is a list"
        , refused "headers that are not a table" "http.get(URL, {headers = 'X-Key: k'})" "headers must be a table"
        , refused "post with a table as the body" "http.post(URL, {a = 1})" "use json.encode(body)"
        , refused "request with a table as the body" "http.request({method = 'POST', url = URL, body = {a = 1}})" "use json.encode(body)"
        , testCase "request without a table says how to call it" $
            runScript (mkDesc [] []) echoPortal "return (select(2, http.request('http://127.0.0.1/')))" >>= \vals -> case vals of
                [Aeson.String msg] -> assertBool (Text.unpack msg) ("Usage: http.request({" `Text.isPrefixOf` msg)
                _ -> assertFailure (show vals)
        ]
  where
    -- nothing reaches the server, and the message says why and how to call it
    refused name call reason = testCase name $ do
        seen <- newIORef (0 :: Int)
        let app _ respond = atomicModifyIORef' seen (\n -> (n + 1, ())) >> respond (Wai.responseLBS status200 [] "ok")
        Warp.testWithApplication (pure app) $ \port -> do
            let url = "'http://127.0.0.1:" <> Text.pack (show port) <> "/x'"
            runScript (mkDesc [] []) echoPortal ("local r, err = " <> Text.replace "URL" url call <> " return {r == nil, err}") >>= \case
                [Aeson.Array vals] | [Aeson.Bool True, Aeson.String msg] <- toList vals -> do
                    assertBool (Text.unpack msg) ("Nothing was sent: " `Text.isPrefixOf` msg)
                    assertBool (Text.unpack msg) (reason `Text.isInfixOf` msg)
                    assertBool (Text.unpack msg) ("Usage: http." `Text.isInfixOf` msg)
                vals -> assertFailure (show vals)
        readIORef seen >>= (@?= 0)
    -- the request the server gets, and the response the script gets
    request name call expected = testCase name $ do
        seen <- newIORef []
        let app req respond = do
                body <- Wai.strictRequestBody req
                atomicModifyIORef' seen (\l -> ((Wai.requestMethod req, lookup "X-Key" (Wai.requestHeaders req), body) : l, ()))
                respond (Wai.responseLBS status200 [("Content-Type", "text/x-test")] "ok")
        Warp.testWithApplication (pure app) $ \port -> do
            let url = "'http://127.0.0.1:" <> Text.pack (show port) <> "/x'"
                script = "local r, err = " <> Text.replace "URL" url call <> " if not r then return err end return {r.status, r.body, r.headers['content-type']}"
            runScript (mkDesc [] []) echoPortal script >>= (@?= [json "[200,\"ok\",\"text/x-test\"]"])
        readIORef seen >>= (@?= [expected])

toolsTests :: TestTree
toolsTests =
    testGroup
        "tools"
        [ returns "json.decode(tools.call('echo', {a = 1}).result_txt).data" (json "[\"echo\",{\"a\":1}]")
        , returns "json.decode(tools.call('echo', {a = 1}, 'extra').result_txt).data" (json "[\"echo\",{\"a\":1}]")
        , returns "tools.call('nope', {}).result_txt" (Aeson.String "Tool 'nope' not in allowed whitelist; tools you can call: echo")
        , sends "tools.call('echo', {})" "{}"
        , sends "tools.call('echo')" "{}"
        , sends "tools.call('echo', json.decode('{}'))" "{}"
        , sends "tools.call('echo', nil)" "null"
        , sends "tools.call('echo', {tags = {}, o = {inner = {}}})" "{\"tags\":[],\"o\":{\"inner\":[]}}"
        , sends "tools.call('echo', {tags = {'a', 'b'}})" "{\"tags\":[\"a\",\"b\"]}"
        , sends "tools.call('echo', {'a', 'b'})" "[\"a\",\"b\"]"
        , sends "tools.call('echo', {{}})" "[[]]"
        , returns "tools.call().result_txt" (Aeson.String "Usage: tools.call(toolName, payload)")
        , returns "{json.encode({}), {}}" (json "[\"[]\",[]]")
        , scriptToolTests
        ]
  where
    -- the arguments the portal gets, read before they are Lua values again
    sends call args = testCase (Text.unpack call) $ do
        vals <- runScript (mkDesc [] ["echo"]) echoPortal ("return " <> call <> ".result_txt")
        case vals of
            [Aeson.String txt] ->
                Aeson.decodeStrictText txt @?= Just (json ("{\"data\":[\"echo\"," <> args <> "]}"))
            _ -> assertFailure (show vals)

-- | Real script tools, reached through the portal an agent builds.
scriptToolTests :: TestTree
scriptToolTests =
    testGroup
        "script tools"
        [ calls "without arguments, given an empty table" "tools.call('bash_noargs', {})" "ran run\n"
        , calls "without arguments, given nothing" "tools.call('bash_noargs')" "ran run\n"
        , calls "with an argument, given a table" "tools.call('bash_greet', {who = 'you'})" "ran run you\n"
        ]
  where
    calls name call expected = testCase name $ withSystemTempDirectory "lua-args" $ \dir -> do
        noargs <- scriptTool dir "noargs" "[]" "echo \"ran $*\""
        greet <-
            scriptTool
                dir
                "greet"
                "[{\"name\":\"who\",\"description\":\"d\",\"type\":\"string\",\"backing_type\":\"string\",\"arity\":\"single\",\"mode\":\"positional\"}]"
                "echo \"ran $*\""
        let portal = makeToolPortal silent (pure [noargs, greet])
            desc = mkDesc [] ["bash_noargs", "bash_greet"]
        runScript desc portal ("local r = " <> call <> " return {r.status, json.decode(r.result_txt).data}")
            >>= (@?= [Aeson.toJSON ["ok", expected :: Text]])

-- | A script tool with the given arguments, that runs a shell command.
scriptTool :: FilePath -> String -> String -> String -> IO ToolRegistration
scriptTool dir slug args command = do
    let path = dir </> slug
    writeFile path $
        unlines
            [ "#!/bin/sh"
            , "if [ \"$1\" = describe ]; then echo '{\"slug\":\"" <> slug <> "\",\"description\":\"d\",\"args\":" <> args <> "}'; exit; fi"
            , command
            ]
    getPermissions path >>= setPermissions path . setOwnerExecutable True
    registerBashToolInLLM Nothing <$> (Bash.loadScript silent path >>= either (assertFailure . show) pure)

{- | @output@ and @error@ in the result of @tools.call@, for tools reached
through the portal an agent builds.
-}
outputTests :: TestTree
outputTests =
    testGroup
        "output of a called tool"
        [ prints "a JSON object" "{\"cost_eur\": 6.50}\n" "return {r.output.cost_eur + 1, r.error == nil}" "[7.5,true]"
        , prints "a JSON array, after blanks" "\n  [{\"id\": 1}, {\"id\": 2}]" "return {#r.output, r.output[2].id}" "[2,2]"
        , prints "an empty JSON array" "[]\n" "return {type(r.output), #r.output}" "[\"table\",0]"
        , prints "a text" "two lines\nof text\n" "return r.output" "\"two lines\\nof text\\n\""
        , prints "nothing" "" "return {r.status, r.output}" "[\"ok\",\"\"]"
        , prints "another JSON value: the text" "1.10\n" "return {r.output, r.output + 1}" "[\"1.10\\n\",2.1]"
        , prints "null: the text" "null\n" "return r.output" "\"null\\n\""
        , prints "a JSON string: the text" "\"{}\"" "return r.output" "\"\\\"{}\\\"\""
        , prints "JSON with something after it: the text" "{\"a\": 1}\n{\"a\": 2}\n" "return r.output" "\"{\\\"a\\\": 1}\\n{\\\"a\\\": 2}\\n\""
        , prints "a number json.decode refuses: the text" "[1e9999999999999999999]" "return r.output" "\"[1e9999999999999999999]\""
        , prints "bytes that are not UTF-8" "a\\377b" "return {r.status, r.output}" "[\"ok\",\"a\xEF\xBF\xBD\&b\"]"
        , prints
            "result_txt keeps the exact text"
            "{\"b\": 1.50,  \"a\": 2}\n"
            "return json.decode(r.result_txt).data"
            "\"{\\\"b\\\": 1.50,  \\\"a\\\": 2}\\n\""
        , called "a script tool that fails" [("bash_t", \dir -> scriptTool dir "t" "[]" "echo '{\"cost\": 1}'; echo 'no such zone' >&2; exit 3")] $ \run -> do
            vals <- run "local r = tools.call('bash_t') return {r.status, r.output == nil, r.error == json.decode(r.result_txt).error, r.error}"
            case vals of
                [Aeson.Array v] | [status, noOutput, same, Aeson.String message] <- toList v -> do
                    [status, noOutput, same] @?= [Aeson.String "error", Aeson.Bool True, Aeson.Bool True]
                    assertBool (Text.unpack message) ("no such zone" `Text.isInfixOf` message)
                _ -> assertFailure (show vals)
        , called "a SQLite query, and one that fails" [("sqlite_db_query", sqliteTool)] $ \run -> do
            run "local r = tools.call('sqlite_db_query', {sql = \"select 1 as id, '[2]' as txt union select 3, 'x' order by id\"}) return {r.output.columns, r.output.rows, r.output.rowCount}"
                >>= (@?= [json "[[\"id\",\"txt\"],[[1,\"[2]\"],[3,\"x\"]],2]"])
            vals <- run "local r = tools.call('sqlite_db_query', {sql = 'select nope'}) return {r.status, r.output == nil, r.error:find('nope') ~= nil}"
            vals @?= [json "[\"error\",true,true]"]
            run "local r = tools.call('sqlite_db_query', {sql = 'create table u (b); insert into u values (1), (2); select 7; select sum(b) from u'}) return {r.output.rows[1][1], r.output.statementsRun, r.output.earlierResults[1].rows[1][1]}"
                >>= (@?= [json "[3,4,7]"])
            run "local function q(s) return tools.call('sqlite_db_query', {sql = s}).output end local two = q('update u set b = b; delete from u where b = 9') return {q('update u set b = b').changedRows, q('delete from u where b = 9').changedRows, q('select 1').changedRows == nil, two.changedRowsByStatement[1].changedRows, two.changedRowsByStatement[2].changedRows}"
                >>= (@?= [json "[2,0,true,2,0]"])
            run "local r = tools.call('sqlite_db_query', {sql = 'delete from u; select nope'}) return {r.status, tools.call('sqlite_db_query', {sql = 'select count(*) from u'}).output.rows[1][1]}"
                >>= (@?= [json "[\"error\",2]"])
        , called "a SQLite query with a BLOB and a TEXT that are not UTF-8" [("sqlite_db_query", sqliteTool)] $ \run ->
            run "local r = tools.call('sqlite_db_query', {sql = \"select x'ff00', x'6869', cast(x'e9' as text), 7\"}) local row = r.output.rows[1] return {r.status, row[1].blobBytes, row[1].hex, row[2], row[3], row[4]}"
                >>= (@?= [json "[\"ok\",2,\"FF00\",\"hi\",\"\\ufffd\",7]"])
        , called "a Lua tool, its values as an array" [("lua_inner_execute", const luaTool)] $ \run -> do
            run "local r = tools.call('lua_inner_execute', {script = 'return {n = 2}, \"[1]\"'}) return {r.output[1].n, r.output[2]}"
                >>= (@?= [json "[2,\"[1]\"]"])
            run "local r = tools.call('lua_inner_execute', {script = 'print(1) return 2'}) return {r.output.values[1], r.output.printed}"
                >>= (@?= [json "[2,\"1\\n\"]"])
            run "local r = tools.call('lua_inner_execute', {script = 'error(\"boom\")'}) return {r.status, r.output == nil, r.error:find('boom') ~= nil}"
                >>= (@?= [json "[\"error\",true,true]"])
        , returns "tools.call('nope', {}).error" (Aeson.String "Tool 'nope' not in allowed whitelist; tools you can call: echo")
        , returns "{tools.call('nope').status, tools.call('nope').output == nil}" (json "[\"not-allowed\",true]")
        , returns "tools.call().error" (Aeson.String "Usage: tools.call(toolName, payload)")
        ]
  where
    -- what a script does with the result r of a script tool that prints this
    prints :: String -> String -> Text -> LBS.ByteString -> TestTree
    prints name printed use expected = called ("a script tool that prints " <> name) [("bash_t", \dir -> scriptTool dir "t" "[]" ("printf '" <> concatMap escaped printed <> "'"))] $ \run ->
        run ("local r = tools.call('bash_t') " <> use) >>= (@?= [json expected])
    escaped c = if c == '\n' then "\\n" else [c]
    called name tools act = testCase name $ withSystemTempDirectory "lua-args" $ \dir -> do
        registrations <- mapM (($ dir) . snd) tools
        act (runScript (mkDesc [] (map fst tools)) (makeToolPortal silent (pure registrations)))
    sqliteTool dir =
        SqliteToolbox.initializeToolbox
            silent
            SqliteToolboxDescription
                { sqliteToolboxName = "db"
                , sqliteToolboxDescription = "d"
                , sqliteToolboxVersioning = SqliteReadWrite (dir </> "db.sqlite")
                , sqliteToolboxActivation = Nothing
                }
            >>= either assertFailure pure . (>>= registerSqliteTool)
    luaTool = mkBox (mkDesc [] []){luaToolboxName = "inner"} >>= either assertFailure pure . registerLuaTool

{- | @output@ and @error@ when the called tool is an MCP tool, and what the
model reads when it calls that tool itself.
-}
mcpOutputTests :: TestTree
mcpOutputTests =
    testGroup
        "output of a called MCP tool"
        [ gives "a text" (texts ["12 degrees\n"]) "return {r.status, r.output, r.error == nil}" "[\"ok\",\"12 degrees\\n\",true]"
        , gives "a text that is a JSON object" (texts ["{\"id\": 7}"]) "return r.output.id" "7"
        , gives "a text that is a number: the text" (texts ["1.10"]) "return r.output" "\"1.10\""
        , gives "several texts, one per line" (texts ["a", "b"]) "return r.output" "\"a\\nb\""
        , gives "several JSON texts: JSON lines" (texts ["{\"a\":1}", "{\"a\":2}"]) "return r.output" "\"{\\\"a\\\":1}\\n{\\\"a\\\":2}\""
        , gives "nothing" "{\"content\": []}" "return {r.status, r.output}" "[\"ok\",\"\"]"
        , gives "a text with annotations" "{\"content\": [{\"type\": \"text\", \"text\": \"a\", \"annotations\": {\"audience\": [\"user\"]}}]}" "return r.output" "\"a\""
        , gives "isError false" "{\"isError\": false, \"content\": []}" "return r.status" "\"ok\""
        , gives
            "structured content, rather than its text"
            "{\"content\": [{\"type\": \"text\", \"text\": \"7 found\"}], \"structuredContent\": {\"found\": 7}}"
            "return {r.output.found, json.decode(r.result_txt).data.content[1].text}"
            "[7,\"7 found\"]"
        , gives "structured content alone" "{\"structuredContent\": {\"found\": 7}}" "return r.output.found" "7"
        , gives
            "an image, a resource, a link and audio: the whole result"
            withMedia
            "local c = r.output.content return {#c, c[1].text, c[2].data, c[3].resource.text, c[4].uri, c[5].data}"
            "[5,\"see\",\"aW1n\",\"in the file\",\"file:///b\",\"c25k\"]"
        , gives
            "a failure"
            "{\"isError\": true, \"content\": [{\"type\": \"text\", \"text\": \"no such city\"}, {\"type\": \"text\", \"text\": \"try Paris\"}]}"
            "return {r.status, r.error, r.output == nil, json.decode(r.result_txt).data.content[1].text}"
            "[\"error\",\"no such city\\ntry Paris\",true,\"no such city\"]"
        , gives "a failure told as structured content" "{\"isError\": true, \"content\": [], \"structuredContent\": {\"code\": 4}}" "return r.error" "\"{\\\"code\\\":4}\""
        , gives "a failure without a word" "{\"isError\": true, \"content\": [{\"type\": \"text\", \"text\": \" \"}]}" "return r.error" "\"the MCP tool failed and did not say why\""
        , answers "a refused call" (Just (Left (Rpc.ErrorObj "Unknown tool: t" (-32602) (Aeson.String "see \"tools/list\"")))) "return {r.status, r.error}" $
            "[\"error\",\"the MCP server refused the call: Unknown tool: t (code -32602): see \\\"tools/list\\\"\"]"
        , answers "no answer" Nothing "return {r.status, r.error}" $
            "[\"error\",\"no answer from the MCP server: it has stopped, or what it answered is not a tool result\"]"
        , testCase "the model reads a result without the bytes of its media" $ do
            read' <- modelReads withMedia
            forM_ ["see", "in the file", "file:///b", "image/png", "(4 base64 characters left out)"] $ \t ->
                assertBool (Text.unpack t) (t `Text.isInfixOf` read')
            forM_ ["aW1n", "c25k"] $ \t -> assertBool (Text.unpack t) (not (t `Text.isInfixOf` read'))
        , testCase "the model reads structured content only when no text says it" $ do
            modelReads "{\"content\": [{\"type\": \"text\", \"text\": \"7\"}], \"structuredContent\": {\"found\": 7}}"
                >>= (@?= "{\"content\":[{\"annotations\":null,\"text\":\"7\",\"type\":\"text\"}]}")
            modelReads "{\"content\": [], \"structuredContent\": {\"found\": 7}}"
                >>= (@?= "{\"content\":[],\"structuredContent\":{\"found\":7}}")
        , testCase "the model reads a refused call as it was said" $
            Aeson.toJSON (callResultToUserToolResponse () (ToolBase.mcpCallResult () (Just (Left (Rpc.ErrorObj "bad \"x\"" 1 Aeson.Null)))))
                @?= Aeson.toJSON (JsonResponse (Aeson.object ["error" Aeson..= ("MCP tool error: the MCP server refused the call: bad \"x\" (code 1)" :: Text)]))
        ]
  where
    texts :: [Text] -> LBS.ByteString
    texts ts = Aeson.encode (Aeson.object ["content" Aeson..= [Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= t] | t <- ts]])
    withMedia =
        "{\"content\": [{\"type\": \"text\", \"text\": \"see\"}, {\"type\": \"image\", \"data\": \"aW1n\", \"mimeType\": \"image/png\"},"
            <> " {\"type\": \"resource\", \"resource\": {\"uri\": \"file:///a\", \"text\": \"in the file\"}},"
            <> " {\"type\": \"resource_link\", \"uri\": \"file:///b\", \"name\": \"b\"}, {\"type\": \"audio\", \"data\": \"c25k\", \"mimeType\": \"audio/wav\"}]}"
    parsed :: LBS.ByteString -> IO McpClient.ToolCallResponse
    parsed = either assertFailure (pure . Just . Right) . Aeson.eitherDecode
    modelReads raw = do
        response <- parsed raw
        case callResultToUserToolResponse () (ToolBase.mcpCallResult () response) of
            JsonResponse v -> pure (Text.decodeUtf8 (LBS.toStrict (Aeson.encode v)))
            other -> assertFailure (show other)
    -- what a script does with the result r of a tool whose server sends this
    gives :: String -> LBS.ByteString -> Text -> LBS.ByteString -> TestTree
    gives name raw use expected = testCase name $ parsed raw >>= \response -> checked response use expected
    answers name response use expected = testCase name (checked response use expected)
    checked response use expected = do
        tool <- mcpTool response
        runScript (mkDesc [] ["mcp_srv_t"]) (makeToolPortal silent (pure [tool])) ("local r = tools.call('mcp_srv_t', {}) " <> use) >>= (@?= [json expected])
    mcpTool response = do
        job <- Async.async (pure ())
        listed <- newTVarIO []
        done <- newMVar ()
        let box = McpToolbox.Toolbox "srv" job listed (\_ _ _ -> pure response) done Nothing (pure ()) Nothing
        either assertFailure pure $ registerMcpToolInLLM box (McpToolbox.ToolDescription (Mcp.Tool "t" Nothing (Mcp.InputSchema Nothing Nothing) Nothing))

valueTests :: TestTree
valueTests =
    testGroup
        "values"
        [ testCase "a float is written with its shortest digits" $ do
            vals <- runScript (mkDesc [] []) echoPortal "return {0.1, 6.5, 2, -1.25}"
            Aeson.encode vals @?= "[[0.1,6.5,2,-1.25]]"
        , returns "json.encode({a = 1}, {indent = true})" (Aeson.String "{\"a\":1}")
        , returns "json.encode({a = 1}, 2)" (Aeson.String "{\"a\":1}")
        , returns "json.decode('[1]', 2)" (json "[1]")
        , returns "{time.diff(5, 3, 1), time.format(0, '%Y', 'x'), time.sleep(0, 'x')}" (json "[2,\"1970\",true]")
        , returns "string.char(255)" (Aeson.String "\xFFFD")
        , returns "json.decode(json.encode({string.char(255)}))" (json "[\"\xEF\xBF\xBD\"]")
        ]

descriptionTests :: TestTree
descriptionTests =
    testGroup
        "tool description"
        [ testCase "the documented result is the one a call gives" $ do
            txt <- describe (mkDesc [] [])
            has txt "return {status='ok', data=123} -> [{\"status\":\"ok\",\"data\":123}]"
            runScript (mkDesc [] []) echoPortal "return {status='ok', data=123}" >>= (@?= json' "[{\"status\":\"ok\",\"data\":123}]")
        , testCase "the example calls an allowed tool" $ do
            txt <- describe (mkDesc [] ["bash_quote", "sqlite_db_query"])
            has txt "tools.call('bash_quote', "
            has txt "Tools you can call: bash_quote, sqlite_db_query"
            assertBool "one way to read an output" (not ("result_txt" `Text.isInfixOf` txt))
        , testCase "the example calls no tool when none is allowed" $ do
            txt <- describe (mkDesc [] [])
            assertBool "no tools.call" (not ("tools.call(" `Text.isInfixOf` txt))
            has txt "tools (disabled"
        , testCase "the example reads the output of the kinds of tools it can call" $
            forM_
                [ (["sqlite_db_query"], "[[1,2]]")
                , (["bash_cost"], "[{\"cost\":6.5}]")
                , (["other", "bash_cost", "sqlite_db_query"], "[{\"firsts\":[1,2],\"output\":{\"cost\":6.5}}]")
                ]
                $ \(tools, expected) -> do
                    txt <- describe (mkDesc [] tools)
                    vals <- runScript (mkDesc [] tools) kindsPortal (snd (Text.breakOnEnd "EXAMPLE SCRIPT:\n" txt))
                    Aeson.toJSON vals @?= json expected
        , testCase "each example script runs" $ withSystemTempDirectory "lua-args" $ \dir ->
            forM_ [mkDesc [] ["echo"], mkDesc [dir] [], mkDesc [] []] $ \desc -> do
                txt <- describe desc
                vals <- runScript desc echoPortal (snd (Text.breakOnEnd "EXAMPLE SCRIPT:\n" txt))
                length vals @?= 1
        ]
  where
    -- results in the shape of a SQLite query's and of a script tool's
    kindsPortal :: ToolPortal
    kindsPortal _ call =
        let output
                | call.callToolName == "bash_cost" = json "{\"data\":\"{\\\"cost\\\": 6.50}\\n\",\"type\":\"blob\"}"
                | otherwise = json "{\"data\":{\"columns\":[\"id\",\"name\"],\"rows\":[[1,\"a\"],[2,\"b\"]]}}"
         in pure ToolResult{resultData = output, resultDuration = 0.1, resultTraceId = "t"}
    json' = maybe (error "test JSON") id . Aeson.decode
    describe desc = do
        box <- mkBox desc
        either assertFailure (pure . toolDescriptionText . declareTool) (registerLuaTool box)
    has txt needle = assertBool ("expected " <> show needle <> " in " <> Text.unpack txt) (needle `Text.isInfixOf` txt)
