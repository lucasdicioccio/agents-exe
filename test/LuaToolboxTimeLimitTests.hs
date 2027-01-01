{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A Lua script is stopped at its time limit, whatever it does, and an
exception in a module function is an error in the script.
-}
module LuaToolboxTimeLimitTests (luaToolboxTimeLimitTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, waitCatch, withAsync)
import Control.Exception (ErrorCall (..), finally, throwIO)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified HsLua as Lua
import Network.HTTP.Types (status200)
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Prod.Tracer (Tracer (..), silent)
import System.Directory (doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), LuaToolboxDescription (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerLuaTool)
import System.Agents.ToolSchema (ParamProperty (..), ToolDescription (..))
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Base (CallResult (..), Tool (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolPortal, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.LuaToolbox (ScriptError (..))
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import System.Agents.Tools.LuaToolbox.Utils (luaToJsonValue)

luaToolboxTimeLimitTests :: TestTree
luaToolboxTimeLimitTests =
    testGroup
        "LuaToolbox time limit"
        [ luaCodeTests
        , cFunctionTests
        , moduleFunctionTests
        , cancelTests
        , closedDoorTests
        , timeoutParameterTests
        , exceptionTests
        , replacementTests
        ]

mkDesc :: Int -> LuaToolboxDescription
mkDesc seconds =
    LuaToolboxDescription
        { luaToolboxName = "test"
        , luaToolboxDescription = "Test toolbox"
        , luaToolboxMaxMemoryMB = 64
        , luaToolboxMaxExecutionTimeSeconds = seconds
        , luaToolboxMaxClientWaitSeconds = Nothing
        , luaToolboxAllowedTools = ["tool"]
        , luaToolboxAllowedHosts = ["127.0.0.1"]
        , luaToolboxHttpMode = Nothing
        , luaToolboxDeniedHosts = Nothing
        , luaToolboxActivation = Nothing
        , luaToolboxFileSandbox = Nothing
        }

mkBox :: LuaToolboxDescription -> IO LuaToolbox.Toolbox
mkBox desc = LuaToolbox.initializeToolbox silent desc >>= either (assertFailure . ("init: " <>)) pure

mkCtx :: ToolPortal -> ToolExecutionContext
mkCtx = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil)

okPortal :: ToolPortal
okPortal _ _ = pure ToolResult{resultData = Aeson.object ["data" Aeson..= ("ok" :: Text)], resultDuration = 0, resultTraceId = "t"}

run :: Int -> ToolPortal -> Text -> IO (Either ScriptError [Aeson.Value])
run seconds portal script = do
    box <- mkBox (mkDesc seconds)
    fmap (.resultValues) <$> LuaToolbox.executeScriptWithPortal silent box script (mkCtx portal) portal

{- | The script is stopped at a limit of one second: the call says so, soon
after, and the script is gone by then, not left running.
-}
stopped :: ToolPortal -> [Text] -> Assertion
stopped portal script = do
    closed <- newIORef False
    let tracer = Tracer $ \t -> case t of
            LuaToolbox.StateClosedTrace -> writeIORef closed True
            _ -> pure ()
    box <- mkBox (mkDesc 1)
    start <- getCurrentTime
    result <- LuaToolbox.executeScriptWithPortal tracer box (Text.unlines script) (mkCtx portal) portal
    end <- getCurrentTime
    either Left (Right . (.resultValues)) result @?= Left (TimeoutError 1)
    let elapsed = diffUTCTime end start
    assertBool ("took " <> show elapsed) (elapsed >= 0.9 && elapsed < 2.9)
    readIORef closed >>= assertBool "the script still runs"

stops :: TestName -> [Text] -> TestTree
stops name = testCase name . stopped okPortal

returns :: Text -> Aeson.Value -> TestTree
returns script expected = testCase (Text.unpack script) $ run 10 okPortal script >>= (@?= Right [expected])

failsWith :: Text -> Text -> TestTree
failsWith script needle =
    testCase (Text.unpack script) $
        run 10 okPortal script >>= \r -> case r of
            Left (LuaRuntimeError [Aeson.String msg]) -> assertBool (Text.unpack msg) (needle `Text.isInfixOf` msg)
            other -> assertFailure (show other)

luaCodeTests :: TestTree
luaCodeTests =
    testGroup
        "Lua code"
        [ stops "an endless loop" ["while true do end"]
        , stops "pcall around an endless loop" ["return pcall(function() while true do end end)"]
        , stops "pcall around an endless loop, in an endless loop" ["while true do pcall(function() while true do end end) end"]
        , stops "nested pcalls" ["local function f() pcall(f) while true do pcall(f) end end", "f()"]
        , stops "a message handler that never ends" ["local function loop() while true do end end", "while true do xpcall(loop, loop) end"]
        , stops "a coroutine" ["while true do coroutine.resume(coroutine.create(function() while true do end end)) end"]
        , stops
            "a to-be-closed variable of a coroutine"
            [ "local function loop() while true do end end"
            , "while true do"
            , "  pcall(coroutine.wrap(function() local x <close> = setmetatable({}, {__close = loop}) loop() end))"
            , "  local co = coroutine.create(function() local x <close> = setmetatable({}, {__close = loop}) loop() end)"
            , "  coroutine.resume(co) coroutine.close(co)"
            , "end"
            ]
        , stops "a comparison function" ["table.sort({3, 2, 1}, function() while true do pcall(error) end end)"]
        , stops "code made by load" ["load('while true do end')()"]
        , stops "a metamethod of the result" ["return setmetatable({}, {__index = function() while true do end end, __len = 1}), print, {[setmetatable({}, {__tostring = function() while true do end end})] = 1}"]
        , testCase "a script that ends in time is left alone" $
            run 10 okPortal "local n = 0 for i = 1, 3000000 do n = n + 1 end return n" >>= (@?= Right [Aeson.Number 3000000])
        ]

cFunctionTests :: TestTree
cFunctionTests =
    testGroup
        "C functions"
        [ stops "a pattern that backtracks" ["return string.match(string.rep('a', 50000), '.-.-.-.-b')"]
        , stops "gsub" ["return (string.rep('a', 50000)):gsub('.-.-.-.-b', '')"]
        , stops "gmatch, in pcall" ["while true do pcall(function() for _ in string.gmatch(string.rep('a', 50000), '.-.-.-.-b') do end end) end"]
        , stops "a plain search" ["local s = string.rep('a', 4000000)", "while true do s:find(string.rep('a', 2000000) .. 'b', 1, true) end"]
        , stops "table.move" ["table.move({}, 1, math.maxinteger - 1, 2)"]
        , stops "table.insert on a false length" ["table.insert(setmetatable({}, {__len = function() return math.maxinteger - 1 end}), 1, 1)"]
        , stops "table.remove on a false length" ["table.remove(setmetatable({}, {__len = function() return math.maxinteger - 1 end}), 1)"]
        , stops "an empty string, repeated" ["while true do string.rep('', math.maxinteger) end"]
        ]

moduleFunctionTests :: TestTree
moduleFunctionTests =
    testGroup
        "module functions"
        [ stops "time.sleep" ["time.sleep(30)"]
        , stops "time.sleep without end" ["time.sleep(math.huge)"]
        , stops "time.sleep in pcall, in an endless loop" ["while true do pcall(time.sleep, 30) end"]
        , stops "time.format of an endless field" ["return time.format(0, '%99999999999Y')"]
        , testCase "http.get of a slow server" $ do
            let app _ respond = threadDelay 30000000 >> respond (Wai.responseLBS status200 [] "late")
            Warp.testWithApplication (pure app) $ \port ->
                stopped okPortal ["return http.get('http://127.0.0.1:" <> Text.pack (show port) <> "/')"]
        , testCase "tools.call: the call is cancelled" $ do
            events <- newIORef []
            let note e = atomicModifyIORef' events (\l -> (e : l, ()))
                portal ctx call = do
                    note ("start" :: Text)
                    (threadDelay 4000000 >> note "effect") `finally` note "end"
                    okPortal ctx call
            stopped portal ["while true do pcall(tools.call, 'tool', {}) end"]
            threadDelay 200000
            readIORef events >>= (@?= ["end", "start"])
        , testCase "tools.call of a script tool: the processes it started are gone" $
            withSystemTempDirectory "lua-limit" $ \dir -> do
                let path = dir </> "tool.sh"
                    marker = dir </> "marker"
                writeFile path $
                    unlines
                        [ "#!/bin/sh"
                        , "if [ \"$1\" = describe ]; then echo '{\"slug\": \"tool\", \"description\": \"d\", \"args\": []}'; exit; fi"
                        , "sh -c 'sleep 2; touch " <> marker <> "'"
                        , "echo done"
                        ]
                getPermissions path >>= setPermissions path . setOwnerExecutable True
                desc <- Bash.loadScript (Tracer (const (pure ()))) path >>= either (assertFailure . show) pure
                let portal ctx _ = do
                        r <- Bash.runValue (Tracer (const (pure ()))) desc ctx (Aeson.object [])
                        pure ToolResult{resultData = Aeson.String (Text.pack (show r)), resultDuration = 0, resultTraceId = "t"}
                stopped portal ["return tools.call('tool', {})"]
                threadDelay 1800000
                doesFileExist marker >>= assertBool "a process of the tool ran on" . not
        , stops
            "json.encode of a table without end"
            ["local t = {} for i = 1, 100 do t = {t, t} end", "return json.encode(t)"]
        , stops "a result without end" ["local t = {} for i = 1, 100 do t = {t, t} end", "return t"]
        ]

cancelTests :: TestTree
cancelTests =
    testGroup
        "cancelled call"
        [ testCase name $ do
            calls <- newIORef (0 :: Int)
            let portal ctx call = atomicModifyIORef' calls (\n -> (n + 1, ())) >> okPortal ctx call
            start <- getCurrentTime
            withAsync (run 60 portal script) $ \a -> do
                threadDelay 300000
                cancel a
                waitCatch a >>= either (const (pure ())) (assertFailure . ("the call returned: " <>) . show)
            end <- getCurrentTime
            assertBool "the cancel waited" (diffUTCTime end start < 2)
            before <- readIORef calls
            threadDelay 200000
            after <- readIORef calls
            after @?= before
        | (name, script) <-
            [ ("ends a script that loops", "while true do pcall(tools.call, 'tool', {}) end")
            , ("ends a script that waits", "while true do pcall(time.sleep, 30) tools.call('tool', {}) end")
            ]
        ]

-- | What would let a script out of its limit is not there.
closedDoorTests :: TestTree
closedDoorTests =
    testGroup
        "closed doors"
        [ returns "{debug.sethook == nil, debug.getregistry == nil, debug.getupvalue == nil, debug.debug == nil}" (json "[true,true,true,true]")
        , returns "{io.read == nil, io.lines == nil, io.input == nil, io.output == nil, io.stdin == nil}" (json "[true,true,true,true,true]")
        , returns "{package.loadlib == nil, package.searchpath == nil, #package.searchers}" (json "[true,true,0]")
        , returns "getmetatable(io.stdout)" (Aeson.Bool False)
        , "setmetatable({}, {__gc = function() end})" `failsWith` "the __gc metamethod is not available"
        , "package.path = '/?' require('etc/hostname')" `failsWith` "module 'etc/hostname' not found"
        , returns "type(debug.traceback())" (Aeson.String "string")
        ]
  where
    returns script = LuaToolboxTimeLimitTests.returns ("return " <> script)

timeoutParameterTests :: TestTree
timeoutParameterTests =
    testGroup
        "timeout parameter"
        [ testCase "lowers the limit" $ do
            (elapsed, result) <- call 30 [("timeout", Aeson.Number 1)] "while true do end"
            result @?= Left "Lua script exceeded the time limit of 1 s"
            assertBool (show elapsed) (elapsed < 3)
        , testCase "a fraction is rounded up" $
            call 30 [("timeout", Aeson.Number 0.2)] "while true do end" >>= (@?= Left "Lua script exceeded the time limit of 1 s") . snd
        , testCase "does not raise the limit" $ forM_ [30, 1e300] $ \t ->
            call 1 [("timeout", Aeson.Number t)] "while true do end" >>= (@?= Left "Lua script exceeded the time limit of 1 s") . snd
        , testCase "absent, null, or long enough" $ forM_ [[], [("timeout", Aeson.Null)], [("timeout", Aeson.Number 5)]] $ \args ->
            call 10 args "return 1" >>= (@?= Right (json "[1]")) . snd
        , testCase "is refused when it is not a time" $ forM_ [(Aeson.Number 0, "0"), (Aeson.Number (-1), "a number below 0"), (Aeson.String "soon", "a string")] $ \(v, got) ->
            call 10 [("timeout", v)] "return 1" >>= (@?= Left ("invalid arguments: argument 'timeout': expected a number of seconds above 0, but got " <> got)) . snd
        , testCase "its description names the toolbox's limit" $ do
            reg <- registration 42
            case [p.propertyDescription | p <- reg.declareTool.toolDescriptionParamProperties, p.propertyKey == "timeout"] of
                [txt] -> assertBool (Text.unpack txt) ("the 42 seconds" `Text.isInfixOf` txt)
                other -> assertFailure (show other)
        ]
  where
    registration seconds = mkBox (mkDesc seconds) >>= either assertFailure pure . registerLuaTool
    call seconds args script = do
        reg <- registration seconds
        start <- getCurrentTime
        result <- reg.innerTool.toolRun silent (mkCtx okPortal) (Aeson.object (("script", Aeson.String script) : args))
        end <- getCurrentTime
        pure
            ( diffUTCTime end start
            , case result of
                LuaToolResult _ v -> Right v
                LuaToolError _ msg -> Left msg
                _ -> Left "another kind of result"
            )

exceptionTests :: TestTree
exceptionTests =
    testGroup
        "exceptions in module functions"
        [ testCase "pcall catches it" $
            run 10 badPortal "local ok, err = pcall(tools.call, 'tool', {}) return {ok, err}" >>= (@?= Right [json "[false,\"the portal broke\"]"])
        , testCase "it ends the script, not the process" $
            run 10 badPortal "tools.call('tool', {})" >>= (@?= Left (LuaRuntimeError [Aeson.String "the portal broke"]))
        , "local t = {} t.t = t return json.encode(t)" `failsWith` "a table that contains itself"
        , testCase "a result that contains itself" $
            run 10 okPortal "local t = {} t.t = t return t" >>= \r -> case r of
                Left (LuaRuntimeError [Aeson.String msg]) -> assertBool (Text.unpack msg) ("a table that contains itself" `Text.isInfixOf` msg)
                other -> assertFailure (show other)
        , returns "local v = json.decode(string.rep('[', 5000) .. string.rep(']', 5000)) local n = 0 while v do n = n + 1 v = v[1] end return n" (Aeson.Number 5000)
        ]
  where
    badPortal _ _ = throwIO (ErrorCall "the portal broke")

{- | The functions replaced in @cbits/@ give what those of stock Lua give:
the same script runs in both.
-}
replacementTests :: TestTree
replacementTests =
    testGroup
        "replaced functions behave as Lua's"
        [ testCase (Text.unpack expr) $ do
            let script = "local function all(...) local t = table.pack(...) t.n = tostring(t.n) return t end return all(pcall(function() return " <> expr <> " end))"
            stock <- Lua.run $ do
                Lua.openlibs
                status <- Lua.loadbuffer (Text.encodeUtf8 script) (Lua.Name "=user")
                (status, Lua.OK) `seq` Lua.call 0 1
                luaToJsonValue
            run 10 okPortal script >>= (@?= Right [stock])
        | expr <-
            [ "('hello world'):find('o w')"
            , "('hello world'):find('(o)( )')"
            , "('a.b'):find('.', 2, true)"
            , "('abc'):find('b', -1)"
            , "('abc'):find('', 10)"
            , "('key = value'):match('^(%w+)%s*=%s*(%w+)$')"
            , "('f(a(b)c)d'):match('%b()')"
            , "('THE (quick) fox'):find('%f[%a]%a+%f[%A]', 5)"
            , "('abcabc'):match('(a)(b)c%1%2')"
            , "('x'):match('()')"
            , "('hello'):gsub('l', {l = 'L'})"
            , "('hello world'):gsub('o', '0', 1)"
            , "('hello'):gsub('(h)(e)', '%2%1%%%0')"
            , "('abc'):gsub('%w', function(c) if c == 'b' then return 'X' end end)"
            , "('abc'):gsub('', '-')"
            , "(function() local t = {} for k, v in ('a=1, b=2'):gmatch('(%w+)=(%w+)') do t[#t + 1] = k .. v end return table.concat(t, ';') end)()"
            , "('abc'):find('[a')"
            , "('abc'):find('%')"
            , "('abc'):gsub('a', '%2')"
            , "('abc'):rep(3, '-')"
            , "('abc'):rep(0)"
            , "('abc'):rep(-1, 'x')"
            , "('abc'):rep(1 << 62)"
            , "(function() local t = {1, 2, 3} table.insert(t, 4) table.insert(t, 1, 0) return table.concat(t, ',') end)()"
            , "table.insert({1, 2}, 5, 1)"
            , "table.insert({1, 2})"
            , "table.insert(1, 2)"
            , "(function() local t = {1, 2, 3} return table.remove(t, 1), table.remove(t), #t end)()"
            , "table.remove({})"
            , "table.remove({1, 2}, 7)"
            , "table.concat(table.move({1, 2, 3}, 1, 3, 2), ',')"
            , "table.concat(table.move({1, 2, 3}, 2, 3, 1), ',')"
            , "table.concat(table.move({1, 2, 3}, 1, 3, 1, {}), ',')"
            , "table.move({}, 1, math.maxinteger, 2)"
            , "xpcall(error, function(m) return 'handled ' .. m end, 'x')"
            , "xpcall(function(...) return select('#', ...), ... end, print, 1, nil, 3)"
            , "xpcall(print)"
            , "(function() local f = coroutine.wrap(function(a) local b = coroutine.yield(a + 1) return b * 2 end) return f(1), f(10) end)()"
            , "coroutine.wrap(function() error('in co') end)()"
            , "coroutine.wrap(function() error({}) end)() == nil"
            , "coroutine.wrap(function() return xpcall(function() return coroutine.yield('y') end, print) end)()"
            , "(function() local f = coroutine.wrap(function() return xpcall(function() return coroutine.yield('y') end, print) end) f() return f('z') end)()"
            , "(function() local co = coroutine.create(function() coroutine.yield() end) coroutine.resume(co) return coroutine.close(co), coroutine.status(co) end)()"
            , "(function() local co = coroutine.create(function() local x <close> = setmetatable({}, {__close = function() error('c', 0) end}) coroutine.yield() end) coroutine.resume(co) return coroutine.close(co) end)()"
            , "coroutine.close(coroutine.running())"
            , "coroutine.wrap(1)"
            , "getmetatable(setmetatable({}, {__metatable = 'm'}))"
            , "setmetatable(setmetatable({}, {__metatable = 'm'}), {})"
            , "setmetatable({}, 1)"
            , "setmetatable({}, nil) ~= nil"
            ]
        ]

json :: Text -> Aeson.Value
json = maybe (error "test JSON") id . Aeson.decodeStrict . Text.encodeUtf8
