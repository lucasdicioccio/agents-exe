{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The result of the Lua tool: the values in the script's order, and what the
script printed, which never reaches the process's own output.
-}
module LuaToolboxOutputTests (luaToolboxOutputTests) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hFlush, openFile, stderr, stdout)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), LuaToolboxDescription (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerLuaTool)
import System.Agents.Tools.Base (CallResult (..), Tool (..))
import System.Agents.Tools.Context (ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox

luaToolboxOutputTests :: TestTree
luaToolboxOutputTests =
    testGroup
        "LuaToolbox result"
        [ testGroup
            "values in the script's order"
            [ gives "return 1, 2, {a = 1}" "[1,2,{\"a\":1}]"
            , gives "return" "[]"
            , gives "return nil, 'why'" "[null,\"why\"]"
            , gives "return http.get('http://example.com')" "[null,\"No hosts allowed (empty whitelist)\"]"
            , testCase "a function among them" $ do
                v <- call "return 1, print, {f = print, n = 2}, 3"
                case v of
                    Right (Aeson.Array vs)
                        | [Aeson.Number 1, Aeson.String f, Aeson.Object _, Aeson.Number 3] <- foldr (:) [] vs ->
                            assertBool (Text.unpack f) ("function: " `Text.isPrefixOf` f)
                    other -> assertFailure (show other)
            , testCase "tools.call on a Lua tool" $ do
                -- the portal answers with the result of a script
                let portal _ _ = do
                        v <- either (assertFailure . Text.unpack) pure =<< call "return 1, 2"
                        pure ToolResult{resultData = Aeson.object ["data" Aeson..= v], resultDuration = 0, resultTraceId = "t"}
                callWith portal "return tools.call('tool', {}).output" >>= (@?= Right (json "[[1,2]]"))
            ]
        , testGroup
            "printed text"
            [ printsAs "print('a', 1, nil, true) print() return 7" "[7]" "a\t1\tnil\ttrue\n\n"
            , printsAs "print(setmetatable({}, {__tostring = function() return 'mine' end}))" "[]" "mine\n"
            , printsAs "tostring = nil print(1.5, 2)" "[]" "1.5\t2\n"
            , printsAs "io.write('a', 1):write('b') io.stdout:write('c'):flush() io.stderr:write('d') io.flush()" "[]" "a1bcd"
            , printsAs "warn('@on') warn('care', 'ful')" "[]" "Lua warning: careful\n"
            , printsAs "print(string.char(255))" "[]" "\xFFFD\n"
            , printsAs "coroutine.wrap(function() print('co') end)()" "[]" "co\n"
            , printsAs "io.close() io.stdout:close() print('still')" "[]" "still\n"
            , gives "io.write('')" "[]"
            , gives "return {pcall(io.write, {})}" "[[false,\"bad argument #1 to 'write' (string expected, got table)\"]]"
            , testCase "each call has its own" $ do
                _ <- call "print('first')"
                call "return 1" >>= (@?= Right (json "[1]"))
            , testCase "an error comes with what was printed before it" $
                call "print('step 1') error('no', 0)" >>= \r -> case r of
                    Left msg -> do
                        assertBool (Text.unpack msg) ("no" `Text.isInfixOf` msg)
                        assertBool (Text.unpack msg) ("\n\nPrinted before the error:\nstep 1\n" `Text.isSuffixOf` msg)
                    other -> assertFailure (show other)
            , testCase "so does the time limit" $
                call "print('step 1') while true do end"
                    >>= (@?= Left "Lua script exceeded the time limit of 1 s\n\nPrinted before the error:\nstep 1\n")
            , testCase "printing without end is stopped, and capped" $
                call "while true do print('again') end" >>= \r -> case r of
                    Left msg -> do
                        assertBool "not the time limit" ("Lua script exceeded the time limit of 1 s" `Text.isPrefixOf` msg)
                        assertCapped msg
                    other -> assertFailure (show other)
            , testCase "up to the cap, all of it" $ do
                let n = LuaToolbox.maxPrintedBytes
                txt <- printed ("io.write(string.rep('x', " <> tshow (n - 1) <> ")) io.write('y')")
                txt @?= Text.replicate (n - 1) "x" <> "y"
            , testCase "over the cap, the start and the end" $ do
                txt <- printed "print('START') for i = 1, 100000 do print(i) end print('END')"
                assertBool "start" ("START\n1\n2\n" `Text.isPrefixOf` txt)
                assertBool "end" ("\n99999\n100000\nEND\n" `Text.isSuffixOf` txt)
                assertCapped txt
            , testCase "the cut does not break a character" $
                forM_ [0 .. 3 :: Int] $ \shift -> do
                    txt <- printed ("io.write(string.rep('x', " <> tshow shift <> ") .. string.rep('\x1F600', 20000))")
                    assertBool "a broken character" (not ("\xFFFD" `Text.isInfixOf` txt))
                    let shown = Text.length (Text.filter (== '\x1F600') txt)
                        left = 80000 + shift - 4 * shown - shift
                    assertBool "the count of bytes left out" (("[... " <> tshow left <> " bytes not shown ...]") `Text.isInfixOf` txt)
            , testCase "nothing reaches the process's output" $ do
                (r, output) <- capturingOutput $ call "print('LEAK') io.write('LEAK') io.stdout:write('LEAK'):flush() io.stderr:write('LEAK') warn('@on') warn('LEAK') io.flush() return 1"
                assertBool (show output) (not ("LEAK" `BS.isInfixOf` output))
                r @?= Right (json "{\"values\":[1],\"printed\":\"LEAK\\nLEAKLEAKLEAKLua warning: LEAK\\n\"}")
            ]
        ]
  where
    gives script expected = testCase (Text.unpack script) $ call script >>= (@?= Right (json expected))
    printsAs script values txt =
        testCase (Text.unpack script) $
            call script >>= (@?= Right (Aeson.object ["values" Aeson..= json values, "printed" Aeson..= (txt :: Text)]))
    printed script =
        call script >>= \r -> case r of
            Right v | Aeson.Success (PrintedField txt) <- Aeson.fromJSON v -> pure txt
            other -> assertFailure (take 500 (show other))
    assertCapped txt = do
        let size = BS.length (Text.encodeUtf8 txt)
        assertBool ("size " <> show size) (size <= LuaToolbox.maxPrintedBytes + 200)
        assertBool "says what is missing" (" bytes not shown ...]" `Text.isInfixOf` txt)

newtype PrintedField = PrintedField Text

instance Aeson.FromJSON PrintedField where
    parseJSON = Aeson.withObject "result" $ \o -> PrintedField <$> o Aeson..: "printed"

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

json :: Text -> Aeson.Value
json = maybe (error "test JSON") id . Aeson.decodeStrict . Text.encodeUtf8

{- | What the process writes to its standard output and error during an action.
It is written out after, since the test runner's own lines may be in it.
-}
capturingOutput :: IO a -> IO (a, BS.ByteString)
capturingOutput act = withSystemTempDirectory "lua-output" $ \dir -> do
    let path = dir </> "out"
    r <- redirected path stdout (redirected (path <> "err") stderr act)
    output <- (<>) <$> BS.readFile path <*> BS.readFile (path <> "err")
    BS.putStr output
    pure (r, output)
  where
    redirected path h inner =
        bracket (hFlush h >> hDuplicate h) (\saved -> hFlush h >> hDuplicateTo saved h >> hClose saved) $ \_ ->
            bracket (openFile path WriteMode) hClose $ \file -> hDuplicateTo file h >> inner

-- | The Lua tool's answer, as the model gets it.
call :: Text -> IO (Either Text Aeson.Value)
call = callWith (\_ _ -> pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"})

callWith :: ToolPortal -> Text -> IO (Either Text Aeson.Value)
callWith portal script = do
    box <- LuaToolbox.initializeToolbox silent desc >>= either assertFailure pure
    reg <- either assertFailure pure (registerLuaTool box)
    let ctx = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) portal
    result <- reg.innerTool.toolRun silent ctx (Aeson.object ["script" Aeson..= script])
    case result of
        LuaToolResult _ v -> pure (Right v)
        LuaToolError _ msg -> pure (Left msg)
        _ -> assertFailure "another kind of result"
  where
    desc =
        LuaToolboxDescription
            { luaToolboxName = "test"
            , luaToolboxDescription = "Test toolbox"
            , luaToolboxMaxMemoryMB = 64
            , luaToolboxMaxExecutionTimeSeconds = 1
            , luaToolboxMaxClientWaitSeconds = Nothing
            , luaToolboxAllowedTools = ["tool"]
            , luaToolboxAllowedHosts = []
            , luaToolboxHttpMode = Nothing
            , luaToolboxDeniedHosts = Nothing
            , luaToolboxActivation = Nothing
            , luaToolboxFileSandbox = Nothing
            }
