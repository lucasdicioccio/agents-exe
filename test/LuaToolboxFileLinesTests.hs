{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @fs.search@ and @fs.read@ of a range of lines, in the Lua toolbox.
module LuaToolboxFileLinesTests (tests) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified HsLua as Lua
import Prod.Tracer (silent)
import System.Directory (createDirectoryIfMissing, createFileLink)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), FileSandboxConfig (..), FileSandboxSpec (..), LuaToolboxDescription (..))
import System.Agents.FileSandbox.Predicate (fromPathList)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerLuaTool)
import System.Agents.ToolSchema (ToolDescription (..))
import System.Agents.Tools.Context (ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import System.Agents.Tools.LuaToolbox.Modules.Fs (registerFsModule)
import System.Agents.Tools.LuaToolbox.Utils (luaToJsonValue)
import System.Agents.Tools.ToolFs (ToolFs, hostFs, localExecRunner, sandboxFs)

tests :: TestTree
tests =
    testGroup
        "LuaToolbox: lines of a file"
        [ testGroup "on the host" (cases hostFs)
        , -- the commands a session sandbox gets, run on this machine
          testGroup "through a session sandbox's commands" (cases (sandboxFs (localExecRunner "/")))
        , toolboxTests
        , descriptionTests
        ]

-- | A script's values, with DIR in it as the test's directory.
type Run = Text -> IO Aeson.Value

cases :: ToolFs -> [TestTree]
cases fs =
    [ test "read gives a range of lines, both ends included" $ \dir run -> do
        file dir "a.txt" "one\ntwo\nthree\nfour\n"
        run "return fs.read('DIR/a.txt', 2, 3)" >>= is "[\"two\\nthree\"]"
        run "return fs.read('DIR/a.txt', 2, 2)" >>= is "[\"two\"]"
        run "return fs.read('DIR/a.txt', '2', 2.0)" >>= is "[\"two\"]"
        run "return fs.read('DIR/a.txt', nil, 2)" >>= is "[\"one\\ntwo\"]"
    , test "read goes up to the end without a last line, or with one past it" $ \dir run -> do
        file dir "a.txt" "one\ntwo\nthree"
        file dir "b.txt" "one\n\n\n"
        run "return fs.read('DIR/a.txt', 2), fs.read('DIR/a.txt', 2, 99), fs.read('DIR/a.txt', 3, math.maxinteger)" >>= is "[\"two\\nthree\",\"two\\nthree\",\"three\"]"
        run "return fs.read('DIR/b.txt', 2), fs.read('DIR/b.txt', 3, 3)" >>= is "[\"\\n\",\"\"]"
    , test "read without a range gives the file as it is" $ \dir run -> do
        file dir "a.txt" "one\r\ntwo\n"
        run "return fs.read('DIR/a.txt'), fs.read('DIR/a.txt', nil, nil), fs.read('DIR/a.txt', 1, 1)" >>= is "[\"one\\r\\ntwo\\n\",\"one\\r\\ntwo\\n\",\"one\\r\"]"
    , test "read says what is wrong with a range" $ \dir run -> do
        file dir "a.txt" "one\ntwo\n"
        file dir "empty.txt" ""
        forM_
            [ ("'DIR/a.txt', 3", "line 3 is past the end of DIR/a.txt, which has 2 lines")
            , ("'DIR/empty.txt', 1, 5", "line 1 is past the end of DIR/empty.txt, which has 0 lines")
            , ("'DIR/a.txt', 2, 1", "fs.read(path, first, last): last (1) is before first (2)")
            , ("'DIR/a.txt', 0", "fs.read(path, first, last): first must be a line number, from 1, not 0")
            , ("'DIR/a.txt', 1, -1", "fs.read(path, first, last): last must be a line number, from 1, not -1")
            , ("'DIR/a.txt', '1-2'", "fs.read(path, first, last): first must be a line number, from 1, not '1-2'")
            , ("'DIR/a.txt', 1.5", "fs.read(path, first, last): first must be a line number, from 1, not '1.5'")
            , ("'DIR/a.txt', {}", "fs.read(path, first, last): first must be a line number, from 1, not a table")
            , ("'DIR/none.txt', 1", "no such file or directory: DIR/none.txt")
            , ("'DIR/none.txt'", "no such file or directory: DIR/none.txt")
            , ("'DIR', 1", "a directory, not a file: DIR")
            ]
            $ \(args, message) -> fails dir run ("fs.read(" <> args <> ")") message
    , test "search gives the lines that contain the text, with their numbers" $ \dir run -> do
        file dir "a.txt" "ttl = 1\nmax = 2\nold_ttl = 3"
        run "return fs.search('DIR/a.txt', 'ttl')" >>= is "[[{\"line\":1,\"text\":\"ttl = 1\"},{\"line\":3,\"text\":\"old_ttl = 3\"}]]"
        run "return #fs.search('DIR/a.txt', 'TTL'), #fs.search('DIR/a.txt', 2)" >>= is "[0,1]"
    , test "search gives the lines around when asked" $ \dir run -> do
        file dir "a.txt" "1\n2\nx\n4\n5\n"
        run "return fs.search('DIR/a.txt', 'x', 1)" >>= is "[[{\"line\":3,\"text\":\"x\",\"around\":\"2\\nx\\n4\"}]]"
        run "return fs.search('DIR/a.txt', 'x', 9)[1].around, fs.search('DIR/a.txt', '1', 1)[1].around, fs.search('DIR/a.txt', '5', 0)[1].around" >>= is "[\"1\\n2\\nx\\n4\\n5\",\"1\\n2\",\"5\"]"
    , test "search takes exact text, and says so after a pattern that finds nothing" $ \dir run -> do
        file dir "a.txt" "a.b\naxb\nrate 5%d\n"
        run "return fs.search('DIR/a.txt', 'a.b')" >>= is "[[{\"line\":1,\"text\":\"a.b\"}]]"
        run "return fs.search('DIR/a.txt', '5%d')" >>= is "[[{\"line\":3,\"text\":\"rate 5%d\"}]]"
        run "return fs.search('DIR/a.txt', 'nothing')" >>= is "[[]]"
        run "local hits, note = fs.search('DIR/a.txt', 'rate%s+') return #hits, note" >>= is "[0,\"no line contains this exact text: fs.search takes no patterns. Search for a word of the line, then use string.match on each text\"]"
    , test "search gives the file's own bytes" $ \dir run -> do
        BS.writeFile (dir </> "latin1.txt") (BS.pack [0x63, 0x61, 0x66, 0xe9, 0x0d, 0x0a])
        run "local hit = fs.search('DIR/latin1.txt', string.char(0xe9))[1] return #hit.text, string.byte(hit.text, 4)" >>= is "[5,233]"
    , test "search says what is wrong with its arguments" $ \dir run -> do
        file dir "a.txt" "one\n"
        BS.writeFile (dir </> "a.bin") (BS.pack [97, 0, 97])
        forM_
            [ ("'DIR/a.txt', ''", "fs.search(path, text, around): the text to search for must not be empty")
            , ("'DIR/a.txt'", "fs.search(path, text, around): text must be a string")
            , ("'DIR/a.txt', {'one'}", "fs.search(path, text, around): text must be a string")
            , ("'DIR/a.txt', 'one\\n'", "fs.search(path, text, around): the text must be part of one line, without a line break")
            , ("'DIR/a.txt', 'one', -1", "fs.search(path, text, around): around must be a number of lines, 0 to 100, not -1")
            , ("'DIR/a.txt', 'one', {}", "fs.search(path, text, around): around must be a number of lines, 0 to 100, not a table")
            , ("'DIR/none.txt', 'one'", "no such file or directory: DIR/none.txt")
            , ("'DIR/a.bin', 'a'", "not a text file: DIR/a.bin")
            ]
            $ \(args, message) -> fails dir run ("fs.search(" <> args <> ")") message
    , test "search reads the files under a directory, but hidden and binary ones" $ \dir run -> do
        file dir "src/b.txt" "no\nyes b\n"
        file dir "src/a/c.txt" "yes c\n"
        file dir "src/.hidden" "yes hidden\n"
        BS.writeFile (dir </> "src/d.bin") "yes\0"
        run "return fs.search('DIR/src', 'yes')" >>= isIn dir "[[{\"path\":\"DIR/src/a/c.txt\",\"line\":1,\"text\":\"yes c\"},{\"path\":\"DIR/src/b.txt\",\"line\":2,\"text\":\"yes b\"}]]"
        run "return fs.search('DIR/src', 'yes', 1)[2].around" >>= is "[\"no\\nyes b\"]"
    , test "search leaves out what git ignores, and says so when it finds nothing" $ \dir run -> do
        callProcess "git" ["init", "-q", dir]
        file dir ".gitignore" "*.log\n"
        file dir "a.log" "yes\n"
        file dir "a.txt" "no\n"
        run "local hits, note = fs.search('DIR', 'yes') return #hits, note" >>= is "[0,\"1 path(s) ignored by git, or build output, were not searched: give such a path to search it\"]"
        run "return #fs.search('DIR/a.log', 'yes'), select('#', fs.search('DIR', 'no'))" >>= is "[1,1]"
    , testCase "nothing outside the file sandbox is read" $
        withSystemTempDirectory "lua-lines" $ \top -> do
            file top "in/a.txt" "yes\n"
            file top "out/secret.txt" "yes secret\n"
            createFileLink (top </> "out/secret.txt") (top </> "in/link.txt")
            let run = runWith fs (sandbox (top </> "in")) top
            run "return fs.read('DIR/out/secret.txt', 1, 1)" >>= isIn top "[null,\"PathNotAllowed \\\"DIR/out/secret.txt\\\"\"]"
            run "return fs.search('DIR/out', 'yes')" >>= isIn top "[null,\"PathNotAllowed \\\"DIR/out\\\"\"]"
            run "return fs.search('DIR/in/link.txt', 'yes')" >>= isIn top "[null,\"PathNotAllowed \\\"DIR/in/link.txt\\\"\"]"
            run "return fs.search('DIR/in/../out/secret.txt', 'yes')" >>= isIn top "[null,\"PathNotAllowed \\\"DIR/in/../out/secret.txt\\\"\"]"
            run "return fs.search('DIR/in', 'yes')" >>= isIn top "[[{\"path\":\"DIR/in/a.txt\",\"line\":1,\"text\":\"yes\"}]]"
            run "local hits, note = fs.search('DIR/in', 'secret') return #hits, note" >>= is "[0,\"1 file(s) were not searched: too large, or outside the file sandbox\"]"
    , testCase "a file over the sandbox's size limit is refused, with both sizes" $
        withSystemTempDirectory "lua-lines" $ \dir -> do
            file dir "big.txt" (BS8.replicate 30 'x')
            file dir "small.txt" "x\n"
            let run = runWith fs (sandbox dir){fsbMaxFileSize = Just 10} dir
            forM_ ["fs.read('DIR/big.txt')", "fs.read('DIR/big.txt', 1, 1)", "fs.search('DIR/big.txt', 'x')"] $ \call ->
                fails dir run call "DIR/big.txt is too large to read: 30 bytes, the limit is 10"
            run "return #fs.search('DIR', 'x')" >>= is "[1]"
    ]
  where
    test name act = testCase name $ withSystemTempDirectory "lua-lines" $ \dir -> act dir (runWith fs (sandbox dir) dir)

toolboxTests :: TestTree
toolboxTests =
    testGroup
        "in the toolbox"
        [ testCase "a line of a file larger than the script's memory can be found and read" $
            withSystemTempDirectory "lua-lines" $ \dir -> do
                let line n = BS8.pack ("option_" <> show (n :: Int) <> " = " <> replicate 90 'x' <> "\n")
                BS.writeFile (dir </> "big.txt") (BS.concat (map line [1 .. 200000] <> ["needle\n"]))
                runBox dir "return fs.search('DIR/big.txt', 'needle')" >>= either (assertFailure . show) (is "[[{\"line\":200001,\"text\":\"needle\"}]]")
                runBox dir "return fs.read('DIR/big.txt', 200001)" >>= either (assertFailure . show) (is "[\"needle\"]")
                -- every line: more than the script may hold
                runBox dir "return #fs.search('DIR/big.txt', 'option')" >>= either (const (pure ())) (assertFailure . ("expected a failure, got " <>) . show)
        ]

descriptionTests :: TestTree
descriptionTests =
    testCase "the description shows the search, also next to a tool call, and its example runs" $
        withSystemTempDirectory "lua-lines" $ \dir ->
            forM_ [[], ["bash_quote"]] $ \tools -> do
                box <- mkBox dir tools
                txt <- either assertFailure (pure . toolDescriptionText . declareTool) (registerLuaTool box)
                let examples = drop 1 (Text.splitOn "\n\nEXAMPLE SCRIPT:\n" txt)
                length examples @?= 1 + length tools
                -- the example of a tool call comes first
                map ("tools.call('bash_quote'" `Text.isInfixOf`) examples @?= map (const True) tools <> [False]
                file dir "server.ini" "a = 1\ntimeout = 5\n"
                case reverse examples of
                    fileExample : _ ->
                        runBox dir (Text.replace "'server.ini'" "'DIR/server.ini'" fileExample)
                            >>= either (assertFailure . show) (is "[[{\"line\":2,\"text\":\"timeout = 5\",\"around\":\"a = 1\\ntimeout = 5\"}]]")
                    [] -> assertFailure "no example"

sandbox :: FilePath -> FileSandboxConfig
sandbox dir = FileSandboxConfig{fsbPredicate = fromPathList [dir], fsbMaxFileSize = Nothing, fsbName = Nothing}

file :: FilePath -> FilePath -> BS.ByteString -> IO ()
file dir name content = createDirectoryIfMissing True (takeDirectory (dir </> name)) >> BS.writeFile (dir </> name) content

is :: LBS.ByteString -> Aeson.Value -> Assertion
is expected got = Just got @?= Aeson.decode expected

isIn :: FilePath -> LBS.ByteString -> Aeson.Value -> Assertion
isIn dir expected = is (LBS.fromStrict (BS8.pack (inDir dir (BS8.unpack (LBS.toStrict expected)))))
  where
    inDir d = Text.unpack . Text.replace "DIR" (Text.pack d) . Text.pack

-- | A call gives @nil@ and this message.
fails :: FilePath -> Run -> Text -> Text -> Assertion
fails dir run call message =
    run ("return " <> call) >>= (@?= Aeson.toJSON [Aeson.Null, Aeson.String (Text.replace "DIR" (Text.pack dir) message)])

-- | Runs a script with only the fs module, on the given filesystem.
runWith :: ToolFs -> FileSandboxConfig -> FilePath -> Run
runWith fs config dir script =
    bracket Lua.newstate Lua.close $ \lstate -> do
        Lua.runWith lstate Lua.openlibs :: IO ()
        registerFsModule silent fs lstate config
        Lua.runWith lstate $ do
            status <- Lua.dostring (BS8.pack (Text.unpack ("return (function(...) return {n = select('#', ...), ...} end)((function() " <> Text.replace "DIR" (Text.pack dir) script <> "\nend)())")))
            if status /= Lua.OK
                then Lua.throwErrorAsException
                else do
                    -- the values with the nils among them, as the toolbox gives them
                    _ <- Lua.getfield (Lua.nthTop 1) "n"
                    count <- maybe 0 (\(Lua.Integer n) -> fromIntegral n) <$> Lua.tointeger (Lua.nthTop 1)
                    Lua.pop 1
                    vals <- mapM (\i -> Lua.rawgeti (Lua.nthTop 1) i >> luaToJsonValue) [1 .. count]
                    pure (Aeson.toJSON vals)

mkBox :: FilePath -> [Text] -> IO LuaToolbox.Toolbox
mkBox dir tools =
    LuaToolbox.initializeToolbox
        silent
        LuaToolboxDescription
            { luaToolboxName = "test"
            , luaToolboxDescription = "Test toolbox"
            , luaToolboxMaxMemoryMB = 8
            , luaToolboxMaxExecutionTimeSeconds = 20
            , luaToolboxMaxClientWaitSeconds = Nothing
            , luaToolboxAllowedTools = tools
            , luaToolboxAllowedHosts = []
            , luaToolboxHttpMode = Nothing
            , luaToolboxDeniedHosts = Nothing
            , luaToolboxActivation = Nothing
            , luaToolboxFileSandbox = Just (InlineFileSandbox (sandbox dir))
            }
        >>= either (assertFailure . ("init: " <>)) pure

runBox :: FilePath -> Text -> IO (Either Text Aeson.Value)
runBox dir script = do
    box <- mkBox dir []
    let portal :: ToolPortal
        portal _ _ = pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"}
        ctx = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) portal
    either (Left . Text.pack . show) (Right . Aeson.toJSON . (.resultValues))
        <$> LuaToolbox.executeScriptWithPortal silent box (Text.replace "DIR" (Text.pack dir) script) ctx portal
