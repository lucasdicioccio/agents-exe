{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The real @agents-exe serve@ sent SIGHUP: it reads its agent files again
and goes on. The process is the test's own child, signalled by its id.
-}
module ReloadSignalTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (replicateM_, void)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import System.Directory (createDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (sigHUP, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, getProcessExitCode, proc, readCreateProcessWithExitCode, waitForProcess)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
    testGroup
        "agents-exe serve and SIGHUP"
        [ testCase "the configuration's agent files are read again; the server goes on" configTest
        , testCase "with --agent-file, those files and no others" namedTest
        , testCase "check says that an agent's sessions may be narrowed" checkTest
        ]

configTest :: Assertion
configTest = withProject $ \home project -> do
    writeAgent (project </> "agents" </> "one.json") "one" "first"
    Aeson.encodeFile (project </> "agents-exe.cfg.json") (Aeson.object ["agentsDirectories" .= ["agents" :: FilePath]])
    withServe home project [] $ \pid records -> do
        writeAgent (project </> "agents" </> "one.json") "one" "second"
        writeAgent (project </> "agents" </> "two.json") "two" "first"
        writeFile (project </> "agents" </> "bad.json") "{"
        signalProcess sigHUP pid
        [report] <- waitRecords records "agents.reloaded" 1
        (field "added" report, field "changed" report, field "failed" report) @?= (Aeson.toJSON ["two" :: Text], Aeson.toJSON ["one" :: Text], Aeson.Number 1)
        [failure] <- waitRecords records "agents.file_not_loaded" 1
        assertBool (show failure) (field "reason" failure /= Aeson.Null)
        -- many at once: no more than one reload after the one that runs
        removeFile (project </> "agents" </> "bad.json")
        removeFile (project </> "agents" </> "one.json")
        replicateM_ 20 (signalProcess sigHUP pid)
        reports <- waitRecords records "agents.reloaded" 2
        field "removed" (reports !! 1) @?= Aeson.toJSON ["one" :: Text]
        threadDelay 1_000_000
        total <- length <$> waitRecords records "agents.reloaded" 2
        assertBool ("20 signals made " <> show (total - 1) <> " reloads") (total < 15)
        -- a configuration that does not read changes nothing
        writeFile (project </> "agents-exe.cfg.json") "{"
        signalProcess sigHUP pid
        void $ waitRecords records "agents.not_reloaded" 1

namedTest :: Assertion
namedTest = withProject $ \home project -> do
    writeAgent (project </> "one.json") "one" "first"
    withServe home project ["--agent-file", "one.json"] $ \pid records -> do
        writeAgent (project </> "agents" </> "two.json") "two" "first"
        Aeson.encodeFile (project </> "agents-exe.cfg.json") (Aeson.object ["agentsDirectories" .= ["agents" :: FilePath]])
        writeAgent (project </> "one.json") "one" "second"
        signalProcess sigHUP pid
        [report] <- waitRecords records "agents.reloaded" 1
        (field "added" report, field "changed" report) @?= (Aeson.toJSON ([] :: [Text]), Aeson.toJSON ["one" :: Text])

checkTest :: Assertion
checkTest = withProject $ \home project -> do
    writeAgentWith (project </> "one.json") "one" "first" ["sessionNarrowing" .= True]
    writeAgent (project </> "two.json") "two" "first"
    environment <- isolated home
    (code, out, _) <- readCreateProcessWithExitCode (proc "agents-exe" ["--agent-file", "one.json", "--agent-file", "two.json", "check"]){cwd = Just project, env = Just environment} ""
    code @?= ExitSuccess
    filter (`notElem` ["", "\n"]) (lines out) @?= ["one: a (0 tools, a session may be narrowed)", "two: a (0 tools)"]

-------------------------------------------------------------------------------

withProject :: (FilePath -> FilePath -> Assertion) -> Assertion
withProject act = withSystemTempDirectory "agents-exe-hup" $ \tmp -> do
    let home = tmp </> "home"
        project = tmp </> "project"
    mapM_ createDirectory [home, project, project </> "agents"]
    act home project

isolated :: FilePath -> IO [(String, String)]
isolated home = Map.toList . Map.insert "HOME" home . Map.filterWithKey (\k _ -> take 4 k /= "XDG_") . Map.fromList <$> getEnvironment

-- | Serve on a Unix socket only; stopped with SIGTERM, which has to end it well.
withServe :: FilePath -> FilePath -> [String] -> (CPid -> IO [Aeson.Value] -> Assertion) -> Assertion
withServe home project args act = do
    environment <- isolated home
    let logFile = project </> "server.log"
        command h = (proc "agents-exe" (args <> ["serve", "--no-tcp", "--socket", "s.sock", "--db", "server.db", "--shutdown-grace", "1"])){cwd = Just project, env = Just environment, std_out = NoStream, std_err = UseHandle h, new_session = True}
        records = mapMaybe Aeson.decodeStrict . Char8.lines <$> Char8.readFile logFile
        start = withFile logFile WriteMode (createProcess . command) >>= \(_, _, _, ph) -> pure ph
        stop ph = do
            getPid ph >>= mapM_ (signalProcess sigTERM)
            waitForProcess ph
    bracket start (\ph -> getProcessExitCode ph >>= maybe (void (stop ph)) (const (pure ()))) $ \ph -> do
        pid <- getPid ph >>= maybe (assertFailure "the server did not start") pure
        void $ waitRecords records "server.started" 1
        act pid records
        getProcessExitCode ph >>= (@?= Nothing)
        stop ph >>= (@?= ExitSuccess)

-- | The log's records of a kind, once there are so many.
waitRecords :: IO [Aeson.Value] -> Text -> Int -> IO [Aeson.Value]
waitRecords records kind n = go (600 :: Int)
  where
    go left = do
        all' <- records
        let found = filter ((== Aeson.String kind) . field "kind") all'
        if length found >= n
            then pure found
            else if left == 0 then assertFailure ("no " <> show kind <> " in " <> show all') else threadDelay 50_000 >> go (left - 1)

field :: KeyMap.Key -> Aeson.Value -> Aeson.Value
field k = \case
    Aeson.Object o -> maybe Aeson.Null id (KeyMap.lookup k o)
    _ -> Aeson.Null

writeAgent :: FilePath -> Text -> Text -> IO ()
writeAgent file slug prompt = writeAgentWith file slug prompt []

writeAgentWith :: FilePath -> Text -> Text -> [(KeyMap.Key, Aeson.Value)] -> IO ()
writeAgentWith file slug prompt extra =
    Aeson.encodeFile file $
        Aeson.object
            [ "tag" .= ("OpenAIAgentDescription" :: Text)
            , "contents"
                .= Aeson.object
                    ( [ "slug" .= slug
                      , "apiKeyId" .= ("" :: Text)
                      , "flavor" .= ("OpenAIv1" :: Text)
                      , "modelUrl" .= ("http://127.0.0.1:1/v1" :: Text)
                      , "modelName" .= ("m" :: Text)
                      , "announce" .= ("a" :: Text)
                      , "systemPrompt" .= [prompt]
                      , "mcpServers" .= ([] :: [Text])
                      ]
                        <> extra
                    )
            ]
