{-# LANGUAGE OverloadedStrings #-}

{- | @agents-exe init@, run as the real binary: whether it refuses depends on
what @main@ does before the command itself runs.
-}
module InitCommandTests (tests) where

import qualified Data.Aeson as Aeson
import Data.List (isInfixOf)
import qualified Data.Map as Map
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

import System.Agents.CLI.Initialize (missingAgentFileMessage)

tests :: TestTree
tests =
    testGroup
        "agents-exe init"
        [ testCase "new installation, no --agent-file: refuses and writes nothing" $
            withInstallation $ \home project -> do
                assertRefuses home project ["init"]
                listDirectory home >>= (@?= [])
                listDirectory project >>= (@?= [])
        , testCase "the default agents directory does not name an agent to write" $
            withInstallation $ \home project -> do
                _ <- agentsExe home project ["paths"]
                exampleAgents <- listDirectory (home </> ".config/agents-exe/default")
                assertBool "example agents exist" (not (null exampleAgents))
                assertRefuses home project ["init"]
                listDirectory project >>= (@?= [])
        , testCase "agents-exe.cfg.json that names no agent: refuses and writes nothing" $
            withInstallation $ \home project -> do
                writeConfig project []
                assertRefuses home project ["init"]
                listDirectory home >>= (@?= [])
                listDirectory project >>= (@?= ["agents-exe.cfg.json"])
        , testCase "the message shows the command to run" $
            assertBool missingAgentFileMessage $
                "agents-exe init --agent-file agent.json" `isInfixOf` missingAgentFileMessage
        , testCase "--agent-file: writes the agent, which check accepts" $
            withInstallation $ \home project -> do
                (code, out0, err) <- agentsExe home project ["init", "--agent-file", "agent.json"]
                code @?= ExitSuccess
                -- The config directory made at first start is told on stderr.
                assertBool err ("Created API keys template at: " `isInfixOf` err)
                assertBool out0 (not ("Created " `isInfixOf` out0))
                doesFileExist (project </> "agent.json") >>= assertBool "agent.json"
                doesDirectoryExist (project </> "tools") >>= assertBool "tools"
                (checked, out, err') <- agentsExe home project ["check", "--agent-file", "agent.json"]
                assertBool (out <> err') (checked == ExitSuccess)
        , testCase "agents-exe.cfg.json names the agent: written, then left as it is" $
            withInstallation $ \home project -> do
                writeConfig project ["mine.json"]
                (code, _, _) <- agentsExe home project ["init"]
                code @?= ExitSuccess
                doesFileExist (project </> "mine.json") >>= assertBool "mine.json"
                writeFile (project </> "mine.json") "edited"
                (again, out, _) <- agentsExe home project ["init"]
                again @?= ExitSuccess
                assertBool out ("AgentFilePreExists" `isInfixOf` out)
                readFile (project </> "mine.json") >>= (@?= "edited")
        ]

-- | An empty home and an empty project directory.
withInstallation :: (FilePath -> FilePath -> Assertion) -> Assertion
withInstallation act =
    withSystemTempDirectory "agents-exe-init" $ \tmp -> do
        let home = tmp </> "home"
            project = tmp </> "project"
        mapM_ createDirectory [home, project]
        act home project

writeConfig :: FilePath -> [FilePath] -> IO ()
writeConfig project files =
    Aeson.encodeFile (project </> "agents-exe.cfg.json") $ Aeson.object ["agentsFiles" Aeson..= files]

assertRefuses :: FilePath -> FilePath -> [String] -> Assertion
assertRefuses home project args =
    agentsExe home project args >>= (@?= (ExitFailure 1, "", missingAgentFileMessage))

-- | Run the binary with this home (never the user's) in this directory.
agentsExe :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
agentsExe home project args = do
    environment <- getEnvironment
    let isolated =
            Map.toList $
                Map.union
                    (Map.fromList [("HOME", home), ("EDITOR", "true")])
                    (Map.filterWithKey (\k _ -> take 4 k /= "XDG_") (Map.fromList environment))
    readCreateProcessWithExitCode (proc "agents-exe" args){cwd = Just project, env = Just isolated} ""
