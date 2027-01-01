{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The key an agent's @apiKeyId@ names, against the API keys file: a name the
file does not hold is an error when the agent loads (@check@'s exit code, the
start of a host), while an empty name, or no keys file at all, is an agent
without a key.
-}
module ApiKeysTests (tests) where

import Control.Exception (displayException, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..), silent)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentTree (TreeTrace (..))
import System.Agents.ApiKeys
import System.Agents.CLI.Check (CheckOptions (..), ToolsOutputMode (..), handleCheck)
import qualified System.Agents.CLI.Check as Check
import System.Agents.FileLoader (standardLibraries)
import System.Agents.Host (HostConfig (..), HostError (..), defaultHostConfig, hostFileAgents, withHost)
import qualified System.Agents.LLMs.OpenAI as OpenAI

tests :: TestTree
tests =
    testGroup
        "API keys an agent names"
        [ testCase "an absent file is no keys file; an empty one holds no keys" readKeysTest
        , testCase "an unreadable keys file is an error that does not quote it" malformedKeysTest
        , testCase "check: exits 1 for a missing key, 0 for an empty one or no keys file" checkMissingKeyTest
        , testCase "check: a broken agent exits 1 and does not stop the next ones" checkGoesOnTest
        , testCase "host: a missing key refuses the start, naming the agent and the key" hostMissingKeyTest
        , testCase "host: a helper's missing key refuses the start" hostHelperTest
        , testCase "host: a key only an owner has does not refuse the start" hostOwnerKeyTest
        ]

readKeysTest :: Assertion
readKeysTest = inTemp $ \dir -> do
    readOpenApiKeysFile (dir </> "absent.json") >>= \case
        NoApiKeysFile -> pure ()
        ApiKeysFile _ -> assertFailure "expected no keys file"
    writeFile (dir </> "empty.json") ""
    keys <- readOpenApiKeysFile (dir </> "empty.json")
    either id (const "found") (lookupApiKey keys "k") @?= "k"
    fmap (fmap OpenAI.revealApiKey) (lookupApiKey keys "") @?= Right Nothing
    fmap (fmap OpenAI.revealApiKey) (lookupApiKey NoApiKeysFile "k") @?= Right Nothing
    good <- readOpenApiKeysFile =<< keysFile dir
    fmap (fmap OpenAI.revealApiKey) (lookupApiKey good "present") @?= Right (Just "sk-secret")

malformedKeysTest :: Assertion
malformedKeysTest = inTemp $ \dir -> do
    let file = dir </> "bad.json"
    writeFile file "{\"keys\": [{\"id\": \"k\", \"value\": sk-secret}]}"
    try (readOpenApiKeysFile file) >>= \case
        Right _ -> assertFailure "expected an error"
        Left (e :: ApiKeysFileError) -> do
            assertBool "names the file" (file `isInfixOf` displayException e)
            assertBool "shows no key" (not ("sk-" `isInfixOf` displayException e))

checkMissingKeyTest :: Assertion
checkMissingKeyTest = inTemp $ \dir -> do
    keys <- keysFile dir
    named <- agentFile dir "named" "present" []
    missing <- agentFile dir "missing" "absent" []
    keyless <- agentFile dir "keyless" "" []
    check silent keys [named, keyless] >>= (@?= ExitSuccess)
    check silent keys [missing] >>= (@?= ExitFailure 1)
    check silent (dir </> "no-such-file.json") [missing] >>= (@?= ExitSuccess)

checkGoesOnTest :: Assertion
checkGoesOnTest = inTemp $ \dir -> do
    keys <- keysFile dir
    let broken = dir </> "broken.json"
    writeFile broken "{"
    missing <- agentFile dir "missing" "absent" []
    good <- agentFile dir "good" "present" []
    loaded <- newIORef []
    let tracer = Tracer $ \case
            Check.AgentTreeTrace (DataLoadingTrace t) -> modifyIORef' loaded (<> [show t])
            _ -> pure ()
    check tracer keys [broken, dir </> "no-such-agent.json", missing, good] >>= (@?= ExitFailure 1)
    traces <- readIORef loaded
    assertBool ("the last file was loaded too, got " <> show traces) (any ("good.json" `isInfixOf`) traces)

hostMissingKeyTest :: Assertion
hostMissingKeyTest = inTemp $ \dir -> do
    keys <- keysFile dir
    missing <- agentFile dir "missing" "absent" []
    keyless <- agentFile dir "keyless" "" []
    start dir (Just keys) id missing >>= \case
        Left e@(AgentLoadFailed file _) -> do
            assertBool file ("missing.json" `isSuffixOf` file)
            assertBool (displayException e) ("'missing'" `isInfixOf` displayException e && "'absent'" `isInfixOf` displayException e)
        other -> assertFailure ("expected AgentLoadFailed, got " <> show other)
    started ["keyless"] =<< start dir (Just keys) id keyless
    started ["missing"] =<< start dir Nothing id missing

hostHelperTest :: Assertion
hostHelperTest = inTemp $ \dir -> do
    keys <- keysFile dir
    _ <- agentFile dir "helper" "absent" []
    lead <- agentFile dir "lead" "present" ["helper"]
    start dir (Just keys) id lead >>= \case
        Left e@(AgentLoadFailed _ _) -> assertBool (displayException e) ("'helper'" `isInfixOf` displayException e)
        other -> assertFailure ("expected AgentLoadFailed, got " <> show other)

hostOwnerKeyTest :: Assertion
hostOwnerKeyTest = inTemp $ \dir -> do
    keys <- keysFile dir
    let ownerKeys = dir </> "alice.json"
    writeFile ownerKeys "{\"keys\": [{\"id\": \"alices\", \"value\": \"sk-alice\"}]}"
    agent <- agentFile dir "agent" "alices" []
    started ["agent"] =<< start dir (Just keys) (\c -> c{hcOwnerApiKeysFiles = [("alice", ownerKeys)]}) agent

-------------------------------------------------------------------------------

inTemp :: (FilePath -> IO a) -> IO a
inTemp = withSystemTempDirectory "api-keys"

-- | A keys file holding the key @present@.
keysFile :: FilePath -> IO FilePath
keysFile dir = do
    let file = dir </> "keys.json"
    writeFile file "{\"keys\": [{\"id\": \"present\", \"value\": \"sk-secret\"}]}"
    pure file

-- | An agent file: its slug, its @apiKeyId@, and the helpers it names (in the same directory).
agentFile :: FilePath -> String -> String -> [String] -> IO FilePath
agentFile dir slug keyId helpers = do
    let file = dir </> (slug <> ".json")
        refs = [Text.pack ("{\"slug\": " <> show h <> ", \"path\": " <> show (h <> ".json") <> "}") | h <- helpers]
    writeFile file $
        concat
            [ "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {\"slug\": " <> show slug
            , ", \"apiKeyId\": " <> show keyId
            , ", \"flavor\": \"OpenAIv1\", \"modelUrl\": \"http://127.0.0.1:1/v1\", \"modelName\": \"m\", \"announce\": \"a\", \"systemPrompt\": [\"s\"], \"mcpServers\": []"
            , ", \"extraAgents\": [" <> Text.unpack (Text.intercalate "," refs) <> "]}}"
            ]
    pure file

check :: Tracer IO Check.Trace -> FilePath -> [FilePath] -> IO ExitCode
check tracer keys files =
    either id (const ExitSuccess)
        <$> try (handleCheck tracer (CheckOptions ToolsNone False False False) keys mempty standardLibraries files)

-- | The slugs of a host started with this agent, or why it did not start.
start :: FilePath -> Maybe FilePath -> (HostConfig -> HostConfig) -> FilePath -> IO (Either HostError [Text.Text])
start dir keys adjust file =
    try (withHost (adjust (defaultHostConfig [file] keys (dir </> "host.db"))) silent (fmap Map.keys . hostFileAgents))

started :: [Text.Text] -> Either HostError [Text.Text] -> Assertion
started slugs = either (assertFailure . displayException) (@?= slugs)
