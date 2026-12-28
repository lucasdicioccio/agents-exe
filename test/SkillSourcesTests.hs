{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

{- | Where skills come from and which are on at first: git repositories
("System.Agents.Tools.Skills.Git") and @autoEnableSkills@. The repositories
are local ones, made by the tests.
-}
module SkillSourcesTests (tests) where

import Control.Concurrent.Async (replicateConcurrently)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.UUID (nil)
import qualified Network.Socket as Net
import Prod.Tracer (Tracer (..), silent)
import System.Directory
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentFactory (defaultAgentDeps)
import System.Agents.AgentTree (LoadAgentResult (..), OSAgentNode (..), OSAgentTree (..), Props (..), formatLoadingErrors, withAgentTree)
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.ApiKeys (LoadedApiKeys (..))
import System.Agents.Base (ConversationId (..))
import System.Agents.Combinators.ProgressiveDisclosure (discloseTools, visibleTools)
import System.Agents.FileLoader (standardLibraries)
import System.Agents.Session.Types (LlmResponse (..), LlmToolCall (..), LlmTurnContent (..), Session (..), SessionId (..), Turn (..), TurnId (..))
import System.Agents.SessionStore (SessionCatalog (..))
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.Activation (Activation (..))
import System.Agents.Tools.Base (CallResult (..), toolRun)
import System.Agents.Tools.Context (mkMinimalContext)
import System.Agents.Tools.Skills.Git
import System.Agents.Tools.Skills.Source
import System.Agents.Tools.Skills.Toolbox (skillToToolRegistrations)
import System.Agents.Tools.Skills.Types

tests :: TestTree
tests = testGroup "Skill sources and autoEnableSkills" [gitTests, addressTests, autoEnableTests]

-------------------------------------------------------------------------------
-- Git repositories
-------------------------------------------------------------------------------

gitTests :: TestTree
gitTests =
    testGroup
        "git source"
        [ testCase "a skill loads and its script runs, from files that stay" $ withRepo $ \f -> do
            store <- expectRight =<< load f (source f Nothing)
            names store @?= ["greeter"]
            runHello store >>= (@?= "hello bob, one\n")
            -- by the commit, without .git, and nothing half-done next to it
            commit <- head' . lines <$> readProcess "git" ["-C", f.repo, "rev-parse", "HEAD"] ""
            [cached] <- listDirectory f.settings.gitCacheDir
            entries <- listDirectory (f.settings.gitCacheDir </> cached)
            sort entries @?= sort [commit, "current"]
            doesPathExist (f.settings.gitCacheDir </> cached </> commit </> ".git") >>= (@?= False)
        , testCase "a new commit is loaded, and the files of the earlier one still work" $ withRepo $ \f -> do
            first <- expectRight =<< load f (source f Nothing)
            writeSkill (f.repo </> "pack" </> "greeter") "two"
            commitAll f.repo
            second <- expectRight =<< load f (source f Nothing)
            runHello second >>= (@?= "hello bob, two\n")
            runHello first >>= (@?= "hello bob, one\n")
        , testCase "out of reach: the last commit is used, with a warning; an error the first time" $ withRepo $ \f -> do
            _ <- expectRight =<< load f (source f Nothing)
            renameDirectory f.repo (f.repo <> "-gone")
            warnings <- newIORef []
            store <- expectRight =<< loadSkillsFromSourceWith f.settings (Tracer (\t -> modifyIORef' warnings (mapMaybe traceWarning [t] <>))) (source f Nothing)
            runHello store >>= (@?= "hello bob, one\n")
            readIORef warnings >>= \case
                [w] -> forM_ ["cannot reach git repository", "from an earlier load"] $ \part -> assertBool (Text.unpack w) (part `Text.isInfixOf` w)
                ws -> assertFailure ("expected one warning, got " <> show ws)
            load f{settings = f.settings{gitCacheDir = f.settings.gitCacheDir <> "-other"}} (source f Nothing) >>= expectLeft "cannot reach git repository"
        , testCase "subdir selects a directory, and cannot leave the repository" $ withRepo $ \f -> do
            writeSkill (f.repo </> "other" </> "second") "x"
            commitAll f.repo
            names <$> (expectRight =<< load f (source f Nothing)) >>= (@?= ["greeter", "second"])
            names <$> (expectRight =<< load f (source f (Just "pack"))) >>= (@?= ["greeter"])
            load f (source f (Just "nowhere")) >>= expectLeft "there is no directory \"nowhere\""
            forM_ ["..", "pack/../../..", "/etc"] $ \subdir ->
                load f (source f (Just subdir)) >>= expectLeft "a path inside the repository"
        , testCase "a symbolic link out of the repository is refused, one inside is followed once" $ withRepo $ \f -> do
            createFileLink "greeter" (f.repo </> "pack" </> "again")
            createFileLink "." (f.repo </> "pack" </> "loop")
            createFileLink ".." (f.repo </> "pack" </> "loop2")
            commitAll f.repo
            names <$> (expectRight =<< load f (source f Nothing)) >>= (@?= ["greeter"])
            createFileLink "../../.." (f.repo </> "pack" </> "out")
            commitAll f.repo
            load f (source f Nothing) >>= expectLeft "its symbolic link pack/out leads outside the repository"
        , testCase "a file that is not executable is no script, and does not stop the load" $ withRepo $ \f -> do
            writeFile (f.repo </> "pack" </> "greeter" </> "scripts" </> "helper.py") "x = 1\n"
            commitAll f.repo
            store <- expectRight =<< load f (source f Nothing)
            map (length . skillScripts) (allSkills store) @?= [1]
        , testCase "a repository without a commit" $ withSystemTempDirectory "skill-git" $ \dir -> do
            callProcess "git" ["init", "-q", dir </> "empty"]
            loadSkillsFromSourceWith (testSettings dir) silent (SkillGitRepo (Text.pack (dir </> "empty")) Nothing) >>= expectLeft "has no commit"
        , testCase "eight loads at once" $ withRepo $ \f -> do
            stores <- mapM expectRight =<< replicateConcurrently 8 (load f (source f Nothing))
            forM_ stores $ \store -> runHello store >>= (@?= "hello bob, one\n")
        , testCase "a server that never answers is given up on" $ withSystemTempDirectory "skill-git" $ \dir ->
            bracket (Net.socket Net.AF_INET Net.Stream Net.defaultProtocol) Net.close $ \sock -> do
                Net.bind sock (Net.SockAddrInet 0 (Net.tupleToHostAddress (127, 0, 0, 1)))
                Net.listen sock 5
                port <- Net.socketPort sock
                loadSkillsFromSourceWith (testSettings dir){gitAskSeconds = 1} silent (SkillGitRepo ("https://me:s3cret@127.0.0.1:" <> Text.pack (show port) <> "/x") Nothing) >>= \case
                    Right _ -> assertFailure "loaded from a server that does not answer"
                    Left err -> do
                        assertBool (Text.unpack err) ("took more than 1 seconds" `Text.isInfixOf` err)
                        assertBool (Text.unpack err) (not ("s3cret" `Text.isInfixOf` err))
        ]

head' :: [String] -> String
head' = concat . take 1

data Fixture = Fixture {repo :: FilePath, settings :: GitSettings}

testSettings :: FilePath -> GitSettings
testSettings dir = GitSettings{gitCacheDir = dir </> "cache", gitAskSeconds = 30, gitCloneSeconds = 60}

withRepo :: (Fixture -> IO a) -> IO a
withRepo act = withSystemTempDirectory "skill-git" $ \dir -> do
    let repoDir = dir </> "repo"
    writeSkill (repoDir </> "pack" </> "greeter") "one"
    callProcess "git" ["init", "-q", repoDir]
    commitAll repoDir
    act (Fixture repoDir (testSettings dir))

commitAll :: FilePath -> IO ()
commitAll dir = do
    callProcess "git" ["-C", dir, "add", "-A"]
    callProcess "git" ["-C", dir, "-c", "user.name=t", "-c", "user.email=t@example.invalid", "-c", "commit.gpgsign=false", "-c", "core.hooksPath=/dev/null", "commit", "-q", "-m", "x"]

-- | A skill named as its directory, with one script that says hello.
writeSkill :: FilePath -> String -> IO ()
writeSkill dir version = do
    createDirectoryIfMissing True (dir </> "scripts")
    writeFile (dir </> "SKILL.md") ("---\nname: " <> reverse (takeWhile (/= '/') (reverse dir)) <> "\ndescription: Says hello\n---\nUse hello.\n")
    let script = dir </> "scripts" </> "hello.sh"
    -- written anew under another name: an earlier one may be running
    writeFile (script <> ".new") $
        unlines
            [ "#!/bin/sh"
            , "if [ \"$1\" = describe ]; then"
            , "  echo '{\"slug\":\"hello\",\"description\":\"hello\",\"args\":[{\"name\":\"who\",\"description\":\"who\",\"type\":\"string\",\"backing_type\":\"string\",\"arity\":\"single\",\"mode\":\"positional\"}]}'"
            , "else echo \"hello $2, " <> version <> "\"; fi"
            ]
    setPermissions (script <> ".new") . setOwnerExecutable True =<< getPermissions (script <> ".new")
    renameFile (script <> ".new") script

source :: Fixture -> Maybe Subdirectory -> SkillSource
source f = SkillGitRepo (Text.pack f.repo)

load :: Fixture -> SkillSource -> IO (Either Text SkillsStore)
load f = loadSkillsFromSourceWith f.settings silent

names :: SkillsStore -> [Text]
names = map (skillNameToText . smName . skillMetadata) . allSkills

runHello :: SkillsStore -> IO Text
runHello store = do
    regs <- pure [r | r <- concatMap skillToToolRegistrations (allSkills store), nameOf r == "skill_greeter_hello"]
    case regs of
        [reg] ->
            toolRun reg.innerTool silent (mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> error "portal not used")) (Aeson.object ["who" Aeson..= ("bob" :: Text)]) >>= \case
                BlobToolSuccess _ out _ -> pure (Text.decodeUtf8 out)
                _ -> assertFailure "expected a blob"
        _ -> assertFailure "expected one script tool"

expectRight :: Either Text a -> IO a
expectRight = either (assertFailure . Text.unpack) pure

expectLeft :: Text -> Either Text a -> IO ()
expectLeft part = \case
    Right _ -> assertFailure ("expected an error with: " <> Text.unpack part)
    Left err -> assertBool (Text.unpack err) (part `Text.isInfixOf` err)

-------------------------------------------------------------------------------
-- Addresses
-------------------------------------------------------------------------------

addressTests :: TestTree
addressTests =
    testGroup
        "git address"
        [ testCase "accepted" $
            forM_ ["https://example.com/a.git", "ssh://git@example.com/a", "git@example.com:org/a.git", "file:///srv/a", "/srv/a", "git@[::1]:a"] $ \url ->
                checkAddress "/work" url @?= Right url
        , testCase "a relative path starts from the working directory" $
            checkAddress "/work" "skills" @?= Right "/work/skills"
        , testCase "refused" $
            forM_ ["", " ", "--upload-pack=touch x", "-x:y", "ext::sh -c id", "fd::3", "http://example.com/a", "git://example.com/a", "ssh://-oProxyCommand=id/x", "git@-oProxyCommand=id:x", "https://example.com/\na"] $ \url ->
                either (const (pure ())) (\u -> assertFailure ("accepted " <> show u)) (checkAddress "/work" url)
        , testCase "passwords and tokens are not shown" $ do
            redactAddress "https://me:s3cret@example.com/a" @?= "https://***@example.com/a"
            redactAddress "https://t0ken@example.com/a" @?= "https://***@example.com/a"
            redactAddress "ssh://git:s3cret@example.com/a" @?= "ssh://git:***@example.com/a"
            redactAddress "ssh://git@example.com/a" @?= "ssh://git@example.com/a"
        ]

-------------------------------------------------------------------------------
-- autoEnableSkills
-------------------------------------------------------------------------------

autoEnableTests :: TestTree
autoEnableTests =
    testGroup
        "autoEnableSkills"
        [ testCase "its skills are on in a new session, the others are not" $
            withAgent "[\"greeter\"]" $ \result -> do
                regs <- registrations result
                visible regs [] @?= ["meta_activate_tool", "meta_deactivate_tool", "meta_discover_tools", "skill_describe_greeter", "skill_greeter_hello"]
        , testCase "the model can turn one off" $
            withAgent "[\"greeter\"]" $ \result -> do
                regs <- registrations result
                visible regs [metaCall "meta_deactivate_tool" "skill:greeter"] @?= ["meta_activate_tool", "meta_discover_tools"]
        , testCase "without it every skill is off, as before" $
            withAgent "[]" $ \result -> do
                regs <- registrations result
                visible regs [] @?= ["meta_activate_tool", "meta_discover_tools"]
        , testCase "a name with no such skill is an error that names it" $
            withAgent "[\"greeter\", \"gretter\"]" $ \case
                Initialized _ -> assertFailure "the agent loaded"
                Errors errs -> do
                    let said = formatLoadingErrors errs
                    assertBool (Text.unpack said) ("no skill named gretter in the agent's skillSources, which have greeter, second" `Text.isInfixOf` said)
        , testCase "the activation survives JSON, and older readers see an on-demand one" $ do
            Aeson.decode (Aeson.encode (OnDemandEnabled "g")) @?= Just (OnDemandEnabled "g")
            Aeson.decode (Aeson.encode (OnDemandActivated "g")) @?= Just (OnDemandActivated "g")
            Aeson.toJSON (OnDemandActivated "g") @?= Aeson.object ["tag" Aeson..= ("on-demand" :: Text), "toolgroup" Aeson..= ("g" :: Text)]
        ]
  where
    visible regs turns = map nameOf (visibleTools (discloseTools (Session turns (SessionId nil) Nothing (TurnId nil) (Just 1) Nothing 0 Nothing) mempty [] regs))
    registrations = \case
        Errors errs -> assertFailure (Text.unpack (formatLoadingErrors errs))
        Initialized tree -> readTVarIO tree.osTreeRoot.osNodeTools

nameOf :: ToolRegistration -> Text
nameOf reg = reg.declareTool.toolDescriptionName.getToolName

metaCall :: Text -> Text -> Turn
metaCall name group =
    LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Aeson.Null Nothing) [LlmToolCall call]) Nothing
  where
    call = Aeson.object ["id" Aeson..= ("c" :: Text), "function" Aeson..= Aeson.object ["name" Aeson..= name, "arguments" Aeson..= Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (Aeson.object ["toolgroup" Aeson..= group])))]]

-- | An agent with the skills @greeter@ and @second@, and this @autoEnableSkills@.
withAgent :: String -> (LoadAgentResult -> IO a) -> IO a
withAgent enabled act = withSystemTempDirectory "skill-enable" $ \dir -> do
    forM_ ["greeter", "second"] $ \name -> writeSkill (dir </> "skills" </> name) "one"
    let file = dir </> "agent.json"
    writeFile file $
            "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {\"slug\": \"main\", \"apiKeyId\": \"\", \"flavor\": \"openai\","
                <> "\"modelUrl\": \"http://localhost:9\", \"modelName\": \"m\", \"announce\": \"a\", \"systemPrompt\": [\"s\"],"
                <> ("\"skillSources\": [{\"tag\": \"SkillDirectory\", \"contents\": " <> show (dir </> "skills") <> "}], \"autoEnableSkills\": " <> enabled <> "}}")
    withAgentTree
        Props
            { apiKeys = NoApiKeysFile
            , apiKeysFile = "/nonexistent-api-keys-file.json"
            , rootAgentFile = file
            , interactiveTracer = silent
            , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool silent (defaultAgentDeps NoApiKeysFile)
            , sessionCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}
            , processParams = Map.empty
            , templateLibraries = standardLibraries
            }
        act
