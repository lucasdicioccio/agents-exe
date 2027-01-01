{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where the relative paths of an agent's bash tools lead: beside the agent
file, else (with a warning) from the working directory.

The tests don't change the working directory, which they share with the others:
they make a directory of a fresh name in it, and use that name in the paths.
-}
module ToolPathsTests (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Monad (filterM, forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Prod.Tracer (Tracer (..))
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, doesFileExist, getCurrentDirectory, getPermissions, listDirectory, renameFile, setOwnerExecutable, setPermissions)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory, withTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentFactory (defaultAgentDeps)
import System.Agents.AgentTree (LoadAgentResult (..), LoadedApiKeys (..), OSAgentNode (..), OSAgentTree (..), Props (..), formatLoadingErrors, tellingWarnings, withAgentTree)
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.CLI.InitProject (initAgentFile, initAgentTooldir)
import System.Agents.AgentTree.ToolPaths (ToolPaths (..), ToolSourcePath (..), resolveBackends, resolveToolPaths, sourcePath, toolPathWarning)
import System.Agents.Base (Agent (..), AgentDescription (..), BashToolboxDescription (..))
import System.Agents.FileLoader (TemplateEnv (..), defaultTemplateEnv, readAgentDescriptionFile, standardLibraries)
import System.Agents.Host (SandboxNeeds (..), nodeSandboxNeeds)
import System.Agents.SessionStore (SessionCatalog (..))
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.Base (Tool (..), ToolDef (..))
import System.Agents.Tools.Bash (ScriptDescription (..))
import System.Agents.Tools.Params.Types (ProcessValue (..))

tests :: TestTree
tests =
    testGroup
        "Where an agent's bash tools are looked for"
        [ testCase "beside the agent file, whatever the working directory" $
            check [script "AGENT/D/tools/a" "a", boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a"]
                r.said @?= []
        , testCase "only from the working directory: used, and the warning says what to write" $
            check [script "WD/tools/a" "a", boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a WD/tools/a"]
                r.said `says` ["agent boss: toolDirectory \"D/tools\" is not beside the agent file (AGENT/D/tools)", "WD/tools is used", "instead: relative paths start"]
        , testCase "what the warning says to write works, and without a warning" $
            check [script "WD/tools/a" "a", boss (dirField "UP/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a WD/tools/a"]
                r.said @?= []
        , testCase "in both places: its own, and those of the working directory with a warning" $
            check [script "AGENT/D/tools/a" "a", script "WD/tools/b" "b", boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a", "bash_b WD/tools/b"]
                r.said `says` ["is AGENT/D/tools, beside the agent file", "so its tools are added: bash_b", "to bashToolboxes", "to go without it, write"]
        , testCase "in both places, one name: its own" $
            check [script "AGENT/D/tools/a" "a", script "WD/tools/a" "a", script "WD/tools/b" "b", boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a", "bash_b WD/tools/b"]
                r.said `says` ["Not added, as the agent has its own of that name: bash_a", "To use that directory instead, write"]
        , testCase "in both places, and the other named as well: each once, no warning" $
            check [script "AGENT/D/tools/a" "a", script "WD/tools/b" "b", boss (dirField "D/tools" <> [toolboxes [dirBox "UP/tools"]])] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a", "bash_b WD/tools/b"]
                r.said @?= []
        , testCase "in both places, tools of the working directory that don't load: its own, with a warning" $
            check [script "AGENT/D/tools/a" "a", ("WD/tools/x", Script "#!/bin/sh\nexit 3\n"), boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a"]
                r.said `says` ["are left out", "WD/tools/x: describe ended with ExitFailure 3"]
        , testCase "a directory without tools in the working directory: no warning" $
            check [script "AGENT/D/tools/a" "a", ("WD/tools/README", Plain "hello"), boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a"]
                r.said @?= []
        , testCase "helper files beside the agent file, bash tools from the working directory: both, as before" $
            check [("AGENT/D/tools/amy.json", agent "amy" []), script "WD/tools/b" "b", boss (dirField "D/tools")] $ \r -> do
                r.tools "boss" @?= ["bash_b WD/tools/b", "io_prompt_agent_amy"]
                length r.said @?= 1
        , testCase "a helper in another directory has its own tools" $
            check
                [ script "AGENT/D/tools/a" "a"
                , script "AGENT/helpers/D/tools/b" "b"
                , boss (dirField "D/tools" <> ["extraAgents" .= [Aeson.object ["slug" .= ("amy" :: Text), "path" .= ("helpers/amy.json" :: Text)]]])
                , ("AGENT/helpers/amy.json", agent "amy" (dirField "D/tools"))
                ]
                $ \r -> do
                    r.tools "boss" @?= ["bash_a AGENT/D/tools/a", "io_prompt_agent_amy"]
                    r.tools "amy" @?= ["bash_b AGENT/helpers/D/tools/b"]
                    r.said @?= []
        , testCase "an absolute path" $
            check [script "AGENT/elsewhere/a" "a", boss (dirField "AGENT/elsewhere")] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/elsewhere/a"]
                r.said @?= []
        , testCase "nowhere: the message names the agent and both places" $
            refused [boss (dirField "D/tools")] ["agent boss: toolDirectory \"D/tools\" does not exist; tried AGENT/D/tools (beside the agent file) and WD/tools (from the working directory)"]
        , testCase "an absolute path that leads nowhere: named once" $
            refused [boss (dirField "AGENT/none")] ["toolDirectory \"AGENT/none\" does not exist; tried AGENT/none"]
        , testCase "~ is not expanded, and the message says so" $
            refused [boss (dirField "~/tools")] ["A ~ is not expanded"]
        , testCase "a directory with a tool that doesn't load: the message names it" $
            refused [("AGENT/D/tools/x", Script "#!/bin/sh\nexit 3\n"), boss (dirField "D/tools")] ["agent boss: some tools do not load: AGENT/D/tools/x: describe ended with ExitFailure 3"]
        , testCase "a tool that can't be started: the message names it" $
            refused [("AGENT/D/tools/x", Script "#!/no/such/interpreter\n"), boss (dirField "D/tools")] ["agent boss: some tools do not load: AGENT/D/tools/x: ", "does not exist"]
        , testCase "a directory of bashToolboxes: its filter holds for both places" $
            check [script "AGENT/D/tools/a.sh" "a", script "AGENT/D/tools/n" "n", script "WD/tools/b.sh" "b", script "WD/tools/m" "m", boss [toolboxes [dirBoxWith ["BasenameFilter" .= (".sh" :: Text)] "D/tools"]]] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/tools/a.sh", "bash_b WD/tools/b.sh"]
                r.said `says` ["bashToolboxes \"D/tools\"", "added: bash_b."]
        , testCase "\"runs\": \"host\" holds for the tools of both places: no directory is mounted in a sandbox" $ do
            let files more = [script "AGENT/D/tools/a" "a", script "WD/tools/b" "b", boss [toolboxes [dirBoxWith more "D/tools"]]]
            check (files []) $ \r -> r.mounts @?= ["AGENT/D/tools", "WD/tools"]
            check (files ["runs" .= ("host" :: Text)]) $ \r -> r.mounts @?= []
        , testCase "a single tool: from the working directory, then its own once it has one" $ do
            check [script "WD/a" "a", boss [toolboxes [oneBox "D/a"]]] $ \r -> do
                r.tools "boss" @?= ["bash_a WD/a"]
                r.said `says` ["bashToolboxes \"D/a\" is not beside the agent file"]
            check [script "AGENT/D/a" "a", script "WD/a" "a", boss [toolboxes [oneBox "D/a"]]] $ \r -> do
                r.tools "boss" @?= ["bash_a AGENT/D/a"]
                r.said `says` ["and no longer WD/a"]
        , testCase "the backends of a capability: the same" $ do
            check [script "AGENT/D/one" "one", boss [toolboxes [capBox ["D/none", "D/one"]]]] $ \r -> do
                r.tools "boss" @?= ["bash_cap AGENT/D/one"]
                r.said @?= []
            check [script "WD/one" "one", boss [toolboxes [capBox ["D/one"]]]] $ \r -> do
                r.tools "boss" @?= ["bash_cap WD/one"]
                r.said `says` ["backend of cap \"D/one\" is not beside the agent file"]
            refused [boss [toolboxes [capBox ["D/one"]]]] ["\"D/one\" does not exist; tried AGENT/D/one and WD/one"]
        , testCase "both places are one directory, by a symbolic link: its tools once" $
            withPlaces $ \p -> do
                write p [script "WD/tools/a" "a", boss (dirField "D/tools")]
                createDirectoryLink p.wd (p.agentDir </> p.name)
                loaded p >>= \case
                    Left err -> assertFailure (Text.unpack err)
                    Right r -> do
                        r.tools "boss" @?= ["bash_a WD/tools/a"]
                        r.said @?= []
        , testCase "init makes the tool directory beside the agent file only" $
            withPlaces $ \p -> do
                let file = p.agentDir </> "new/agent.json"
                case Aeson.fromJSON (fill p (contentsOf (agent "new" (dirField "D/tools")))) of
                    Aeson.Error err -> assertFailure err
                    Aeson.Success (AgentDescription a) -> initAgentFile a file >> initAgentTooldir a file
                write p [script "AGENT/new/D/tools/a" "a"]
                loadedFrom p file >>= \case
                    Left err -> assertFailure (Text.unpack err)
                    Right r -> do
                        r.tools "new" @?= ["bash_a AGENT/new/D/tools/a"]
                        r.said @?= []
                doesDirectoryExist (p.wd </> "tools") >>= (@?= False)
        , testCase "the repository's own agents name their tools from the agent file" $ do
            files <- concat <$> mapM agentFilesBelow ["agents", "demo-agents", "dev-agents", "qa-agent", "tasks-agents"]
            assertBool "no agent files found" (not (null files))
            complaints <- concat <$> mapM ownToolPaths files
            assertBool (Text.unpack (Text.unlines complaints)) (null complaints)
        ]
  where
    check files assertions =
        withPlaces $ \p -> do
            write p files
            loaded p >>= either (assertFailure . Text.unpack) assertions
    refused files parts =
        withPlaces $ \p -> do
            write p files
            loaded p >>= \case
                Right _ -> assertFailure "expected a refusal"
                Left err -> forM_ parts $ \part -> assertBool (Text.unpack err) (part `Text.isInfixOf` err)
    says said parts = case said of
        [one] -> forM_ parts $ \part -> assertBool (Text.unpack one) (part `Text.isInfixOf` one)
        other -> assertFailure ("expected one warning, got: " <> show other)

-- | The agent files of a directory of the repository and of those below it.
agentFilesBelow :: FilePath -> IO [FilePath]
agentFilesBelow dir = do
    entries <- map (dir </>) . sort <$> listDirectory dir
    (dirs, files) <- partitionM doesDirectoryExist entries
    below <- concat <$> mapM agentFilesBelow dirs
    agents <- filterM isAgent [f | f <- files, takeExtension f `elem` [".json", ".tramaj"], f `notElem` unreadable]
    pure (agents <> below)
  where
    isAgent f
        | takeExtension f == ".tramaj" = pure True
        | otherwise = ("\"OpenAIAgentDescription\"" `Text.isInfixOf`) . Text.decodeUtf8 <$> ByteString.readFile f
    partitionM test xs = do
        marked <- mapM (\x -> (,) x <$> test x) xs
        pure ([x | (x, True) <- marked], [x | (x, False) <- marked])
    -- These don't load: their SQLite toolbox has no "Versioning".
    unreadable = ["demo-agents/kimi-01.json", "tasks-agents/kimi-documenter.json"]

{- | What loading the file's tools would complain about, when started from the
repository's root. No tool is run.
-}
ownToolPaths :: FilePath -> IO [Text]
ownToolPaths file =
    readAgentDescriptionFile env file >>= \case
        Left err -> pure [at <> Text.pack err]
        Right (AgentDescription a) -> do
            let dir = takeDirectory file
            paths <- resolveToolPaths dir a
            backends <- mapM (resolveBackends dir) [c | Capability c <- fromMaybe [] a.bashToolboxes]
            -- tools of the working directory's directory would be added, with a warning
            added <- concat <$> mapM filesIn [sourcePath d | s <- paths.tpSources, Just d <- [s.tspAlso]]
            pure $
                map (at <>) $
                    paths.tpMissing
                        <> map (toolPathWarning a.slug) (paths.tpWarnings <> concat [w | (_, _, w) <- backends])
                        <> concat [missing | (_, missing, _) <- backends]
                        <> ["finds " <> Text.pack f <> " from the working directory" | f <- added]
  where
    at = Text.pack file <> ": "
    filesIn dir = filterM doesFileExist . map (dir </>) =<< listDirectory dir
    -- a template's parameters
    env = defaultTemplateEnv{teParams = Map.fromList [("model", ProcessValue (Aeson.String "google/gemma-4-E4B-it") False)]}

{- | In paths and contents, @AGENT@ is the directory of the agent file, @WD@ one
in the working directory, and @D@ its name there: so @D/tools@ is @WD/tools@
from the working directory, and @AGENT/D/tools@ beside the agent file. @UP@ is
the way from the agent file's directory to @WD@.
-}
data Places = Places {agentDir :: FilePath, wd :: FilePath, name :: FilePath, up :: FilePath}

withPlaces :: (Places -> IO a) -> IO a
withPlaces action = do
    here <- getCurrentDirectory
    withTempDirectory here ".tool-paths" $ \wdDir ->
        withSystemTempDirectory "tool-paths" $ \tmp -> do
            -- the real paths, as messages have them
            base <- canonicalizePath tmp
            realWd <- canonicalizePath wdDir
            let toRoot = concatMap (const "../") (filter (== '/') base)
            action (Places base wdDir (takeFileName wdDir) (toRoot <> drop 1 realWd))

data Contents = Script Text | Plain Text | AgentFile Aeson.Value

contentsOf :: Contents -> Aeson.Value
contentsOf = \case
    AgentFile v -> v
    _ -> Aeson.Null

fillText :: Places -> Text -> Text
fillText p t
    | Just rest <- Text.stripPrefix "AGENT/" t = Text.pack p.agentDir <> "/" <> rest
    | Just rest <- Text.stripPrefix "WD/" t = Text.pack p.wd <> "/" <> rest
    | Just rest <- Text.stripPrefix "D/" t = Text.pack p.name <> "/" <> rest
    | Just rest <- Text.stripPrefix "UP/" t = Text.pack p.up <> "/" <> rest
    | otherwise = Text.replace "/D/" ("/" <> Text.pack p.name <> "/") t

fill :: Places -> Aeson.Value -> Aeson.Value
fill p = \case
    Aeson.String t -> Aeson.String (fillText p t)
    Aeson.Array xs -> Aeson.Array (fill p <$> xs)
    Aeson.Object o -> Aeson.Object (fill p <$> o)
    v -> v

write :: Places -> [(Text, Contents)] -> IO ()
write p files =
    forM_ files $ \(path, contents) -> do
        let target = Text.unpack (Text.replace "/D/" ("/" <> Text.pack p.name <> "/") (fillText p path))
        createDirectoryIfMissing True (takeDirectory target)
        case contents of
            AgentFile v -> Aeson.encodeFile target (fill p v)
            Plain t -> writeFile target (Text.unpack t)
            Script t -> do
                writeFile (target <> ".new") (Text.unpack t)
                getPermissions (target <> ".new") >>= setPermissions (target <> ".new") . setOwnerExecutable True
                renameFile (target <> ".new") target

script :: Text -> Text -> (Text, Contents)
script path slug =
    ( path
    , Script $
        Text.unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "describe) echo '{\"slug\": \"" <> slug <> "\", \"description\": \"d\", \"args\": []}' ;;"
            , "run) pwd ;;"
            , "esac"
            ]
    )

boss :: [(Aeson.Key, Aeson.Value)] -> (Text, Contents)
boss fields = ("AGENT/boss.json", agent "boss" fields)

agent :: Text -> [(Aeson.Key, Aeson.Value)] -> Contents
agent slug fields =
    AgentFile $
        Aeson.object
            [ "tag" .= ("OpenAIAgentDescription" :: Text)
            , "contents"
                .= Aeson.object
                    ( [ "slug" .= slug
                      , "apiKeyId" .= ("" :: Text)
                      , "flavor" .= ("OpenAIv1" :: Text)
                      , "modelUrl" .= ("http://localhost:9" :: Text)
                      , "modelName" .= ("m" :: Text)
                      , "announce" .= slug
                      , "systemPrompt" .= [slug]
                      ]
                        <> fields
                    )
            ]

dirField :: Text -> [(Aeson.Key, Aeson.Value)]
dirField path = ["toolDirectory" .= path]

toolboxes :: [Aeson.Value] -> (Aeson.Key, Aeson.Value)
toolboxes bs = "bashToolboxes" .= bs

dirBox, oneBox :: Text -> Aeson.Value
dirBox = dirBoxWith []
oneBox path = Aeson.object ["tag" .= ("SingleTool" :: Text), "contents" .= Aeson.object ["Path" .= path]]

dirBoxWith :: [(Aeson.Key, Aeson.Value)] -> Text -> Aeson.Value
dirBoxWith more path = Aeson.object ["tag" .= ("FileSystemDirectory" :: Text), "contents" .= Aeson.object (("Path" .= path) : more)]

capBox :: [Text] -> Aeson.Value
capBox backends = Aeson.object ["tag" .= ("Capability" :: Text), "contents" .= Aeson.object ["capability" .= ("cap" :: Text), "backends" .= backends]]

-- | The tools of each agent, a bash tool with its script; and the warnings.
data Loaded = Loaded {tools :: Text -> [Text], said :: [Text], mounts :: [Text]}

loaded :: Places -> IO (Either Text Loaded)
loaded p = loadedFrom p (p.agentDir </> "boss.json")

loadedFrom :: Places -> FilePath -> IO (Either Text Loaded)
loadedFrom p file = do
    warnings <- newIORef []
    let short = Text.replace (Text.pack p.name) "D" . Text.replace (Text.pack p.wd) "WD" . Text.replace (Text.pack p.agentDir) "AGENT"
        props =
            Props
                { apiKeys = NoApiKeysFile
                , apiKeysFile = "no-keys.json"
                , rootAgentFile = file
                , interactiveTracer = tellingWarnings (\w -> modifyIORef warnings (short w :)) silent
                , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool silent (defaultAgentDeps NoApiKeysFile)
                , sessionCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}
                , processParams = Map.empty
                , templateLibraries = standardLibraries
                }
        toolOf reg =
            let ToolName n = toolDescriptionName (declareTool reg)
             in case toolDef (innerTool reg) of
                    BashTool d -> n <> " " <> short (Text.pack d.scriptPath)
                    _ -> n
    withAgentTree props $ \case
        Errors errs -> pure (Left (short (formatLoadingErrors errs)))
        Initialized tree -> do
            byAgent <- mapM (fmap (sort . map toolOf) . readTVarIO . osNodeTools) tree.osTreeNodes
            told <- reverse <$> readIORef warnings
            needs <- nodeSandboxNeeds tree.osTreeRoot
            pure (Right (Loaded (\slug -> Map.findWithDefault [] slug byAgent) told (sort (map (short . Text.pack) needs.snToolDirs))))

silent :: Tracer IO a
silent = Tracer (const (pure ()))
