{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which helpers an agent is offered, by how its files reach them: an
@extraAgents@ reference, a file in a directory of tools, or both. Each is
offered once.
-}
module HelperDiscoveryTests (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (IOException, handle)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..))
import System.Directory (createDirectoryIfMissing, createFileLink, getCurrentDirectory)
import System.FilePath (makeRelative, splitDirectories, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.AgentFactory (defaultAgentDeps)
import System.Agents.AgentTree (
    LoadAgentResult (..),
    LoadedApiKeys (..),
    OSAgentNode (..),
    OSAgentTree (..),
    Props (..),
    TreeTrace,
    formatLoadingErrors,
    tellingWarnings,
    withAgentTree,
 )
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import qualified System.Agents.Base as Base
import System.Agents.FileLoader (standardLibraries)
import System.Agents.SessionStore (SessionCatalog (..))
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))

tests :: TestTree
tests =
    testGroup
        "Which helpers an agent is offered"
        [ testCase "a helper that two agents reference: once to each" $
            offers
                ( const
                    [ agent "boss.json" "boss" [references [ref "a" "a.json", ref "b" "b.json"]]
                    , agent "a.json" "a" [references [ref "b" "b.json"]]
                    , agent "b.json" "b" []
                    ]
                )
                [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
        , testCase "a helper found only in toolDirectory: offered to the agent that found it" $
            offers
                ( \found ->
                    [ agent "boss.json" "boss" ["toolDirectory" .= found]
                    , agent "found/a.json" "a" []
                    , agent "found/b.json" "b" []
                    ]
                )
                [("a", []), ("b", []), ("boss", ["a", "b"])]
        , testCase "a helper found only in a directory of bashToolboxes: the same" $
            offers
                ( \found ->
                    [ agent "boss.json" "boss" ["bashToolboxes" .= [Aeson.object ["tag" .= ("FileSystemDirectory" :: Text), "contents" .= Aeson.object ["Path" .= found, "BasenameFilter" .= Aeson.Null]]]]
                    , agent "found/a.json" "a" []
                    ]
                )
                [("a", []), ("boss", ["a"])]
        , testCase "an agent whose own file is in its toolDirectory: offered itself and the others there" $
            offers
                ( \found ->
                    [ agent "found/boss.json" "boss" ["toolDirectory" .= found]
                    , agent "found/a.json" "a" []
                    ]
                )
                [("a", []), ("boss", ["a", "boss"])]
        , testCase "a helper that two agents find in the same directory: once to each" $
            offers
                ( \found ->
                    [ agent "boss.json" "boss" ["toolDirectory" .= found, references [ref "a" "a.json"]]
                    , agent "a.json" "a" ["toolDirectory" .= found]
                    , agent "found/b.json" "b" []
                    ]
                )
                [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
        , testCase "found by one agent and referenced by another: once to each" $
            offers
                ( \found ->
                    [ agent "boss.json" "boss" ["toolDirectory" .= found, references [ref "a" "a.json"]]
                    , agent "a.json" "a" [references [ref "b" "found/b.json"]]
                    , agent "found/b.json" "b" []
                    ]
                )
                [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
        , testCase "found and referenced by one agent: once, as the reference says" $ do
            let files with found =
                    [ agent "boss.json" "boss" ["toolDirectory" .= found, references [Aeson.object (["slug" .= ("b" :: Text), "path" .= ("found/b.json" :: Text), "call-modes" .= (["detached"] :: [Text])] <> with)]]
                    , agent "found/b.json" "b" ["parameters" .= [Aeson.object ["name" .= ("repo" :: Text), "scope" .= ("session" :: Text), "required" .= True]]]
                    ]
            offers (files ["with" .= literal "repo"]) [("b", []), ("boss", ["b"])]
            -- @helpers@ comes with the reference's call mode.
            withTree (files ["with" .= literal "repo"]) $ \tree -> do
                names <- toolNames tree.osTreeRoot
                assertBool (show names) ("io_helpers" `elem` names)
        , testCase "two references to one helper: once" $
            offers
                ( const
                    [ agent "boss.json" "boss" [references [ref "a" "a.json", ref "a" "./a.json"]]
                    , agent "a.json" "a" []
                    ]
                )
                [("a", []), ("boss", ["a"])]
        , testCase "agents that reference each other: once to each" $
            offers
                ( const
                    [ agent "boss.json" "boss" [references [ref "a" "a.json"]]
                    , agent "a.json" "a" [references [ref "boss" "boss.json"]]
                    ]
                )
                [("a", ["boss"]), ("boss", ["a"])]
        , testCase "an agent that references itself: offered itself, once" $
            offers
                (const [agent "boss.json" "boss" [references [ref "boss" "boss.json"]]])
                [("boss", ["boss"])]
        , testCase "an agent that references itself: the reference's 'with' is checked, as for another helper" $
            withFiles (const [agent "boss.json" "boss" [references [Aeson.object ["slug" .= ("boss" :: Text), "path" .= ("boss.json" :: Text), "with" .= literal "nope"]]]]) $ \case
                Errors errs -> assertBool (show errs) ("unknown parameter(s): nope" `Text.isInfixOf` formatLoadingErrors errs)
                Initialized _ -> assertFailure "expected the 'with' to be refused"
        , testGroup "one file, several paths" severalPaths
        ]
  where
    literal name = Map.fromList [(name :: Text, Aeson.object ["tag" .= ("Literal" :: Text), "contents" .= ("x" :: Text)])]

{- | A file is one agent, however its path is written; two files with one slug
are refused.
-}
severalPaths :: [TestTree]
severalPaths =
    [ testCase "with '..' and without: once to each" $
        offers
            ( const
                [ agent "boss.json" "boss" [references [ref "a" "helpers/a.json", ref "b" "b.json"]]
                , agent "helpers/a.json" "a" [references [ref "b" "../b.json"]]
                , agent "b.json" "b" []
                ]
            )
            [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
    , testCase "a helper in another directory that references its caller back" $
        offers
            ( const
                [ agent "boss.json" "boss" [references [ref "a" "helpers/a.json"]]
                , agent "helpers/a.json" "a" [references [ref "boss" "../boss.json"]]
                ]
            )
            [("a", ["boss"]), ("boss", ["a"])]
    , testCase "an absolute path and a relative one" $
        offers
            ( \found ->
                [ agent "boss.json" "boss" [references [ref "a" "found/a.json", ref "b" (Text.pack (found </> "b.json"))]]
                , agent "found/a.json" "a" [references [ref "b" "b.json"]]
                , agent "found/b.json" "b" []
                ]
            )
            [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
    , testCase "in a toolDirectory and referenced: once, as the reference says" $
        offers
            ( \found ->
                [ agent "boss.json" "boss" ["toolDirectory" .= found, references [ref "b" "found/../found/b.json"]]
                , agent "found/b.json" "b" []
                ]
            )
            [("b", []), ("boss", ["b"])]
    , testCase "in the toolDirectory of one agent, referenced by another" $
        offers
            ( \found ->
                [ agent "boss.json" "boss" ["toolDirectory" .= found, references [ref "a" "helpers/a.json"]]
                , agent "helpers/a.json" "a" [references [ref "b" "../found/b.json"]]
                , agent "found/b.json" "b" []
                ]
            )
            [("a", ["b"]), ("b", []), ("boss", ["a", "b"])]
    , testCase "a symbolic link beside the file: once, and nothing to warn about" $ do
        (result, warnings) <-
            loading [("link.json", "b.json")] $
                const
                    [ agent "boss.json" "boss" [references [ref "a" "a.json", ref "b" "b.json"]]
                    , agent "a.json" "a" [references [ref "b" "link.json"]]
                    , agent "b.json" "b" []
                    ]
        result @?= Right [("a", "a.json"), ("b", "b.json"), ("boss", "boss.json")]
        warnings @?= []
    , testCase "a symbolic link in another directory: the first path holds, said once" $ do
        (result, warnings) <-
            loading [("links/b.json", "../b.json")] $
                const
                    [ agent "boss.json" "boss" [references [ref "a" "a.json", ref "b" "b.json", ref "c" "c.json"]]
                    , agent "a.json" "a" [references [ref "b" "links/b.json"]]
                    , agent "b.json" "b" []
                    , agent "c.json" "c" [references [ref "b" "links/b.json"]]
                    ]
        result @?= Right [("a", "a.json"), ("b", "b.json"), ("boss", "boss.json"), ("c", "c.json")]
        warnings @?= ["agent b is read from DIR/b.json, and DIR/links/b.json leads to the same file from another directory: relative paths in it start from DIR"]
    , testCase "a directory that is a symbolic link: '..' is the parent of where it leads" $ do
        -- x/up leads to deep/er, so x/up/../b.json is deep/b.json, not x/b.json.
        let files =
                [ agent "boss.json" "boss" [references [ref "b" "x/b.json", ref "other" "x/up/../b.json"]]
                , agent "x/b.json" "b" []
                , agent "deep/b.json" "other" []
                , agent "deep/er/c.json" "c" []
                ]
        (result, _) <- loading [("x/up", "../deep/er")] (const files)
        result @?= Right [("b", "x/b.json"), ("boss", "boss.json"), ("other", "x/up/../b.json")]
    , testCase "two files with one slug: refused, naming both" $ do
        (result, _) <-
            loading [] $
                const
                    [ agent "boss.json" "boss" [references [ref "a" "helpers/a.json", ref "b" "b.json"]]
                    , agent "helpers/a.json" "a" [references [ref "b" "b.json"]]
                    , agent "b.json" "b" []
                    , agent "helpers/b.json" "b" []
                    ]
        refused ["Duplicate agent slug 'b'", "    - DIR/b.json\n", "    - DIR/helpers/b.json\n"] result
    , testCase "a copy of a file is another file: refused" $ do
        (result, _) <-
            loading [] $
                const
                    [ agent "boss.json" "boss" [references [ref "b" "b.json", ref "b" "copy.json"]]
                    , agent "b.json" "b" []
                    , agent "copy.json" "b" []
                    ]
        refused ["Duplicate agent slug 'b'", "DIR/b.json", "DIR/copy.json"] result
    , testCase "no such file: the error names the path" $ do
        let bossWith path = [agent "boss.json" "boss" [references [ref "b" "b.json", ref "b" path]], agent "b.json" "b" []]
        (absent, _) <- loading [] (const (bossWith "nope/../../nope.json"))
        refused ["nope.json", "does not exist"] absent
        -- Without its '..' this path would lead to b.json, which is read already.
        (through, _) <- loading [] (const (bossWith "missing/../b.json"))
        refused ["DIR/missing/../b.json", "does not exist"] through
        (dangling, _) <- loading [("dangling.json", "gone.json")] (const (bossWith "dangling.json"))
        refused ["DIR/dangling.json", "does not exist"] dangling
        (looping, _) <- loading [("loop.json", "loop.json")] (const (bossWith "loop.json"))
        refused ["DIR/loop.json"] looping
    , testCase "the root agent by a relative path with '..'" $
        withSystemTempDirectory "helper-discovery" $ \dir -> do
            writeAgents
                dir
                [ agent "x/boss.json" "boss" [references [ref "a" "helpers/a.json"]]
                , agent "x/helpers/a.json" "a" [references [ref "boss" "../boss.json"]]
                ]
            here <- getCurrentDirectory
            -- Up to the root from here, then down: relative whatever 'here' is.
            let up = concatMap (const "../") (drop 1 (splitDirectories here))
            load (up <> drop 1 dir </> "x/helpers/../boss.json") silent $ \case
                Errors errs -> assertFailure (Text.unpack (formatLoadingErrors errs))
                Initialized tree -> Map.keys tree.osTreeNodes @?= ["a", "boss"]
    ]
  where
    refused parts = \case
        Right agents -> assertFailure ("expected a refusal, got: " <> show agents)
        Left err -> forM_ parts $ \part -> assertBool (Text.unpack err) (part `Text.isInfixOf` err)

{- | Loads the tree of the first file, with symbolic links (path, target)
beside the files: each agent with the path it was read from, or the error;
and the warnings. @DIR@ stands for the directory.
-}
loading :: [(FilePath, FilePath)] -> (FilePath -> [(FilePath, Aeson.Value)]) -> IO (Either Text [(Text, FilePath)], [Text])
loading links files =
    withSystemTempDirectory "helper-discovery" $ \dir -> do
        writeAgents dir (files (dir </> "found"))
        forM_ links $ \(path, target) -> do
            createDirectoryIfMissing True (takeDirectory (dir </> path))
            createFileLink target (dir </> path)
        said <- newIORef []
        let short = Text.replace (Text.pack dir) "DIR"
            rootFile = maybe "none" fst (listToMaybe (files dir))
        -- A file that can't be opened is an exception, not one of 'Errors'.
        result <- handle (\e -> pure (Left (short (Text.pack (show (e :: IOException)))))) $
            load (dir </> rootFile) (tellingWarnings (\w -> modifyIORef said (short w :)) silent) $ \case
                Errors errs -> pure (Left (short (formatLoadingErrors errs)))
                Initialized tree -> pure (Right [(slug, makeRelative dir node.osNodeFile) | (slug, node) <- Map.toList tree.osTreeNodes])
        warnings <- reverse <$> readIORef said
        pure (result, warnings)

-- | An agent file: its path, and its contents beside what every one needs.
agent :: FilePath -> Text -> [(Aeson.Key, Aeson.Value)] -> (FilePath, Aeson.Value)
agent path slug fields =
    ( path
    , Aeson.object
        [ "tag" .= ("OpenAIAgentDescription" :: Text)
        , "contents"
            .= Aeson.object
                ( [ "slug" .= slug
                  , "apiKeyId" .= ("" :: Text)
                  , "flavor" .= ("OpenAIv1" :: Text)
                  , "modelUrl" .= ("http://localhost:9" :: Text)
                  , "modelName" .= ("m" :: Text)
                  , "announce" .= ("the agent " <> slug)
                  , "systemPrompt" .= [slug]
                  ]
                    <> fields
                )
        ]
    )

references :: [Aeson.Value] -> (Aeson.Key, Aeson.Value)
references rs = "extraAgents" .= rs

ref :: Text -> Text -> Aeson.Value
ref slug path = Aeson.object ["slug" .= slug, "path" .= path]

{- | Loads the tree of the first file, and checks the helpers that each agent
is offered as tools, and that the tree has below its root. The files are
given the path of their directory @found@: a directory of tools is relative
to the working directory for its bash tools.
-}
offers :: (FilePath -> [(FilePath, Aeson.Value)]) -> [(Text, [Text])] -> Assertion
offers files expected = withTree files $ \tree -> do
    got <- mapM (fmap (sort . helpersAmong) . toolNames) tree.osTreeNodes
    Map.toList got @?= expected
    let root = tree.osTreeRoot
    sort (map (Base.slug . osNodeConfig) root.osNodeChildren) @?= got Map.! Base.slug root.osNodeConfig
  where
    helpersAmong names = [slug | name <- names, Just slug <- [Text.stripPrefix "io_prompt_agent_" name]]

toolNames :: OSAgentNode -> IO [Text]
toolNames node = do
    regs <- readTVarIO node.osNodeTools
    pure [name | reg <- regs, let ToolName name = toolDescriptionName (declareTool reg)]

withTree :: (FilePath -> [(FilePath, Aeson.Value)]) -> (OSAgentTree -> IO a) -> IO a
withTree files action = withFiles files $ \case
    Errors errs -> assertFailure ("expected the tree to load, got: " <> Text.unpack (formatLoadingErrors errs))
    Initialized tree -> action tree

withFiles :: (FilePath -> [(FilePath, Aeson.Value)]) -> (LoadAgentResult -> IO a) -> IO a
withFiles files action =
    withSystemTempDirectory "helper-discovery" $ \dir -> do
        let contentsOf = files (dir </> "found")
            rootFile = maybe "none" fst (listToMaybe contentsOf)
        writeAgents dir contentsOf
        load (dir </> rootFile) silent action

writeAgents :: FilePath -> [(FilePath, Aeson.Value)] -> IO ()
writeAgents dir files =
    forM_ files $ \(path, contents) -> do
        createDirectoryIfMissing True (takeDirectory (dir </> path))
        Aeson.encodeFile (dir </> path) contents

load :: FilePath -> Tracer IO TreeTrace -> (LoadAgentResult -> IO a) -> IO a
load rootFile tracer =
    withAgentTree
        Props
            { apiKeys = NoApiKeysFile
            , apiKeysFile = "no-keys.json"
            , rootAgentFile = rootFile
            , interactiveTracer = tracer
            , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool silent (defaultAgentDeps NoApiKeysFile)
            , sessionCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}
            , processParams = Map.empty
            , templateLibraries = standardLibraries
            }

silent :: Tracer IO a
silent = Tracer (const (pure ()))
