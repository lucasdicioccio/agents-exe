{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Which helpers an agent is offered, by how its files reach them: an
@extraAgents@ reference, a file in a directory of tools, or both. Each is
offered once.
-}
module HelperDiscoveryTests (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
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
    formatLoadingErrors,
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
        ]
  where
    literal name = Map.fromList [(name :: Text, Aeson.object ["tag" .= ("Literal" :: Text), "contents" .= ("x" :: Text)])]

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
        forM_ contentsOf $ \(path, contents) -> do
            createDirectoryIfMissing True (takeDirectory (dir </> path))
            Aeson.encodeFile (dir </> path) contents
        let props =
                Props
                    { apiKeys = NoApiKeysFile
                    , apiKeysFile = dir </> "no-keys.json"
                    , rootAgentFile = dir </> rootFile
                    , interactiveTracer = silent
                    , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool silent (defaultAgentDeps NoApiKeysFile)
                    , sessionCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}
                    , processParams = Map.empty
                    , templateLibraries = standardLibraries
                    }
        withAgentTree props action
  where
    silent :: Tracer IO a
    silent = Tracer (const (pure ()))
