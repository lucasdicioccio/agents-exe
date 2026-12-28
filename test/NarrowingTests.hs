{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Tests for narrowing helpers down the call chain
(@todos/tool-partial-application.md@, §8, Phase 6): the 'AgentAddress'
algebra, @describe_agent@ end to end against a loaded three-level agent
tree (root -> middle -> grandchild), and what a helper's tool offers when it
may not be narrowed.
-}
module NarrowingTests (tests) where

import Control.Concurrent.STM (readTVarIO)
import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, intercalate, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Prod.Tracer (Tracer (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit
import qualified Data.Vector as Vector

import System.Agents.AgentFactory (defaultAgentDeps)
import System.Agents.AgentTree (
    LoadAgentResult (..),
    LoadedApiKeys (..),
    OSAgentNode (..),
    OSAgentTree (..),
    Props (..),
    withAgentTree,
 )
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (Agent, ConversationId (..))
import qualified System.Agents.Base as Base
import System.Agents.CLI.Check (narrowingNeeds)
import System.Agents.FileLoader (standardLibraries)
import System.Agents.Session.Base (SubagentNarrowing (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.SessionStore (SessionCatalog (..))
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.ToolSchema (ParamProperty (..), ToolDescription (..), ToolName (..))
import System.Agents.Tools.Base (CallResult (..), toolNotFoundMessage, toolRun)
import System.Agents.Tools.Bindings.Types (
    AgentAddress (..),
    ScopedBinding (..),
    descendAddress,
    parseAgentAddress,
    reRootBindings,
 )
import System.Agents.Tools.Context (ToolExecutionContext (..), mkMinimalContext)
import Data.UUID (nil)

tests :: TestTree
tests =
    testGroup
        "Narrowing helpers (Phase 6)"
        [ addressAlgebraTests
        , describeAgentTests
        , deriveAgentTests
        , offeredTests
        ]

-------------------------------------------------------------------------------
-- AgentAddress algebra
-------------------------------------------------------------------------------

addressAlgebraTests :: TestTree
addressAlgebraTests =
    testGroup
        "AgentAddress"
        [ testCase "absent 'agent' key parses as Here" $ parseAgentAddress Nothing @?= AgentHere
        , testCase "'**' parses as Everywhere" $ parseAgentAddress (Just "**") @?= AgentEverywhere
        , testCase "a slug parses as a one-element path" $ parseAgentAddress (Just "diff-reviewer") @?= AgentPath ["diff-reviewer"]
        , testCase "a slash-separated path parses as a multi-element path" $ parseAgentAddress (Just "a/b") @?= AgentPath ["a", "b"]
        , testCase "Here never descends" $ descendAddress "child" AgentHere @?= Nothing
        , testCase "a one-element path addressed at that child becomes Here" $
            descendAddress "child" (AgentPath ["child"]) @?= Just AgentHere
        , testCase "a one-element path addressed at another child does not apply" $
            descendAddress "other" (AgentPath ["child"]) @?= Nothing
        , testCase "a multi-element path drops its first element" $
            descendAddress "child" (AgentPath ["child", "grandchild"]) @?= Just (AgentPath ["grandchild"])
        , testCase "Everywhere always applies, and stays Everywhere" $
            descendAddress "anything" AgentEverywhere @?= Just AgentEverywhere
        , testCase "reRootBindings drops Here-addressed bindings and descends the rest" $
            let sbs =
                    [ ScopedBinding AgentHere Nothing "a" Aeson.Null False
                    , ScopedBinding (AgentPath ["child"]) Nothing "b" Aeson.Null False
                    , ScopedBinding (AgentPath ["other"]) Nothing "c" Aeson.Null False
                    , ScopedBinding AgentEverywhere Nothing "d" Aeson.Null False
                    ]
                rooted = reRootBindings "child" sbs
             in map sbArg rooted @?= ["b", "d"]
        ]

-------------------------------------------------------------------------------
-- describe_agent, end to end against a loaded tree
-------------------------------------------------------------------------------

nullTracer :: Tracer IO a
nullTracer = Tracer (const (pure ()))

emptyCatalog :: SessionCatalog
emptyCatalog = SessionCatalog{catList = pure [], catRead = const (pure Nothing)}

-- | Writes a three-level fixture (root -> middle -> grandchild) and returns the root's file path.
writeFixture :: FilePath -> Fixture -> IO FilePath
writeFixture dir fixture = do
    createDirectoryIfMissing True (dir </> "found")
    createDirectoryIfMissing True dir
    writeFile (dir </> "grandchild.json") grandchildJson
    writeFile (dir </> "middle.json") middleJson
    writeFile (dir </> "root.json") rootJson
    when fixture.fxFound $ writeFile (dir </> "found" </> "found.json") (leafJson "found")
    writeFile (dir </> "other.json") (leafJson "other")
    pure (dir </> "root.json")
  where
    grandchildJson =
        "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {"
            <> "\"slug\": \"grandchild\", \"apiKeyId\": \"none\", \"flavor\": \"openai\","
            <> "\"modelUrl\": \"http://localhost:9\", \"modelName\": \"test-model\","
            <> "\"announce\": \"grandchild agent\", \"systemPrompt\": [\"grandchild\"],"
            <> "\"parameters\": [{\"name\": \"gh_token\", \"scope\": \"session\", \"required\": true, \"secret\": true, \"description\": \"a github token\"}]"
            <> "}}"
    leafJson slug =
        "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {"
            <> "\"slug\": \"" <> slug <> "\", \"apiKeyId\": \"none\", \"flavor\": \"openai\","
            <> "\"modelUrl\": \"http://localhost:9\", \"modelName\": \"test-model\","
            <> "\"announce\": \"a leaf\", \"systemPrompt\": [\"leaf\"]"
            <> "}}"
    middleJson =
        "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {"
            <> "\"slug\": \"middle\", \"apiKeyId\": \"none\", \"flavor\": \"openai\","
            <> "\"modelUrl\": \"http://localhost:9\", \"modelName\": \"test-model\","
            <> "\"announce\": \"middle agent\", \"systemPrompt\": [\"middle\"],"
            <> agentWide fixture.fxMiddle
            <> "\"extraAgents\": [{\"slug\": \"grandchild\", \"path\": \"./grandchild.json\"}]"
            <> "}}"
    rootJson =
        "{\"tag\": \"OpenAIAgentDescription\", \"contents\": {"
            <> "\"slug\": \"root\", \"apiKeyId\": \"none\", \"flavor\": \"openai\","
            <> "\"modelUrl\": \"http://localhost:9\", \"modelName\": \"test-model\","
            <> "\"announce\": \"root agent\", \"systemPrompt\": [\"" <> fixture.fxPrompt <> "\"],"
            <> agentWide fixture.fxRoot
            <> (if fixture.fxFound then "\"toolDirectory\": \"" <> (dir </> "found") <> "\"," else "")
            <> "\"extraAgents\": ["
            <> intercalate ", " ([reference slug ("./" <> slug <> ".json") narrowable | (slug, narrowable) <- fixture.fxRefs] <> [reference "found" "./found/found.json" Nothing | fixture.fxFound])
            <> "]}}"
    agentWide = maybe "" (\b -> "\"narrowableHelpers\": " <> json b <> ",")
    reference slug path narrowable =
        "{\"slug\": \"" <> slug <> "\", \"path\": \"" <> path <> "\""
            <> maybe "" (\b -> ", \"narrowable\": " <> json b) narrowable
            <> "}"
    json b = if b then "true" else "false"

-- | What the fixture's agent files say about narrowing.
data Fixture = Fixture
    { fxRefs :: [(String, Maybe Bool)]
    -- ^ The root's references, each with its @narrowable@
    , fxRoot :: Maybe Bool
    -- ^ The root's @narrowableHelpers@
    , fxMiddle :: Maybe Bool
    -- ^ The middle agent's @narrowableHelpers@
    , fxFound :: Bool
    {- ^ Whether the root has a helper that is in its @toolDirectory@ and
    among its references. It is then offered once for each.
    -}
    , fxPrompt :: String
    -- ^ The root's system prompt
    }

-- | The root with one helper, @middle@, and nothing said about narrowing.
unsaid :: Fixture
unsaid = Fixture{fxRefs = [("middle", Nothing)], fxRoot = Nothing, fxMiddle = Nothing, fxFound = False, fxPrompt = "root"}

-- | As 'unsaid', with narrowing switched on for the root's helpers.
asked :: Fixture
asked = unsaid{fxRoot = Just True}

{- | 'False': @middle@ may not be narrowed. A second helper may, so that the
root has @describe_agent@ and @derive_agent@.
-}
withRootTools :: Bool -> ([ToolRegistration] -> IO a) -> IO a
withRootTools True = withFixture asked
withRootTools False = withFixture asked{fxRefs = [("middle", Just False), ("other", Nothing)]}

-- | Loads the fixture tree and hands the caller the root's registered tools.
withFixture :: Fixture -> ([ToolRegistration] -> IO a) -> IO a
withFixture fixture action = withFixtureNode fixture $ \root -> readTVarIO root.osNodeTools >>= action

-- | Loads the fixture tree and hands the caller its root.
withFixtureNode :: Fixture -> (OSAgentNode -> IO a) -> IO a
withFixtureNode fixture action =
    withSystemTempDirectory "narrowing-tree" $ \dir -> do
        rootFile <- writeFixture dir fixture
        let deps = defaultAgentDeps NoApiKeysFile
            props =
                Props
                    { apiKeys = NoApiKeysFile
                    , apiKeysFile = "/nonexistent-api-keys-file.json"
                    , rootAgentFile = rootFile
                    , interactiveTracer = nullTracer
                    , agentToTool = OneShotTool.turnAgentRuntimeIntoIOTool nullTracer deps
                    , sessionCatalog = emptyCatalog
                    , processParams = Map.empty
                    , templateLibraries = standardLibraries
                    }
        withAgentTree props $ \case
            Errors errs -> assertFailure ("expected the tree to load, got: " <> show errs)
            Initialized tree -> action tree.osTreeRoot

findToolNamed :: Text -> [ToolRegistration] -> Maybe ToolRegistration
findToolNamed name regs = find (\r -> toolNameOf r == name) regs
  where
    toolNameOf r = let ToolName n = toolDescriptionName (declareTool r) in n

callTool :: ToolRegistration -> Aeson.Value -> IO Aeson.Value
callTool reg args = do
    result <- toolRun (innerTool reg) nullTracer testCtx args
    case result of
        BlobToolSuccess _ bs _ -> case Aeson.eitherDecodeStrict bs of
            Right v -> pure v
            Left err -> assertFailure ("describe_agent did not return JSON: " <> err <> " (" <> show bs <> ")")
        other -> assertFailure ("expected a successful call, got: " <> show other)
  where
    testCtx = mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> error "portal not used")

field :: Text -> Aeson.Value -> Aeson.Value
field k (Aeson.Object o) = maybe (error ("missing field " <> Text.unpack k)) id (KeyMap.lookup (fromText k) o)
field _ v = error ("expected an object, got: " <> show v)

hasField :: Text -> Aeson.Value -> Bool
hasField k (Aeson.Object o) = KeyMap.member (fromText k) o
hasField _ _ = False

describeAgentTests :: TestTree
describeAgentTests =
    testGroup
        "describe_agent"
        [ testCase "root gets prompt_agent_middle and describe_agent" $
            withRootTools True $ \tools -> do
                assertBool "prompt_agent_middle is registered" (Just () == (const () <$> findToolNamed "io_prompt_agent_middle" tools))
                assertBool "describe_agent is registered" (Just () == (const () <$> findToolNamed "io_describe_agent" tools))
        , testCase "describe_agent on an unknown slug tells the model" $
            withRootTools True $ \tools ->
                case findToolNamed "io_describe_agent" tools of
                    Nothing -> assertFailure "describe_agent not registered"
                    Just reg -> do
                        result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["slug" Aeson..= ("nope" :: Text)])
                        case result of
                            BlobToolSuccess _ bs _ -> assertBool "mentions the unknown slug" ("nope" `Text.isInfixOf` Text.pack (show bs))
                            other -> assertFailure ("expected a successful call, got: " <> show other)
        , testCase "describe_agent on a narrowable helper shows its open parameter, recursively" $
            withRootTools True $ \tools ->
                case findToolNamed "io_describe_agent" tools of
                    Nothing -> assertFailure "describe_agent not registered"
                    Just reg -> do
                        json <- callTool reg (Aeson.object ["slug" Aeson..= ("middle" :: Text)])
                        field "slug" json @?= Aeson.String "middle"
                        case field "helpers" json of
                            Aeson.Array helpers -> case Vector.toList helpers of
                                [grandchild] -> do
                                    field "slug" grandchild @?= Aeson.String "grandchild"
                                    case field "parameters" grandchild of
                                        Aeson.Array ps -> case Vector.toList ps of
                                            [p] -> field "bound" p @?= Aeson.Bool False
                                            other -> assertFailure ("expected one parameter, got: " <> show other)
                                        other -> assertFailure ("expected an array of parameters, got: " <> show other)
                                other -> assertFailure ("expected one helper (grandchild), got: " <> show other)
                            other -> assertFailure ("expected an array of helpers, got: " <> show other)
        , testCase "describe_agent on a non-narrowable helper shows only its announce" $
            withRootTools False $ \tools ->
                case findToolNamed "io_describe_agent" tools of
                    Nothing -> assertFailure "describe_agent not registered"
                    Just reg -> do
                        json <- callTool reg (Aeson.object ["slug" Aeson..= ("middle" :: Text)])
                        field "slug" json @?= Aeson.String "middle"
                        field "narrowable" json @?= Aeson.Bool False
                        assertBool "no 'helpers' key when refused" (not (hasField "helpers" json))
        ]
  where
    ctx0 = mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> error "portal not used")

-------------------------------------------------------------------------------
-- derive_agent, end to end against a loaded tree (§8.4)
-------------------------------------------------------------------------------

deriveAgentTests :: TestTree
deriveAgentTests =
    testGroup
        "derive_agent"
        [ testCase "root gets derive_agent alongside describe_agent" $
            withRootTools True $ \tools ->
                assertBool "derive_agent is registered" (Just () == (const () <$> findToolNamed "io_derive_agent" tools))
        , testCase "deriving a narrowing for a known, narrowable helper stores it" $
            withRootTools True $ \tools ->
                case findToolNamed "io_derive_agent" tools of
                    Nothing -> assertFailure "derive_agent not registered"
                    Just reg -> do
                        json <- callTool reg (Aeson.object ["from" Aeson..= ("middle" :: Text), "slug" Aeson..= ("cached" :: Text)])
                        field "stored" json @?= Aeson.Bool True
                        field "from" json @?= Aeson.String "middle"
                        field "slug" json @?= Aeson.String "cached"
        , testCase "deriving against an unknown helper tells the model" $
            withRootTools True $ \tools ->
                case findToolNamed "io_derive_agent" tools of
                    Nothing -> assertFailure "derive_agent not registered"
                    Just reg -> do
                        result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["from" Aeson..= ("nope" :: Text), "slug" Aeson..= ("cached" :: Text)])
                        case result of
                            BlobToolSuccess _ bs _ -> assertBool "mentions the unknown helper" ("nope" `Text.isInfixOf` Text.pack (show bs))
                            other -> assertFailure ("expected a successful call, got: " <> show other)
        , testCase "deriving against a non-narrowable helper is refused" $
            withRootTools False $ \tools ->
                case findToolNamed "io_derive_agent" tools of
                    Nothing -> assertFailure "derive_agent not registered"
                    Just reg -> do
                        result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["from" Aeson..= ("middle" :: Text), "slug" Aeson..= ("cached" :: Text)])
                        case result of
                            BlobToolSuccess _ bs _ -> assertBool "says not narrowable" ("not narrowable" `Text.isInfixOf` Text.pack (show bs))
                            other -> assertFailure ("expected a successful call, got: " <> show other)
        , testCase "prompt_agent_<slug> with an unknown 'as' tells the model to derive it first" $
            withRootTools True $ \tools ->
                case findToolNamed "io_prompt_agent_middle" tools of
                    Nothing -> assertFailure "prompt_agent_middle not registered"
                    Just reg -> do
                        result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["what" Aeson..= ("hi" :: Text), "as" Aeson..= ("nope" :: Text)])
                        case result of
                            BlobToolSuccess _ bs _ -> do
                                let msg = Text.pack (show bs)
                                assertBool "mentions the unknown narrowing" ("nope" `Text.isInfixOf` msg)
                                assertBool "points at derive_agent" ("derive_agent" `Text.isInfixOf` msg)
                            other -> assertFailure ("expected a successful call, got: " <> show other)
        , testCase "prompt_agent_<slug> refuses 'as' when the helper is not narrowable" $
            withRootTools False $ \tools ->
                case findToolNamed "io_prompt_agent_middle" tools of
                    Nothing -> assertFailure "prompt_agent_middle not registered"
                    Just reg -> do
                        result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["what" Aeson..= ("hi" :: Text), "as" Aeson..= ("cached" :: Text)])
                        case result of
                            BlobToolSuccess _ bs _ -> assertBool "says not narrowable" ("not narrowable" `Text.isInfixOf` Text.pack (show bs))
                            other -> assertFailure ("expected a successful call, got: " <> show other)
        ]
  where
    ctx0 = mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> error "portal not used")

-------------------------------------------------------------------------------
-- What the model is offered
-------------------------------------------------------------------------------

-- | Every tool of the root with the names of its arguments, sorted by name.
offered :: [ToolRegistration] -> [(Text, [Text])]
offered regs =
    sort
        [ (name, map propertyKey (toolDescriptionParamProperties td))
        | td <- map declareTool regs
        , let ToolName name = toolDescriptionName td
        ]

offeredTests :: TestTree
offeredTests =
    testGroup
        "what the model is offered"
        [ testCase "nothing said: the request alone, no describe_agent or derive_agent" $
            withFixture unsaid{fxFound = True} $ \tools ->
                nub (offered tools) @?= [("io_prompt_agent_found", closed), ("io_prompt_agent_middle", closed)]
        , testCase "narrowableHelpers: true: every narrowing argument and tool, one helper of the toolDirectory included" $
            withFixture asked{fxFound = True} $ \tools ->
                nub (offered tools) @?= narrowingTools <> [("io_prompt_agent_found", open), ("io_prompt_agent_middle", open)]
        , testCase "nothing said, but one reference says narrowable: true" $
            withFixture unsaid{fxRefs = [("middle", Just True), ("other", Nothing)]} $ \tools ->
                offered tools @?= narrowingTools <> [("io_prompt_agent_middle", open), ("io_prompt_agent_other", closed)]
        , testCase "narrowable: false on the only helper: its request alone, no describe_agent or derive_agent" $
            withFixture asked{fxRefs = [("middle", Just False)]} $ \tools ->
                offered tools @?= [("io_prompt_agent_middle", closed)]
        , testCase "narrowable: false on one of two helpers: only that one loses the arguments" $
            withRootTools False $ \tools ->
                offered tools @?= narrowingTools <> [("io_prompt_agent_middle", closed), ("io_prompt_agent_other", open)]
        , testCase "narrowableHelpers: false: no helper offers it, one of the toolDirectory included" $
            withFixture unsaid{fxRoot = Just False, fxFound = True} $ \tools ->
                nub (offered tools) @?= [("io_prompt_agent_found", closed), ("io_prompt_agent_middle", closed)]
        , testCase "narrowableHelpers: false, but one reference says narrowable: true" $
            withFixture unsaid{fxRoot = Just False, fxRefs = [("middle", Just True), ("other", Nothing)]} $ \tools ->
                offered tools @?= narrowingTools <> [("io_prompt_agent_middle", open), ("io_prompt_agent_other", closed)]
        , testCase "a call that passes bindings, with or as all the same is refused by name, with the setting when no file says false" $
            forM_ [(unsaid, ". Narrowing is off unless the file of agent 'root' sets \"narrowableHelpers\": true"), (unsaid{fxRefs = [("middle", Just False)]}, ""), (unsaid{fxRoot = Just False}, "")] $ \(fixture, setting) ->
                withFixture fixture $ \tools -> case findToolNamed "io_prompt_agent_middle" tools of
                    Nothing -> assertFailure "prompt_agent_middle not registered"
                    Just reg ->
                        forM_ [("bindings", Aeson.toJSON ([] :: [Int])), ("with", Aeson.object []), ("as", "x")] $ \(key, value) -> do
                            result <- toolRun (innerTool reg) nullTracer ctx0 (Aeson.object ["what" Aeson..= ("hi" :: Text), fromText key Aeson..= value])
                            case result of
                                BlobToolSuccess _ bs _ -> bs @?= Text.encodeUtf8 ("agent 'middle' is not narrowable: '" <> key <> "' on this call is refused. Call it without 'bindings', 'with' and 'as'" <> setting)
                                other -> assertFailure ("expected a successful call, got: " <> show other)
        , testCase "describe_agent of an agent above says that narrowableHelpers: false stops there" $
            withFixture asked{fxMiddle = Just False} $ \tools -> case findToolNamed "io_describe_agent" tools of
                Nothing -> assertFailure "describe_agent not registered"
                Just reg -> do
                    json <- callTool reg (Aeson.object ["slug" Aeson..= ("middle" :: Text)])
                    case field "helpers" json of
                        Aeson.Array helpers -> map (field "narrowable") (Vector.toList helpers) @?= [Aeson.Bool False]
                        other -> assertFailure ("expected an array of helpers, got: " <> show other)
        , testCase "a binding from an agent further up reaches a helper of an agent that says nothing, and stops at false" $
            forM_ [(Nothing, ["repo"]), (Just True, ["repo"]), (Just False, [])] $ \(setting, expected) ->
                withFixtureNode asked{fxMiddle = setting} $ \root -> do
                    middleTools <- concat <$> mapM (readTVarIO . osNodeTools) root.osNodeChildren
                    case findToolNamed "io_prompt_agent_grandchild" middleTools of
                        Nothing -> assertFailure "prompt_agent_grandchild not registered"
                        Just reg -> do
                            -- What the runner is asked to start, in place of the helper itself.
                            seen <- newIORef []
                            let ctx =
                                    ctx0
                                        { ctxInheritedBindings = [ScopedBinding (AgentPath ["grandchild"]) Nothing "repo" (Aeson.String "backend") False]
                                        , ctxRunSubagent = Just $ \_ _ narrowing _ -> do
                                            modifyIORef' seen (<> map sbArg narrowing.snHere)
                                            pure (Right (SessionId nil, pure (Right "done")))
                                        }
                            _ <- toolRun (innerTool reg) nullTracer ctx (Aeson.object ["what" Aeson..= ("hi" :: Text)])
                            readIORef seen >>= (@?= expected)
        , testCase "describe_agent of an agent above looks below an agent that says nothing" $
            withFixture asked $ \tools -> case findToolNamed "io_describe_agent" tools of
                Nothing -> assertFailure "describe_agent not registered"
                Just reg -> do
                    json <- callTool reg (Aeson.object ["slug" Aeson..= ("middle" :: Text)])
                    case field "helpers" json of
                        Aeson.Array helpers -> map (hasField "parameters") (Vector.toList helpers) @?= [True]
                        other -> assertFailure ("expected an array of helpers, got: " <> show other)
        , testCase "a call to describe_agent or derive_agent where they are off names the setting" $ do
            forM_ ["io_describe_agent", "io_derive_agent"] $ \name -> do
                let msg = toolNotFoundMessage [] name ["io_prompt_agent_middle"]
                assertBool (Text.unpack msg) ("\"narrowableHelpers\": true" `Text.isInfixOf` msg)
            toolNotFoundMessage [] "io_describe_agent" ["bash_ls"] @?= "Tool not found: io_describe_agent. Registered tools: bash_ls."
        , testCase "check names the agents that look written for narrowing and don't ask for it" $ do
            let needs fixture = withFixtureNode fixture narrowingNeeds
                setting = "; narrowing helpers is off unless the agent file sets \"narrowableHelpers\": true"
                unfilled = "agent middle: nothing fills the required parameter(s) gh_token of its helper grandchild (a \"with\" in the reference would)" <> setting
            needs unsaid >>= (@?= [unfilled])
            needs unsaid{fxMiddle = Just True} >>= (@?= [])
            needs unsaid{fxMiddle = Just False} >>= (@?= [])
            needs unsaid{fxPrompt = "use describe_agent", fxMiddle = Just True}
                >>= (@?= ["agent root: it names describe_agent, which it does not have" <> setting])
            needs asked{fxPrompt = "use describe_agent", fxMiddle = Just True} >>= (@?= [])
            needs unsaid{fxPrompt = "use describe_agent", fxRoot = Just False, fxMiddle = Just True} >>= (@?= [])
        , testCase "narrowableHelpers round-trips, is left out when unset, and must be a boolean" $ do
            let agentJson extra = Aeson.object (["slug" Aeson..= ("a" :: Text), "apiKeyId" Aeson..= ("" :: Text), "flavor" Aeson..= ("OpenAIv1" :: Text), "modelUrl" Aeson..= ("u" :: Text), "modelName" Aeson..= ("m" :: Text), "announce" Aeson..= ("" :: Text), "systemPrompt" Aeson..= ([] :: [Text])] <> extra)
                parseAgent :: Aeson.Value -> Either String Agent
                parseAgent = Aeson.eitherDecode . Aeson.encode
            fmap Base.narrowableHelpers (parseAgent (agentJson ["narrowableHelpers" Aeson..= False]) >>= parseAgent . Aeson.toJSON) @?= Right (Just False)
            fmap (hasField "narrowableHelpers" . Aeson.toJSON) (parseAgent (agentJson [])) @?= Right False
            case parseAgent (agentJson ["narrowableHelpers" Aeson..= ("no" :: Text)]) of
                Left err -> assertBool err ("narrowableHelpers" `Text.isInfixOf` Text.pack err)
                Right _ -> assertFailure "a text was taken for a boolean"
        ]
  where
    closed = ["what"]
    open = ["what", "bindings", "with", "as"]
    narrowingTools = [("io_derive_agent", ["from", "slug", "bindings", "with"]), ("io_describe_agent", ["slug"])]
    ctx0 = mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) (\_ _ -> error "portal not used")
