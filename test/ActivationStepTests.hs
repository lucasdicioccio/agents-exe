{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The meta tools through the steps of a session: what a model that turns
toolgroups on and off gets back, and which tools its next request offers.
A scripted model, on every way a session runs.
-}
module ActivationStepTests (tests) where

import Control.Concurrent.STM (atomically, writeTVar)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (silent)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (newConvId, testNode)
import RunnerTests (expectRight, message, testHost, waitUntil)
import System.Agents.AgentFactory
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..), HelperRef (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Loop (run)
import System.Agents.ToolRegistration (ToolRegistration (..), registerIOScriptInLLM)
import System.Agents.Tools.Activation (Activation (..))
import qualified System.Agents.Tools.IO as IOTools

tests :: TestTree
tests =
    testGroup
        "Toolgroups through a session"
        [ testGroup name [testCase what (check runner) | (what, check) <- cases]
        | (name, runner) <- runners
        ]
  where
    cases =
        [ ("the only group, on and off", onlyGroupTest)
        , ("several groups", severalGroupsTest)
        , ("a group's tool, in the round that turns the group on or off", sameRoundTest)
        , ("a group that is already on or off, or that does not exist", noChangeTest)
        ]

-------------------------------------------------------------------------------
-- What the model gets
-------------------------------------------------------------------------------

onlyGroupTest :: Runner -> Assertion
onlyGroupTest runner = do
    seen <- runner ["a"] [[activate "a"], [use "a"], [deactivate "a"], [use "a"], [activate "a"], [use "a"]]
    map fst seen
        @?= [ ["meta_activate_tool", "meta_discover_tools"]
            , ["meta_deactivate_tool", "meta_discover_tools", "io_a"]
            , ["meta_deactivate_tool", "meta_discover_tools", "io_a"]
            , ["meta_activate_tool", "meta_discover_tools"]
            , ["meta_activate_tool", "meta_discover_tools"]
            , ["meta_deactivate_tool", "meta_discover_tools", "io_a"]
            , ["meta_deactivate_tool", "meta_discover_tools", "io_a"]
            ]
    map (map short . snd) seen
        @?= [[], ["Toolgroup 'a' activated"], ["ran a"], ["Toolgroup 'a' deactivated"], ["not found"], ["Toolgroup 'a' activated"], ["ran a"]]

severalGroupsTest :: Runner -> Assertion
severalGroupsTest runner = do
    seen <- runner ["a", "b"] [[activate "a"], [activate "b"], [use "a", use "b"], [deactivate "a"], [use "a", use "b"], [deactivate "b"]]
    map (map short . snd) seen
        @?= [ []
            , ["Toolgroup 'a' activated"]
            , ["Toolgroup 'b' activated"]
            , ["ran a", "ran b"]
            , ["Toolgroup 'a' deactivated"]
            , ["not found", "ran b"]
            , ["Toolgroup 'b' deactivated"]
            ]
    fst (last seen) @?= ["meta_activate_tool", "meta_discover_tools"]

sameRoundTest :: Runner -> Assertion
sameRoundTest runner = do
    seen <- runner ["a"] [[activate "a", use "a"], [use "a", deactivate "a"], [use "a"]]
    map (map short . snd) seen
        @?= [[], ["Toolgroup 'a' activated", "ran a"], ["ran a", "Toolgroup 'a' deactivated"], ["not found"]]

noChangeTest :: Runner -> Assertion
noChangeTest runner = do
    seen <- runner ["a", "b"] [[activate "a"], [activate "a"], [deactivate "b"], [activate "c"], [deactivate "c"]]
    map snd seen
        @?= [ []
            , ["Toolgroup 'a' activated"]
            , ["Toolgroup 'a' activated"]
            , ["Toolgroup 'b' deactivated"]
            , ["Error: Unknown toolgroup 'c'. Available: a, b"]
            , ["Error: Unknown toolgroup 'c'. Available: a, b"]
            ]

short :: Text -> Text
short t
    | "Tool not found: " `Text.isInfixOf` t = "not found"
    | otherwise = t

-------------------------------------------------------------------------------
-- Ways to run a session
-------------------------------------------------------------------------------

{- | Runs an agent that has one on-demand tool per given group, with a model
that makes the given calls, one round each. Returns, for each request to the
model, the names of the tools it offers and the results of the last round.
-}
type Runner = [Text] -> [[(Text, Text)]] -> IO [([Text], [Text])]

runners :: [(String, Runner)]
runners =
    [ ("one-shot", factoryRunner RootAgent "{}")
    , ("one-shot, asynchronous", factoryRunner RootAgent "{\"executionMode\": \"asynchronous\"}")
    , ("a sub-agent", \groups rounds -> newConvId >>= \parent -> factoryRunner (SubAgent parent []) "{}" groups rounds)
    , ("a session of a server", serverRunner)
    , ("a helper of a server's session", helperRunner CallReturn)
    , ("a detached helper of a server's session", helperRunner CallDetached)
    ]

factoryRunner :: AgentRole -> String -> Runner
factoryRunner role config groups rounds = do
    node <- groupsNode config groups
    (model, requests) <- scripted rounds
    convId <- newConvId
    agent <- buildAgent silent (defaultAgentDeps NoApiKeysFile){adCompletion = Just (const model)} role convId node
    sid <- newSessionId
    sPrompt <- agent.sysPrompt
    sTools <- agent.sysTools
    sess <- newSessionFromPrompt sid sPrompt sTools (UserQuery "go" [])
    _ <- run convId agent sess
    reverse <$> readIORef requests

serverRunner :: Runner
serverRunner groups rounds = do
    node <- groupsNode "{}" groups
    (model, requests) <- scripted rounds
    host <- testHost [node] (const model)
    withSessionRunner host $ \runner -> do
        _ <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
        waitUntil $ (== length rounds + 1) . length <$> readIORef requests
    reverse <$> readIORef requests

helperRunner :: CallMode -> Runner
helperRunner mode groups rounds = do
    helper <- groupsNode "{\"slug\": \"helper\"}" groups
    lead0 <- testNode "{\"slug\": \"lead\"}"
    let lead = lead0{osNodeChildren = [helper]}
    (leadModel, _) <- scripted [[("io_prompt_agent_helper", "{\"what\": \"go\"}")]]
    (helperModel, requests) <- scripted rounds
    host <- testHost [lead] $ \node ->
        if Base.slug node.osNodeConfig == "helper" then helperModel else leadModel
    agentId <- AgentId <$> nextRandom
    atomically $ writeTVar lead.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps helper "lead" agentId (HelperRef Nothing Base.NarrowingOffered [mode] ReportFinal Nothing)]
    withSessionRunner host $ \runner -> do
        _ <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
        waitUntil $ (== length rounds + 1) . length <$> readIORef requests
    reverse <$> readIORef requests

groupsNode :: String -> [Text] -> IO OSAgentNode
groupsNode config groups = do
    node <- testNode config
    atomically $ writeTVar node.osNodeTools (map groupTool groups)
    pure node

-- | The tool @io_{group}@, offered while its group is on.
groupTool :: Text -> ToolRegistration
groupTool group = reg{toolActivation = Just (OnDemandActivated group)}
  where
    reg = registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription group "a tool") go) []
    go _ctx (_ :: Aeson.Value) = pure (Text.encodeUtf8 ("ran " <> group))

activate, deactivate, use :: Text -> (Text, Text)
activate group = ("meta_activate_tool", "{\"toolgroup\": \"" <> group <> "\"}")
deactivate group = ("meta_deactivate_tool", "{\"toolgroup\": \"" <> group <> "\"}")
use group = ("io_" <> group, "{}")

{- | A model that makes these calls, one round each, then answers, and what
each request to it had (the last one first). The tool a detached helper has
of its own is left out.
-}
scripted :: [[(Text, Text)]] -> IO (Completion, IORef [([Text], [Text])])
scripted rounds = do
    left <- newIORef (zip [0 :: Int ..] rounds)
    requests <- newIORef []
    let model :: Completion
        model completion = do
            modifyIORef' requests ((filter (/= "io_message_parent") (map toolName completion.completeTools), map (responseText . snd) completion.completeToolResponses) :)
            next <- atomicModifyIORef' left (\r -> (drop 1 r, take 1 r))
            pure $ case next of
                [(n, calls)] -> (LlmResponse Nothing Nothing Aeson.Null Nothing, zipWith (toCall n) [0 :: Int ..] calls)
                _ -> (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])
    when (any null rounds) $ assertFailure "a round without a call ends the session"
    pure (model, requests)
  where
    toolName (SystemTool (V0 _)) = "?"
    toolName (SystemTool (V1 d)) = d.name
    responseText (TextResponse t) = t
    responseText other = Text.pack (show other)
    toCall n i (name, args) =
        LlmToolCall $
            Aeson.object
                [ ("id", Aeson.String (Text.pack ("c" <> show n <> "-" <> show i)))
                , ("type", "function")
                , ("function", Aeson.object [("name", Aeson.String name), ("arguments", Aeson.String args)])
                ]
