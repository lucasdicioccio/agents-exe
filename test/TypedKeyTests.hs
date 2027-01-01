{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The LLM key a person types for a session (@apiKeyParam@): what an agent
file may say, what is accepted as a key, and how it is blanked. The server's
side, with the search for leaks, is in @agents-server-tests@.
-}
module TypedKeyTests (tests) where

import Control.Exception (displayException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Host (HostError (..), defaultHostConfig, hostFileAgents, withHost)
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.TypedKey

tests :: TestTree
tests =
    testGroup
        "LLM key typed by the person (apiKeyParam)"
        [ testCase "an agent that only its model call reads the key of loads" acceptedTest
        , testCase "refused at load: another key, another kind of parameter, another reader" refusedTest
        , testCase "refused at load: a parent's \"with\" naming its helper's key" withTest
        , testCase "what is accepted as a key" parseTest
        , testCase "the key is blanked in text, bytes and JSON" redactTest
        , testCase "streamed: neither the key nor a masked one passes, however it is cut" streamedTest
        ]

keyText :: Text
keyText = "sk-sk-fake-Zq7Canary"

key :: OpenAI.ApiKey
key = OpenAI.ApiKey (Text.encodeUtf8 keyText)

acceptedTest :: Assertion
acceptedTest = load [("a", agent [])] >>= either (assertFailure . displayException) (@?= ["a"])

refusedTest :: Assertion
refusedTest =
    forM_ cases $ \(name, extra, expected) ->
        load [("a", agent extra)] >>= \case
            Right _ -> assertFailure (name <> ": loaded")
            Left e -> assertBool (name <> ": " <> displayException e) (expected `isInfixOf` displayException e)
  where
    param fields = [("parameters", Aeson.toJSON [Aeson.object ([("name", "llm_key"), ("secret", Aeson.Bool True), ("scope", "session")] <> fields)])]
    cases =
        [ ("a key of the file too", [("apiKeyId", "main")], "apiKeyId")
        , ("not declared", [("parameters", Aeson.toJSON ([] :: [Text]))], "not one of the agent's parameters")
        , ("not secret", param [("secret", Aeson.Bool False)], "\"secret\": true")
        , ("not session scope", param [("scope", "message")], "\"scope\": \"session\"")
        , ("optional", param [("required", Aeson.Bool False)], "\"required\": false")
        , ("a budget reading it", [("budget", Aeson.object [("bucket", Aeson.object [("param", "llm_key")])])], "")
        ]

withTest :: Assertion
withTest = do
    let ref extra = [("extraAgents", Aeson.toJSON [Aeson.object ([("slug", "helper"), ("path", "helper.json")] <> extra)])]
        with = [("with", Aeson.object [("llm_key", Aeson.object [("tag", "Literal"), ("contents", Aeson.String "sk-fake-literal")])])]
    load [("lead", agent (ref [])), ("helper", agent [])] >>= either (assertFailure . displayException) (@?= ["lead"])
    load [("lead", agent (ref with)), ("helper", agent [])] >>= \case
        Right _ -> assertFailure "loaded"
        Left e -> assertBool (displayException e) ("llm_key" `isInfixOf` displayException e && not ("sk-fake-literal" `isInfixOf` displayException e))

parseTest :: Assertion
parseTest = do
    fmap OpenAI.revealApiKey (parseTypedKey (Aeson.String (" " <> keyText <> "\n"))) @?= Just (Text.encodeUtf8 keyText)
    forM_ [Aeson.Null, Aeson.Number 12345678, "", "short", "has a space", "line\nbreak-key", "quote\"quote", "back\\slash", "caf\233-key-1234", Aeson.String (Text.replicate 4097 "a")] $ \v ->
        assertBool (show v) (maybe True (const False) (parseTypedKey v))

redactTest :: Assertion
redactTest = do
    redactKey key ("a " <> keyText <> keyText <> " b") @?= "a <redacted><redacted> b"
    redactKey key ("wrong key: " <> Text.take 18 keyText <> "***") @?= "wrong key: <redacted>***"
    redactKey key ("a key starts with " <> Text.take 8 keyText) @?= "a key starts with " <> Text.take 8 keyText
    redactCutKey key ("boom " <> Text.take 12 keyText <> "... (truncated)") @?= "boom ... (truncated)"
    redactCutKey key ("boom " <> keyText <> " s... (truncated)") @?= "boom <redacted> ... (truncated)"
    redactKeyBytes key (Text.encodeUtf8 ("a " <> keyText <> keyText <> " b")) @?= "a <redacted><redacted> b"
    redactKeyValue key (Aeson.object [("x", Aeson.toJSON [Aeson.String keyText, Aeson.Number 1]), ("y", Aeson.object [("k", Aeson.String ("Bearer " <> keyText))])])
        @?= Aeson.object [("x", Aeson.toJSON [Aeson.String "<redacted>", Aeson.Number 1]), ("y", Aeson.object [("k", "Bearer <redacted>")])]

-- | A text cut in pieces of any length comes out as 'redactKey' has it.
streamedTest :: Assertion
streamedTest =
    forM_ ["a " <> keyText <> keyText <> " b", keyText, "sk-sk-" <> keyText, "wrong: " <> Text.take 18 keyText <> "*** no", "ends as it starts: " <> Text.take 8 keyText] $ \text ->
        forM_ [1 .. Text.length text] $ \n -> do
            out <- newIORef []
            (onDelta, flush) <- redactingDeltas key (\t -> modifyIORef' out (<> [t]))
            mapM_ onDelta (Text.chunksOf n text)
            flush
            got <- Text.concat <$> readIORef out
            got @?= redactKey key text
            assertBool "no key" (not (Text.take 16 keyText `Text.isInfixOf` got))

-------------------------------------------------------------------------------

agent :: [(KeyMap.Key, Aeson.Value)] -> Text -> Aeson.Value
agent extra slug =
    Aeson.object
        [ ("tag", "OpenAIAgentDescription")
        ,
            ( "contents"
            , Aeson.Object . KeyMap.union (KeyMap.fromList extra) $
                KeyMap.fromList
                    [ ("slug", Aeson.String slug)
                    , ("apiKeyId", "")
                    , ("apiKeyParam", "llm_key")
                    , ("flavor", "OpenAIv1")
                    , ("modelUrl", "http://127.0.0.1:1/v1")
                    , ("modelName", "m")
                    , ("announce", "a")
                    , ("systemPrompt", Aeson.toJSON ["s" :: Text])
                    , ("mcpServers", Aeson.toJSON ([] :: [Text]))
                    , ("parameters", Aeson.toJSON [Aeson.object [("name", "llm_key"), ("secret", Aeson.Bool True), ("scope", "session")]])
                    ]
            )
        ]

-- | Start a host on the first agent: the slugs it serves, or why it did not start.
load :: [(Text, Text -> Aeson.Value)] -> IO (Either HostError [Text])
load agents = withSystemTempDirectory "typed-key" $ \dir -> do
    let file slug = dir </> (Text.unpack slug <> ".json")
    forM_ agents $ \(slug, json) -> Aeson.encodeFile (file slug) (json slug)
    try (withHost (defaultHostConfig [file (fst (head' agents))] Nothing (dir </> "host.db")) silent (fmap Map.keys . hostFileAgents))
  where
    head' = \case
        (x : _) -> x
        [] -> error "no agent"
