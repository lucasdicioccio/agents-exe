{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a session may type itself and what it may only choose from a list
("System.Agents.SessionValues"), on a real server over agent files, with a
local HTTP server for the model's and the in-memory session sandbox.
-}
module SessionValuesServerTests (sessionValuesServerTests) where

import Control.Exception (displayException, try)
import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.IORef (readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text.IO
import Network.HTTP.Types (status307)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Prod.Tracer (Tracer (..))
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.Server (ServerFlags (..), serverFlags)
import System.Agents.Host
import System.Agents.SessionSandbox.Backend (SandboxHostId (..))
import System.Agents.SessionSandbox.Fake (FakeSandbox (..), fakeSandbox)
import System.Agents.SessionSandbox.Manager (SandboxConfig (..), defaultSandboxConfig)
import System.Agents.SessionValues
import TypedKeyServerTests

sessionValuesServerTests :: TestTree
sessionValuesServerTests =
    testGroup
        "what a session may type (--session-values-listed)"
        [ testGroup "every kind, in every way" [testCase (Text.unpack kind) (kindTest kind) | kind <- ["model_url", "image", "directory", "network", "network (sandbox)", "command"]]
        , testCase "a value that only chooses what the file does is refused when the session is created" chooserTest
        , testCase "a typed address gets the session's own key, or none" ownKeyTest
        , testCase "a typed address never gets a stored key: the operator's, an owner's, a helper's" storedKeyTest
        , testCase "a typed address outside the pattern is refused" patternTest
        , testCase "no redirect is followed from a typed address, with a key or without" redirectTest
        , testCase "a typed image stays within --session-sandbox-images" imageTest
        , testCase "a kept session is looked at again after a restart with other rules or another file" restartTest
        , testCase "a file read again is under the rules too" reloadTest
        , testCase "GET /v1/server says the rules" serverTest
        , testCase "the command line" flagsTest
        , testCase "typed images need --session-sandbox-images" imagesNeededTest
        ]

-------------------------------------------------------------------------------
-- Every kind
-------------------------------------------------------------------------------

{- | A file that uses the value @v@ for one kind of thing: directly, through a
function, joined with text and in a helper's file. Without rules it works. With
them it is left out, unless @v@ has a closed list; the other agents are there.
-}
kindTest :: Text -> Assertion
kindTest kind = withBench $ \b -> do
    _ <- writeDumpTool b
    fake <- fakeSandbox (SandboxHostId "here") "default"
    let (value, used, kindShown) = case kind of
            "model_url" -> (b.bLlm, \e -> [("modelUrl", e)], "model_url")
            "image" -> ("img/one", \e -> [("sessionSandbox", "{image: " <> e <> "}")], "image")
            "directory" -> (Text.pack b.bDir, \e -> [("fileSandboxes", "{p: $a.sandbox({allow: [$a.dir(" <> e <> ")]})}")], "directory")
            "network" -> ("example.com", \e -> [("builtinToolboxes", "[$a.lua-toolbox({name: \"lua\", allowedHosts: [" <> e <> "]})]")], "network")
            "network (sandbox)" -> ("none", \e -> [("sessionSandbox", "{image: \"img/one\", net: " <> e <> "}")], "network")
            _ -> (Text.pack (b.bDir </> "tools" </> "dump.sh"), \e -> [("bashToolboxes", "[$a.tool({path: " <> e <> "})]")], "command" :: Text)
        ways = [("direct", "$ctx.v"), ("function", "$same($ctx.v)"), ("joined", "\"`$ctx.v`\"")] :: [(Text, Text)]
        list = "!constraint(\"one-of\", $ctx.v, [\"" <> value <> "\"])"
        -- Only some words are accepted there, so the file has to propose one.
        open = if kind == "network (sandbox)" then "!constraint(\"proposed\", $ctx.v, [\"private\"])" else ""
        names = [(way <> end, constraint) | way <- map fst ways <> ["helper"], (end, constraint) <- [("-typed", ""), ("-listed", list)]]
    forM_ ways $ \(way, e) -> forM_ [("-typed", ""), ("-listed", list)] $ \(end, constraint) ->
        template b (way <> end) (if Text.null constraint then open else constraint) (used e)
    forM_ [("-typed", ""), ("-listed", list)] $ \(end, constraint) -> do
        -- The root reads the value too, for its prompt only.
        template b ("helper" <> end) (if Text.null constraint then open else constraint) [("extraAgents", "[{slug: \"below" <> end <> "\", path: \"below" <> end <> ".tramaj\"}]")]
        template b ("below" <> end) "" (used "$same($ctx.v)")
    template b "plain" "" []
    let files = map fst names <> ["plain"]
        host rules c = c{hcSessionValues = rules, hcSessionSandbox = Just (sandboxes fake ["img/*"])}
        create call slug = call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= value] []))
    serveTemplates b files (host Nothing) $ \call -> do
        (_, agents) <- call "GET" "/v1/agents" Nothing
        slugsOf agents @?= files'sorted files
        forM_ (map fst names) $ \name -> do
            (status, view) <- create call name
            assertEqual (Text.unpack name <> " without the option: " <> show view) (201, "idle") (status, textField "status" view)
            (_, agent) <- call "GET" ("/v1/agents/" <> name) Nothing
            map (textField "input") (arrayField "template_parameters" agent) @?= [if "-listed" `Text.isSuffixOf` name then "choice" else "text"]
            assertBool (show (name, agent)) (Aeson.String kindShown `elem` concatMap (arrayField "used_for") (arrayField "template_parameters" agent))
    writeFile (b.bDir </> "server.log") ""
    serveTemplates b files (host (Just listedOnly)) $ \call -> do
        (_, agents) <- call "GET" "/v1/agents" Nothing
        slugsOf agents @?= files'sorted ([n | (n, c) <- names, not (Text.null c)] <> ["plain"])
        forM_ [n | (n, c) <- names, not (Text.null c)] $ \name -> do
            (status, view) <- create call name
            assertEqual (Text.unpack name <> " from its list: " <> show view) (201, "idle") (status, textField "status" view)
        (plain, _) <- create call "plain"
        plain @?= 201
    logged <- Text.IO.readFile (b.bDir </> "server.log")
    forM_ [n | (n, c) <- names, Text.null c] $ \name ->
        case [l | l <- Text.lines logged, "agents.file_not_loaded" `Text.isInfixOf` l, (name <> ".tramaj") `Text.isInfixOf` l] of
            [line] -> assertBool (Text.unpack line) ("'v'" `Text.isInfixOf` line && "--session-values-listed" `Text.isInfixOf` line)
            other -> assertFailure (Text.unpack name <> ": expected one log line, got " <> show other)
  where
    files'sorted = Aeson.toJSON . foldr insertSorted []
    insertSorted x xs = takeWhile (< x) xs <> [x] <> dropWhile (< x) xs
    slugsOf = \agents -> case agents of
        Aeson.Array _ -> Aeson.toJSON (foldr insertSorted [] (map (textField "slug") (arrayField "a" (Aeson.object ["a" .= agents]))))
        _ -> Aeson.Null

chooserTest :: Assertion
chooserTest = withBench $ \b -> do
    createDirectoryIfMissing True (b.bDir </> "one")
    createDirectoryIfMissing True (b.bDir </> "two")
    let dir name = "\"" <> Text.pack (b.bDir </> name) <> "\""
    template b "chooser" "" [("toolDirectory", "branch(" <> dir "one" <> ", eq($ctx.v, \"open sesame\"), " <> dir "two" <> ")")]
    serveTemplates b ["chooser"] (\c -> c{hcSessionValues = Just listedOnly}) $ \call -> do
        (harmless, _) <- call "POST" "/v1/sessions" (Just (session "chooser" ["v" .= ("hello" :: Text)] []))
        harmless @?= 201
        (chosen, err) <- call "POST" "/v1/sessions" (Just (session "chooser" ["v" .= ("open sesame" :: Text)] []))
        (chosen, field "error" err) @?= (422, "template_failed")
        says err ["'v'", "--session-values-listed", "toolDirectory"]

-------------------------------------------------------------------------------
-- Addresses and keys
-------------------------------------------------------------------------------

anyUrl :: HostConfig -> HostConfig
anyUrl c = c{hcSessionValues = Just listedOnly{svrModelUrls = Just AnyUrl}}

ownKeyTest :: Assertion
ownKeyTest = withBench $ \b -> do
    template b "keyed" "" keyed
    template b "keyless" "" [("modelUrl", "$ctx.v")]
    template b "lead" "" (keyed <> [("toolCallPolicyConfig", "{default: {tag: \"runSync\"}, rules: []}"), ("systemPrompt", "[\"You are lead `$ctx.v`\"]"), ("extraAgents", "[{slug: \"same\", path: \"same.tramaj\"}]")])
    template b "same" "" keyed
    serveTemplates b ["keyed", "keyless", "lead"] anyUrl $ \call -> do
        (_, agent) <- call "GET" "/v1/agents/keyed" Nothing
        map (field "input") (arrayField "template_parameters" agent) @?= ["text"]
        (withKey, view) <- call "POST" "/v1/sessions?wait=true" (Just (session "keyed" ["v" .= b.bLlm] ["llm_key" .= keyA]))
        (withKey, field "status" view) @?= (201, "idle")
        seenKeys b >>= (@?= [Just ("Bearer " <> Text.encodeUtf8 keyA)])
        (missing, _) <- call "POST" "/v1/sessions?wait=true" (Just (session "keyed" ["v" .= b.bLlm] []))
        assertBool ("no key given: " <> show missing) (missing >= 400)
        writeIORef b.bSeen []
        (without, view2) <- call "POST" "/v1/sessions?wait=true" (Just (session "keyless" ["v" .= b.bLlm] []))
        (without, field "status" view2) @?= (201, "idle")
        seenKeys b >>= (@?= [Nothing])
        writeIORef b.bSeen []
        (led, _) <- call "POST" "/v1/sessions?wait=true" (Just (sessionSaying "call same" "lead" ["v" .= b.bLlm] ["llm_key" .= keyA]))
        led @?= 201
        keys <- seenKeys b
        assertBool ("the helper at the same address used the session's key: " <> show keys) (length keys >= 3 && all (== Just ("Bearer " <> Text.encodeUtf8 keyA)) keys)

storedKeyTest :: Assertion
storedKeyTest = withBench $ \b -> do
    writeFile (b.bDir </> "keys.json") "{\"keys\": [{\"id\": \"op\", \"value\": \"operator-key-0001\"}]}"
    writeFile (b.bDir </> "alice.json") "{\"keys\": [{\"id\": \"op\", \"value\": \"alice-own-key-0001\"}]}"
    let stored = [("modelUrl", "$ctx.v"), ("apiKeyId", "\"op\"")]
        keys c = c{hcApiKeysFile = Just (b.bDir </> "keys.json")}
        owners c = (keys c){hcOwnerApiKeysFiles = [("alice", b.bDir </> "alice.json")]}
    template b "stored" "" stored
    template b "below-stored" "" stored
    template b "lead" "" [("extraAgents", "[{slug: \"below-stored\", path: \"below-stored.tramaj\"}]")]
    -- Nothing wrong to be seen until the value is there.
    template b "late" "" [("modelUrl", "$ctx.v"), ("apiKeyId", "branch(\"\", eq($ctx.v, \"" <> b.bLlm <> "\"), \"op\")")]
    template b "fixed" "" [("apiKeyId", "\"op\"")]
    -- What works today: the file's author lets a session say where the key goes.
    serveTemplates b ["stored"] keys $ \call -> do
        (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (session "stored" ["v" .= b.bLlm] []))
        (status, field "status" view) @?= (201, "idle")
        seenKeys b >>= (@?= [Just "Bearer operator-key-0001"])
    forM_ [keys, owners] $ \config -> do
        writeIORef b.bSeen []
        writeFile (b.bDir </> "server.log") ""
        serveTemplates b ["stored", "lead", "late", "fixed"] (anyUrl . config) $ \call -> do
            forM_ ["stored", "lead"] $ \slug -> do
                (status, err) <- call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= b.bLlm] []))
                (slug, status, field "error" err) @?= (slug, 422, "template_failed")
                says err ["'v'", "a typed address never gets a key stored on the server", "--session-typed-model-urls"]
                (listed, _) <- call "GET" ("/v1/agents/" <> slug) Nothing
                listed @?= 404
            (late, err) <- call "POST" "/v1/sessions?wait=true" (Just (session "late" ["v" .= b.bLlm] []))
            (late, field "error" err) @?= (422, "template_failed")
            seenKeys b >>= (@?= [])
            -- An address of the file still gets the key.
            (fixed, view) <- call "POST" "/v1/sessions?wait=true" (Just (session "fixed" ["v" .= ("x" :: Text)] []))
            (fixed, field "status" view) @?= (201, "idle")
            length <$> seenKeys b >>= (@?= 1)
        logged <- Text.IO.readFile (b.bDir </> "server.log")
        assertBool (Text.unpack logged) ("a typed address never gets a key stored on the server" `Text.isInfixOf` logged)

patternTest :: Assertion
patternTest = withBench $ \b -> do
    bound <- either (assertFailure . Text.unpack) pure (parseUrlBound [b.bLlm])
    let hostPort = Text.dropEnd 3 (Text.drop 7 b.bLlm)
    template b "keyless" "" [("modelUrl", "$ctx.v")]
    template b "joined" "" [("modelUrl", "\"http://`$ctx.v`/v1\"")]
    serveTemplates b ["keyless", "joined"] (\c -> c{hcSessionValues = Just listedOnly{svrModelUrls = Just bound}}) $ \call -> do
        forM_ [("keyless", b.bLlm), ("joined", hostPort)] $ \(slug, v) -> do
            (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= v] []))
            (status, field "status" view) @?= (201, "idle")
        writeIORef b.bSeen []
        forM_ [("keyless", "http://127.0.0.1:1/v1"), ("keyless", "https" <> Text.drop 4 b.bLlm), ("keyless", Text.dropEnd 3 b.bLlm), ("keyless", "http://u:p@" <> hostPort <> "/v1"), ("joined", hostPort <> "@127.0.0.1:1"), ("joined", "127.0.0.1:1/x")] $ \(slug, v) -> do
            (status, err) <- call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= (v :: Text)] []))
            assertEqual (Text.unpack v) (422, "template_failed") (status, field "error" err)
            says err ["'v'", "--session-typed-model-urls"]
        seenKeys b >>= (@?= [])

redirectTest :: Assertion
redirectTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen ->
    testWithApplication (pure (\_ respond -> respond (Wai.responseLBS status307 [("Location", Text.encodeUtf8 otherUrl <> "/chat/completions")] ""))) $ \port -> do
        template b "keyed" "" keyed
        template b "keyless" "" [("modelUrl", "$ctx.v")]
        serveTemplates b ["keyed", "keyless"] anyUrl $ \call ->
            forM_ [("keyed", ["llm_key" .= keyA]), ("keyless", [])] $ \(slug, params) -> do
                (_, view) <- call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= localUrl port] params))
                (slug, field "status" view) @?= (slug, "failed")
        readIORef otherSeen >>= (@?= 0)

-------------------------------------------------------------------------------
-- Images, restarts, what the server says
-------------------------------------------------------------------------------

imageTest :: Assertion
imageTest = withBench $ \b -> do
    fake <- fakeSandbox (SandboxHostId "here") "default"
    template b "boxed" "" [("sessionSandbox", "{image: $ctx.v}")]
    let typedImages images c = c{hcSessionValues = Just listedOnly{svrImages = True}, hcSessionSandbox = Just (sandboxes fake images)}
    serveTemplates b ["boxed"] (typedImages ["img/*", "dir:*"]) $ \call -> do
        (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (session "boxed" ["v" .= ("img/two:1" :: Text)] []))
        (status, field "status" view) @?= (201, "idle")
        forM_ [("other/one", "--session-sandbox-images"), ("dir:/etc", "--session-typed-images"), ("img/../other", "--session-typed-images"), ("--privileged", "--session-typed-images")] $ \(image, option) -> do
            (refused, err) <- call "POST" "/v1/sessions" (Just (session "boxed" ["v" .= (image :: Text)] []))
            assertEqual (Text.unpack image) (422, "template_failed") (refused, field "error" err)
            says err ["'v'", option, image]

restartTest :: Assertion
restartTest = withBench $ \b -> do
    createDirectoryIfMissing True (b.bDir </> "one")
    let dir = Text.pack (b.bDir </> "one")
        -- The stand-ins do not show it, so that the file is there with the rules.
        uses = [("toolDirectory", "branch(null, eq($ctx.v, \"" <> dir <> "\"), $ctx.v)")]
        again call sid = call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("say again" :: Text)]))
        create call slug v = do
            (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (session slug ["v" .= (v :: Text)] []))
            (status, field "status" view) @?= (201, "idle")
            pure (textField "session_id" view)
    template b "dirs" "" uses
    template b "urls" "" [("modelUrl", "$ctx.v")]
    (dirs, urls) <- serveTemplates b ["dirs", "urls"] id $ \call -> (,) <$> create call "dirs" dir <*> create call "urls" b.bLlm
    writeIORef b.bSeen []
    serveTemplates b ["dirs", "urls"] anyUrl $ \call -> do
        (refused, err) <- again call dirs
        (refused, field "error" err) @?= (422, "template_failed")
        says err ["'v'", "--session-values-listed"]
        (forked, _) <- call "POST" ("/v1/sessions/" <> dirs <> "/fork") (Just (Aeson.object []))
        forked @?= 201
        seenKeys b >>= (@?= [])
        (fine, _) <- again call urls
        fine @?= 200
    -- The value is no choice of the list the file has now.
    template b "urls" "!constraint(\"one-of\", $ctx.v, [\"http://127.0.0.1:1/v1\"])" [("modelUrl", "$ctx.v")]
    writeIORef b.bSeen []
    serveTemplates b ["urls"] (\c -> c{hcSessionValues = Just listedOnly}) $ \call -> do
        (refused, err) <- again call urls
        (refused, field "error" err) @?= (422, "template_failed")
        seenKeys b >>= (@?= [])

reloadTest :: Assertion
reloadTest = withBench $ \b -> do
    template b "first" "" []
    template b "second" "" [("toolDirectory", "$ctx.v")]
    let files = [b.bDir </> "first.tramaj", b.bDir </> "second.tramaj"]
        cfg = (defaultHostConfig files Nothing (b.bDir </> "agents.db")){hcSessionValues = Just listedOnly}
    withHost cfg (Tracer (const (pure ()))) $ \host -> do
        let there slug = maybe False (const True) <$> lookupTemplateAgent host slug
            leftOut slug = maybe False ("--session-values-listed" `Text.isInfixOf`) <$> whyLeftOut host slug
            readAgain = reloadAgentFiles host (const (pure ())) files
        (,) <$> there "second" <*> leftOut "second" >>= (@?= (False, True))
        -- One that breaks them now keeps its last good version, one that is mended is there.
        template b "first" "" [("toolDirectory", "$ctx.v")]
        template b "second" "!constraint(\"one-of\", $ctx.v, [\"/nowhere\"])" [("toolDirectory", "$ctx.v")]
        _ <- readAgain
        kept <- lookupTemplateAgent host "first"
        fmap (("toolDirectory" `Text.isInfixOf`) . (.taSource)) kept @?= Just False
        (,) <$> there "second" <*> leftOut "second" >>= (@?= (True, False))
    serveTemplates b ["first", "second"] (\c -> c{hcSessionValues = Just listedOnly}) $ \call -> do
        (_, agents) <- call "GET" "/v1/agents" Nothing
        map (textField "slug") (elements agents) @?= ["second"]
  where
    elements = \case
        Aeson.Array items -> foldr (:) [] items
        _ -> []

serverTest :: Assertion
serverTest = withBench $ \b -> do
    template b "plain" "" []
    serveTemplates b ["plain"] id $ \call -> do
        (_, server) <- call "GET" "/v1/server" Nothing
        assertBool (show server) ("session_value_rules" `elem` arrayField "features" server)
        field "session_values" server @?= Aeson.Null
        seen <- call "POST" "/v1/sessions?wait=true" (Just (session "plain" ["v" .= ("x" :: Text)] []))
        fst seen @?= 201
    serveTemplates b ["plain"] anyUrl $ \call -> do
        (_, server) <- call "GET" "/v1/server" Nothing
        field "session_values" server @?= Aeson.object [(Key.fromText k, v) | (k, v) <- [("model_url", "typed"), ("image", "list"), ("directory", "list"), ("network", "list"), ("command", "list"), ("key", "list")]]

flagsTest :: Assertion
flagsTest = do
    let rulesOf args = sfSessionValues <$> getParseResult (execParserPure defaultPrefs (info (serverFlags "x.db") mempty) args)
    rulesOf [] @?= Just Nothing
    rulesOf ["--session-values-listed"] @?= Just (Just listedOnly)
    rulesOf ["--session-typed-images"] @?= Just (Just listedOnly{svrImages = True})
    rulesOf ["--session-typed-model-urls", "any"] @?= Just (Just listedOnly{svrModelUrls = Just AnyUrl})
    fmap (fmap (fmap (`addressAllowed` "https://b.example/v1")) . fmap svrModelUrls) (rulesOf ["--session-typed-model-urls", "https://a.example", "--session-typed-model-urls", "https://b.example/v1"]) @?= Just (Just (Just (Right True)))
    rulesOf ["--session-typed-model-urls", "*"] @?= Nothing

imagesNeededTest :: Assertion
imagesNeededTest = withBench $ \b -> do
    fake <- fakeSandbox (SandboxHostId "here") "default"
    template b "plain" "" []
    let started images = try (serveTemplates b ["plain"] (\c -> c{hcSessionValues = Just listedOnly{svrImages = True}, hcSessionSandbox = Just (sandboxes fake images)}) (\call -> fst <$> call "GET" "/healthz" Nothing))
    started ["*"] >>= either (\e -> assertFailure (show (e :: HostError))) (@?= 200)
    started [] >>= either (\e -> assertBool (displayException (e :: HostError)) ("--session-sandbox-images" `Text.isInfixOf` Text.pack (displayException e))) (const (assertFailure "it started"))

-------------------------------------------------------------------------------
-- Files and requests
-------------------------------------------------------------------------------

{- | An agent file that reads @v@, with these fields, each a piece of the
template, next to or instead of the usual ones.
-}
template :: Bench -> Text -> Text -> [(Text, Text)] -> IO ()
template b slug constraint fields =
    Text.IO.writeFile (b.bDir </> Text.unpack slug <> ".tramaj") . Text.unlines $
        [ "@a=import(\"agents\", {}).vals"
        , "@same=(x) => $x"
        , constraint
        , "$a.agent({slug: \"" <> slug <> "\""
        ]
            <> ["  , " <> k <> ": " <> v | (k, v) <- fields <> [d | d@(k, _) <- usual, k `notElem` map fst fields]]
            <> ["})"]
  where
    usual =
        [ ("apiKeyId", "\"\"")
        , ("flavor", "\"OpenAIv1\"")
        , ("modelUrl", "\"" <> b.bLlm <> "\"")
        , ("modelName", "\"mock\"")
        , ("announce", "\"t\"")
        , ("systemPrompt", "[\"You are a test `$ctx.v`\"]")
        , ("mcpServers", "[]")
        , ("parameters", "[{name: \"v\"}, {name: \"llm_key\", secret: true, scope: \"session\", required: false}]")
        ]

keyed :: [(Text, Text)]
keyed = [("modelUrl", "$ctx.v"), ("apiKeyParam", "\"llm_key\""), ("parameters", "[{name: \"v\"}, {name: \"llm_key\", secret: true, scope: \"session\"}]")]

serveTemplates :: Bench -> [Text] -> (HostConfig -> HostConfig) -> (Call -> IO a) -> IO a
serveTemplates b slugs adjust = serveFiles b (\c -> adjust c{hcAgentFiles = [b.bDir </> Text.unpack s <> ".tramaj" | s <- slugs]})

sandboxes :: FakeSandbox -> [Text] -> SessionSandboxSetup
sandboxes fake images = SessionSandboxSetup (const fake.fsBackend) (Just "here") defaultSandboxConfig{scImages = images}

session :: Text -> [(Key.Key, Aeson.Value)] -> [(Key.Key, Aeson.Value)] -> Aeson.Value
session = sessionSaying "hi"

sessionSaying :: Text -> Text -> [(Key.Key, Aeson.Value)] -> [(Key.Key, Aeson.Value)] -> Aeson.Value
sessionSaying prompt slug values params = Aeson.object ["agent" .= slug, "prompt" .= ("say " <> prompt), "template_params" .= Aeson.object values, "params" .= Aeson.object params]

says :: Aeson.Value -> [Text] -> Assertion
says err parts = forM_ parts $ \part -> assertBool ("expected " <> show part <> " in " <> show err) (part `Text.isInfixOf` textField "message" err)

-- | The @Authorization@ header of each request the model's server got.
seenKeys :: Bench -> IO [Maybe ByteString]
seenKeys b = map (fmap ByteString.copy . fst) <$> readIORef b.bSeen
