{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where an agent calls its model, asked before a key is given, and the
address a session expects (@expected_model_address@), on a real server with
two local HTTP servers standing for two models'.
-}
module ModelAddressServerTests (modelAddressServerTests) where

import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import Data.Char (isAlpha)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text.IO
import Network.HTTP.Types (status307)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Host
import TypedKeyServerTests

modelAddressServerTests :: TestTree
modelAddressServerTests =
    testGroup
        "where an agent calls its model"
        [ testCase "the list says which values the address depends on, and asking gives the one a run calls" askTest
        , testCase "a value that picks the model or the key is one of them, one that picks a helper's file leaves it open" pickTest
        , testCase "asking follows the rules of creating a session, creates none and shows no credentials" askRulesTest
        , testCase "another address than expected: refused before anything is sent or created" refuseTest
        , testCase "the expectation holds after a restart with another agent file, whatever starts the run" changedFileTest
        , testCase "a resume sets the expectation, to where the agent calls now" resumeTest
        , testCase "no redirect is followed while an address is expected" redirectTest
        , testCase "a helper with the same key is held to the address, one with another key is not" helperTest
        , testCase "a fork keeps the expectation, and a session cannot go on as an agent elsewhere" forkContinueTest
        ]

-------------------------------------------------------------------------------
-- Asking
-------------------------------------------------------------------------------

askTest :: Assertion
askTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    template b "pick" (oneOf "where" ["a", "b"]) [("modelUrl", "branch(\"" <> b.bLlm <> "\", eq($ctx.where, \"b\"), \"" <> otherUrl <> "\")"), ("systemPrompt", "[\"You help `$ctx.who`\"]")]
    template b "fixed" "" [("systemPrompt", "[\"You help `$ctx.who`\"]")]
    serveTemplates b ["pick", "fixed"] id $ \call -> do
        (_, server) <- call "GET" "/v1/server" Nothing
        mapM_ (\f -> assertBool (show server) (f `elem` arrayField "features" server)) ["model_address", "expected_model_address"]
        pick <- listed call "pick"
        (field "address" pick, field "depends_on" pick, field "determined" pick) @?= (Aeson.Null, Aeson.toJSON ["where" :: Text], Aeson.Bool True)
        fixed <- listed call "fixed"
        (field "address" fixed, field "depends_on" fixed, field "determined" fixed) @?= (Aeson.String b.bLlm, Aeson.toJSON ([] :: [Text]), Aeson.Bool True)
        (field "helpers" fixed, field "helpers_complete" fixed) @?= (Aeson.toJSON ([] :: [Text]), Aeson.Bool True)
        forM_ [("a", b.bLlm), ("b", otherUrl)] $ \(v, url) -> do
            writeIORef b.bSeen []
            writeIORef otherSeen 0
            (status, answer) <- ask call "pick" ["where" .= (v :: Text), "who" .= ("Ada" :: Text)]
            (status, field "address" answer, field "determined" answer) @?= (200, Aeson.String url, Aeson.Bool True)
            requests b otherSeen >>= (@?= (0, 0))
            (created, view) <- create call "pick" ["where" .= (v :: Text), "who" .= ("Ada" :: Text)] ["expected_model_address" .= field "address" answer]
            (created, field "status" view, field "expected_model_address" view) @?= (201, "idle", Aeson.String url)
            requests b otherSeen >>= (@?= if url == b.bLlm then (1, 0) else (0, 1))

pickTest :: Assertion
pickTest = withBench $ \b -> withSecondLlm $ \otherUrl _ -> do
    keysFile b
    template b "table" ("@models={m: {url: \"" <> b.bLlm <> "\", name: \"m\"}, n: {url: \"" <> otherUrl <> "\", name: \"n\"}}") [("modelUrl", "lookup($models, $ctx.model, $models.m).url"), ("modelName", "lookup($models, $ctx.model, $models.m).name"), ("systemPrompt", "[\"`$ctx.who`\"]")]
    -- The same address whichever model is picked.
    template b "shared" ("@models={m: {url: \"" <> b.bLlm <> "\", name: \"m\"}, n: {url: \"" <> b.bLlm <> "\", name: \"n\"}}") [("modelUrl", "lookup($models, $ctx.model, $models.m).url"), ("modelName", "lookup($models, $ctx.model, $models.m).name")]
    template b "here" "" [("apiKeyId", "\"k\""), ("slug", "\"helper\"")]
    template b "there" "" [("apiKeyId", "\"k\""), ("modelUrl", "\"" <> otherUrl <> "\""), ("slug", "\"helper\"")]
    template b "files" (oneOf "file" ["here", "there"]) [("apiKeyId", "\"k\""), ("systemPrompt", "[\"`$ctx.who`\"]"), ("extraAgents", "[{slug: \"helper\", path: \"`$ctx.file`.tramaj\"}]")]
    template b "key" "" [("apiKeyId", "branch(\"k\", eq($ctx.who, \"me\"), \"k2\")")]
    serveTemplates b ["table", "shared", "files", "key"] (\c -> c{hcApiKeysFile = Just (b.bDir </> "keys.json")}) $ \call -> do
        forM_ [("table", ["model"], True), ("key", ["who"], True), ("shared", [], True), ("files", ["file", "who"], False)] $ \(slug, params, determined) -> do
            told <- listed call slug
            (slug, field "depends_on" told, field "determined" told) @?= (slug, Aeson.toJSON (params :: [Text]), Aeson.Bool determined)
        -- Which files there are to follow is not known before the value is: said, not guessed.
        told <- listed call "files"
        (field "address" told, field "helpers_complete" told) @?= (Aeson.Null, Aeson.Bool False)
        (_, files) <- ask call "files" ["file" .= ("there" :: Text), "who" .= ("x" :: Text)]
        field "address" files @?= Aeson.String b.bLlm
        map (\h -> (textField "agent" h, textField "address" h, field "same_key" h)) (arrayField "helpers" files) @?= [("helper", otherUrl, Aeson.Bool True)]

askRulesTest :: Assertion
askRulesTest = withBench $ \b -> do
    template b "one" (oneOf "where" ["a"]) [("modelUrl", "\"http://user:hidden-word@127.0.0.1:1/v1?key=hidden-word\""), ("systemPrompt", "[\"`$ctx.where` `$ctx.who`\"]")]
    serveTemplates b ["one"] id $ \call -> do
        let errorOf (status, err) = (status, textField "error" err)
        errorOf <$> ask call "none" [] >>= (@?= (404, "unknown_agent"))
        errorOf <$> ask call "one" [] >>= (@?= (422, "template_params_required"))
        errorOf <$> ask call "one" ["where" .= ("a" :: Text), "who" .= ("x" :: Text), "more" .= ("x" :: Text)] >>= (@?= (422, "unknown_template_params"))
        (refused, created) <- (,) <$> ask call "one" ["where" .= ("z" :: Text), "who" .= ("x" :: Text)] <*> create call "one" ["where" .= ("z" :: Text), "who" .= ("x" :: Text)] []
        errorOf refused @?= errorOf created
        fst refused @?= 422
        (status, answer) <- ask call "one" ["where" .= ("a" :: Text), "who" .= ("x" :: Text)]
        (status, field "address" answer) @?= (200, "http://127.0.0.1:1/v1")
        told <- listed call "one"
        mapM_ (\v -> assertBool (Text.unpack (shown v)) (not ("hidden-word" `Text.isInfixOf` shown v))) [answer, told]
        sessions call >>= (@?= 0)
        (wrong, _) <- call "GET" "/v1/agents/one/model-address" Nothing
        wrong @?= 405

-------------------------------------------------------------------------------
-- Expecting
-------------------------------------------------------------------------------

refuseTest :: Assertion
refuseTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    template b "keyed" "" keyed
    serveTemplates b ["keyed"] id $ \call -> do
        let withKey expected = create call "keyed" ["who" .= ("x" :: Text)] (["params" .= Aeson.object ["llm_key" .= keyA]] <> ["expected_model_address" .= e | e <- expected])
        (status, err) <- withKey [otherUrl]
        (status, field "error" err, field "expected" err, field "actual" err) @?= (409, "model_address_mismatch", Aeson.String otherUrl, Aeson.String b.bLlm)
        forM_ ["", "model", b.bLlm <> "?key=x", "http://u:p@127.0.0.1/v1"] $ \bad -> do
            (bad', invalid) <- withKey [bad]
            (bad', field "error" invalid) @?= (422, "invalid_expected_model_address")
        sessions call >>= (@?= 0)
        requests b otherSeen >>= (@?= (0, 0))
        (right, view) <- withKey [b.bLlm <> "/"]
        (right, field "status" view, field "expected_model_address" view) @?= (201, "idle", Aeson.String b.bLlm)
        -- Without one, and with null, nothing changes.
        (plain, unheld) <- create call "keyed" ["who" .= ("x" :: Text)] ["params" .= Aeson.object ["llm_key" .= keyA], "expected_model_address" .= Aeson.Null]
        (plain, field "status" unheld, field "expected_model_address" unheld) @?= (201, "idle", Aeson.Null)
        requests b otherSeen >>= (@?= (2, 0))

changedFileTest :: Assertion
changedFileTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    let params = ["params" .= Aeson.object ["llm_key" .= keyA]]
    template b "keyed" "" keyed
    sid <- serveTemplates b ["keyed"] id $ \call ->
        textField "session_id" . snd <$> create call "keyed" ["who" .= ("x" :: Text)] (("expected_model_address" .= b.bLlm) : params)
    writeIORef b.bSeen []
    template b "keyed" "" (("modelUrl", "\"" <> otherUrl <> "\"") : keyed)
    serveTemplates b ["keyed"] id $ \call -> do
        let on = "/v1/sessions/" <> sid
            refused (status, err) = (status, textField "error" err, textField "expected" err, textField "actual" err)
            mismatch = (409, "model_address_mismatch", b.bLlm, otherUrl)
        forM_
            [ ("POST", "/messages", ["prompt" .= ("say more" :: Text)] <> params)
            , ("POST", "/resume", params)
            , ("POST", "/continue", ["compact" .= True] <> params)
            , ("PUT", "/params", params)
            ]
            $ \(method, path, body) -> do
                answer <- call method (on <> path) (Just (Aeson.object body))
                (path, refused answer) @?= (path, mismatch)
        (_, view) <- call "GET" on Nothing
        -- The message that was refused is not there, nor is the key kept.
        (field "set" (field "llm_key" view), length (arrayField "turns" (field "session" view))) @?= (Aeson.Bool False, 2)
        requests b otherSeen >>= (@?= (0, 0))
        -- The client that looks again says so.
        (resumed, _) <- call "POST" (on <> "/messages?wait=true") (Just (Aeson.object (["prompt" .= ("say more" :: Text), "run" .= ("none" :: Text)] <> params)))
        resumed @?= 409
        (moved, held) <- call "POST" (on <> "/resume?wait=true") (Just (Aeson.object (("expected_model_address" .= otherUrl) : params)))
        (moved, field "expected_model_address" held) @?= (200, Aeson.String otherUrl)
    template b "keyed" "" keyed
    writeIORef otherSeen 0
    serveTemplates b ["keyed"] id $ \call -> do
        (status, err) <- call "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object (["prompt" .= ("say more" :: Text)] <> params)))
        (status, field "expected" err) @?= (409, Aeson.String otherUrl)
        requests b otherSeen >>= (@?= (0, 0))

resumeTest :: Assertion
resumeTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    template b "plain" "" []
    serveTemplates b ["plain"] id $ \call -> do
        (_, made) <- create call "plain" ["who" .= ("x" :: Text)] ["run" .= ("none" :: Text)]
        let on = "/v1/sessions/" <> textField "session_id" made
        (wrong, err) <- call "POST" (on <> "/resume") (Just (Aeson.object ["expected_model_address" .= otherUrl]))
        (wrong, field "error" err) @?= (409, "model_address_mismatch")
        requests b otherSeen >>= (@?= (0, 0))
        -- Refused, it is not kept.
        (_, view) <- call "GET" on Nothing
        field "expected_model_address" view @?= Aeson.Null
        (right, held) <- call "POST" (on <> "/resume?wait=true") (Just (Aeson.object ["expected_model_address" .= b.bLlm]))
        (right, field "status" held, field "expected_model_address" held) @?= (200, "idle", Aeson.String b.bLlm)
        (again, _) <- call "POST" (on <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("say more" :: Text)]))
        again @?= 200
        requests b otherSeen >>= (@?= (2, 0))

redirectTest :: Assertion
redirectTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen ->
    testWithApplication (pure (\_ respond -> respond (Wai.responseLBS status307 [("Location", Text.encodeUtf8 otherUrl <> "/chat/completions")] ""))) $ \port -> do
        keysFile b
        template b "stored" "" [("modelUrl", "\"" <> localUrl port <> "\""), ("apiKeyId", "\"k\"")]
        template b "keyless" "" [("modelUrl", "\"" <> localUrl port <> "\"")]
        serveTemplates b ["stored", "keyless"] (\c -> c{hcApiKeysFile = Just (b.bDir </> "keys.json")}) $ \call -> do
            forM_ ["stored", "keyless"] $ \slug -> do
                (_, view) <- create call slug ["who" .= ("x" :: Text)] ["expected_model_address" .= localUrl port]
                (slug, field "status" view) @?= (slug, "failed")
                -- Kept with the session, and read before each request: a resume cannot do otherwise.
                (_, again) <- call "POST" ("/v1/sessions/" <> textField "session_id" view <> "/resume?wait=true") (Just (Aeson.object []))
                (slug, field "status" again) @?= (slug, "failed")
            readIORef otherSeen >>= (@?= 0)
            -- As before, for a session that expects nothing.
            (_, view) <- create call "stored" ["who" .= ("x" :: Text)] []
            field "status" view @?= "idle"
            readIORef otherSeen >>= (@?= 1)

helperTest :: Assertion
helperTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    keysFile b
    let ref slug = "{slug: \"" <> slug <> "\", path: \"" <> slug <> ".tramaj\"}"
        lead slug helper = template b slug "" [("slug", "\"lead\""), ("apiKeyId", "\"k\""), ("extraAgents", "[" <> ref helper <> "]")]
        keys c = c{hcApiKeysFile = Just (b.bDir </> "keys.json")}
        runs slug file = do
            writeIORef b.bSeen []
            writeIORef otherSeen 0
            serveFiles b (\c -> keys c{hcAgentFiles = [b.bDir </> file <> ".tramaj"]}) $ \call -> do
                (status, view) <- create call "lead" ["who" .= ("x" :: Text)] ["prompt" .= ("say call " <> slug :: Text), "expected_model_address" .= b.bLlm]
                (status, field "status" view) @?= (201, "idle")
                -- Whatever starts it: here the client, on the helper's own session.
                (_, below) <- call "GET" ("/v1/sessions?parent=" <> textField "session_id" view) Nothing
                pure (view, map (textField "session_id") (arrayField "sessions" below))
    lead "lead-same" "same"
    lead "lead-other" "other"
    template b "same" "" [("apiKeyId", "\"k\""), ("modelUrl", "\"" <> otherUrl <> "\""), ("systemPrompt", "[\"You are a helper\"]")]
    template b "other" "" [("apiKeyId", "\"k2\""), ("modelUrl", "\"" <> otherUrl <> "\""), ("systemPrompt", "[\"You are a helper\"]")]
    (view, _) <- runs "same" "lead-same"
    assertBool ("the lead is told why: " <> show view) (b.bLlm `Text.isInfixOf` shown view && otherUrl `Text.isInfixOf` shown view)
    requests b otherSeen >>= (@?= (2, 0))
    (_, children) <- runs "other" "lead-other"
    requests b otherSeen >>= (@?= (2, 1))
    length children @?= 1
    -- The helper that was fine goes to the lead's key now: its session still knows.
    template b "other" "" [("apiKeyId", "\"k\""), ("modelUrl", "\"" <> otherUrl <> "\""), ("systemPrompt", "[\"You are a helper\"]")]
    writeIORef otherSeen 0
    serveFiles b (\c -> keys c{hcAgentFiles = [b.bDir </> "lead-other.tramaj"]}) $ \call ->
        forM_ children $ \sid -> do
            (status, err) <- call "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object ["prompt" .= ("say help" :: Text)]))
            (status, field "error" err) @?= (409, "model_address_mismatch")
    readIORef otherSeen >>= (@?= 0)

forkContinueTest :: Assertion
forkContinueTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    plainAgent b "here" b.bLlm
    plainAgent b "there" otherUrl
    serveFiles b (\c -> c{hcAgentFiles = [b.bDir </> "here.json", b.bDir </> "there.json"]}) $ \call -> do
        (_, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= ("here" :: Text), "prompt" .= ("say hi" :: Text), "expected_model_address" .= b.bLlm]))
        let on = "/v1/sessions/" <> textField "session_id" view
            post path body = call "POST" path (Just (Aeson.object body))
        (status, err) <- post (on <> "/continue") ["agent" .= ("there" :: Text), "prompt" .= ("say go" :: Text)]
        (status, field "error" err) @?= (409, "model_address_mismatch")
        (_, fork) <- post (on <> "/fork") ["agent" .= ("there" :: Text)]
        field "expected_model_address" fork @?= Aeson.String b.bLlm
        let forked = "/v1/sessions/" <> textField "session_id" fork
        (refused, _) <- post (forked <> "/messages") ["prompt" .= ("say go" :: Text)]
        refused @?= 409
        requests b otherSeen >>= (@?= (1, 0))
        -- A compaction stays within it, and its archive keeps it.
        (compacted, _) <- post (on <> "/continue") ["compact" .= True]
        compacted @?= 200
        (_, done) <- call "GET" (on <> "?wait=true") Nothing
        field "expected_model_address" done @?= Aeson.String b.bLlm

-------------------------------------------------------------------------------
-- Help
-------------------------------------------------------------------------------

requests :: Bench -> IORef Int -> IO (Int, Int)
requests b other = (,) . length <$> (readIORef b.bSeen :: IO [(Maybe ByteString, ByteString)]) <*> readIORef other

listed :: Call -> Text -> IO Aeson.Value
listed call slug = field "model_address" . snd <$> call "GET" ("/v1/agents/" <> slug) Nothing

ask :: Call -> Text -> [(Key.Key, Aeson.Value)] -> IO (Int, Aeson.Value)
ask call slug values = call "POST" ("/v1/agents/" <> slug <> "/model-address") (Just (Aeson.object ["template_params" .= Aeson.object values]))

create :: Call -> Text -> [(Key.Key, Aeson.Value)] -> [(Key.Key, Aeson.Value)] -> IO (Int, Aeson.Value)
create call slug values more =
    call "POST" "/v1/sessions?wait=true" (Just (Aeson.object (["agent" .= slug, "template_params" .= Aeson.object values] <> ["prompt" .= ("say hi" :: Text) | "prompt" `notElem` map fst more] <> more)))

sessions :: Call -> IO Int
sessions call = length . arrayField "sessions" . snd <$> call "GET" "/v1/sessions" Nothing

keysFile :: Bench -> IO ()
keysFile b = writeFile (b.bDir </> "keys.json") "{\"keys\": [{\"id\": \"k\", \"value\": \"stored-key-0001\"}, {\"id\": \"k2\", \"value\": \"stored-key-0002\"}]}"

oneOf :: Text -> [Text] -> Text
oneOf name values = "!constraint(\"one-of\", $ctx." <> name <> ", [" <> Text.intercalate ", " ["\"" <> v <> "\"" | v <- values] <> "])"

keyed :: [(Text, Text)]
keyed = [("apiKeyParam", "\"llm_key\"")]

template :: Bench -> Text -> Text -> [(Text, Text)] -> IO ()
template b slug before fields =
    Text.IO.writeFile (b.bDir </> Text.unpack slug <> ".tramaj") . Text.unlines $
        ["@a=import(\"agents\", {}).vals", before, "$a.agent({"]
            <> [Text.intercalate ",\n" ["  " <> k <> ": " <> v | (k, v) <- ("parameters", parameters) : given]]
            <> ["})"]
  where
    given = fields <> [d | d@(k, _) <- usual, k `notElem` map fst fields]
    parameters = "[" <> Text.intercalate ", " (map read' (nub (concatMap names (before : map snd given))) <> ["{name: \"llm_key\", secret: true, scope: \"session\"}" | "apiKeyParam" `elem` map fst fields]) <> "]"
    read' name = "{name: \"" <> name <> "\"}"
    names = map (Text.takeWhile isAlpha) . drop 1 . Text.splitOn "$ctx."
    usual =
        [ ("slug", "\"" <> slug <> "\"")
        , ("apiKeyId", "\"\"")
        , ("flavor", "\"OpenAIv1\"")
        , ("modelUrl", "\"" <> b.bLlm <> "\"")
        , ("modelName", "\"mock\"")
        , ("announce", "\"t\"")
        , ("systemPrompt", "[\"You are lead `$ctx.who`\"]")
        , ("mcpServers", "[]")
        ]

plainAgent :: Bench -> Text -> Text -> IO ()
plainAgent b slug url =
    Aeson.encodeFile (b.bDir </> Text.unpack slug <> ".json") $
        Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= Aeson.object ["slug" .= slug, "apiKeyId" .= ("" :: Text), "flavor" .= ("OpenAIv1" :: Text), "modelUrl" .= url, "modelName" .= ("mock" :: Text), "announce" .= ("t" :: Text), "systemPrompt" .= ["You are " <> slug], "mcpServers" .= ([] :: [Text])]]

serveTemplates :: Bench -> [Text] -> (HostConfig -> HostConfig) -> (Call -> IO a) -> IO a
serveTemplates b slugs adjust = serveFiles b (\c -> adjust c{hcAgentFiles = [b.bDir </> Text.unpack s <> ".tramaj" | s <- slugs]})
