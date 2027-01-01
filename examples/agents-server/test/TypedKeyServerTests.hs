{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | An agent whose LLM key a person types (@apiKeyParam@), end to end: a
real server over a real database directory, against a local HTTP server
standing for the model's, which echoes the key back in every way it can.

The key is a fake with a recognisable middle ('canary'). 'withBench' keeps
all that leaves the server (answers, event streams, log lines, traces,
requests to the model, what a bash tool sees, every file) and fails when
the canary is in any of it.
-}
module TypedKeyServerTests (
    typedKeyServerTests,

    -- * The bench, for others
    Bench (..),
    Call,
    withBench,
    serveFiles,
    withSecondLlm,
    writeDumpTool,
    localUrl,
    keyA,
    shown,
    field,
    textField,
    arrayField,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently, withAsync)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (Header, Method, mkStatus, status200, status307, statusCode)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Prod.Tracer (Tracer (..), runTracer)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getPermissions, listDirectory, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.Api (ServerEnv (..), application, newServerEnv)
import AgentsServer.Auth (authTokensFromList)
import AgentsServer.Log (hostTraceLogger, newHandleLogger, requestLogger)
import System.Agents.Host
import System.Agents.Host.Runner (withSessionRunner)

typedKeyServerTests :: TestTree
typedKeyServerTests =
    testGroup
        "LLM key typed by the person (apiKeyParam)"
        [ testCase "the key reaches the model's server and nothing else, whatever that server echoes" (leakTest False)
        , testCase "the same with --stream-tokens, the key echoed in pieces" (leakTest True)
        , testCase "the leak search finds what it looks for" controlTest
        , testCase "no key, no call: refused on create, after a restart, on a fork, after an idle time" lostKeyTest
        , testCase "two sessions with different keys never mix" twoKeysTest
        , testCase "a refused key is forgotten and asked for again" refusedKeyTest
        , testCase "helpers: the same endpoint gets the key, another endpoint never does" helperTest
        , testCase "continuing with an agent of another endpoint asks for its own key" continueTest
        , testCase "a redirect is not followed with the key" redirectTest
        , testCase "malformed JSON holding a key is not quoted back" malformedTest
        , testCase "an endpoint typed for a session, or stored over the API, never gets a key" endpointTest
        ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

leakTest :: Bool -> Assertion
leakTest streaming = withBench $ \b -> do
    dump <- writeDumpTool b
    writeAgent b "keyed" (b.bLlm) ["toolDirectory" .= (b.bDir </> "tools"), runSync]
    serve b (\c -> c{hcStreamTokens = streaming}) ["keyed"] $ \call -> do
        (_, agent) <- call "GET" "/v1/agents/keyed" Nothing
        field "llm_key" agent @?= Aeson.object ["param" .= ("llm_key" :: Text), "endpoint" .= b.bLlm]
        map (field "name") (arrayField "tools" agent) @?= ["bash_dump"]
        -- What the model's server does is in the prompt: see 'fakeLlm'.
        sids <- mapM (\prompt -> fst <$> start call "keyed" prompt keyA) ["say echo", "say tool", "say boom", "say cut", "say html", "say refuse", "say masked"]
        views <- mapM (\sid -> snd <$> call "GET" ("/v1/sessions/" <> sid) Nothing) sids
        map (field "status") views @?= ["idle", "idle", "failed", "failed", "failed", "failed", "failed"]
        -- the key is blanked where the server echoed it, not dropped with the answer
        assertBool ("the echoed answer is kept without the key: " <> show (views !! 0)) ("your key is Bearer <redacted>" `Text.isInfixOf` shown (views !! 0))
        assertBool ("the bash tool ran: " <> show (views !! 1)) ("server environment" `Text.isInfixOf` shown (views !! 1))
        assertBool "the provider's other errors are kept" ("<redacted> made us fail" `Text.isInfixOf` shown (views !! 2))
        forM_ sids $ \sid -> do
            forM_ ["/pending", "/mail", "/tools"] $ \p -> call "GET" ("/v1/sessions/" <> sid <> p) Nothing
            void $ call "POST" ("/v1/sessions/" <> sid <> "/continue") (Just (Aeson.object ["compact" .= True]))
            waitDone call sid
        -- MCP: the key in a header or in _meta
        let ask n extra = Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (n :: Int), "method" .= ("tools/call" :: Text), "params" .= Aeson.object (["name" .= ("ask_keyed" :: Text), "arguments" .= Aeson.object ["prompt" .= ("say echo" :: Text)]] <> extra)]
        (_, viaMeta) <- call "POST" "/mcp" (Just (ask 1 ["_meta" .= Aeson.object ["agents-exe/params" .= Aeson.object ["llm_key" .= keyA]]]))
        field "isError" (field "result" viaMeta) @?= Aeson.Bool False
        (_, viaHeader) <- callWith b [("Agents-Param-llm_key", Text.encodeUtf8 keyA)] "POST" "/mcp" (Just (ask 2 []))
        field "isError" (field "result" viaHeader) @?= Aeson.Bool False
        -- a key that is refused is not quoted either
        forM_ [Aeson.toJSON (keyA <> " x"), Aeson.toJSON (keyA <> "\""), Aeson.object ["k" .= keyA], "short"] $ \bad -> do
            (status, err) <- call "PUT" ("/v1/sessions/" <> sids !! 0 <> "/params") (Just (Aeson.object ["params" .= Aeson.object ["llm_key" .= bad]]))
            (status, field "error" err) @?= (422, "invalid_params")
        void $ call "GET" "/v1/sessions?limit=50" Nothing
        void $ call "GET" "/v1/agents" Nothing
        void $ call "DELETE" ("/v1/sessions/" <> last sids) Nothing
    seen <- readIORef b.bSeen
    assertBool "the model's server was called" (length seen >= 8)
    assertBool ("every call carried the key: " <> show (map fst seen)) (all ((== Just ("Bearer " <> Text.encodeUtf8 keyA)) . fst) seen)
    dumped <- ByteString.readFile dump
    assertBool "the bash tool ran and dumped its environment" ("PATH=" `ByteString.isInfixOf` dumped && "server environment" `ByteString.isInfixOf` dumped)

-- | The search itself: a marker sent as a prompt is found in every place searched.
controlTest :: Assertion
controlTest = withBench $ \b -> do
    writeAgent b "keyed" b.bLlm []
    serve b id ["keyed"] $ \call -> void $ start call "keyed" ("say CONTROL-MARKER " <> "fine") keyA
    places <- collected b
    let found = [name | (name, bytes) <- places, "CONTROL-MARKER" `ByteString.isInfixOf` bytes]
    forM_ ["HTTP answers", "event stream", "traces", "requests to the model"] $ \name ->
        assertBool (name <> " are searched, found in " <> show found) (name `elem` found)
    assertBool ("the database is searched, found in " <> show found) (any ("agents.db" `Text.isInfixOf`) (map Text.pack found))
    assertBool "the log is searched" (any (\(name, bytes) -> name == "log" && "llm.http" `ByteString.isInfixOf` bytes) places)

lostKeyTest :: Assertion
lostKeyTest = withBench $ \b -> do
    writeAgent b "keyed" b.bLlm []
    let message sid extra = ("POST", "/v1/sessions/" <> sid <> "/messages", Just (Aeson.object (["prompt" .= ("say again" :: Text)] <> extra)))
        go call (m, p, body) = call m (p <> "?wait=true") body
        params = ["params" .= Aeson.object ["llm_key" .= keyA]]
        isSet call sid = field "set" . field "llm_key" . snd <$> call "GET" ("/v1/sessions/" <> sid) Nothing
        calls = length <$> readIORef b.bSeen
    sid <- serve b id ["keyed"] $ \call -> do
        (status, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("keyed" :: Text), "prompt" .= ("say hi" :: Text)]))
        (status, field "error" err) @?= (422, "params_required")
        assertBool "the error names the parameter" ("llm_key" `Text.isInfixOf` shown err)
        calls >>= (@?= 0)
        (sid, view) <- start call "keyed" "say hi" keyA
        field "set" (field "llm_key" view) @?= Aeson.Bool True
        field "params" view @?= Aeson.object []
        -- a fork is another session: it asks
        (_, fork) <- call "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
        let forkSid = textField "session_id" fork
        isSet call forkSid >>= (@?= Aeson.Bool False)
        n <- calls
        (lapsed, _) <- go call (message forkSid [])
        lapsed @?= 409
        calls >>= (@?= n)
        (withKey, answered) <- go call (message forkSid params)
        (withKey, field "status" answered) @?= (200, "idle")
        -- the person takes the key back
        (cleared, _) <- call "PUT" ("/v1/sessions/" <> forkSid <> "/params") (Just (Aeson.object ["params" .= Aeson.object ["llm_key" .= Aeson.Null]]))
        cleared @?= 200
        isSet call forkSid >>= (@?= Aeson.Bool False)
        isSet call sid >>= (@?= Aeson.Bool True)
        pure sid
    -- a restart: same directory, new process state
    serve b (\c -> c{hcLiveSessionTtl = 0.3}) ["keyed"] $ \call -> do
        isSet call sid >>= (@?= Aeson.Bool False)
        n <- calls
        (lapsed, err) <- go call (message sid [])
        (lapsed, field "error" err) @?= (409, "params_required")
        (resumed, _) <- call "POST" ("/v1/sessions/" <> sid <> "/resume") (Just (Aeson.object []))
        resumed @?= 409
        calls >>= (@?= n)
        (put, _) <- call "PUT" ("/v1/sessions/" <> sid <> "/params") (Just (Aeson.object params))
        put @?= 200
        (again, answered) <- go call (message sid [])
        (again, field "status" answered) @?= (200, "idle")
        -- idle for longer than --live-session-ttl
        threadDelay 1_500_000
        isSet call sid >>= (@?= Aeson.Bool False)

twoKeysTest :: Assertion
twoKeysTest = withBench $ \b -> do
    writeAgent b "keyed" b.bLlm []
    serve b id ["keyed"] $ \call -> do
        let person n = (if even n then "ALICE" else "BOB", if even (n :: Int) then keyA else keyB)
        sids <- mapConcurrently (\n -> let (who, key) = person n in fst <$> start call "keyed" ("say slow " <> who) key) [1 .. 8]
        void $ mapConcurrently (\sid -> call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("say more" :: Text)]))) sids
    seen <- readIORef b.bSeen
    length seen @?= 16
    forM_ seen $ \(auth, body) ->
        auth @?= Just ("Bearer " <> Text.encodeUtf8 (if "ALICE" `ByteString.isInfixOf` body then keyA else keyB))

refusedKeyTest :: Assertion
refusedKeyTest = withBench $ \b -> do
    writeAgent b "keyed" b.bLlm []
    serve b id ["keyed"] $ \call -> do
        (sid, view) <- start call "keyed" "say refuse-once" keyA
        field "status" view @?= "failed"
        assertBool ("the reason says to type it again: " <> show (field "status_detail" view)) ("type it again" `Text.isInfixOf` textField "status_detail" view)
        field "set" (field "llm_key" view) @?= Aeson.Bool False
        writeIORef b.bAccept True
        (resumed, answered) <- call "POST" ("/v1/sessions/" <> sid <> "/resume?wait=true") (Just (Aeson.object ["params" .= Aeson.object ["llm_key" .= keyB]]))
        (resumed, field "status" answered) @?= (200, "idle")

helperTest :: Assertion
helperTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    let ref slug = Aeson.object ["slug" .= (slug :: Text), "path" .= (slug <> ".json")]
    writeAgent b "same" b.bLlm []
    writeAgent b "other" otherUrl []
    writeAgent b "lead" b.bLlm ["extraAgents" .= [ref "same", ref "other"], runSync]
    serve b id ["lead"] $ \call -> do
        (_, viaSame) <- start call "lead" "say call same" keyA
        field "status" viaSame @?= "idle"
        assertBool ("the helper answered: " <> show viaSame) ("helper says fine" `Text.isInfixOf` shown viaSame)
        sameCalls <- length <$> readIORef b.bSeen
        sameCalls @?= 3
        (_, viaOther) <- start call "lead" "say call other" keyA
        field "status" viaOther @?= "idle"
        assertBool ("the lead is told why: " <> show viaOther) ("the key a person types" `Text.isInfixOf` shown viaOther)
        -- a session a client creates below another one asks for its own key
        let sid = textField "session_id" viaSame
        (child, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("lead" :: Text), "prompt" .= ("say hi" :: Text), "parent" .= sid]))
        (child, field "error" err) @?= (422, "params_required")
    readIORef otherSeen >>= (@?= 0)

continueTest :: Assertion
continueTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen -> do
    writeAgent b "keyed" b.bLlm []
    writeAgent b "elsewhere" otherUrl []
    serve b id ["keyed", "elsewhere"] $ \call -> do
        (sid, _) <- start call "keyed" "say hi" keyA
        let continue extra = call "POST" ("/v1/sessions/" <> sid <> "/continue") (Just (Aeson.object (["agent" .= ("elsewhere" :: Text), "prompt" .= ("say go" :: Text)] <> extra)))
        (refused, err) <- continue []
        (refused, field "error" err) @?= (422, "params_required")
        readIORef otherSeen >>= (@?= 0)
        (accepted, _) <- continue ["params" .= Aeson.object ["llm_key" .= keyB]]
        accepted @?= 200
        waitDone call sid
        (_, view) <- call "GET" ("/v1/sessions/" <> sid) Nothing
        field "agent" view @?= "elsewhere"
        field "endpoint" (field "llm_key" view) @?= Aeson.String otherUrl
        readIORef otherSeen >>= (@?= 1)

redirectTest :: Assertion
redirectTest = withBench $ \b -> withSecondLlm $ \otherUrl otherSeen ->
    testWithApplication (pure (\_ respond -> respond (Wai.responseLBS status307 [("Location", Text.encodeUtf8 otherUrl <> "/chat/completions")] ""))) $ \port -> do
        writeAgent b "keyed" (localUrl port) []
        serve b id ["keyed"] $ \call -> do
            (_, view) <- start call "keyed" "say hi" keyA
            field "status" view @?= "failed"
        readIORef otherSeen >>= (@?= 0)

malformedTest :: Assertion
malformedTest = withBench $ \b -> do
    writeAgent b "keyed" b.bLlm []
    serve b id ["keyed"] $ \call ->
        forM_ ["/v1/sessions", "/mcp"] $ \path ->
            forM_ ["", "{", "{\"params\": ", "{\"params\": {\"llm_key\": "] $ \before -> do
                (status, _) <- rawCall b [] "POST" path (Just (LByteString.fromStrict (before <> Text.encodeUtf8 keyA <> "\"")))
                status @?= 400
                (alive, _) <- call "GET" "/healthz" Nothing
                alive @?= 200

endpointTest :: Assertion
endpointTest = withBench $ \b -> do
    let template name url constraint =
            writeFile (b.bDir </> name) . Text.unpack $
                Text.unlines
                    [ constraint
                    , "{tag: \"OpenAIAgentDescription\", contents: {"
                    , "  slug: \"" <> Text.takeWhile (/= '.') (Text.pack name) <> "\", apiKeyId: \"\", apiKeyParam: \"llm_key\","
                    , "  flavor: \"OpenAIv1\", modelUrl: " <> url <> ", modelName: \"mock\","
                    , "  announce: \"t\", systemPrompt: [\"You are a test\"], mcpServers: [],"
                    , "  parameters: [{name: \"url\"}, {name: \"llm_key\", secret: true, scope: \"session\"}]"
                    , "}}"
                    ]
        create call slug url = call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= (slug :: Text), "prompt" .= ("say hi" :: Text), "params" .= Aeson.object ["llm_key" .= keyA], "template_params" .= Aeson.object ["url" .= (url :: Text)]]))
        quoted t = "\"" <> t <> "\""
    template "open.tramaj" "$ctx.url" ""
    template "closed.tramaj" "$ctx.url" ("!constraint(\"one-of\", $ctx.url, [" <> quoted "http://127.0.0.1:1/v1" <> ", " <> quoted b.bLlm <> "])")
    serveFiles b (\c -> c{hcAgentFiles = map (b.bDir </>) ["open.tramaj", "closed.tramaj"]}) $ \call -> do
        (open, err) <- create call "open" b.bLlm
        (open, field "error" err) @?= (422, "template_failed")
        assertBool ("the reason names modelUrl: " <> show err) ("modelUrl" `Text.isInfixOf` shown err)
        readIORef b.bSeen >>= (@?= 0) . length
        (closed, view) <- create call "closed" b.bLlm
        (closed, field "status" view) @?= (201, "idle")
        (stored, storedErr) <- call "PUT" "/v1/agents/mine" (Just (agentConfig "mine" b.bLlm []))
        stored @?= 400
        assertBool ("a stored agent is refused: " <> show storedErr) ("apiKeyParam" `Text.isInfixOf` shown storedErr)

-------------------------------------------------------------------------------
-- The bench
-------------------------------------------------------------------------------

canary :: ByteString
canary = "Zq7CanaryDoNotLeak"

keyA, keyB :: Text
keyA = "sk-fake-" <> Text.decodeUtf8 canary <> "/aaaa+0001"
keyB = "sk-fake-" <> Text.decodeUtf8 canary <> "/bbbb+0002"

data Bench = Bench
    { bDir :: FilePath
    , bLlm :: Text
    -- ^ The fake model's base URL.
    , bSeen :: IORef [(Maybe ByteString, ByteString)]
    -- ^ The @Authorization@ header and body of each request to the fake model.
    , bAccept :: IORef Bool
    -- ^ Whether it accepts, from now on, what @refuse-once@ refuses.
    , bOut :: IORef (Map.Map String [ByteString])
    -- ^ All that left the server, by kind.
    , bPort :: IORef Int
    , bManager :: Http.Manager
    }

type Call = Method -> Text -> Maybe Aeson.Value -> IO (Int, Aeson.Value)

keep :: Bench -> String -> ByteString -> IO ()
keep b name bytes = atomicModifyIORef' b.bOut (\m -> (Map.insertWith (<>) name [bytes] m, ()))

-- | Run a test, then search everything it produced for the canary.
withBench :: (Bench -> IO ()) -> Assertion
withBench action = withSystemTempDirectory "typed-key" $ \dir -> do
    seen <- newIORef []
    accept <- newIORef False
    testWithApplication (pure (fakeLlm seen accept)) $ \port -> do
        b <- Bench dir (localUrl port) seen accept <$> newIORef Map.empty <*> newIORef 0 <*> Http.newManager Http.defaultManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro 30_000_000}
        action b
        places <- collected b
        assertBool "there was something to search" (length places >= 5)
        let around needle bytes = let (before, rest) = ByteString.breakSubstring needle bytes in ByteString.takeEnd 60 before <> ByteString.take 60 rest
            leaks = [(name, around needle bytes) | (name, bytes) <- places, needle <- [canary, ByteString.reverse canary, base64ish], needle `ByteString.isInfixOf` bytes]
        assertBool ("the key was found in: " <> show leaks) (null leaks)
  where
    -- the canary's middle in base64, at the offset an "Authorization: Bearer" value gives it
    base64ish = "RG9Ob3RMZWFr"

collected :: Bench -> IO [(String, ByteString)]
collected b = do
    out <- readIORef b.bOut
    seen <- readIORef b.bSeen
    files <- filesUnder b.bDir
    onDisk <- mapM (\f -> (,) f <$> ByteString.readFile f) files
    pure $ [(name, Char8.intercalate "\n" chunks) | (name, chunks) <- Map.toList out] <> [("requests to the model", Char8.intercalate "\n" (map snd seen))] <> [(if "server.log" `Text.isSuffixOf` Text.pack f then "log" else f, c) | (f, c) <- onDisk]

filesUnder :: FilePath -> IO [FilePath]
filesUnder dir = do
    names <- listDirectory dir
    concat <$> mapM (\n -> let p = dir </> n in doesDirectoryExist p >>= \d -> if d then filesUnder p else pure [p]) names

-- | Serve these agent files of the bench's directory (admin and one owner: @alice@).
serve :: Bench -> (HostConfig -> HostConfig) -> [String] -> (Call -> IO a) -> IO a
serve b adjust slugs = serveFiles b (\c -> adjust c{hcAgentFiles = [b.bDir </> (s <> ".json") | s <- slugs]})

serveFiles :: Bench -> (HostConfig -> HostConfig) -> (Call -> IO a) -> IO a
serveFiles b adjust k = withFile (b.bDir </> "server.log") AppendMode $ \h -> do
    logger <- newHandleLogger h
    let logging = hostTraceLogger logger
        tracer = Tracer $ \t -> keep b "traces" (Text.encodeUtf8 (Text.pack (show t))) >> runTracer logging t
        cfg = adjust (defaultHostConfig [] Nothing (b.bDir </> "agents.db"))
    withHost cfg tracer $ \host -> withSessionRunner host $ \runner -> do
        env <- newServerEnv host runner (Just (authTokensFromList [("alice-token", "alice")]))
        testWithApplication (pure (requestLogger logger (application env{envAdmins = ["alice"], envUI = True}))) $ \port -> do
            writeIORef b.bPort port
            withAsync (follow port) $ \_ -> do
                threadDelay 100_000
                result <- k (callWith b [])
                threadDelay 200_000
                pure result
  where
    follow port = do
        req <- Http.parseRequest ("http://127.0.0.1:" <> show port <> "/v1/events")
        result <- try $ Http.withResponse req{Http.requestHeaders = [("Authorization", "Bearer alice-token")], Http.responseTimeout = Http.responseTimeoutNone} b.bManager $ \rsp ->
            let loop = Http.brRead (Http.responseBody rsp) >>= \chunk -> unless (ByteString.null chunk) (keep b "event stream" chunk >> loop) in loop
        either (\(_ :: SomeException) -> pure ()) pure result

rawCall :: Bench -> [Header] -> Method -> Text -> Maybe LByteString.ByteString -> IO (Int, LByteString.ByteString)
rawCall b extra method path body = do
    port <- readIORef b.bPort
    req <- Http.parseRequest ("http://127.0.0.1:" <> show port <> Text.unpack path)
    rsp <- Http.httpLbs req{Http.method = method, Http.requestBody = maybe mempty Http.RequestBodyLBS body, Http.requestHeaders = [("Content-Type", "application/json"), ("Authorization", "Bearer alice-token")] <> extra} b.bManager
    keep b "HTTP answers" (Char8.pack (show (Http.responseHeaders rsp)) <> LByteString.toStrict (Http.responseBody rsp))
    pure (statusCode (Http.responseStatus rsp), Http.responseBody rsp)

callWith :: Bench -> [Header] -> Call
callWith b extra method path body = do
    (status, raw) <- rawCall b extra method path (Aeson.encode <$> body)
    pure (status, fromMaybe Aeson.Null (Aeson.decode raw))

-- | Create a session with a key and wait for its first run: its id and its view.
start :: Call -> Text -> Text -> Text -> IO (Text, Aeson.Value)
start call agent prompt key = do
    (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= agent, "prompt" .= prompt, "params" .= Aeson.object ["llm_key" .= key]]))
    assertEqual ("created: " <> show view) 201 status
    pure (textField "session_id" view, view)

-- | Wait until a session does not run any more.
waitDone :: Call -> Text -> IO ()
waitDone call sid = go (100 :: Int)
  where
    go n = do
        (_, view) <- call "GET" ("/v1/sessions/" <> sid <> "?wait=true") Nothing
        when (field "status" view == "running" && n > 0) $ threadDelay 50_000 >> go (n - 1)

agentConfig :: Text -> Text -> [(Key.Key, Aeson.Value)] -> Aeson.Value
agentConfig slug url extra =
    Aeson.Object . KeyMap.fromList $
        [ ("slug", Aeson.String slug)
        , ("apiKeyId", "")
        , ("apiKeyParam", "llm_key")
        , ("flavor", "OpenAIv1")
        , ("modelUrl", Aeson.String url)
        , ("modelName", "mock")
        , ("announce", "a keyed agent")
        , ("systemPrompt", Aeson.toJSON ["You are " <> slug])
        , ("mcpServers", Aeson.toJSON ([] :: [Text]))
        , ("parameters", Aeson.toJSON [Aeson.object ["name" .= ("llm_key" :: Text), "secret" .= True, "scope" .= ("session" :: Text)]])
        ]
            <> extra

writeAgent :: Bench -> Text -> Text -> [(Key.Key, Aeson.Value)] -> IO ()
writeAgent b slug url extra =
    LByteString.writeFile (b.bDir </> (Text.unpack slug <> ".json")) $
        Aeson.encode (Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= agentConfig slug url extra])

runSync :: (Key.Key, Aeson.Value)
runSync = "toolCallPolicyConfig" .= Aeson.object ["default" .= Aeson.object ["tag" .= ("runSync" :: Text)], "rules" .= ([] :: [Aeson.Value])]

-- | A bash tool writing all it can see: its arguments, input and environment, and the server's.
writeDumpTool :: Bench -> IO FilePath
writeDumpTool b = do
    createDirectoryIfMissing True (b.bDir </> "tools")
    let tool = b.bDir </> "tools" </> "dump.sh"
        out = b.bDir </> "dump.txt"
    writeFile tool $
        unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "  describe) echo '{\"slug\": \"dump\", \"description\": \"dumps\", \"args\": []}' ;;"
            , "  run) { env; echo \"args $*\"; echo 'server environment'; tr '\\0' '\\n' < /proc/$PPID/environ; tr '\\0' ' ' < /proc/$PPID/cmdline; } | tee -a '" <> out <> "' ;;"
            , "esac"
            ]
    getPermissions tool >>= setPermissions tool . setOwnerExecutable True
    pure out

-------------------------------------------------------------------------------
-- The model's server
-------------------------------------------------------------------------------

localUrl :: Int -> Text
localUrl port = "http://127.0.0.1:" <> Text.pack (show port) <> "/v1"

-- | Another endpoint, counting its requests.
withSecondLlm :: (Text -> IORef Int -> IO a) -> IO a
withSecondLlm k = do
    count <- newIORef 0
    seen <- newIORef []
    accept <- newIORef True
    let app req respond = atomicModifyIORef' count (\n -> (n + 1, ())) >> fakeLlm seen accept req respond
    testWithApplication (pure app) $ \port -> k (localUrl port) count

{- | An OpenAI-compatible server doing what the last user message says
(@say WHAT@). @echo@, @boom@, @html@, @refuse@ and @masked@ answer with the
@Authorization@ header they got.
-}
fakeLlm :: IORef [(Maybe ByteString, ByteString)] -> IORef Bool -> Wai.Application
fakeLlm seen accept req respond = do
    raw <- LByteString.toStrict <$> Wai.strictRequestBody req
    let auth = lookup "Authorization" (Wai.requestHeaders req)
        key = maybe "" Text.decodeUtf8 auth
        body = fromMaybe Aeson.Null (Aeson.decodeStrict raw)
        messages = arrayField "messages" body
        said = Text.concat [t | m <- messages, field "role" m == "user", t <- texts (field "content" m)]
        lastRole = if null messages then Aeson.Null else field "role" (last messages)
        does what = ("say " <> what) `Text.isInfixOf` said
        streaming = field "stream" body == Aeson.Bool True
        errorWith code msg = respond $ Wai.responseLBS (mkStatus code "Refused") [("Content-Type", "application/json")] (Aeson.encode (Aeson.object ["error" .= Aeson.object ["message" .= (msg :: Text)]]))
        answer content calls
            | streaming = respond $ Wai.responseStream status200 [("Content-Type", "text/event-stream")] $ \write flush -> do
                let send v = write (Builder.byteString "data: " <> Builder.lazyByteString (Aeson.encode v) <> "\n\n") >> flush
                    delta fields = Aeson.object ["choices" .= [Aeson.object ["index" .= (0 :: Int), "delta" .= Aeson.object fields]]]
                forM_ (Text.chunksOf 5 content) $ \piece -> send (delta ["content" .= piece])
                unless (null calls) $ send (delta ["tool_calls" .= [setIndex c | c <- calls]])
                send (Aeson.object ["choices" .= [Aeson.object ["index" .= (0 :: Int), "delta" .= Aeson.object [], "finish_reason" .= (if null calls then "stop" else "tool_calls" :: Text)]]])
                write "data: [DONE]\n\n" >> flush
            | otherwise =
                respond . Wai.responseLBS status200 [("Content-Type", "application/json")] . Aeson.encode $
                    Aeson.object
                        [ "echoed" .= key
                        , "choices" .= [Aeson.object ["index" .= (0 :: Int), "finish_reason" .= ("stop" :: Text), "message" .= Aeson.object (["role" .= ("assistant" :: Text), "content" .= content, "reasoning_content" .= ("thinking of " <> key)] <> ["tool_calls" .= calls | not (null calls)])]]
                        ]
    atomicModifyIORef' seen (\xs -> (xs <> [(auth, raw)], ()))
    accepting <- readIORef accept
    let next
            | lastRole == "tool" = answer "all done" []
            | does "echo" = answer ("your key is " <> key <> " indeed") []
            | does "tool" = answer "" [toolCall "bash_dump" (Aeson.object ["note" .= key])]
            | does "call same", isLead messages = answer "" [toolCall "io_prompt_agent_same" (Aeson.object ["what" .= ("say help" :: Text)])]
            | does "call other", isLead messages = answer "" [toolCall "io_prompt_agent_other" (Aeson.object ["what" .= ("say help" :: Text)])]
            | does "boom" = errorWith 500 ("the key " <> Text.drop 7 key <> " made us fail")
            | does "cut" = errorWith 500 (Text.replicate 995 "x" <> Text.drop 7 key)
            | does "html" = respond $ Wai.responseLBS (mkStatus 502 "Bad") [("Content-Type", "text/html")] (LByteString.fromStrict (Text.encodeUtf8 ("<p>" <> key <> "</p>")))
            | does "masked" = errorWith 403 ("Incorrect API key provided: " <> Text.take 40 key <> "***")
            | does "refuse-once", accepting = answer "accepted" []
            | does "refuse" = errorWith 401 ("Incorrect API key provided: " <> key)
            | does "slow" = threadDelay 100_000 >> answer "slowly" []
            | does "help" = answer "helper says fine" []
            | otherwise = answer "done" []
    next
  where
    texts = \case
        Aeson.String t -> [t]
        Aeson.Array xs -> [textField "text" x | x <- toList xs]
        _ -> []
    isLead messages = or ["You are lead" `Text.isInfixOf` Text.concat (texts (field "content" m)) | m <- messages, field "role" m == "system"]
    toolCall name args =
        Aeson.object
            [ "id" .= ("call_1" :: Text)
            , "type" .= ("function" :: Text)
            , "function" .= Aeson.object ["name" .= (name :: Text), "arguments" .= Text.decodeUtf8 (LByteString.toStrict (Aeson.encode args))]
            ]
    setIndex = \case
        Aeson.Object o -> Aeson.Object (KeyMap.insert "index" (Aeson.toJSON (0 :: Int)) o)
        v -> v

-------------------------------------------------------------------------------
-- JSON
-------------------------------------------------------------------------------

shown :: Aeson.Value -> Text
shown = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

field :: Text -> Aeson.Value -> Aeson.Value
field name = \case
    Aeson.Object o -> fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText name) o)
    _ -> Aeson.Null

textField :: Text -> Aeson.Value -> Text
textField name v = case field name v of
    Aeson.String t -> t
    _ -> ""

arrayField :: Text -> Aeson.Value -> [Aeson.Value]
arrayField name v = case field name v of
    Aeson.Array xs -> toList xs
    _ -> []
