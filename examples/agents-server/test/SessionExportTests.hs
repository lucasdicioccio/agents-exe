{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | @GET \/v1\/sessions\/:id\/trace@ and @GET \/v1\/sessions\/:id\/sandbox\/export@
over HTTP. The sandbox's backend is the in-memory fake, with a shell command
for what writes the archive.
-}
module SessionExportTests (sessionExportTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar
import Control.Exception (bracket, try)
import Control.Monad (forM_, void)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Conc (atomically, readTVarIO, writeTVar)
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (ResponseHeaders, http10, statusCode)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import Network.Wai.Handler.Warp (withApplication)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import Prod.Tracer (silent)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.Api (ServerEnv (..), application, newServerEnv, requestShutdown)
import AgentsServer.Auth (authTokensFromList)
import AgentsServer.Server (ServerFlags (..), serverFlags)
import AgentsServer.Trace
import System.Agents.AgentFactory (Completion)
import System.Agents.Host
import System.Agents.Host.Runner (getSession, withSessionRunner)
import System.Agents.Session.Base (LlmResponse (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager (ExportLimits (..), SandboxConfig (..), defaultSandboxConfig)
import System.Agents.SessionStore (SessionMeta (..))
import System.Agents.Tools.ScriptRuntime (Launch (..))

sessionExportTests :: TestTree
sessionExportTests =
    testGroup
        "a session taken elsewhere: its trace, and a snapshot of its sandbox"
        [ testCase "trace: the session, its archive and what is below, as each is read alone" traceTest
        , testCase "trace: what is missing is said" missingTest
        , testCase "trace: marked while a run goes on" runningTest
        , testCase "trace: another owner, a session token, and too large a one are refused" traceRefusedTest
        , testCase "export: off by default, and then not in the features" offTest
        , testCase "export: refused, running, named, then the newest" exportTest
        , testCase "export: only for the session's owner" exportOwnerTest
        , testCase "export: one that fails is a 503, one that breaks is no complete answer" brokenTest
        , testCase "export: HTTP/1.0 is refused, where a cut looks like an end" http10Test
        , testCase "export: the client goes away, the command ends" goneTest
        , testCase "export: the session is deleted meanwhile" deletedTest
        , testCase "export: the server stops" shutdownTest
        , testCase "the command line" flagsTest
        ]

-------------------------------------------------------------------------------
-- Fixture
-------------------------------------------------------------------------------

data Srv = Srv
    { sPort :: Int
    , sEnv :: ServerEnv
    , sManager :: Http.Manager
    , sFake :: FakeSandbox
    }

-- | With these export limits, this command in the place of @podman save@, and this model.
withServer :: Maybe ExportLimits -> String -> Completion -> (Srv -> IO a) -> IO a
withServer allowed script complete k = withSystemTempDirectory "agents-export" $ \dir -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let backend = fs.fsBackend{sbSaveSnapshot = \ref _ -> Launch "sh" ["-c", script, "save", Text.unpack ref.snName] [] Nothing}
        setup = SessionSandboxSetup (const backend) (Just "here") defaultSandboxConfig{scExport = allowed}
        agent slug extra =
            Aeson.object
                [ "tag" .= t "OpenAIAgentDescription"
                , "contents"
                    .= Aeson.object
                        ( [ "slug" .= t slug
                          , "apiKeyId" .= t "none"
                          , "flavor" .= t "OpenAIv1"
                          , "modelUrl" .= t "http://127.0.0.1:1"
                          , "modelName" .= t "mock"
                          , "announce" .= t "a test agent"
                          , "systemPrompt" .= [t "You are a test"]
                          ]
                            <> extra
                        )
                ]
        files = [dir </> "plain.json", dir </> "boxed.json"]
    LByteString.writeFile (dir </> "plain.json") (Aeson.encode (agent "plain" []))
    LByteString.writeFile (dir </> "boxed.json") (Aeson.encode (agent "boxed" ["sessionSandbox" .= Aeson.object ["image" .= t "img"]]))
    writeFile (dir </> "keys.json") "{\"keys\": [{\"id\": \"none\", \"value\": \"unused\"}]}"
    manager <- Http.newManager Http.defaultManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro 30000000}
    withHost (defaultHostConfig files (Just (dir </> "keys.json")) (dir </> "agents.db")){hcCompletion = Just (const complete), hcSessionSandbox = Just setup} silent $ \host ->
        withSessionRunner host $ \runner -> do
            env <- newServerEnv host runner (Just (authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]))
            withApplication (pure (application env)) $ \p -> k (Srv p env manager fs)

t :: Text -> Text
t = id

done :: Completion
done _ = pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])

allowing :: Maybe ExportLimits
allowing = Just (ExportLimits (64 * 1024 * 1024) 2)

raw :: Srv -> Text -> ByteString.ByteString -> Text -> Maybe Aeson.Value -> IO (Int, ResponseHeaders, LByteString.ByteString)
raw srv token method path body = do
    req <- request srv token method path body
    rsp <- Http.httpLbs req srv.sManager
    pure (statusCode (Http.responseStatus rsp), Http.responseHeaders rsp, Http.responseBody rsp)

request :: Srv -> Text -> ByteString.ByteString -> Text -> Maybe Aeson.Value -> IO Http.Request
request srv token method path body = do
    req <- Http.parseRequest ("http://127.0.0.1:" <> show srv.sPort <> Text.unpack path)
    pure req{Http.method = method, Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body, Http.requestHeaders = [("Authorization", "Bearer " <> Text.encodeUtf8 token)]}

call :: Srv -> Text -> ByteString.ByteString -> Text -> Maybe Aeson.Value -> IO (Int, Aeson.Value)
call srv token method path body = do
    (code, _, got) <- raw srv token method path body
    (,) code <$> either (\e -> assertFailure (e <> ": " <> show got)) pure (Aeson.eitherDecode got)

alice, bob :: Text
alice = "alice-token"
bob = "bob-token"

field :: Text -> Aeson.Value -> Aeson.Value
field k = \case
    Aeson.Object o -> maybe Aeson.Null id (KeyMap.lookup (Key.fromText k) o)
    _ -> Aeson.Null

textOf :: Text -> Aeson.Value -> Text
textOf k v = case field k v of
    Aeson.String s -> s
    _ -> ""

items :: Text -> Aeson.Value -> [Aeson.Value]
items k v = case Aeson.fromJSON (field k v) of
    Aeson.Success xs -> xs
    _ -> []

create :: Srv -> [(Aeson.Key, Aeson.Value)] -> IO Text
create srv extra = textOf "session_id" <$> created srv extra

created :: Srv -> [(Aeson.Key, Aeson.Value)] -> IO Aeson.Value
created srv extra = do
    (code, v) <- call srv alice "POST" "/v1/sessions?wait=true" (Just (Aeson.Object (KeyMap.union (KeyMap.fromList extra) (KeyMap.fromList ["agent" .= t "plain", "prompt" .= t "hi"]))))
    assertBool (show v) (code == 201)
    pure v

at :: Text -> Text -> Text
at sid rest = "/v1/sessions/" <> sid <> rest

-- | A session of the sandboxed agent, whose container runs.
boxed :: Srv -> IO Text
boxed srv = do
    sid <- create srv ["agent" .= t "boxed", "run" .= t "none"]
    (code, v) <- call srv alice "POST" (at sid "/sandbox/recover") (Just (Aeson.object ["choice" .= t "discard"]))
    assertBool (show v) (code == 200)
    pure sid

stoppedBox :: Srv -> IO Text
stoppedBox srv = do
    sid <- boxed srv
    (code, v) <- call srv alice "POST" (at sid "/sandbox/stop") Nothing
    sid <$ assertBool (show v) (code == 200)

snapshots :: Srv -> IO [Text]
snapshots srv = Map.keys <$> readTVarIO srv.sFake.fsSnapshots

-- | Wait for something that comes by itself.
eventually :: String -> IO Bool -> Assertion
eventually what look = go (150 :: Int)
  where
    go 0 = assertFailure ("not in time: " <> what)
    go n = look >>= \ok -> if ok then pure () else threadDelay 100000 >> go (n - 1)

-------------------------------------------------------------------------------
-- Trace
-------------------------------------------------------------------------------

traceTest :: Assertion
traceTest = withServer Nothing "true" done $ \srv -> do
    root <- create srv []
    child <- create srv ["parent" .= root]
    grandchild <- create srv ["parent" .= child]
    (continued, _) <- call srv alice "POST" (at root "/continue") (Just (Aeson.object ["prompt" .= t "go on"]))
    continued @?= 200
    eventually "the run ends" $ (== "idle") . textOf "status" . snd <$> call srv alice "GET" (at root "") Nothing
    other <- create srv []
    (code, hdrs, body) <- raw srv alice "GET" (at root "/trace") Nothing
    (code, lookup "Content-Type" hdrs) @?= (200, Just "application/json")
    trace <- either assertFailure pure (Aeson.eitherDecode body)
    (field "format" trace, field "format_version" trace, field "session_id" trace) @?= (Aeson.String "agents-exe.session-trace", Aeson.Number 1, Aeson.String root)
    (field "missing" trace, field "settled" trace, field "unsettled" trace, field "complete" trace) @?= (Aeson.toJSON ([] :: [Text]), Aeson.Bool True, Aeson.toJSON ([] :: [Text]), Aeson.Bool True)
    let sessions = items "sessions" trace
        ids = map (textOf "session_id") sessions
    (_, listed) <- call srv alice "GET" ("/v1/sessions?include_archived=true&relation=archive&parent=" <> root) Nothing
    [archive] <- pure (map (textOf "session_id") (items "sessions" listed))
    ids @?= [root, child, grandchild, archive]
    assertBool "not the others" (other `notElem` ids)
    [(field "depth" s, textOf "relation" s, textOf "parent_session_id" s) | s <- sessions]
        @?= [(Aeson.Number 0, "", ""), (Aeson.Number 1, "detached", root), (Aeson.Number 2, "detached", child), (Aeson.Number 1, "archive", root)]
    [textOf "continuedFrom" (field "session" s) | s <- take 1 sessions] @?= [archive]
    -- nothing that the session's own route doesn't give, and all of it
    forM_ sessions $ \s -> do
        (_, alone) <- call srv alice "GET" (at (textOf "session_id" s) "") Nothing
        without ["depth"] s @?= without ["budget", "llm_key"] alone
    (notAllowed, _) <- call srv alice "POST" (at root "/trace") Nothing
    notAllowed @?= 405
  where
    without ks = \case
        Aeson.Object o -> Aeson.Object (foldr KeyMap.delete o ks)
        v -> v

missingTest :: Assertion
missingTest = withServer Nothing "true" done $ \srv -> do
    root <- create srv []
    (_, _) <- call srv alice "POST" (at root "/continue") (Just (Aeson.object ["prompt" .= t "go on"]))
    eventually "the run ends" $ (== "idle") . textOf "status" . snd <$> call srv alice "GET" (at root "") Nothing
    (_, view) <- call srv alice "GET" (at root "") Nothing
    let archive = textOf "continuedFrom" (field "session" view)
    -- its copy names the same archive, which belongs to the first one
    (forked, copy) <- call srv alice "POST" (at root "/fork") Nothing
    forked @?= 201
    (_, ofCopy) <- call srv alice "GET" (at (textOf "session_id" copy) "/trace") Nothing
    let gone why by = [Aeson.object ["session_id" .= archive, "reason" .= t why, "referred_by" .= (by :: Text), "as" .= t "archive"]]
        named = textOf "continuedFrom" (field "session" copy) == archive
    items "missing" ofCopy @?= (if named then gone "elsewhere" (textOf "session_id" copy) else [])
    (deleted, _) <- call srv alice "DELETE" (at archive "") Nothing
    deleted @?= 200
    (_, trace) <- call srv alice "GET" (at root "/trace") Nothing
    map (textOf "session_id") (items "sessions" trace) @?= [root]
    items "missing" trace @?= gone "not_found" root

runningTest :: Assertion
runningTest = do
    gate <- newEmptyMVar
    withServer Nothing "true" (\c -> readMVar gate >> done c) $ \srv -> do
        (code, v) <- call srv alice "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= t "plain", "prompt" .= t "hi"]))
        code @?= 201
        let root = textOf "session_id" v
        (_, trace) <- call srv alice "GET" (at root "/trace") Nothing
        (field "settled" trace, field "unsettled" trace, length (items "sessions" trace)) @?= (Aeson.Bool False, Aeson.toJSON [root], 1)
        putMVar gate ()
        eventually "the run ends" $ (== "idle") . textOf "status" . snd <$> call srv alice "GET" (at root "") Nothing
        (_, final) <- call srv alice "GET" (at root "/trace") Nothing
        field "settled" final @?= Aeson.Bool True

traceRefusedTest :: Assertion
traceRefusedTest = withServer Nothing "true" done $ \srv -> do
    v <- created srv ["session_token" .= True]
    let root = textOf "session_id" v
        holder = textOf "session_token" v
    void (create srv ["parent" .= root])
    (hidden, unknown) <- call srv bob "GET" (at root "/trace") Nothing
    (hidden, field "error" unknown) @?= (404, "unknown_session")
    (held, forbidden) <- call srv holder "GET" (at root "/trace") Nothing
    (held, field "error" forbidden) @?= (403, "forbidden")
    (_, _, body) <- raw srv alice "GET" (at root "/trace") Nothing
    assertBool "no token in it" (not (Text.encodeUtf8 holder `ByteString.isInfixOf` LByteString.toStrict body))
    -- the limits, as the plan says them
    Aeson.Success sid <- pure (Aeson.fromJSON (Aeson.String root))
    Just (_, meta) <- getSession srv.sEnv.envRunner sid
    let plan l = either Left (Right . map fst . (.tpSessions)) <$> planTrace srv.sEnv.envHost srv.sEnv.envRunner l meta
    plan (TraceLimits 2 1000000) >>= (@?= Right [0, 1])
    plan (TraceLimits 1 1000000) >>= (@?= Left (TraceSessions 1))
    plan (TraceLimits 2 10) >>= \case
        Left (TraceBytes n 10) -> assertBool (show n) (n > 100)
        r -> assertFailure (show r)
    meta.smVersion > 0 @?= True
    atomically $ writeTVar srv.sEnv.envTraces 4
    (busy, why) <- call srv alice "GET" (at root "/trace") Nothing
    (busy, field "error" why) @?= (429, "trace_busy")

-------------------------------------------------------------------------------
-- Export
-------------------------------------------------------------------------------

offTest :: Assertion
offTest = do
    withServer Nothing "echo x" done $ \srv -> do
        sid <- stoppedBox srv
        (code, err) <- call srv alice "GET" (at sid "/sandbox/export") Nothing
        (code, field "error" err) @?= (403, "sandbox_export_disabled")
        has srv >>= (@?= (True, False))
    withServer allowing "echo x" done $ \srv -> has srv >>= (@?= (True, True))
  where
    has srv = do
        (_, v) <- call srv alice "GET" "/v1/server" Nothing
        let features = items "features" v
        pure (Aeson.String "session_trace" `elem` features, Aeson.String "sandbox_export" `elem` features)

exportTest :: Assertion
exportTest = withServer allowing "echo \"$1\"" done $ \srv -> do
    plain <- create srv []
    refused srv plain "" 404 "no_sandbox"
    new <- create srv ["agent" .= t "boxed", "run" .= t "none"]
    refused srv new "" 404 "no_snapshot"
    sid <- boxed srv
    refused srv sid "" 409 "sandbox_running"
    (taken, row) <- call srv alice "POST" (at sid "/sandbox/snapshot") Nothing
    taken @?= 201
    refused srv sid "" 409 "sandbox_running"
    before <- snapshots srv
    (code, hdrs, body) <- raw srv alice "GET" (at sid ("/sandbox/export?snapshot=" <> textOf "id" row)) Nothing
    code @?= 200
    let image = lookup "X-Sandbox-Image" hdrs
    Just (LByteString.toStrict body) @?= fmap (<> "\n") image
    lookup "Content-Type" hdrs @?= Just "application/x-tar"
    lookup "Content-Length" hdrs @?= Nothing
    lookup "X-Sandbox-Snapshot" hdrs @?= Just (Text.encodeUtf8 (textOf "id" row))
    lookup "X-Sandbox-Snapshot-Bytes" hdrs @?= Just "100"
    (_, status) <- call srv alice "GET" (at sid "/sandbox") Nothing
    textOf "state" (field "record" status) @?= "running"
    other <- stoppedBox srv
    (_, theirs) <- call srv alice "GET" (at other "/sandbox") Nothing
    forM_ [textOf "snapshot" (field "record" theirs), textOf "ref" row, "img", "--all"] $ \n ->
        refused srv sid ("?snapshot=" <> n) 404 "unknown_snapshot"
    (stopped, _) <- call srv alice "POST" (at sid "/sandbox/stop") Nothing
    stopped @?= 200
    (newest, _, _) <- raw srv alice "GET" (at sid "/sandbox/export") Nothing
    newest @?= 200
    assertBool "there is no other before" (not (any ("export-" `Text.isInfixOf`) before))
    eventually "nothing of it is left" $ not . any ("export-" `Text.isInfixOf`) <$> snapshots srv

refused :: Srv -> Text -> Text -> Int -> Text -> Assertion
refused srv sid q code err = do
    (got, v) <- call srv alice "GET" (at sid ("/sandbox/export" <> q)) Nothing
    (got, field "error" v) @?= (code, Aeson.String err)

exportOwnerTest :: Assertion
exportOwnerTest = withServer allowing "echo x" done $ \srv -> do
    v <- created srv ["agent" .= t "boxed", "run" .= t "none", "session_token" .= True]
    let sid = textOf "session_id" v
    void (call srv alice "POST" (at sid "/sandbox/recover") (Just (Aeson.object ["choice" .= t "discard"])))
    void (call srv alice "POST" (at sid "/sandbox/stop") Nothing)
    (hidden, unknown) <- call srv bob "GET" (at sid "/sandbox/export") Nothing
    (hidden, field "error" unknown) @?= (404, "unknown_session")
    (held, forbidden) <- call srv (textOf "session_token" v) "GET" (at sid "/sandbox/export") Nothing
    (held, field "error" forbidden) @?= (403, "forbidden")
    (nobody, _) <- call srv "no-token" "GET" (at sid "/sandbox/export") Nothing
    nobody @?= 401
    (mine, _, _) <- raw srv alice "GET" (at sid "/sandbox/export") Nothing
    mine @?= 200

brokenTest :: Assertion
brokenTest = do
    withServer allowing "echo oops >&2; exit 3" done $ \srv -> do
        sid <- stoppedBox srv
        refused srv sid "" 503 "sandbox_failed"
    withServer allowing "echo begun; sleep 0.3; exit 3" done $ \srv -> do
        sid <- stoppedBox srv
        before <- snapshots srv
        try (raw srv alice "GET" (at sid "/sandbox/export") Nothing) >>= \case
            Left (e :: Http.HttpException) -> pure (length (show e) `seq` ())
            Right r -> assertFailure ("taken for complete: " <> show r)
        eventually "its name is dropped" $ (== before) <$> snapshots srv

http10Test :: Assertion
http10Test = withServer allowing "echo x" done $ \srv -> do
    sid <- stoppedBox srv
    req <- request srv alice "GET" (at sid "/sandbox/export") Nothing
    rsp <- Http.httpLbs req{Http.requestVersion = http10} srv.sManager
    statusCode (Http.responseStatus rsp) @?= 505

goneTest :: Assertion
goneTest = withServer allowing "echo $$; exec cat /dev/zero" done $ \srv -> do
    sid <- stoppedBox srv
    before <- snapshots srv
    pid <- bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s -> do
        Socket.connect s (Socket.SockAddrInet (fromIntegral srv.sPort) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.sendAll s ("GET " <> Text.encodeUtf8 (at sid "/sandbox/export") <> " HTTP/1.1\r\nHost: x\r\nAuthorization: Bearer alice-token\r\n\r\n")
        let readPid acc = case Char8.breakSubstring "\r\n\r\n" acc of
                -- a chunk's size, then the first line
                (_, rest) | (_ : p : _ : _) <- Char8.lines (Char8.drop 4 rest) -> pure (Char8.unpack p)
                _ | ByteString.length acc > 200000 -> assertFailure (show (ByteString.take 600 acc))
                _ -> Socket.recv s 4096 >>= readPid . (acc <>)
        readPid ""
    assertBool pid (not (null pid) && all (`elem` ['0' .. '9']) pid)
    eventually "the command ends" $ (\(c, _, _) -> c /= ExitSuccess) <$> readProcessWithExitCode "ps" ["-o", "pid,pgid,ppid,stat,args", "-p", pid] ""
    eventually "its name is dropped" $ (== before) <$> snapshots srv

deletedTest :: Assertion
deletedTest = withServer allowing "echo begun; sleep 1; echo ended" done $ \srv -> do
    sid <- stoppedBox srv
    got <- newEmptyMVar
    withAsync (raw srv alice "GET" (at sid "/sandbox/export") Nothing >>= putMVar got) $ \_ -> do
        eventually "it begins" $ any ("export-" `Text.isInfixOf`) <$> snapshots srv
        (code, _) <- call srv alice "DELETE" (at sid "") Nothing
        code @?= 200
        (200, _, body) <- takeMVar got
        body @?= "begun\nended\n"
    eventually "nothing is left" $ null <$> snapshots srv

shutdownTest :: Assertion
shutdownTest = withServer allowing "echo begun; sleep 60" done $ \srv -> do
    sid <- stoppedBox srv
    got <- newEmptyMVar
    withAsync (try (raw srv alice "GET" (at sid "/sandbox/export") Nothing) >>= putMVar got) $ \_ -> do
        eventually "it begins" $ any ("export-" `Text.isInfixOf`) <$> snapshots srv
        threadDelay 200000
        requestShutdown srv.sEnv
        takeMVar got >>= \case
            Left (_ :: Http.HttpException) -> pure ()
            Right r -> assertFailure (show r)

flagsTest :: Assertion
flagsTest = do
    flags [] @?= Just (False, 4096, 2)
    flags ["--session-sandbox-export", "--session-sandbox-export-max-mb", "10", "--session-sandbox-exports", "1"] @?= Just (True, 10, 1)
    flags ["--session-sandbox-exports", "0"] @?= Nothing
  where
    flags args = do
        f <- getParseResult (execParserPure defaultPrefs (info (serverFlags "x.db") mempty) (["--session-sandbox", "podman"] <> args))
        s <- f.sfSessionSandbox
        pure (s.ssfExport, s.ssfExportMaxMb, s.ssfExports)
