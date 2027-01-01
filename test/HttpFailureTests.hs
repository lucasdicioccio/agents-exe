{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A request that gets no answer (feature bb4d6c22): the model, the session,
the traces and the terminal get the host and the cause, and nothing of the
request. The text of http-client's exception holds the request, and with it
the key of an OpenAPI or PostgREST toolbox.
-}
module HttpFailureTests (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (Exception (..), SomeException, bracket, toException, try)
import Control.Monad (forM, forM_, forever)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.UUID (nil)
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Manager)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Tls
import qualified Network.HTTP.Types as HttpTypes
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket (recv, sendAll)
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Prod.Tracer (Tracer (..), silent)
import System.Directory (createDirectory, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.HttpClient as HttpClient
import System.Agents.HttpClient.Failure
import System.Agents.Base (ConversationId (..), LuaToolboxDescription (..))
import System.Agents.Session.Base (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.LuaToolbox as LuaToolbox
import qualified System.Agents.Tools.OpenAPIToolbox as OpenAPI
import qualified System.Agents.Tools.PostgREST.Types as PostgREST (defaultAllowedMethods)
import qualified System.Agents.Tools.PostgRESToolbox as PostgREST
import qualified System.Agents.Tools.Secrets as Secrets

tests :: TestTree
tests =
    testGroup
        "HTTP requests without an answer"
        [ testCase "no kind of failure shows the request" everyKindTest
        , testCase "a URL that is not valid is not quoted" invalidUrlTest
        , testCase "a shown URL has no query, user or password" urlTest
        , testGroup
            "OpenAPI toolbox"
            [ testCase "connection refused" $ openApiCase refused "could not reach 127.0.0.1:" "connection refused"
            , testCase "no answer in time" $ openApiCase silentServer "127.0.0.1:" "did not answer in time"
            , testCase "connection closed without an answer" $ openApiCase hangingUp "the request to 127.0.0.1:" "closed without an answer"
            , testCase "a key with a line break is not quoted" lineBreakTest
            , testCase "TLS spoken to a server without TLS" tlsTest
            ]
        , testCase "PostgREST toolbox: connection refused" postgrestTest
        , testCase "the description of an API cannot be fetched" fetchTest
        , testCase "the trace of an answered request has no key" traceTest
        , testCase "Lua http: connection refused" luaTest
        , testCase "agents-exe run: the key is in no output, no request to the model and no session file" runTest
        ]

key, queryKey :: Text
key = "fake-header-key-4711"
queryKey = "fake-query-key-0815"

assertNoKey :: (HasCallStack) => Text -> Assertion
assertNoKey t = forM_ [key, queryKey, "requestHeaders"] $ \w ->
    assertBool ("has " <> Text.unpack w <> ": " <> Text.unpack t) (not (w `Text.isInfixOf` t))

assertHas :: (HasCallStack) => Text -> Text -> Assertion
assertHas w t = assertBool ("no " <> show w <> " in: " <> Text.unpack t) (w `Text.isInfixOf` t)

-------------------------------------------------------------------------------
-- The text
-------------------------------------------------------------------------------

everyKindTest :: Assertion
everyKindTest = do
    base <- Http.parseRequest (Text.unpack ("https://user:" <> key <> "@api.example.com/things?api_key=" <> queryKey))
    let secret = Text.encodeUtf8 key
        req = base{Http.requestHeaders = [("X-API-Key", secret <> "\n"), ("Authorization", secret)]}
        said content = describeHttpException (HttpExceptionRequest req content)
        contents =
            [ OverlongHeaders
            , TooManyHeaderFields
            , TooManyRedirects []
            , ResponseTimeout
            , ConnectionTimeout
            , ConnectionFailure (toException (userError "Connection refused"))
            , ConnectionFailure (toException (HttpExceptionRequest req ResponseTimeout))
            , ConnectionFailure (toException (Unknown key))
            , InternalException (toException (HttpExceptionRequest req ConnectionClosed))
            , InternalException (toException (Unknown key))
            , InvalidStatusLine secret
            , InvalidHeader secret
            , InvalidRequestHeader ("X-API-Key: " <> secret)
            , ProxyConnectException secret 1 HttpTypes.status407
            , NoResponseDataReceived
            , TlsNotSupported
            , WrongRequestBodyStreamSize 1 2
            , ResponseBodyTooShort 1 2
            , InvalidChunkHeaders
            , IncompleteHeaders
            , InvalidDestinationHost secret
            , InvalidProxyEnvironmentVariable "http_proxy" ("http://user:" <> key <> "@proxy")
            , ConnectionClosed
            , InvalidProxySettings key
            ]
    forM_ contents $ \content -> do
        assertNoKey (said content)
        assertHas "api.example.com" (said content)
    said ConnectionTimeout @?= "could not reach api.example.com: the connection timed out"
    said ResponseTimeout @?= "api.example.com did not answer in time"
    said (InvalidRequestHeader secret) @?= "the request to api.example.com was not sent: the value of the header X-API-Key has a line break in it"
    said (ProxyConnectException secret 1 HttpTypes.status407) @?= "could not reach api.example.com: the proxy answered with HTTP status 407"
    describeException (toException (HttpExceptionRequest req NoResponseDataReceived)) @?= "the request to api.example.com failed: the connection was closed without an answer"

newtype Unknown = Unknown Text deriving (Show)

instance Exception Unknown

invalidUrlTest :: Assertion
invalidUrlTest = do
    failed <- try (hidingRequest (Http.parseRequest (Text.unpack ("api.example.com things?api_key=" <> queryKey))))
    case failed of
        Left (HttpFailed _ text) -> assertNoKey text >> assertHas "its URL is not valid" text
        Right _ -> assertFailure "the URL was accepted"

urlTest :: Assertion
urlTest = do
    urlWithoutSecrets "https://user:pw@api.example.com:8443/openapi.json?api_key=k#f" @?= "https://api.example.com:8443/openapi.json"
    urlWithoutSecrets "https://api.example.com/@me?at=a@b" @?= "https://api.example.com/@me"
    urlWithoutSecrets "http://localhost:3000/" @?= "http://localhost:3000/"

-------------------------------------------------------------------------------
-- Servers that do not answer
-------------------------------------------------------------------------------

-- | A port nobody listens on.
refused :: (Int -> IO a) -> IO a
refused act = do
    (port, socket) <- Warp.openFreePort
    Socket.close socket
    act port

-- | Connections are accepted by the system, and nobody reads them.
silentServer :: (Int -> IO a) -> IO a
silentServer act = bracket Warp.openFreePort (Socket.close . snd) $ \(port, socket) -> Socket.listen socket 5 >> act port

-- | Each connection is closed once something was received.
hangingUp :: (Int -> IO a) -> IO a
hangingUp = answering ""

answering :: ByteString -> (Int -> IO a) -> IO a
answering bytes act = bracket Warp.openFreePort (Socket.close . snd) $ \(port, socket) -> do
    Socket.listen socket 5
    withAsync (forever (Socket.accept socket >>= \(c, _) -> Socket.recv c 65536 >> Socket.sendAll c bytes >> Socket.close c)) $ \_ -> act port

localUrl :: Int -> Text
localUrl port = "http://127.0.0.1:" <> Text.pack (show port)

-------------------------------------------------------------------------------
-- Toolboxes
-------------------------------------------------------------------------------

secrets :: [Secrets.Secret]
secrets =
    [ Secrets.Secret (Secrets.Given key) (Secrets.Clear False) (Secrets.Header "X-API-Key" Nothing)
    , Secrets.Secret (Secrets.Given queryKey) (Secrets.Clear False) (Secrets.QueryString "api_key")
    ]

-- | A tracer, and what it was given as the terminal shows it.
collecting :: (Show t) => IO (Tracer IO t, IO Text)
collecting = do
    seen <- newIORef []
    pure (Tracer (\t -> modifyIORef' seen (Text.pack (show t) :)), Text.unlines . reverse <$> readIORef seen)

openApiConfig :: Text -> Text -> [Secrets.Secret] -> OpenAPI.Config
openApiConfig specUrl baseUrl with =
    OpenAPI.Config
        { OpenAPI.configUrl = specUrl
        , OpenAPI.configBaseUrl = baseUrl
        , OpenAPI.configHeaders = Map.fromList [("X-Static", key)]
        , OpenAPI.configToken = Nothing
        , OpenAPI.configFilter = Nothing
        , OpenAPI.configSecrets = with
        , OpenAPI.configActivation = Nothing
        }

spec :: Aeson.Value
spec =
    Aeson.object
        [ "openapi" .= ("3.0.0" :: Text)
        , "info" .= Aeson.object ["title" .= ("things" :: Text), "version" .= ("1" :: Text)]
        , "paths" .= Aeson.object ["/things" .= Aeson.object ["get" .= Aeson.object ["operationId" .= ("listThings" :: Text), "summary" .= ("The things" :: Text), "responses" .= Aeson.object []]]]
        ]

-- | What a call of the tool gives (its error, or the text of what it throws), and the traces.
callOpenApi :: Manager -> Text -> [Secrets.Secret] -> IO (Text, Text)
callOpenApi manager baseUrl with = withSystemTempDirectory "http-failure" $ \dir -> do
    Aeson.encodeFile (dir </> "spec.json") spec
    (tracer, traces) <- collecting
    OpenAPI.initializeToolbox "/nonexistent-keys" tracer (openApiConfig ("file://" <> Text.pack (dir </> "spec.json")) baseUrl with) >>= \case
        Left err -> assertFailure (show err)
        Right box -> do
            [tool] <- pure (OpenAPI.toolboxTools box)
            let quick = box{OpenAPI.httpRuntime = HttpClient.httpsClientApi HttpClient.NoToken manager}
            answer <- outcome (OpenAPI.handleToolCall tracer quick tool context (Aeson.object []))
            (,) answer <$> traces

outcome :: (Show e, Show a) => IO (Either e a) -> IO Text
outcome act =
    try act >>= \case
        Left (e :: SomeException) -> pure (Text.pack (displayException e) <> Text.pack (show e))
        Right r -> pure (Text.pack (show r))

context :: ToolExecutionContext
context =
    mkMinimalContext (SessionId nil) (ConversationId nil) (TurnId nil) $ \_ _ ->
        pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"}

shortManager :: IO Http.Manager
shortManager = Http.newManager Tls.tlsManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro 300_000}

openApiCase :: ((Int -> IO ()) -> IO ()) -> Text -> Text -> Assertion
openApiCase server start cause = server $ \port -> do
    manager <- shortManager
    (answer, traces) <- callOpenApi manager (localUrl port) secrets
    assertNoKey answer
    assertNoKey traces
    assertBool (Text.unpack answer) (start `Text.isPrefixOf` answer)
    assertHas (Text.pack (show port)) answer
    assertHas cause answer

lineBreakTest :: Assertion
lineBreakTest = refused $ \port -> do
    manager <- shortManager
    (answer, traces) <- callOpenApi manager (localUrl port) [Secrets.Secret (Secrets.Given (key <> "\n")) (Secrets.Clear False) (Secrets.Header "X-API-Key" Nothing)]
    assertNoKey answer
    assertNoKey traces
    assertHas "was not sent: the value of the header X-API-Key has a line break in it" answer

tlsTest :: Assertion
tlsTest = answering "HTTP/1.1 400 Bad Request\r\n\r\n" $ \port -> do
    manager <- Http.newManager Tls.tlsManagerSettings
    (answer, traces) <- callOpenApi manager ("https://127.0.0.1:" <> Text.pack (show port)) secrets
    assertNoKey answer
    assertNoKey traces
    assertHas "TLS: " answer

postgrestTest :: Assertion
postgrestTest = refused $ \port -> do
    file <- makeAbsolute "test/data/toy-postgrest-body.json"
    (tracer, traces) <- collecting
    PostgREST.initializeToolbox "/nonexistent-keys" tracer (postgrestConfig ("file://" <> Text.pack file) (localUrl port)) >>= \case
        Left err -> assertFailure (show err)
        Right box -> do
            answers <- forM (PostgREST.toolboxTools box) $ \tool -> outcome (PostgREST.handleToolCall tracer box tool (Aeson.object []))
            assertBool "there are tools" (not (null answers))
            forM_ answers $ \answer -> assertNoKey answer >> assertHas ("could not reach 127.0.0.1:" <> Text.pack (show port) <> ": connection refused") answer
            traces >>= assertNoKey

postgrestConfig :: Text -> Text -> PostgREST.Config
postgrestConfig specUrl baseUrl =
    PostgREST.Config
        { PostgREST.configUrl = specUrl
        , PostgREST.configBaseUrl = baseUrl
        , PostgREST.configHeaders = Map.empty
        , PostgREST.configToken = Nothing
        , PostgREST.configAllowedMethods = PostgREST.defaultAllowedMethods
        , PostgREST.configFilter = Nothing
        , PostgREST.configSecrets = secrets
        , PostgREST.configActivation = Nothing
        }

fetchTest :: Assertion
fetchTest = refused $ \port -> do
    let url = localUrl port <> "/openapi.json?token=" <> queryKey
    (tracer, traces) <- collecting
    OpenAPI.initializeToolbox "/nonexistent-keys" tracer (openApiConfig url (localUrl port) secrets) >>= failed . fmap (const ())
    traces >>= assertNoKey
    (tracer', traces') <- collecting
    PostgREST.initializeToolbox "/nonexistent-keys" tracer' (postgrestConfig url (localUrl port)) >>= failed . fmap (const ())
    traces' >>= assertNoKey
  where
    failed :: (Show e) => Either e () -> Assertion
    failed = \case
        Right () -> assertFailure "loaded"
        Left err -> assertNoKey (Text.pack (show err)) >> assertHas "connection refused" (Text.pack (show err))

-- | What @check@ and the other commands print while an agent loads.
traceTest :: Assertion
traceTest = Warp.testWithApplication (pure (\_ respond -> respond (Wai.responseLBS HttpTypes.status200 [] (Aeson.encode spec)))) $ \port -> do
    (tracer, traces) <- collecting
    OpenAPI.initializeToolbox "/nonexistent-keys" tracer (openApiConfig (localUrl port <> "/openapi.json") (localUrl port) secrets) >>= \case
        Left err -> assertFailure (show err)
        Right _ -> pure ()
    shown <- traces
    assertNoKey shown
    assertHas ("RunRequest GET " <> localUrl port <> "/openapi.json -> 200") shown

luaTest :: Assertion
luaTest = refused $ \port -> do
    let script = "return http.get('" <> localUrl port <> "/?api_key=" <> queryKey <> "', {headers = {['X-API-Key'] = '" <> key <> "'}})"
    box <- LuaToolbox.initializeToolbox silent luaDescription >>= either assertFailure pure
    LuaToolbox.executeScriptWithPortal silent box script context (\_ _ -> pure ToolResult{resultData = Aeson.Null, resultDuration = 0, resultTraceId = "t"}) >>= \case
        Left err -> assertFailure (show err)
        Right result -> case result.resultValues of
            [Aeson.Null, Aeson.String text] -> text @?= "could not reach 127.0.0.1:" <> Text.pack (show port) <> ": connection refused"
            other -> assertFailure (show other)
  where
    luaDescription =
        LuaToolboxDescription
            { luaToolboxName = "test"
            , luaToolboxDescription = "http"
            , luaToolboxMaxMemoryMB = 64
            , luaToolboxMaxExecutionTimeSeconds = 10
            , luaToolboxMaxClientWaitSeconds = Nothing
            , luaToolboxAllowedTools = []
            , luaToolboxFileSandbox = Nothing
            , luaToolboxAllowedHosts = ["127.0.0.1"]
            , luaToolboxHttpMode = Nothing
            , luaToolboxDeniedHosts = Nothing
            , luaToolboxActivation = Nothing
            }

-------------------------------------------------------------------------------
-- The binary
-------------------------------------------------------------------------------

{- | A stand-in model calls each tool once. Its API gives the description of
the tools, and the servers behind the tools are down.
-}
runTest :: Assertion
runTest = refused $ \closed -> do
    requests <- newIORef []
    let app req respond
            | Wai.rawPathInfo req == "/openapi.json" = json respond spec
            | otherwise = do
                body <- Wai.strictRequestBody req
                modifyIORef' requests (body :)
                json respond (modelAnswer (Aeson.decode body))
        json respond v = respond (Wai.responseLBS HttpTypes.status200 [("Content-Type", "application/json")] (Aeson.encode v))
    Warp.testWithApplication (pure app) $ \port -> withSystemTempDirectory "http-failure-run" $ \dir -> do
        tables <- makeAbsolute "test/data/toy-postgrest-body.json"
        createDirectory (dir </> "home")
        let box :: Text -> Text -> Aeson.Value
            box tag specUrl = Aeson.object ["tag" .= tag, "contents" .= Aeson.object ["SpecUrl" .= specUrl, "BaseUrl" .= localUrl closed, "Secrets" .= secrets]]
        Aeson.encodeFile (dir </> "agent.json") $
            Aeson.object
                [ "tag" .= ("OpenAIAgentDescription" :: Text)
                , "contents"
                    .= Aeson.object
                        [ "slug" .= ("caller" :: Text)
                        , "apiKeyId" .= ("" :: Text)
                        , "flavor" .= ("openai" :: Text)
                        , "modelUrl" .= localUrl port
                        , "modelName" .= ("m" :: Text)
                        , "announce" .= ("calls" :: Text)
                        , "systemPrompt" .= (["Call the tools."] :: [Text])
                        , "openApiToolboxes" .= [box "OpenAPIServer" (localUrl port <> "/openapi.json")]
                        , "postgrestToolboxes" .= [box "PostgRESTServer" ("file://" <> Text.pack tables)]
                        ]
                ]
        environment <- getEnvironment
        let isolated = ("HOME", dir </> "home") : [kv | kv@(k, _) <- environment, k /= "HOME", take 4 k /= "XDG_"]
            args = ["--agent-file", dir </> "agent.json", "run", "--session-file", dir </> "session.json", "-p", "go"]
        (code, out, err) <- readCreateProcessWithExitCode (proc "agents-exe" args){cwd = Just dir, env = Just isolated} ""
        assertBool (out <> err) (code == ExitSuccess)
        session <- Text.decodeUtf8Lenient . LByteString.toStrict <$> LByteString.readFile (dir </> "session.json")
        sent <- map (Text.decodeUtf8Lenient . LByteString.toStrict) <$> readIORef requests
        forM_ (Text.pack out : Text.pack err : session : sent) assertNoKey
        length sent @?= 2
        let failure = "could not reach 127.0.0.1:" <> Text.pack (show closed) <> ": connection refused"
        assertHas failure session
        assertBool "each tool's answer is in the request" (any ((>= 2) . Text.count failure) sent)

-- | The tools called once, then a text.
modelAnswer :: Maybe Aeson.Value -> Aeson.Value
modelAnswer request = Aeson.object ["choices" .= [Aeson.object ["index" .= (0 :: Int), "finish_reason" .= reason, "message" .= message]]]
  where
    answered = or [KeyMap.lookup "role" m == Just "tool" | Aeson.Object m <- list "messages"]
    names = [n | Aeson.Object t <- list "tools", Just (Aeson.Object f) <- [KeyMap.lookup "function" t], Just n <- [KeyMap.lookup "name" f]]
    list name = case request of
        Just (Aeson.Object o) | Just (Aeson.Array xs) <- KeyMap.lookup name o -> toList xs
        _ -> []
    reason :: Text
    reason = if answered then "stop" else "tool_calls"
    message
        | answered = Aeson.object ["role" .= ("assistant" :: Text), "content" .= ("done" :: Text)]
        | otherwise = Aeson.object ["role" .= ("assistant" :: Text), "content" .= Aeson.Null, "tool_calls" .= zipWith call [1 :: Int ..] names]
    call i name =
        Aeson.object
            [ "id" .= ("c" <> Text.pack (show i))
            , "type" .= ("function" :: Text)
            , "function" .= Aeson.object ["name" .= name, "arguments" .= ("{}" :: Text)]
            ]
