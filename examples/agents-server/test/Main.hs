{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- | Integration tests for @agents-server@: the application on a random
port, a mock LLM, and real HTTP requests.
-}
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (async, wait)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, tryPutMVar)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.List as List
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (Header, Method, status200, statusCode, urlEncode)
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Prod.Tracer (Tracer (..), silent)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.Environment (lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (IOMode (..), hPutStrLn, stderr, withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (exitImmediately)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.Runners (parseOptions, tryIngredients)

import AcmeTests (acmeTests)
import AgentsServer.Acme (noAcmeFlags)
import AgentsServer.Api
import AgentsServer.Auth (authTokensFromList, authenticate, bearerToken, loadAuthTokens, tokenDigest)
import AgentsServer.Log (failureReason, failureReasonLimit, hostTraceLogger, newHandleLogger, silentLogger)
import AgentsServer.Server (ServerOptions (..), agentsServerOptions, runServer)
import MarkdownTests (markdownTests)
import ModelAddressServerTests (modelAddressServerTests)
import SessionBudgetServerTests (sessionBudgetServerTests)
import SessionValuesServerTests (sessionValuesServerTests)
import SessionExportTests (sessionExportTests)
import TemplateFormTests (templateFormTests)
import NarrowReloadTests (narrowReloadTests)
import TypedKeyServerTests (typedKeyServerTests)
import Control.Exception (IOException, SomeException, finally, try)
import qualified Options.Applicative as Options
import qualified System.Agents.Tools.ScriptRuntime as ScriptRuntime
import System.Agents.AgentFactory (Completion)
import System.Agents.FailureCause (FailureCause (..), causeOfText, failureCodeText)
import System.Agents.Host
import System.Agents.Host.Runner (withSessionRunner)
import System.Agents.SessionSandbox.Backend (ExecRequest (..), SandboxBackend (..), SandboxHostId (..))
import System.Agents.SessionSandbox.Fake (FakeSandbox (..), fakeSandbox)
import System.Agents.SessionSandbox.Manager (SandboxConfig (..), defaultSandboxConfig)
import System.Agents.Session.Base (LlmCompletion (..), LlmResponse (..), LlmToolCall (..))
import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import qualified Data.Map.Strict as Map
import System.Agents.Tools.Params.Types (ProcessValue (..))

{- | One test at a time unless @-j@ or @TASTY_NUM_THREADS@ says otherwise:
the tests all start by entering the same top-level values, and with
several of them doing so at once the GHC 9.10 runtime can lose the wakeup
of threads blocked on a black hole (GHC issue #26324, fixed upstream after
9.10.3), leaving tests blocked forever where no timeout or signal reaches
them. A watchdog ends the process if the suite runs far longer than it
ever should, so a hang that is left fails instead of waiting for a kill.

The suite runs like 'defaultMain', without tasty's signal handlers: they
turn SIGTERM into an exception for the main thread, whose clean-up then
waits for every test thread, forever if one is stuck as above. Left to
its default, SIGTERM ends the process.
-}
main :: IO ()
main = do
    threads <- lookupEnv "TASTY_NUM_THREADS"
    when (threads == Nothing) $ setEnv "TASTY_NUM_THREADS" "1"
    _ <- forkIO $ do
        threadDelay (suiteLimitSeconds * 1_000_000)
        hPutStrLn stderr ("agents-server-tests: still running after " <> show suiteLimitSeconds <> " seconds, giving up")
        exitImmediately (ExitFailure 2)
    opts <- parseOptions defaultIngredients tests
    case tryIngredients defaultIngredients opts tests of
        Nothing -> hPutStrLn stderr "agents-server-tests: no tasty ingredient agreed to run" >> exitFailure
        Just run -> run >>= \ok -> if ok then exitSuccess else exitFailure

-- | Far above the few seconds the suite takes.
suiteLimitSeconds :: Int
suiteLimitSeconds = 300

tests :: TestTree
tests =
    testGroup
        "agents-server"
        [ testCase "events stream: snapshot, then each run until it stops" eventsFlowTest
        , testCase "wait=true: blocked session, then final answer, no events needed" waitFlowTest
        , testCase "event streams send keepalives" keepAliveTest
        , testCase "listing pages by update time, deleting with a dry run" listDeleteTest
        , testCase "agents and health" agentsHealthTest
        , testCase "errors have a status and a code" errorsTest
        , testCase "shutdown ends event streams and releases waiting requests" shutdownTest
        , testCase "with tokens, callers need one and only see their own sessions" authTest
        , testCase "sealed sessions and session tokens" sessionTokenTest
        , testCase "tokens files hold hashed or plain tokens" tokensFileTest
        , testCase "MCP over HTTP: initialize, list tools, call an agent" mcpTest
        , testCase "MCP over HTTP: a call stopping on deferred calls reports the tokens" mcpDeferredTest
        , testCase "MCP over HTTP: Agents-Param- headers and _meta set session params" mcpParamsTest
        , testCase "PUT params, 409 params_required on lapsed params, fork with params" sessionParamsTest
        , testCase "without authentication, non-local browser origins are refused" originTest
        , testCase "CORS: preflight, matching origins, refused origins, SSE" corsTest
        , testCase "CORS: --cors-origin '*' is refused at startup with --auth-tokens" corsWildcardStartupTest
        , testCase "with --stream-tokens, answers arrive as text.delta events" streamingTest
        , testCase "owners with their own API keys call the LLM with them, others with the shared ones" ownerApiKeysTest
        , testCase "--owner-api-keys is refused at startup without --auth-tokens" ownerApiKeysStartupTest
        , testCase "without an API keys file, the LLM is called without authentication" noApiKeysTest
        , testCase "admins store agents, which serve sessions and MCP until deleted" storedAgentsTest
        , testCase "a stored agent carries its bash tools and names stored helpers" storedAgentFilesTest
        , -- It sets the process-wide tool runtime configuration, which every
          -- other test's bash tools read: it runs once they have all finished.
          after AllFinish "!/runtime.sandbox loads only with --sandbox/" $
            testCase "a bash tool declaring runtime.sandbox loads only with --sandbox" sandboxOptionTest
        , testCase "without admin owners, storing agents is disabled" agentEditsDisabledTest
        , testCase "replacing or deleting a stored agent stops its MCP server" storedAgentMcpReleaseTest
        , testCase "the openapi document covers every route and resolves" openApiTest
        , testCase "the chat page is served only when it is enabled" uiPageTest
        , testCase "the favicon is served without a token" faviconTest
        , testCase "EventSource may carry its token as a query parameter" accessTokenTest
        , testCase "an attached file is stored on the turn that carried it" mediaRoundTripTest
        , testCase "--socket: /healthz answers over a Unix domain socket, and over TCP" socketHealthzTest
        , testCase "--no-tcp: only the Unix socket listens" noTcpTest
        , testCase "--no-tcp without --socket is refused at startup" noTcpStartupTest
        , testCase "--no-tcp is off unless given" noTcpFlagTest
        , testCase "reconnecting with Last-Event-ID replays exactly the missed events" reconnectLastEventIdTest
        , testCase "GET /v1/events sees session.created and session.deleted" crossSessionEventsTest
        , testCase "GET /v1/events is owner-scoped when auth is on" ownerScopedEventsTest
        , testCase "POST /v1/sessions with no prompt creates an idle session with no turn" createNoPromptTest
        , testCase "POST and GET /v1/sessions/:id/mail send and list mail" mailRouteTest
        , testCase "a message posted while the last answer is written is answered, and wait=true covers it" lateMessageTest
        , testCase "DELETE /v1/sessions/:id/mail cancels and purges pending mail, and reports it" mailDropTest
        , testCase "a full mailbox refuses normal mail but not an interrupt; a purge frees it" mailboxFullTest
        , testCase "POST /v1/sessions with sandbox_from: the answer, the refusals, other owners, the cap" sandboxFromRouteTest
        , testCase "GET and POST /v1/sessions/:id/sandbox/recover: plan, discard, keep, refusals, events" sandboxRecoverRouteTest
        , testCase "GET /v1/sessions/:id/sandbox/files and /sandbox/file: listing, bytes, headers, 409, 413, auth" sandboxFilesRouteTest
        , testCase "declared tools: listed, always deferred, completed by continuation, answered" declaredToolsTest
        , testCase "a script's call of a declared tool: pending with its script field, answered, cancelled" scriptCallsTest
        , testCase "session tools: declared on create, deferred, kept across a restart, inherited by fork" sessionToolsTest
        , testCase "POST /v1/sessions/:id/fork forks whole, at a turn, with a new agent, and refuses bad input" forkRouteTest
        , testCase "POST /v1/sessions/:id/continue: a new frame in place, the archive hidden, read-only and forkable" continueRouteTest
        , testCase "named sessions: named on create, renamed and cleared, kept by runs, refused when invalid" renameRouteTest
        , testCase "template agents: parameters listed, required on create, pinned across a restart and a fork" templateAgentTest
        , testCase "template agents: a template the operator gave every value loads as a plain agent" templateSuppliedTest
        , testCase "template agents: annotated values are proposed, a one-of list is enforced on create" templateProposedTest
        , testCase "named sessions: only the owner renames, never a session token, never an archive" renameAuthTest
        , testCase "GET .../tools: an agent's and a session's tools now, activation, MCP list changes" toolListTest
        , testCase "session.failed logs a bounded, redacted reason and a category; successes log as before" failureReasonLogTest
        , testCase "failure reasons: credentials blanked, long ones cut, causes classified" failureReasonUnitTest
        , testCase "an attached image the model refuses: failed, then resume goes on without it" (refusedImageTest aPng False)
        , testCase "the same with --stream-tokens" (refusedImageTest aPng True)
        , testCase "an attached PDF the model refuses: the same" (refusedImageTest aPdf False)
        , testCase "a refused PDF with --stream-tokens" (refusedImageTest aPdf True)
        , testCase "an image and a PDF: the failure names both, resume keeps the image" refusedMixTest
        , testCase "a model that is too slow: the cause in the view, the list, the event and the log, after a restart too; a good run clears it" failureCauseTest
        , acmeTests withSocketServer getFreePort
        , markdownTests
        , templateFormTests
        , sessionExportTests
        , sessionBudgetServerTests
        , sessionValuesServerTests
        , modelAddressServerTests
        , typedKeyServerTests
        , narrowReloadTests
        ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

eventsFlowTest :: Assertion
eventsFlowTest = withServer deferAll (firstThen [remoteCall "call_1"]) $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
    created @?= 201
    field "status" view @?= "ready"
    let sid = textField "session_id" view
    withEvents srv sid $ \next -> do
        (kind0, snapshot) <- next
        (kind0, field "status" snapshot) @?= ("snapshot", "ready")
        (resumed, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
        assertBool ("resume answers 200 or 202, got " <> show resumed) (resumed `elem` [200, 202])
        firstRun <- untilStopped next
        let kinds = map fst firstRun
        assertBool ("first run: " <> show kinds) ("run.started" `elem` kinds && "session.updated" `elem` kinds)
        drop (length kinds - 2) kinds @?= ["calls.deferred", "run.stopped"]
        field "status" (snd (last firstRun)) @?= "waiting_external"
        token <- case [d | ("calls.deferred", d) <- firstRun] of
            [d] | [c] <- arrayField "calls" d -> pure (textField "continuation_token" c)
            other -> assertFailure ("expected one deferred call, got " <> show other)
        (completed, _) <- call srv "POST" ("/v1/continuations/" <> token) (Just (Aeson.object ["result" .= ("42" :: Text)]))
        assertBool ("continuation answers 200 or 202, got " <> show completed) (completed `elem` [200, 202])
        secondRun <- untilStopped next
        assertBool ("second run: " <> show (map fst secondRun)) ("run.started" `elem` map fst secondRun)
        field "status" (snd (last secondRun)) @?= "idle"

{- | A tool declared by schema only ('DeclaredToolbox') is listed with the
agent and given to the model; its call is deferred although the agent's
policy says @runSync@, shows on the @calls.deferred@ event and on @GET
pending@ with the same @tool_call_id@, and the result posted to its
continuation is what the model answers from.
-}
declaredToolsTest :: Assertion
declaredToolsTest = do
    seenTools <- newIORef ByteString.empty
    let complete :: Completion
        complete c = do
            writeIORef seenTools (LByteString.toStrict (Aeson.encode c.completeTools))
            case c.completeToolResponses of
                [] -> pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [weatherCall])
                responses ->
                    let said = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (map snd responses)))
                     in pure (LlmResponse (Just ("answer from " <> said)) Nothing Aeson.Null Nothing, [])
    withServer declaredWeather complete $ \srv -> do
        (_, agents) <- call srv "GET" "/v1/agents" Nothing
        case agents of
            Aeson.Array xs | [a] <- Vector.toList xs -> map (field "name") (arrayField "tools" a) @?= ["get_weather"]
            other -> assertFailure ("expected one agent, got " <> show other)
        (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        created @?= 201
        let sid = textField "session_id" view
        withEvents srv sid $ \next -> do
            (kind0, _) <- next
            kind0 @?= "snapshot"
            (resumed, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
            assertBool ("resume answers 200 or 202, got " <> show resumed) (resumed `elem` [200, 202])
            firstRun <- untilStopped next
            field "status" (snd (last firstRun)) @?= "waiting_external"
            tools <- readIORef seenTools
            assertBool ("the model was given the declared tool and its schema: " <> show tools) ("get_weather" `ByteString.isInfixOf` tools && "City name" `ByteString.isInfixOf` tools)
            deferred <- case [d | ("calls.deferred", d) <- firstRun] of
                [d] | [c] <- arrayField "calls" d -> pure c
                other -> assertFailure ("expected one deferred call, got " <> show other)
            textField "tool" deferred @?= "get_weather"
            field "disposition" deferred @?= Aeson.object ["tag" .= ("defer" :: Text), "reason" .= ("declared" :: Text)]
            let callId = textField "tool_call_id" deferred
                token = textField "continuation_token" deferred
            assertBool "a deferred call has a tool_call_id" (not (Text.null callId))
            (pendingStatus, pending) <- call srv "GET" ("/v1/sessions/" <> sid <> "/pending") Nothing
            pendingStatus @?= 200
            [(textField "tool_call_id" c, textField "continuation_token" c) | c <- arrayField "calls" pending] @?= [(callId, token)]
            (_, again) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
            map (textField "tool_call_id") (arrayField "pending" again) @?= [callId]
            (completed, _) <- call srv "POST" ("/v1/continuations/" <> token) (Just (Aeson.object ["result" .= ("sunny in Lyon" :: Text)]))
            assertBool ("continuation answers 200 or 202, got " <> show completed) (completed `elem` [200, 202])
            secondRun <- untilStopped next
            field "status" (snd (last secondRun)) @?= "idle"
        (_, final) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
        arrayField "pending" final @?= []
        let transcript = LByteString.toStrict (Aeson.encode (field "session" final))
        assertBool "the model answered from the posted result" ("answer from" `ByteString.isInfixOf` transcript && "sunny in Lyon" `ByteString.isInfixOf` transcript)
  where
    weatherCall =
        LlmToolCall $
            Aeson.object
                [ "id" .= ("call_w" :: Text)
                , "type" .= ("function" :: Text)
                , "function" .= Aeson.object ["name" .= ("get_weather" :: Text), "arguments" .= ("{\"city\":\"Lyon\"}" :: Text)]
                ]

-- | Agent config: one declared tool, under a policy that would run it.
declaredWeather :: String
declaredWeather =
    Char8.unpack . LByteString.toStrict . Aeson.encode $
        Aeson.object
            [ "toolCallPolicyConfig"
                .= Aeson.object
                    [ "default" .= runSync
                    , "rules" .= [Aeson.object ["tool" .= ("get_weather" :: Text), "disposition" .= runSync]]
                    ]
            , "builtinToolboxes"
                .= [ Aeson.object
                        [ "tag" .= ("DeclaredToolbox" :: Text)
                        , "contents"
                            .= Aeson.object
                                [ "Name" .= ("client" :: Text)
                                , "Description" .= ("Tools the client runs" :: Text)
                                , "Tools" .= [weatherTool]
                                ]
                        ]
                   ]
            ]
  where
    runSync = Aeson.object ["tag" .= ("runSync" :: Text)]
    weatherTool =
        Aeson.object
            [ "name" .= ("get_weather" :: Text)
            , "description" .= ("Current weather for a city" :: Text)
            , "inputSchema"
                .= Aeson.object
                    [ "type" .= ("object" :: Text)
                    , "properties" .= Aeson.object ["city" .= Aeson.object ["type" .= ("string" :: Text), "description" .= ("City name" :: Text)]]
                    , "required" .= ["city" :: Text]
                    ]
            ]

{- | A Lua script calls the declared tool: its call is pending like one of the
model's, with a @script@ field more, and the script goes on with the posted
result. A cancel stops a script that waits, and closes its call.
-}
scriptCallsTest :: Assertion
scriptCallsTest = withSystemTempDirectory "agents-server" $ \dir ->
    withServerConfigIn dir Nothing scriptedWeather (\cfg -> cfg{hcCompletion = Just (const complete)}) id $ \srv -> do
        let start = do
                (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody []))
                assertBool ("created, got " <> show created) (created `elem` [201, 202])
                pure (textField "session_id" view)
            pendingOne sid = do
                blocked <- awaitStatus srv sid "waiting_external"
                case arrayField "pending" blocked of
                    [c] -> pure c
                    other -> assertFailure ("expected one pending call, got " <> show other)
            post c result = call srv "POST" ("/v1/continuations/" <> textField "continuation_token" c) (Just (Aeson.object ["result" .= (result :: Text)]))
        sid <- start
        first <- pendingOne sid
        (textField "tool" first, field "index" (field "script" first), textField "tool" (field "script" first))
            @?= ("get_weather", Aeson.Number 1, "lua_box_execute")
        (ok, _) <- post first "{\"sky\": \"clear\"}"
        assertBool ("answered, got " <> show ok) (ok `elem` [200, 202])
        final <- awaitStatus srv sid "idle"
        assertBool "the script read the answer" ("the sky is clear" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode (field "session" final)))
        (again, err) <- post first "twice"
        (again, field "error" err) @?= (409, "token_already_completed")

        other <- start
        waiting <- pendingOne other
        (cancelled, stopped) <- call srv "POST" ("/v1/sessions/" <> other <> "/cancel") Nothing
        (cancelled, field "status" stopped) @?= (200, "ready")
        (late, lateErr) <- post waiting "late"
        (late, field "error" lateErr) @?= (409, "token_already_completed")
  where
    complete :: Completion
    complete c =
        pure $ case c.completeToolResponses of
            [] -> (LlmResponse Nothing Nothing Aeson.Null Nothing, [scriptCall])
            _ -> (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])
    scriptCall =
        LlmToolCall $
            Aeson.object
                [ "id" .= ("call_lua" :: Text)
                , "type" .= ("function" :: Text)
                , "function"
                    .= Aeson.object
                        [ "name" .= ("lua_box_execute" :: Text)
                        , "arguments" .= Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (Aeson.object ["script" .= ("return 'the sky is ' .. tools.call('get_weather', {city = 'Lyon'}).output.sky" :: Text)])))
                        ]
                ]
    scriptedWeather = case Aeson.decode (LByteString.fromStrict (Char8.pack declaredWeather)) of
        Just (Aeson.Object o)
            | Just (Aeson.Array boxes) <- KeyMap.lookup "builtinToolboxes" o ->
                Char8.unpack . LByteString.toStrict . Aeson.encode . Aeson.Object $
                    KeyMap.insert "builtinToolboxes" (Aeson.toJSON (foldr (:) [luaBox] boxes)) o
        _ -> declaredWeather
    luaBox =
        Aeson.object
            [ "tag" .= ("LuaToolbox" :: Text)
            , "contents"
                .= Aeson.object
                    [ "Name" .= ("box" :: Text)
                    , "Description" .= ("Lua" :: Text)
                    , "MaxMemoryMB" .= (64 :: Int)
                    , "MaxExecutionTimeSeconds" .= (20 :: Int)
                    , "AllowedTools" .= ["get_weather" :: Text]
                    , "AllowedHosts" .= ([] :: [Text])
                    ]
            ]

{- | Tools declared on @POST \/v1\/sessions@ (@tools@) are added to that
session only, on top of the agent's own: the model is given them, a call to
one is deferred (although the agent's policy says @runSync@), and it is
completed by continuation. A name the agent already has, or one given twice,
answers 422 @tool_name_clash@; a message cannot change them. They are kept
with the session: after a restart (a new server over the same database) the
rebuilt agent has them again, and a fork inherits them.
-}
{- | An agent file that is a @.tramaj@ template reading a parameter the
operator did not supply (feature 1cdd405e): listed with its
@template_parameters@, refused without its value or with names it does not
ask for, evaluated per session with the values given (as --set would pass
them, next to the operator's own), and pinned: the session keeps them
across a restart and a fork.
-}
templateAgentTest :: Assertion
templateAgentTest = withSystemTempDirectory "agents-server" $ \dir -> do
    let tmpl = dir </> "tmpl.tramaj"
    writeFile tmpl templateAgentSource
    prompts <- newIORef []
    let complete :: OSAgentNode -> Completion
        complete node _ = do
            modifyIORef' prompts (Base.systemPrompt node.osNodeConfig :)
            pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])
        team = Map.fromList [("team", ProcessValue (Aeson.String "core") False)]
        serve = withServerConfigIn dir Nothing "{}" (\cfg -> cfg{hcAgentFiles = cfg.hcAgentFiles <> [tmpl], hcCompletion = Just complete, hcProcessParams = team}) id
        create srv agent values = call srv "POST" "/v1/sessions" (Just (Aeson.object (["agent" .= (agent :: Text), "prompt" .= ("hi" :: Text)] <> ["template_params" .= Aeson.object values | not (null values)])))
        greeting g = ["greeting" .= (g :: Text)]
    sid <- serve $ \srv -> do
        (_, agents) <- call srv "GET" "/v1/agents" Nothing
        case [a | a <- either (const []) id (Aeson.parseEither Aeson.parseJSON agents), textField "slug" a == "tmpl-test"] of
            [a] -> do
                textField "description" a @?= "a template agent"
                case arrayField "template_parameters" a of
                    [p] -> do
                        textField "name" p @?= "greeting"
                        textField "description" p @?= "How to greet"
                        field "required" p @?= Aeson.Bool True
                        arrayField "proposed" p @?= []
                    other -> assertFailure ("expected greeting only (team is supplied by the operator), got " <> show other)
            other -> assertFailure ("expected the template agent listed once, got " <> show other)
        (_, one) <- call srv "GET" "/v1/agents/tmpl-test" Nothing
        map (textField "name") (arrayField "template_parameters" one) @?= ["greeting"]
        (_, plain) <- call srv "GET" "/v1/agents/server-test" Nothing
        field "template_parameters" plain @?= Aeson.Null

        (missing, missingErr) <- create srv "tmpl-test" []
        (missing, field "error" missingErr) @?= (422, "template_params_required")
        assertBool ("the error names the parameter: " <> show missingErr) ("greeting" `Text.isInfixOf` textField "message" missingErr)
        (unknown, unknownErr) <- create srv "tmpl-test" (greeting "hello" <> ["colour" .= ("red" :: Text)])
        (unknown, field "error" unknownErr) @?= (422, "unknown_template_params")
        (forPlain, forPlainErr) <- create srv "server-test" (greeting "hello")
        (forPlain, field "error" forPlainErr) @?= (422, "unknown_template_params")

        (created, view) <- create srv "tmpl-test" (greeting "hello")
        created @?= 201
        field "template_params" view @?= Aeson.object (greeting "hello")
        let sid = textField "session_id" view
        _ <- awaitStatus srv sid "idle"
        (created2, view2) <- create srv "tmpl-test" (greeting "bonjour")
        created2 @?= 201
        _ <- awaitStatus srv (textField "session_id" view2) "idle"
        seen <- readIORef prompts
        assertBool ("each session runs the agent its values evaluate to: " <> show seen) (["Greet with hello for core."] `elem` seen && ["Greet with bonjour for core."] `elem` seen)
        (_, listed) <- call srv "GET" "/v1/sessions?limit=10" Nothing
        assertBool "the listing shows the pinned values" (Aeson.object (greeting "hello") `elem` map (field "template_params") (arrayField "sessions" listed))
        pure sid

    -- Restart: a new host over the same database evaluates the template
    -- again with the session's pinned values.
    writeIORef prompts []
    serve $ \srv -> do
        (_, view) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
        field "template_params" view @?= Aeson.object (greeting "hello")
        (posted, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object ["prompt" .= ("again" :: Text)]))
        assertBool ("message answers 200 or 202, got " <> show posted) (posted `elem` [200, 202])
        _ <- awaitStatus srv sid "idle"
        readIORef prompts >>= (@?= [["Greet with hello for core."]])

        -- A fork keeps the values, and runs the same agent.
        (forkStatus, forked) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
        forkStatus @?= 201
        field "template_params" forked @?= Aeson.object (greeting "hello")
        let forkSid = textField "session_id" forked
        writeIORef prompts []
        (forkPosted, _) <- call srv "POST" ("/v1/sessions/" <> forkSid <> "/messages") (Just (Aeson.object ["prompt" .= ("and the fork?" :: Text)]))
        assertBool ("message answers 200 or 202, got " <> show forkPosted) (forkPosted `elem` [200, 202])
        _ <- awaitStatus srv forkSid "idle"
        readIORef prompts >>= (@?= [["Greet with hello for core."]])

        -- Continuing into the template from another session is refused, with a reason.
        (_, plainView) <- create srv "server-test" []
        let plainSid = textField "session_id" plainView
        _ <- awaitStatus srv plainSid "idle"
        (cont, contErr) <- call srv "POST" ("/v1/sessions/" <> plainSid <> "/continue") (Just (Aeson.object ["agent" .= ("tmpl-test" :: Text), "prompt" .= ("go" :: Text)]))
        assertBool ("continue into a template is refused: " <> show (cont, contErr)) (cont >= 400 && "new session" `Text.isInfixOf` textField "message" contErr)

-- | With every value from the operator, a template is a plain agent: no form.
templateSuppliedTest :: Assertion
templateSuppliedTest = withSystemTempDirectory "agents-server" $ \dir -> do
    let tmpl = dir </> "tmpl.tramaj"
    writeFile tmpl templateAgentSource
    let values = Map.fromList [(k, ProcessValue (Aeson.String v) False) | (k, v) <- [("team", "core"), ("greeting", "hi")]]
    withServerConfigIn dir Nothing "{}" (\cfg -> cfg{hcAgentFiles = cfg.hcAgentFiles <> [tmpl], hcCompletion = Just (const mockCompletion), hcProcessParams = values}) id $ \srv -> do
        (status, a) <- call srv "GET" "/v1/agents/tmpl-test" Nothing
        status @?= 200
        field "template_parameters" a @?= Aeson.Null
        (created, view) <- call srv "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("tmpl-test" :: Text), "prompt" .= ("hi" :: Text)]))
        created @?= 201
        field "template_params" view @?= Aeson.Null

{- | A template annotating its parameters with proposed values (feature
3a82744f): @GET /v1/agents@ lists them with @closed@, a session's value for
a @one-of@ parameter must be listed, and a @proposed@ one takes any value.
The model row is looked up by name, so only a proposed value evaluates it.
-}
templateProposedTest :: Assertion
templateProposedTest = withSystemTempDirectory "agents-server" $ \dir -> do
    let tmpl = dir </> "picker.tramaj"
    writeFile tmpl pickerAgentSource
    models <- newIORef []
    let complete :: OSAgentNode -> Completion
        complete node _ = do
            modifyIORef' models (Base.modelName node.osNodeConfig :)
            pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])
        create srv values = call srv "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("picker" :: Text), "prompt" .= ("hi" :: Text), "template_params" .= Aeson.object values]))
    withServerConfigIn dir Nothing "{}" (\cfg -> cfg{hcAgentFiles = cfg.hcAgentFiles <> [tmpl], hcCompletion = Just complete}) id $ \srv -> do
        (_, a) <- call srv "GET" "/v1/agents/picker" Nothing
        case arrayField "template_parameters" a of
            [m, t] -> do
                textField "name" m @?= "model"
                arrayField "proposed" m @?= ["mock-small", "mock-large"]
                field "closed" m @?= Aeson.Bool True
                textField "name" t @?= "tone"
                arrayField "proposed" t @?= ["terse", "friendly"]
                field "closed" t @?= Aeson.Bool False
            other -> assertFailure ("expected model and tone, got " <> show other)
        (refused, err) <- create srv ["model" .= ("mock-huge" :: Text), "tone" .= ("terse" :: Text)]
        (refused, field "error" err) @?= (422, "template_failed")
        assertBool ("the error lists the choices: " <> show err) ("mock-small, mock-large" `Text.isInfixOf` textField "message" err)
        (created, view) <- create srv ["model" .= ("mock-large" :: Text), "tone" .= ("dry" :: Text)]
        created @?= 201
        _ <- awaitStatus srv (textField "session_id" view) "idle"
        readIORef models >>= (@?= ["mock-large"])

-- | A model picker: @model@ is one of two, @tone@ only suggested.
pickerAgentSource :: String
pickerAgentSource =
    unlines
        [ "@a=import(\"agents\", {}).vals"
        , "@models=[{name: \"mock-small\"}, {name: \"mock-large\"}]"
        , "!constraint(\"one-of\", $ctx.model, map($models, (m) => $m.name))"
        , "!constraint(\"proposed\", $ctx.tone, [\"terse\", \"friendly\"])"
        , "@model=fold(filter($models, (m) => eq($m.name, $ctx.model)), null, (acc, m) => $m)"
        , "$a.agent({"
        , "  slug: \"picker\","
        , "  apiKeyId: \"none\","
        , "  flavor: \"OpenAIv1\","
        , "  modelUrl: \"http://127.0.0.1:1\","
        , "  modelName: $model.name,"
        , "  announce: \"a model picker\","
        , "  systemPrompt: [\"Be `$ctx.tone`.\"],"
        , "  builtinToolboxes: [],"
        , "  mcpServers: [],"
        , "  parameters: [{name: \"model\", description: \"Which model\"}, {name: \"tone\"}]"
        , "})"
        ]

-- | An agent template reading @greeting@ and @team@.
templateAgentSource :: String
templateAgentSource =
    unlines
        [ "@a=import(\"agents\", {}).vals"
        , "$a.agent({"
        , "  slug: \"tmpl-test\","
        , "  apiKeyId: \"none\","
        , "  flavor: \"OpenAIv1\","
        , "  modelUrl: \"http://127.0.0.1:1\","
        , "  modelName: \"mock\","
        , "  announce: \"a template agent\","
        , "  systemPrompt: [\"Greet with `$ctx.greeting` for `$ctx.team`.\"],"
        , "  builtinToolboxes: [],"
        , "  mcpServers: [],"
        , "  parameters: [{name: \"greeting\", description: \"How to greet\"}, {name: \"team\", description: \"Which team\"}]"
        , "})"
        ]

sessionToolsTest :: Assertion
sessionToolsTest = withSystemTempDirectory "agents-server" $ \dir -> do
    seenTools <- newIORef ByteString.empty
    let complete :: Completion
        complete c = do
            writeIORef seenTools (LByteString.toStrict (Aeson.encode c.completeTools))
            case c.completeToolResponses of
                [] -> pure (LlmResponse Nothing Nothing Aeson.Null Nothing, [stockCall])
                responses ->
                    let said = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (map snd responses)))
                     in pure (LlmResponse (Just ("answer from " <> said)) Nothing Aeson.Null Nothing, [])
        serve = withServerConfigIn dir Nothing declaredWeather (\cfg -> cfg{hcCompletion = Just (const complete)}) id
        withTools tools extra = Just (createBody (("run", "none") : extra) `with` ["tools" .= tools])
    sid <- serve $ \srv -> do
        (clash, clashErr) <- call srv "POST" "/v1/sessions" (withTools [stockTool "get_weather"] [])
        (clash, field "error" clashErr) @?= (422, "tool_name_clash")
        (twice, twiceErr) <- call srv "POST" "/v1/sessions" (withTools [stockTool "lookup_stock", stockTool "lookup_stock"] [])
        (twice, field "error" twiceErr) @?= (422, "tool_name_clash")
        (invalid, _) <- call srv "POST" "/v1/sessions" (withTools [Aeson.object ["name" .= ("bad name!" :: Text)]] [])
        invalid @?= 400

        (created, view) <- call srv "POST" "/v1/sessions" (withTools [stockTool "lookup_stock"] [])
        created @?= 201
        map (textField "name") (arrayField "tools" view) @?= ["lookup_stock"]
        let sid = textField "session_id" view
        (fixed, fixedErr) <- call srv "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object ["prompt" .= ("more" :: Text), "tools" .= [stockTool "other"]]))
        (fixed, field "error" fixedErr) @?= (422, "tools_fixed")

        (resumed, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
        assertBool ("resume answers 200 or 202, got " <> show resumed) (resumed `elem` [200, 202])
        blocked <- awaitStatus srv sid "waiting_external"
        tools <- readIORef seenTools
        assertBool ("the model was given the session's tool and the agent's: " <> show tools) ("lookup_stock" `ByteString.isInfixOf` tools && "get_weather" `ByteString.isInfixOf` tools)
        case arrayField "pending" blocked of
            [c] -> do
                textField "tool" c @?= "lookup_stock"
                field "disposition" c @?= Aeson.object ["tag" .= ("defer" :: Text), "reason" .= ("declared" :: Text)]
            other -> assertFailure ("expected one pending call, got " <> show other)
        -- Another session of the same agent does not get this one's tools.
        (_, plain) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        arrayField "tools" plain @?= []
        pure sid

    -- Restart: a new host over the same database rebuilds the agent.
    serve $ \srv -> do
        (_, view) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
        map (textField "name") (arrayField "tools" view) @?= ["lookup_stock"]
        token <- case arrayField "pending" view of
            [c] -> pure (textField "continuation_token" c)
            other -> assertFailure ("expected one pending call after the restart, got " <> show other)
        writeIORef seenTools ByteString.empty
        (completed, _) <- call srv "POST" ("/v1/continuations/" <> token) (Just (Aeson.object ["result" .= ("ACME at 42" :: Text)]))
        assertBool ("continuation answers 200 or 202, got " <> show completed) (completed `elem` [200, 202])
        final <- awaitStatus srv sid "idle"
        let transcript = LByteString.toStrict (Aeson.encode (field "session" final))
        assertBool "the model answered from the posted result" ("answer from" `ByteString.isInfixOf` transcript && "ACME at 42" `ByteString.isInfixOf` transcript)
        rebuilt <- readIORef seenTools
        assertBool ("after the restart, the model is still given the session's tool: " <> show rebuilt) ("lookup_stock" `ByteString.isInfixOf` rebuilt)

        -- A fork inherits the tools, and its calls to them are deferred too.
        (forkedStatus, forked) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
        forkedStatus @?= 201
        map (textField "name") (arrayField "tools" forked) @?= ["lookup_stock"]
        let forkSid = textField "session_id" forked
        (posted, _) <- call srv "POST" ("/v1/sessions/" <> forkSid <> "/messages") (Just (Aeson.object ["prompt" .= ("and now?" :: Text)]))
        assertBool ("message answers 200 or 202, got " <> show posted) (posted `elem` [200, 202])
        forkBlocked <- awaitStatus srv forkSid "waiting_external"
        map (textField "tool") (arrayField "pending" forkBlocked) @?= ["lookup_stock"]
  where
    with (Aeson.Object a) extra = Aeson.Object (KeyMap.union (KeyMap.fromList [(k, v) | (k, v) <- extra]) a)
    with v _ = v
    stockCall =
        LlmToolCall $
            Aeson.object
                [ "id" .= ("call_s" :: Text)
                , "type" .= ("function" :: Text)
                , "function" .= Aeson.object ["name" .= ("lookup_stock" :: Text), "arguments" .= ("{\"ticker\":\"ACME\"}" :: Text)]
                ]
    stockTool :: Text -> Aeson.Value
    stockTool name =
        Aeson.object
            [ "name" .= name
            , "description" .= ("Latest price of a stock" :: Text)
            , "inputSchema"
                .= Aeson.object
                    [ "type" .= ("object" :: Text)
                    , "properties" .= Aeson.object ["ticker" .= Aeson.object ["type" .= ("string" :: Text)]]
                    , "required" .= ["ticker" :: Text]
                    ]
            ]

{- | @GET \/v1\/agents\/:slug\/tools@ and @GET \/v1\/sessions\/:id\/tools@
list the tools as they are at the time of the call. The agent has a
declared tool (always given, deferred) and an MCP server whose tools are in
an on-demand toolgroup: for the agent, and for a session that has not
activated it, they are listed but not active; once a run calls
@meta_activate_tool@, the session's list has them active, and the agent's
still does not. A session's own declared tools are in its list only. When
the server announces a tool list change, the server's @listed@ follows it
and the tool it added shows as @not_registered@, with a new fingerprint.
-}
toolListTest :: Assertion
toolListTest = withSystemTempDirectory "mcp-tools" $ \dir -> do
    let script = dir </> "mcp-stub.sh"
        trigger = dir </> "changed"
    writeFile script $
        unlines
            [ "#!/bin/bash"
            , "trigger=\"$1\""
            , "( while [ ! -f \"$trigger\" ]; do sleep 0.05; done; printf '{\"jsonrpc\":\"2.0\",\"method\":\"notifications/tools/list_changed\"}\\n' ) &"
            , "while IFS= read -r line; do"
            , "  id=$(printf '%s' \"$line\" | sed -n 's/.*\"id\" *: *\"\\{0,1\\}\\([0-9]*\\).*/\\1/p')"
            , "  case \"$line\" in"
            , "    *initialize*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"protocolVersion\":\"2024-11-05\",\"capabilities\":{\"tools\":{\"listChanged\":true}},\"serverInfo\":{\"name\":\"stub\",\"version\":\"0\"}}}\\n' \"$id\";;"
            , "    *tools/list*)"
            , "      if [ -f \"$trigger\" ]; then extra=',{\"name\":\"pong\",\"description\":\"q\",\"inputSchema\":{\"type\":\"object\",\"properties\":{}}}'; else extra=''; fi"
            , "      printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"tools\":[{\"name\":\"ping\",\"description\":\"p\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"host\":{\"type\":\"string\",\"description\":\"where\"}}}}%s]}}\\n' \"$id\" \"$extra\";;"
            , "  esac"
            , "done"
            ]
    perms <- getPermissions script
    setPermissions script (setOwnerExecutable True perms)
    let mcp =
            Aeson.object
                [ "tag" .= ("McpSimpleBinary" :: Text)
                , "contents"
                    .= Aeson.object
                        [ "name" .= ("stub" :: Text)
                        , "executable" .= script
                        , "args" .= [trigger]
                        , "Activation" .= Aeson.object ["tag" .= ("on-demand" :: Text), "toolgroup" .= ("net" :: Text)]
                        ]
                ]
        config = case Aeson.decodeStrict (Char8.pack declaredWeather) of
            Just (Aeson.Object o) -> Char8.unpack (LByteString.toStrict (Aeson.encode (Aeson.Object (KeyMap.insert "mcpServers" (Aeson.toJSON [mcp]) o))))
            _ -> declaredWeather
        named n v = [t | t <- arrayField "tools" v, textField "name" t == n]
        one n v = case named n v of
            [t] -> pure t
            other -> assertFailure ("expected one tool " <> Text.unpack n <> ", got " <> show other <> " in " <> show v)
        activate =
            LlmToolCall $
                Aeson.object
                    [ "id" .= ("call_a" :: Text)
                    , "type" .= ("function" :: Text)
                    , "function" .= Aeson.object ["name" .= ("meta_activate_tool" :: Text), "arguments" .= ("{\"toolgroup\":\"net\"}" :: Text)]
                    ]
    withServer config (firstThen [activate]) $ \srv -> do
        (status, agent) <- call srv "GET" "/v1/agents/server-test/tools" Nothing
        status @?= 200
        field "agent" agent @?= "server-test"
        field "session_id" agent @?= Aeson.Null
        weather <- one "get_weather" agent
        field "source" weather @?= Aeson.object ["kind" .= ("declared" :: Text), "name" .= ("client" :: Text)]
        (field "active" weather, field "deferred" weather) @?= (Aeson.Bool True, Aeson.Bool True)
        field "type" (field "city" (field "properties" (field "parameters" weather))) @?= "string"
        ping <- one "mcp_stub_ping" agent
        field "source" ping @?= Aeson.object ["kind" .= ("mcp" :: Text), "name" .= ("stub" :: Text)]
        field "active" ping @?= Aeson.Bool False
        field "activation" ping @?= Aeson.object ["tag" .= ("on-demand" :: Text), "toolgroup" .= ("net" :: Text)]
        activateTool <- one "meta_activate_tool" agent
        field "source" activateTool @?= Aeson.object ["kind" .= ("meta" :: Text), "name" .= ("activate" :: Text)]
        case arrayField "mcp_servers" agent of
            [server] -> do
                (field "name" server, field "runs" server, field "running" server) @?= ("stub", "host", Aeson.Bool True)
                (field "listed" server, field "not_registered" server) @?= (Aeson.toJSON ["mcp_stub_ping" :: Text], Aeson.toJSON ([] :: [Text]))
            other -> assertFailure ("expected one MCP server, got " <> show other)
        (_, again) <- call srv "GET" "/v1/agents/server-test/tools" Nothing
        field "fingerprint" again @?= field "fingerprint" agent

        (unknown, err) <- call srv "GET" "/v1/agents/nobody/tools" Nothing
        (unknown, field "error" err) @?= (404, "unknown_agent")
        (noSession, err2) <- call srv "GET" "/v1/sessions/00000000-0000-0000-0000-000000000001/tools" Nothing
        (noSession, field "error" err2) @?= (404, "unknown_session")

        -- A session with a tool of its own: listed for it, not for the agent.
        (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")] `withFields` ["tools" .= [stock]]))
        created @?= 201
        let sid = textField "session_id" view
        (_, fresh) <- call srv "GET" ("/v1/sessions/" <> sid <> "/tools") Nothing
        field "session_id" fresh @?= Aeson.String sid
        stockEntry <- one "lookup_stock" fresh
        (field "source" stockEntry, field "deferred" stockEntry) @?= (Aeson.object ["kind" .= ("session" :: Text), "name" .= Aeson.Null], Aeson.Bool True)
        named "lookup_stock" agent @?= []
        freshPing <- one "mcp_stub_ping" fresh
        field "active" freshPing @?= Aeson.Bool False

        -- A run activates the toolgroup: the session's list follows, the agent's does not.
        (resumed, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
        assertBool ("resume answers 200 or 202, got " <> show resumed) (resumed `elem` [200, 202])
        _ <- awaitStatus srv sid "idle"
        (_, activated) <- call srv "GET" ("/v1/sessions/" <> sid <> "/tools") Nothing
        afterPing <- one "mcp_stub_ping" activated
        field "active" afterPing @?= Aeson.Bool True
        _ <- one "meta_deactivate_tool" activated
        (_, agentAfter) <- call srv "GET" "/v1/agents/server-test/tools" Nothing
        agentPing <- one "mcp_stub_ping" agentAfter
        field "active" agentPing @?= Aeson.Bool False

        -- The server announces a change: what it lists follows, the agent keeps its tools.
        writeFile trigger ""
        let awaitListed :: Int -> IO Aeson.Value
            awaitListed n = do
                (_, v) <- call srv "GET" "/v1/agents/server-test/tools" Nothing
                case arrayField "mcp_servers" v of
                    [server] | Aeson.toJSON ["mcp_stub_ping" :: Text, "mcp_stub_pong"] == field "listed" server -> pure v
                    _ | n <= 0 -> assertFailure ("the MCP server's new list never showed: " <> show v)
                    _ -> threadDelay 50_000 >> awaitListed (n - 1)
        changed <- awaitListed 200
        case arrayField "mcp_servers" changed of
            [server] -> (field "not_registered" server, field "no_longer_listed" server) @?= (Aeson.toJSON ["mcp_stub_pong" :: Text], Aeson.toJSON ([] :: [Text]))
            other -> assertFailure ("expected one MCP server, got " <> show other)
        named "mcp_stub_pong" changed @?= []
        assertBool "a change gives a new fingerprint" (field "fingerprint" changed /= field "fingerprint" agent)
  where
    withFields (Aeson.Object a) extra = Aeson.Object (KeyMap.union (KeyMap.fromList extra) a)
    withFields v _ = v
    stock =
        Aeson.object
            [ "name" .= ("lookup_stock" :: Text)
            , "description" .= ("Latest price of a stock" :: Text)
            , "inputSchema" .= Aeson.object ["type" .= ("object" :: Text), "properties" .= Aeson.object ["ticker" .= Aeson.object ["type" .= ("string" :: Text)]]]
            ]

-- | Poll a session until it has this status (10 s at most), and answer its view.
awaitStatus :: Srv -> Text -> Aeson.Value -> IO Aeson.Value
awaitStatus srv sid wanted = go (200 :: Int)
  where
    go n = do
        (_, view) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
        if field "status" view == wanted
            then pure view
            else
                if n <= 0
                    then assertFailure ("session " <> Text.unpack sid <> " never reached " <> show wanted <> "; last: " <> show (field "status" view))
                    else threadDelay 50_000 >> go (n - 1)

{- | A client that disconnects mid-run and reconnects with @Last-Event-ID@
(G5) gets exactly the events it missed, replayed from the runner's ring,
and nothing it already saw.
-}
reconnectLastEventIdTest :: Assertion
reconnectLastEventIdTest = withServer deferAll (firstThen [remoteCall "call_1"]) $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
    created @?= 201
    let sid = textField "session_id" view
    firstBatch <- withIdEvents srv ("/v1/sessions/" <> sid <> "/events") $ \next -> do
        (kind0, _, _) <- next
        kind0 @?= "snapshot"
        (resumed, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
        assertBool ("resume answers 200 or 202, got " <> show resumed) (resumed `elem` [200, 202])
        untilStoppedWithId next
    (_, cutId, _) <- case firstBatch of
        (e : _) -> pure e
        [] -> assertFailure "expected at least one event"
    let srv2 = srv{srvHeaders = [("Last-Event-ID", Text.encodeUtf8 cutId)]}
    replayed <- withIdEvents srv2 ("/v1/sessions/" <> sid <> "/events") untilStoppedWithId
    -- No "snapshot": the reconnect replays from the ring instead.
    map (\(k, _, _) -> k) replayed @?= drop 1 (map (\(k, _, _) -> k) firstBatch)
    replayed @?= drop 1 firstBatch

-- | 'GET \/v1\/events' (no auth) sees a session being created and deleted,
-- across sessions -- the server-wide feed (G5).
crossSessionEventsTest :: Assertion
crossSessionEventsTest = withServer "{}" mockCompletion $ \srv ->
    withEventsAt srv "/v1/events" $ \next -> do
        (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        created @?= 201
        let sid = textField "session_id" view
        untilKind next "session.created"
        (deleted, _) <- call srv "DELETE" ("/v1/sessions/" <> sid) Nothing
        deleted @?= 200
        untilKind next "session.deleted"
  where
    untilKind next kind = do
        (k, _) <- next
        if k == kind then pure () else untilKind next kind

-- | With authentication on, @scope=all@ needs an admin owner, the default
-- scope is the caller's own, and one owner never sees another's events.
ownerScopedEventsTest :: Assertion
ownerScopedEventsTest = do
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
    withServerAuth (Just tokens) "{}" mockCompletion $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
        (refused, err) <- call alice "GET" "/v1/events?scope=all" Nothing
        (refused, field "error" err) @?= (403, "forbidden")
        withEventsAt alice "/v1/events" $ \nextAlice -> do
            (createdA, _) <- call alice "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
            createdA @?= 201
            untilKind nextAlice "session.created"
            (createdB, _) <- call bob "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
            createdB @?= 201
            stray <- timeout 300_000 nextAlice
            stray @?= Nothing
  where
    untilKind next kind = do
        (k, _) <- next
        if k == kind then pure () else untilKind next kind

waitFlowTest :: Assertion
waitFlowTest = withServer deferAll (firstThen [remoteCall "call_1"]) $ \srv -> do
    (created, blocked) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
    created @?= 201
    field "status" blocked @?= "waiting_external"
    let sid = textField "session_id" blocked
    token <- case arrayField "pending" blocked of
        [c] -> pure (textField "continuation_token" c)
        other -> assertFailure ("expected one pending call, got " <> show other)
    (refused, err) <- call srv "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object ["prompt" .= ("more" :: Text)]))
    (refused, field "error" err) @?= (409, "not_accepting_messages")
    (done, final) <- call srv "POST" ("/v1/continuations/" <> token <> "?wait=true") (Just (Aeson.object ["result" .= ("42" :: Text)]))
    done @?= 200
    field "status" final @?= "idle"
    arrayField "pending" final @?= []
    let transcript = LByteString.toStrict (Aeson.encode (field "session" final))
    assertBool "the tool result is in the session" ("42" `ByteString.isInfixOf` transcript)
    assertBool "the final answer is in the session" ("done" `ByteString.isInfixOf` transcript)
    (again, err2) <- call srv "POST" ("/v1/continuations/" <> token) (Just (Aeson.object ["result" .= ("43" :: Text)]))
    (again, field "error" err2) @?= (409, "token_already_completed")
    -- The mock LLM calls the tool again for the new message.
    (followUp, next) <- call srv "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("again" :: Text)]))
    (followUp, field "status" next) @?= (200, "waiting_external")
    (pendingStatus, pending) <- call srv "GET" ("/v1/sessions/" <> sid <> "/pending") Nothing
    (pendingStatus, length (arrayField "calls" pending)) @?= (200, 1)

keepAliveTest :: Assertion
keepAliveTest = withServer "{}" mockCompletion $ \srv -> do
    (_, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
    withRawEvents srv (textField "session_id" view) $ \nextFrame -> do
        first <- nextFrame
        assertBool ("snapshot first: " <> show first) ("event: snapshot" `ByteString.isPrefixOf` first)
        second <- nextFrame
        second @?= ": keepalive"

listDeleteTest :: Assertion
listDeleteTest = withServer "{}" mockCompletion $ \srv -> do
    sids <- mapM (const (textField "session_id" . snd <$> call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")])))) [1 :: Int, 2, 3]
    (_, page1) <- call srv "GET" "/v1/sessions?limit=2" Nothing
    length (arrayField "sessions" page1) @?= 2
    before <- case field "next_before" page1 of
        Aeson.String t -> pure t
        other -> assertFailure ("expected next_before, got " <> show other)
    (_, page2) <- call srv "GET" ("/v1/sessions?limit=2&before=" <> encode before) Nothing
    length (arrayField "sessions" page2) @?= 1
    field "next_before" page2 @?= Aeson.Null
    let listed = map (textField "session_id") (arrayField "sessions" page1 <> arrayField "sessions" page2)
    listed @?= reverse sids
    (_, ready) <- call srv "GET" "/v1/sessions?status=ready,idle&agent=server-test" Nothing
    length (arrayField "sessions" ready) @?= 3
    (_, running) <- call srv "GET" "/v1/sessions?status=running" Nothing
    arrayField "sessions" running @?= []
    (bogus, _) <- call srv "GET" "/v1/sessions?status=bogus" Nothing
    bogus @?= 400
    target <- case sids of
        (s : _) -> pure s
        [] -> assertFailure "no sessions created"
    (dryStatus, dry) <- call srv "DELETE" ("/v1/sessions/" <> target <> "?dry_run=true") Nothing
    (dryStatus, field "dry_run" dry, field "sessions" dry) @?= (200, Aeson.Bool True, Aeson.toJSON [target])
    (stillThere, root) <- call srv "GET" ("/v1/sessions/" <> target) Nothing
    stillThere @?= 200
    -- The relation (todos/helper-call-modes.md §7.1): none for a root; a
    -- session created under a parent is a detached one, and the listing
    -- filters on it.
    field "relation" root @?= Aeson.Null
    (_, childView) <- call srv "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("server-test" :: Text), "prompt" .= ("help" :: Text), "run" .= ("none" :: Text), "parent" .= target]))
    let child = textField "session_id" childView
    field "relation" childView @?= "detached"
    (_, detachedList) <- call srv "GET" ("/v1/sessions?parent=" <> target <> "&relation=detached") Nothing
    map (textField "session_id") (arrayField "sessions" detachedList) @?= [child]
    (_, callList) <- call srv "GET" ("/v1/sessions?parent=" <> target <> "&relation=call") Nothing
    arrayField "sessions" callList @?= []
    (bogusRelation, _) <- call srv "GET" "/v1/sessions?relation=bogus" Nothing
    bogusRelation @?= 400
    -- cancel_running deletes like a plain delete when nothing below runs.
    (deleted, plan) <- call srv "DELETE" ("/v1/sessions/" <> target <> "?cancel_running=true") Nothing
    (deleted, field "dry_run" plan, field "sessions" plan) @?= (200, Aeson.Bool False, Aeson.toJSON [child, target])
    (gone, err) <- call srv "GET" ("/v1/sessions/" <> target) Nothing
    (gone, field "error" err) @?= (404, "unknown_session")

-- | G2: no `prompt` (and no `media`) creates an idle session with no turn
-- and no run, unlike `prompt` present which behaves as today.
createNoPromptTest :: Assertion
createNoPromptTest = withServer "{}" mockCompletion $ \srv -> do
    (status, body) <- call srv "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("server-test" :: Text)]))
    status @?= 201
    field "status" body @?= Aeson.String "ready"
    arrayField "session" body @?= []
    let sid = textField "session_id" body
    (getStatus, got) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
    getStatus @?= 200
    field "status" got @?= Aeson.String "ready"
    arrayField "session" got @?= []

-- | POST posts a MailBody and answers a Receipt; GET lists it back, and
-- filters to only what is unread (which, with nothing ever run against
-- this session, is everything).
mailRouteTest :: Assertion
mailRouteTest = withServer "{}" mockCompletion $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
    created @?= 201
    let sid = textField "session_id" view
        mailBody =
            Aeson.object
                [ "body" .= Aeson.object ["tag" .= ("agentMessage" :: Text), "text" .= ("hi there" :: Text), "expectsReply" .= False]
                , "priority" .= ("normal" :: Text)
                ]
    (posted, receipt) <- call srv "POST" ("/v1/sessions/" <> sid <> "/mail") (Just mailBody)
    posted @?= 202
    case field "id" receipt of
        Aeson.String _ -> pure ()
        other -> assertFailure ("expected a receipt id, got " <> show other)
    field "duplicate" receipt @?= Aeson.Bool False

    (listed, page) <- call srv "GET" ("/v1/sessions/" <> sid <> "/mail") Nothing
    listed @?= 200
    length (arrayField "mail" page) @?= 1

    (listedUnread, unreadPage) <- call srv "GET" ("/v1/sessions/" <> sid <> "/mail?unread=true") Nothing
    listedUnread @?= 200
    length (arrayField "mail" unreadPage) @?= 1

    (missing, err) <- call srv "GET" "/v1/sessions/00000000-0000-0000-0000-000000000000/mail" Nothing
    (missing, field "error" err) @?= (404, "unknown_session")

{- | The message is accepted as mail and read by a run of its own; one with
@run: "none"@ stays unread. The mail says which starts a run.
-}
lateMessageTest :: Assertion
lateMessageTest = do
    entered <- newEmptyMVar
    gate <- newEmptyMVar
    withServer "{}" (\c -> tryPutMVar entered () >> readMVar gate >> mockCompletion c) $ \srv -> do
        (_, view) <- call srv "POST" "/v1/sessions" (Just (createBody []))
        readMVar entered
        let sid = textField "session_id" view
            post query fields = call srv "POST" ("/v1/sessions/" <> sid <> "/messages" <> query) (Just (Aeson.object fields))
            unread = snd <$> call srv "GET" ("/v1/sessions/" <> sid <> "/mail?unread=true") Nothing
        (accepted, _) <- post "" ["prompt" .= ("for later" :: Text), "run" .= ("none" :: Text)]
        accepted @?= 202
        waiting <- async $ post "?wait=true&timeout=30" ["prompt" .= ("one more thing" :: Text)]
        let twoUnread = (\page -> if length (arrayField "mail" page) == 2 then pure page else threadDelay 10_000 >> unread >>= twoUnread)
        page <- twoUnread =<< unread
        [KeyMap.lookup "startsRun" o | Aeson.Object o <- arrayField "mail" page] @?= [Nothing, Just (Aeson.Bool True)]
        putMVar gate ()
        (status, done) <- wait waiting
        (status, field "status" done) @?= (200, "idle")
        -- hello, its answer, both messages, their answer
        length (arrayField "turns" (field "session" done)) @?= 4
        left <- unread
        field "unread" left @?= Aeson.Number 0
        -- Nothing but a message that starts none: the session stays as it is.
        (_, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/mail") (Just (agentMail "normal" "by mail"))
        (_, still) <- call srv "GET" ("/v1/sessions/" <> sid <> "") Nothing
        (field "status" still, length (arrayField "turns" (field "session" still))) @?= ("idle", 4)

-- | Agent mail to a session, from no session: what a test fills a mailbox with.
agentMail :: Text -> Text -> Aeson.Value
agentMail priority text =
    Aeson.object
        [ "body" .= Aeson.object ["tag" .= ("agentMessage" :: Text), "text" .= text, "expectsReply" .= False]
        , "priority" .= priority
        ]

{- | An operator sees a session's pending mail, cancels one envelope, then
purges the rest; each dropped envelope is a @mail.dropped@ event, and the
list says how much is unread against each lane's limit.
-}
mailDropTest :: Assertion
mailDropTest = withServer "{}" mockCompletion $ \srv -> do
    (_, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
    let sid = textField "session_id" view
        mailPath = "/v1/sessions/" <> sid <> "/mail"
    withEventsAt srv ("/v1/sessions/" <> sid <> "/events") $ \next -> do
        receipts <- forM ["one", "two", "three"] $ \t -> snd <$> call srv "POST" mailPath (Just (agentMail "normal" t))
        (_, interrupt) <- call srv "POST" mailPath (Just (agentMail "interrupt" "stop that"))
        (listed, page) <- call srv "GET" (mailPath <> "?unread=true") Nothing
        listed @?= 200
        field "unread" page @?= Aeson.Number 4
        field "unread" (field "normal" (field "lanes" page)) @?= Aeson.Number 3
        field "limit" (field "normal" (field "lanes" page)) @?= Aeson.Number 256
        field "unread" (field "interrupt" (field "lanes" page)) @?= Aeson.Number 1
        -- Cancel one.
        let target = textField "id" (receipts !! 1)
        (cancelled, dropped) <- call srv "DELETE" (mailPath <> "/" <> target) Nothing
        cancelled @?= 200
        map (textField "id") (arrayField "dropped" dropped) @?= [target]
        (kind, ev) <- untilKind next "mail.dropped"
        (kind, textField "mail_id" ev, textField "reason" ev, textField "to_session_id" ev) @?= ("mail.dropped", target, "cancelled", sid)
        -- Gone, so a second cancel is a 404; so is an id that is no id.
        (again, err) <- call srv "DELETE" (mailPath <> "/" <> target) Nothing
        (again, field "error" err) @?= (404, "unknown_mail")
        (bogus, bogusErr) <- call srv "DELETE" (mailPath <> "/not-a-uuid") Nothing
        (bogus, field "error" bogusErr) @?= (404, "unknown_mail")
        (_, afterCancel) <- call srv "GET" mailPath Nothing
        map (textField "id") (arrayField "mail" afterCancel)
            @?= [textField "id" (receipts !! 0), textField "id" (receipts !! 2), textField "id" interrupt]
        -- Purge the rest.
        (purged, rest) <- call srv "DELETE" mailPath Nothing
        purged @?= 200
        length (arrayField "dropped" rest) @?= 3
        reasons <- forM [1 :: Int, 2, 3] $ \_ -> textField "reason" . snd <$> untilKind next "mail.dropped"
        reasons @?= ["purged", "purged", "purged"]
        (_, empty) <- call srv "GET" (mailPath <> "?unread=true") Nothing
        (arrayField "mail" empty, field "unread" empty) @?= ([], Aeson.Number 0)
        -- Purging nothing is no error.
        (nothing, none) <- call srv "DELETE" mailPath Nothing
        (nothing, arrayField "dropped" none) @?= (200, [])
    (missing, err) <- call srv "DELETE" "/v1/sessions/00000000-0000-0000-0000-000000000000/mail" Nothing
    (missing, field "error" err) @?= (404, "unknown_session")
  where
    untilKind next kind = do
        (k, v) <- next
        if k == kind then pure (k, v) else untilKind next kind

{- | The design decision of the mailbox view: a full mailbox refuses normal
mail (429 mailbox_full), but an interrupt has a lane of its own and control
mail (pause, cancel, stop) none at all, so a person can still stop a session
whose mailbox is full; purging frees it.
-}
mailboxFullTest :: Assertion
mailboxFullTest = withServer "{}" mockCompletion $ \srv -> do
    (_, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
    let sid = textField "session_id" view
        mailPath = "/v1/sessions/" <> sid <> "/mail"
    forM_ [1 :: Int .. 256] $ \i -> do
        (status, _) <- call srv "POST" mailPath (Just (agentMail "normal" (Text.pack (show i))))
        status @?= 202
    (full, err) <- call srv "POST" mailPath (Just (agentMail "normal" "one more"))
    (full, field "error" err) @?= (429, "mailbox_full")
    (interrupt, _) <- call srv "POST" mailPath (Just (agentMail "interrupt" "stop"))
    interrupt @?= 202
    (paused, _) <- call srv "POST" ("/v1/sessions/" <> sid <> "/pause") Nothing
    paused @?= 200
    (_, page) <- call srv "GET" (mailPath <> "?unread=true") Nothing
    field "unread" (field "normal" (field "lanes" page)) @?= Aeson.Number 256
    -- The purge drops the normal and the interrupt lanes, never the pause.
    (purged, dropped) <- call srv "DELETE" mailPath Nothing
    (purged, length (arrayField "dropped" dropped)) @?= (200, 257)
    (_, left) <- call srv "GET" (mailPath <> "?unread=true") Nothing
    map (textField "tag" . field "body") (arrayField "mail" left) @?= ["control"]
    (accepted, _) <- call srv "POST" mailPath (Just (agentMail "normal" "after the purge"))
    accepted @?= 202

{- | A session that starts from a copy of another one's sandbox: what the
answer says, that a session of somebody else is as unknown as one that never
was, and that the answer of a run refused at the cap names the session.
-}
sandboxFromRouteTest :: Assertion
sandboxFromRouteTest = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
        setup = SessionSandboxSetup (const fs.fsBackend) (Just "here") defaultSandboxConfig{scMaxRunning = 2}
        adjust c = c{hcCompletion = Just (const mockCompletion), hcSessionSandbox = Just setup}
    withServerConfig (Just tokens) "{\"sessionSandbox\": {\"image\": \"img\"}}" adjust id $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
            from :: Text -> [(Text, Text)] -> Aeson.Value
            from sid more = createBody (("sandbox_from", sid) : more)
        (_, server) <- call alice "GET" "/v1/server" Nothing
        assertBool "feature" (Aeson.String "sandbox_from" `elem` arrayField "features" server)
        (_, view) <- call alice "POST" "/v1/sessions?wait=true&timeout=20" (Just (createBody []))
        let src = textField "session_id" view
        field "sandbox_from" view @?= Aeson.Null
        (created, new) <- call alice "POST" "/v1/sessions" (Just (from src [("run", "none"), ("name", "second")]))
        created @?= 201
        let origin = field "sandbox_from" new
        (field "session_id" origin, field "changes_lost" origin) @?= (Aeson.String src, Aeson.Bool False)
        assertBool "when" (field "taken_at" origin /= Aeson.Null && field "snapshot" origin /= Aeson.Null)
        assertBool "turns" (field "turn_count" origin /= Aeson.Null)
        field "notice" origin @?= Aeson.Null
        (_, status) <- call alice "GET" ("/v1/sessions/" <> textField "session_id" new <> "/sandbox") Nothing
        assertBool "kept on the record" (src `Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict (Aeson.encode status)))
        -- another owner's, an unknown and a deleted one: the same answer but for the id they sent
        let nobody = "00000000-0000-4000-8000-000000000000"
            sameAnswer who sid = do
                (st, err) <- call who "POST" "/v1/sessions" (Just (from sid []))
                pure (st, Text.replace sid "ID" (Text.decodeUtf8 (LByteString.toStrict (Aeson.encode err))))
        unknown <- sameAnswer bob nobody
        fst unknown @?= 404
        sameAnswer bob src >>= (@?= unknown)
        (_, short) <- call alice "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        let gone = textField "session_id" short
        -- it never ran: nothing to start from
        (never, neverErr) <- call alice "POST" "/v1/sessions" (Just (from gone []))
        (never, field "error" neverErr) @?= (409, "source_without_sandbox")
        _ <- call alice "DELETE" ("/v1/sessions/" <> gone) Nothing
        sameAnswer alice gone >>= (@?= unknown)
        (bad, _) <- call alice "POST" "/v1/sessions" (Just (from "not-an-id" []))
        bad @?= 400
        -- a second one runs, a third is over the cap: it exists, and the answer says which it is
        (second, _) <- call alice "POST" "/v1/sessions" (Just (from src []))
        second @?= 201
        (full, err) <- call alice "POST" "/v1/sessions" (Just (from src [("name", "third")]))
        (full, field "error" err) @?= (503, "sandbox_failed")
        (found, third) <- call alice "GET" ("/v1/sessions/" <> textField "session_id" err) Nothing
        (found, field "name" third) @?= (200, "third")
        _ <- call alice "POST" ("/v1/sessions/" <> src <> "/sandbox/stop") Nothing
        (resumed, _) <- call alice "POST" ("/v1/sessions/" <> textField "session_id" err <> "/resume") (Just (Aeson.object []))
        assertBool (show resumed) (resumed `elem` [200, 202])

{- | Recovering a stuck sandbox through the API (@todos/session-sandbox.md@
§8), on the in-memory fake: the plan says the state, the last error and
what each choice keeps or loses; discard and keep each restart it and emit
@sandbox.recovered@; a bad choice is a 400, keep with no instance a 409,
and another user sees no such session.
-}
sandboxRecoverRouteTest :: Assertion
sandboxRecoverRouteTest = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
        setup = SessionSandboxSetup (const fs.fsBackend) (Just "here") defaultSandboxConfig
        adjust c = c{hcCompletion = Just (const mockCompletion), hcSessionSandbox = Just setup}
    withServerConfig (Just tokens) "{\"sessionSandbox\": {\"image\": \"img\"}}" adjust id $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
        (_, view) <- call alice "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        let sid = textField "session_id" view
            path = "/v1/sessions/" <> sid <> "/sandbox/recover"
        (got, plan) <- call alice "GET" path Nothing
        got @?= 200
        (field "sandbox_state" plan, field "busy" plan) @?= ("none", Aeson.Bool False)
        field "available" (field "keep" (field "choices" plan)) @?= Aeson.Bool False
        field "starts_from" (field "discard" (field "choices" plan)) @?= "the image img"
        -- keep has nothing to keep yet: a conflict, not a failure
        (refused, err) <- call alice "POST" path (Just (Aeson.object ["choice" .= ("keep" :: Text)]))
        (refused, field "error" err) @?= (409, "sandbox_recover_refused")
        (bad, _) <- call alice "POST" path (Just (Aeson.object ["choice" .= ("maybe" :: Text)]))
        bad @?= 400
        -- another user: no such session
        (hiddenGet, hiddenErr) <- call bob "GET" path Nothing
        (hiddenGet, field "error" hiddenErr) @?= (404, "unknown_session")
        (hiddenPost, _) <- call bob "POST" path (Just (Aeson.object ["choice" .= ("discard" :: Text)]))
        hiddenPost @?= 404
        withEventsAt alice ("/v1/sessions/" <> sid <> "/events") $ \next -> do
            (discarded, out) <- call alice "POST" path (Just (Aeson.object ["choice" .= ("discard" :: Text)]))
            (discarded, field "started" out, field "started_from" out) @?= (200, Aeson.Bool True, "image")
            ev <- untilKind next "sandbox.recovered"
            (field "choice" ev, field "previous_state" ev) @?= ("discard", "none")
            -- now there is an instance: keep commits it and restarts from the snapshot
            (_, plan2) <- call alice "GET" path Nothing
            field "available" (field "keep" (field "choices" plan2)) @?= Aeson.Bool True
            (kept, out2) <- call alice "POST" path (Just (Aeson.object ["choice" .= ("keep" :: Text)]))
            kept @?= 200
            field "started_from" out2 @?= field "snapshot_taken" out2
            ev2 <- untilKind next "sandbox.recovered"
            field "choice" ev2 @?= "keep"
        (_, status) <- call alice "GET" ("/v1/sessions/" <> sid <> "/sandbox") Nothing
        length (arrayField "snapshots" status) @?= 1
  where
    untilKind next kind = do
        (k, v) <- next
        if k == kind then pure v else untilKind next kind

{- | The sandbox file browser's routes, on the in-memory fake with an exec
that runs on the host in a temporary workdir (the commands are the same
@sh@, @stat@ and @cat@ a container runs): 409 while the sandbox is not
running, then a listing (directories first, the path resolved), a file's
bytes with nosniff, a sandbox CSP and its Content-Disposition, 413 past the
cap, 404 and 400 for a missing path or the wrong kind, and another user
sees no such session.
-}
sandboxFilesRouteTest :: Assertion
sandboxFilesRouteTest = withSystemTempDirectory "agents-sandbox-files" $ \work0 -> do
    work <- canonicalizePath work0
    createDirectoryIfMissing False (work </> "sub")
    writeFile (work </> "hello.txt") "hi there"
    writeFile (work </> "page.html") "<script>alert(1)</script>"
    writeFile (work </> "big.bin") (replicate 2000 'x')
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let hostExec :: a -> ExecRequest -> ScriptRuntime.Launch
        hostExec _ req = case req.erArgv of
            (c : args) -> ScriptRuntime.Launch c args [] req.erWorkdir
            [] -> ScriptRuntime.Launch "true" [] [] Nothing
        backend = fs.fsBackend{sbExec = hostExec}
        tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
        setup = SessionSandboxSetup (const backend) (Just "here") defaultSandboxConfig{scFileMaxBytes = 1000}
        adjust c = c{hcCompletion = Just (const mockCompletion), hcSessionSandbox = Just setup}
        config = "{\"sessionSandbox\": {\"image\": \"img\", \"workdir\": " <> show work <> "}}"
    withServerConfig (Just tokens) config adjust id $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
        (_, view) <- call alice "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        let sid = textField "session_id" view
            files q = "/v1/sessions/" <> sid <> "/sandbox/files" <> q
            file q = "/v1/sessions/" <> sid <> "/sandbox/file" <> q
            raw srv path = do
                req <- request srv "GET" path Nothing
                rsp <- Http.httpLbs req srv.srvManager
                pure (statusCode (Http.responseStatus rsp), Http.responseHeaders rsp, Http.responseBody rsp)
        -- nothing started yet: a conflict that says the state, and nothing is started for it
        (notRunning, err) <- call alice "GET" (files "") Nothing
        (notRunning, field "error" err) @?= (409, "sandbox_not_running")
        (_, status) <- call alice "GET" ("/v1/sessions/" <> sid <> "/sandbox") Nothing
        field "state" (field "record" status) @?= "none"
        (started, _) <- call alice "POST" ("/v1/sessions/" <> sid <> "/sandbox/recover") (Just (Aeson.object ["choice" .= ("discard" :: Text)]))
        started @?= 200
        -- the workdir by default, resolved, directories first
        (listed, listing) <- call alice "GET" (files "") Nothing
        listed @?= 200
        textField "path" listing @?= Text.pack work
        map (textField "name") (arrayField "entries" listing) @?= ["sub", "big.bin", "hello.txt", "page.html"]
        map (textField "type") (arrayField "entries" listing) @?= ["dir", "file", "file", "file"]
        [field "size" e | e <- arrayField "entries" listing, textField "name" e == "hello.txt"] @?= [Aeson.Number 8]
        field "truncated" listing @?= Aeson.Bool False
        (subListed, sub) <- call alice "GET" (files "?path=sub") Nothing
        (subListed, textField "path" sub, length (arrayField "entries" sub)) @?= (200, Text.pack (work </> "sub"), 0)
        (missing, missingErr) <- call alice "GET" (files "?path=nope") Nothing
        (missing, field "error" missingErr) @?= (404, "sandbox_file_not_found")
        (notDir, notDirErr) <- call alice "GET" (files "?path=hello.txt") Nothing
        (notDir, field "error" notDirErr) @?= (400, "sandbox_file_wrong_kind")
        -- a file: its bytes, never sniffed, never this origin's
        (got, hdrs, body) <- raw alice (file "?path=hello.txt")
        (got, body) @?= (200, "hi there")
        lookup "Content-Type" hdrs @?= Just "text/plain; charset=utf-8"
        lookup "X-Content-Type-Options" hdrs @?= Just "nosniff"
        fmap (ByteString.isPrefixOf "sandbox;") (lookup "Content-Security-Policy" hdrs) @?= Just True
        lookup "Content-Disposition" hdrs @?= Just "inline; filename=\"hello.txt\"; filename*=UTF-8''hello.txt"
        (gotHtml, htmlHdrs, _) <- raw alice (file ("?download=1&path=" <> Text.decodeUtf8 (urlEncode True (Char8.pack (work </> "page.html")))))
        gotHtml @?= 200
        lookup "Content-Type" htmlHdrs @?= Just "text/html; charset=utf-8"
        lookup "Content-Disposition" htmlHdrs @?= Just "attachment; filename=\"page.html\"; filename*=UTF-8''page.html"
        -- past the cap (1000 bytes here)
        (tooBig, tooBigErr) <- call alice "GET" (file "?path=big.bin") Nothing
        (tooBig, field "error" tooBigErr) @?= (413, "sandbox_file_too_large")
        (aDir, aDirErr) <- call alice "GET" (file "?path=sub") Nothing
        (aDir, field "error" aDirErr) @?= (400, "sandbox_file_wrong_kind")
        (noPath, _) <- call alice "GET" (file "") Nothing
        noPath @?= 400
        -- another user: no such session
        (hidden, hiddenErr) <- call bob "GET" (files "") Nothing
        (hidden, field "error" hiddenErr) @?= (404, "unknown_session")
        (hiddenFile, _, _) <- raw bob (file "?path=hello.txt")
        hiddenFile @?= 404
        -- stopped: a conflict again
        (stopped, _) <- call alice "POST" ("/v1/sessions/" <> sid <> "/sandbox/stop") Nothing
        stopped @?= 200
        (afterStop, afterStopErr) <- call alice "GET" (file "?path=hello.txt") Nothing
        (afterStop, field "error" afterStopErr) @?= (409, "sandbox_not_running")

{- | Continue in place (@todos/helper-call-modes.md@ §5.6, §6): the session
keeps its id and gets a new frame, its turns go to an archive that default
listings leave out, that refuses messages (409 archived) and that can be
forked; a compaction does the same with a summary.
-}
continueRouteTest :: Assertion
continueRouteTest = withServer "{}" mockCompletion $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
    created @?= 201
    let sid = textField "session_id" view
        turnsBefore = arrayField "turns" (field "session" view)
        path suffix = "/v1/sessions/" <> sid <> suffix
    -- A prompt is required unless compact is set.
    (noPrompt, noPromptErr) <- call srv "POST" (path "/continue") (Just (Aeson.object []))
    (noPrompt, field "error" noPromptErr) @?= (422, "continue_refused")
    (unknown, unknownErr) <- call srv "POST" (path "/continue") (Just (Aeson.object ["agent" .= ("nobody" :: Text), "prompt" .= ("go" :: Text)]))
    (unknown, field "error" unknownErr) @?= (404, "unknown_agent")
    (continued, _) <- call srv "POST" (path "/continue") (Just (Aeson.object ["prompt" .= ("start again from here" :: Text)]))
    continued @?= 200
    _ <- awaitStatus srv sid "idle"
    (_, afterwards) <- call srv "GET" (path "") Nothing
    textField "session_id" afterwards @?= sid
    length (arrayField "turns" (field "session" afterwards)) @?= 2
    let archive = case field "continuedFrom" (field "session" afterwards) of
            Aeson.String txt -> txt
            other -> error ("no archive: " <> show other)
    -- The archive is listed only when asked for.
    (_, plain) <- call srv "GET" ("/v1/sessions?parent=" <> sid) Nothing
    arrayField "sessions" plain @?= []
    (_, withArchives) <- call srv "GET" ("/v1/sessions?parent=" <> sid <> "&include_archived=true") Nothing
    map (\s -> (textField "session_id" s, field "relation" s)) (arrayField "sessions" withArchives) @?= [(archive, "archive")]
    (_, roots) <- call srv "GET" "/v1/sessions" Nothing
    map (textField "session_id") (arrayField "sessions" roots) @?= [sid]
    -- It holds the old turns, and is read-only.
    (_, archived) <- call srv "GET" ("/v1/sessions/" <> archive) Nothing
    arrayField "turns" (field "session" archived) @?= turnsBefore
    (refused, refusedErr) <- call srv "POST" ("/v1/sessions/" <> archive <> "/messages") (Just (Aeson.object ["prompt" .= ("hello?" :: Text)]))
    (refused, field "error" refusedErr) @?= (409, "archived")
    (refusedAgain, refusedAgainErr) <- call srv "POST" ("/v1/sessions/" <> archive <> "/continue") (Just (Aeson.object ["compact" .= True]))
    (refusedAgain, field "error" refusedAgainErr) @?= (409, "archived")
    -- Forking it gives a session that runs.
    (forkedStatus, forked) <- call srv "POST" ("/v1/sessions/" <> archive <> "/fork") (Just (Aeson.object []))
    forkedStatus @?= 201
    field "relation" forked @?= Aeson.Null
    (posted, _) <- call srv "POST" ("/v1/sessions/" <> textField "session_id" forked <> "/messages") (Just (Aeson.object ["prompt" .= ("and now?" :: Text)]))
    -- 202 while the run goes on, 200 if the mock LLM already ended it.
    assertBool ("messages answers 200 or 202, got " <> show posted) (posted `elem` [200, 202])
    -- A compaction, on request: a second archive, chained to the first.
    (compacted, _) <- call srv "POST" (path "/continue") (Just (Aeson.object ["compact" .= True]))
    compacted @?= 200
    let twoArchives = do
            (_, listed) <- call srv "GET" ("/v1/sessions?parent=" <> sid <> "&relation=archive") Nothing
            pure (length (arrayField "sessions" listed))
        poll (n :: Int) = do
            count <- twoArchives
            if count == 2 || n <= 0 then pure count else threadDelay 20_000 >> poll (n - 1)
    poll 200 >>= (@?= 2)
    -- Deleting the session deletes its archives.
    _ <- awaitStatus srv sid "idle"
    (deleted, _) <- call srv "DELETE" (path "") Nothing
    deleted @?= 200
    (gone, _) <- call srv "GET" ("/v1/sessions/" <> archive) Nothing
    gone @?= 404

{- | Named sessions: a name given at creation (trimmed), shown by reads and
listings, changed and cleared with @PUT .../name@ without touching the
version, kept by a run that writes the session afterwards, announced to the
feed, and refused when too long or with a control character.
-}
renameRouteTest :: Assertion
renameRouteTest = withServer deferAll (firstThen [remoteCall "call_1"]) $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= ("server-test" :: Text), "prompt" .= ("fetch it" :: Text), "name" .= ("  first try  " :: Text)]))
    (created, field "name" view, field "status" view) @?= (201, "first try", "waiting_external")
    let sid = textField "session_id" view
        path = "/v1/sessions/" <> sid <> "/name"
        rename v = call srv "PUT" path (Just (Aeson.object ["name" .= v]))
        nameOf = do
            (_, got) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
            pure (field "name" got, field "version" got)
    (_, listed) <- call srv "GET" "/v1/sessions" Nothing
    map (field "name") (arrayField "sessions" listed) @?= ["first try"]
    -- A rename answers the metadata, is announced, and keeps the version.
    (_, before) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
    withEventsAt srv "/v1/events" $ \next -> do
        (renamed, meta) <- rename ("release notes" :: Text)
        (renamed, field "name" meta, field "session_id" meta) @?= (200, "release notes", Aeson.String sid)
        let untilNamed (n :: Int) = do
                (kind, ev) <- next
                if kind == "session.updated" && field "name" ev == "release notes" || n <= 0
                    then pure (kind, field "name" ev)
                    else untilNamed (n - 1)
        untilNamed 20 >>= (@?= ("session.updated", "release notes"))
    nameOf >>= (@?= ("release notes", field "version" before))
    -- The run that completes the deferred call keeps it.
    token <- case arrayField "pending" view of
        [c] -> pure (textField "continuation_token" c)
        other -> assertFailure ("expected one pending call, got " <> show other)
    (done, final) <- call srv "POST" ("/v1/continuations/" <> token <> "?wait=true") (Just (Aeson.object ["result" .= ("42" :: Text)]))
    (done, field "status" final, field "name" final) @?= (200, "idle", "release notes")
    -- Invalid names are refused, and change nothing.
    forM_ [Aeson.String (Text.replicate 121 "x"), Aeson.String "two\nlines", Aeson.Number 3] $ \bad -> do
        (status, err) <- rename bad
        (bad, status, field "error" err) @?= (bad, if bad == Aeson.Number 3 then 400 else 422, if bad == Aeson.Number 3 then "bad_request" else "invalid_name")
    (noName, noNameErr) <- call srv "PUT" path (Just (Aeson.object []))
    (noName, field "error" noNameErr) @?= (400, "bad_request")
    fst <$> nameOf >>= (@?= "release notes")
    -- 120 characters are fine; null and blank clear it.
    (long, longMeta) <- rename (Text.replicate 120 "y")
    (long, field "name" longMeta) @?= (200, Aeson.String (Text.replicate 120 "y"))
    (cleared, clearedMeta) <- rename Aeson.Null
    (cleared, field "name" clearedMeta) @?= (200, Aeson.Null)
    _ <- rename ("again" :: Text)
    (blank, blankMeta) <- rename ("   " :: Text)
    (blank, field "name" blankMeta) @?= (200, Aeson.Null)
    -- A name on creation is checked too; a fork starts unnamed.
    (badCreate, badCreateErr) <- call srv "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("server-test" :: Text), "name" .= ("a\tb" :: Text)]))
    (badCreate, field "error" badCreateErr) @?= (422, "invalid_name")
    _ <- rename ("source" :: Text)
    (forked, fork) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
    (forked, field "name" fork) @?= (201, Aeson.Null)
    -- An unknown session.
    (missing, missingErr) <- call srv "PUT" "/v1/sessions/00000000-0000-0000-0000-000000000000/name" (Just (Aeson.object ["name" .= ("x" :: Text)]))
    (missing, field "error" missingErr) @?= (404, "unknown_session")

{- | Renaming is a session write: another owner gets the same 404 as for any
of the session's paths, a session token holder a 403, and an archive (which
is read-only) a 409.
-}
renameAuthTest :: Assertion
renameAuthTest = do
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
        obj = Aeson.object
    withServerAuth (Just tokens) "{}" mockCompletion $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
        (created, view) <- call alice "POST" "/v1/sessions?wait=true" (Just (obj ["agent" .= ("server-test" :: Text), "prompt" .= ("hi" :: Text), "session_token" .= True]))
        created @?= 201
        let sid = textField "session_id" view
            path = "/v1/sessions/" <> sid
            holder = anonymous{srvToken = Just (Text.encodeUtf8 (textField "session_token" view))}
            body = Just (obj ["name" .= ("mine" :: Text)])
        (byBob, bobErr) <- call bob "PUT" (path <> "/name") body
        (byBob, field "error" bobErr) @?= (404, "unknown_session")
        (byHolder, _) <- call holder "PUT" (path <> "/name") body
        byHolder @?= 403
        (byAlice, meta) <- call alice "PUT" (path <> "/name") body
        (byAlice, field "name" meta) @?= (200, "mine")
        -- The holder still reads it.
        (_, seen) <- call holder "GET" path Nothing
        field "name" seen @?= "mine"
        -- An archive is read-only.
        (continued, _) <- call alice "POST" (path <> "/continue") (Just (obj ["prompt" .= ("again" :: Text)]))
        continued @?= 200
        _ <- awaitStatus alice sid "idle"
        (_, afterwards) <- call alice "GET" path Nothing
        let archive = textField "continuedFrom" (field "session" afterwards)
        (onArchive, archiveErr) <- call alice "PUT" ("/v1/sessions/" <> archive <> "/name") body
        (onArchive, field "error" archiveErr) @?= (409, "archived")
        -- The session keeps its name across the new frame.
        field "name" afterwards @?= "mine"

{- | Fork whole (default), fork at a turn (a prefix), an unknown turn index
(404 unknown_turn), and an unknown agent slug (404 unknown_agent).
-}
forkRouteTest :: Assertion
forkRouteTest = withServer "{}" mockCompletion $ \srv -> do
    (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
    created @?= 201
    let sid = textField "session_id" view
        sourceTurns = arrayField "turns" (field "session" view)
    assertBool "at least two turns" (length sourceTurns >= 2)

    (forkedStatus, forked) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
    forkedStatus @?= 201
    field "forkedFromSessionId" (field "session" forked) @?= Aeson.String sid
    arrayField "turns" (field "session" forked) @?= sourceTurns

    (atTurnStatus, atTurnForked) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object ["at_turn" .= (1 :: Int)]))
    atTurnStatus @?= 201
    arrayField "turns" (field "session" atTurnForked) @?= drop 1 sourceTurns

    (badTurn, badTurnErr) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object ["at_turn" .= (999 :: Int)]))
    (badTurn, field "error" badTurnErr) @?= (404, "unknown_turn")

    (badAgent, badAgentErr) <- call srv "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object ["agent" .= ("no-such-agent" :: Text)]))
    (badAgent, field "error" badAgentErr) @?= (404, "unknown_agent")

agentsHealthTest :: Assertion
agentsHealthTest = withServer "{}" mockCompletion $ \srv -> do
    (status, agents) <- call srv "GET" "/v1/agents" Nothing
    status @?= 200
    case agents of
        Aeson.Array xs | [a] <- Vector.toList xs -> do
            field "slug" a @?= "server-test"
            field "description" a @?= "a test agent"
            -- G6 (@todos/os-as-standalone-server.md@ Phase 3a): the agent
            -- descriptor carries model, system prompt and tools (now
            -- objects, not bare names), not just slug/description.
            field "model" a @?= "mock"
            field "system_prompt" a @?= Aeson.Array (Vector.fromList ["You are a test"])
            arrayField "tools" a @?= []
        other -> assertFailure ("expected one agent, got " <> show other)
    (healthStatus, health) <- call srv "GET" "/healthz" Nothing
    (healthStatus, field "ok" health) @?= (200, Aeson.Bool True)

errorsTest :: Assertion
errorsTest = withServer "{}" mockCompletion $ \srv -> do
    let expect path method body (status, code) = do
            (s, v) <- call srv method path body
            (path, s, field "error" v) @?= (path, status, code)
    expect "/v1/sessions" "POST" (Just (Aeson.object ["agent" .= ("nobody" :: Text), "prompt" .= ("hi" :: Text)])) (404, "unknown_agent")
    -- No prompt is valid (G2: an idle session with no turn); no agent is not.
    expect "/v1/sessions" "POST" (Just (Aeson.object [])) (400, "bad_request")
    expect "/v1/sessions" "POST" (Just (createBody [("run", "forever")])) (400, "bad_request")
    expect "/v1/sessions?wait=maybe" "POST" (Just (createBody [])) (400, "bad_request")
    expect "/v1/sessions/not-a-uuid" "GET" Nothing (404, "unknown_session")
    expect "/v1/sessions/00000000-0000-0000-0000-000000000000" "GET" Nothing (404, "unknown_session")
    expect "/v1/continuations/00000000-0000-0000-0000-000000000000" "POST" (Just (Aeson.object ["result" .= ("x" :: Text)])) (404, "unknown_token")
    expect "/v1/nothing" "GET" Nothing (404, "not_found")
    expect "/v1/sessions" "PUT" Nothing (405, "method_not_allowed")
    (_, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
    let sid = textField "session_id" view
    expect ("/v1/sessions/" <> sid <> "/cancel") "POST" Nothing (409, "no_active_run")

shutdownTest :: Assertion
shutdownTest = do
    gate <- newEmptyMVar
    withServer "{}" (\c -> readMVar gate >> mockCompletion c) $ \srv -> do
        (_, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        let sid = textField "session_id" view
        withRawEvents srv sid $ \nextFrame -> do
            _snapshot <- nextFrame
            waiting <- async $ call srv "POST" ("/v1/sessions/" <> sid <> "/resume?wait=true&timeout=30") Nothing
            requestShutdown srv.srvEnv
            answered <- timeout 5_000_000 (wait waiting)
            case answered of
                Nothing -> assertFailure "the waiting request was not released"
                Just (status, current) -> (status, field "status" current) @?= (202, "running")
            ended <- timeout 5_000_000 nextFrame
            ended @?= Just ""
        putMVar gate ()

authTest :: Assertion
authTest = do
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
    withServerAuth (Just tokens) deferAll (firstThen [remoteCall "call_1"]) $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
            stranger = anonymous{srvToken = Just "guessed"}
        (health, _) <- call anonymous "GET" "/healthz" Nothing
        health @?= 200
        (noToken, err) <- call anonymous "GET" "/v1/agents" Nothing
        (noToken, field "error" err) @?= (401, "unauthorized")
        (badToken, _) <- call stranger "GET" "/v1/agents" Nothing
        badToken @?= 401
        (created, view) <- call alice "POST" "/v1/sessions?wait=true" (Just (createBody []))
        (created, field "owner" view) @?= (201, "alice")
        let sid = textField "session_id" view
        token <- case arrayField "pending" view of
            [c] -> pure (textField "continuation_token" c)
            other -> assertFailure ("expected one pending call, got " <> show other)
        let hidden who path method body code = do
                (status, v) <- call who method path body
                (path, status, field "error" v) @?= (path, 404, code)
        hidden bob ("/v1/sessions/" <> sid) "GET" Nothing "unknown_session"
        hidden bob ("/v1/sessions/" <> sid <> "/events") "GET" Nothing "unknown_session"
        hidden bob ("/v1/sessions/" <> sid) "DELETE" Nothing "unknown_session"
        hidden bob ("/v1/sessions?parent=" <> sid) "GET" Nothing "unknown_session"
        hidden bob ("/v1/sessions/" <> sid <> "/mail") "GET" Nothing "unknown_session"
        hidden bob ("/v1/sessions/" <> sid <> "/mail") "DELETE" Nothing "unknown_session"
        hidden bob ("/v1/sessions/" <> sid <> "/mail/00000000-0000-0000-0000-000000000001") "DELETE" Nothing "unknown_session"
        hidden bob ("/v1/continuations/" <> token) "POST" (Just (Aeson.object ["result" .= ("x" :: Text)])) "unknown_token"
        (_, bobList) <- call bob "GET" "/v1/sessions" Nothing
        arrayField "sessions" bobList @?= []
        (_, aliceList) <- call alice "GET" "/v1/sessions" Nothing
        map (textField "session_id") (arrayField "sessions" aliceList) @?= [sid]
        (done, final) <- call alice "POST" ("/v1/continuations/" <> token <> "?wait=true") (Just (Aeson.object ["result" .= ("42" :: Text)]))
        (done, field "status" final) @?= (200, "idle")

sessionTokenTest :: Assertion
sessionTokenTest = do
    let tokens = authTokensFromList [("alice-token", "alice")]
        obj = Aeson.object
    withServerAuth (Just tokens) withTenantParam mockCompletion $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            params = ["params" .= obj ["tenant" .= ("acme" :: Text)]]
        -- alice mints a sealed session with a token, and another session
        (created, view) <- call alice "POST" "/v1/sessions" (Just (obj (["agent" .= ("server-test" :: Text), "seal" .= True, "session_token" .= True] <> params)))
        created @?= 201
        field "sealed" view @?= Aeson.Bool True
        let sid = textField "session_id" view
            minted = textField "session_token" view
            path = "/v1/sessions/" <> sid
            holder = anonymous{srvToken = Just (Text.encodeUtf8 minted)}
        (_, other) <- call alice "POST" "/v1/sessions" (Just (obj (["agent" .= ("server-test" :: Text)] <> params)))
        let otherPath = "/v1/sessions/" <> textField "session_id" other
        assertBool "the token has a recognisable shape" ("st_" `Text.isPrefixOf` minted)
        -- the token is shown once: reads never carry it, and a session without one has none
        (_, again) <- call alice "GET" path Nothing
        assertBool "no token in a read" (not ("session_token" `Text.isInfixOf` Text.pack (show again)))
        assertBool "no token on a session created without one" (not ("session_token" `Text.isInfixOf` Text.pack (show other)))
        -- the holder reads, messages and cancels its own session
        (get, gv) <- call holder "GET" path Nothing
        (get, field "sealed" gv) @?= (200, Aeson.Bool True)
        (msg, _) <- call holder "POST" (path <> "/messages?wait=true") (Just (obj ["prompt" .= ("hi" :: Text)]))
        msg @?= 200
        -- ... but never parameters, on a sealed session or any other
        (withParams, pErr) <- call holder "POST" (path <> "/messages") (Just (obj ["prompt" .= ("hi" :: Text), "params" .= obj ["tenant" .= ("evil" :: Text)]]))
        (withParams, field "error" pErr) @?= (403, "forbidden_params")
        (put, _) <- call holder "PUT" (path <> "/params") (Just (obj ["params" .= obj ["tenant" .= ("evil" :: Text)]]))
        put @?= 403
        -- ... nor anything beyond it
        forM_ [("POST", path <> "/fork"), ("POST", path <> "/resume"), ("DELETE", path), ("GET", path <> "/mail"), ("DELETE", path <> "/mail"), ("GET", path <> "/pending"), ("DELETE", path <> "/token")] $ \(method, p) -> do
            (status, _) <- call holder method p (Just (obj []))
            (method, p, status) @?= (method, p, 403)
        -- ... and the token is no credential outside its own session's paths
        forM_ [("GET", "/v1/sessions"), ("GET", "/v1/agents"), ("GET", "/v1/events")] $ \(method, p) -> do
            (status, _) <- call holder method p Nothing
            (method, p, status) @?= (method, p, 401)
        -- ... on any other session: not even a 404 to probe with
        (elsewhere, _) <- call holder "GET" otherPath Nothing
        elsewhere @?= 401
        -- a wrong token, or the token on a session that has none
        (wrong, _) <- call anonymous{srvToken = Just "st_guess"} "GET" path Nothing
        wrong @?= 401
        -- the owner keeps control, and can still set parameters
        (ownerPut, _) <- call alice "PUT" (path <> "/params") (Just (obj ["params" .= obj ["tenant" .= ("acme-2" :: Text)]]))
        ownerPut @?= 200
        -- revoking the token ends the holder's access
        (revoked, _) <- call alice "DELETE" (path <> "/token") Nothing
        revoked @?= 200
        (afterRevoke, _) <- call holder "GET" path Nothing
        afterRevoke @?= 401
        (ownerStill, _) <- call alice "GET" path Nothing
        ownerStill @?= 200
    -- without authentication a session token means nothing, so it is refused
    withServer withTenantParam mockCompletion $ \open -> do
        (bad, err) <- call open "POST" "/v1/sessions" (Just (obj ["agent" .= ("server-test" :: Text), "session_token" .= True, "params" .= obj ["tenant" .= ("acme" :: Text)]]))
        (bad, field "error" err) @?= (400, "bad_request")
  where
    withTenantParam = "{\"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]}"

tokensFileTest :: Assertion
tokensFileTest = withSystemTempDirectory "agents-server-tokens" $ \dir -> do
    let path = dir </> "tokens.json"
        aliceDigest = tokenDigest "alice-token"
    writeFile path $
        "{\"tokens\": [{\"owner\": \"alice\", \"sha256\": \""
            <> Text.unpack (Text.toUpper aliceDigest)
            <> "\"}, "
            <> "{\"owner\": \"bob\", \"token\": \"bob-token\"}]}"
    tokens <- loadAuthTokens path
    map (authenticate tokens) ["alice-token", "bob-token", "carol-token"] @?= [Just "alice", Just "bob", Nothing]
    bearerToken "Bearer abc" @?= Just "abc"
    bearerToken "bearer abc" @?= Just "abc"
    bearerToken "Basic abc" @?= Nothing
    writeFile path "{\"tokens\": [{\"owner\": \"alice\", \"sha256\": \"not-hex\"}]}"
    bad <- try (loadAuthTokens path)
    case bad of
        Left (_ :: IOException) -> pure ()
        Right _ -> assertFailure "a malformed digest was accepted"

mcpTest :: Assertion
mcpTest = withServer "{}" mockCompletion $ \srv -> do
    let rpc i method params = Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (i :: Int), "method" .= (method :: Text), "params" .= params]
    (initStatus, initialized) <- call srv "POST" "/mcp" (Just (rpc 1 "initialize" (Aeson.object ["protocolVersion" .= ("2025-03-26" :: Text), "capabilities" .= Aeson.object [], "clientInfo" .= Aeson.object ["name" .= ("test" :: Text), "version" .= ("1" :: Text)]])))
    initStatus @?= 200
    field "protocolVersion" (field "result" initialized) @?= "2025-03-26"
    (notified, empty) <- call srv "POST" "/mcp" (Just (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "method" .= ("notifications/initialized" :: Text)]))
    (notified, empty) @?= (202, Aeson.Null)
    (_, listed) <- call srv "POST" "/mcp" (Just (rpc 2 "tools/list" (Aeson.object [])))
    case arrayField "tools" (field "result" listed) of
        [tool] -> do
            field "name" tool @?= "ask_server-test"
            field "required" (field "inputSchema" tool) @?= Aeson.toJSON ["prompt" :: Text]
        other -> assertFailure ("expected one tool, got " <> show other)
    (_, called) <- call srv "POST" "/mcp" (Just (rpc 3 "tools/call" (Aeson.object ["name" .= ("ask_server-test" :: Text), "arguments" .= Aeson.object ["prompt" .= ("hello" :: Text)]])))
    let result = field "result" called
    field "isError" result @?= Aeson.Bool False
    map (field "text") (arrayField "content" result) @?= ["done"]
    let sid = textField "session_id" (field "_meta" result)
    (getStatus, view) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
    (getStatus, field "status" view) @?= (200, "idle")
    (_, unknownTool) <- call srv "POST" "/mcp" (Just (rpc 4 "tools/call" (Aeson.object ["name" .= ("ask_nobody" :: Text), "arguments" .= Aeson.object ["prompt" .= ("hi" :: Text)]])))
    field "code" (field "error" unknownTool) @?= Aeson.Number (-32602)
    (_, unknownMethod) <- call srv "POST" "/mcp" (Just (rpc 5 "sampling/createMessage" (Aeson.object [])))
    field "code" (field "error" unknownMethod) @?= Aeson.Number (-32601)
    (_, batch) <- call srv "POST" "/mcp" (Just (Aeson.toJSON [rpc 6 "ping" (Aeson.object []), Aeson.object ["jsonrpc" .= ("2.0" :: Text), "method" .= ("notifications/cancelled" :: Text)]]))
    case batch of
        Aeson.Array xs -> map (field "id") (Vector.toList xs) @?= [Aeson.Number 6]
        other -> assertFailure ("expected a batch answer, got " <> show other)
    (getMcp, _) <- call srv "GET" "/mcp" Nothing
    getMcp @?= 405

mcpDeferredTest :: Assertion
mcpDeferredTest = withServer deferAll (firstThen [remoteCall "call_1"]) $ \srv -> do
    let params = Aeson.object ["name" .= ("ask_server-test" :: Text), "arguments" .= Aeson.object ["prompt" .= ("fetch it" :: Text)]]
    (_, called) <- call srv "POST" "/mcp" (Just (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int), "method" .= ("tools/call" :: Text), "params" .= params]))
    let result = field "result" called
    field "isError" result @?= Aeson.Bool False
    token <- case arrayField "content" result of
        [_, calls] -> case Aeson.eitherDecodeStrict (Text.encodeUtf8 (textField "text" calls)) of
            Right (Aeson.Array xs) | [c] <- Vector.toList xs -> pure (textField "continuation_token" c)
            other -> assertFailure ("expected the pending calls, got " <> show other)
        other -> assertFailure ("expected two contents, got " <> show other)
    (done, final) <- call srv "POST" ("/v1/continuations/" <> token <> "?wait=true") (Just (Aeson.object ["result" .= ("42" :: Text)]))
    (done, field "status" final) @?= (200, "idle")

mcpParamsTest :: Assertion
mcpParamsTest =
    withServer withTenantParam mockCompletion $ \srv -> do
        let call' :: Text -> Text -> Maybe Aeson.Value -> Aeson.Value
            call' name prompt meta = Aeson.object $ ["name" .= name, "arguments" .= Aeson.object ["prompt" .= prompt]] <> maybe [] (\m -> ["_meta" .= m]) meta
            rpc i method params = Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (i :: Int), "method" .= (method :: Text), "params" .= params]
        -- a missing required parameter is refused before the run starts
        (_, missing) <- call srv "POST" "/mcp" (Just (rpc 1 "tools/call" (call' "ask_server-test" "hi" Nothing)))
        field "isError" (field "result" missing) @?= Aeson.Bool True
        -- an Agents-Param- header supplies it
        let withHeader = srv{srvHeaders = [("Agents-Param-tenant", "acme-corp")]}
        (_, viaHeader) <- call withHeader "POST" "/mcp" (Just (rpc 2 "tools/call" (call' "ask_server-test" "hi" Nothing)))
        field "isError" (field "result" viaHeader) @?= Aeson.Bool False
        let sid1 = textField "session_id" (field "_meta" (field "result" viaHeader))
        (_, view1) <- call srv "GET" ("/v1/sessions/" <> sid1) Nothing
        field "tenant" (field "params" view1) @?= Aeson.String "acme-corp"
        -- _meta."agents-exe/params" on the call overrides the header
        let meta = Aeson.object ["agents-exe/params" .= Aeson.object ["tenant" .= ("from-meta" :: Text)]]
        (_, viaMeta) <- call withHeader "POST" "/mcp" (Just (rpc 3 "tools/call" (call' "ask_server-test" "hi" (Just meta))))
        field "isError" (field "result" viaMeta) @?= Aeson.Bool False
        let sid2 = textField "session_id" (field "_meta" (field "result" viaMeta))
        (_, view2) <- call srv "GET" ("/v1/sessions/" <> sid2) Nothing
        field "tenant" (field "params" view2) @?= Aeson.String "from-meta"
  where
    withTenantParam = "{\"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]}"

sessionParamsTest :: Assertion
sessionParamsTest =
    withServer withTenantParam mockCompletion $ \srv -> do
        let obj = Aeson.object
        (created, sess) <- call srv "POST" "/v1/sessions" (Just (obj ["agent" .= ("server-test" :: Text), "params" .= obj ["tenant" .= ("acme" :: Text)]]))
        created @?= 201
        let sid = textField "session_id" sess
            path = "/v1/sessions/" <> sid
        -- PUT rotates a value without starting a run
        (put, rotated) <- call srv "PUT" (path <> "/params") (Just (obj ["params" .= obj ["tenant" .= ("acme-2" :: Text)]]))
        put @?= 200
        field "tenant" (field "params" rotated) @?= Aeson.String "acme-2"
        -- validation table applies
        (unknown, unknownErr) <- call srv "PUT" (path <> "/params") (Just (obj ["params" .= obj ["nope" .= ("x" :: Text)]]))
        (unknown, field "error" unknownErr) @?= (422, "unknown_params")
        (noBody, _) <- call srv "PUT" (path <> "/params") (Just (obj []))
        noBody @?= 400
        -- clearing the value lapses it: a message now gets 409 params_required
        (cleared, _) <- call srv "PUT" (path <> "/params") (Just (obj ["params" .= obj ["tenant" .= Aeson.Null]]))
        cleared @?= 200
        (lapsed, lapsedErr) <- call srv "POST" (path <> "/messages") (Just (obj ["prompt" .= ("hi" :: Text)]))
        (lapsed, field "error" lapsedErr) @?= (409, "params_required")
        -- creation without the parameter stays 422
        (bare, bareErr) <- call srv "POST" "/v1/sessions" (Just (obj ["agent" .= ("server-test" :: Text)]))
        (bare, field "error" bareErr) @?= (422, "params_required")
        -- a fork starts from the source's values overlaid with the request's
        _ <- call srv "PUT" (path <> "/params") (Just (obj ["params" .= obj ["tenant" .= ("acme-3" :: Text)]]))
        (forked, fork1) <- call srv "POST" (path <> "/fork") (Just (obj []))
        forked @?= 201
        field "tenant" (field "params" fork1) @?= Aeson.String "acme-3"
        (forked2, fork2) <- call srv "POST" (path <> "/fork") (Just (obj ["params" .= obj ["tenant" .= ("fresh" :: Text)]]))
        forked2 @?= 201
        field "tenant" (field "params" fork2) @?= Aeson.String "fresh"
        (badFork, badForkErr) <- call srv "POST" (path <> "/fork") (Just (obj ["params" .= obj ["nope" .= ("x" :: Text)]]))
        (badFork, field "error" badForkErr) @?= (422, "unknown_params")
  where
    withTenantParam = "{\"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]}"

originTest :: Assertion
originTest = do
    withServer "{}" mockCompletion $ \srv -> do
        (remote, err) <- call srv{srvHeaders = [("Origin", "http://evil.example")]} "GET" "/v1/agents" Nothing
        (remote, field "error" err) @?= (403, "forbidden_origin")
        (local, _) <- call srv{srvHeaders = [("Origin", "http://localhost:3000")]} "GET" "/v1/agents" Nothing
        local @?= 200
        (ipv6, _) <- call srv{srvHeaders = [("Origin", "http://[::1]:3000")]} "GET" "/v1/agents" Nothing
        ipv6 @?= 200
    let tokens = authTokensFromList [("alice-token", "alice")]
    withServerAuth (Just tokens) "{}" mockCompletion $ \srv -> do
        (withToken, _) <- call srv{srvHeaders = [("Origin", "http://evil.example")], srvToken = Just "alice-token"} "GET" "/v1/agents" Nothing
        withToken @?= 200

{- | @--cors-origin@: a listed origin gets preflight and response headers and
passes 'checkOrigin' even without authentication; a non-listed, non-loopback
origin is still refused; the event stream carries the headers too.
-}
corsTest :: Assertion
corsTest = do
    let allowed = "http://allowed.example" :: ByteString.ByteString
    withServerConfig Nothing "{}" id (\env -> env{envCorsOrigins = ["http://allowed.example"]}) $ \srv -> do
        -- Preflight from the allowed origin: 204, the CORS headers, no auth needed.
        preflightReq <- request srv{srvHeaders = [("Origin", allowed)]} "OPTIONS" "/v1/sessions" Nothing
        preflightRsp <- Http.httpLbs preflightReq srv.srvManager
        statusCode (Http.responseStatus preflightRsp) @?= 204
        let preflightHeaders = Http.responseHeaders preflightRsp
        lookup "Access-Control-Allow-Origin" preflightHeaders @?= Just allowed
        lookup "Access-Control-Allow-Methods" preflightHeaders @?= Just "GET, POST, PUT, DELETE, OPTIONS"
        lookup "Access-Control-Allow-Headers" preflightHeaders @?= Just "Authorization, Content-Type, Last-Event-ID"
        lookup "Access-Control-Max-Age" preflightHeaders @?= Just "600"
        lookup "Vary" preflightHeaders @?= Just "Origin"
        -- A real POST from the allowed origin carries the header and succeeds
        -- (an allowed origin passes checkOrigin even without --auth-tokens).
        createReq <- request srv{srvHeaders = [("Origin", allowed)]} "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        createRsp <- Http.httpLbs createReq srv.srvManager
        statusCode (Http.responseStatus createRsp) @?= 201
        lookup "Access-Control-Allow-Origin" (Http.responseHeaders createRsp) @?= Just allowed
        lookup "Access-Control-Expose-Headers" (Http.responseHeaders createRsp) @?= Just "Location"
        -- A non-listed, non-loopback origin is still refused without authentication.
        (refused, err) <- call srv{srvHeaders = [("Origin", "http://evil.example")]} "GET" "/v1/agents" Nothing
        (refused, field "error" err) @?= (403, "forbidden_origin")
        -- The event stream, opened cross-origin, carries the same header.
        view <- Aeson.decode (Http.responseBody createRsp) `orFail` "the create response was not JSON"
        let sid = textField "session_id" view
        eventsReq <- request srv{srvHeaders = [("Origin", allowed)]} "GET" ("/v1/sessions/" <> sid <> "/events") Nothing
        Http.withResponse eventsReq srv.srvManager $ \rsp -> do
            statusCode (Http.responseStatus rsp) @?= 200
            lookup "Access-Control-Allow-Origin" (Http.responseHeaders rsp) @?= Just allowed
            chunk <- Http.brRead (Http.responseBody rsp)
            assertBool "the stream sent a snapshot" ("event: snapshot" `ByteString.isInfixOf` chunk)
  where
    orFail (Just v) _ = pure v
    orFail Nothing msg = assertFailure msg

-- | The startup check runs before any file is touched, so bogus paths are fine.
corsWildcardStartupTest :: Assertion
corsWildcardStartupTest = withSystemTempDirectory "agents-server-cors" $ \dir -> do
    let tokensFile = dir </> "tokens.json"
    writeFile tokensFile "{\"tokens\": [{\"owner\": \"alice\", \"token\": \"alice-token\"}]}"
    let opts =
            ServerOptions
                { soAgentFiles = ["/nonexistent/agent.json"]
                , soCurrentAgentFiles = pure ["/nonexistent/agent.json"]
                , soApiKeysFile = Just "/nonexistent/keys.json"
                , soDatabase = dir </> "agents.db"
                , soBind = "127.0.0.1"
                , soPort = 0
                , soLiveSessionTtl = 900
                , soShutdownGrace = 1
                , soAuthTokens = Just tokensFile
                , soStreamTokens = False
                , soAdminOwners = []
                , soNoUI = True
                , soCorsOrigins = ["*"]
                , soSocket = Nothing
                , soNoTcp = False
                , soAcme = noAcmeFlags
                , soOwnerApiKeys = []
                , soIsolateTools = Nothing
                , soSessionSandbox = Nothing
                , soLegacySessionDirs = []
                , soSessionValues = Nothing
                , soSessionBudgetUrl = Nothing
                , soProcessParams = mempty
                , soTemplateLibraries = standardLibraries
                }
    result <- try (runServer opts silentLogger)
    case result of
        Left (_ :: IOException) -> pure ()
        Right () -> assertFailure "expected --cors-origin '*' with --auth-tokens to be refused at startup"

streamingTest :: Assertion
streamingTest = do
    requests <- newIORef []
    testWithApplication (pure (fakeStreamingLlm requests)) $ \llmPort -> do
        let extra = "{\"modelUrl\": \"http://127.0.0.1:" <> show llmPort <> "/v1\"}"
        withServerConfig Nothing extra (\c -> c{hcCompletion = Nothing, hcStreamTokens = True}) id $ \srv -> do
            (_, view) <- call srv "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
            let sid = textField "session_id" view
            withEvents srv sid $ \next -> do
                _snapshot <- next
                _ <- call srv "POST" ("/v1/sessions/" <> sid <> "/resume") Nothing
                events <- untilStopped next
                [field "text" d | ("text.delta", d) <- events] @?= ["Hel", "lo world"]
                field "status" (snd (last events)) @?= "idle"
            (_, final) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
            let transcript = LByteString.toStrict (Aeson.encode (field "session" final))
            assertBool "the whole answer is stored" ("Hello world" `ByteString.isInfixOf` transcript)
    sent <- readIORef requests
    map (field "stream") sent @?= [Aeson.Bool True]
    map (field "include_usage" . field "stream_options") sent @?= [Aeson.Bool True]

{- | An OpenAI-compatible endpoint streaming "Hello world" in two pieces,
with a pause after each chunk. Records the request bodies.
-}
fakeStreamingLlm :: IORef [Aeson.Value] -> Wai.Application
fakeStreamingLlm requests req respond = do
    body <- Wai.strictRequestBody req
    mapM_ (\v -> modifyIORef' requests (<> [v])) (Aeson.decode body :: Maybe Aeson.Value)
    respond $ Wai.responseStream status200 [("Content-Type", "text/event-stream")] $ \write flush ->
        mapM_ (\frame -> write (Builder.lazyByteString frame) >> flush >> threadDelay 20_000) frames
  where
    frames = map (\v -> "data: " <> Aeson.encode v <> "\n\n") chunks <> ["data: [DONE]\n\n"]
    choice fields = Aeson.object ["choices" .= [Aeson.object (("index" .= (0 :: Int)) : fields)]]
    chunks =
        [ choice ["delta" .= Aeson.object ["role" .= ("assistant" :: Text), "content" .= ("" :: Text)]]
        , choice ["delta" .= Aeson.object ["content" .= ("Hel" :: Text)]]
        , choice ["delta" .= Aeson.object ["content" .= ("lo world" :: Text)]]
        , choice ["delta" .= Aeson.object [], "finish_reason" .= ("stop" :: Text)]
        , Aeson.object ["choices" .= ([] :: [Aeson.Value]), "usage" .= Aeson.object ["prompt_tokens" .= (3 :: Int), "completion_tokens" .= (2 :: Int), "total_tokens" .= (5 :: Int)]]
        ]

{- | Three owners, two with keys of their own: each session's LLM call
carries its owner's key, and the third owner's the shared one.
-}
ownerApiKeysTest :: Assertion
ownerApiKeysTest = withSystemTempDirectory "agents-server-owner-keys" $ \dir -> do
    let keysFile name key = do
            let path = dir </> name
            writeFile path ("{\"keys\": [{\"id\": \"none\", \"value\": \"" <> key <> "\"}]}")
            pure path
    shared <- keysFile "shared.json" "shared-key"
    aliceKeys <- keysFile "alice.json" "alice-key"
    bobKeys <- keysFile "bob.json" "bob-key"
    seen <- newIORef []
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob"), ("carol-token", "carol")]
        recording req respond = do
            modifyIORef' seen (<> [lookup "Authorization" (Wai.requestHeaders req)])
            ignored <- newIORef []
            fakeStreamingLlm ignored req respond
    testWithApplication (pure recording) $ \llmPort -> do
        let extra = "{\"modelUrl\": \"http://127.0.0.1:" <> show llmPort <> "/v1\"}"
            adjust c =
                c
                    { hcCompletion = Nothing
                    , hcStreamTokens = True
                    , hcApiKeysFile = Just shared
                    , hcOwnerApiKeysFiles = [("alice", aliceKeys), ("bob", bobKeys)]
                    }
        withServerConfig (Just tokens) extra adjust id $ \anonymous ->
            forM_ ["alice-token", "bob-token", "carol-token", "alice-token"] $ \token -> do
                (created, view) <- call anonymous{srvToken = Just token} "POST" "/v1/sessions?wait=true" (Just (createBody []))
                (created, field "status" view) @?= (201, "idle")
    sent <- readIORef seen
    sent @?= map Just ["Bearer alice-key", "Bearer bob-key", "Bearer shared-key", "Bearer alice-key"]

{- | No API keys file (an unauthenticated endpoint): the server starts and
the LLM call carries no @Authorization@ header.
-}
noApiKeysTest :: Assertion
noApiKeysTest = do
    seen <- newIORef []
    let recording req respond = do
            modifyIORef' seen (<> [lookup "Authorization" (Wai.requestHeaders req)])
            ignored <- newIORef []
            fakeStreamingLlm ignored req respond
    testWithApplication (pure recording) $ \llmPort -> do
        let extra = "{\"modelUrl\": \"http://127.0.0.1:" <> show llmPort <> "/v1\"}"
            adjust c = c{hcCompletion = Nothing, hcStreamTokens = True, hcApiKeysFile = Nothing}
        withServerConfig Nothing extra adjust id $ \srv -> do
            (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
            (created, field "status" view) @?= (201, "idle")
    sent <- readIORef seen
    sent @?= [Nothing]

ownerApiKeysStartupTest :: Assertion
ownerApiKeysStartupTest = withSystemTempDirectory "agents-server-owner-keys" $ \dir -> do
    let opts =
            ServerOptions
                { soAgentFiles = ["/nonexistent/agent.json"]
                , soCurrentAgentFiles = pure ["/nonexistent/agent.json"]
                , soApiKeysFile = Just "/nonexistent/keys.json"
                , soDatabase = dir </> "agents.db"
                , soBind = "127.0.0.1"
                , soPort = 0
                , soLiveSessionTtl = 900
                , soShutdownGrace = 1
                , soAuthTokens = Nothing
                , soStreamTokens = False
                , soAdminOwners = []
                , soNoUI = True
                , soCorsOrigins = []
                , soSocket = Nothing
                , soNoTcp = False
                , soAcme = noAcmeFlags
                , soOwnerApiKeys = [("alice", dir </> "alice.json")]
                , soIsolateTools = Nothing
                , soSessionSandbox = Nothing
                , soLegacySessionDirs = []
                , soSessionValues = Nothing
                , soSessionBudgetUrl = Nothing
                , soProcessParams = mempty
                , soTemplateLibraries = standardLibraries
                }
    result <- try (runServer opts silentLogger)
    case result of
        Left (e :: IOException) -> assertBool ("names the flag, got " <> show e) ("--owner-api-keys" `List.isInfixOf` show e)
        Right () -> assertFailure "expected --owner-api-keys without --auth-tokens to be refused at startup"

storedAgentsTest :: Assertion
storedAgentsTest = do
    let tokens = authTokensFromList [("alice-token", "alice"), ("bob-token", "bob")]
    withServerConfig (Just tokens) "{}" (\c -> c{hcCompletion = Just (const mockCompletion)}) (\e -> e{envAdmins = ["alice"]}) $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            bob = anonymous{srvToken = Just "bob-token"}
            helper extra = Just (storedConfig extra)
        (notAdmin, err) <- call bob "PUT" "/v1/agents/helper" (helper [])
        (notAdmin, field "error" err) @?= (403, "forbidden")
        (created, view) <- call alice "PUT" "/v1/agents/helper" (helper [])
        (created, field "source" view, field "updated_by" view) @?= (201, "database", "alice")
        (replaced, _) <- call alice "PUT" "/v1/agents/helper" (helper ["announce" .= ("a better helper" :: Text)])
        replaced @?= 200
        (_, listed) <- call bob "GET" "/v1/agents" Nothing
        case listed of
            Aeson.Array xs -> map (\a -> (field "slug" a, field "source" a)) (Vector.toList xs) @?= [("helper", "database"), ("server-test", "file")]
            other -> assertFailure ("expected a list, got " <> show other)
        (_, one) <- call bob "GET" "/v1/agents/helper" Nothing
        field "description" one @?= "a better helper"
        let refused extra path code = do
                (status, e) <- call alice "PUT" path (helper extra)
                (path, status, field "error" e) @?= (path, fst code, snd code)
        refused ["autoEnableSkills" .= ["some-skill" :: Text]] "/v1/agents/files" (400, "agent_uses_files")
        refused [] "/v1/agents/server-test" (409, "agent_defined_by_file")
        refused ["slug" .= ("other" :: Text)] "/v1/agents/helper" (400, "bad_request")
        (sessionStatus, session) <- call bob "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= ("helper" :: Text), "prompt" .= ("hi" :: Text)]))
        (sessionStatus, field "status" session, field "agent" session) @?= (201, "idle", "helper")
        (_, tools) <- call bob "POST" "/mcp" (Just (Aeson.object ["jsonrpc" .= ("2.0" :: Text), "id" .= (1 :: Int), "method" .= ("tools/list" :: Text)]))
        map (field "name") (arrayField "tools" (field "result" tools)) @?= ["ask_helper", "ask_server-test"]
        (deleted, _) <- call alice "DELETE" "/v1/agents/helper" Nothing
        deleted @?= 200
        (again, e1) <- call alice "DELETE" "/v1/agents/helper" Nothing
        (again, field "error" e1) @?= (404, "unknown_agent")
        (gone, e2) <- call bob "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("helper" :: Text), "prompt" .= ("hi" :: Text)]))
        (gone, field "error" e2) @?= (404, "unknown_agent")

{- | A stored agent's MCP server runs as long as a session uses that version
of the agent, and stops when an edit replaces it and the last such session
is gone, or when the agent is deleted.
-}
storedAgentMcpReleaseTest :: Assertion
storedAgentMcpReleaseTest = withSystemTempDirectory "mcp-stub" $ \dir -> do
    let script = dir </> "mcp-stub.sh"
    writeFile script $
        unlines
            [ "#!/bin/bash"
            , "echo $$ > \"$1\""
            , "while IFS= read -r line; do"
            , "  id=$(printf '%s' \"$line\" | sed -n 's/.*\"id\" *: *\"\\{0,1\\}\\([0-9]*\\).*/\\1/p')"
            , "  case \"$line\" in"
            , "    *initialize*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"protocolVersion\":\"2024-11-05\",\"capabilities\":{\"tools\":{}},\"serverInfo\":{\"name\":\"stub\",\"version\":\"0\"}}}\\n' \"$id\";;"
            , "    *tools/list*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"tools\":[{\"name\":\"ping\",\"description\":\"p\",\"inputSchema\":{\"type\":\"object\",\"properties\":{}}}]}}\\n' \"$id\";;"
            , "  esac"
            , "done"
            ]
    perms <- getPermissions script
    setPermissions script (setOwnerExecutable True perms)
    let tokens = authTokensFromList [("alice-token", "alice")]
        withMcp n extra = Just $ storedConfig $ ["mcpServers" .= [Aeson.object ["tag" .= ("McpSimpleBinary" :: Text), "contents" .= Aeson.object ["name" .= ("stub" :: Text), "executable" .= script, "args" .= [dir </> ("pid" <> show (n :: Int))]]]]] <> extra
        pidOf :: Int -> IO Text
        pidOf n = do
            let file = dir </> ("pid" <> show n)
            ready <- waitUntil (doesFileExist file)
            assertBool ("the stub " <> show n <> " started") ready
            Text.strip . Text.pack <$> readFile file
        alive pid = doesDirectoryExist ("/proc/" <> Text.unpack pid)
        waitUntil check = go (100 :: Int)
          where
            go 0 = pure False
            go k = check >>= \ok -> if ok then pure True else threadDelay 50_000 >> go (k - 1)
    withServerConfig (Just tokens) "{}" (\c -> c{hcCompletion = Just (const mockCompletion)}) (\e -> e{envAdmins = ["alice"]}) $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
        (created, _) <- call alice "PUT" "/v1/agents/helper" (withMcp 1 [])
        created @?= 201
        first <- pidOf 1
        alive first >>= assertBool "the MCP server runs"
        -- A session builds the agent, so the replaced version stays up for it.
        (_, session) <- call alice "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= ("helper" :: Text), "prompt" .= ("hi" :: Text)]))
        let sid = textField "session_id" session
        (replaced, _) <- call alice "PUT" "/v1/agents/helper" (withMcp 2 ["announce" .= ("v2" :: Text)])
        replaced @?= 200
        second <- pidOf 2
        threadDelay 300_000
        alive first >>= assertBool "the replaced version stays up while a session uses it"
        (deletedSession, _) <- call alice "DELETE" ("/v1/sessions/" <> sid) Nothing
        deletedSession @?= 200
        waitUntil (not <$> alive first) >>= assertBool "the replaced version stops once no session uses it"
        alive second >>= assertBool "the current version keeps running"
        (deleted, _) <- call alice "DELETE" "/v1/agents/helper" Nothing
        deleted @?= 200
        waitUntil (not <$> alive second) >>= assertBool "deleting the agent stops its MCP server"

agentEditsDisabledTest :: Assertion
agentEditsDisabledTest = withServer "{}" mockCompletion $ \srv -> do
    (status, err) <- call srv "PUT" "/v1/agents/helper" (Just (storedConfig []))
    (status, field "error" err) @?= (403, "agent_edits_disabled")

-- | An agent configuration that needs no files, with extra fields.
{- | A stored agent with a bash tool among its stored files, and a stored
helper: the tool runs in a session, and wrong references are refused.
-}
storedAgentFilesTest :: Assertion
storedAgentFilesTest = do
    let tokens = authTokensFromList [("alice-token", "alice")]
        complete = firstThen [toolCall "call_1" "bash_greet"]
    withServerConfig (Just tokens) "{}" (\c -> c{hcCompletion = Just (const complete)}) (\e -> e{envAdmins = ["alice"]}) $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
            put slug extra = call alice "PUT" ("/v1/agents/" <> slug) (Just (storedConfig extra))
            helpers slugs = "extraAgents" .= [Aeson.object ["slug" .= s] | s <- slugs :: [Text]]
            files = Aeson.object ["tools/greet.sh" .= greetTool]
            refused answer code = fmap (fmap (field "error")) answer >>= (@?= code)
        refused (put "boss" [helpers ["helper"]]) (400, "unknown_helper")
        (helperStatus, _) <- put "helper" []
        helperStatus @?= 201
        (created, boss) <- put "boss" ["toolDirectory" .= ("tools" :: Text), "files" .= files, helpers ["helper"], runSync]
        assertEqual ("storing the agent: " <> show boss) 201 created
        field "helpers" boss @?= Aeson.toJSON ["helper" :: Text]
        field "files" (field "config" boss) @?= files
        assertBool "the stored tool is listed" ("bash_greet" `elem` map (field "name") (arrayField "tools" boss))
        refused (put "helper" [helpers ["boss"]]) (400, "helper_cycle")
        refused (put "other" ["toolDirectory" .= ("/usr/bin" :: Text)]) (400, "agent_invalid_paths")
        refused (call alice "DELETE" "/v1/agents/helper" Nothing) (409, "agent_in_use")
        (sessionStatus, session) <- call alice "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= ("boss" :: Text), "prompt" .= ("hi" :: Text)]))
        (sessionStatus, field "status" session) @?= (201, "idle")
        (_, final) <- call alice "GET" ("/v1/sessions/" <> textField "session_id" session) Nothing
        let transcript = LByteString.toStrict (Aeson.encode (field "session" final))
        assertBool "the stored tool ran" ("hello from a stored tool" `ByteString.isInfixOf` transcript)
        (bossDeleted, _) <- call alice "DELETE" "/v1/agents/boss" Nothing
        (helperDeleted, _) <- call alice "DELETE" "/v1/agents/helper" Nothing
        (bossDeleted, helperDeleted) @?= (200, 200)
  where
    runSync = "toolCallPolicyConfig" .= Aeson.object ["default" .= Aeson.object ["tag" .= ("runSync" :: Text)], "rules" .= ([] :: [Aeson.Value])]
    greetTool :: Text
    greetTool =
        Text.unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "  describe) echo '{\"slug\": \"greet\", \"description\": \"greets\", \"args\": []}' ;;"
            , "  run) echo 'hello from a stored tool' ;;"
            , "esac"
            ]
    toolCall :: Text -> Text -> LlmToolCall
    toolCall callId name =
        LlmToolCall $
            Aeson.object
                [ "id" .= callId
                , "type" .= ("function" :: Text)
                , "function" .= Aeson.object ["name" .= name, "arguments" .= ("{}" :: Text)]
                ]

{- | @agents-server@'s bash-tool runtime options: a tool declaring
@runtime.sandbox@ fails the agent's load without @--sandbox@ (never run
unconfined), loads with @--sandbox bwrap@, and is refused under
@--sandbox landlock@, which cannot honour @net: none@. Loading does not run
bwrap, so this needs none installed.
-}
sandboxOptionTest :: Assertion
sandboxOptionTest =
    flip finally (ScriptRuntime.setToolRuntimeConfig ScriptRuntime.defaultToolRuntimeConfig) $
        withSystemTempDirectory "agents-server-sandbox" $ \root -> do
            let tools = root </> "tools"
                tool = tools </> "sandboxed.sh"
            createDirectoryIfMissing True tools
            writeFile tool $
                unlines
                    [ "#!/bin/sh"
                    , "case \"$1\" in"
                    , "  describe) echo '{\"protocol\": 2, \"slug\": \"sandboxed\", \"description\": \"confined\", \"args\": [], \"runtime\": {\"sandbox\": {\"fs\": {\"read\": [], \"write\": []}, \"net\": \"none\", \"tmp\": \"private\"}}}' ;;"
                    , "  run) echo confined ;;"
                    , "esac"
                    ]
            perms <- getPermissions tool
            setPermissions tool (setOwnerExecutable True perms)
            let extra = Char8.unpack (LByteString.toStrict (Aeson.encode (Aeson.object ["toolDirectory" .= tools])))
                serveWith name args = do
                    let dir = root </> name
                    createDirectoryIfMissing True dir
                    (_, runtime) <- case Options.execParserPure Options.defaultPrefs (Options.info agentsServerOptions mempty) (["--agent-file", dir </> "agent.json"] <> args) of
                        Options.Success parsed -> pure parsed
                        _ -> assertFailure ("agents-server refused " <> show args)
                    ScriptRuntime.setToolRuntimeConfig runtime
                    try $
                        withServerConfigIn dir Nothing extra (\c -> c{hcCompletion = Just (const mockCompletion)}) id $ \srv -> do
                            (_, agents) <- call srv "GET" "/v1/agents" Nothing
                            pure ("bash_sandboxed" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode agents))
            unconfigured :: Either SomeException Bool <- serveWith "none" []
            assertBool "without --sandbox the agent fails to load" (either (const True) (const False) unconfigured)
            bwrap :: Either SomeException Bool <- serveWith "bwrap" ["--sandbox", "bwrap"]
            either (assertFailure . ("with --sandbox bwrap the agent should load: " <>) . show) (assertBool "the sandboxed tool is listed") bwrap
            landlock :: Either SomeException Bool <- serveWith "landlock" ["--sandbox", "landlock"]
            assertBool "--sandbox landlock cannot honour net: none" (either (const True) (const False) landlock)

storedConfig :: [Aeson.Pair] -> Aeson.Value
storedConfig extra =
    case (base, Aeson.object extra) of
        (Aeson.Object a, Aeson.Object b) -> Aeson.Object (KeyMap.union b a)
        (a, _) -> a
  where
    base =
        Aeson.object
            [ "apiKeyId" .= ("none" :: Text)
            , "flavor" .= ("OpenAIv1" :: Text)
            , "modelUrl" .= ("http://127.0.0.1:1" :: Text)
            , "modelName" .= ("mock" :: Text)
            , "announce" .= ("a stored agent" :: Text)
            , "systemPrompt" .= ["You help" :: Text]
            , "builtinToolboxes" .= ([] :: [Text])
            , "mcpServers" .= ([] :: [Text])
            ]

-------------------------------------------------------------------------------
-- Self-description
-------------------------------------------------------------------------------

{- | The document is the contract a client that has never heard of
agents-exe reads, so it must describe every route, need no token, and leave
no dangling reference.
-}
openApiTest :: Assertion
openApiTest = do
    let tokens = authTokensFromList [("alice-token", "alice")]
    withServerAuth (Just tokens) "{}" mockCompletion $ \anonymous -> do
        (status, doc) <- call anonymous "GET" "/openapi.json" Nothing
        status @?= 200
        -- Every path the router answers, and nothing else.
        let documented = case field "paths" doc of
                Aeson.Object o -> [Key.toText k | k <- KeyMap.keys o]
                _ -> []
        sortText documented
            @?= [ "/healthz"
                , "/mcp"
                , "/v1/agents"
                , "/v1/agents/{slug}"
                , "/v1/agents/{slug}/model-address", "/v1/agents/{slug}/tools"
                , "/v1/continuations/{token}"
                , "/v1/events"
                , "/v1/server"
                , "/v1/sessions"
                , "/v1/sessions/{id}"
                , "/v1/sessions/{id}/budget"
                , "/v1/sessions/{id}/budget-decision"
                , "/v1/sessions/{id}/cancel"
                , "/v1/sessions/{id}/cancel-attached"
                , "/v1/sessions/{id}/continue"
                , "/v1/sessions/{id}/events"
                , "/v1/sessions/{id}/fork"
                , "/v1/sessions/{id}/mail"
                , "/v1/sessions/{id}/mail/{mail}"
                , "/v1/sessions/{id}/messages"
                , "/v1/sessions/{id}/name"
                , "/v1/sessions/{id}/params"
                , "/v1/sessions/{id}/pause"
                , "/v1/sessions/{id}/pending"
                , "/v1/sessions/{id}/resume"
                , "/v1/sessions/{id}/sandbox/export"
                , "/v1/sessions/{id}/sandbox/file"
                , "/v1/sessions/{id}/sandbox/files"
                , "/v1/sessions/{id}/token"
                , "/v1/sessions/{id}/tools"
                , "/v1/sessions/{id}/trace"
                ]
        -- Every body field the handlers read is documented.
        let bodyProps name = case field "properties" (field name (field "schemas" (field "components" doc))) of
                Aeson.Object o -> [Key.toText k | k <- KeyMap.keys o]
                _ -> []
            expectFields name fields =
                mapM_
                    (\f -> assertBool (Text.unpack (name <> " documents " <> f)) (f `elem` bodyProps name))
                    fields
        expectFields "CreateSessionBody" ["agent", "prompt", "media", "run", "parent", "params", "seal", "session_token", "narrow"]
        expectFields "HealthBody" ["ok", "service", "version", "live_sessions", "active_runs"]
        expectFields "MessageBody" ["prompt", "media", "run", "interrupt", "params"]
        expectFields "ResumeBody" ["mode", "params"]
        expectFields "ContinuationBody" ["result", "resume", "params"]
        expectFields "ForkBody" ["at_turn", "agent", "params"]
        expectFields "ContinueBody" ["agent", "prompt", "params", "compact"]
        expectFields "SetParamsBody" ["params"]
        expectFields "RenameBody" ["name"]
        expectFields "CreateSessionBody" ["name", "sandbox_from"]
        expectFields "ErrorBody" ["error", "message", "session_id"]
        let known = case field "schemas" (field "components" doc) of
                Aeson.Object o -> [Key.toText k | k <- KeyMap.keys o]
                _ -> []
        assertBool "schemas are published" (not (null known))
        assertBool "every $ref resolves" (all (`elem` known) (refNames doc))
        -- The orientation text names the flow a newcomer must follow.
        let blurb = textField "description" (field "info" doc)
        mapM_
            (\needle -> assertBool (Text.unpack ("the description mentions " <> needle)) (needle `Text.isInfixOf` blurb))
            ["/v1/agents", "/v1/sessions", "/v1/continuations/{token}", "deferred"]

-- | Every schema name a @$ref@ points at, anywhere in the document.
refNames :: Aeson.Value -> [Text]
refNames = \case
    Aeson.Object o ->
        case KeyMap.lookup "$ref" o of
            Just (Aeson.String r) -> [Text.takeWhileEnd (/= '/') r]
            _ -> concatMap refNames (KeyMap.elems o)
    Aeson.Array xs -> concatMap refNames (Vector.toList xs)
    _ -> []

sortText :: [Text] -> [Text]
sortText = List.sort

uiPageTest :: Assertion
uiPageTest = do
    -- Off by default in the fixture, as on a non-loopback bind.
    withServer "{}" mockCompletion $ \srv -> do
        (off, _) <- call srv "GET" "/" Nothing
        off @?= 404
    withServerConfig Nothing "{}" id (\env -> env{envUI = True}) $ \srv -> do
        (status, contentType, body) <- fetchWhole srv "GET" "/"
        status @?= 200
        contentType @?= Just "text/html; charset=utf-8"
        mapM_
            (\needle -> assertBool (show needle <> " is on the page") (needle `ByteString.isInfixOf` body))
            [ "<!DOCTYPE html>"
            , "agents_exe_images_left_out"
            , "failedNote(failure)"
            , "/v1/sessions"
            , "/v1/continuations/"
            , "EventSource"
            , -- the session list follows the server-wide feed
              "/v1/events"
            , "session.created"
            , "openapi.json"
            , -- attachments: the picker, and the key the API wants
              "type='file'"
            , "mediaPayload"
            , -- the parameter form: rendered from the descriptor, sent as params
              "showParams"
            , "paramValues"
            , -- the project icon
              "rel='icon'"
            , -- the mailbox: its button, the panel, and the way out of a full one
              "id='mail'"
            , "showMail"
            , "purgeMail"
            , "mailbox_full"
            , "mail.dropped"
            , -- the token's Check button: verify with one call, reload on success
              "id='check-token'"
            , "checkToken"
            , "location.reload()"
            , -- on a narrow screen the sidebar is a drawer behind a header toggle
              "id='nav'"
            , "@media (max-width:720px)"
            , "nav-open"
            , -- a long session list scrolls instead of squashing its items
              "#sessions li{flex:none;"
            , -- lineage: children are asked for through their parent and drawn
              -- under it, a detached helper with a badge
              "/v1/sessions?limit=50&parent="
            , "function lineage(sessions)"
            , "s.relation === 'detached'"
            , "b.className = 'badge'"
            , -- archives: listed by relation, shown read-only, forked to undo
              "relation=archive&parent="
            , -- the tools panel: its header button, both routes, and the polling
              "id='tools'"
            , "showTools"
            , "'/tools'"
            , "liveTools.fingerprint"
            , "id='history'"
            , "'history (' + archives.length + ')'"
            , "session.continuedFrom"
            , "body.readonly footer"
            , "/fork"
            , -- compact and continue with agent: POST continue
              "id='compact'"
            , "id='continue'"
            , -- the session sandbox's state, as a badge, kept current by its events
              "id='sandbox'"
            , "'/v1/sessions/' + id + '/sandbox'"
            , "'sandbox.stopped'"
            , -- a stuck sandbox: the badge opens the recovery panel, which says
              -- what each choice keeps or loses before acting
              "function showRecover()"
            , "'/sandbox/recover'"
            , -- a new chat with a copy of the sandbox's files
              "sandbox_from: sandboxFrom || undefined"
            , "JSON.stringify({choice: choice, resume: resume})"
            , ".choice{flex:1 1 260px;"
            , "'sandbox.recovered'"
            , -- the sandbox file browser: its button, both routes, and a viewer
              -- that never gives a file this page's origin
              "id='files'"
            , "'/sandbox/files'"
            , "'/sandbox/file?path='"
            , "function fileKind(name, mime)"
            , "async function renderFile(container, blob, name, opts = {})"
            , "f.setAttribute('sandbox', opts.scripts ? 'allow-scripts' : '')"
            , "img.src = blobUrl("
            , "pre.textContent = await text()"
            , "JSON.stringify({compact: true})"
            , "JSON.stringify({agent, prompt: text, params: Object.assign(paramValues(['session', 'message']), key)})"
            , -- the LLM key a person types: a password box, sent once in params
              "id='llmkey-value' type='password'"
            , "autocomplete='new-password'"
            , "'/params', {method: 'PUT'"
            , -- live: the session's feed redraws on a new frame, and says why
              -- a continue was not done; the list follows the server-wide feed
              "es.addEventListener('session.continued'"
            , "es.addEventListener('compaction.skipped'"
            , "feed.addEventListener('session.continued', relistSoon)"
            , -- tool calls: a <details> each, closed by default and kept open
              -- across redraws, with arguments and results from the next turn
              "document.createElement('details')"
            , "d.open = openCalls.has(k)"
            , "c.userToolResponses"
            , "c.trackedToolCalls"
            , "callPart('arguments'"
            , "o.state === 'Failed'"
            , "details.call pre{margin:0;padding:8px;max-height:24em;overflow:auto;"
            , -- named sessions: the name wins over the agent wherever a session
              -- is shown, and the title is renamed in place
              "const sessionTitle = s => s.name || s.agent || 'session';"
            , "id='title-edit'"
            , "id='rename'"
            , "'/v1/sessions/' + id + '/name', {method: 'PUT'"
            , "JSON.stringify({name: name || null})"
            , "body.readonly #rename"
            , -- phones: the message box has a row of its own, the actions
              -- scroll under it, and bubbles never outgrow the screen
              "id='actions'"
            , "#composer{grid-column:1/-1}"
            , "#actions{gap:6px;min-width:0;overflow-x:auto;"
            , "overflow-wrap:anywhere"
            , "height:100dvh"
            , "function growPrompt()"
            , -- and keep Send, Attach and Interrupt in the row: Cancel, Pause
              -- and Resume go in a menu button that closes on Escape
              "#cancel-attached,#pause,#resume{display:none}"
            , "aria-haspopup='menu' aria-expanded='false' aria-controls='more-menu'"
            , "<div id='more-menu' role='menu' aria-labelledby='more' hidden>"
            , "data-for='pause'"
            , "function closeMore(refocus)"
            , "$('#' + it.dataset.for).click()"
            , -- an agent's markdown: pipe tables and code blocks, drawn from
              -- nodes and scrolling sideways when wide
              "function markdown(text, depth)"
            , "d.appendChild(markdown(r.responseText || ''))"
            , "box.className = 'md-table'"
            , ".md-table{margin:8px 0;max-width:100%;overflow-x:auto}"
            , ".msg pre{margin:8px 0;padding:10px 12px;overflow-x:auto;"
            , -- and lists, headings, quotes, rules and links (drawn by the
              -- renderer MarkdownTests runs)
              "function mdList(lines, i, depth)"
            , ".msg blockquote{"
            , ".msg ul,.msg ol{padding-left:1.25em}"
            , "a.setAttribute('rel', 'noopener noreferrer');"
            ]
        -- The script's statements are balanced: a cheap guard against a
        -- literal cut short in the Haskell source.
        let script = snd (ByteString.breakSubstring "<script>" body)
            count c = ByteString.count (fromIntegral (fromEnum c)) script
        assertBool "the page has a script" (not (ByteString.null script))
        (count '{', count '(', count '[') @?= (count '}', count ')', count ']')

{- | The icon is embedded in the binary and public: a browser asks for it on
any page, with or without a token.
-}
faviconTest :: Assertion
faviconTest =
    withServerAuth (Just (authTokensFromList [("alice-token", "alice")])) "{}" mockCompletion $ \srv ->
        mapM_
            ( \p -> do
                (status, contentType, body) <- fetchWhole srv "GET" p
                status @?= 200
                contentType @?= Just "image/png"
                assertBool "a PNG" ("\137PNG\r\n\26\n" `ByteString.isPrefixOf` body)
            )
            ["/favicon.ico", "/favicon.png"]

{- | @EventSource@ cannot set headers, so the event stream also takes the
token as a query parameter. No other endpoint does.
-}
accessTokenTest :: Assertion
accessTokenTest = do
    let tokens = authTokensFromList [("alice-token", "alice")]
    withServerAuth (Just tokens) "{}" mockCompletion $ \anonymous -> do
        let alice = anonymous{srvToken = Just "alice-token"}
        (_, view) <- call alice "POST" "/v1/sessions" (Just (createBody [("run", "none")]))
        let sid = textField "session_id" view
            query = "?access_token=alice-token"
        -- The stream opens and sends its snapshot.
        (streamStatus, body) <- fetchFirstChunk anonymous "GET" ("/v1/sessions/" <> sid <> "/events" <> query)
        streamStatus @?= 200
        assertBool "the stream sent a snapshot" ("event: snapshot" `ByteString.isInfixOf` body)
        -- The same parameter is refused everywhere else.
        (rejected, err) <- call anonymous "GET" ("/v1/sessions/" <> sid <> query) Nothing
        (rejected, field "error" err) @?= (401, "unauthorized")
        (listRejected, _) <- call anonymous "GET" ("/v1/sessions" <> query) Nothing
        listRejected @?= 401

-- | Status, content type, and the whole body.
fetchWhole :: Srv -> Method -> Text -> IO (Int, Maybe ByteString.ByteString, ByteString.ByteString)
fetchWhole srv method path = do
    req <- request srv method path Nothing
    rsp <- Http.httpLbs req srv.srvManager
    pure
        ( statusCode (Http.responseStatus rsp)
        , lookup "Content-Type" (Http.responseHeaders rsp)
        , LByteString.toStrict (Http.responseBody rsp)
        )

{- | Status and the first chunk only: an event stream never ends on its own,
so reading it whole would block.
-}
fetchFirstChunk :: Srv -> Method -> Text -> IO (Int, ByteString.ByteString)
fetchFirstChunk srv method path = do
    req <- request srv method path Nothing
    Http.withResponse req srv.srvManager $ \rsp -> do
        chunk <- Http.brRead (Http.responseBody rsp)
        pure (statusCode (Http.responseStatus rsp), chunk)

{- | A message with media is stored as @{text, media}@ rather than a bare
string, and the attachment comes back under different keys from the ones it
was sent with. The chat page reads both, so both are pinned here.
-}
mediaRoundTripTest :: Assertion
mediaRoundTripTest = withServer "{}" mockCompletion $ \srv -> do
    let body =
            Aeson.object
                [ "agent" .= ("server-test" :: Text)
                , "prompt" .= ("what is in this file?" :: Text)
                , "media"
                    .= [ Aeson.object
                            [ "mime" .= ("text/plain" :: Text)
                            , "base64" .= ("aGVsbG8=" :: Text)
                            , "filename" .= ("note.txt" :: Text)
                            ]
                       ]
                ]
    (status, view) <- call srv "POST" "/v1/sessions?wait=true" (Just body)
    status @?= 201
    let userTurns =
            [ field "userQuery" (field "contents" t)
            | t <- arrayField "turns" (field "session" view)
            , textField "tag" t `elem` ["UserTurn", "PartialUserTurn"]
            ]
    case userTurns of
        (query : _) -> do
            -- A bare string once it has media would lose the attachment.
            field "text" query @?= "what is in this file?"
            case arrayField "media" query of
                [attachment] ->
                    ( field "mimeType" attachment
                    , field "base64Data" attachment
                    , field "filename" attachment
                    )
                        @?= ("text/plain", "aGVsbG8=", "note.txt")
                other -> assertFailure ("expected one attachment, got " <> show (length other))
        [] -> assertFailure "no user turn was stored"

-- | An attachment of the tests below, and how it shows.
data Refused = Refused
    { rfMedia :: Aeson.Value
    , rfPart :: Text
    -- ^ What a request with it holds.
    , rfField :: Text
    -- ^ Where the answer names it.
    , rfShown :: Text
    , rfLine :: Text
    , rfHint :: Text
    }

aPng, aPdf :: Refused
aPng = Refused (attachedFile "image/png" "iVBORw0KGgo=" "red.png") "image_url\":{" "images" "image/png, 8 bytes" "an image you can't see: image/png, 8 bytes" "The message holds an image, which"
aPdf = Refused (attachedFile "application/pdf" "JVBERi0xLjQ=" "report.pdf") "file_data\":" "files" "report.pdf, application/pdf, 8 bytes" "a file you can't see: report.pdf, application/pdf, 8 bytes" "The message holds a file, which"

attachedFile :: Text -> Text -> Text -> Aeson.Value
attachedFile mime base64 name = Aeson.object ["mime" .= mime, "base64" .= base64, "filename" .= name]

-- | The answers of a session that were given without something.
leftOutOf :: Aeson.Value -> [Aeson.Value]
leftOutOf view = [left | t <- arrayField "turns" (field "session" view), let left = field "agents_exe_images_left_out" (field "rawResponse" (field "llmResponse" (field "contents" t))), left /= Aeson.Null]

{- | The causes a client sees: a time limit with its seconds, then an HTTP
error, then none.
-}
failureCauseTest :: Assertion
failureCauseTest = withSystemTempDirectory "failure-cause" $ \dir -> do
    mode <- newIORef ("late" :: Text)
    logged <- newIORef []
    let model req respond = do
            _ <- Wai.strictRequestBody req
            readIORef mode >>= \case
                "late" -> threadDelay 3_000_000 >> respond answer
                "error" -> respond (Wai.responseLBS (toEnum 500) [] "{\"error\":{\"message\":\"it did not answer in time\"}}")
                _ -> respond answer
        answer = Wai.responseLBS (toEnum 200) [("Content-Type", "application/json")] "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"fine\"}}]}"
        causeIn view = (field "cause" view, field "cause_limit_seconds" view)
        tooSlow = (Aeson.String "llm_timeout", Aeson.toJSON (1 :: Int))
        post srv path fields = call srv "POST" (path <> "?wait=true") (Just (Aeson.object fields))
        tracer = Tracer $ \case
            HostSessionFailed _ _ cause -> modifyIORef' logged (<> [cause])
            _ -> pure ()
    testWithApplication (pure model) $ \port -> do
        let server = withServerConfigTracedIn tracer dir Nothing ("{\"modelTimeoutSeconds\":1,\"modelUrl\":\"http://127.0.0.1:" <> show port <> "\"}") id id
            runAndFollow srv sid = withEvents srv sid $ \next -> do
                (_, view) <- post srv ("/v1/sessions/" <> sid <> "/resume") []
                events <- untilStopped next
                pure (view, [v | ("session.failed", v) <- events])
        sid <- server $ \srv -> do
            (_, view) <- post srv "/v1/sessions" ["agent" .= ("server-test" :: Text), "prompt" .= ("hello" :: Text)]
            (field "status" view, causeIn view) @?= ("failed", tooSlow)
            assertBool "the text stays" ("did not answer in time" `Text.isInfixOf` textField "status_detail" view)
            pure (textField "session_id" view)
        server $ \srv -> do
            (_, view) <- call srv "GET" ("/v1/sessions/" <> sid) Nothing
            (field "status" view, causeIn view) @?= ("failed", tooSlow)
            (_, listed) <- call srv "GET" "/v1/sessions" Nothing
            map causeIn (arrayField "sessions" listed) @?= [tooSlow]
            (again, events) <- runAndFollow srv sid
            (causeIn again, map causeIn events) @?= (tooSlow, [tooSlow])
            map (textField "message") events @?= [textField "status_detail" again]
            writeIORef mode "error"
            (refused, events') <- runAndFollow srv sid
            (causeIn refused, map causeIn events') @?= ((Aeson.String "llm_http_status", Aeson.Null), [(Aeson.String "llm_http_status", Aeson.Null)])
            writeIORef mode "good"
            (good, none) <- runAndFollow srv sid
            (field "status" good, causeIn good, length none) @?= ("idle", (Aeson.Null, Aeson.Null), 0)
            case good of
                Aeson.Object o -> assertBool "the fields are absent" (not (KeyMap.member "cause" o || KeyMap.member "cause_limit_seconds" o))
                _ -> assertFailure "no object"
        map (failureCodeText . (.fcCode)) <$> readIORef logged >>= (@?= ["llm_timeout", "llm_timeout", "llm_http_status"])

-- | A PDF and an image for a model that takes only the image.
refusedMixTest :: Assertion
refusedMixTest = withSystemTempDirectory "refused-mix" $ \dir -> do
    bodies <- newIORef ([] :: [Text])
    let model req respond = do
            body <- Text.decodeUtf8 . LByteString.toStrict <$> Wai.strictRequestBody req
            modifyIORef' bodies (<> [body])
            respond $
                if aPdf.rfPart `Text.isInfixOf` body
                    then Wai.responseLBS (toEnum 400) [] "{\"error\":{\"message\":\"unsupported content part\"}}"
                    else Wai.responseLBS (toEnum 200) [("Content-Type", "application/json")] "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"fine\"}}]}"
        post srv path fields = call srv "POST" (path <> "?wait=true") (Just (Aeson.object fields))
    testWithApplication (pure model) $ \port ->
        withServerConfigIn dir Nothing ("{\"modelUrl\":\"http://127.0.0.1:" <> show port <> "\"}") id id $ \srv -> do
            (_, failed) <- post srv "/v1/sessions" ["agent" .= ("server-test" :: Text), "prompt" .= ("what are they" :: Text), "media" .= [aPng.rfMedia, aPdf.rfMedia]]
            field "status" failed @?= "failed"
            let why = textField "status_detail" failed
            assertBool (show why) ("The message holds an image and a file, which" `Text.isInfixOf` why)
            (_, resumed) <- post srv ("/v1/sessions/" <> textField "session_id" failed <> "/resume") []
            field "status" resumed @?= "idle"
            [(arrayField "images" l, arrayField "files" l) | l <- leftOutOf resumed] @?= [([], [Aeson.String aPdf.rfShown])]
            held <- map (\b -> (Text.count aPng.rfPart b, Text.count aPdf.rfPart b)) <$> readIORef bodies
            held @?= [(1, 1), (1, 1), (1, 0)]

{- | A model that refuses images, or PDFs: the message with one fails and says how to
go on, a new message says so too, and resume is answered without it, after a
restart as well. The session keeps the attachment; the events of the run
come in their usual order.
-}
refusedImageTest :: Refused -> Bool -> Assertion
refusedImageTest what streaming = withSystemTempDirectory "refused-image" $ \dir -> do
    bodies <- newIORef ([] :: [Text])
    let model req respond = do
            body <- Text.decodeUtf8 . LByteString.toStrict <$> Wai.strictRequestBody req
            modifyIORef' bodies (<> [body])
            let message = "{\"role\":\"assistant\",\"content\":\"fine\"}"
            respond $
                if what.rfPart `Text.isInfixOf` body
                    then Wai.responseLBS (toEnum 400) [] "{\"error\":{\"message\":\"this model takes no such input\"}}"
                    else
                        if streaming
                            then Wai.responseLBS (toEnum 200) [("Content-Type", "text/event-stream")] "data: {\"id\":\"x\",\"object\":\"chat.completion.chunk\",\"choices\":[{\"index\":0,\"delta\":{\"role\":\"assistant\",\"content\":\"fine\"},\"finish_reason\":\"stop\"}]}\n\ndata: [DONE]\n\n"
                            else Wai.responseLBS (toEnum 200) [("Content-Type", "application/json")] ("{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":" <> message <> "}]}")
        post srv path fields = call srv "POST" (path <> "?wait=true") (Just (Aeson.object fields))
        turnsOf = arrayField "turns" . field "session"
        kept view = sum [length (arrayField "media" (field "userQuery" (field "contents" t))) | t <- turnsOf view]
        timesSent = map (Text.count what.rfPart) <$> readIORef bodies
    testWithApplication (pure model) $ \port -> do
        let server = withServerConfigIn dir Nothing ("{\"modelUrl\":\"http://127.0.0.1:" <> show port <> "\"}") (\c -> c{hcStreamTokens = streaming}) id
        sid <- server $ \srv -> do
            (_, created) <- post srv "/v1/sessions" ["agent" .= ("server-test" :: Text), "prompt" .= ("hello" :: Text)]
            field "status" created @?= "idle"
            let sid = textField "session_id" created
            (_, failed) <- post srv ("/v1/sessions/" <> sid <> "/messages") ["prompt" .= ("what is it" :: Text), "media" .= [what.rfMedia]]
            field "status" failed @?= "failed"
            let why = textField "status_detail" failed
            assertBool (show why) ("this model takes no such input" `Text.isInfixOf` why && what.rfHint `Text.isInfixOf` why && "Resume the session to go on" `Text.isInfixOf` why)
            (refused, err) <- post srv ("/v1/sessions/" <> sid <> "/messages") ["prompt" .= ("never mind" :: Text)]
            (refused, field "error" err, field "message" err) @?= (409, "not_accepting_messages", "the session is failed, not idle; resume it first")
            timesSent >>= (@?= [0, 1])
            pure sid
        -- the failure outlives the server that met it
        server $ \srv -> do
            withEvents srv sid $ \next -> do
                (_, resumed) <- post srv ("/v1/sessions/" <> sid <> "/resume") []
                field "status" resumed @?= "idle"
                map (arrayField what.rfField) (leftOutOf resumed) @?= [[Aeson.String what.rfShown]]
                kept resumed @?= 1
                kinds <- map fst <$> untilStopped next
                filter (`elem` ["run.started", "text.delta", "session.failed", "run.stopped"]) kinds
                    @?= ["run.started"] <> ["text.delta" | streaming] <> ["run.stopped"]
            (_, more) <- post srv ("/v1/sessions/" <> sid <> "/messages") ["prompt" .= ("thanks" :: Text)]
            (field "status" more, length (leftOutOf more), kept more) @?= ("idle", 1, 1)
            timesSent >>= (@?= [0, 1, 1, 0, 0])
            sent <- readIORef bodies
            assertBool "the model is told" (all (what.rfLine `Text.isInfixOf`) (drop 3 sent))

-------------------------------------------------------------------------------
-- Server fixture
-------------------------------------------------------------------------------

data Srv = Srv
    { srvPort :: Int
    , srvEnv :: ServerEnv
    , srvManager :: Http.Manager
    , srvToken :: Maybe ByteString.ByteString
    -- ^ Sent as a bearer token.
    , srvHeaders :: [Header]
    }

{- | Run the application on a free port over a fresh database, with one
agent (slug @server-test@, extra config fields merged in) and a mock LLM.
-}
withServer :: String -> Completion -> (Srv -> IO a) -> IO a
withServer = withServerAuth Nothing

withServerAuth :: Maybe AuthTokens -> String -> Completion -> (Srv -> IO a) -> IO a
withServerAuth auth extraConfig complete = withServerConfig auth extraConfig (\c -> c{hcCompletion = Just (const complete)}) id

-- | The most general fixture: the caller adjusts the host configuration and the server environment.
withServerConfig :: Maybe AuthTokens -> String -> (HostConfig -> HostConfig) -> (ServerEnv -> ServerEnv) -> (Srv -> IO a) -> IO a
withServerConfig auth extraConfig adjust adjustEnv k =
    withSystemTempDirectory "agents-server" $ \dir -> withServerConfigIn dir auth extraConfig adjust adjustEnv k

{- | 'withServerConfig' over the agent file and database in a directory the
caller keeps: running it twice on the same directory restarts the server
over the same sessions.
-}
withServerConfigIn :: FilePath -> Maybe AuthTokens -> String -> (HostConfig -> HostConfig) -> (ServerEnv -> ServerEnv) -> (Srv -> IO a) -> IO a
withServerConfigIn = withServerConfigTracedIn silent

-- | 'withServerConfigIn' with the host's traces sent to a tracer.
withServerConfigTracedIn :: Tracer IO HostTrace -> FilePath -> Maybe AuthTokens -> String -> (HostConfig -> HostConfig) -> (ServerEnv -> ServerEnv) -> (Srv -> IO a) -> IO a
withServerConfigTracedIn tracer dir auth extraConfig adjust adjustEnv k = do
    let agentFile = dir </> "agent.json"
        keysFile = dir </> "keys.json"
    extra <- either fail pure (Aeson.eitherDecodeStrict (Char8.pack extraConfig))
    -- Written once: a restart over the same directory reads them again.
    written <- doesFileExist agentFile
    unless written $ do
        LByteString.writeFile agentFile $
            Aeson.encode $
                Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= merge baseConfig extra]
        writeFile keysFile "{\"keys\": [{\"id\": \"none\", \"value\": \"unused\"}]}"
    let cfg = adjust (defaultHostConfig [agentFile] (Just keysFile) (dir </> "agents.db"))
    manager <- Http.newManager Http.defaultManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro 30_000_000}
    withHost cfg tracer $ \host ->
        withSessionRunner host $ \runner -> do
            env0 <- newServerEnv host runner auth
            let env = adjustEnv env0{envKeepAlive = 300_000}
            testWithApplication (pure (application env)) $ \p -> k (Srv p env manager Nothing [])
  where
    baseConfig =
        Aeson.object
            [ "slug" .= ("server-test" :: Text)
            , "apiKeyId" .= ("none" :: Text)
            , "flavor" .= ("OpenAIv1" :: Text)
            , "modelUrl" .= ("http://127.0.0.1:1" :: Text)
            , "modelName" .= ("mock" :: Text)
            , "announce" .= ("a test agent" :: Text)
            , "systemPrompt" .= ["You are a test" :: Text]
            , "builtinToolboxes" .= ([] :: [Text])
            , "mcpServers" .= ([] :: [Text])
            ]
    merge (Aeson.Object a) (Aeson.Object b) = Aeson.Object (KeyMap.union b a)
    merge a _ = a

-- | Agent config: asynchronous, every call deferred to an external worker.
deferAll :: String
deferAll = "{\"executionMode\": \"asynchronous\", \"toolCallPolicyConfig\": {\"default\": {\"tag\": \"defer\", \"reason\": \"external\"}, \"rules\": []}}"

createBody :: [(Text, Text)] -> Aeson.Value
createBody extra =
    Aeson.object $
        ["agent" .= ("server-test" :: Text), "prompt" .= ("fetch it" :: Text)]
            <> [Key.fromText k .= v | (k, v) <- extra]

-------------------------------------------------------------------------------
-- Mock LLM
-------------------------------------------------------------------------------

mockCompletion :: Completion
mockCompletion _ = pure (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])

-- | The first completion of a turn calls the tools; the next one answers.
firstThen :: [LlmToolCall] -> Completion
firstThen calls completion
    | null completion.completeToolResponses = pure (LlmResponse Nothing Nothing Aeson.Null Nothing, calls)
    | otherwise = mockCompletion completion

remoteCall :: Text -> LlmToolCall
remoteCall callId =
    LlmToolCall $
        Aeson.object
            [ "id" .= callId
            , "type" .= ("function" :: Text)
            , "function" .= Aeson.object ["name" .= ("fetch_remote" :: Text), "arguments" .= ("{}" :: Text)]
            ]

-------------------------------------------------------------------------------
-- HTTP client
-------------------------------------------------------------------------------

request :: Srv -> Method -> Text -> Maybe Aeson.Value -> IO Http.Request
request srv method path body = do
    req <- Http.parseRequest ("http://127.0.0.1:" <> show srv.srvPort <> Text.unpack path)
    pure
        req
            { Http.method = method
            , Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body
            , Http.requestHeaders =
                [("Content-Type", "application/json") | Just _ <- [body]]
                    <> [("Authorization", "Bearer " <> t) | Just t <- [srv.srvToken]]
                    <> srv.srvHeaders
            }

-- | Status and JSON body (@null@ when empty).
call :: Srv -> Method -> Text -> Maybe Aeson.Value -> IO (Int, Aeson.Value)
call srv method path body = do
    req <- request srv method path body
    rsp <- Http.httpLbs req srv.srvManager
    let raw = Http.responseBody rsp
    value <-
        if LByteString.null raw
            then pure Aeson.Null
            else either (\e -> assertFailure ("not JSON (" <> e <> "): " <> show raw)) pure (Aeson.eitherDecode raw)
    pure (statusCode (Http.responseStatus rsp), value)

{- | Open a session's event stream; the action reads the next raw frame
(without its trailing blank line), or @""@ once the stream has ended.
-}
withRawEvents :: Srv -> Text -> (IO ByteString.ByteString -> IO a) -> IO a
withRawEvents srv sid = withRawEventsAt srv ("/v1/sessions/" <> sid <> "/events")

-- | Like 'withRawEvents', at any path (e.g. @\/v1\/events?scope=all@).
withRawEventsAt :: Srv -> Text -> (IO ByteString.ByteString -> IO a) -> IO a
withRawEventsAt srv path k = do
    req <- request srv "GET" path Nothing
    Http.withResponse req srv.srvManager $ \rsp -> do
        buffer <- newIORef ByteString.empty
        let nextFrame = do
                buf <- readIORef buffer
                case ByteString.breakSubstring "\n\n" buf of
                    (frame, rest)
                        | not (ByteString.null rest) -> do
                            writeIORef buffer (ByteString.drop 2 rest)
                            pure frame
                    _ -> do
                        chunk <- Http.brRead (Http.responseBody rsp)
                        if ByteString.null chunk
                            then writeIORef buffer ByteString.empty >> pure buf
                            else writeIORef buffer (buf <> chunk) >> nextFrame
        k nextFrame

-- | Like 'withRawEvents', parsed, skipping keepalives; 5 seconds per event.
withEvents :: Srv -> Text -> (IO (Text, Aeson.Value) -> IO a) -> IO a
withEvents srv sid k = withRawEvents srv sid (k . parsedNext)

-- | Like 'withEvents', at any path.
withEventsAt :: Srv -> Text -> (IO (Text, Aeson.Value) -> IO a) -> IO a
withEventsAt srv path k = withRawEventsAt srv path (k . parsedNext)

-- | Like 'withEvents', also giving each event's @id:@ (its 'EventSeq').
withIdEvents :: Srv -> Text -> (IO (Text, Text, Aeson.Value) -> IO a) -> IO a
withIdEvents srv path k = withRawEventsAt srv path (k . parsedNextWithId)

parsedNext :: IO ByteString.ByteString -> IO (Text, Aeson.Value)
parsedNext nextFrame = do
    (kind, _, value) <- parsedNextWithId nextFrame
    pure (kind, value)

parsedNextWithId :: IO ByteString.ByteString -> IO (Text, Text, Aeson.Value)
parsedNextWithId nextFrame = next
  where
    next =
        timeout 5_000_000 nextFrame >>= \case
            Nothing -> assertFailure "no event within 5 seconds"
            Just frame
                | ":" `ByteString.isPrefixOf` frame -> next
                | otherwise -> parseFrame frame
    parseFrame frame = do
        let lines' = Char8.lines frame
            value prefix = [ByteString.drop (ByteString.length prefix) l | l <- lines', prefix `ByteString.isPrefixOf` l]
            eid = case value "id: " of
                (i : _) -> Text.decodeUtf8 i
                [] -> "" -- e.g. the "snapshot" frame, which carries no id.
        case (value "event: ", value "data: ") of
            ([kind], [payload]) ->
                either
                    (\e -> assertFailure ("bad event data: " <> e))
                    (pure . (Text.decodeUtf8 kind,eid,))
                    (Aeson.eitherDecodeStrict payload)
            _ -> assertFailure ("bad frame: " <> show frame)

-- | Events up to and including the next @run.stopped@.
untilStopped :: IO (Text, Aeson.Value) -> IO [(Text, Aeson.Value)]
untilStopped next = go []
  where
    go acc = do
        event <- next
        let acc' = event : acc
        if fst event == "run.stopped" then pure (reverse acc') else go acc'

-- | Like 'untilStopped', keeping each event's @id:@.
untilStoppedWithId :: IO (Text, Text, Aeson.Value) -> IO [(Text, Text, Aeson.Value)]
untilStoppedWithId next = go []
  where
    go acc = do
        event@(kind, _, _) <- next
        let acc' = event : acc
        if kind == "run.stopped" then pure (reverse acc') else go acc'

-------------------------------------------------------------------------------
-- JSON helpers
-------------------------------------------------------------------------------

field :: Text -> Aeson.Value -> Aeson.Value
field name = \case
    Aeson.Object o | Just v <- KeyMap.lookup (Key.fromText name) o -> v
    _ -> Aeson.Null

textField :: Text -> Aeson.Value -> Text
textField name v = case field name v of
    Aeson.String t -> t
    _ -> ""

arrayField :: Text -> Aeson.Value -> [Aeson.Value]
arrayField name v = case field name v of
    Aeson.Array xs -> Vector.toList xs
    _ -> []

encode :: Text -> Text
encode = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8

-------------------------------------------------------------------------------
-- session.failed in the logs
-------------------------------------------------------------------------------

{- | A run against an LLM endpoint that refuses connections logs
@session.failed@ with a reason naming the connection failure, its
category, and no API key; a run that succeeds logs its events with only
@ts@, @kind@ and @session_id@, as before.
-}
failureReasonLogTest :: Assertion
failureReasonLogTest = withSystemTempDirectory "agents-server-failreason" $ \dir -> do
    let keys = dir </> "secret-keys.json"
        logPath = dir </> "server.log"
        secret = "sk-test-secret-0123456789"
    writeFile keys ("{\"keys\": [{\"id\": \"none\", \"value\": \"" <> secret <> "\"}]}")
    -- A port nothing listens on: the connection is refused.
    closedPort <- getFreePort
    createDirectoryIfMissing True (dir </> "failing")
    createDirectoryIfMissing True (dir </> "working")
    withFile logPath WriteMode $ \h -> do
        logger <- newHandleLogger h
        let extra = "{\"modelUrl\": \"http://127.0.0.1:" <> show closedPort <> "/v1\"}"
            refused c = c{hcCompletion = Nothing, hcApiKeysFile = Just keys}
        withServerConfigTracedIn (hostTraceLogger logger) (dir </> "failing") Nothing extra refused id $ \srv -> do
            (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
            (created, field "status" view) @?= (201, "failed")
        withServerConfigTracedIn (hostTraceLogger logger) (dir </> "working") Nothing "{}" (\c -> c{hcCompletion = Just (const mockCompletion)}) id $ \srv -> do
            (created, view) <- call srv "POST" "/v1/sessions?wait=true" (Just (createBody []))
            (created, field "status" view) @?= (201, "idle")
    raw <- ByteString.readFile logPath
    let entries = [v | l <- Char8.lines raw, Just v <- [Aeson.decodeStrict l]]
        ofKind k = filter (\v -> field "kind" v == Aeson.String k) entries
    assertBool ("no API key in the logs: " <> Char8.unpack raw) (not (Char8.pack secret `ByteString.isInfixOf` raw))
    case ofKind "session.failed" of
        [failed] -> do
            let reason = textField "reason" failed
            assertBool ("a reason naming the connection failure, got " <> show reason) ("could not reach 127.0.0.1" `Text.isInfixOf` reason && "connection refused" `Text.isInfixOf` reason)
            field "category" failed @?= "llm_connection"
            assertBool "a session id" (textField "session_id" failed /= "")
        other -> assertFailure ("expected one session.failed line, got " <> show other)
    -- The successful run's events are logged as they always were.
    let runEvents = ofKind "run.started" <> ofKind "run.stopped" <> ofKind "session.updated"
    assertBool "the runs' events were logged" (not (null runEvents))
    forM_ runEvents $ \v -> case v of
        Aeson.Object o -> List.sort (map Key.toText (KeyMap.keys o)) @?= ["kind", "session_id", "ts"]
        _ -> assertFailure "an object"

failureReasonUnitTest :: Assertion
failureReasonUnitTest = do
    let shown = "HttpExceptionRequest Request { requestHeaders = [(\"Authorization\",\"<REDACTED>\"),(\"X-Api-Key\",\"k-123\"),(\"Accept\",\"*/*\")] } (ConnectionFailure Network.Socket.connect: does not exist (Connection refused))"
        scrubbed = failureReason shown
    assertBool ("x-api-key blanked: " <> show scrubbed) (not ("k-123" `Text.isInfixOf` scrubbed))
    assertBool ("other headers kept: " <> show scrubbed) ("(\"Accept\",\"*/*\")" `Text.isInfixOf` scrubbed)
    assertBool ("the cause kept: " <> show scrubbed) ("ConnectionFailure" `Text.isInfixOf` scrubbed)
    failureReason "sent Bearer abc.def-123, refused" @?= "sent Bearer <REDACTED>, refused"
    let long = Text.replicate (failureReasonLimit + 10) "x"
        cut = failureReason long
    assertBool "cut near the limit" (Text.length cut < failureReasonLimit + 60)
    assertBool ("says how much was cut: " <> show (Text.takeEnd 40 cut)) ("10 more characters" `Text.isInfixOf` cut)
    failureReason "short" @?= "short"
    map
        (failureCodeText . (.fcCode) . causeOfText)
        [ shown
        , "could not reach api.example.com: connection refused"
        , "api.example.com did not answer in time"
        , "the request to api.example.com failed: the connection was closed without an answer"
        , "user error (LLM API call failed: HTTP error: Status {statusCode = 500, statusMessage = \"Internal Server Error\"})"
        , "user error (Failed to parse LLM response: key not found)"
        , "narrowing_lost"
        , "user error (hook tool must return a text or JSON response)"
        , "something else"
        , "user error (LLM API call failed: HTTP error: 400 Bad Request: litellm.BadRequestError: OpenAIException - request (70024 tokens) exceeds the available context size (65536 tokens), try increasing it.)"
        , "user error (LLM API call failed: HTTP error: 400 Bad Request: This model's maximum context length is 8192 tokens.)"
        , "user error (LLM API call failed: HTTP error: 400 Bad Request: invalid tool schema)"
        ]
        @?= ["llm_connection", "llm_connection", "llm_timeout", "llm_error", "llm_http_status", "llm_bad_response", "narrowing_lost", "tool_error", "other", "llm_context_overflow", "llm_context_overflow", "llm_http_status"]

-------------------------------------------------------------------------------
-- --socket
-------------------------------------------------------------------------------

{- | @runServer@ with @--socket@ set, on a real (if throwaway) TCP port
alongside it: both listen, the socket answers a plain HTTP/1.1 request, and
it is gone once the server stops.
-}
socketHealthzTest :: Assertion
socketHealthzTest = withSocketServer id $ \port sockPath records -> do
    response <- httpOverUnixSocket sockPath (rawGet "/healthz" [])
    assertBool ("expected 200 OK, got: " <> Char8.unpack response) ("200 OK" `ByteString.isInfixOf` response)
    assertBool ("expected the healthz body, got: " <> Char8.unpack response) ("\"ok\":true" `ByteString.isInfixOf` response)
    started <- startedRecord records
    (field "bind" started, field "port" started) @?= (Aeson.String "127.0.0.1", Aeson.toJSON port)
    accepts <- tcpAccepts port
    assertBool "the TCP port listens too" accepts

{- | With @--no-tcp@ the server answers on the socket (the chat page
included), applies the origin check there, and leaves @--port@ closed.
-}
noTcpTest :: Assertion
noTcpTest = withSocketServer (\o -> o{soNoTcp = True, soNoUI = False, soCorsOrigins = ["https://agents.example"]}) $ \port sockPath records -> do
    let get path headers = httpOverUnixSocket sockPath (rawGet path headers)
        answers what status response =
            assertBool (what <> ": expected " <> Char8.unpack status <> ", got: " <> Char8.unpack (ByteString.take 200 response)) (("HTTP/1.1 " <> status) `ByteString.isPrefixOf` response)
    get "/healthz" [] >>= answers "/healthz" "200"
    get "/" [] >>= answers "the chat page" "200"
    get "/v1/agents" [] >>= answers "without an Origin" "200"
    get "/v1/agents" ["Origin: https://agents.example"] >>= answers "a --cors-origin" "200"
    get "/v1/agents" ["Origin: https://evil.example"] >>= answers "another origin" "403"
    document <- get "/openapi.json" []
    answers "/openapi.json" "200" document
    assertBool "the document names no TCP address" (not (("127.0.0.1:" <> Char8.pack (show port)) `ByteString.isInfixOf` document))
    started <- startedRecord records
    (field "bind" started, field "port" started, field "socket" started) @?= (Aeson.Null, Aeson.Null, Aeson.toJSON sockPath)
    accepts <- tcpAccepts port
    assertBool "nothing listens on --port" (not accepts)

-- | The startup check runs before any file is touched, so bogus paths are fine.
noTcpStartupTest :: Assertion
noTcpStartupTest = withSystemTempDirectory "agents-server-no-tcp" $ \dir -> do
    let db = dir </> "agents.db"
    result <- try (runServer (socketServerOptions dir 0){soSocket = Nothing, soNoTcp = True} silentLogger)
    case result of
        Left (e :: IOException) -> assertBool ("names both flags, got " <> show e) (all (`List.isInfixOf` show e) ["--no-tcp", "--socket"])
        Right () -> assertFailure "expected --no-tcp without --socket to be refused at startup"
    doesFileExist db >>= (@?= False)

noTcpFlagTest :: Assertion
noTcpFlagTest = do
    let parsed args = case Options.execParserPure Options.defaultPrefs (Options.info agentsServerOptions mempty) (["--agent-file", "agent.json"] <> args) of
            Options.Success (opts, _) -> pure (soNoTcp opts, soSocket opts)
            _ -> assertFailure ("agents-server refused " <> show args)
    parsed [] >>= (@?= (False, Nothing))
    parsed ["--socket", "a.sock"] >>= (@?= (False, Just "a.sock"))
    parsed ["--socket", "a.sock", "--no-tcp"] >>= (@?= (True, Just "a.sock"))

-- | Options for a server on @agents-server.sock@ and the given port, its files in the directory.
socketServerOptions :: FilePath -> Int -> ServerOptions
socketServerOptions dir port =
    ServerOptions
        { soAgentFiles = [dir </> "agent.json"]
        , soCurrentAgentFiles = pure [dir </> "agent.json"]
        , soApiKeysFile = Just (dir </> "keys.json")
        , soDatabase = dir </> "agents.db"
        , soBind = "127.0.0.1"
        , soPort = port
        , soLiveSessionTtl = 900
        , soShutdownGrace = 1
        , soAuthTokens = Nothing
        , soStreamTokens = False
        , soAdminOwners = []
        , soNoUI = True
        , soCorsOrigins = []
        , soSocket = Just (dir </> "agents-server.sock")
        , soNoTcp = False
        , soAcme = noAcmeFlags
        , soOwnerApiKeys = []
        , soIsolateTools = Nothing
        , soSessionSandbox = Nothing
        , soLegacySessionDirs = []
        , soSessionValues = Nothing
        , soSessionBudgetUrl = Nothing
        , soProcessParams = mempty
        , soTemplateLibraries = standardLibraries
        }

{- | Run a server with 'socketServerOptions', adjusted, on a free port. The
action gets the port, the socket's path and the log so far, once the server
has reported its start. Checks that the socket is gone after the stop.
-}
withSocketServer :: (ServerOptions -> ServerOptions) -> (Int -> FilePath -> IO [Aeson.Value] -> Assertion) -> Assertion
withSocketServer adjust action = withSystemTempDirectory "agents-server-socket" $ \dir -> do
    LByteString.writeFile (dir </> "agent.json") $
        Aeson.encode $
            Aeson.object
                [ "tag" .= ("OpenAIAgentDescription" :: Text)
                , "contents"
                    .= Aeson.object
                        [ "slug" .= ("server-test" :: Text)
                        , "apiKeyId" .= ("none" :: Text)
                        , "flavor" .= ("OpenAIv1" :: Text)
                        , "modelUrl" .= ("http://127.0.0.1:1" :: Text)
                        , "modelName" .= ("mock" :: Text)
                        , "announce" .= ("a test agent" :: Text)
                        , "systemPrompt" .= ["You are a test" :: Text]
                        , "builtinToolboxes" .= ([] :: [Text])
                        , "mcpServers" .= ([] :: [Text])
                        ]
                ]
    writeFile (dir </> "keys.json") "{\"keys\": [{\"id\": \"none\", \"value\": \"unused\"}]}"
    port <- getFreePort
    logged <- newIORef []
    (logOut, logIn) <- createPipe
    logger <- newHandleLogger logIn
    let sockPath = dir </> "agents-server.sock"
        records = readIORef logged
        collect = do
            line <- Char8.hGetLine logOut
            forM_ (Aeson.decodeStrict line) $ \record -> modifyIORef' logged (<> [record])
            collect
    Async.withAsync collect $ \_ ->
        Async.withAsync (runServer (adjust (socketServerOptions dir port)) logger) $ \server -> do
            let ready = do
                    done <- Async.poll server
                    forM_ done $ \r -> assertFailure ("the server stopped early: " <> show r)
                    found <- any ((== "server.started") . field "kind") <$> records
                    unless found (threadDelay 20_000 >> ready)
            timeout 5_000_000 ready >>= maybe (assertFailure "the server did not report its start in time") pure
            action port sockPath records
    waitForFileGone sockPath

startedRecord :: IO [Aeson.Value] -> IO Aeson.Value
startedRecord records =
    filter ((== "server.started") . field "kind") <$> records >>= \case
        [record] -> pure record
        other -> assertFailure ("expected one server.started record, got " <> show other)

-- | Whether something accepts connections on this loopback port.
tcpAccepts :: Int -> IO Bool
tcpAccepts port = do
    sock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    result <- try (NS.connect sock (NS.SockAddrInet (fromIntegral port) (NS.tupleToHostAddress (127, 0, 0, 1))))
    NS.close sock
    pure (either (\(_ :: IOException) -> False) (const True) result)

rawGet :: ByteString.ByteString -> [ByteString.ByteString] -> ByteString.ByteString
rawGet path headers =
    ByteString.concat (map (<> "\r\n") (["GET " <> path <> " HTTP/1.1", "Host: localhost", "Connection: close"] <> headers <> [""]))

-- | A free TCP port on loopback, picked by asking the kernel for one (a
-- small, accepted race: nothing stops another process taking it before
-- 'runServer' binds).
getFreePort :: IO Int
getFreePort = do
    sock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    NS.bind sock (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
    addr <- NS.getSocketName sock
    NS.close sock
    case addr of
        NS.SockAddrInet p _ -> pure (fromIntegral p)
        other -> assertFailure ("expected an IPv4 address, got: " <> show other) >> pure 0

waitForFileGone :: FilePath -> IO ()
waitForFileGone path = do
    got <- timeout 5_000_000 poll
    case got of
        Just () -> pure ()
        Nothing -> assertFailure ("expected " <> path <> " to be removed on shutdown")
  where
    poll = do
        exists <- doesFileExist path
        if exists then threadDelay 20_000 >> poll else pure ()

-- | A minimal HTTP/1.1 request over a Unix domain socket: sends the raw
-- request bytes, then reads until the peer closes the connection (the
-- request above sends @Connection: close@).
httpOverUnixSocket :: FilePath -> ByteString.ByteString -> IO ByteString.ByteString
httpOverUnixSocket path rawRequest = do
    sock <- NS.socket NS.AF_UNIX NS.Stream NS.defaultProtocol
    NS.connect sock (NS.SockAddrUnix path)
    NSB.sendAll sock rawRequest
    chunks <- readAll sock
    NS.close sock
    pure (ByteString.concat chunks)
  where
    readAll sock = do
        chunk <- NSB.recv sock 4096
        if ByteString.null chunk
            then pure []
            else (chunk :) <$> readAll sock
