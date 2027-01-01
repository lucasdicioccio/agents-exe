{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | @modelTimeoutSeconds@ of an agent file, and the cause of a failed run
("System.Agents.FailureCause"): the setting, what the limit covers against
servers that stay silent, and what the runner stores and says.
-}
module ModelTimeoutTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, SomeException, bracket, finally, toException, try)
import Control.Monad (forever, void)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID.V4 as UUID
import Database.SQLite.Simple (execute_, open)
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket (recv, sendAll)
import qualified Network.Wai.Handler.Warp as Warp
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import BudgetTests (Fixture (..), baseCfg, fixture, holdsOf)
import Prod.Tracer (silent)
import RunnerTests (expectRight, message, testHost)
import System.Agents.AgentFactory (AgentDeps (..))
import System.Agents.Base (Agent (..), AgentDescription (..))
import System.Agents.Budget.Run (BudgetSetting (..), setBudgetSetting)
import System.Agents.FailureCause
import System.Agents.FileLoader.Template (defaultTemplateEnv, evalAgentTemplate, renderTemplateError)
import System.Agents.Host (Host (..))
import System.Agents.Host.Runner
import qualified System.Agents.HttpClient as HttpClient
import System.Agents.HttpClient.Failure (HttpFailed (..), HttpFailedAt (..))
import qualified System.Agents.LLMs.OpenAIStream as Stream
import qualified Network.HTTP.Client as Http
import System.Agents.Protocol (Event (..), EventBody (..), RunMode (..))
import System.Agents.Session.Types hiding (SessionProgress (..))
import System.Agents.SessionStore

tests :: TestTree
tests =
    testGroup
        "The time limit of a model call and the cause of a failed run"
        [ settingTests
        , limitTests
        , codeTests
        , storeTests
        , runnerTests
        ]

-------------------------------------------------------------------------------
-- The setting
-------------------------------------------------------------------------------

parseAgent :: String -> Either String Agent
parseAgent extra =
    Aeson.eitherDecode . LBS8.pack $
        "{\"slug\":\"a\",\"apiKeyId\":\"\",\"flavor\":\"openai\",\"modelUrl\":\"http://m\",\"modelName\":\"m\",\"announce\":\"a\",\"systemPrompt\":[]" <> extra <> "}"

settingTests :: TestTree
settingTests =
    testGroup
        "agent file"
        [ testCase "a number of seconds, kept as written; absent is absent" $ do
            (modelTimeoutSeconds <$> parseAgent ",\"modelTimeoutSeconds\":1800") @?= Right (Just 1800)
            (modelTimeoutSeconds <$> parseAgent ",\"modelTimeoutSeconds\":1") @?= Right (Just 1)
            (modelTimeoutSeconds <$> parseAgent ",\"modelTimeoutSeconds\":86400") @?= Right (Just 86400)
            agent <- either assertFailure pure (parseAgent "")
            agent.modelTimeoutSeconds @?= Nothing
            assertBool "not written" (not ("modelTimeoutSeconds" `isInfixOf` LBS8.unpack (Aeson.encode agent)))
        , testCase "zero, negative and absurd values are refused, and the message says what is allowed" $
            mapM_ refusesValue ["0", "-5", "86401", "600000000"]
        , testCase "what is no whole number is refused" $
            mapM_ (\v -> either (const (pure ())) (const (assertFailure v)) (parseAgent (",\"modelTimeoutSeconds\":" <> v))) ["1.5", "\"60\"", "1e400"]
        , testCase "a template's agent sets it like a file's" $ do
            let source = Text.unlines ["@a=import(\"agents\", {}).vals", "$a.agent({slug: \"t\", apiKeyId: \"\", flavor: \"openai\", modelUrl: \"http://m\", modelName: \"m\", announce: \"a\", systemPrompt: [], modelTimeoutSeconds: 45})"]
            case evalAgentTemplate defaultTemplateEnv source of
                Right (_, AgentDescription agent) -> agent.modelTimeoutSeconds @?= Just 45
                Left err -> assertFailure (renderTemplateError err)
        , testCase "without the setting a model has 10 minutes, and a toolbox's runtime always" $ do
            plain <- HttpClient.newRuntimeWithin Nothing HttpClient.NoToken
            tools <- HttpClient.newRuntime HttpClient.NoToken
            short <- HttpClient.newRuntimeWithin (Just 7) HttpClient.NoToken
            map (.waitSeconds) [plain, tools, short] @?= [600, 600, 7]
        ]
  where
    refusesValue v = case parseAgent (",\"modelTimeoutSeconds\":" <> v) of
        Right _ -> assertFailure ("accepted " <> v)
        Left err -> assertBool err ("modelTimeoutSeconds must be from 1 to 86400" `isInfixOf` err)

-------------------------------------------------------------------------------
-- Servers
-------------------------------------------------------------------------------

{- | A server that writes the given pieces, each after a wait in
microseconds, and then keeps the connection open. Says when the client has
closed it.
-}
playing :: [(Int, ByteString)] -> (Int -> MVar () -> IO a) -> IO a
playing pieces act = bracket Warp.openFreePort (Socket.close . snd) $ \(port, socket) -> do
    Socket.listen socket 5
    closed <- newEmptyMVar
    let serve c = do
            void (Socket.recv c 65536)
            mapM_ (\(wait, bytes) -> threadDelay wait >> Socket.sendAll c bytes) pieces
            untilClosed c
        untilClosed c = Socket.recv c 65536 >>= \b -> if ByteString.null b then pure () else untilClosed c
    withAsync (forever (Socket.accept socket >>= \(c, _) -> void (try (serve c) :: IO (Either IOException ())) >> void (tryPutMVar closed ()) >> Socket.close c)) $ \_ ->
        act port closed

okHead, streamHead, streamEnd :: ByteString
okHead = "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: " <> Char8.pack (show (ByteString.length okBody)) <> "\r\n\r\n"
streamHead = "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n"
streamEnd = "data: [DONE]\n\n"

okBody :: ByteString
okBody = "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"fine\"}}]}"

delta :: ByteString -> ByteString
delta t = "data: {\"id\":\"x\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"" <> t <> "\"}}]}\n\n"

localUrl :: Int -> Text
localUrl port = "http://127.0.0.1:" <> Text.pack (show port)

-- | How long an action took, in seconds.
timed :: IO a -> IO (a, Double)
timed act = do
    start <- getMonotonicTime
    a <- act
    end <- getMonotonicTime
    pure (a, end - start)

-------------------------------------------------------------------------------
-- What the limit covers
-------------------------------------------------------------------------------

limitTests :: TestTree
limitTests =
    testGroup
        "the limit"
        [ testCase "not streamed: no answer at all; the connection is closed" $
            playing [] $ \port closed -> do
                (r, took) <- timed (whole (Just 1) port)
                r @?= Left (NoAnswerInTime, "127.0.0.1:" <> tshow port <> " did not answer in time")
                assertBool (show took) (took >= 0.9 && took < 3)
                isClosed closed
        , testCase "not streamed: the headers come and the body does not" $
            playing [(0, okHead)] $ \port closed -> do
                whole (Just 1) port >>= (@?= Left (NoAnswerInTime, "127.0.0.1:" <> tshow port <> " did not answer in time"))
                isClosed closed
        , testCase "not streamed: the limit is on the whole answer, however it drips" $
            playing ((0, okHead) : [(300_000, ByteString.singleton b) | b <- ByteString.unpack okBody]) $ \port closed -> do
                (r, took) <- timed (whole (Just 1) port)
                fmap (const ()) r @?= Left (NoAnswerInTime, "127.0.0.1:" <> tshow port <> " did not answer in time")
                assertBool (show took) (took < 3)
                isClosed closed
        , testCase "not streamed: an answer within the limit is whole" $
            playing [(200_000, okHead), (200_000, okBody)] $ \port _ ->
                whole (Just 2) port >>= (@?= Right okBody)
        , testCase "streamed: the headers come and no first piece does" $
            playing [(600_000, streamHead)] $ \port closed -> do
                (r, took) <- timed (streamed (Just 1) port)
                r @?= (Left (NoAnswerInTime, "127.0.0.1:" <> tshow port <> " did not answer in time"), [])
                -- one limit for both, not one each
                assertBool (show took) (took < 1.5)
                isClosed closed
        , testCase "streamed: it stops halfway; what came was passed on" $
            playing [(0, streamHead), (0, delta "fi")] $ \port closed -> do
                streamed (Just 1) port >>= (@?= (Left (NoAnswerInTime, "127.0.0.1:" <> tshow port <> " stopped in the middle of its answer"), ["fi"]))
                isClosed closed
        , testCase "streamed: slow but alive, for longer than the limit, is not cut" $
            playing ([(0, streamHead)] <> replicate 5 (400_000, delta "a") <> [(400_000, streamEnd)]) $ \port _ -> do
                ((r, texts), took) <- timed (streamed (Just 1) port)
                either (assertFailure . show) pure r
                texts @?= replicate 5 "a"
                assertBool (show took) (took > 2)
        , testCase "streamed: a reader that takes its time is not the server's silence" $
            playing [(0, streamHead <> delta "a"), (100_000, delta "b" <> streamEnd)] $ \port _ -> do
                rt <- HttpClient.newRuntimeWithin (Just 1) HttpClient.NoToken
                r <- try (HttpClient.postStream rt silent (localUrl port) (Just Aeson.Null) (Stream.readChatCompletionStream (const (threadDelay 1_200_000)) . Http.brRead))
                either (\(e :: HttpFailed) -> assertFailure (show e)) (const (pure ())) r
        , testCase "without the setting, a silence after the headers is not cut, as before" $
            playing [(0, streamHead), (0, delta "fi")] $ \port _ ->
                timeout 1_500_000 (streamed Nothing port) >>= assertBool "cut" . not . isJust
        ]
  where
    isClosed closed = timeout 2_000_000 (takeMVar closed) >>= assertBool "the connection is still open" . isJust
    whole limit port = do
        rt <- HttpClient.newRuntimeWithin limit HttpClient.NoToken
        try (rt.post silent (localUrl port) (Just Aeson.Null)) >>= \case
            Left (HttpFailed at why) -> pure (Left (at, why))
            Right (Right rsp) -> pure (Right (LBS8.toStrict (Http.responseBody rsp)))
            Right (Left err) -> assertFailure (show err)
    streamed limit port = do
        rt <- HttpClient.newRuntimeWithin limit HttpClient.NoToken
        seen <- newIORef []
        r <- try (HttpClient.postStream rt silent (localUrl port) (Just Aeson.Null) (Stream.readChatCompletionStream (\t -> modifyIORef' seen (t :)) . Http.brRead))
        texts <- reverse <$> readIORef seen
        pure (either (\(HttpFailed at why) -> Left (at, why)) (const (Right ())) r, texts)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- The codes
-------------------------------------------------------------------------------

codeTests :: TestTree
codeTests =
    testGroup
        "codes"
        [ testCase "the list, as clients rely on it" $
            map failureCodeText allFailureCodes
                @?= ["llm_connection", "llm_timeout", "llm_context_overflow", "llm_http_status", "llm_bad_response", "llm_error", "narrowing_lost", "model_address_mismatch", "conflict", "tool_error", "budget_refused", "cancelled", "other"]
        , testCase "each is read back, each says something, and an unknown one is other" $ do
            map (parseFailureCode . failureCodeText) allFailureCodes @?= allFailureCodes
            length (nub (map failureCodeMeaning allFailureCodes)) @?= length allFailureCodes
            parseFailureCode "llm_moon_phase" @?= OtherCause
        , testCase "what a provider's error quotes does not decide" $ do
            (causeOfText "user error (LLM API call failed: HTTP error: 502 Bad Gateway: upstream did not answer in time)").fcCode @?= LlmHttpStatus
            (causeOfText "user error (LLM API call failed: HTTP error: 500: could not reach backend)").fcCode @?= LlmHttpStatus
        , testCase "a model's failure has its cause whatever its text" $
            causeOfException (toException (LlmCallFailed (FailureCause LlmTimeout (Just 5)) "gone")) @?= FailureCause LlmTimeout (Just 5)
        ]

-------------------------------------------------------------------------------
-- Stored
-------------------------------------------------------------------------------

storeTests :: TestTree
storeTests =
    testGroup
        "SQLite"
        [ testCase "a database from before has no causes, and takes them" $ do
            conn <- open ":memory:"
            old <- mkSqliteSessionStore conn
            (sid, sess) <- someSession
            _ <- expectRight =<< old.sbCompareAndStore (freshSessionMeta' sid){smStatus = StatusFailed, smStatusDetail = Just "why"} sess
            execute_ conn "ALTER TABLE sessions DROP COLUMN cause"
            execute_ conn "DELETE FROM schema_migrations WHERE component = 'sessions' AND version = 10"
            backend <- mkSqliteSessionStore conn
            Just (_, before) <- backend.sbLoadMeta sid
            (before.smStatus, before.smStatusDetail, before.smCause) @?= (StatusFailed, Just "why", Nothing)
            _ <- expectRight =<< backend.sbCompareAndStore before{smCause = Just timedOut} sess
            Just (_, after) <- backend.sbLoadMeta sid
            after.smCause @?= Just timedOut
        , testCase "an older server's write on a newer database leaves no stale cause" $ do
            conn <- open ":memory:"
            backend <- mkSqliteSessionStore conn
            (sid, sess) <- someSession
            _ <- expectRight =<< backend.sbCompareAndStore (freshSessionMeta' sid){smStatus = StatusFailed, smStatusDetail = Just "why", smCause = Just timedOut} sess
            -- it does not know the column
            execute_ conn "UPDATE sessions SET status_detail = 'another', version = version + 1"
            Just (_, meta) <- backend.sbLoadMeta sid
            (meta.smStatusDetail, meta.smCause) @?= (Just "another", Nothing)
        , testCase "a rename keeps it; the JSON has it, and is read back" $ do
            conn <- open ":memory:"
            backend <- mkSqliteSessionStore conn
            (sid, sess) <- someSession
            _ <- expectRight =<< backend.sbCompareAndStore (freshSessionMeta' sid){smStatus = StatusFailed, smCause = Just timedOut} sess
            _ <- backend.sbRename sid (Just "named")
            [meta] <- backend.sbQuery allSessionsQuery
            meta.smCause @?= Just timedOut
            fmap (\(m :: SessionMeta) -> m.smCause) (Aeson.decode (Aeson.encode meta)) @?= Just (Just timedOut)
        ]
  where
    timedOut = FailureCause LlmTimeout (Just 30)
    freshSessionMeta' sid = freshSessionMeta sid (read "2027-01-01 00:00:00 UTC")
    someSession = do
        sid <- SessionId <$> UUID.nextRandom
        sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
        pure (sid, sess)

-------------------------------------------------------------------------------
-- The runner
-------------------------------------------------------------------------------

-- | A host whose agents call their model over HTTP.
realHost :: Bool -> String -> Int -> IO Host
realHost streaming extra port = do
    node <- testNode ("{\"modelUrl\": \"" <> Text.unpack (localUrl port) <> "\"" <> extra <> "}")
    host <- testHost [node] (\_ _ -> fail "not asked")
    pure host{hostDeps = host.hostDeps{adCompletion = Nothing}, hostStreamTokens = streaming}

runnerTests :: TestTree
runnerTests =
    testGroup
        "runner"
        [ testCase "a model that stays silent: the cause and the limit in the session and the event; the hold is given back; a good run clears it" $ do
            mode <- newIORef False
            fx <- fixture 5000 baseCfg False
            setBudgetSetting (BudgetOn fx.fxEnv)
            flip finally (setBudgetSetting BudgetOff) $
                switching mode $ \port -> do
                    host <- realHost False (",\"modelTimeoutSeconds\": 1, \"budget\": {\"mode\": \"reserve\", \"report\": {\"turns\": \"tokens\"}, \"run\": {\"hold\": {\"tokens\": 1000}}}") port
                    withSessionRunner host $ \runner -> do
                        next <- subscribe runner AllSessions Nothing >>= either (const (assertFailure "no subscription")) pure
                        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
                        let sid = meta.smSessionId
                        (failed, _) <- expectRight =<< awaitRun runner sid 10
                        (failed.smStatus, failed.smCause) @?= (StatusFailed, Just (FailureCause LlmTimeout (Just 1)))
                        failed.smStatusDetail @?= Just ("127.0.0.1:" <> tshow port <> " did not answer in time")
                        said <- failedEvent next
                        said @?= (failed.smStatusDetail, failed.smCause)
                        eventually (holdsOf fx) 0
                        writeIORef mode True
                        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
                        (good, _) <- expectRight =<< awaitRun runner sid 10
                        (good.smStatus, good.smStatusDetail, good.smCause) @?= (StatusIdle, Nothing, Nothing)
                        eventually (holdsOf fx) 0
        , testCase "a stream that stops halfway" $
            playing [(0, streamHead), (0, delta "fi")] $ \port _ ->
                causeOfRun True ",\"modelTimeoutSeconds\": 1" port >>= (@?= (StatusFailed, Just (FailureCause LlmTimeout (Just 1))))
        , testCase "an HTTP error, an answer that is none, a server that is not there" $ do
            playing [(0, "HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n")] $ \port _ ->
                causeOfRun False "" port >>= (@?= (StatusFailed, Just (failureCause LlmHttpStatus)))
            playing [(0, "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}")] $ \port _ ->
                causeOfRun False "" port >>= (@?= (StatusFailed, Just (failureCause LlmBadResponse)))
            (port, socket) <- Warp.openFreePort
            Socket.close socket
            causeOfRun False "" port >>= (@?= (StatusFailed, Just (failureCause LlmConnection)))
        , testCase "cancel works while the model is silent, and leaves no cause" $
            playing [] $ \port closed -> do
                host <- realHost False ",\"modelTimeoutSeconds\": 30" port
                withSessionRunner host $ \runner -> do
                    meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
                    threadDelay 200_000
                    (_, took) <- timed (cancelRun runner meta.smSessionId)
                    assertBool (show took) (took < 5)
                    (after, _) <- expectRight =<< awaitRun runner meta.smSessionId 5
                    (after.smStatus, after.smCause) @?= (StatusReady, Nothing)
                    timeout 2_000_000 (takeMVar closed) >>= assertBool "still connected" . isJust
        ]
  where
    causeOfRun streaming extra port = do
        host <- realHost streaming extra port
        withSessionRunner host $ \runner -> do
            meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
            (after, _) <- expectRight =<< awaitRun runner meta.smSessionId 10
            pure (after.smStatus, after.smCause)
    failedEvent :: IO Event -> IO (Maybe Text, Maybe FailureCause)
    failedEvent next = do
        ev <- timeout 2_000_000 next >>= maybe (assertFailure "no session.failed") pure
        case ev.evBody of
            SessionFailed why cause -> pure (Just why, cause)
            _ -> failedEvent next
    eventually look wanted = go (100 :: Int)
      where
        go n = look >>= \v -> if v == wanted || n == 0 then v @?= wanted else threadDelay 20_000 >> go (n - 1)

-- | A model that says nothing until the switch is on, then answers.
switching :: IORef Bool -> (Int -> IO a) -> IO a
switching on act = bracket Warp.openFreePort (Socket.close . snd) $ \(port, socket) -> do
    Socket.listen socket 5
    withAsync (forever (Socket.accept socket >>= \(c, _) -> do
        void (Socket.recv c 65536)
        answers <- readIORef on
        if answers then Socket.sendAll c (okHead <> okBody) else void (Socket.recv c 65536)
        Socket.close c)) $ \_ -> act port
