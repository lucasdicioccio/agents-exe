{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A user message that a run accepted and did not read: it came after the
run's last receive point, while the model was writing its last answer. It
starts the next run, once, unless the message asked for none.

The same between two processes is in "RunnerCoordinationTests".
-}
module MessageAfterAnswerTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, readTVarIO, writeTVar)
import Control.Exception (throwIO)
import Control.Monad (forM, forM_, void, when)
import qualified Data.Aeson as Aeson
import Data.Dynamic (toDyn)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import RunnerTests (currentSession, deferAll, expectRight, gatedTool, message, onceThen, remoteCall, testHost, waitUntil)
import System.Agents.AgentFactory (Completion)
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (Event (..), EventBody (..), NewMessage (..), RunMode (..))
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Mailbox (Mailbox (..), newDurableMailbox, noNarrowing)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.Tools.Params.Types (ParameterDecl (..), ParamScope (..))

tests :: TestTree
tests =
    testGroup
        "A message posted while the last answer is written"
        [ testCase "starts the next run, which answers it" answeredTest
        , testCase "two of them are answered by one run" twoTest
        , testCase "a wait for the run ends when the message is answered too" waitTest
        , testCase "the events are those of a second run" eventsTest
        , testCase "an interrupt message is answered as well" interruptTest
        , testCase "run none starts nothing; the next message's run reads it" runNoneTest
        , testCase "run step starts nothing" runStepTest
        , testCase "a step run that ends starts nothing" stepRunTest
        , testCase "a user's mail starts nothing" userMailTest
        , testCase "the next run fails: it is not started again" nextRunFailsTest
        , testCase "the run fails: nothing starts, and resume reads the message" runFailsTest
        , testCase "a cancelled session stays so" cancelledTest
        , testCase "a paused session stays so" pausedTest
        , testCase "a session asked to stop after the message stays so" stopRunTest
        , testCase "a message posted after a request to stop starts its run" afterStopTest
        , testCase "a run that a limit stops starts none" limitTest
        , testCase "a session that waits for a tool's answer stays so, and reads it with the answer" deferredTest
        , testCase "the message's parameters go to the run it starts" paramsTest
        , testCase "without a required parameter it starts nothing, and the session says why" missingParamsTest
        , testCase "a helper called for its answer gives that answer, then reads the message" returnHelperTest
        , testCase "a restart after the answer was stored: the message starts a run" restartTest
        , testCase "a restart leaves mail alone that starts nothing" restartQuietTest
        , testCase "posted around the end of a run, each message is answered once" raceTest
        ]

-------------------------------------------------------------------------------
-- The model
-------------------------------------------------------------------------------

{- | A model that says what it was asked, holding each answer until the test
releases it.
-}
data Model = Model
    { mdAsked :: MVar Text
    -- ^ The last user text of each completion, as it is asked.
    , mdRelease :: MVar ()
    , mdCount :: IORef Int
    }

newModel :: IO Model
newModel = Model <$> newEmptyMVar <*> newEmptyMVar <*> newIORef 0

model :: Model -> Completion
model md completion = do
    _ <- atomicModifyIORef' md.mdCount (\n -> (n + 1, ()))
    putMVar md.mdAsked (asked completion)
    takeMVar md.mdRelease
    said ("answer to: " <> asked completion)

said :: Text -> IO (LlmResponse, [LlmToolCall])
said text = pure (LlmResponse (Just text) Nothing Aeson.Null Nothing, [])

asked :: LlmCompletion -> Text
asked completion = maybe "" (.queryText) completion.completeQuery

-- | A session whose first answer is being written.
withAnswering :: (Model -> SessionRunner -> SessionId -> IO a) -> IO a
withAnswering = withAnsweringBy "{}" (const (pure ()))

withAnsweringBy :: String -> (OSAgentNode -> IO ()) -> (Model -> SessionRunner -> SessionId -> IO a) -> IO a
withAnsweringBy config prepare k = do
    md <- newModel
    node <- testNode config
    prepare node
    host <- testHost [node] (const (model md))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        takeMVar md.mdAsked >>= (@?= "hello")
        k md runner meta.smSessionId

post :: SessionRunner -> SessionId -> Text -> Maybe RunMode -> IO ()
post runner sid text mode = do
    meta <- expectRight =<< postMessage runner sid (message text) mode Map.empty
    meta.smStatus @?= StatusRunning

completions :: Model -> IO Int
completions md = readIORef md.mdCount

unreadMail :: SessionRunner -> SessionId -> IO [Text]
unreadMail runner sid = do
    mail <- expectRight =<< listMail runner sid True
    pure [q.queryText | UserMessage q <- map (.envBody) mail]

-- | The model's answers, oldest first.
answers :: Session -> [Text]
answers sess = reverse [t | LlmTurn llm _ <- sess.turns, Just t <- [llm.llmResponse.responseText]]

statusOf :: SessionRunner -> SessionId -> IO SessionStatus
statusOf runner sid = maybe (assertFailure "session missing") (pure . (.smStatus) . snd) =<< getSession runner sid

-- | Wait for the run to end, and a little more: nothing may start after it.
settled :: SessionRunner -> SessionId -> IO SessionStatus
settled runner sid = do
    waitUntil $ not . snd <$> (expectRight =<< awaitRun runner sid 1)
    threadDelay 100_000
    (meta, active) <- expectRight =<< awaitRun runner sid 0
    active @?= False
    pure meta.smStatus

-- | That the run that was going ended, and no other came.
startsNothing :: Model -> SessionRunner -> SessionId -> [Text] -> Assertion
startsNothing md runner sid left = do
    settled runner sid >>= (@?= StatusIdle)
    completions md >>= (@?= 1)
    unreadMail runner sid >>= (@?= left)

-- | The next completion is asked, about all of these.
askedAbout :: Model -> [Text] -> Assertion
askedAbout md texts = do
    text <- takeMVar md.mdAsked
    forM_ texts $ \t -> assertBool (show t <> " in " <> show text) (Text.count t text == 1)

release :: Model -> IO ()
release md = putMVar md.mdRelease ()

-------------------------------------------------------------------------------
-- What starts
-------------------------------------------------------------------------------

answeredTest :: Assertion
answeredTest = withAnswering $ \md runner sid -> do
    post runner sid "one more thing" (Just UntilBlocked)
    release md
    askedAbout md ["one more thing"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    unreadMail runner sid >>= (@?= [])
    completions md >>= (@?= 2)
    sess <- currentSession runner sid
    length (answers sess) @?= 2
    assertBool (show (answers sess)) ("one more thing" `Text.isInfixOf` last (answers sess))

twoTest :: Assertion
twoTest = withAnswering $ \md runner sid -> do
    post runner sid "first addition" (Just UntilBlocked)
    post runner sid "second addition" (Just UntilBlocked)
    release md
    askedAbout md ["first addition", "second addition"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    completions md >>= (@?= 2)

waitTest :: Assertion
waitTest = withAnswering $ \md runner sid -> do
    post runner sid "one more thing" (Just UntilBlocked)
    release md
    release md
    _ <- takeMVar md.mdAsked
    (meta, active) <- expectRight =<< awaitRun runner sid 5
    (meta.smStatus, active) @?= (StatusIdle, False)
    completions md >>= (@?= 2)

eventsTest :: Assertion
eventsTest = withAnswering $ \md runner sid -> do
    next <- subscribeSession runner sid
    post runner sid "one more thing" (Just UntilBlocked)
    release md
    askedAbout md ["one more thing"]
    release md
    let upTo :: Int -> [Text] -> IO [Text]
        upTo 0 acc = pure (reverse acc)
        upTo n acc =
            next >>= \ev -> case ev.evBody of
                RunStarted UntilBlocked -> upTo n ("started" : acc)
                RunStopped StatusIdle -> upTo (n - 1) ("stopped" : acc)
                _ -> upTo n acc
    upTo 2 [] >>= (@?= ["stopped", "started", "stopped"])

interruptTest :: Assertion
interruptTest = withAnswering $ \md runner sid -> do
    _ <- expectRight =<< postMessage runner sid (NewMessage "do this instead" [] True) (Just UntilBlocked) Map.empty
    release md
    askedAbout md ["do this instead"]
    release md
    settled runner sid >>= (@?= StatusIdle)

-------------------------------------------------------------------------------
-- What doesn't
-------------------------------------------------------------------------------

runNoneTest :: Assertion
runNoneTest = withAnswering $ \md runner sid -> do
    post runner sid "for later" Nothing
    release md
    startsNothing md runner sid ["for later"]
    _ <- expectRight =<< postMessage runner sid (message "now") (Just UntilBlocked) Map.empty
    askedAbout md ["for later", "now"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    completions md >>= (@?= 2)

runStepTest :: Assertion
runStepTest = withAnswering $ \md runner sid -> do
    post runner sid "one step" (Just StepOnce)
    release md
    startsNothing md runner sid ["one step"]

stepRunTest :: Assertion
stepRunTest = do
    md <- newModel
    node <- testNode "{}"
    host <- testHost [node] (const (model md))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- takeMVar md.mdAsked
        post runner sid "one more thing" (Just UntilBlocked)
        release md
        _ <- settled runner sid
        completions md >>= (@?= 1)
        unreadMail runner sid >>= (@?= ["one more thing"])

userMailTest :: Assertion
userMailTest = withAnswering $ \md runner sid -> do
    _ <- expectRight =<< sendMail runner sid (Just "alice") Normal (UserMessage (UserQuery "by mail" []))
    release md
    startsNothing md runner sid ["by mail"]

nextRunFailsTest :: Assertion
nextRunFailsTest = do
    md <- newModel
    node <- testNode "{}"
    count <- newIORef (0 :: Int)
    host <- testHost [node] $ \_ completion -> do
        n <- atomicModifyIORef' count (\c -> (c + 1, c + 1))
        if n == 2 then throwIO (userError "the model is down") else model md completion
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- takeMVar md.mdAsked
        post runner sid "one more thing" (Just UntilBlocked)
        release md
        waitUntil $ (== StatusFailed) <$> statusOf runner sid
        settled runner sid >>= (@?= StatusFailed)
        readIORef count >>= (@?= 2)
        -- It is part of the conversation: a resume asks about it again.
        unreadMail runner sid >>= (@?= [])
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        askedAbout md ["one more thing"]
        release md
        settled runner sid >>= (@?= StatusIdle)

runFailsTest :: Assertion
runFailsTest = do
    md <- newModel
    node <- testNode "{}"
    host <- testHost [node] $ \_ completion -> do
        r <- model md completion
        n <- completions md
        when (n == 1) $ throwIO (userError "the model is down")
        pure r
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        _ <- takeMVar md.mdAsked
        post runner sid "one more thing" (Just UntilBlocked)
        release md
        settled runner sid >>= (@?= StatusFailed)
        completions md >>= (@?= 1)
        unreadMail runner sid >>= (@?= ["one more thing"])
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        askedAbout md ["hello", "one more thing"]
        release md
        settled runner sid >>= (@?= StatusIdle)
        completions md >>= (@?= 2)

cancelledTest :: Assertion
cancelledTest = withAnswering $ \md runner sid -> do
    post runner sid "one more thing" (Just UntilBlocked)
    _ <- expectRight =<< cancelRun runner sid
    settled runner sid >>= (@?= StatusReady)
    completions md >>= (@?= 1)
    unreadMail runner sid >>= (@?= ["one more thing"])

pausedTest :: Assertion
pausedTest = withAnswering $ \md runner sid -> do
    post runner sid "one more thing" (Just UntilBlocked)
    _ <- expectRight =<< pauseSession runner sid
    release md
    settled runner sid >>= (@?= StatusPaused)
    completions md >>= (@?= 1)
    unreadMail runner sid >>= (@?= ["one more thing"])
    -- Paused once: the resumed run goes on, and reads the message.
    _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
    askedAbout md ["one more thing"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    unreadMail runner sid >>= (@?= [])

stopRunTest :: Assertion
stopRunTest = withAnswering $ \md runner sid -> do
    post runner sid "one more thing" (Just UntilBlocked)
    _ <- expectRight =<< sendMail runner sid Nothing Normal (Control StopRun)
    release md
    startsNothing md runner sid ["one more thing"]
    -- Stopped once: the next message's run reads both.
    _ <- expectRight =<< postMessage runner sid (message "go on") (Just UntilBlocked) Map.empty
    askedAbout md ["one more thing", "go on"]
    release md
    settled runner sid >>= (@?= StatusIdle)

-- | A message written after the request to stop is not stopped by it.
afterStopTest :: Assertion
afterStopTest = withAnswering $ \md runner sid -> do
    _ <- expectRight =<< sendMail runner sid Nothing Normal (Control StopRun)
    post runner sid "go on" (Just UntilBlocked)
    release md
    askedAbout md ["go on"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    completions md >>= (@?= 2)

-- | The run stops at a limit of its agent file: the message starts none that
-- would begin with a new count, and a resume answers it.
limitTest :: Assertion
limitTest = do
    md <- newModel
    node <- testNode "{\"runLimits\": {\"completions\": 1}}"
    complete <- onceThen [remoteCall "call_1"]
    entered <- newEmptyMVar
    gate <- newEmptyMVar
    host <- testHost [node] $ \_ completion -> do
        first <- tryPutMVar entered ()
        if first then takeMVar gate >> complete completion else model md completion
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        readMVar entered
        post runner sid "one more thing" (Just UntilBlocked)
        putMVar gate ()
        settled runner sid >>= (@?= StatusPaused)
        completions md >>= (@?= 0)
        _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
        askedAbout md ["one more thing"]
        release md
        settled runner sid >>= (@?= StatusIdle)

deferredTest :: Assertion
deferredTest = do
    md <- newModel
    node <- testNode deferAll
    complete <- onceThen [remoteCall "call_1"]
    entered <- newEmptyMVar
    gate <- newEmptyMVar
    host <- testHost [node] $ \_ completion -> do
        first <- tryPutMVar entered ()
        if first then takeMVar gate >> complete completion else model md completion
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        readMVar entered
        post runner sid "one more thing" (Just UntilBlocked)
        putMVar gate ()
        -- The message may come with the call's turn or stay unread: either way
        -- the session waits for the tool.
        settled runner sid >>= (@?= StatusWaitingExternal)
        completions md >>= (@?= 0)
        sess <- currentSession runner sid
        [token] <- pure [t | v <- pendingDeferredCalls sess, Just t <- [v.dcvToken]]
        _ <- expectRight =<< completeCall runner token (TextResponse "done") True Map.empty
        _ <- takeMVar md.mdAsked
        release md
        settled runner sid >>= (@?= StatusIdle)
        completions md >>= (@?= 1)
        unreadMail runner sid >>= (@?= [])

-------------------------------------------------------------------------------
-- Parameters, helpers
-------------------------------------------------------------------------------

paramsTest :: Assertion
paramsTest = withTicket $ \md runner sid -> do
    _ <- expectRight =<< postMessage runner sid (message "one more thing") (Just UntilBlocked) (ticket "T-2")
    release md
    askedAbout md ["one more thing"]
    release md
    settled runner sid >>= (@?= StatusIdle)
    Just (_, meta) <- getSession runner sid
    meta.smParams @?= ticket "T-2"

missingParamsTest :: Assertion
missingParamsTest = do
    md <- newModel
    node <- testNode needsTicket
    host <- testHost [node] (const (model md))
    sid <- leftAfterAnswer host True
    withSessionRunner host $ \runner -> do
        recoverOnStartup runner >>= (@?= [sid])
        waitUntil $ maybe False ((== Just "params_required: ticket") . (.smStatusDetail) . snd) <$> getSession runner sid
        settled runner sid >>= (@?= StatusIdle)
        completions md >>= (@?= 0)
        unreadMail runner sid >>= (@?= ["one more thing"])
        -- With its value, the next message's run reads both.
        _ <- expectRight =<< postMessage runner sid (message "again") (Just UntilBlocked) (ticket "T-3")
        askedAbout md ["one more thing", "again"]
        release md
        settled runner sid >>= (@?= StatusIdle)
        Just (_, meta) <- getSession runner sid
        meta.smStatusDetail @?= Nothing

needsTicket :: String
needsTicket = "{\"parameters\": [{\"name\": \"ticket\", \"scope\": \"session\", \"required\": true}]}"

ticket :: Text -> Map.Map Text Aeson.Value
ticket value = Map.fromList [("ticket", Aeson.String value)]

-- | The first answer is being written, of an agent with a required parameter.
withTicket :: (Model -> SessionRunner -> SessionId -> IO a) -> IO a
withTicket k = do
    md <- newModel
    node <- testNode needsTicket
    host <- testHost [node] (const (model md))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSessionAs runner Nothing "test-agent" (Just (message "hello")) (Just UntilBlocked) (ticket "T-1")
        _ <- takeMVar md.mdAsked
        k md runner meta.smSessionId

returnHelperTest :: Assertion
returnHelperTest = do
    md <- newModel
    node <- testNode "{}"
    host <- testHost [node] (const (model md))
    withSessionRunner host $ \runner -> do
        parent <- expectRight =<< createSession runner "test-agent" (message "parent") Nothing
        (child, wait) <- either (assertFailure . Text.unpack) pure =<< serverRunSubagent runner node parent.smSessionId "test-agent" noNarrowing{snNode = Just (toDyn node)} "the task"
        askedAbout md ["the task"]
        post runner child "thanks" (Just UntilBlocked)
        release md
        answer <- either (assertFailure . Text.unpack) pure =<< wait
        answer @?= "answer to: the task"
        askedAbout md ["thanks"]
        release md
        settled runner child >>= (@?= StatusIdle)

-------------------------------------------------------------------------------
-- Restarts, and the moment a run ends
-------------------------------------------------------------------------------

-- | A session whose process died between its last answer and the end of its run.
leftAfterAnswer :: Host -> Bool -> IO SessionId
leftAfterAnswer host startsRun = do
    sid <- newSessionId
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    now <- getCurrentTime
    let answer = LlmTurn (LlmTurnContent (LlmResponse (Just "hi") Nothing Aeson.Null Nothing) []) Nothing
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess{turns = answer : sess.turns}
    mb <- newDurableMailbox host.hostMail sid
    _ <- expectRight =<< mb.mbSend (Outgoing Nothing startsRun (FromUser Nothing) Normal 0 (UserMessage (UserQuery "one more thing" [])))
    pure sid

restartTest :: Assertion
restartTest = do
    md <- newModel
    node <- testNode "{}"
    host <- testHost [node] (const (model md))
    sid <- leftAfterAnswer host True
    withSessionRunner host $ \runner -> do
        recoverOnStartup runner >>= (@?= [sid])
        askedAbout md ["one more thing"]
        release md
        settled runner sid >>= (@?= StatusIdle)
        completions md >>= (@?= 1)

restartQuietTest :: Assertion
restartQuietTest = do
    md <- newModel
    node <- testNode "{}"
    host <- testHost [node] (const (model md))
    sid <- leftAfterAnswer host False
    withSessionRunner host $ \runner -> do
        recoverOnStartup runner >>= (@?= [sid])
        settled runner sid >>= (@?= StatusIdle)
        completions md >>= (@?= 0)
        unreadMail runner sid >>= (@?= ["one more thing"])

{- | Messages posted at every moment around the end of a run: none is lost,
none is in two turns, whether it became a turn, mail for the run, or mail
for the next one.
-}
raceTest :: Assertion
raceTest = do
    node <- testNode "{}"
    host <- testHost [node] (\_ completion -> threadDelay 300 >> said ("answer to: " <> asked completion))
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        posted <- forM [1 .. 200 :: Int] $ \n -> do
            threadDelay ((n * 37) `mod` 900)
            let text = "message<" <> Text.pack (show n) <> ">"
            _ <- expectRight =<< postMessage runner sid (message text) (Just UntilBlocked) Map.empty
            pure text
        settled runner sid >>= (@?= StatusIdle)
        unreadMail runner sid >>= (@?= [])
        sess <- currentSession runner sid
        let queries = Text.unlines [q.queryText | UserTurn content _ <- sess.turns, Just q <- [content.userQuery]]
        [(t, Text.count t queries) | t <- posted, Text.count t queries /= 1] @?= []
        -- Every user turn got its answer.
        length (answers sess) @?= length [() | UserTurn{} <- sess.turns]
