{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The mail of a service tool's process on a session that has no run
(@documentation/binary-tool.md@, "Protocol v2: service"): it starts none,
whatever the agent's @wakeOn@ says, and the next run's first request to the
model has all of it, once and in order.

The mail is sent here as a process sends it, through the server's mail router
(see "System.Agents.Tools.ScriptService"); "BashToolsServiceTests" has the
processes.
-}
module ServiceMailTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import RunnerTests (expectRight, message, testHost, waitUntil)
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (RunMode (..))
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Mailbox (MailRouter (..), Mailbox (..))
import System.Agents.SessionStore hiding (listSessions)

tests :: TestTree
tests =
    testGroup
        "Mail of a service's process on an idle session"
        [ testCase "starts no run" $ startsNothingTest "{}"
        , testCase "starts no run with wakeOn tool either" $ startsNothingTest "{\"wakeOn\": [\"tool\"]}"
        , testCase "nor does a watched session's event, or a call's notice" otherNewsTest
        , testCase "is in the first request after a message, once and in order" nextMessageTest
        , testCase "is there as well when the message came with run none" runNoneTest
        , testCase "is there as well beside control mail" controlTest
        , testCase "is there as well after a restart" restartTest
        , testCase "without any, the request has the message alone" ordinaryTest
        ]

-------------------------------------------------------------------------------
-- The bench
-------------------------------------------------------------------------------

-- | A host whose model answers at once, and the last user text of each request so far.
withModel :: String -> (Host -> IO [Text] -> IO a) -> IO a
withModel config k = do
    node <- testNode config
    asked <- newIORef []
    host <- testHost [node] $ \_ completion -> do
        atomicModifyIORef' asked (\ts -> (maybe "" (.queryText) completion.completeQuery : ts, ()))
        pure (LlmResponse (Just "answer") Nothing Aeson.Null Nothing, [])
    k host (reverse <$> readIORef asked)

-- | A session whose first run is over.
idleSession :: SessionRunner -> IO SessionId
idleSession runner = do
    meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
    settled runner meta.smSessionId
    pure meta.smSessionId

-- | Wait for the end of the run, and a little more: nothing may start after it.
settled :: SessionRunner -> SessionId -> IO ()
settled runner sid = do
    waitUntil $ not . snd <$> (expectRight =<< awaitRun runner sid 1)
    threadDelay 200_000
    (meta, active) <- expectRight =<< awaitRun runner sid 0
    (meta.smStatus, active) @?= (StatusIdle, False)

sendFrom :: SessionRunner -> SessionId -> Sender -> MailBody -> Assertion
sendFrom runner sid sender body = do
    found <- (serverMailRouter runner).mrLookup sid
    (_, mb) <- maybe (assertFailure "no mailbox") pure found
    void . expectRight =<< mb.mbSend (Outgoing Nothing False sender Normal 0 body)

event :: SessionRunner -> SessionId -> Text -> Assertion
event runner sid text = sendFrom runner sid (FromSystem "process:p-1a2b3c4d") (AgentMessage text Nothing False)

post :: SessionRunner -> SessionId -> Text -> Maybe RunMode -> Assertion
post runner sid text mode = void . expectRight =<< postMessage runner sid (message text) mode Map.empty

unread :: SessionRunner -> SessionId -> IO Int
unread runner sid = length <$> (expectRight =<< listMail runner sid True)

{- | The request has the message, then each of these mails once, in order. -}
holds :: Text -> Text -> [Text] -> Assertion
holds request text mails = do
    assertBool (Text.unpack request) (text `Text.isPrefixOf` request)
    [Text.count m request | m <- mails] @?= map (const 1) mails
    let places = [Text.length (fst (Text.breakOn m request)) | m <- mails]
    assertBool "in order" (and (zipWith (<) places (drop 1 places)))
    Text.count "from process:p-1a2b3c4d" request @?= length mails

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

startsNothingTest :: String -> Assertion
startsNothingTest config = withModel config $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    forM_ ["event one", "event two"] $ event runner sid
    settled runner sid
    requests >>= (@?= ["hello"])
    unread runner sid >>= (@?= 2)

otherNewsTest :: Assertion
otherNewsTest = withModel "{}" $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    sendFrom runner sid (FromSystem "watch-session") (WatchedEvent sid "run.stopped" (Aeson.object []))
    call <- newToolCallId
    sendFrom runner sid (FromToolCall call) (ToolCallNotice call Nothing "build" (Aeson.String "half way"))
    settled runner sid
    requests >>= (@?= ["hello"])
    unread runner sid >>= (@?= 2)

nextMessageTest :: Assertion
nextMessageTest = withModel "{}" $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    forM_ ["event one", "event two", "event three"] $ event runner sid
    post runner sid "what happened?" (Just UntilBlocked)
    settled runner sid
    post runner sid "and now?" (Just UntilBlocked)
    settled runner sid
    asked <- requests
    length asked @?= 3
    holds (asked !! 1) "what happened?" ["event one", "event two", "event three"]
    asked !! 2 @?= "and now?"
    unread runner sid >>= (@?= 0)

runNoneTest :: Assertion
runNoneTest = withModel "{}" $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    event runner sid "event one"
    post runner sid "for later" Nothing
    event runner sid "event two"
    requests >>= (@?= ["hello"])
    void . expectRight =<< resume runner sid UntilBlocked Map.empty
    settled runner sid
    asked <- requests
    length asked @?= 2
    holds (asked !! 1) "for later" ["event one", "event two"]
    unread runner sid >>= (@?= 0)

controlTest :: Assertion
controlTest = withModel "{}" $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    event runner sid "event one"
    void . expectRight =<< sendControlMail runner sid CancelAllAttached
    event runner sid "event two"
    post runner sid "what happened?" (Just UntilBlocked)
    settled runner sid
    asked <- requests
    length asked @?= 2
    holds (asked !! 1) "what happened?" ["event one", "event two"]
    unread runner sid >>= (@?= 0)

restartTest :: Assertion
restartTest = withModel "{}" $ \host requests -> do
    sid <- withSessionRunner host $ \runner -> do
        sid <- idleSession runner
        forM_ ["event one", "event two"] $ event runner sid
        pure sid
    withSessionRunner host $ \runner -> do
        void $ recoverOnStartup runner
        settled runner sid
        requests >>= (@?= ["hello"])
        event runner sid "event three"
        post runner sid "what happened?" (Just UntilBlocked)
        settled runner sid
        asked <- requests
        length asked @?= 2
        holds (asked !! 1) "what happened?" ["event one", "event two", "event three"]
    withSessionRunner host $ \runner -> do
        void $ recoverOnStartup runner
        post runner sid "and now?" (Just UntilBlocked)
        settled runner sid
        asked <- requests
        drop 2 asked @?= ["and now?"]

ordinaryTest :: Assertion
ordinaryTest = withModel "{}" $ \host requests -> withSessionRunner host $ \runner -> do
    sid <- idleSession runner
    post runner sid "and now?" (Just UntilBlocked)
    settled runner sid
    requests >>= (@?= ["hello", "and now?"])
