{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A resume is over with the requests to pause that came before it, and with
no other mail; one that comes after it pauses.

The same between two servers is in the Postgres suite.
-}
module ResumeAfterPauseTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, writeTVar)
import Control.Monad (forM_, replicateM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import RunnerTests (backgroundAll, currentSession, expectRight, gatedTool, message, onceThen, sessionTexts, slowCall, testHost, waitUntil, withPausedCall)
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.Host (Host (..))
import System.Agents.Host.Runner
import System.Agents.Protocol (RunMode (..), RunnerError (..))
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.SessionStore hiding (listSessions)

tests :: TestTree
tests =
    testGroup
        "A resume after a request to pause"
        [ testCase "the request and the call's result unread together: one resume goes on" besideResultTest
        , testCase "asked again once paused, before and after the call's result: one resume goes on" pausedAgainTest
        , testCase "after a restart too" restartTest
        , testCase "other mail is kept: messages once each, a request to cancel the calls" otherMailTest
        , testCase "asked with no run going: a resume goes on, a message's run pauses" noRunTest
        , testCase "a refused resume leaves the request" refusedTest
        , testCase "asked right after the resume, it pauses" rightAfterTest
        , testCase "asked while the run waits for the call, it pauses with the result read" whileWaitingTest
        , testCase "a request to stop that comes then stops the run" stopWhileWaitingTest
        ]

-- | A session that was paused while its call runs.
pausedWithCall :: (MVar () -> SessionRunner -> SessionId -> IO a) -> IO a
pausedWithCall k = do
    complete <- onceThen [slowCall]
    withPausedCall backgroundAll complete pause k

pause :: SessionRunner -> SessionId -> IO ()
pause runner sid = void $ expectRight =<< pauseSession runner sid

unreadOf :: SessionRunner -> SessionId -> IO [MailBody]
unreadOf runner sid = map (.envBody) <$> (expectRight =<< listMail runner sid True)

-- | Let the call end, and wait until its result is mail.
endCall :: MVar () -> SessionRunner -> SessionId -> IO ()
endCall gate runner sid = do
    putMVar gate ()
    waitUntil $ not . null <$> resultsIn
  where
    resultsIn = (\mail -> [() | ToolCallFinished{} <- mail]) <$> unreadOf runner sid

-- | Resume once, and where that leads.
resumed :: SessionRunner -> SessionId -> IO SessionStatus
resumed runner sid = do
    _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
    rested runner sid

rested :: SessionRunner -> SessionId -> IO SessionStatus
rested runner sid = do
    (meta, active) <- expectRight =<< awaitRun runner sid 5
    active @?= False
    pure meta.smStatus

-- | One resume ends in an answer, and the call's result is in the session once.
goesOnOnce :: SessionRunner -> SessionId -> Assertion
goesOnOnce runner sid = do
    resumed runner sid >>= (@?= StatusIdle)
    toldOnce runner sid
    unreadOf runner sid >>= (@?= [])

toldOnce :: SessionRunner -> SessionId -> Assertion
toldOnce runner sid = do
    texts <- sessionTexts <$> currentSession runner sid
    timesIn "slow result" texts @?= 1

timesIn :: Text -> [Text] -> Int
timesIn t = sum . map (Text.count t)

besideResultTest :: Assertion
besideResultTest = do
    gate <- newEmptyMVar
    asked <- newEmptyMVar
    release <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    complete <- onceThen [slowCall]
    let held completion = do
            first <- if null completion.completeToolResponses then pure False else tryPutMVar asked ()
            when first $ takeMVar release
            complete completion
    host <- testHost [node] (const held)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
        let sid = meta.smSessionId
        readMVar asked
        replicateM_ 2 $ pause runner sid
        endCall gate runner sid
        putMVar release ()
        rested runner sid >>= (@?= StatusPaused)
        goesOnOnce runner sid

pausedAgainTest :: Assertion
pausedAgainTest = pausedWithCall $ \gate runner sid -> do
    pause runner sid
    endCall gate runner sid
    replicateM_ 2 $ pause runner sid
    goesOnOnce runner sid

{- | What a server leaves that is stopped, or killed before its run acted on
the request: the mail in the database. A session of an earlier version that
stays paused looks the same.
-}
restartTest :: Assertion
restartTest = forM_ [StatusPaused, StatusRunning] $ \left -> do
    gate <- newEmptyMVar
    node <- testNode backgroundAll
    atomically $ writeTVar node.osNodeTools [gatedTool gate]
    complete <- onceThen [slowCall]
    host <- testHost [node] (const complete)
    sid <- withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just StepOnce)
        let sid = meta.smSessionId
        _ <- rested runner sid
        _ <- expectRight =<< resume runner sid StepOnce Map.empty
        _ <- rested runner sid
        pause runner sid
        endCall gate runner sid
        pure sid
    Just (sess, meta) <- host.hostBackend.sbLoadMeta sid
    _ <- expectRight =<< host.hostBackend.sbCompareAndStore meta{smStatus = left} sess
    withSessionRunner host $ \runner -> do
        _ <- recoverOnStartup runner
        length <$> unreadOf runner sid >>= (@?= 2)
        resumed runner sid >>= (@?= StatusIdle)
        texts <- sessionTexts <$> currentSession runner sid
        timesIn "slow result" texts @?= 1
        -- The next turn reads what is left, and has nothing to say of it.
        _ <- expectRight =<< postMessage runner sid (message "more") (Just UntilBlocked) Map.empty
        rested runner sid >>= (@?= StatusIdle)
        toldOnce runner sid

otherMailTest :: Assertion
otherMailTest = pausedWithCall $ \_ runner sid -> do
    let mail text = void $ expectRight =<< sendMail runner sid Nothing Normal (UserMessage (UserQuery text []))
    mail "first"
    pause runner sid
    _ <- expectRight =<< cancelAttachedCalls runner sid
    mail "second"
    pause runner sid
    resumed runner sid >>= (@?= StatusIdle)
    texts <- sessionTexts <$> currentSession runner sid
    [timesIn t texts | t <- ["first", "second"]] @?= [1, 1]
    assertBool (show texts) (timesIn "cancelled" texts > 0)
    unreadOf runner sid >>= (@?= [])

noRunTest :: Assertion
noRunTest = do
    node <- testNode "{}"
    host <- testHost [node] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just UntilBlocked)
        let sid = meta.smSessionId
        rested runner sid >>= (@?= StatusIdle)
        pause runner sid
        resumed runner sid >>= (@?= StatusIdle)
        pause runner sid
        _ <- expectRight =<< postMessage runner sid (message "more") (Just UntilBlocked) Map.empty
        rested runner sid >>= (@?= StatusPaused)
        resumed runner sid >>= (@?= StatusIdle)

refusedTest :: Assertion
refusedTest = do
    node <- testNode "{\"parameters\": [{\"name\": \"ticket\", \"scope\": \"session\", \"required\": true}]}"
    host <- testHost [node] (const mockCompletion)
    withSessionRunner host $ \runner -> do
        meta <- expectRight =<< createSessionAs runner Nothing "test-agent" (Just (message "go")) Nothing (Map.fromList [("ticket", Aeson.String "T-1")])
        let sid = meta.smSessionId
        pause runner sid
        refused <- resume runner sid UntilBlocked (Map.fromList [("other", Aeson.String "x")])
        either (const (pure ())) (const (assertFailure "expected a refusal")) refused
        unreadOf runner sid >>= (@?= [Control Pause])

rightAfterTest :: Assertion
rightAfterTest = replicateM_ 30 $ pausedWithCall $ \gate runner sid -> do
    pause runner sid
    endCall gate runner sid
    _ <- expectRight =<< resume runner sid StepOnce Map.empty
    pause runner sid
    -- Before the step, during it, or for the next run: never lost.
    status <- rested runner sid
    unless (status == StatusPaused) $ unreadOf runner sid >>= (@?= [Control Pause])
    resumed runner sid >>= (@?= StatusIdle)
    toldOnce runner sid

whileWaitingTest :: Assertion
whileWaitingTest = pausedWithCall $ \gate runner sid -> do
    _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
    threadDelay 100_000
    pause runner sid
    putMVar gate ()
    rested runner sid >>= (@?= StatusPaused)
    toldOnce runner sid
    goesOnOnce runner sid

stopWhileWaitingTest :: Assertion
stopWhileWaitingTest = pausedWithCall $ \gate runner sid -> do
    _ <- expectRight =<< resume runner sid UntilBlocked Map.empty
    threadDelay 100_000
    _ <- expectRight =<< sendMail runner sid Nothing Normal (Control StopRun)
    putMVar gate ()
    rested runner sid >>= (@?= StatusReady)
    goesOnOnce runner sid
