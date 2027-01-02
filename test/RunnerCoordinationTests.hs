{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Two session runners on one database, coordinated by run leases.

The leases here are a table in memory with a clock the tests move by hand,
so no time is spent waiting; the runners share one SQLite database. The
leases and signals of Postgres are tested in @agents-postgres-tests@.
-}
module RunnerCoordinationTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (poll, wait, withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, stateTVar, writeTVar)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, getCurrentTime)
import Database.SQLite.Simple (open)
import Prod.Tracer (silent)
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (mockCompletion, testNode)
import RunnerTests (backgroundAll, currentSession, expectRight, firstThen, gatedTool, hasBackgroundCall, message, sessionLeftRunning, slowCall, waitUntil)
import System.Agents.AgentFactory (AgentDeps (..), Completion, SessionSink (..), defaultAgentDeps)
import qualified System.Agents.Base as Base
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import System.Agents.Host
import System.Agents.Host.Coordination
import System.Agents.Host.Runner
import System.Agents.OS.Core.Types (newEntityId)
import System.Agents.Session.Async (mkSqliteContinuationStore)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.Mailbox (MailStore (..), WatchRequest (..))
import System.Agents.Session.MailStore (mkSqliteMailStore)
import System.Agents.Session.WatchStore (mkSqliteWatchStore)
import System.Agents.SessionSandbox.Backend (SandboxHostId (..), singleHost)
import System.Agents.SessionSandbox.Fake (FakeSandbox (..), fakeSandbox)
import System.Agents.SessionSandbox.Manager (SandboxManager (..), armIdle, createRecord, defaultSandboxConfig, ensureRunning, newSandboxManager, recordOf)
import System.Agents.SessionSandbox.Spec (IdleThen (..), SandboxSpec (..), defaultSandboxSpec)
import SandboxClaimTests (withClaims)
import System.Agents.SessionSandbox.Store (Claimed (..), SandboxClaims (..), SandboxRecord (..), SandboxState (..), SandboxStore (..), SandboxUse (..), mkMemorySandboxStore)
import System.Agents.SessionStore hiding (listSessions)
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Context (mkMinimalContext)
import System.Agents.Tools.ScriptRuntime (defaultToolRuntimeConfig)
import qualified System.Agents.Tools.ScriptService as Svc

tests :: TestTree
tests =
    testGroup
        "Session runners sharing a database"
        [ testCase "a run held by one runner is busy for the other, which queues mail for it" heldElsewhereTest
        , testCase "a message for the last answer of a run held by the other starts the next run, and a wait covers it" messageElsewhereTest
        , testCase "messages posted on both around the end of runs are answered once each" messageRaceTest
        , testCase "a message left unread by a runner that died after its answer is answered by the one that takes over" messageTakenOverTest
        , testCase "an expired lease is taken over; the stalled owner's late write is dropped" takeOverTest
        , testCase "a runner that lost its lease stops its run at the next heartbeat" abandonTest
        , testCase "recovery at startup leaves the sessions another runner holds" recoveryLeavesHeldTest
        , testCase "another runner's writes are reported here, and a watch forwards them once" forwardedEventsTest
        , testGroup
            "their sandboxes"
            [ testCase "a background call of one keeps its sandbox up through the other's idle check and shutdown" backgroundCallHoldsTest
            , testCase "so does a service process, from the end of the run that started it" serviceHoldsTest
            , testCase "a service that idle.ignoreServices excludes is not noted" ignoredServiceTest
            , testCase "a server that shuts down stops the sandbox only it used" ownShutdownTest
            , testCase "a note that is not renewed holds nothing up, nor do the calls of the server that died" deadServerTest
            , testCase "a server that died in a run: once the session is taken over, its sandbox is stopped" deadInRunTest
            , testCase "a call lost in such a session stays known as lost once it was dropped from memory; another server's holds" lostCallEvictedTest
            , testCase "a run holds its lease before it looks at its sandbox, and while it waits for it" leaseBeforeSandboxTest
            , testGroup
                "a background call that ended after its run"
                [ testCase "the server that ran it stops the sandbox" endedCallStoppedTest
                , testCase "that server drops the session at the TTL, also once it was loaded again, and keeps the result" endedCallEvictedTest
                , testCase "run again by another server, it holds until it ended there" movedCallTest
                , testCase "it holds while another server runs the session, and while the database does not answer" doubtfulCallTest
                , testCase "a fork made while it ran is dropped too" forkedCallTest
                , testCase "the same call in a session that this server did not run holds" sameCallElsewhereTest
                , testCase "what is remembered goes with the result, and with the session" forgottenCallTest
                , testCase "what is remembered is bounded, sessions in memory aside" boundedTest
                ]
            ]
        ]

-- | The run is another runner's: no second run, no delete, and a message becomes mail.
heldElsewhereTest :: Assertion
heldElsewhereTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        sid <- startBlockedRun runnerA gate
        resume runnerB sid UntilBlocked Map.empty >>= (@?= Left (RunInProgress sid)) . void
        deleteSession runnerB sid DeleteForReal >>= (@?= Left (RunInProgress sid)) . void
        (_, active) <- expectRight =<< awaitRun runnerB sid 0.1
        assertBool "the other runner sees the run as active" active
        queued <- expectRight =<< postMessage runnerB sid (message "one more thing") (Just UntilBlocked) Map.empty
        queued.smStatus @?= StatusRunning
        (rsActiveRuns <$> runnerStats runnerB) >>= (@?= 0)
        -- The owner picks the mail up when it renews.
        heartbeat runnerA
        mail <- expectRight =<< listMail runnerA sid False
        [q | UserMessage (UserQuery q _) <- map (.envBody) mail] @?= ["one more thing"]
        openGate gate
        -- It came too late for that run: the owner's next one reads it.
        waitUntil $ null <$> (expectRight =<< listMail runnerA sid True)
        waitUntil (stoppedOn runnerA sid)
        -- Released: the other runner may run it now.
        _ <- expectRight =<< resumeOrPost runnerB sid
        (final, _) <- expectRight =<< awaitRun runnerB sid 5
        final.smStatus @?= StatusIdle

-- | No heartbeat: the owner looks at the store by itself when its run is over.
messageElsewhereTest :: Assertion
messageElsewhereTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        sid <- startBlockedRun runnerA gate
        _ <- expectRight =<< postMessage runnerB sid (message "one more thing") (Just UntilBlocked) Map.empty
        openGate gate
        (done, active) <- expectRight =<< awaitRun runnerB sid 5
        (done.smStatus, active) @?= (StatusIdle, False)
        timesRead runnerB sid "one more thing" >>= (@?= 1)
        sess <- currentSession runnerB sid
        length [() | LlmTurn{} <- sess.turns] @?= 2

timesRead :: SessionRunner -> SessionId -> Text -> IO Int
timesRead runner sid text = do
    sess <- currentSession runner sid
    pure $ sum [Text.count text q | UserTurn content _ <- sess.turns, Just (UserQuery q _) <- [content.userQuery]]

{- | What a runner accepted is read by exactly one turn, whichever runner has
the session at that moment. A message it refused, as the other runner had just
changed the session, is posted again, as a client does.
-}
messageRaceTest :: Assertion
messageRaceTest = do
    cluster <- newCluster
    let complete c = threadDelay 500 >> mockCompletion c
    hostA <- clusterHost cluster "a" complete
    hostB <- clusterHost cluster "b" complete
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        meta <- expectRight =<< createSession runnerA "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
            post runner text tries =
                postMessage runner sid (message text) (Just UntilBlocked) Map.empty >>= \case
                    Right _ -> pure ()
                    Left err
                        | tries > (0 :: Int) -> threadDelay 2_000 >> post runner text (tries - 1)
                        | otherwise -> assertFailure ("refused: " <> show err)
            texts = ["message<" <> Text.pack (show n) <> ">" | n <- [1 .. 120 :: Int]]
        forM_ (zip [1 ..] texts) $ \(n, text) -> do
            threadDelay ((n * 137) `mod` 2_500)
            post (if even (n `div` 2) then runnerA else runnerB) text 200
        waitUntil $ do
            Just (_, now) <- getSession runnerA sid
            left <- expectRight =<< listMail runnerA sid True
            pure (now.smStatus == StatusIdle && null left)
        counts <- mapM (timesRead runnerA sid) texts
        [(t, c) | (t, c) <- zip texts counts, c /= 1] @?= []

messageTakenOverTest :: Assertion
messageTakenOverTest = do
    cluster <- newCluster
    hostB <- clusterHost cluster "b" mockCompletion
    sid <- newSessionId
    sess <- newSessionFromPrompt sid (SystemPrompt "sys") [] (UserQuery "hello" [])
    now <- getCurrentTime
    let answer = LlmTurn (LlmTurnContent (LlmResponse (Just "hi") Nothing Aeson.Null Nothing) []) Nothing
    _ <- expectRight =<< hostB.hostBackend.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = StatusRunning} sess{turns = answer : sess.turns}
    _ <- (clusterCoordination cluster "a").coAcquire sid leaseTtl
    withRunner hostB $ \runnerB -> do
        _ <- expectRight =<< postMessage runnerB sid (message "one more thing") (Just UntilBlocked) Map.empty
        takeOverExpired runnerB >>= (@?= [])
        timesRead runnerB sid "one more thing" >>= (@?= 0)
        advance cluster (leaseTtl + 1)
        takeOverExpired runnerB >>= (@?= [sid])
        waitUntil $ (== 1) <$> timesRead runnerB sid "one more thing"
        waitUntil (stoppedOn runnerB sid)

-- | The owner stalls past its lease; the other runner recovers the session and runs it.
takeOverTest :: Assertion
takeOverTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        sid <- startBlockedRun runnerA gate
        takeOverExpired runnerB >>= (@?= [])
        advance cluster (leaseTtl + 1)
        takeOverExpired runnerB >>= (@?= [sid])
        Just (_, taken) <- getSession runnerB sid
        taken.smStatus @?= StatusReady
        _ <- expectRight =<< resume runnerB sid UntilBlocked Map.empty
        (done, _) <- expectRight =<< awaitRun runnerB sid 5
        done.smStatus @?= StatusIdle
        -- The stalled owner wakes up, and finds the session is not its own.
        openGate gate
        waitUntil (stoppedOn runnerA sid)
        Just (_, late) <- getSession runnerA sid
        late.smStatus @?= StatusIdle
        late.smVersion @?= done.smVersion

-- | The owner's heartbeat finds its lease gone, and stops the run without storing.
abandonTest :: Assertion
abandonTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        sid <- startBlockedRun runnerA gate
        -- While the lease is renewed in time, nothing changes hands.
        advance cluster (leaseTtl - 1)
        heartbeat runnerA
        advance cluster (leaseTtl - 1)
        takeOverExpired runnerB >>= (@?= [])
        advance cluster 2
        takeOverExpired runnerB >>= (@?= [sid])
        Just (_, taken) <- getSession runnerB sid
        heartbeat runnerA
        (rsActiveRuns <$> runnerStats runnerA) >>= (@?= 0)
        Just (_, late) <- getSession runnerA sid
        late.smStatus @?= StatusReady
        late.smVersion @?= taken.smVersion

-- | A runner starting next to a live one recovers nothing that the live one holds.
recoveryLeavesHeldTest :: Assertion
recoveryLeavesHeldTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> do
        sid <- startBlockedRun runnerA gate
        withRunner hostB $ \runnerB -> do
            recoverOnStartup runnerB >>= (@?= [])
            Just (_, meta) <- getSession runnerB sid
            meta.smStatus @?= StatusRunning
        openGate gate
        (done, _) <- expectRight =<< awaitRun runnerA sid 5
        done.smStatus @?= StatusIdle

{- | The runner that does not run the session reports what the other stores,
and a watch registered on both forwards the run's end once: from its owner.
-}
forwardedEventsTest :: Assertion
forwardedEventsTest = do
    cluster <- newCluster
    gate <- newGate
    hostA <- clusterHost cluster "a" (gated gate)
    hostB <- clusterHost cluster "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        watcher <- expectRight =<< createSessionAs runnerA Nothing "test-agent" Nothing Nothing Map.empty
        target <- expectRight =<< createSessionAsWithParent runnerA (Just watcher.smSessionId) Nothing "test-agent" (Just (message "hello")) (Just UntilBlocked) Map.empty
        let sid = target.smSessionId
            watch = WatchRequest sid (Just ["run.stopped"]) Nothing Nothing
        readMVar gate.gateEntered
        _ <- expectRight =<< serverWatchSession runnerA watcher.smSessionId watch
        _ <- expectRight =<< serverWatchSession runnerB watcher.smSessionId watch
        next <- subscribeSession runnerB sid
        announce cluster "a" sid
        first <- expectEvent next
        eventKind first.evBody @?= "session.updated"
        openGate gate
        waitUntil (stoppedOn runnerA sid)
        announce cluster "a" sid
        kinds <- map (eventKind . (.evBody)) <$> sequence [expectEvent next, expectEvent next]
        kinds @?= ["session.updated", "run.stopped"]
        -- Time for the watch on B to forward, if it wrongly would.
        threadDelay 200000
        mail <- cluster.clStores.hsMail.msLoad watcher.smSessionId
        [kind | WatchedEvent _ kind _ <- map (.envBody) mail] @?= ["run.stopped"]
  where
    expectEvent next = timeout 5000000 next >>= maybe (assertFailure "no event in time") pure

-- | Two servers of one machine and database, each with a manager and a process registry of its own.
withSandboxes :: Text -> String -> (Cluster -> (Text -> Completion -> IO Host) -> SandboxManager -> IO a) -> IO a
withSandboxes slug settings k = do
    node <- testNode ("{\"slug\": \"" <> show' slug <> "\", " <> drop 1 settings)
    cluster <- (\c -> c{clNode = node}) <$> newCluster
    fs <- fakeSandbox (SandboxHostId "here") "default"
    let manager = newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) cluster.clStores.hsSandboxes
        server name complete = do
            mgr <- manager
            registry <- Svc.newProcessRegistry
            host <- clusterHost cluster name complete
            -- the tools of the tests start their processes in the global one, as server "a"
            pure host{hostSandbox = Just (if name == "a" then mgr else mgr{smProcesses = registry})}
    k cluster server =<< manager
  where
    show' = filter (/= '"') . show

-- | Idle at once, and stopped then.
sandboxKey :: String -> String
sandboxKey more = "\"sessionSandbox\": {\"image\": \"img\", \"idle\": {\"afterSeconds\": 0, \"then\": \"stop\"" <> more <> "}}"

stateOf :: SandboxManager -> SessionId -> IO (Maybe SandboxState)
stateOf mgr sid = fmap (.recState) <$> recordOf mgr sid

-- | Who is noted as using the sandbox, and whether the note expired.
usesOf :: SandboxManager -> SessionId -> IO [(Text, Bool)]
usesOf mgr sid = map (\u -> (u.useServer, u.useExpired)) <$> mgr.smStore.sstUses sid

-- | The other server looks for idle sandboxes, shuts down, and has stopped nothing.
leftAlone :: IO Host -> SandboxManager -> SessionId -> Assertion
leftAlone other mgr sid = do
    host <- other
    withRunner host $ \runner -> sandboxIdleTick runner >>= (@?= [])
    stateOf mgr sid >>= (@?= Just SbRunning)

-- | The other server finds the sandbox idle, and stops it.
stoppedBy :: IO Host -> SandboxManager -> SessionId -> Assertion
stoppedBy other mgr sid = do
    host <- other
    withRunner host $ \runner -> waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid

-- | A session of @a@ whose run has ended, with a call still running.
withBackgroundCall :: SessionRunner -> IO SessionId
withBackgroundCall runner = do
    meta <- expectRight =<< createSession runner "test-agent" (message "go") (Just StepOnce)
    let sid = meta.smSessionId
    _ <- expectRight =<< awaitRun runner sid 5
    _ <- expectRight =<< resume runner sid StepOnce Map.empty
    (_, active) <- expectRight =<< awaitRun runner sid 5
    active @?= False
    hasBackgroundCall <$> currentSession runner sid >>= assertBool "a call runs in the background"
    pure sid

backgroundCallHoldsTest :: Assertion
backgroundCallHoldsTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> ", " <> drop 1 backgroundAll) $ \cluster server mgr -> do
    gate <- newEmptyMVar
    atomically $ writeTVar cluster.clNode.osNodeTools [gatedTool gate]
    hostA <- server "a" (firstThen [slowCall])
    withRunner hostA $ \runnerA -> do
        sid <- withBackgroundCall runnerA
        -- noted when the run ended, before any heartbeat
        usesOf mgr sid >>= (@?= [("a", False)])
        leftAlone (server "b" mockCompletion) mgr sid
        heartbeat runnerA
        leftAlone (server "b" mockCompletion) mgr sid
        putMVar gate ()
        waitUntil $ heartbeat runnerA >> null <$> usesOf mgr sid
        stoppedBy (server "b" mockCompletion) mgr sid

-- | Start a service process for the session, as a tool of its run would.
withService :: SessionId -> (IO () -> IO a) -> IO a
withService sid k = withSystemTempDirectory "coordination-svc" $ \dir -> do
    let path = dir </> "svc"
        json = "{\"protocol\": 2, \"slug\": \"svc\", \"description\": \"d\", \"args\": [], \"process\": {\"mode\": \"service\", \"ready\": {\"kind\": \"line\", \"match\": \"ready\"}}}"
    writeFile path ("#!/bin/bash\nif [ \"$1\" = describe ]; then echo '" <> json <> "'; exit 0; fi\necho ready\nexec sleep 60\n")
    setPermissions path . setOwnerExecutable True =<< getPermissions path
    tool <- either (assertFailure . show) pure =<< Bash.loadScriptWith defaultToolRuntimeConfig silent path
    turn <- newTurnId
    _ <- expectRight =<< Svc.startService Svc.defaultServiceOptions defaultToolRuntimeConfig Svc.globalProcessRegistry "bash_svc" tool (mkMinimalContext sid (sessionIdToConversationId sid) turn (\_ _ -> error "no portal in this test")) (Aeson.object [])
    k (Svc.stopSessionProcesses Svc.globalProcessRegistry sid)

serviceHoldsTest :: Assertion
serviceHoldsTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> "}") $ \_ server mgr -> do
    gate <- newGate
    hostA <- server "a" (gated gate)
    withRunner hostA $ \runnerA -> do
        sid <- startBlockedRun runnerA gate
        withService sid $ \stop -> do
            -- the run's lease holds it up now
            leftAlone (server "b" mockCompletion) mgr sid
            openGate gate
            waitUntil (stoppedOn runnerA sid)
            usesOf mgr sid >>= (@?= [("a", False)])
            leftAlone (server "b" mockCompletion) mgr sid
            stop
            heartbeat runnerA
            usesOf mgr sid >>= (@?= [])
            stoppedBy (server "b" mockCompletion) mgr sid

ignoredServiceTest :: Assertion
ignoredServiceTest = withSandboxes "test-agent" ("{" <> sandboxKey ", \"ignoreServices\": true" <> "}") $ \_ server mgr -> do
    gate <- newGate
    hostA <- server "a" (gated gate)
    withRunner hostA $ \runnerA -> do
        sid <- startBlockedRun runnerA gate
        withService sid $ \_ -> do
            openGate gate
            waitUntil (stoppedOn runnerA sid)
            heartbeat runnerA
            usesOf mgr sid >>= (@?= [])
            stoppedBy (server "b" mockCompletion) mgr sid

ownShutdownTest :: Assertion
ownShutdownTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> "}") $ \_ server mgr -> do
    gate <- newGate
    hostA <- server "a" (gated gate)
    sid <- withRunner hostA $ \runnerA -> do
        sid <- startBlockedRun runnerA gate
        withService sid $ \_ -> do
            openGate gate
            waitUntil (stoppedOn runnerA sid)
            usesOf mgr sid >>= (@?= [("a", False)])
            stateOf mgr sid >>= (@?= Just SbRunning)
            pure sid
    stateOf mgr sid >>= (@?= Just SbStopped)
    usesOf mgr sid >>= (@?= [])

{- | The session's stored turns show a call as running that no process runs: all
that is left of the server that ran it is a note, at first still valid.
-}
deadServerTest :: Assertion
deadServerTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> ", " <> drop 1 backgroundAll) $ \cluster server mgr -> do
    gate <- newEmptyMVar
    atomically $ writeTVar cluster.clNode.osNodeTools [gatedTool gate]
    hostA <- server "a" (firstThen [slowCall])
    hostB <- server "b" mockCompletion
    withRunner hostB $ \runnerB -> do
        sid <- withRunner hostA $ \runnerA -> do
            sid <- withBackgroundCall runnerA
            -- a copy of the session is live on B too
            _ <- expectRight =<< pauseSession runnerB sid
            _ <- currentSession runnerB sid
            mgr.smStore.sstUse "gone" 3600 [sid]
            pure sid
        stateOf mgr sid >>= (@?= Just SbRunning)
        usesOf mgr sid >>= (@?= [("gone", False)])
        sandboxIdleTick runnerB >>= (@?= [])
        -- without a note, a server of an earlier version may run the call
        mgr.smStore.sstUnuse "gone" []
        sandboxIdleTick runnerB >>= (@?= [])
        mgr.smStore.sstUse "gone" 0 [sid]
        waitUntil $ sandboxIdleTick runnerB >> (== Just SbStopped) <$> stateOf mgr sid

deadInRunTest :: Assertion
deadInRunTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> "}") $ \cluster server mgr -> do
    gate <- newGate
    hostA <- server "a" (gated gate)
    hostB <- server "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        sid <- startBlockedRun runnerA gate
        sandboxIdleTick runnerB >>= (@?= [])
        advance cluster (leaseTtl + 1)
        takeOverExpired runnerB >>= (@?= [sid])
        isJust . (>>= (.recLastRunEnded)) <$> recordOf mgr sid >>= assertBool "the idle timer runs"
        -- A is only stalled here, and holds the sandbox up for itself: B decides
        waitUntil $ sandboxIdleTick runnerB >> (== Just SbStopped) <$> stateOf mgr sid
        openGate gate
        waitUntil (stoppedOn runnerA sid)

lostCallEvictedTest :: Assertion
lostCallEvictedTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> "}") $ \cluster server mgr -> do
    hostB <- server "b" mockCompletion
    withRunner hostB{hostLiveSessionTtl = 0.1} $ \runnerB -> do
        -- one whose server died, by its lease; one that is not running, and may be anybody's
        lost <- leftBehind cluster mgr StatusRunning
        atomically $ modifyTVar' cluster.clLeases (Map.insert lost ("gone", -1))
        unknown <- leftBehind cluster mgr StatusReady
        takeOverExpired runnerB >>= (@?= [lost])
        _ <- expectRight =<< pauseSession runnerB unknown
        waitUntil $ (== 1) . (.rsLiveSessions) <$> runnerStats runnerB
        -- back in memory, for a client that looks at it
        _ <- expectRight =<< pauseSession runnerB lost
        waitUntil $ sandboxIdleTick runnerB >> (== Just SbStopped) <$> stateOf mgr lost
        stateOf mgr unknown >>= (@?= Just SbRunning)
        (.rsLiveSessions) <$> runnerStats runnerB >>= assertBool "the other one stays in memory" . (>= 1)
  where
    leftBehind :: Cluster -> SandboxManager -> SessionStatus -> IO SessionId
    leftBehind cluster mgr status = do
        sid <- newSessionId
        sess <- sessionLeftRunning sid
        now <- getCurrentTime
        _ <- expectRight =<< cluster.clStores.hsSessions.sbCompareAndStore (freshSessionMeta sid now){smAgent = Just "test-agent", smStatus = status} sess
        _ <- createRecord mgr sid (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just IdleStop} False
        _ <- expectRight =<< ensureRunning mgr sid
        armIdle mgr sid
        pure sid

{- | The sandbox runs, its timer is over, and somebody is changing it, so the run
on B waits: the others have to know of the run by then.
-}
leaseBeforeSandboxTest :: Assertion
leaseBeforeSandboxTest = withSandboxes "test-agent" ("{" <> sandboxKey "" <> "}") $ \cluster server mgr -> do
    hostA <- server "a" mockCompletion
    hostB <- server "b" mockCompletion
    withRunner hostA $ \runnerA -> withRunner hostB $ \runnerB -> do
        meta <- expectRight =<< createSession runnerA "test-agent" (message "hello") (Just UntilBlocked)
        let sid = meta.smSessionId
        waitUntil (stoppedOn runnerA sid)
        waitUntil $ isJust . (>>= (.recLastRunEnded)) <$> recordOf mgr sid
        stateOf mgr sid >>= (@?= Just SbRunning)
        claims <- maybe (assertFailure "claims") pure mgr.smStore.sstClaims
        waitUntil $ (== Claimed) <$> claims.scTake sid "somebody" 30
        withAsync (resumeOrPost runnerB sid) $ \started -> do
            waitUntil $ (== Just "b") . fmap fst . Map.lookup sid <$> readTVarIO cluster.clLeases
            resumeOrPost runnerA sid >>= (@?= Left (RunInProgress sid)) . void
            -- B's own check does not wait for the sandbox either
            timeout 5000000 (sandboxIdleTick runnerB) >>= (@?= Just [])
            poll started >>= assertBool "the run waits" . isNothing
            claims.scDrop sid "somebody"
            _ <- expectRight =<< wait started
            (done, _) <- expectRight =<< awaitRun runnerB sid 5
            done.smStatus @?= StatusIdle
        stoppedBy (server "c" mockCompletion) mgr sid

{- | Server @a@ has a session with a call that runs until the last argument is
run. The first one is another server to start: one that runs would stop the
sandbox by itself, as it does not have the session in memory.
-}
withEndingCall :: NominalDiffTime -> (Host -> Host) -> (IO Host -> Cluster -> SandboxManager -> SessionRunner -> SessionId -> IO () -> Assertion) -> Assertion
withEndingCall ttl change k = withSandboxes "test-agent" ("{" <> sandboxKey "" <> ", " <> drop 1 backgroundAll) $ \cluster server mgr -> do
    gate <- newEmptyMVar
    atomically $ writeTVar cluster.clNode.osNodeTools [gatedTool gate]
    hostA <- server "a" (firstThen [slowCall])
    withRunner (change hostA{hostLiveSessionTtl = ttl}) $ \runnerA -> do
        sid <- withBackgroundCall runnerA
        k (server "b" mockCompletion) cluster mgr runnerA sid $ do
            putMVar gate ()
            waitUntil $ heartbeat runnerA >> null <$> usesOf mgr sid

liveSessions :: SessionRunner -> IO Int
liveSessions runner = (.rsLiveSessions) <$> runnerStats runner

-- | Store the session with its calls changed, as another server would after a run.
storeCalls :: Cluster -> SessionId -> (TrackedToolCall -> TrackedToolCall) -> IO ()
storeCalls cluster sid change = do
    Just (sess, meta) <- cluster.clStores.hsSessions.sbLoadMeta sid
    void $ expectRight =<< cluster.clStores.hsSessions.sbCompareAndStore meta sess{turns = map turn sess.turns}
  where
    turn (PartialUserTurn p u) = PartialUserTurn p{pTrackedToolCalls = map change p.pTrackedToolCalls} u
    turn t = t

-- | Several passes of the idle step of this server, and it has stopped nothing.
holdsUp :: SessionRunner -> SandboxManager -> SessionId -> Assertion
holdsUp runner mgr sid = do
    sequence_ [sandboxIdleTick runner >>= (@?= []) >> threadDelay 20_000 | _ <- [1 .. 5 :: Int]]
    stateOf mgr sid >>= (@?= Just SbRunning)

stops :: SessionRunner -> SandboxManager -> SessionId -> Assertion
stops runner mgr sid = waitUntil $ sandboxIdleTick runner >> (== Just SbStopped) <$> stateOf mgr sid

endedCallStoppedTest :: Assertion
endedCallStoppedTest = withEndingCall 900 id $ \other _ mgr runnerA sid end -> do
    holdsUp runnerA mgr sid
    leftAlone other mgr sid
    end
    stops runnerA mgr sid
    -- it is the sandbox's idle step that did it: the session is still there
    liveSessions runnerA >>= (@?= 1)
    hasBackgroundCall <$> currentSession runnerA sid >>= assertBool "shown as running until the next run"

endedCallEvictedTest :: Assertion
endedCallEvictedTest = withEndingCall 0.3 id $ \_ _ mgr runnerA sid end -> do
    threadDelay 900_000
    liveSessions runnerA >>= (@?= 1)
    end
    waitUntil $ (== 0) <$> liveSessions runnerA
    -- a client looks at it: loaded, and dropped again
    _ <- expectRight =<< ensureRunning mgr sid
    armIdle mgr sid
    _ <- expectRight =<< setSessionParams runnerA sid Map.empty
    liveSessions runnerA >>= (@?= 1)
    stops runnerA mgr sid
    waitUntil $ (== 0) <$> liveSessions runnerA
    _ <- expectRight =<< resume runnerA sid UntilBlocked Map.empty
    waitUntil $ (== [TextResponse "slow result"]) . results <$> currentSession runnerA sid
  where
    results :: Session -> [UserToolResponse]
    results sess = [res | UserTurn content _ <- sess.turns, (_, res) <- content.userToolResponses]

{- | The other server is of an earlier version: after its run, nothing but the
session tells that it started the call again, under the same id.
-}
movedCallTest :: Assertion
movedCallTest = withEndingCall 0.3 id $ \_ cluster mgr runnerA sid end -> do
    again <- newEntityId
    -- while it still runs here, so that no idle step comes before
    storeCalls cluster sid $ \tc -> tc{tcEntityId = Just again}
    end
    holdsUp runnerA mgr sid
    threadDelay 900_000
    liveSessions runnerA >>= (@?= 1)
    storeCalls cluster sid $ \tc -> tc{tcState = Completed, tcResult = Just (TextResponse "there")}
    stops runnerA mgr sid
    waitUntil $ (== 0) <$> liveSessions runnerA

doubtfulCallTest :: Assertion
doubtfulCallTest = do
    down <- newTVarIO False
    let failing host = host{hostBackend = host.hostBackend{sbLoadMeta = \s -> readTVarIO down >>= \d -> if d then ioError (userError "no database") else host.hostBackend.sbLoadMeta s}}
    withEndingCall 0.3 failing $ \_ cluster mgr runnerA sid end -> do
        let lease = atomically . modifyTVar' cluster.clLeases
        lease (Map.insert sid ("old", 3600))
        end
        holdsUp runnerA mgr sid
        threadDelay 900_000
        liveSessions runnerA >>= (@?= 1)
        atomically $ writeTVar down True
        lease (Map.delete sid)
        holdsUp runnerA mgr sid
        threadDelay 900_000
        liveSessions runnerA >>= (@?= 1)
        -- and the server goes on looking
        atomically $ writeTVar down False
        stops runnerA mgr sid
        waitUntil $ (== 0) <$> liveSessions runnerA

forkedCallTest :: Assertion
forkedCallTest = withEndingCall 0.3 id $ \_ _ _ runnerA sid end -> do
    forked <- expectRight =<< forkSession runnerA Nothing sid Nothing Nothing
    hasBackgroundCall <$> currentSession runnerA forked.smSessionId >>= assertBool "the fork shows the call"
    threadDelay 900_000
    liveSessions runnerA >>= (@?= 2)
    end
    waitUntil $ (== 0) <$> liveSessions runnerA

sameCallElsewhereTest :: Assertion
sameCallElsewhereTest = withEndingCall 0.3 id $ \_ cluster mgr runnerA sid end -> do
    other <- newSessionId
    sess <- currentSession runnerA sid
    now <- getCurrentTime
    _ <- expectRight =<< cluster.clStores.hsSessions.sbCompareAndStore (freshSessionMeta other now){smAgent = Just "test-agent", smStatus = StatusReady} sess{sessionId = other}
    _ <- createRecord mgr other (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just IdleStop} False
    _ <- expectRight =<< ensureRunning mgr other
    armIdle mgr other
    _ <- expectRight =<< pauseSession runnerA other
    liveSessions runnerA >>= (@?= 2)
    end
    stops runnerA mgr sid
    waitUntil $ (== 1) <$> liveSessions runnerA
    holdsUp runnerA mgr other
    threadDelay 900_000
    liveSessions runnerA >>= (@?= 1)

forgottenCallTest :: Assertion
forgottenCallTest = withEndingCall 900 id $ \_ _ _ runnerA sid end -> do
    knownCallCount runnerA >>= (@?= 1)
    forked <- expectRight =<< forkSession runnerA Nothing sid Nothing Nothing
    knownCallCount runnerA >>= (@?= 2)
    end
    _ <- expectRight =<< deleteSession runnerA forked.smSessionId DeleteForReal
    knownCallCount runnerA >>= (@?= 1)
    _ <- expectRight =<< resume runnerA sid UntilBlocked Map.empty
    waitUntil (stoppedOn runnerA sid)
    hasBackgroundCall <$> currentSession runnerA sid >>= (@?= False)
    knownCallCount runnerA >>= (@?= 0)

boundedTest :: Assertion
boundedTest = do
    let m = Map.fromList [(n, ()) | n <- [1 .. 10 :: Int]]
    dropExcess 10 (const False) m @?= m
    Map.size (dropExcess 4 (const False) m) @?= 4
    Map.keys (dropExcess 4 (<= 3) m) @?= [1, 2, 3, 10]
    Map.keys (dropExcess 4 (> 2) m) @?= [3 .. 10]

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

-- | Longer than any test: the runners' own heartbeat never fires.
leaseTtl :: NominalDiffTime
leaseTtl = 3600

withRunner :: Host -> (SessionRunner -> IO a) -> IO a
withRunner host action = do
    runner <- newSessionRunnerWith defaultRunnerConfig{rcLeaseTtl = leaseTtl} host
    result <- action runner
    shutdownSessionRunner runner
    pure result

-- | A session whose run is inside its first LLM call, on the given runner.
startBlockedRun :: SessionRunner -> Gate -> IO SessionId
startBlockedRun runner gate = do
    meta <- expectRight =<< createSession runner "test-agent" (message "hello") (Just UntilBlocked)
    readMVar gate.gateEntered
    pure meta.smSessionId

stoppedOn :: SessionRunner -> SessionId -> IO Bool
stoppedOn runner sid = either (const False) (not . snd) <$> awaitRun runner sid 0

-- | Run the session again: resume it if a turn is pending, else post a message.
resumeOrPost :: SessionRunner -> SessionId -> IO (Either RunnerError SessionMeta)
resumeOrPost runner sid =
    getSession runner sid >>= \case
        Just (_, meta) | meta.smStatus == StatusIdle -> postMessage runner sid (message "again") (Just UntilBlocked) Map.empty
        _ -> resume runner sid UntilBlocked Map.empty

data Gate = Gate
    { gateEntered :: MVar ()
    , gateOpen :: MVar ()
    }

newGate :: IO Gate
newGate = Gate <$> newEmptyMVar <*> newEmptyMVar

openGate :: Gate -> IO ()
openGate gate = putMVar gate.gateOpen ()

-- | An LLM that answers once the gate is open.
gated :: Gate -> Completion
gated gate completion = do
    void $ tryPutMVar gate.gateEntered ()
    readMVar gate.gateOpen
    mockCompletion completion

-- | What the runners of a test share: the stores, the leases, and the clock.
data Cluster = Cluster
    { clStores :: HostStores
    , clLeases :: TVar (Map.Map SessionId (Text, NominalDiffTime))
    , clClock :: TVar NominalDiffTime
    , clListeners :: TVar [(Text, SessionId -> SessionSignal -> IO ())]
    , clNode :: OSAgentNode
    }

newCluster :: IO Cluster
newCluster = do
    conn <- open ":memory:"
    backend <- mkSqliteSessionStore conn
    continuations <- mkSqliteContinuationStore conn
    mail <- numbering =<< mkSqliteMailStore conn
    watches <- mkSqliteWatchStore conn
    (sandboxes, _) <- withClaims =<< mkMemorySandboxStore
    Cluster (HostStores backend continuations mail watches Nothing noCoordination sandboxes)
        <$> newTVarIO Map.empty
        <*> newTVarIO 0
        <*> newTVarIO []
        <*> testNode "{}"

{- | The mail store of several processes, as Postgres is: an envelope whose
sequence number another process used meanwhile gets the next one.
-}
numbering :: MailStore -> IO MailStore
numbering store = do
    lock <- newMVar ()
    pure store{msAppend = \sid e -> withMVar lock $ \() -> do
        held <- store.msLoad sid
        store.msAppend sid e{envSeq = maximum (e.envSeq : map ((+ 1) . (.envSeq)) held)}}

advance :: Cluster -> NominalDiffTime -> IO ()
advance cluster by = atomically $ modifyTVar' cluster.clClock (+ by)

-- | Signal the other runners that the named one stored the session.
announce :: Cluster -> Text -> SessionId -> IO ()
announce cluster from sid = do
    listeners <- readTVarIO cluster.clListeners
    sequence_ [handler sid SessionStored | (owner, handler) <- listeners, owner /= from]

-- | Leases in a shared table, expiring on the cluster's clock. Signals are sent by 'announce'.
clusterCoordination :: Cluster -> Text -> Coordination
clusterCoordination cluster me =
    noCoordination
        { coEnabled = True
        , coInstance = me
        , coAcquire = \sid ttl -> atomically $ do
            now <- readTVar cluster.clClock
            stateTVar cluster.clLeases $ \leases -> case Map.lookup sid leases of
                Just (owner, until') | owner /= me && until' >= now -> (LeaseHeldBy owner, leases)
                _ -> (LeaseAcquired, Map.insert sid (me, now + ttl) leases)
        , coRenew = \sids ttl -> atomically $ do
            now <- readTVar cluster.clClock
            stateTVar cluster.clLeases $ \leases ->
                let held = [sid | sid <- sids, fmap fst (Map.lookup sid leases) == Just me]
                 in (held, foldr (\sid -> Map.insert sid (me, now + ttl)) leases held)
        , coRelease = \sid -> atomically $ modifyTVar' cluster.clLeases $ \leases ->
            if fmap fst (Map.lookup sid leases) == Just me then Map.delete sid leases else leases
        , coHolder = \sid -> atomically $ do
            now <- readTVar cluster.clClock
            leases <- readTVar cluster.clLeases
            pure $ case Map.lookup sid leases of
                Just (owner, until') | owner /= me && until' >= now -> Just owner
                _ -> Nothing
        , coExpired = running $ \now -> \case
            Just (owner, until') -> owner /= me && until' < now
            Nothing -> False
        , coAbandoned = running $ \now -> \case
            Just (_, until') -> until' < now
            Nothing -> True
        , coListen = \handler -> do
            atomically $ modifyTVar' cluster.clListeners ((me, handler) :)
            pure (pure ())
        }
  where
    running keep = do
        metas <- cluster.clStores.hsSessions.sbQuery allSessionsQuery{sqStatuses = Just [StatusRunning]}
        now <- readTVarIO cluster.clClock
        leases <- readTVarIO cluster.clLeases
        pure [m.smSessionId | m <- metas, keep now (Map.lookup m.smSessionId leases)]

-- | A host on the cluster's stores, named as a lease owner, with its own LLM.
clusterHost :: Cluster -> Text -> Completion -> IO Host
clusterHost cluster me complete = do
    let stores = cluster.clStores
        deps = (defaultAgentDeps NoApiKeysFile){adContinuationStore = Just stores.hsContinuations, adCompletion = Just (const complete)}
    stored <- noStoredAgents
    files <- fixedFileAgents [cluster.clNode]
    pure
        Host
            { hostFiles = files
            , hostStoredAgents = stored
            , hostDeps = deps
            , hostSubAgentDeps = deps{adSessionSink = SinkBackend stores.hsSessions}
            , hostOwnerApiKeys = mempty
            , hostBackend = stores.hsSessions
            , hostContinuations = stores.hsContinuations
            , hostMail = stores.hsMail
            , hostWatches = stores.hsWatches
            , hostCoordination = clusterCoordination cluster me
            , hostTracer = silent
            , hostStreamTokens = False
            , hostProcessParams = mempty
            , hostSandbox = Nothing
            , hostSessionValues = Nothing
            , hostSessionBudgets = Nothing
            , hostLiveSessionTtl = 15 * 60
            }
