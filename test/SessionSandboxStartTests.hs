{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Sessions that start from a copy of an earlier session's sandbox
(@sandbox_from@), and the snapshots that outlive the session that took them:
on the in-memory fake, through the runner, and on podman where it is there.
-}
module SessionSandboxStartTests (tests) where

import Control.Concurrent.Async (forConcurrently, mapConcurrently)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO, writeTVar)
import Control.Monad (foldM, forM, forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Either (isRight, lefts, rights)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple (Only (..), execute, execute_, open)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import RunnerTests (expectRight, message, testHost, waitUntil)
import SessionSandboxTests (execIn, testImage, withPodman)
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Protocol (runnerErrorCode, runnerErrorMessage)
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.SessionStore hiding (listSessions)

tests :: TestTree
tests =
    testGroup
        "Starting from an earlier session's sandbox"
        [ testGroup "what the new one gets" startTests
        , testGroup "snapshots that outlive their session" orphanTests
        , testGroup "through the runner" runnerTests
        , testGroup "records" recordTests
        , testGroup "against real podman (skipped where podman is missing)" podmanTests
        ]

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

withFake :: SandboxConfig -> (FakeSandbox -> SandboxManager -> IO a) -> IO a
withFake cfg k = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    st <- mkMemorySandboxStore
    mgr <- newSandboxManager cfg (singleHost fs.fsBackend) st
    k fs mgr

img :: SandboxSpec
img = defaultSandboxSpec "img"

-- | A session whose instance runs and has this file.
machine :: FakeSandbox -> SandboxManager -> SandboxSpec -> Text -> IO SessionId
machine fs mgr spec content = do
    sid <- newSessionId
    _ <- createRecord mgr sid spec False
    _ <- running mgr sid
    edit fs mgr sid content
    pure sid

running :: SandboxManager -> SessionId -> IO InstanceRef
running mgr sid = ensureRunning mgr sid >>= either (assertFailure . show) pure

instanceNow :: SandboxManager -> SessionId -> IO InstanceRef
instanceNow mgr sid = recordOf mgr sid >>= maybe (assertFailure "no instance") pure . (>>= (.recInstance))

edit :: FakeSandbox -> SandboxManager -> SessionId -> Text -> IO ()
edit fs mgr sid content = do
    i <- instanceNow mgr sid
    fakeWrite fs i.irName "/work/f" content >>= (@?= True)

fileOf :: FakeSandbox -> SandboxManager -> SessionId -> IO (Maybe Text)
fileOf fs mgr sid = instanceNow mgr sid >>= \i -> fakeFileOf fs i.irName "/work/f"

startFrom :: SandboxManager -> SessionId -> SandboxSpec -> IO (Either StartRefusal SessionId)
startFrom mgr src spec = do
    dst <- newSessionId
    fmap (const dst) <$> startRecordFrom mgr src dst spec False 7

started :: SandboxManager -> SessionId -> IO SessionId
started mgr src = startFrom mgr src img >>= either (assertFailure . show) pure

originOf :: SandboxManager -> SessionId -> IO SandboxOrigin
originOf mgr sid = recordOf mgr sid >>= maybe (assertFailure "no origin") pure . (>>= (.recOrigin))

images :: FakeSandbox -> IO Int
images fs = Map.size <$> readTVarIO fs.fsSnapshots

snapshotOf :: SandboxManager -> SessionId -> Int -> IO SnapshotRow
snapshotOf mgr sid n = snapshotNow mgr sid ReasonManual Nothing n >>= either (assertFailure . show) pure

has :: Maybe Text -> Text -> Assertion
has text part = assertBool (show (text, part)) (maybe False (part `Text.isInfixOf`) text)

-------------------------------------------------------------------------------
-- The manager
-------------------------------------------------------------------------------

startTests :: [TestTree]
startTests =
    [ testCase "a running source: its files of now, in an instance of its own; the source goes on" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "old"
        _ <- snapshotOf mgr src 1
        edit fs mgr src "now"
        new <- started mgr src
        edit fs mgr src "after the start"
        a <- running mgr new
        b <- instanceNow mgr src
        assertBool "two instances" (a /= b)
        fileOf fs mgr new >>= (@?= Just "now")
        edit fs mgr new "its own"
        fileOf fs mgr src >>= (@?= Just "after the start")
        o <- originOf mgr new
        (o.orSession, o.orTurnCount, o.orChangesLost) @?= (src, Just 7, False)
    , testCase "the model is told once, and not that it was restored" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img{specWorkdir = "/elsewhere"} "x"
        new <- started mgr src
        _ <- running mgr new
        told <- takeNotice mgr new
        told `has` "used before"
        told `has` "conversation is not"
        told `has` "/elsewhere"
        assertBool (show told) (not (maybe False ("restored from" `Text.isInfixOf`) told))
        takeNotice mgr new >>= (@?= Nothing)
    , testCase "the new session's own spec decides the network, the limits and the rest" $ withFake defaultSandboxConfig{scAllowedCaps = ["NET_RAW"]} $ \fs mgr -> do
        src <- machine fs mgr img{specNet = NetHost, specMounts = [SandboxMount "/a" "/a" True], specCapAdd = ["NET_RAW"]} "x"
        let mine = img{specNet = NetNone, specSnapshotKeep = Just 1}
        Right new <- startFrom mgr src mine
        fmap (.recSpec) <$> recordOf mgr new >>= (@?= Just mine)
    , testCase "another image, or more files than it may write: a mismatch, and no record" $ withFake defaultSandboxConfig{scDiskMb = Just 100} $ \fs mgr -> do
        src <- machine fs mgr img (Text.replicate (1024 * 1024 + 1) "x")
        new <- newSessionId
        startRecordFrom mgr src new (defaultSandboxSpec "other") False 1 >>= \case
            Left (SandboxMismatch why) -> do
                Just why `has` "other"
            other -> assertFailure (show other)
        let small = img{specResources = img.specResources{resDiskMb = Just 1}}
            tooBig = \case
                Left (SandboxMismatch why) -> Just why `has` "1 MB"
                other -> assertFailure (show other)
        -- of an instance, and of a snapshot
        startRecordFrom mgr src new small False 1 >>= tooBig
        stopNow mgr src (Just 1) >>= void . either (assertFailure . show) pure
        startRecordFrom mgr src new small False 1 >>= tooBig
        recordOf mgr new >>= (@?= Nothing)
    , testCase "no sandbox, one that never started, one whose files are gone: three answers" $ withFake defaultSandboxConfig $ \fs mgr -> do
        nobody <- newSessionId
        startFrom mgr nobody img >>= (@?= Left SourceWithoutSandbox)
        never <- newSessionId
        _ <- createRecord mgr never img False
        startFrom mgr never img >>= (@?= Left SourceNotStarted)
        src <- machine fs mgr img "x"
        atomically $ writeTVar fs.fsInstances Map.empty
        startFrom mgr src img >>= \case
            Left (SourceFilesGone _) -> pure ()
            other -> assertFailure (show other)
    , testCase "a lost container: the newest snapshot, and it says what is lost" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "kept"
        _ <- snapshotOf mgr src 2
        edit fs mgr src "gone"
        atomically $ writeTVar fs.fsInstances Map.empty
        new <- started mgr src
        _ <- running mgr new
        fileOf fs mgr new >>= (@?= Just "kept")
        o <- originOf mgr new
        (o.orChangesLost, o.orTurnCount) @?= (True, Just 2)
        takeNotice mgr new >>= (`has` "is lost")
    , testCase "a container that cannot be copied now is an error, never older files" $ withFake defaultSandboxConfig{scDiskQuotaMb = Just 0} $ \fs mgr -> do
        src <- machine fs mgr img "x"
        startFrom mgr src img >>= (@?= Left (StartFailed (SandboxQuotaReached 0)))
    , testCase "a stopped or snapshotted source is not copied again for each start" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img{specIdleThen = Just IdleStop} "prepared"
        _ <- stopNow mgr src (Just 1)
        fmap (.recState) <$> recordOf mgr src >>= (@?= Just SbStopped)
        news <- forM [1 .. 5 :: Int] $ const (started mgr src)
        images fs >>= (@?= 1)
        forM_ news $ \n -> running mgr n >> fileOf fs mgr n >>= (@?= Just "prepared")
        -- once it ran again, it is
        _ <- running mgr src
        edit fs mgr src "changed"
        _ <- stopNow mgr src (Just 2)
        late <- started mgr src
        _ <- running mgr late
        fileOf fs mgr late >>= (@?= Just "changed")
    , testCase "many at once, while retention runs and the source is deleted: each has its copy or a clear answer" $ withFake defaultSandboxConfig{scMaxRunning = 100} $ \fs mgr -> do
        src <- machine fs mgr img{specSnapshotKeep = Just 0} "x"
        results <- fmap concat $ forConcurrently [1 .. 20 :: Int] $ \n ->
            if n == 10
                then [] <$ deleteSandboxes mgr False [src]
                else do
                    r <- startFrom mgr src img
                    _ <- applyRetention mgr src
                    _ <- sweepOrphans mgr
                    pure [r]
        lefts results @?= map (const SourceWithoutSandbox) (lefts results)
        forM_ (rights results) $ \new -> running mgr new >> fileOf fs mgr new >>= (@?= Just "x")
        _ <- deleteSandboxes mgr False (rights results)
        images fs >>= (@?= 0)
    , testCase "the cap holds when sessions start at the same moment" $ withFake defaultSandboxConfig{scMaxRunning = 3} $ \fs mgr -> do
        src <- machine fs mgr img "x"
        news <- forM [1 .. 12 :: Int] $ const (started mgr src)
        results <- mapConcurrently (ensureRunning mgr) news
        length (filter isRight results) @?= 2
        forM_ (lefts results) (@?= SandboxCapReached 3)
        Map.size <$> readTVarIO fs.fsInstances >>= (@?= 3)
        -- one that stops makes room
        _ <- stopNow mgr src Nothing
        Just again <- pure (lookup (Left (SandboxCapReached 3)) (zip results news))
        void (running mgr again)
    , testCase "a fork of its early turns gets the files it started with, never the source's older ones" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "old"
        _ <- snapshotOf mgr src 1
        edit fs mgr src "now"
        new <- started mgr src
        _ <- running mgr new
        _ <- takeNotice mgr new
        edit fs mgr new "later"
        _ <- snapshotOf mgr new 4
        fork <- newSessionId
        Just _ <- forkRecord mgr new fork (Just 2) 4 ReasonFork
        _ <- running mgr fork
        fileOf fs mgr fork >>= (@?= Just "now")
        takeNotice mgr fork >>= (`has` "the source session started with")
    ]

orphanTests :: [TestTree]
orphanTests =
    [ testCase "a snapshot kept for a fork goes with the fork" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "x"
        fork <- newSessionId
        Just _ <- forkRecord mgr src fork Nothing 1 ReasonFork
        deleteSandboxes mgr False [src] >>= (@?= (1, 0))
        images fs >>= (@?= 1)
        deleteSandboxes mgr True [fork] >>= (@?= (0, 1))
        deleteSandboxes mgr False [fork] >>= (@?= (0, 1))
        images fs >>= (@?= 0)
        mgr.smStore.sstSnapshots >>= (@?= [])
    , testCase "deleting the source does not break the new session, before its first run or after" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "x"
        before <- started mgr src
        after <- started mgr src
        _ <- running mgr after
        _ <- deleteSandboxes mgr False [src]
        _ <- sweepOrphans mgr
        _ <- running mgr before
        forM_ [before, after] $ \s -> fileOf fs mgr s >>= (@?= Just "x")
        _ <- deleteSandboxes mgr False [before]
        _ <- running mgr after
        fileOf fs mgr after >>= (@?= Just "x")
        _ <- deleteSandboxes mgr False [after]
        images fs >>= (@?= 0)
    , testCase "deleting the new session leaves the source and its snapshots" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "x"
        new <- started mgr src
        _ <- running mgr new
        _ <- deleteSandboxes mgr False [new]
        images fs >>= (@?= 1)
        _ <- running mgr src
        fileOf fs mgr src >>= (@?= Just "x")
    , testCase "a deleted source's snapshot goes once the new session has enough of its own" $ withFake defaultSandboxConfig{scKeep = 1, scIdleSeconds = 0} $ \fs mgr -> do
        src <- machine fs mgr img "x"
        new <- started mgr src
        _ <- running mgr new
        _ <- deleteSandboxes mgr False [src]
        images fs >>= (@?= 1)
        armIdle mgr new
        idleTick mgr (\_ _ -> pure (Just 1)) >>= (@?= [new])
        images fs >>= (@?= 1)
        rows <- mgr.smStore.sstSnapshots
        map (.snapSession) rows @?= [new]
    , testCase "a living source that never runs again does not keep what the others needed" $ withFake defaultSandboxConfig{scKeep = 1} $ \fs mgr -> do
        src <- machine fs mgr img "0"
        news <- forM [1 .. 6 :: Int] $ \n -> edit fs mgr src (Text.pack (show n)) >> started mgr src
        images fs >>= (@?= 6)
        _ <- deleteSandboxes mgr False news
        images fs >>= (@?= 1)
    , testCase "what an earlier version left is removed by the sweep" $ withFake defaultSandboxConfig $ \fs mgr -> do
        src <- machine fs mgr img "x"
        keeper <- started mgr src
        -- as the earlier versions deleted: the records, not the snapshot
        mapM_ mgr.smStore.sstDelete [src, keeper]
        atomically $ modifyTVar' fs.fsInstances (const Map.empty)
        images fs >>= (@?= 1)
        rep <- sweepOrphans mgr
        length rep.swDropped @?= 1
        images fs >>= (@?= 0)
    , testCase "a chain of twenty, each deleted once the next one started, keeps a few" $ withFake defaultSandboxConfig{scIdleSeconds = 0} $ \fs mgr -> do
        first <- machine fs mgr img "0"
        lastOne <- foldM (step fs mgr) first [1 .. 20 :: Int]
        fileOf fs mgr lastOne >>= (@?= Just "20")
        n <- images fs
        assertBool (show n) (n <= 4)
        _ <- deleteSandboxes mgr False [lastOne]
        images fs >>= (@?= 0)
    ]
  where
    step fs mgr prev n = do
        new <- started mgr prev
        _ <- running mgr new
        fileOf fs mgr new >>= (@?= Just (Text.pack (show (n - 1))))
        edit fs mgr new (Text.pack (show n))
        _ <- deleteSandboxes mgr False [prev]
        pure new

recordTests :: [TestTree]
recordTests =
    [ testCase "a record of an earlier version reads, and one without the new fields is as it was" $ withFake defaultSandboxConfig $ \_ mgr -> do
        sid <- newSessionId
        r <- createRecord mgr sid img False
        let Aeson.Object o = Aeson.toJSON r
        (KeyMap.member "startedFrom" o, KeyMap.member "stoppedAs" o) @?= (False, False)
        Aeson.fromJSON (Aeson.Object o) @?= Aeson.Success r
    , testCase "an SQLite database keeps the origin" $ withSystemTempDirectory "sandbox-origin" $ \dir -> do
        c <- open (dir <> "/s.db")
        fs <- fakeSandbox (SandboxHostId "here") "default"
        st <- mkSqliteSandboxStore c
        mgr <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st
        src <- machine fs mgr img "x"
        new <- started mgr src
        Just r <- recordOf mgr new
        st' <- mkSqliteSandboxStore =<< open (dir <> "/s.db")
        st'.sstGet new >>= (@?= Just r)
        -- with a record that cannot be read, nothing is taken for an orphan
        execute_ c "UPDATE session_sandboxes SET record = '{}'"
        mgr.smStore.sstDelete src
        dropOrphanSnapshots mgr >>= (@?= [])
        execute c "DELETE FROM session_sandboxes WHERE record = ?" (Only ("{}" :: Text))
        length <$> dropOrphanSnapshots mgr >>= (@?= 1)
    ]

-------------------------------------------------------------------------------
-- The runner
-------------------------------------------------------------------------------

withRunner :: [String] -> (FakeSandbox -> SandboxManager -> SessionRunner -> IO [Text] -> IO a) -> IO a
withRunner agents k = withFake defaultSandboxConfig $ \fs mgr -> do
    nodes <- mapM testNode agents
    asked <- newIORef []
    host <- testHost nodes $ \_ c -> do
        modifyIORef' asked (maybe "" (\(UserQuery q _) -> q) c.completeQuery :)
        pure (LlmResponse (Just "ok") Nothing Aeson.Null Nothing, [])
    withSessionRunner host{hostSandbox = Just mgr} $ \runner -> k fs mgr runner (readIORef asked)

agent :: Text -> String -> String
agent slug extra = "{\"slug\": \"" <> Text.unpack slug <> "\"" <> extra <> "}"

boxed :: String
boxed = ", \"sessionSandbox\": {\"image\": \"img\"}"

create :: SessionRunner -> Maybe SessionId -> Text -> Text -> IO (Either RunnerError SessionMeta)
create runner from slug text =
    createSessionOnSandboxOf runner from Nothing Nothing slug (Just (message text)) (Just UntilBlocked) Map.empty noSecurity [] Map.empty Nothing

answered :: SessionRunner -> SessionId -> IO ()
answered runner sid = waitUntil $ do
    (_, active) <- expectRight =<< awaitRun runner sid 0
    Just (sess, meta) <- getSession runner sid
    pure (not active && meta.smStatus == StatusIdle && not (null [() | LlmTurn _ _ <- sess.turns]))

runnerTests :: [TestTree]
runnerTests =
    [ testCase "the files come, the conversation does not, and the model is told" $ withRunner [agent "lead" boxed] $ \fs mgr runner asked -> do
        src <- (.smSessionId) <$> (expectRight =<< create runner Nothing "lead" "the secret plan")
        answered runner src
        edit fs mgr src "installed"
        new <- (.smSessionId) <$> (expectRight =<< create runner (Just src) "lead" "go on")
        answered runner new
        fileOf fs mgr new >>= (@?= Just "installed")
        (q : _) <- asked
        Just q `has` "used before"
        Just q `has` "go on"
        Just (sess, meta) <- getSession runner new
        assertBool "no turn of the source" (not ("secret plan" `Text.isInfixOf` Text.pack (show sess.turns)))
        meta.smParent @?= Nothing
        o <- sessionSandboxOrigin runner new
        fmap (.orSession) o @?= Just src
        -- the source deleted, it goes on
        _ <- expectRight =<< deleteSession runner src DeleteForReal
        _ <- expectRight =<< postMessage runner new (message "more") (Just UntilBlocked) Map.empty
        answered runner new
        fileOf fs mgr new >>= (@?= Just "installed")
    , testCase "start: first-call: told although nothing runs yet" $ withRunner [agent "lead" boxed, agent "late" ", \"sessionSandbox\": {\"image\": \"img\", \"start\": \"first-call\"}"] $ \_ mgr runner asked -> do
        src <- (.smSessionId) <$> (expectRight =<< create runner Nothing "lead" "first")
        answered runner src
        new <- (.smSessionId) <$> (expectRight =<< create runner (Just src) "late" "second")
        answered runner new
        fmap (.recState) <$> recordOf mgr new >>= (@?= Just SbSnapshotted)
        (q : _) <- asked
        Just q `has` "used before"
    , testCase "each refusal has its code, and leaves no session and no record" $
        withRunner [agent "lead" boxed, agent "plain" "", agent "other" ", \"sessionSandbox\": {\"image\": \"other\"}"] $ \fs mgr runner _ -> do
            plain <- (.smSessionId) <$> (expectRight =<< create runner Nothing "plain" "x")
            src <- (.smSessionId) <$> (expectRight =<< create runner Nothing "lead" "x")
            mapM_ (answered runner) [plain, src]
            nobody <- newSessionId
            records <- mgr.smStore.sstSessions
            let refused from slug = either runnerErrorCode (const "created") <$> create runner (Just from) slug "x"
            refused nobody "lead" >>= (@?= "unknown_session")
            refused nobody "plain" >>= (@?= "unknown_session")
            refused src "plain" >>= (@?= "agent_without_sandbox")
            refused plain "lead" >>= (@?= "source_without_sandbox")
            refused src "other" >>= (@?= "sandbox_mismatch")
            atomically $ writeTVar fs.fsInstances Map.empty
            refused src "lead" >>= (@?= "source_sandbox_gone")
            mgr.smStore.sstSessions >>= (@?= records)
            length <$> listSessions runner allSessionsQuery >>= (@?= 2)
    , testCase "a creation that fails after the copy gives it back" $
        withRunner [agent "lead" boxed, agent "asks" (boxed <> ", \"parameters\": [{\"name\": \"tenant\", \"scope\": \"session\", \"required\": true}]")] $ \fs mgr runner _ -> do
            src <- (.smSessionId) <$> (expectRight =<< create runner Nothing "lead" "x")
            answered runner src
            either runnerErrorCode (const "created") <$> create runner (Just src) "asks" "x" >>= (@?= "params_required")
            Set.toList <$> mgr.smStore.sstSessions >>= (@?= [src])
            _ <- expectRight =<< deleteSession runner src DeleteForReal
            images fs >>= (@?= 0)
    , testCase "a run refused at the cap names the session, which a resume starts later" $ withFake defaultSandboxConfig{scMaxRunning = 1} $ \fs mgr -> do
        node <- testNode (agent "lead" boxed)
        host <- testHost [node] $ \_ _ -> pure (LlmResponse (Just "ok") Nothing Aeson.Null Nothing, [])
        withSessionRunner host{hostSandbox = Just mgr} $ \runner -> do
            src <- (.smSessionId) <$> (expectRight =<< create runner Nothing "lead" "x")
            answered runner src
            edit fs mgr src "f"
            create runner (Just src) "lead" "y" >>= \case
                Left e@(CreatedNotRunning new _) -> do
                    runnerErrorCode e @?= "sandbox_failed"
                    Just (runnerErrorMessage e) `has` "--session-sandbox-max-running"
                    Just (runnerErrorMessage e) `has` "resume"
                    _ <- expectRight =<< stopSessionSandbox runner src
                    _ <- expectRight =<< resume runner new UntilBlocked Map.empty
                    answered runner new
                    fileOf fs mgr new >>= (@?= Just "f")
                other -> assertFailure (either (show . runnerErrorCode) (const "created") other)
    ]

-------------------------------------------------------------------------------
-- Podman
-------------------------------------------------------------------------------

podmanTests :: [TestTree]
podmanTests =
    [ testCase "installed in one, there in two others that do not share, after the first is gone; the environment stays behind" $ withPodman $ \mgr b -> do
        let spec = defaultSandboxSpec testImage
            out s argv = (\(c, o, e) -> (c, o, e)) <$> execIn mgr s argv
        src <- newSessionId
        _ <- createRecord mgr src spec False
        (c, _, e) <- out src ["sh", "-c", "printf '#!/bin/sh\\necho it works\\n' > /usr/local/bin/mine && chmod +x /usr/local/bin/mine && echo shm > /dev/shm/x"]
        (c, e) @?= (ExitSuccess, "")
        news <- forConcurrently [1, 2 :: Int] $ \_ -> startFrom mgr src spec >>= either (assertFailure . show) pure
        _ <- deleteSandboxes mgr False [src]
        forM_ news $ \n -> out n ["mine"] >>= (@?= (ExitSuccess, "it works\n", ""))
        [x, y] <- pure news
        _ <- out x ["sh", "-c", "echo changed > /usr/local/bin/mine"]
        out y ["mine"] >>= (@?= (ExitSuccess, "it works\n", ""))
        (gone, _, _) <- out y ["cat", "/dev/shm/x"]
        assertBool "shared memory is not copied" (gone /= ExitSuccess)
        -- its size is known, so a limit can refuse it
        Just r <- recordOf mgr y
        rows <- mgr.smStore.sstSnapshots
        [row] <- pure [s | s <- rows, Just s.snapId == r.recSnapshot]
        adds <- b.sbSnapshotAdds (SnapshotRef row.snapBackend row.snapHost row.snapRef) spec
        assertBool (show adds) (maybe False (\n -> n > 0 && n < 1000000) adds)
        _ <- deleteSandboxes mgr False news
        mgr.smStore.sstSnapshots >>= (@?= [])
        b.sbSnapshotExists (SnapshotRef row.snapBackend row.snapHost row.snapRef) >>= (@?= False)
    ]

