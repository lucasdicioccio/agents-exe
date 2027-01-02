{-# LANGUAGE LambdaCase #-}

{- | Exporting a snapshot of a sandbox ("System.Agents.SessionSandbox.Export")
while the sandbox goes on, is cleaned up or is deleted. The in-memory fake
stands for podman's store, and a shell command for @podman save@.
-}
module SessionSandboxExportTests where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (try)
import Control.Monad (forM_, void)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Session.Types (SessionId, newSessionId)
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Export
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Podman (defaultPodmanConfig, podmanBackend)
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.Tools.ScriptRuntime (Launch (..))

tests :: TestTree
tests =
    testGroup
        "export of a sandbox's snapshot"
        [ testCase "the newest snapshot of a stopped sandbox, and nothing is left" wholeTest
        , testCase "refusals: off, none, unsaved, shared, another host, too large" refusalsTest
        , testCase "a snapshot is named by its id, and only one of the session's own" namedTest
        , testCase "retention, a sweep and the session's deletion leave what is being read" keptTest
        , testCase "what a crash leaves of an export is swept, once it is old" notedTest
        , testCase "as many at once as allowed" busyTest
        , testCase "a command that fails: refused at the start, broken halfway" failingTest
        , testCase "more bytes than the limit allows end it" cappedTest
        , testCase "the reader goes away: the command ends with its children, its directory goes" goneTest
        , testCase "podman's command: one image, and no large file on the way" commandTest
        ]

limits :: ExportLimits
limits = ExportLimits (64 * 1024 * 1024) 1

-- | A manager that exports with this shell command (the snapshot's name is @$1@).
withExports :: Maybe ExportLimits -> String -> (FakeSandbox -> SandboxManager -> IO a) -> IO a
withExports allowed script k = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    store <- mkMemorySandboxStore
    let backend = fs.fsBackend{sbSaveSnapshot = \ref _ -> Launch "sh" ["-c", script, "save", Text.unpack ref.snName] [] Nothing}
    newSandboxManager defaultSandboxConfig{scExport = allowed, scKeep = 1} (singleHost backend) store >>= k fs

session :: SandboxManager -> IO SessionId
session mgr = do
    sid <- newSessionId
    void (createRecord mgr sid (defaultSandboxSpec "img") False)
    ensureRunning mgr sid >>= either (assertFailure . show) (const (pure sid))

snapshot :: SandboxManager -> SessionId -> IO SnapshotRow
snapshot mgr sid = snapshotNow mgr sid ReasonManual Nothing 1 >>= either (assertFailure . show) pure

stopped :: SandboxManager -> IO SessionId
stopped mgr = do
    sid <- session mgr
    sid <$ (stopNow mgr sid (Just 1) >>= either (assertFailure . show) pure)

content :: SnapshotExport -> IO Char8.ByteString
content ex = go []
  where
    go acc = ex.seNext >>= \c -> if Char8.null c then pure (Char8.concat (reverse acc)) else go (c : acc)

refusal :: SandboxManager -> SessionId -> Maybe Text -> IO Text
refusal mgr sid asked = withSnapshotExport mgr sid asked content >>= either (pure . exportCode) (\c -> assertFailure ("exported: " <> show c))

names :: FakeSandbox -> IO [Text]
names fs = Map.keys <$> readTVarIO fs.fsSnapshots

wholeTest :: Assertion
wholeTest = withExports (Just limits) "echo \"$1\"; head -c 200000 /dev/zero" $ \fs mgr -> do
    sid <- stopped mgr
    before <- names fs
    Right (image, got, during) <- withSnapshotExport mgr sid Nothing $ \ex -> (,,) ex.seImage <$> content ex <*> names fs
    Char8.takeWhile (/= '\n') got @?= Char8.pack (Text.unpack image)
    Char8.length got @?= Text.length image + 1 + 200000
    length during @?= length before + 1
    names fs >>= (@?= before)
    noted <- mgr.smStore.sstMadeNames
    assertBool (show noted) (not (any ("export-" `Text.isInfixOf`) (Map.keys noted)))
    readTVarIO mgr.smExports >>= (@?= 0)

refusalsTest :: Assertion
refusalsTest = do
    withExports Nothing "echo no" $ \_ mgr -> do
        sid <- stopped mgr
        refusal mgr sid Nothing >>= (@?= "sandbox_export_disabled")
    withExports (Just limits) "echo no" $ \fs mgr -> do
        nobody <- newSessionId
        refusal mgr nobody Nothing >>= (@?= "no_sandbox")
        fresh <- newSessionId
        void (createRecord mgr fresh (defaultSandboxSpec "img") False)
        refusal mgr fresh Nothing >>= (@?= "no_snapshot")
        sid <- session mgr
        void (snapshot mgr sid)
        refusal mgr sid Nothing >>= (@?= "sandbox_running")
        Just r <- recordOf mgr sid
        mgr.smStore.sstPut sid r{recState = SbStopped}
        refusal mgr sid Nothing >>= (@?= "snapshot_outdated")
        helper <- newSessionId
        void (createSharedRecord mgr helper sid)
        refusal mgr helper Nothing >>= (@?= "sandbox_shared")
        mgr.smStore.sstPut sid r{recHost = SandboxHostId "there"}
        refusal mgr sid Nothing >>= (@?= "sandbox_elsewhere")
        lost <- stopped mgr
        Just l <- recordOf mgr lost
        forM_ l.recSnapshot $ \i -> do
            rows <- mgr.smStore.sstSnapshots
            forM_ [s | s <- rows, s.snapId == i] $ \s -> do
                mgr.smStore.sstPutSnapshot s{snapHost = SandboxHostId "there"}
                refusal mgr lost (Just i) >>= (@?= "sandbox_elsewhere")
                mgr.smStore.sstPutSnapshot s{snapSizeBytes = Just (65 * 1024 * 1024)}
                refusal mgr lost Nothing >>= (@?= "sandbox_export_too_large")
                mgr.smStore.sstPutSnapshot s
                atomically $ modifyTVar' fs.fsSnapshots (Map.delete s.snapRef)
                refusal mgr lost Nothing >>= (@?= "snapshot_gone")

namedTest :: Assertion
namedTest = withExports (Just limits) "echo \"$1\"" $ \_ mgr -> do
    sid <- session mgr
    row <- snapshot mgr sid
    other <- session mgr
    theirs <- snapshot mgr other
    -- while it runs, by its id
    withSnapshotExport mgr sid (Just row.snapId) (pure . (.snapId) . (.seSnapshot)) >>= either (assertFailure . show) (@?= row.snapId)
    forM_ [theirs.snapId, theirs.snapRef, row.snapRef, "img", "docker.io/library/alpine:3", "", "--help"] $ \n ->
        refusal mgr sid (Just n) >>= (@?= "unknown_snapshot")
    -- a fork starts from a snapshot of the other one: it is its own too
    fork <- newSessionId
    Just (forked, _) <- forkRecord mgr sid fork Nothing 1 ReasonFork
    withSnapshotExport mgr fork Nothing (pure . Just . (.snapId) . (.seSnapshot)) >>= either (assertFailure . show) (@?= forked.recSnapshot)

keptTest :: Assertion
keptTest = withExports (Just limits) "echo start; sleep 0.5; echo end" $ \fs mgr -> do
    sid <- session mgr
    row <- snapshot mgr sid
    Right (got, during) <- withSnapshotExport mgr sid (Just row.snapId) $ \ex -> do
        first <- ex.seNext
        -- the session goes on, and its newer snapshots push this one out
        void (snapshot mgr sid) >> void (snapshot mgr sid)
        void (applyRetention mgr sid)
        kept <- names fs
        assertBool (show kept) (row.snapRef `notElem` kept)
        void (deleteSandboxes mgr False [sid])
        void (sweepOrphans mgr)
        rest <- content ex
        (,) (first <> rest) <$> names fs
    got @?= "start\nend\n"
    length during @?= 1
    names fs >>= (@?= [])

notedTest :: Assertion
notedTest = withExports (Just limits) "echo x" $ \fs mgr -> do
    sid <- stopped mgr
    before <- names fs
    old <- addUTCTime (negate (orphanAge + 1)) <$> getCurrentTime
    Right () <- withSnapshotExport mgr sid Nothing $ \_ -> do
        -- one that a crash left is swept once it is old
        void (sweepOrphans mgr)
        names fs >>= (@?= length before + 1) . length
        noted <- Map.keys <$> mgr.smStore.sstMadeNames
        forM_ noted $ \n -> mgr.smStore.sstMade n old
        void (sweepOrphans mgr)
        names fs >>= (@?= before)
    pure ()

busyTest :: Assertion
busyTest = withExports (Just limits) "echo x" $ \_ mgr -> do
    sid <- stopped mgr
    Right () <- withSnapshotExport mgr sid Nothing $ \_ -> refusal mgr sid Nothing >>= (@?= "sandbox_export_busy")
    void (withSnapshotExport mgr sid Nothing content >>= either (assertFailure . show) pure)

failingTest :: Assertion
failingTest = do
    withExports (Just limits) "echo oops >&2; exit 3" $ \fs mgr -> do
        sid <- stopped mgr
        before <- names fs
        withSnapshotExport mgr sid Nothing content >>= \case
            Left e -> do
                exportCode e @?= "sandbox_failed"
                assertBool (show e) ("oops" `Text.isInfixOf` exportText e)
            Right c -> assertFailure (show c)
        names fs >>= (@?= before)
    withExports (Just limits) "true" $ \_ mgr -> do
        sid <- stopped mgr
        refusal mgr sid Nothing >>= (@?= "sandbox_failed")
    withExports (Just limits) "echo begun; sleep 0.2; exit 4" $ \fs mgr -> do
        sid <- stopped mgr
        before <- names fs
        try (withSnapshotExport mgr sid Nothing content) >>= \case
            Left (ExportBroken why) -> assertBool (Text.unpack why) ("4" `Text.isInfixOf` why)
            Right r -> assertFailure (show r)
        names fs >>= (@?= before)
        readTVarIO mgr.smExports >>= (@?= 0)

cappedTest :: Assertion
cappedTest = withExports (Just (ExportLimits 1000 1)) "exec cat /dev/zero" $ \_ mgr -> do
    sid <- stopped mgr
    try (withSnapshotExport mgr sid Nothing (\ex -> let go = ex.seNext >> go in go :: IO ())) >>= \case
        Left (ExportBroken why) -> assertBool (Text.unpack why) ("max-mb" `Text.isInfixOf` why)
        Right r -> assertFailure (show r)

goneTest :: Assertion
goneTest = withExports (Just limits) "echo $$; echo \"$TMPDIR\"; sleep 300 & echo $!; cat /dev/zero" $ \fs mgr -> do
    sid <- stopped mgr
    before <- names fs
    Right (pids, dir) <- withSnapshotExport mgr sid Nothing $ \ex -> do
        threadDelay 200000
        let enough acc = if length (Char8.lines acc) > 3 || Char8.length acc > 1000 then pure acc else ex.seNext >>= enough . (acc <>)
        enough "" >>= \got -> case take 3 (Char8.lines got) of
            [a, d, c] -> do
                let dir = Char8.unpack d
                doesDirectoryExist dir >>= assertBool "a directory of its own"
                pure ([Char8.unpack a, Char8.unpack c], dir)
            other -> assertFailure (show other)
    doesDirectoryExist dir >>= assertBool "its directory is gone" . not
    forM_ pids $ \pid -> do
        -- one that waits to be reaped is over too
        (code, state, _) <- readProcessWithExitCode "ps" ["-o", "stat=", "-p", pid] ""
        assertBool (pid <> " still runs: " <> state) (code /= ExitSuccess || take 1 state == "Z")
    names fs >>= (@?= before)

commandTest :: Assertion
commandTest = do
    let b = podmanBackend (defaultPodmanConfig (SandboxHostId "here"))
        Launch cmd args _ _ = b.sbSaveSnapshot (SnapshotRef "podman" (SandboxHostId "here") "localhost/agents-exe/export-x:y") (10 * 512)
    cmd @?= "sh"
    drop 3 args @?= ["10", "podman", "save", "--format", "docker-archive", "localhost/agents-exe/export-x:y"]
    (code, _, _) <- readProcessWithExitCode cmd (take 3 args <> ["10", "sh", "-c", "f=$(mktemp) && head -c 6000 /dev/zero > \"$f\"; r=$?; rm -f \"$f\"; exit $r"]) ""
    assertBool "a file over the limit fails" (code /= ExitSuccess)
