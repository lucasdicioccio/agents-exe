{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Several servers on one machine: each removes only the containers and
snapshots that its own store made ("System.Agents.SessionSandbox.Ownership").

The in-memory fake stands for the machine's podman, which every server sees.
A server is a manager on a SQLite file of its own.
-}
module SessionSandboxOwnershipTests where

import Control.Concurrent.STM
import Control.Exception (bracket, finally)
import Control.Monad (forM_, void)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import Database.SQLite.Simple (execute_, withConnection)
import System.Directory (copyFile, createDirectory, findExecutable, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Session.Types (Session (..), SessionId (..), newSessionId, newTurnId)
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Ownership
import System.Agents.SessionSandbox.Podman
import System.Agents.SessionSandbox.RunFile
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store

tests :: TestTree
tests =
    testGroup
        "session sandboxes of several servers"
        [ twoStoresTests
        , upgradeTests
        , orphanTests
        , copyTests
        , neverForcedTests
        , runTests
        , podmanTests
        ]

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

type Machine = FakeSandbox

withMachine :: (Machine -> FilePath -> IO a) -> IO a
withMachine k = withSystemTempDirectory "sandbox-ownership" $ \dir -> do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    k fs dir

-- | A server on this machine and database, as it is before 'reconcile'.
withServer :: Machine -> FilePath -> (SandboxManager -> IO a) -> IO a
withServer fs db k = withConnection db $ \conn -> do
    st <- mkSqliteSandboxStore conn
    k =<< newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st

spec :: SandboxSpec
spec = defaultSandboxSpec "img"

-- | A session whose container runs, with a file in it.
runningSession :: Machine -> SandboxManager -> IO (SessionId, Text)
runningSession fs mgr = do
    sid <- newSessionId
    void (createRecord mgr sid spec False)
    inst <- started mgr sid
    fakeWrite fs inst "/work/f" "precious" >>= (@?= True)
    pure (sid, inst)

started :: SandboxManager -> SessionId -> IO Text
started mgr sid = ensureRunning mgr sid >>= either (assertFailure . show) (pure . (.irName))

snapshotOf :: SandboxManager -> SessionId -> IO SnapshotRow
snapshotOf mgr sid = snapshotNow mgr sid ReasonManual Nothing 1 >>= either (assertFailure . show) pure

containers, images :: Machine -> IO [Text]
containers fs = Map.keys <$> readTVarIO fs.fsInstances
images fs = Map.keys <$> readTVarIO fs.fsSnapshots

-- | Everything on the machine, files included.
everything :: Machine -> IO (Map.Map Text FakeBox, Map.Map Text (Map.Map FilePath Text))
everything fs = (,) <$> readTVarIO fs.fsInstances <*> readTVarIO fs.fsSnapshots

putContainer :: Machine -> Text -> Maybe Text -> IO ()
putContainer fs name store =
    atomically $ modifyTVar' fs.fsInstances (Map.insert name (FakeBox True Map.empty Nothing ((labelHost, "here") : [(labelStore, s) | Just s <- [store]])))

putSnapshot :: Machine -> Text -> Maybe Text -> IO ()
putSnapshot fs name store = atomically $ do
    modifyTVar' fs.fsSnapshots (Map.insert name Map.empty)
    modifyTVar' fs.fsSnapshotLabels (Map.insert name ((labelHost, "here") : [(labelStore, s) | Just s <- [store]]))

-- | Let this much time pass for what a store noted.
age :: SandboxManager -> IO ()
age mgr = do
    old <- addUTCTime (negate (orphanAge + 1)) <$> getCurrentTime
    names <- Map.keys <$> mgr.smStore.sstMadeNames
    forM_ names $ \n -> mgr.smStore.sstMade n old

labelOf :: Machine -> Text -> IO (Maybe Text)
labelOf fs name = (>>= lookup labelStore . (.fbLabels)) . Map.lookup name <$> readTVarIO fs.fsInstances

stateIn :: SandboxManager -> SessionId -> IO (Maybe SandboxState)
stateIn mgr sid = fmap (.recState) <$> recordOf mgr sid

-------------------------------------------------------------------------------
-- Two servers, two databases
-------------------------------------------------------------------------------

twoStoresTests :: TestTree
twoStoresTests =
    testGroup
        "two databases on one machine"
        [ testCase "a second server, on an empty database, removes nothing of the first" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                (sid, inst) <- runningSession fs a
                row <- snapshotOf a sid
                (idle, _) <- runningSession fs a
                void (stopNow a idle (Just 1))
                age a
                before <- everything fs
                withServer fs (dir </> "b.db") $ \b -> do
                    assertBool "ids differ" (smStoreId a /= smStoreId b)
                    rep <- reconcile b
                    (rep.rrRemovedInstances, rep.rrDroppedSnapshots, rep.rrKept) @?= ([], [], [])
                    sweepOrphans b >>= (@?= Sweep [] [] [] [])
                everything fs >>= (@?= before)
                -- and the first one goes on
                rep <- reconcile a
                (rep.rrAdopted, rep.rrLost) @?= ([sid], [])
                fakeFileOf fs inst "/work/f" >>= (@?= Just "precious")
                assertBool "its snapshot" . elem row.snapRef =<< images fs
                again <- started a idle
                fakeFileOf fs again "/work/f" >>= (@?= Just "precious")
        , testCase "each cleans up its own orphans, at any order of starts" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> withServer fs (dir </> "b.db") $ \b -> do
                (_, ia) <- runningSession fs a
                (sb, ib) <- runningSession fs b
                b.smStore.sstDelete sb
                mapM_ age [a, b]
                (.rrRemovedInstances) <$> reconcile a >>= (@?= [])
                (.rrRemovedInstances) <$> reconcile b >>= (@?= [ib])
                containers fs >>= (@?= [ia])
        , testCase "two processes on one database: what the other is making is left, its sandboxes are adopted" $ withMachine $ \fs dir -> do
            let db = dir </> "a.db"
            withServer fs db $ \a -> do
                (sid, _) <- runningSession fs a
                gone <- newSessionId
                -- made by a, and not recorded yet
                atomically $ modifyTVar' fs.fsInstances (Map.insert "agents-probe-1" (FakeBox True Map.empty Nothing [(labelHost, "here"), (labelStore, smStoreId a)]))
                getCurrentTime >>= a.smStore.sstMade (instanceKey "agents-probe-1")
                let ref = snapName gone
                putSnapshot fs ref (Just (smStoreId a))
                getCurrentTime >>= a.smStore.sstMade (snapshotKey ref)
                before <- everything fs
                withServer fs db $ \a2 -> do
                    smStoreId a2 @?= smStoreId a
                    rep <- reconcile a2
                    (rep.rrAdopted, rep.rrLost, rep.rrRemovedInstances, rep.rrDroppedSnapshots) @?= ([sid], [], [], [])
                    everything fs >>= (@?= before)
        , testCase "a shutdown leaves a sandbox that another server runs a session in" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                (theirs, i1) <- runningSession fs a
                (mine, i2) <- runningSession fs a
                shutdownSandboxes a (\s _ -> pure (s == theirs)) 10
                containers fs >>= (@?= [i1])
                stateIn a theirs >>= (@?= Just SbRunning)
                stateIn a mine >>= (@?= Just SbSnapshotted)
                assertBool "two containers" (i1 /= i2)
        ]

snapName :: SessionId -> Text
snapName (SessionId u) = UUID.toText u <> ":snap_000000000000"

-------------------------------------------------------------------------------
-- From an earlier version
-------------------------------------------------------------------------------

upgradeTests :: TestTree
upgradeTests =
    testGroup
        "sandboxes of an earlier version"
        [ testCase "the server whose database knows them finds, uses and removes them" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                (sid, inst) <- runningSession fs a
                (other, i2) <- runningSession fs a
                row <- snapshotOf a sid
                asLegacy fs a
                rep <- reconcile a
                (length rep.rrAdopted, rep.rrLost, rep.rrKept) @?= (2, [], [])
                -- used as it is, then snapshotted under the store's own label
                started a sid >>= (@?= inst)
                void (stopNow a sid (Just 2))
                containers fs >>= (@?= [i2])
                again <- started a sid
                labelOf fs again >>= (@?= Just (smStoreId a))
                fakeFileOf fs again "/work/f" >>= (@?= Just "precious")
                -- its sessions are deleted as before
                deleteSandboxes a False [other] >>= (@?= (1, 0))
                n <- length <$> a.smStore.sstSnapshots
                void (deleteSandboxes a False [sid])
                (n, row.snapSession) @?= (2, sid)
                everything fs >>= (@?= (Map.empty, Map.empty))
        , testCase "one that no record names is kept, and said, with the command that removes it" $ withMachine $ \fs dir ->
            withServer fs (dir </> "b.db") $ \b -> do
                gone <- newSessionId
                putContainer fs "agents-x" (Just "default")
                putContainer fs "agents-y" Nothing
                putContainer fs "agents-z" (Just "agents-exe-run")
                putSnapshot fs (snapName gone) (Just "default")
                before <- everything fs
                rep <- reconcile b
                everything fs >>= (@?= before)
                (rep.rrRemovedInstances, rep.rrDroppedSnapshots) @?= ([], [])
                map (.ksContainers) rep.rrKept @?= [["agents-x", "agents-y", "agents-z"]]
                concatMap keptCommands rep.rrKept @?= ["podman rm -f agents-x agents-y agents-z", "podman rmi " <> snapName gone]
        ]
  where
    -- as if everything there had been made by an earlier version
    asLegacy :: Machine -> SandboxManager -> IO ()
    asLegacy fs mgr = do
        atomically $ do
            modifyTVar' fs.fsInstances (Map.map (\b -> b{fbLabels = [(labelHost, "here"), (labelStore, "default")]}))
            modifyTVar' fs.fsSnapshotLabels (Map.map (const [(labelHost, "here"), (labelStore, "default")]))
        mapM_ mgr.smStore.sstForget . Map.keys =<< mgr.smStore.sstMadeNames

-------------------------------------------------------------------------------
-- Orphans of one's own
-------------------------------------------------------------------------------

orphanTests :: TestTree
orphanTests =
    testGroup
        "orphans"
        [ testCase "what a crash left is removed once it is old enough, a snapshot of a live session is kept" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                (sid, inst) <- runningSession fs a
                gone <- newSessionId
                Right probe <- noted a (InstanceRef "fake" (SandboxHostId "here") "agents-probe-1")
                forM_ [sid, gone] $ \s -> do
                    putSnapshot fs (snapName s) (Just (smStoreId a))
                    getCurrentTime >>= a.smStore.sstMade (snapshotKey (snapName s))
                sweepOrphans a >>= (@?= ([], [])) . \s -> (s.swRemoved, s.swDropped)
                age a
                sw <- sweepOrphans a
                (sw.swRemoved, sw.swDropped, sw.swWanted, sw.swKept) @?= ([probe.irName], [snapName gone], [snapName sid], [])
                containers fs >>= (@?= [inst])
                images fs >>= (@?= [snapName sid])
        , testCase "one with this store's label that the store did not note is kept" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                putContainer fs "debug" (Just (smStoreId a))
                rep <- reconcile a
                (rep.rrRemovedInstances, map (.ksContainers) rep.rrKept) @?= ([], [["debug"]])
        , testCase "a container that could not be removed with its session is swept later" $ withMachine $ \fs dir ->
            withConnection (dir </> "a.db") $ \conn -> do
                st <- mkSqliteSandboxStore conn
                stuck <- newTVarIO True
                let b = fs.fsBackend{sbRemove = \r -> readTVarIO stuck >>= \s -> if s then pure (Left (SandboxFailed "remove" "busy")) else fs.fsBackend.sbRemove r}
                a <- newSandboxManager defaultSandboxConfig (singleHost b) st
                (sid, inst) <- runningSession fs a
                deleteSandboxes a False [sid] >>= (@?= (0, 0))
                stateIn a sid >>= (@?= Nothing)
                atomically (writeTVar stuck False)
                age a
                (.swRemoved) <$> sweepOrphans a >>= (@?= [inst])
        , testCase "a record that this version cannot read keeps its container and its snapshots" $ withMachine $ \fs dir -> do
            let db = dir </> "a.db"
            withServer fs db $ \a -> do
                (sid, _) <- runningSession fs a
                void (snapshotOf a sid)
                age a
                withConnection db $ \c -> execute_ c "UPDATE session_sandboxes SET record = '{\"of\": \"a later version\"}'" >> execute_ c "DELETE FROM sandbox_snapshots"
                before <- everything fs
                rep <- reconcile a
                (rep.rrRemovedInstances, rep.rrDroppedSnapshots) @?= ([], [])
                everything fs >>= (@?= before)
        , testCase "a backend that does not answer gives nothing up" $ withMachine $ \fs dir ->
            withConnection (dir </> "a.db") $ \conn -> do
                st <- mkSqliteSandboxStore conn
                let b = fs.fsBackend{sbInstanceLabels = \_ -> pure (LabelsUnknown "podman hangs"), sbStatus = \_ -> pure InstanceUnknown}
                a <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st
                (sid, inst) <- runningSession fs a
                age a
                deaf <- newSandboxManager defaultSandboxConfig (singleHost b) st
                rep <- reconcile deaf
                (rep.rrLost, rep.rrRemovedInstances) @?= ([], [])
                Just r <- recordOf a sid
                r.recInstance @?= Just (InstanceRef "fake" (SandboxHostId "here") inst)
                a.smStore.sstPut sid r{recState = SbFailed}
                ensureRunning deaf sid >>= assertBool "refused" . either (const True) (const False)
                fakeFileOf fs inst "/work/f" >>= (@?= Just "precious")
        ]
  where
    -- made through the manager's backend, as a probe is, and left behind
    noted :: SandboxManager -> InstanceRef -> IO (Either SandboxError InstanceRef)
    noted a ref = case a.smHosts.shBackend a.smHosts.shLocal of
        Just b -> b.sbCreate ref.irName spec [] Nothing
        Nothing -> assertFailure "no backend"

-------------------------------------------------------------------------------
-- Copies of a database
-------------------------------------------------------------------------------

copyTests :: TestTree
copyTests =
    testGroup
        "a copied, moved or restored database"
        [ testCase "a server on a copy leaves the original's containers and snapshots, even of sessions both know" $ withMachine $ \fs dir -> do
            let db = dir </> "a.db"
                db' = dir </> "copy.db"
            (s1, i1, s2, i2) <- withServer fs db $ \a -> do
                (s1, i1) <- runningSession fs a
                (s2, i2) <- runningSession fs a
                void (snapshotOf a s2)
                age a
                pure (s1, i1, s2, i2)
            copyFile db db'
            before <- everything fs
            said <- newIORef []
            withServer fs db' $ \c -> do
                setKeptReporter c (\k -> modifyIORef' said (k :))
                rep <- reconcile c
                assertBool "a new id" (isJust rep.rrCopyOf && rep.rrCopyOf /= Just rep.rrStoreId)
                (rep.rrAdopted, length rep.rrLost, rep.rrRemovedInstances) @?= ([], 2, [])
                everything fs >>= (@?= before)
                -- its sessions run in containers of their own
                j1 <- started c s1
                j2 <- started c s2
                assertBool "other containers" (all (`notElem` [i1, i2]) [j1, j2])
                fakeFileOf fs j2 "/work/f" >>= (@?= Just "precious")
                void (stopNow c s1 (Just 3))
                void (deleteSandboxes c False [s1, s2])
                everything fs >>= (@?= before)
            names <- concatMap (.ksContainers) <$> readIORef said
            -- they are in use: no command that removes them
            concatMap keptCommands <$> readIORef said >>= (@?= [])
            assertBool (show names) (i1 `elem` names && i2 `elem` names)
            -- opened again, the copy keeps the id it got; the original never lost its own
            withServer fs db' $ \c -> c.smStore.sstIdentity.siCopyOf @?= Nothing
            withServer fs db $ \a -> do
                a.smStore.sstIdentity.siCopyOf @?= Nothing
                length . (.rrAdopted) <$> reconcile a >>= (@?= 2)
        , testCase "a database that moved is the same store: renamed, or copied and the old one removed" $ withMachine $ \fs dir -> do
            createDirectory (dir </> "new")
            i <- withServer fs (dir </> "a.db") $ \a -> smStoreId a <$ runningSession fs a
            renameFile (dir </> "a.db") (dir </> "b.db")
            withServer fs (dir </> "b.db") $ \b -> smStoreId b @?= i
            copyFile (dir </> "b.db") (dir </> "new" </> "c.db")
            removeFile (dir </> "b.db")
            withServer fs (dir </> "new" </> "c.db") $ \c -> do
                smStoreId c @?= i
                length . (.rrAdopted) <$> reconcile c >>= (@?= 1)
        , testCase "a backup restored in place: what was made since is kept, and said" $ withMachine $ \fs dir -> do
            let db = dir </> "a.db"
            (old, _) <- withServer fs db (runningSession fs)
            copyFile db (dir </> "backup.db")
            (_, newer) <- withServer fs db $ \a -> runningSession fs a <* age a
            removeFile db
            copyFile (dir </> "backup.db") db
            withServer fs db $ \a -> do
                age a
                rep <- reconcile a
                (rep.rrAdopted, rep.rrRemovedInstances, map (.ksContainers) rep.rrKept) @?= ([old], [], [[newer]])
                assertBool "still there" . elem newer =<< containers fs
        ]

-------------------------------------------------------------------------------
-- Never forced
-------------------------------------------------------------------------------

neverForcedTests :: TestTree
neverForcedTests =
    testGroup
        "a container is not lost to something else"
        [ testCase "a deleted session's snapshot that a fork's container uses stays until it is free" $ withMachine $ \fs dir ->
            withServer fs (dir </> "a.db") $ \a -> do
                (src, _) <- runningSession fs a
                row <- snapshotOf a src
                fork <- newSessionId
                void (forkRecord a src fork (Just 1) 1 ReasonFork)
                forked <- started a fork
                -- the fork's own snapshot: nothing points at the source's now
                newer <- snapshotOf a fork
                deleteSandboxes a False [src] >>= (@?= (1, 0))
                containers fs >>= (@?= [forked])
                assertBool "image" . elem row.snapRef =<< images fs
                age a
                (.swDropped) <$> sweepOrphans a >>= (@?= [])
                void (stopNow a fork (Just 2))
                age a
                (.swDropped) <$> sweepOrphans a >>= (@?= [row.snapRef])
                assertBool "the fork's" . elem newer.snapRef =<< images fs
        , testCase "a stopped container that does not start keeps its files" $ withMachine $ \fs dir ->
            withConnection (dir </> "a.db") $ \conn -> do
                st <- mkSqliteSandboxStore conn
                broken <- newTVarIO False
                let b = fs.fsBackend{sbStart = \r -> readTVarIO broken >>= \x -> if x then pure (Left (SandboxFailed "start" "no such device")) else fs.fsBackend.sbStart r}
                a <- newSandboxManager defaultSandboxConfig (singleHost b) st
                (sid, inst) <- runningSession fs a
                void (b.sbStop (InstanceRef "fake" (SandboxHostId "here") inst))
                void (reconcile a)
                atomically (writeTVar broken True)
                ensureRunning a sid >>= (@?= Left (SandboxFailed "start" "no such device"))
                fakeFileOf fs inst "/work/f" >>= (@?= Just "precious")
                atomically (writeTVar broken False)
                started a sid >>= (@?= inst)
        ]

-------------------------------------------------------------------------------
-- agents-exe run
-------------------------------------------------------------------------------

runTests :: TestTree
runTests =
    testGroup
        "agents-exe run"
        [ testCase "a session file keeps its store id; a copy of it gets another, and another container" $ withMachine $ \fs dir -> do
            let file = dir </> "s.json"
                run path k = openRunStore (Just path) >>= either assertFailure (\st -> newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st >>= k)
            sid <- newSessionId
            tid <- newTurnId
            let save :: SandboxManager -> FilePath -> IO ()
                save mgr path = writeSessionWithSandbox mgr.smStore path (Session [] sid Nothing tid (Just 1) Nothing 0 Nothing)
            (i, inst) <- run file $ \mgr -> do
                void (createRecord mgr sid spec False)
                inst <- started mgr sid
                void (fakeWrite fs inst "/work/f" "precious")
                save mgr file
                pure (smStoreId mgr, inst)
            labelOf fs inst >>= (@?= Just i)
            run file $ \mgr -> do
                smStoreId mgr @?= i
                started mgr sid >>= (@?= inst)
            copyFile file (dir </> "copy.json")
            run (dir </> "copy.json") $ \mgr -> do
                assertBool "another id" (smStoreId mgr /= i)
                other <- started mgr sid
                assertBool "another container" (other /= inst)
                void (deleteSandboxes mgr False [sid])
            fakeFileOf fs inst "/work/f" >>= (@?= Just "precious")
        , testCase "a second run on a file whose first run has not ended does not take its container" $ withMachine $ \fs _ -> do
            sid <- newSessionId
            identity <- (\i -> StoreIdentity i "" Nothing) <$> newStoreId
            let run = mkMemorySandboxStoreAs identity >>= newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend)
            first <- run
            second <- run
            void (createRecord first sid spec False)
            void (createRecord second sid spec False)
            i1 <- started first sid
            i2 <- started second sid
            assertBool "two containers" (i1 /= i2)
            length <$> containers fs >>= (@?= 2)
        ]

-------------------------------------------------------------------------------
-- Podman
-------------------------------------------------------------------------------

{- | Two servers on real podman, each with a database of its own, under a host
id nobody else has: never the machine's own, whose containers are not ours.
-}
withTwoOnPodman :: (Text -> SandboxBackend -> SandboxManager -> SandboxManager -> IO ()) -> IO ()
withTwoOnPodman k =
    findExecutable "podman" >>= \case
        Nothing -> putStrLn "  (skipped: no podman on this machine)"
        Just _ -> do
            (code, _, _) <- podman ["image", "exists", image]
            if code /= ExitSuccess
                then putStrLn "  (skipped: podman has no alpine:3)"
                else withSystemTempDirectory "sandbox-ownership" $ \dir -> do
                    host <- ("test-" <>) . UUID.toText <$> UUIDv4.nextRandom
                    let b = podmanBackend (defaultPodmanConfig (SandboxHostId host))
                        server db act = withConnection (dir </> db) $ \conn -> do
                            st <- mkSqliteSandboxStore conn
                            mgr <- newSandboxManager defaultSandboxConfig (singleHost b) st
                            act mgr `finally` (st.sstList >>= void . deleteSandboxes mgr False . map fst)
                    server "a.db" $ \a -> server "b.db" $ \c -> k host b a c
  where
    image = "docker.io/library/alpine:3"

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

podmanTests :: TestTree
podmanTests =
    testGroup
        "podman"
        [ testCase "a second server removes nothing of the first; one of an earlier version is kept unless recorded" $ withTwoOnPodman $ \host b a c -> do
            sid <- newSessionId
            void (createRecord a sid (defaultSandboxSpec "docker.io/library/alpine:3") False)
            inst <- started a sid
            row <- snapshotOf a sid
            age a
            let legacy = "agents-legacy-" <> host
            bracket
                (podman ["create", "--name", Text.unpack legacy, "--label", "agents-exe.store=default", "--label", "agents-exe.host=" <> Text.unpack host, "docker.io/library/alpine:3", "sleep", "60"])
                (\_ -> podman ["rm", "-f", "-t", "0", Text.unpack legacy])
                $ \(code, _, err) -> do
                    assertBool err (code == ExitSuccess)
                    rep <- reconcile c
                    (rep.rrRemovedInstances, rep.rrDroppedSnapshots) @?= ([], [])
                    map (.ksContainers) rep.rrKept @?= [[legacy]]
                    b.sbStatus (InstanceRef "podman" b.sbHost inst) >>= (@?= InstanceRunning)
                    b.sbSnapshotExists (SnapshotRef "podman" b.sbHost row.snapRef) >>= (@?= True)
                    b.sbInstanceLabels (InstanceRef "podman" b.sbHost legacy) >>= \case
                        LabelsFound l -> (l.ilStore, l.ilHost, l.ilSession) @?= (Just "default", Just host, Nothing)
                        other -> assertFailure (show other)
            b.sbInstanceLabels (InstanceRef "podman" b.sbHost legacy) >>= (@?= LabelsGone)
            b.sbSnapshotLabels (SnapshotRef "podman" b.sbHost row.snapRef) >>= \case
                LabelsFound l -> l.ilStore @?= Just (smStoreId a)
                other -> assertFailure (show other)
        , testCase "dropping a snapshot never removes the container that uses it; an own orphan goes" $ withTwoOnPodman $ \_ b a _ -> do
            sid <- newSessionId
            void (createRecord a sid (defaultSandboxSpec "docker.io/library/alpine:3") False)
            void (started a sid)
            row <- snapshotOf a sid
            fork <- newSessionId
            void (forkRecord a sid fork (Just 1) 1 ReasonFork)
            forked <- started a fork
            void (snapshotOf a fork)
            deleteSandboxes a False [sid] >>= (@?= (1, 0))
            b.sbStatus (InstanceRef "podman" b.sbHost forked) >>= (@?= InstanceRunning)
            b.sbSnapshotExists (SnapshotRef "podman" b.sbHost row.snapRef) >>= (@?= True)
            void (stopNow a fork (Just 2))
            -- a container made and never recorded, as after a crash
            Just own <- pure (a.smHosts.shBackend a.smHosts.shLocal)
            Right probe <- own.sbCreate ("agents-probe-" <> Text.drop 5 (hostIdText b.sbHost)) (defaultSandboxSpec "docker.io/library/alpine:3") [] Nothing
            age a
            sw <- sweepOrphans a
            (sw.swRemoved, sw.swDropped, sw.swKept) @?= ([probe.irName], [row.snapRef], [])
        ]
