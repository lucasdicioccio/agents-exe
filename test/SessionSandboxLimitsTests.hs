{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What the operator refuses a session's container: host directories, the
host's network, disk (documentation/session-sandboxes.md, Operator limits).
The rules on real paths, then every way an instance is created against the
in-memory backend, then podman, skipped where it or the image is missing.
-}
module SessionSandboxLimitsTests (tests) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, void)
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID.V4 as UUIDv4
import System.Directory (canonicalizePath, createDirectoryIfMissing, createFileLink, findExecutable, removeFile)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import Control.Concurrent.STM (readTVarIO)
import System.Agents.Host (checkSandboxNeeds)
import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.SessionSandbox.Limits
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Podman
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.Tools.ScriptRuntime (Launch (..), defaultToolRuntimeConfig)

tests :: TestTree
tests =
    testGroup
        "Operator limits on session sandboxes"
        [mountTests, specTests, lifecycleTests, diskTests, quotaTests, podmanTests]

-------------------------------------------------------------------------------
-- Host directories
-------------------------------------------------------------------------------

-- | @allowed/{sub,out -> secret,in -> sub}@, @rw/below@ and @secret@, by canonical path.
withTree :: (FilePath -> IO a) -> IO a
withTree k = withSystemTempDirectory "sandbox-limits" $ \dir0 -> do
    dir <- canonicalizePath dir0
    forM_ ["/allowed/sub", "/allowed-not", "/rw/below", "/secret"] $ \d -> createDirectoryIfMissing True (dir <> d)
    createFileLink (dir <> "/secret") (dir <> "/allowed/out")
    createFileLink (dir <> "/allowed/sub") (dir <> "/allowed/in")
    k dir

ro, rw :: FilePath -> SandboxMount
ro h = SandboxMount h "/mnt" False
rw h = SandboxMount h "/mnt" True

mountTests :: TestTree
mountTests =
    testGroup
        "host directories"
        [ testCase "--session-sandbox-allow-mount: an absolute directory, read-only unless :rw" $ do
            parseAllowedMount "/a/b" @?= Right (AllowedMount "/a/b" False)
            parseAllowedMount "/a/b:ro" @?= Right (AllowedMount "/a/b" False)
            parseAllowedMount "/a/b:rw" @?= Right (AllowedMount "/a/b" True)
            forM_ ["a/b", "", ":rw", "/a:/b", "/a:rx"] $ \raw -> either (const (pure ())) (assertFailure . show) (parseAllowedMount raw)
        , testCase "any by default, as they were written" $
            resolveMounts AnyHostMounts [] [ro "/", rw "/does/not/exist"] >>= (@?= Right [ro "/", rw "/does/not/exist"])
        , testCase "none: every one is refused, naming the option" $ withTree $ \dir ->
            refusedWith "--session-sandbox-no-host-mounts" (OnlyHostMounts []) (ro (dir <> "/allowed"))
        , testCase "allowed: the directory, what is below it, and a symlink that stays in it, resolved" $ withTree $ \dir -> do
            let rule = OnlyHostMounts [AllowedMount (dir <> "/allowed") False]
            resolveMounts rule [] [ro (dir <> "/allowed"), ro (dir <> "/allowed/sub"), ro (dir <> "/allowed/in"), ro (dir <> "/secret/../allowed/sub")]
                >>= (@?= Right (map (ro . (dir <>)) ["/allowed", "/allowed/sub", "/allowed/sub", "/allowed/sub"]))
        , testCase "refused: outside, .., a symlink out, a parent, a sibling with the same start" $ withTree $ \dir ->
            forM_ ["/secret", "/allowed/../secret", "/allowed/sub/../../secret", "/allowed/out", "", "/allowed-not", "/nothing-here"] $ \p ->
                refusedWith "not in a directory allowed by --session-sandbox-allow-mount" (OnlyHostMounts [AllowedMount (dir <> "/allowed") False]) (ro (dir <> p))
        , testCase "a refusal never says what a path resolves to" $ withTree $ \dir -> do
            r <- resolveMounts (OnlyHostMounts [AllowedMount (dir <> "/allowed") False]) [] [ro (dir <> "/allowed/out")]
            assertBool (show r) (not ("secret" `isInfixOf` show r))
        , testCase "read-write needs :rw, and then only the directory itself is mounted" $ withTree $ \dir -> do
            refusedWith "read-only" (OnlyHostMounts [AllowedMount (dir <> "/allowed") False]) (rw (dir <> "/allowed"))
            let rule = OnlyHostMounts [AllowedMount (dir <> "/rw") True]
            resolveMounts rule [] [rw (dir <> "/rw"), ro (dir <> "/rw")] >>= (@?= Right [rw (dir <> "/rw"), ro (dir <> "/rw")])
            -- a container with /rw could make /rw/below a symlink to anywhere
            refusedWith "can only be mounted itself" rule (ro (dir <> "/rw/below"))
            refusedWith "can only be mounted itself" (OnlyHostMounts [AllowedMount dir False, AllowedMount (dir <> "/rw") True]) (ro (dir <> "/rw/below"))
        , testCase "the server's own directory of tool files is allowed read-only under any rule, by its resolved path" $ withTree $ \dir -> do
            let own = [dir <> "/allowed"]
            resolveMounts (OnlyHostMounts []) own [ro (dir <> "/allowed/in")] >>= (@?= Right [ro (dir <> "/allowed/sub")])
            forM_ [rw (dir <> "/allowed/sub"), ro (dir <> "/allowed/out"), ro (dir <> "/allowed/nope")] $ \m ->
                resolveMounts (OnlyHostMounts []) own [m] >>= assertBool "refused" . isLeft
        , testCase "an allowed directory below a read-write one is refused at start" $ withTree $ \dir -> do
            bad <- allowedMountsProblem (OnlyHostMounts [AllowedMount (dir <> "/rw/below") False, AllowedMount (dir <> "/rw") True])
            assertBool (show bad) (isJust bad)
            allowedMountsProblem (OnlyHostMounts [AllowedMount dir False, AllowedMount (dir <> "/rw") True]) >>= (@?= Nothing)
        , testCase "a container engine's socket, or a directory above one, is refused even when allowed" $
            forM_ ["/", "/run", "/run/podman"] $ \p ->
                refusedWith "socket" (OnlyHostMounts [AllowedMount "/" False]) (ro p)
                    >> resolveMounts (OnlyHostMounts []) [] [] >>= (@?= Right [])
        , testCase "a path with a colon is refused with or without a rule; one that does not exist, under a rule" $ withTree $ \dir -> do
            refusedWith "colon" AnyHostMounts (ro "/etc:/x")
            refusedWith "colon" AnyHostMounts (SandboxMount dir "/x:rw" False)
            refusedWith "does not exist" (OnlyHostMounts [AllowedMount dir False]) (ro (dir <> "/nope"))
        ]

refusedWith :: Text -> HostMounts -> SandboxMount -> Assertion
refusedWith part rule m =
    resolveMounts rule [] [m] >>= \case
        Left [why] -> assertBool (Text.unpack why) (part `Text.isInfixOf` why)
        other -> assertFailure ("expected one refusal, got " <> show other)

-------------------------------------------------------------------------------
-- The spec
-------------------------------------------------------------------------------

greedy :: SandboxSpec
greedy =
    (defaultSandboxSpec "img")
        { specNet = NetHost
        , specMounts = [rw "/", ro "/etc"]
        , specResources = SandboxResources Nothing Nothing (Just 5000)
        }

specTests :: TestTree
specTests =
    testGroup
        "the spec"
        [ testCase "without the options nothing is refused, limited or changed" $ do
            operatorRefusals defaultSandboxConfig [] greedy >>= (@?= Right greedy)
            diskAllowed defaultSandboxConfig greedy @?= Nothing
        , testCase "each option refuses what it is for, and names itself" $ do
            let names cfg part = operatorRefusals cfg [] greedy >>= \r -> assertBool (show r) (either (any (part `Text.isInfixOf`)) (const False) r)
            names defaultSandboxConfig{scHostNetwork = False} "--session-sandbox-no-host-network"
            names defaultSandboxConfig{scHostMounts = OnlyHostMounts []} "--session-sandbox-no-host-mounts"
            names defaultSandboxConfig{scDiskMb = Just 100} "--session-sandbox-disk-mb"
        , testCase "private and no network stay allowed" $
            forM_ [NetPrivate, NetNone] $ \n ->
                operatorRefusals defaultSandboxConfig{scHostNetwork = False} [] (defaultSandboxSpec "img"){specNet = n} >>= assertBool "allowed" . isRight
        , testCase "an agent may ask for less disk, not for more" $ do
            let asks n = (defaultSandboxSpec "img"){specResources = SandboxResources Nothing Nothing n}
                cfg = defaultSandboxConfig{scDiskMb = Just 100}
            map (diskAllowed cfg . asks) [Nothing, Just 10, Just 900] @?= [Just 100, Just 10, Just 100]
        , testCase "an image name is never an option of podman, nor a host path when mounts are restricted" $ do
            forM_ ["--network=host", "-v/:/host", " --privileged"] $ \i -> assertBool (Text.unpack i) (isJust (imageRefused AnyHostMounts i))
            forM_ ["oci-archive:/tmp/x.tar", "dir:/tmp/x", "/tmp/x", "./x"] $ \i -> do
                imageRefused AnyHostMounts i @?= Nothing
                assertBool (Text.unpack i) (isJust (imageRefused (OnlyHostMounts []) i))
            imageRefused (OnlyHostMounts []) "docker.io/library/debian:13" @?= Nothing
        , testCase "an agent that asks for more does not load, with every reason; it loads without the options" $ do
            node <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\", \"net\": \"host\", \"mounts\": [{\"host\": \"/etc\", \"at\": \"/x\"}]}}"
            let load cfg = withFake cfg $ \_ mgr -> checkSandboxNeeds (Just mgr) defaultToolRuntimeConfig node
            load defaultSandboxConfig >>= (@?= [])
            why <- load strict
            assertBool (show why) (length why == 2 && all ("agent lead: sessionSandbox." `Text.isPrefixOf`) why)
        ]

strict :: SandboxConfig
strict = defaultSandboxConfig{scHostNetwork = False, scHostMounts = OnlyHostMounts []}

-------------------------------------------------------------------------------
-- Every way an instance is created or started
-------------------------------------------------------------------------------

withFake :: SandboxConfig -> (FakeSandbox -> SandboxManager -> IO a) -> IO a
withFake cfg k = do
    fs <- fakeSandbox (SandboxHostId "here") "default"
    st <- mkMemorySandboxStore
    mgr <- newSandboxManager cfg (singleHost fs.fsBackend) st
    k fs mgr

-- | The same store and backend, as a server restarted with other options sees them.
restartedWith :: SandboxConfig -> SandboxManager -> IO SandboxManager
restartedWith cfg mgr = newSandboxManager cfg mgr.smHosts mgr.smStore

newSid :: IO SessionId
newSid = SessionId <$> UUIDv4.nextRandom

idle :: IdleThen -> SandboxSpec -> SandboxSpec
idle t s = s{specIdleAfterSeconds = Just 0, specIdleThen = Just t}

idleAll :: SandboxManager -> SessionId -> IO ()
idleAll mgr sid = armIdle mgr sid >> void (idleTick mgr (\_ _ -> pure (Just 1)))

assertRefused :: (Show a) => Text -> Either SandboxError a -> Assertion
assertRefused part = \case
    Left e -> assertBool (Text.unpack (sandboxErrorText e)) (part `Text.isInfixOf` sandboxErrorText e)
    Right x -> assertFailure ("expected a refusal, got " <> show x)

running :: FakeSandbox -> IO Int
running fs = length . filter (.fbRunning) . Map.elems <$> readTVarIO fs.fsInstances

lifecycleTests :: TestTree
lifecycleTests =
    testGroup
        "every way an instance is created or started"
        [ testCase "a session recorded with a mount or the host's network: created without the options, refused with them" $ do
            forM_ [greedy{specNet = NetPrivate}, greedy{specMounts = []}] $ \spec -> do
                withFake defaultSandboxConfig $ \_ mgr -> do
                    sid <- newSid
                    void (createRecord mgr sid spec False)
                    ensureRunning mgr sid >>= assertBool "created" . isRight
                withFake strict $ \fs mgr -> do
                    sid <- newSid
                    void (createRecord mgr sid spec False)
                    ensureRunning mgr sid >>= assertRefused "--session-sandbox-no-host"
                    Map.size <$> readTVarIO fs.fsInstances >>= (@?= 0)
                    fmap (.recState) <$> recordOf mgr sid >>= (@?= Just SbFailed)
        , testCase "a probe instance (an MCP server's tools, at load)" $ withFake strict $ \fs mgr -> do
            r <- withProbeInstance mgr greedy (const (pure ()))
            assertBool (show r) (either ("--session-sandbox-no-host-network" `Text.isInfixOf`) (const False) r)
            Map.size <$> readTVarIO fs.fsInstances >>= (@?= 0)
        , testCase "options tightened over a stopped, a snapshotted and a forked session" $ withFake defaultSandboxConfig $ \fs mgr -> do
            [stopped, snapped, forked] <- mapM (const newSid) [1 :: Int, 2, 3]
            forM_ [(stopped, IdleStop), (snapped, IdleSnapshot)] $ \(s, t) -> do
                void (createRecord mgr s (idle t greedy) False)
                void (ensureRunning mgr s)
                idleAll mgr s
            void (forkRecord mgr snapped forked Nothing 1 ReasonFork)
            mgr' <- restartedWith strict mgr
            forM_ [stopped, snapped, forked] $ \s -> ensureRunning mgr' s >>= assertRefused "--session-sandbox-no-host-network"
            running fs >>= (@?= 0)
            -- a share helper uses its owner's instance, so its owner's refusal
            helper <- newSid
            void (createSharedRecord mgr' helper stopped)
            ensureRunning mgr' helper >>= assertRefused "--session-sandbox-no-host-network"
            r <- recoverSandbox mgr' snapped RecoverDiscard 1
            assertBool (show r) (either (const True) (either (const True) (const False) . (.roStarted)) r)
            running fs >>= (@?= 0)
        , testCase "a running instance is stopped by the restart that finds it, and by the next call" $ withFake defaultSandboxConfig $ \fs mgr -> do
            sid <- newSid
            void (createRecord mgr sid greedy False)
            void (ensureRunning mgr sid)
            tightened <- restartedWith strict mgr
            ensureRunning tightened sid >>= assertRefused "--session-sandbox-no-host-network"
            running fs >>= (@?= 0)
            ensureRunning mgr sid >>= assertBool "back" . isRight
            rep <- reconcile tightened
            rep.rrStopped @?= [sid]
            running fs >>= (@?= 0)
        , testCase "a symlink changed after the record was made is judged again; the path given is the resolved one" $ withTree $ \dir -> do
            let cfg = defaultSandboxConfig{scHostMounts = OnlyHostMounts [AllowedMount (dir <> "/allowed") False]}
            withFake cfg $ \_ mgr -> do
                sid <- newSid
                void (createRecord mgr sid (idle IdleStop (defaultSandboxSpec "img")){specMounts = [ro (dir <> "/allowed/in")]} False)
                ensureRunning mgr sid >>= assertBool "allowed" . isRight
                fmap (.recSpec.specMounts) <$> recordOf mgr sid >>= (@?= Just [ro (dir <> "/allowed/sub")])
                other <- newSid
                void (createRecord mgr other (defaultSandboxSpec "img"){specMounts = [ro (dir <> "/allowed/in")]} False)
                removeFile (dir <> "/allowed/in")
                createFileLink (dir <> "/secret") (dir <> "/allowed/in")
                ensureRunning mgr other >>= assertRefused "--session-sandbox-allow-mount"
        ]

-------------------------------------------------------------------------------
-- Disk
-------------------------------------------------------------------------------

oneMb :: Text
oneMb = Text.replicate (1024 * 1024) "x"

diskTests :: TestTree
diskTests =
    testGroup
        "what a session writes"
        [ testCase "no limit by default: nothing is stopped" $ withFake defaultSandboxConfig $ \fs mgr -> do
            (sid, _) <- started fs mgr IdleKeep
            diskTick mgr >>= (@?= [])
            ensureRunning mgr sid >>= assertBool "running" . isRight
        , testCase "past the limit it is stopped, says why, and does not start again until the limit allows it" $ withFake limited $ \fs mgr -> do
            (sid, name) <- started fs mgr IdleKeep
            diskTick mgr >>= (@?= [])
            void (fakeWrite fs name "/b" oneMb)
            diskTick mgr >>= (@?= [sid])
            running fs >>= (@?= 0)
            Just r <- recordOf mgr sid
            r.recState @?= SbFailed
            assertBool (show r.recDetail) (maybe False ("over the limit of 1 MB (--session-sandbox-disk-mb)" `Text.isInfixOf`) r.recDetail)
            ensureRunning mgr sid >>= assertRefused "--session-sandbox-disk-mb"
            -- what a tool call gets
            sshWrap (hookFor mgr (pure 0) sid) (Launch "true" [] [] Nothing) >>= either (assertBool "says why" . ("--session-sandbox-disk-mb" `Text.isInfixOf`)) (const (assertFailure "ran"))
            snapshotNow mgr sid ReasonManual Nothing 1 >>= either (const (pure ())) (assertFailure . show)
            raised <- restartedWith limited{scDiskMb = Just 3} mgr
            ensureRunning raised sid >>= assertBool "with a higher limit" . isRight
            fakeFileOf fs name "/b" >>= (@?= Just oneMb)
        , testCase "a session over it is not snapshotted when idle, nor started from a snapshot that holds too much" $ withFake defaultSandboxConfig $ \fs mgr -> do
            (sid, name) <- started fs mgr IdleSnapshot
            void (fakeWrite fs name "/b" oneMb)
            tight <- restartedWith limited mgr
            idleAll tight sid
            fmap (.recState) <$> recordOf tight sid >>= (@?= Just SbRunning)
            -- taken before there was a limit
            idleAll mgr sid
            fmap (.recState) <$> recordOf mgr sid >>= (@?= Just SbSnapshotted)
            ensureRunning tight sid >>= assertRefused "--session-sandbox-disk-mb"
            Map.size <$> readTVarIO fs.fsInstances >>= (@?= 0)
        , testCase "discard goes back to the last snapshot" $ withFake limited $ \fs mgr -> do
            (sid, name) <- started fs mgr IdleKeep
            snapshotNow mgr sid ReasonManual Nothing 1 >>= assertBool "a snapshot" . isRight
            void (fakeWrite fs name "/b" oneMb)
            diskTick mgr >>= (@?= [sid])
            r <- recoverSandbox mgr sid RecoverDiscard 1
            either (assertFailure . show) (assertBool "started" . isRight . (.roStarted)) r
            fmap Map.keys <$> fakeFiles fs name >>= (@?= Just ["/a"])
        , testCase "an instance that cannot be measured is stopped at the third try, not at the first" $ do
            fs <- fakeSandbox (SandboxHostId "here") "default"
            st <- mkMemorySandboxStore
            let blind = fs.fsBackend{sbDiskUsed = \_ _ -> pure (Left (SandboxFailed "disk" "no du"))}
            mgr <- newSandboxManager limited (singleHost blind) st
            sid <- newSid
            void (createRecord mgr sid (defaultSandboxSpec "img") False)
            void (ensureRunning mgr sid)
            mapM (const (diskTick mgr)) [1 :: Int, 2, 3] >>= (@?= [[], [], [sid]])
        , testCase "the watch ends with its action, also in the middle of a measure" $ do
            fs <- fakeSandbox (SandboxHostId "here") "default"
            st <- mkMemorySandboxStore
            measuring <- newEmptyMVar
            let slow = fs.fsBackend{sbDiskUsed = \_ _ -> putMVar measuring () >> threadDelay 60000000 >> pure (Right 0)}
            mgr <- newSandboxManager limited (singleHost slow) st
            sid <- newSid
            void (createRecord mgr sid (defaultSandboxSpec "img") False)
            void (ensureRunning mgr sid)
            timeout 20000000 (watchDisk mgr (takeMVar measuring)) >>= (@?= Just ())
        , testCase "a server's stop leaves no instance running unmeasured" $ do
            forM_ [(limited, 0), (defaultSandboxConfig, 1)] $ \(cfg, left) -> withFake cfg $ \fs mgr -> do
                void (started fs mgr IdleKeep)
                shutdownSandboxes mgr (\_ _ -> pure False) 10
                running fs >>= (@?= left)
        ]
  where
    limited = defaultSandboxConfig{scDiskMb = Just 1}
    -- a running session, one byte below 1 MB
    started :: FakeSandbox -> SandboxManager -> IdleThen -> IO (SessionId, Text)
    started fs mgr t = do
        sid <- newSid
        void (createRecord mgr sid (idle t (defaultSandboxSpec "img")) False)
        Right inst <- ensureRunning mgr sid
        void (fakeWrite fs inst.irName "/a" (Text.drop 1 oneMb))
        pure (sid, inst.irName)

quotaTests :: TestTree
quotaTests =
    testGroup
        "the snapshots' quota"
        [ testCase "two snapshots of one image: the image is not counted, a shared layer once" $ do
            let image = ImageLayer "image" 1000
                a = ImageLayer "a" 10
            distinctBytes [image] [[image, a], [image, ImageLayer "b" 5], [image, a, ImageLayer "c" 1]] @?= 16
            -- an image only the snapshots still hold
            distinctBytes [] [[image, a], [image, ImageLayer "b" 5]] @?= 1015
        , testCase "through the manager: two snapshots count what they add; their sizes are still reported" $ withFake defaultSandboxConfig $ \fs mgr -> do
            forM_ [1 :: Int, 2] $ \_ -> do
                sid <- newSid
                void (createRecord mgr sid (defaultSandboxSpec "img") False)
                Right inst <- ensureRunning mgr sid
                void (fakeWrite fs inst.irName "/a" "x")
                snapshotNow mgr sid ReasonManual Nothing 1 >>= assertBool "a snapshot" . isRight
            totalQuotaBytes mgr >>= (@?= 2)
            totalSnapshotBytes mgr >>= (@?= 202)
        , testCase "podman history gives the layers, equal in two images that share them" $ do
            let entry t s = "{\"created\":\"" <> t <> "\",\"CreatedBy\":\"/bin/sh\",\"size\":" <> s <> ",\"tags\":[\"x\"]}"
                base = entry "2026-01-01T00:00:00Z" "100"
                history es = parseHistory (LBS8.pack ("[" <> es <> "]"))
                Just one = history (entry "2026-01-02T00:00:00.1Z" "7" <> "," <> base)
                Just two = history (entry "2026-01-02T00:00:00.2Z" "7" <> "," <> base)
            map (.ilBytes) one @?= [7, 100]
            distinctBytes [] [one, two] @?= 114
            history "3" @?= Nothing
        ]

-------------------------------------------------------------------------------
-- podman
-------------------------------------------------------------------------------

-- | Small images, the first of which the machine has is used.
testImages :: [Text]
testImages = ["docker.io/library/alpine:3", "docker.io/library/debian:bookworm-slim"]

withPodman :: SandboxConfig -> (Text -> SandboxManager -> SandboxBackend -> IO ()) -> IO ()
withPodman cfg k =
    findExecutable "podman" >>= \case
        Nothing -> putStrLn "  (skipped: no podman on this machine)"
        Just _ ->
            firstM testImages >>= \case
                Nothing -> putStrLn "  (skipped: podman has none of the test images)"
                Just image -> do
                    store <- Text.pack . show <$> UUIDv4.nextRandom
                    let b = podmanBackend (defaultPodmanConfig (SandboxHostId ("test-" <> store))){pcDiskMeasured = isJust cfg.scDiskMb}
                    st <- mkMemorySandboxStore
                    mgr <- newSandboxManager cfg{scStoreId = store} (singleHost b) st
                    k image mgr b `finally` (st.sstList >>= void . deleteSandboxes mgr False . map fst)
  where
    firstM [] = pure Nothing
    firstM (i : is) = do
        (code, _, _) <- readProcessWithExitCode "podman" ["image", "exists", Text.unpack i] ""
        if code == ExitSuccess then pure (Just i) else firstM is

execIn :: SandboxManager -> SessionId -> String -> IO (ExitCode, String)
execIn mgr sid cmd =
    sshExec (hookFor mgr (pure 0) sid) (ExecRequest ["sh", "-c", cmd] [] Nothing Nothing False) >>= \case
        Left e -> assertFailure (Text.unpack e)
        Right l -> (\(c, o, _) -> (c, o)) <$> readCreateProcessWithExitCode (proc (launchCommand l) (launchArgs l)) ""

podmanTests :: TestTree
podmanTests =
    testGroup
        "podman"
        [ testCase "an allowed directory is mounted read-only; a symlink out of it creates nothing" $ withTree $ \dir -> do
            writeFile (dir <> "/allowed/sub/f") "seen\n"
            withPodman defaultSandboxConfig{scHostMounts = OnlyHostMounts [AllowedMount (dir <> "/allowed") False], scHostNetwork = False} $ \image mgr b -> do
                sid <- newSid
                void (createRecord mgr sid (defaultSandboxSpec image){specMounts = [ro (dir <> "/allowed/in")]} False)
                execIn mgr sid "cat /mnt/f; echo x > /mnt/f || echo read-only" >>= (@?= (ExitSuccess, "seen\nread-only\n"))
                forM_ [(defaultSandboxSpec image){specMounts = [ro (dir <> "/allowed/out")]}, (defaultSandboxSpec image){specNet = NetHost}] $ \spec -> do
                    bad <- newSid
                    void (createRecord mgr bad spec False)
                    ensureRunning mgr bad >>= assertRefused "refused"
                length <$> b.sbList >>= (@?= 1)
        , testCase "disk: small files, a snapshot's files after a restore, and no log are all measured; past the limit it is stopped" $
            withPodman defaultSandboxConfig{scDiskMb = Just 8} $ \image mgr b -> do
                sid <- newSid
                void (createRecord mgr sid (idle IdleSnapshot (defaultSandboxSpec image)) False)
                void (execIn mgr sid "mkdir /m; i=0; while [ $i -lt 500 ]; do echo a > /m/$i; i=$((i+1)); done; head -c 3000000 /dev/zero > /z; head -c 100000 /dev/zero > /proc/1/fd/1")
                Right inst <- ensureRunning mgr sid
                Right n <- b.sbDiskUsed inst (defaultSandboxSpec image)
                -- a file of two bytes takes a block
                assertBool (show n) (n > 4500000 && n < 6000000)
                (_, driver, _) <- readProcessWithExitCode "podman" ["inspect", "--format", "{{.HostConfig.LogConfig.Type}}", Text.unpack inst.irName] ""
                driver @?= "none\n"
                diskTick mgr >>= (@?= [])
                idleAll mgr sid
                fmap (.recState) <$> recordOf mgr sid >>= (@?= Just SbSnapshotted)
                quota <- totalQuotaBytes mgr
                whole <- totalSnapshotBytes mgr
                assertBool (show (quota, whole)) (quota < 6000000 && whole > quota + 4000000)
                Right again <- ensureRunning mgr sid
                Right n' <- b.sbDiskUsed again (defaultSandboxSpec image)
                assertBool (show n') (n' > 3000000 && n' < 6000000)
                void (execIn mgr sid "head -c 9000000 /dev/zero > /big")
                diskTick mgr >>= (@?= [sid])
                b.sbStatus again >>= (@?= InstanceStopped)
                ensureRunning mgr sid >>= assertRefused "over the limit of 8 MB (--session-sandbox-disk-mb)"
        ]
