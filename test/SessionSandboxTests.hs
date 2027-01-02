{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Session sandboxes (@todos/session-sandbox.md@): the agent-file parser,
placement, the operator's defaults against the agent file's values, and the
lifecycle of §5 and §8 against a fake backend; then the podman backend
itself, skipped where podman or the test image is missing.
-}
module SessionSandboxTests (tests, longAgo, fakeBackend, FakeBackend (..), FakeInstance (..), withPodman, testImage, execIn) where

import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, replicateM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import qualified Data.UUID.V4 as UUIDv4
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import Control.Concurrent (threadDelay)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, proc, readCreateProcessWithExitCode, readProcessWithExitCode, waitForProcess)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..), insideRuntimeConfig)
import System.Agents.SessionSandbox.Manager
import qualified System.Agents.SessionSandbox.Fake as Fake
import System.Agents.SessionSandbox.Files (DirListing (..), FileContent (..))
import qualified System.Agents.SessionSandbox.Files as Files
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.UUID
import System.Agents.SessionSandbox.Ownership (instanceKey, snapshotKey)
import System.Agents.SessionSandbox.Podman
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.Tools.ScriptRuntime (Launch (..), SandboxMechanism (..), defaultToolRuntimeConfig, ToolRuntimeConfig (..))
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Context (ToolExecutionContext (..), mkMinimalContext)
import System.Agents.Base (ConversationId (..))
import System.Agents.Session.Types (TurnId (..))
import qualified Data.Text.Encoding as TextEnc
import Data.UUID (nil)
import Prod.Tracer (Tracer (..))
import System.Directory (doesFileExist, executable, getPermissions, setOwnerExecutable, setPermissions)
import System.IO.Temp (withSystemTempDirectory)
import qualified Data.ByteString.Char8 as BS8
import Data.List (sort)
import System.FilePath (takeFileName)
import System.Agents.Base (DeveloperToolCapability (..), DeveloperToolboxDescription (..), FileSandboxConfig (..), FileSandboxSpec (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import qualified System.Agents.Tools.DeveloperToolbox as Dev
import System.Agents.Tools.DirectoryListing (FileEntry (..), ListDirectoryOp (..), defaultListingArgs)
import System.Agents.Tools.ToolFs
import qualified System.Agents.Base as Base
import System.Agents.AgentTree.ToolLoader (loadMcpServers)
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.SessionSandbox.Mcp (McpProbe (..), runningSessionMcp, setMcpProbe)
import System.Agents.ToolRegistration (ToolRegistration (..))
import qualified System.Agents.Tools.Base as ToolBase
import qualified System.Agents.Tools.ScriptService as Svc
import qualified Data.Aeson.KeyMap as KeyMap
import System.Agents.Media.Types (MediaAttachment (..), PresentedFile (..))
import qualified System.Agents.Tools.SystemToolbox as SystemTools
import qualified ShowFileTests
import AgentFactoryTests (testNode)
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.Host (SandboxNeeds (..), checkSandboxNeeds, nodeSandboxNeeds)
import System.Agents.SessionSandbox.Limits (HostMounts (..), parseAllowedMount)
import System.Agents.Tools.Skills.Toolbox (loadSkillsFromSources, skillToToolRegistrations)
import System.Agents.Tools.Skills.Types (SkillSource (..), allSkills)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, createDirectoryLink)
import System.FilePath ((</>))
import System.Timeout (timeout)

tests :: TestTree
tests =
    testGroup
        "Session sandboxes"
        [ specTests
        , placementTests
        , limitsTests
        , lifecycleTests
        , recoveryTests
        , toolFsTests
        , skillTests
        , podmanTests
        ]

-------------------------------------------------------------------------------
-- The spec parser
-------------------------------------------------------------------------------

parseSpec :: String -> Either String SandboxSpec
parseSpec = Aeson.eitherDecode . LBS8.pack

specTests :: TestTree
specTests =
    testGroup
        "sessionSandbox in the agent file"
        [ testCase "an image alone gets every default" $
            parseSpec "{\"image\": \"docker.io/library/debian:13\"}" @?= Right (defaultSandboxSpec "docker.io/library/debian:13")
        , testCase "the full example of §3 parses" $ do
            let r = parseSpec "{\"image\":\"debian:13\",\"workdir\":\"/w\",\"net\":\"host\",\"resources\":{\"cpus\":2,\"memoryMb\":4096},\"mounts\":[{\"host\":\"./seed\",\"at\":\"/seed\",\"mode\":\"ro\"}],\"start\":\"first-call\",\"idle\":{\"afterSeconds\":10,\"then\":\"stop\",\"ignoreServices\":true},\"snapshot\":{\"kind\":\"filesystem\",\"keep\":0,\"maxAgeSeconds\":60}}"
            case r of
                Left e -> assertFailure e
                Right s -> do
                    s.specWorkdir @?= "/w"
                    s.specNet @?= NetHost
                    s.specStart @?= StartFirstCall
                    s.specIdleAfterSeconds @?= Just 10
                    s.specIdleThen @?= Just IdleStop
                    s.specIdleIgnoreServices @?= True
                    s.specSnapshotKeep @?= Just 0
                    s.specMounts @?= [SandboxMount "./seed" "/seed" False]
        , testCase "snapshot.kind memory is refused, naming the key" $
            case parseSpec "{\"image\":\"x\",\"snapshot\":{\"kind\":\"memory\"}}" of
                Left e -> assertBool e ("sessionSandbox.snapshot.kind" `isInfixOf` e)
                Right _ -> assertFailure "memory accepted"
        , testCase "an empty image, a relative workdir, an unknown net are refused" $ do
            assertBool "empty image" (isLeft (parseSpec "{\"image\":\"\"}"))
            assertBool "relative workdir" (isLeft (parseSpec "{\"image\":\"x\",\"workdir\":\"work\"}"))
            assertBool "net" (isLeft (parseSpec "{\"image\":\"x\",\"net\":\"bridge\"}"))
            assertBool "relative mount target" (isLeft (parseSpec "{\"image\":\"x\",\"mounts\":[{\"host\":\"a\",\"at\":\"b\"}]}"))
        , testCase "runs: host and sandbox parse on bash entries and MCP servers" $ do
            (Aeson.eitherDecode "{\"Path\": \"./t\", \"runs\": \"host\"}" :: Either String Base.FileSystemDirectoryDescription) @?= Right (Base.FileSystemDirectoryDescription Nothing "./t" Nothing Nothing Nothing (Just RunsHost))
            (Base.singleToolRuns <$> (Aeson.eitherDecode "{\"Path\": \"./t\", \"runs\": \"sandbox\"}" :: Either String Base.SingleToolDescription)) @?= Right (Just RunsSandbox)
            case Aeson.eitherDecode "{\"tag\":\"McpSimpleBinary\",\"contents\":{\"name\":\"s\",\"executable\":\"/bin/s\",\"args\":[],\"runs\":\"host\"}}" of
                Right (Base.McpSimpleBinary c) -> c.mcpRuns @?= Just RunsHost
                Left e -> assertFailure e
            assertBool "an unknown value is refused" (isLeft (Aeson.eitherDecode "\"vm\"" :: Either String ToolRuns))
        , testCase "capAdd: names are normalized and deduplicated" $
            (.specCapAdd) <$> parseSpec "{\"image\":\"x\",\"capAdd\":[\"net_raw\",\"CAP_NET_RAW\",\" NET_ADMIN \"]}"
                @?= Right ["NET_RAW", "NET_ADMIN"]
        , testCase "capAdd: ALL, an empty name and a non-name are refused, naming the key" $
            forM_ ["[\"ALL\"]", "[\"cap_all\"]", "[\"\"]", "[\"NET RAW\"]", "[\"--privileged\"]"] $ \caps ->
                case parseSpec ("{\"image\":\"x\",\"capAdd\":" <> caps <> "}") of
                    Left e -> assertBool e ("sessionSandbox.capAdd" `isInfixOf` e)
                    Right sp -> assertFailure ("accepted " <> caps <> ": " <> show sp.specCapAdd)
        , testCase "capAdd: absent means none, is not written when empty, and round-trips" $ do
            let plain = defaultSandboxSpec "x"
                withCaps = plain{specCapAdd = ["NET_RAW"]}
            plain.specCapAdd @?= []
            assertBool "no capAdd key for a record without it" (not ("capAdd" `isInfixOf` LBS8.unpack (Aeson.encode plain)))
            Aeson.eitherDecode (Aeson.encode plain) @?= Right plain
            Aeson.eitherDecode (Aeson.encode withCaps) @?= Right withCaps
        , testCase "capAdd: podman create gets one --cap-add per capability, before the image" $ do
            let cfg = defaultPodmanConfig (SandboxHostId "h")
                args = podmanCreateArgs cfg "n" (defaultSandboxSpec "img"){specCapAdd = ["NET_RAW", "SYS_PTRACE"]} [] Nothing
                beforeImage = takeWhile (/= "img") args
            assertBool (show args) (["--cap-add", "NET_RAW", "--cap-add", "SYS_PTRACE"] `isInfixOf` beforeImage)
            assertBool "no --cap-add without capAdd" ("--cap-add" `notElem` podmanCreateArgs cfg "n" (defaultSandboxSpec "img") [] Nothing)
        , testCase "an instance made from a snapshot never pulls it; one made from the image may" $ do
            let cfg = defaultPodmanConfig (SandboxHostId "h")
                snap = SnapshotRef "podman" (SandboxHostId "h") "localhost/agents-exe/s:snap_1"
                args = podmanCreateArgs cfg "n" (defaultSandboxSpec "img") [] (Just snap)
            assertBool (show args) ("--pull=never" `elem` takeWhile (/= "localhost/agents-exe/s:snap_1") args)
            assertBool "the image may be pulled" (not (any ("--pull" `isPrefixOf`) (podmanCreateArgs cfg "n" (defaultSandboxSpec "img") [] Nothing)))
        , testCase "relative mounts resolve against the agent file" $
            (resolveMountPaths "/agents/a.json" (defaultSandboxSpec "x"){specMounts = [SandboxMount "./seed" "/seed" False]}).specMounts
                @?= [SandboxMount "/agents/./seed" "/seed" False]
        , testCase "Landlock is refused inside an instance, auto means bwrap" $ do
            assertBool "landlock" (isLeft (insideRuntimeConfig defaultToolRuntimeConfig{sandboxMechanism = Just SandboxLandlock}))
            ((.sandboxMechanism) <$> insideRuntimeConfig defaultToolRuntimeConfig{sandboxMechanism = Just SandboxAuto}) @?= Right (Just SandboxBwrap)
        ]

-------------------------------------------------------------------------------
-- Placement and limits
-------------------------------------------------------------------------------

recordOn :: Text -> SandboxRecord
recordOn h = SandboxRecord "fake" SbNone Nothing (defaultSandboxSpec "img") Nothing (SandboxHostId h) Nothing Nothing False Nothing Nothing [] Nothing Nothing

placementTests :: TestTree
placementTests =
    testGroup
        "sandboxPlacement (§4.1)"
        [ testCase "a record of this host is here, of another elsewhere" $ do
            fb <- fakeBackend "a"
            let hosts = singleHost fb.fbBackend
            sandboxPlacement hosts (recordOn "a") @?= Here
            sandboxPlacement hosts (recordOn "b") @?= Elsewhere (SandboxHostId "b")
        , testCase "localSnapshots fetches on its own host only" $ do
            let ref = SnapshotRef "fake" (SandboxHostId "a") "s"
            Right loc <- ssPut localSnapshots ref
            r1 <- ssFetch localSnapshots loc ref (SandboxHostId "a")
            r1 @?= Right ref
            r2 <- ssFetch localSnapshots loc ref (SandboxHostId "b")
            r2 @?= Left (SandboxElsewhere (SandboxHostId "a"))
        ]

limitsTests :: TestTree
limitsTests =
    testGroup
        "retention and limits are configuration (§3, §6.4)"
        [ testCase "operator defaults apply when the agent file says nothing" $ do
            let l = sandboxLimits defaultSandboxConfig (defaultSandboxSpec "x")
            (l.slIdleSeconds, l.slIdleThen, l.slKeep, l.slMaxAgeSeconds, l.slMaxRunning) @?= (300, IdleSnapshot, 3, Nothing, 8)
        , testCase "the agent file wins over defaults, not over limits" $ do
            let cfg = defaultSandboxConfig{scIdleSeconds = 60, scKeep = 5, scSnapshotMaxAge = Just 100, scMaxRunning = 2}
                spec = (defaultSandboxSpec "x"){specIdleAfterSeconds = Just 7, specSnapshotKeep = Just 1, specSnapshotMaxAgeSeconds = Just 9}
                l = sandboxLimits cfg spec
            (l.slIdleSeconds, l.slKeep, l.slMaxAgeSeconds, l.slMaxRunning) @?= (7, 1, Just 9, 2)
        , testCase "images are bounded by --session-sandbox-images" $ do
            let cfg = defaultSandboxConfig{scImages = ["docker.io/library/*"]}
            imageAllowed cfg "docker.io/library/debian:13" @?= True
            imageAllowed cfg "quay.io/evil:1" @?= False
            imageAllowed defaultSandboxConfig "anything" @?= True
        , testCase "capabilities are bounded by --session-sandbox-allow-cap, none by default" $ do
            let spec = (defaultSandboxSpec "x"){specCapAdd = ["NET_RAW", "SYS_PTRACE"]}
            capsNotAllowed defaultSandboxConfig spec @?= ["NET_RAW", "SYS_PTRACE"]
            capsNotAllowed defaultSandboxConfig{scAllowedCaps = ["NET_RAW"]} spec @?= ["SYS_PTRACE"]
            capsNotAllowed defaultSandboxConfig{scAllowedCaps = ["NET_RAW", "SYS_PTRACE"]} spec @?= []
            capsNotAllowed defaultSandboxConfig (defaultSandboxSpec "x") @?= []
        ]

-------------------------------------------------------------------------------
-- A fake backend
-------------------------------------------------------------------------------

data FakeInstance = FakeInstance
    { fiRunning :: Bool
    , fiFrom :: Maybe Text
    , fiLabels :: [(Text, Text)]
    }
    deriving (Show, Eq)

data FakeBackend = FakeBackend
    { fbBackend :: SandboxBackend
    , fbInstances :: TVar (Map.Map Text FakeInstance)
    , fbSnapshots :: TVar (Set.Set Text)
    , fbFailCreate :: TVar Bool
    , fbFailSnapshot :: TVar Bool
    }

fakeBackend :: Text -> IO FakeBackend
fakeBackend host = do
    insts <- newTVarIO Map.empty
    snaps <- newTVarIO Set.empty
    failCreate <- newTVarIO False
    failSnap <- newTVarIO False
    let h = SandboxHostId host
        ref = InstanceRef "fake" h
        labelsFrom ls = InstanceLabels (lookup labelSession ls) (lookup labelStore ls) (lookup labelHost ls)
        -- as the ones an earlier version took: known by their rows only
        ofSnapshot = InstanceLabels Nothing (Just "default") (Just host)
        b =
            SandboxBackend
                { sbName = "fake"
                , sbHost = h
                , sbProbe = pure (BackendSupport (Right ()) [SnapshotFilesystem] (Just True) [])
                , sbCreate = \name _ labels from -> atomically $ do
                    failing <- readTVar failCreate
                    if failing
                        then pure (Left (SandboxFailed "create" "refused by the fake"))
                        else do
                            modifyTVar' insts (Map.insert name (FakeInstance False ((.snName) <$> from) (("agents-exe.host", host) : labels)))
                            pure (Right (ref name))
                , sbStart = \r -> atomically $ do
                    m <- readTVar insts
                    case Map.lookup r.irName m of
                        Nothing -> pure (Left (SandboxFailed "start" "no such instance"))
                        Just i -> Right () <$ writeTVar insts (Map.insert r.irName i{fiRunning = True} m)
                , sbStop = \r -> atomically $ Right () <$ modifyTVar' insts (Map.adjust (\i -> i{fiRunning = False}) r.irName)
                , sbRemove = \r -> atomically $ Right () <$ modifyTVar' insts (Map.delete r.irName)
                , sbRemoveStopped = \_ -> pure (Left (SandboxFailed "remove" "not used without claims"))
                , sbStatus = \r -> do
                    m <- readTVarIO insts
                    pure $ case Map.lookup r.irName m of
                        Nothing -> InstanceUnknown
                        Just i -> if i.fiRunning then InstanceRunning else InstanceStopped
                , sbRanAt = \_ -> pure RanUnknown
                , sbList = do
                    m <- readTVarIO insts
                    pure [(ref n, labelsFrom i.fiLabels) | (n, i) <- Map.toList m]
                , sbInstanceLabels = \r -> maybe LabelsGone (LabelsFound . labelsFrom . (.fiLabels)) . Map.lookup r.irName <$> readTVarIO insts
                , sbSnapshot = \_ _ name _ -> atomically $ do
                    failing <- readTVar failSnap
                    if failing
                        then pure (Left (SandboxFailed "snapshot" "refused by the fake"))
                        else do
                            modifyTVar' snaps (Set.insert name)
                            pure (Right (SnapshotRef "fake" h name, Just 1000))
                , sbDropSnapshot = \r -> atomically $ Right () <$ modifyTVar' snaps (Set.delete r.snName)
                , sbListSnapshots = map (\n -> (SnapshotRef "fake" h n, ofSnapshot)) . Set.toList <$> readTVarIO snaps
                , sbSnapshotLabels = \r -> (\m -> if Set.member r.snName m then LabelsFound ofSnapshot else LabelsGone) <$> readTVarIO snaps
                , sbSnapshotExists = \r -> Set.member r.snName <$> readTVarIO snaps
                , sbPinSnapshot = \_ _ -> pure (Left (SandboxFailed "pin-snapshot" "not used here"))
                , sbSaveSnapshot = \_ _ -> Launch "false" [] [] Nothing
                , sbDiskUsed = \_ _ -> pure (Right 0)
                , sbSnapshotAdds = \_ _ -> pure (Just 0)
                , sbImageLayers = \n -> pure (Just [ImageLayer n 1000])
                , sbExec = \r req -> Launch "fake-exec" (Text.unpack r.irName : req.erArgv) [] req.erWorkdir
                }
    pure (FakeBackend b insts snaps failCreate failSnap)

newSid :: IO SessionId
newSid = SessionId <$> UUIDv4.nextRandom

withManager :: SandboxConfig -> (FakeBackend -> SandboxManager -> IO a) -> IO a
withManager cfg k = do
    fb <- fakeBackend "here"
    st <- mkMemorySandboxStore
    mgr <- newSandboxManager cfg (singleHost fb.fbBackend) st
    k fb mgr

-- | The store made a thing of this name, long enough ago for it to be an orphan.
longAgo :: SandboxManager -> Text -> IO ()
longAgo mgr key = getCurrentTime >>= mgr.smStore.sstMade key . addUTCTime (negate (orphanAge + 1))

stateOf :: SandboxManager -> SessionId -> IO (Maybe SandboxState)
stateOf mgr sid = fmap (.recState) <$> recordOf mgr sid

-- | A spec that snapshots at once when idle, or stops.
idleSpec :: IdleThen -> SandboxSpec
idleSpec t = (defaultSandboxSpec "img"){specIdleAfterSeconds = Just 0, specIdleThen = Just t}

idleAll :: SandboxManager -> IO [SessionId]
idleAll mgr = idleTick mgr (\_ _ -> pure (Just 3))

-------------------------------------------------------------------------------
-- The lifecycle against the fake (§5, §6, §8)
-------------------------------------------------------------------------------

lifecycleTests :: TestTree
lifecycleTests =
    testGroup
        "the lifecycle with a fake backend"
        [ testCase "create writes none; a run starts it from the image" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            stateOf mgr sid >>= (@?= Just SbNone)
            r <- ensureRunning mgr sid
            assertBool "started" (isRight r)
            stateOf mgr sid >>= (@?= Just SbRunning)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
            -- a second call reuses it
            r2 <- ensureRunning mgr sid
            r2 @?= r
        , testCase "the cap of 8 refuses a ninth start" $ withManager defaultSandboxConfig $ \_ mgr -> do
            sids <- forM [1 .. 9 :: Int] $ \_ -> do
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec "img") False
                pure sid
            results <- mapM (ensureRunning mgr) sids
            length (filter isRight results) @?= 8
            last results @?= Left (SandboxCapReached 8)
        , testCase "capAdd not allowed: no instance is created, even for a recorded session" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            -- the record is written as stored before the operator stopped allowing it
            _ <- createRecord mgr sid (defaultSandboxSpec "img"){specCapAdd = ["NET_RAW"]} False
            r <- ensureRunning mgr sid
            case r of
                Left (SandboxFailed _ msg) -> assertBool (Text.unpack msg) ("--session-sandbox-allow-cap" `Text.isInfixOf` msg && "NET_RAW" `Text.isInfixOf` msg)
                other -> assertFailure ("expected a refusal, got " <> show other)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 0)
        , testCase "capAdd allowed: the instance is created" $ withManager defaultSandboxConfig{scAllowedCaps = ["NET_RAW"]} $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img"){specCapAdd = ["NET_RAW"]} False
            r <- ensureRunning mgr sid
            assertBool (show r) (isRight r)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
        , testCase "the cap is configuration" $ withManager defaultSandboxConfig{scMaxRunning = 1} $ \_ mgr -> do
            a <- newSid
            b <- newSid
            mapM_ (\s -> createRecord mgr s (defaultSandboxSpec "img") False) [a, b]
            void (ensureRunning mgr a)
            ensureRunning mgr b >>= (@?= Left (SandboxCapReached 1))
        , testCase "idle stop keeps the instance; the next run starts it and tells the model" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleStop) False
            Right inst <- ensureRunning mgr sid
            armIdle mgr sid
            idleAll mgr >>= (@?= [sid])
            stateOf mgr sid >>= (@?= Just SbStopped)
            (fmap (.fiRunning) . Map.lookup inst.irName <$> readTVarIO fb.fbInstances) >>= (@?= Just False)
            Right inst' <- ensureRunning mgr sid
            inst' @?= inst
            notice <- takeNotice mgr sid
            assertBool "restart line" (maybe False ("Processes were not kept" `Text.isInfixOf`) notice)
            takeNotice mgr sid >>= (@?= Nothing)
        , testCase "idle keep does nothing; a busy sandbox is left alone" $ withManager defaultSandboxConfig $ \_ mgr -> do
            a <- newSid
            b <- newSid
            _ <- createRecord mgr a (idleSpec IdleKeep) False
            _ <- createRecord mgr b (idleSpec IdleStop) False
            mapM_ (ensureRunning mgr) [a, b]
            mapM_ (armIdle mgr) [a, b]
            idleTick mgr (\_ _ -> pure Nothing) >>= (@?= [])
            idleAll mgr >>= (@?= [b])
            stateOf mgr a >>= (@?= Just SbRunning)
        , testCase "idle snapshot removes the instance; a run restores from the snapshot" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleSnapshot) False
            void (ensureRunning mgr sid)
            armIdle mgr sid
            idleAll mgr >>= (@?= [sid])
            Just r <- recordOf mgr sid
            r.recState @?= SbSnapshotted
            assertBool "no instance" (isNothing r.recInstance)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 0)
            Right inst <- ensureRunning mgr sid
            Just fi <- Map.lookup inst.irName <$> readTVarIO fb.fbInstances
            assertBool "created from the snapshot" (isJust fi.fiFrom)
            notice <- takeNotice mgr sid
            assertBool "restore line" (maybe False ("restored from a filesystem snapshot taken after turn 3" `Text.isInfixOf`) notice)
        , testCase "a failed snapshot leaves the instance as it is" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleSnapshot) False
            void (ensureRunning mgr sid)
            armIdle mgr sid
            atomically $ writeTVar fb.fbFailSnapshot True
            idleAll mgr >>= (@?= [])
            stateOf mgr sid >>= (@?= Just SbRunning)
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
        , testCase "fail closed: a refused create fails the start and is stored" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            atomically $ writeTVar fb.fbFailCreate True
            r <- ensureRunning mgr sid
            assertBool "refused" (isLeft r)
            stateOf mgr sid >>= (@?= Just SbFailed)
            atomically $ writeTVar fb.fbFailCreate False
            r2 <- ensureRunning mgr sid
            assertBool "the next run tries again" (isRight r2)
        , testCase "a hook fails closed and wraps the command" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            let hook = hookFor mgr (pure 0) sid
            sshActive hook >>= (@?= False)
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            sshActive hook >>= (@?= True)
            Right l <- sshWrap hook (Launch "/tools/t" ["run"] [("SECRET_TOKEN", "x")] Nothing)
            launchCommand l @?= "fake-exec"
            assertBool "argv inside" (["/tools/t", "run"] `isSuffixOfList` launchArgs l)
            atomically $ writeTVar fb.fbFailCreate True
            sid2 <- newSid
            _ <- createRecord mgr sid2 (defaultSandboxSpec "img") False
            r <- sshWrap (hookFor mgr (pure 0) sid2) (Launch "/tools/t" [] [] Nothing)
            assertBool "refused" (isLeft r)
        , testCase "a share child uses its owner's instance" $ withManager defaultSandboxConfig $ \fb mgr -> do
            parent <- newSid
            child <- newSid
            _ <- createRecord mgr parent (defaultSandboxSpec "img") False
            Just _ <- createSharedRecord mgr child parent
            Right a <- ensureRunning mgr parent
            Right b <- ensureRunning mgr child
            a @?= b
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
            -- deleting the child drops nothing
            deleteSandboxes mgr False [child] >>= (@?= (0, 0))
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
        , testCase "delete removes the instance and the snapshots; a dry run counts them" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            void (ensureRunning mgr sid)
            void (snapshotNow mgr sid ReasonManual (Just "before") 2)
            deleteSandboxes mgr True [sid] >>= (@?= (1, 1))
            deleteSandboxes mgr False [sid] >>= (@?= (1, 1))
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 0)
            Set.size <$> readTVarIO fb.fbSnapshots >>= (@?= 0)
            recordOf mgr sid >>= (@?= Nothing)
        , testCase "a continue records a snapshot on the archive; the instance stays" $ withManager defaultSandboxConfig $ \_ mgr -> do
            sid <- newSid
            archive <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            Right inst <- ensureRunning mgr sid
            archiveSnapshot mgr sid archive 5
            Just a <- recordOf mgr archive
            a.recState @?= SbSnapshotted
            assertBool "archive has a snapshot" (isJust a.recSnapshot)
            Just r <- recordOf mgr sid
            r.recInstance @?= Just inst
            -- forking the archive restores the files of the swap
            forked <- newSid
            Just (fr, _) <- forkRecord mgr archive forked Nothing 5 ReasonFork
            fr.recSnapshot @?= a.recSnapshot
        , testCase "a prefix fork picks the newest snapshot at or before it" $ withManager defaultSandboxConfig $ \_ mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            void (ensureRunning mgr sid)
            Right s2 <- snapshotNow mgr sid ReasonManual Nothing 2
            Right _s6 <- snapshotNow mgr sid ReasonManual Nothing 6
            forked <- newSid
            Just (fr, note) <- forkRecord mgr sid forked (Just 4) 8 ReasonFork
            fr.recSnapshot @?= Just s2.snapId
            fr.recState @?= SbSnapshotted
            assertBool "says which turn" (maybe False ("after turn 2" `Text.isInfixOf`) note)
            -- the fork's own instance comes from that snapshot
            Right finst <- ensureRunning mgr forked
            Just (_, r) <- ownerOf mgr sid
            assertBool "its own instance" (Just finst /= r.recInstance)
        , testCase "retention never drops what something points at" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img"){specSnapshotKeep = Just 0} False
            void (ensureRunning mgr sid)
            snaps <- forM [1 .. 4 :: Int] $ \n -> do
                Right s <- snapshotNow mgr sid ReasonManual Nothing n
                pure s
            -- a fork elsewhere points at the second
            other <- newSid
            Just (_, _) <- forkRecord mgr sid other (Just 2) 4 ReasonFork
            _ <- applyRetention mgr sid
            left <- readTVarIO fb.fbSnapshots
            Just r <- recordOf mgr sid
            -- the newest (the record's), the forked one, and the parents of kept ones stay
            let kept = Set.fromList [s.snapRef | s <- snaps, Just s.snapId == r.recSnapshot || s.snapTurnCount == 2]
            assertBool "pointed snapshots kept" (kept `Set.isSubsetOf` left)
        , testCase "the disk quota fails a snapshot and leaves the instance" $ withManager defaultSandboxConfig{scDiskQuotaMb = Just 0} $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleSnapshot) False
            void (ensureRunning mgr sid)
            snapshotNow mgr sid ReasonManual Nothing 1 >>= (@?= Left (SandboxQuotaReached 0)) . fmap (const ())
            Map.size <$> readTVarIO fb.fbInstances >>= (@?= 1)
        , testCase "reconciliation: adopted, stopped, lost, orphans removed, another host left alone" $ withManager defaultSandboxConfig $ \fb mgr -> do
            [a, b, c] <- replicateM3 newSid
            mapM_ (\s -> createRecord mgr s (defaultSandboxSpec "img") False) [a, b, c]
            mapM_ (ensureRunning mgr) [a, b, c]
            Just rb <- recordOf mgr b
            Just rc <- recordOf mgr c
            forM_ rb.recInstance $ \i -> fb.fbBackend.sbStop i
            forM_ rc.recInstance $ \i -> fb.fbBackend.sbRemove i
            -- an orphan of this host, and an instance of another host
            atomically $
                modifyTVar' fb.fbInstances $
                    Map.insert "orphan" (FakeInstance True Nothing [("agents-exe.host", "here"), (labelStore, smStoreId mgr)])
                        . Map.insert "theirs" (FakeInstance True Nothing [("agents-exe.host", "elsewhere")])
            longAgo mgr (instanceKey "orphan")
            rep <- reconcile mgr
            rep.rrAdopted @?= [a]
            rep.rrStopped @?= [b]
            rep.rrLost @?= [c]
            rep.rrRemovedInstances @?= ["orphan"]
            Map.member "theirs" <$> readTVarIO fb.fbInstances >>= (@?= True)
            -- the lost one starts again from the image and says so
            void (ensureRunning mgr c)
            notice <- takeNotice mgr c
            assertBool "lost line" (maybe False ("sandbox lost" `Text.isInfixOf`) notice)
        , testCase "a record of another host fails with sandbox_elsewhere" $ withManager defaultSandboxConfig $ \_ mgr -> do
            sid <- newSid
            mgr.smStore.sstPut sid (recordOn "elsewhere")
            ensureRunning mgr sid >>= (@?= Left (SandboxElsewhere (SandboxHostId "elsewhere")))
            sandboxErrorText (SandboxElsewhere (SandboxHostId "elsewhere")) @?= "sandbox_elsewhere: this session's sandbox lives on host elsewhere"
        ]
  where
    replicateM3 f = sequence [f, f, f]
    isSuffixOfList suffix xs = reverse suffix == take (length suffix) (reverse xs)

-------------------------------------------------------------------------------
-- Recovering a stuck sandbox (§8)
-------------------------------------------------------------------------------

-- | A manager on the in-memory fake with files, and a list of the events it emitted.
withFiles :: (Fake.FakeSandbox -> SandboxManager -> IORef [SandboxEvent] -> IO a) -> IO a
withFiles k = do
    fs <- Fake.fakeSandbox (SandboxHostId "here") "default"
    st <- mkMemorySandboxStore
    mgr <- newSandboxManager defaultSandboxConfig (singleHost fs.fsBackend) st
    evs <- newIORef []
    setSandboxEmitter mgr (\e -> modifyIORef' evs (e :))
    k fs mgr evs

{- | A session whose sandbox ran, took snapshot @s1@ after turn 1, then got
a file written after it, and is now stuck: @failed@, with a last error.
-}
stuckAfterEdit :: Fake.FakeSandbox -> SandboxManager -> IO (SessionId, Text, SnapshotRow)
stuckAfterEdit fs mgr = do
    sid <- newSid
    _ <- createRecord mgr sid (defaultSandboxSpec "img") False
    Right inst <- ensureRunning mgr sid
    void (Fake.fakeWrite fs inst.irName "/work/before" "in s1")
    Right s1 <- snapshotNow mgr sid ReasonManual Nothing 1
    void (Fake.fakeWrite fs inst.irName "/work/after" "an edit since s1")
    Just r <- recordOf mgr sid
    mgr.smStore.sstPut sid r{recState = SbFailed, recDetail = Just "sandbox_failed: start: boom"}
    pure (sid, inst.irName, s1)

-- | A session whose idle sandbox was snapshotted and its instance removed.
snapshotted :: SandboxManager -> IO (SessionId, SnapshotRow)
snapshotted mgr = do
    sid <- newSid
    _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = "img"} False
    Right _ <- ensureRunning mgr sid
    Right _ <- stopNow mgr sid (Just 1)
    stateOf mgr sid >>= (@?= Just SbSnapshotted)
    [s1] <- mgr.smStore.sstSnapshots
    pure (sid, s1)

recoveredEvents :: IORef [SandboxEvent] -> IO [Aeson.Object]
recoveredEvents evs = do
    es <- readIORef evs
    pure [e.sevFields | e <- reverse es, e.sevKind == "recovered"]

recoveryTests :: TestTree
recoveryTests =
    testGroup
        "recovering a stuck sandbox"
        [ testCase "stuck failed: the plan says the state, the last error, and what each choice keeps or loses" $ withFiles $ \fs mgr _ -> do
            (sid, _, s1) <- stuckAfterEdit fs mgr
            Right p <- recoveryPlan mgr sid
            p.rpRecord.recState @?= SbFailed
            p.rpRecord.recDetail @?= Just "sandbox_failed: start: boom"
            p.rpInstanceStatus @?= Just InstanceRunning
            fmap (.snapId) p.rpLastGood @?= Just s1.snapId
            p.rpKeep.ceAvailable @?= Right ()
            p.rpDiscard.ceAvailable @?= Right ()
            assertBool "discard says it loses the edits since s1" (any (s1.snapId `Text.isInfixOf`) p.rpDiscard.ceLoses)
            assertBool "keep loses no file" (not (any ("file" `Text.isInfixOf`) p.rpKeep.ceLoses))
            -- the plan changed nothing
            stateOf mgr sid >>= (@?= Just SbFailed)
        , testCase "keep: a snapshot of the instance, then a new instance from it with every file" $ withFiles $ \fs mgr evs -> do
            (sid, _, s1) <- stuckAfterEdit fs mgr
            Right o <- recoverSandbox mgr sid RecoverKeep 2
            Just taken <- pure o.roSnapshotTaken
            o.roStartedFrom @?= taken
            Right inst <- pure o.roStarted
            Fake.fakeFileOf fs inst.irName "/work/after" >>= (@?= Just "an edit since s1")
            Fake.fakeFileOf fs inst.irName "/work/before" >>= (@?= Just "in s1")
            stateOf mgr sid >>= (@?= Just SbRunning)
            snaps <- readTVarIO fs.fsSnapshots
            rows <- mgr.smStore.sstSnapshots
            -- nothing was dropped: s1 is still there, next to the recovery's
            assertBool "s1 kept" (Map.member s1.snapRef snaps)
            [(r.snapReason, r.snapParent) | r <- rows, r.snapId == taken] @?= [(ReasonRecover, Just s1.snapId)]
            notice <- takeNotice mgr sid
            assertBool "the model is told" (maybe False ("keeping file changes" `Text.isInfixOf`) notice)
            [e] <- recoveredEvents evs
            KeyMap.lookup "choice" e @?= Just "keep"
            KeyMap.lookup "previous_state" e @?= Just "failed"
            KeyMap.lookup "started" e @?= Just (Aeson.Bool True)
        , testCase "discard: the last good snapshot again, the edits since are gone, no snapshot dropped" $ withFiles $ \fs mgr evs -> do
            (sid, _, s1) <- stuckAfterEdit fs mgr
            before <- readTVarIO fs.fsSnapshots
            Right o <- recoverSandbox mgr sid RecoverDiscard 2
            o.roSnapshotTaken @?= Nothing
            o.roStartedFrom @?= s1.snapId
            Right inst <- pure o.roStarted
            Fake.fakeFileOf fs inst.irName "/work/after" >>= (@?= Nothing)
            Fake.fakeFileOf fs inst.irName "/work/before" >>= (@?= Just "in s1")
            readTVarIO fs.fsSnapshots >>= (@?= before)
            Map.size <$> readTVarIO fs.fsInstances >>= (@?= 1)
            notice <- takeNotice mgr sid
            assertBool "the model is told" (maybe False ("discarding recent file changes" `Text.isInfixOf`) notice)
            [e] <- recoveredEvents evs
            KeyMap.lookup "choice" e @?= Just "discard"
        , testCase "the instance is gone: keep is refused and changes nothing; discard restarts" $ withFiles $ \fs mgr _ -> do
            (sid, old, s1) <- stuckAfterEdit fs mgr
            atomically $ modifyTVar' fs.fsInstances (Map.delete old)
            Right p <- recoveryPlan mgr sid
            p.rpInstanceStatus @?= Just InstanceUnknown
            assertBool "keep unavailable" (isLeft p.rpKeep.ceAvailable)
            Left (SandboxFailed "recover" _) <- recoverSandbox mgr sid RecoverKeep 2
            Just r <- recordOf mgr sid
            r.recState @?= SbFailed
            Right o <- recoverSandbox mgr sid RecoverDiscard 2
            o.roStartedFrom @?= s1.snapId
        , testCase "a missing snapshot: discard falls back to the newest one the backend still has, rows kept" $ withFiles $ \fs mgr _ -> do
            (sid, _, s1) <- stuckAfterEdit fs mgr
            -- a newer snapshot whose image vanished behind the server's back
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recState = SbRunning}
            Right s2 <- snapshotNow mgr sid ReasonManual Nothing 2
            Just r2 <- recordOf mgr sid
            mgr.smStore.sstPut sid r2{recState = SbFailed}
            atomically $ modifyTVar' fs.fsSnapshots (Map.delete s2.snapRef)
            Right p <- recoveryPlan mgr sid
            fmap (.snapId) p.rpLastGood @?= Just s1.snapId
            p.rpMissing @?= [s2.snapId]
            assertBool "said" (any (s2.snapId `Text.isInfixOf`) p.rpDiscard.ceLoses)
            Right o <- recoverSandbox mgr sid RecoverDiscard 2
            o.roStartedFrom @?= s1.snapId
            assertBool "started" (isRight o.roStarted)
            rows <- mgr.smStore.sstSnapshots
            map (.snapId) rows @?= [s1.snapId, s2.snapId]
        , testCase "resuming with the snapshot gone: no instance is asked for, the error says so and what to do, and discard goes on" $ withFiles $ \fs mgr0 _ -> do
            creates <- newIORef (0 :: Int)
            let b = fs.fsBackend
                counting = b{sbCreate = \n spec labels from -> modifyIORef' creates (+ 1) >> b.sbCreate n spec labels from}
                mgr = mgr0{smHosts = singleHost counting}
            (sid, s1) <- snapshotted mgr
            before <- readIORef creates
            atomically $ writeTVar fs.fsSnapshots Map.empty
            Left e <- ensureRunning mgr sid
            let said = sandboxErrorText e
            forM_ [s1.snapId, "is gone", "nothing was pulled", "discard", "the image img"] $ \w ->
                assertBool (Text.unpack said) (w `Text.isInfixOf` said)
            readIORef creates >>= (@?= before)
            fmap (\r -> (r.recState, r.recDetail)) <$> recordOf mgr sid >>= (@?= Just (SbFailed, Just said))
            -- the next try says the same, and the operator's choice restarts it
            ensureRunning mgr sid >>= (@?= Left e)
            Right o <- recoverSandbox mgr sid RecoverDiscard 1
            o.roStartedFrom @?= "image"
            assertBool "started" (isRight o.roStarted)
        , testCase "resuming with the snapshot's row gone does not start from the image in silence" $ withFiles $ \_ mgr _ -> do
            (sid, s1) <- snapshotted mgr
            mgr.smStore.sstDeleteSnapshot s1.snapId
            Left e <- ensureRunning mgr sid
            assertBool (show e) ((s1.snapId <> " is gone") `Text.isInfixOf` sandboxErrorText e)
        , testCase "an instance that still exists is not removed when its snapshot is gone" $ withFiles $ \fs mgr0 _ -> do
            let b = fs.fsBackend
                mgr = mgr0{smHosts = singleHost b{sbStart = \_ -> pure (Left (SandboxFailed "start" "boom"))}}
            (sid, old, _) <- stuckAfterEdit fs mgr0
            void (b.sbStop (InstanceRef "fake" (SandboxHostId "here") old))
            atomically $ writeTVar fs.fsSnapshots Map.empty
            Left _ <- ensureRunning mgr sid
            Fake.fakeFileOf fs old "/work/after" >>= (@?= Just "an edit since s1")
        , testCase "no snapshot at all: discard starts from the image" $ withFiles $ \fs mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            Right inst <- ensureRunning mgr sid
            void (Fake.fakeWrite fs inst.irName "/work/f" "x")
            Right p <- recoveryPlan mgr sid
            p.rpLastGood @?= Nothing
            p.rpDiscard.ceStartsFrom @?= "the image img"
            Right o <- recoverSandbox mgr sid RecoverDiscard 0
            o.roStartedFrom @?= "image"
            Right inst' <- pure o.roStarted
            Fake.fakeFileOf fs inst'.irName "/work/f" >>= (@?= Nothing)
        , testCase "a failed keep snapshot leaves the instance and its files as they were" $ withManager defaultSandboxConfig $ \fb mgr -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            Right inst <- ensureRunning mgr sid
            atomically $ writeTVar fb.fbFailSnapshot True
            Left _ <- recoverSandbox mgr sid RecoverKeep 1
            Map.member inst.irName <$> readTVarIO fb.fbInstances >>= (@?= True)
            fmap (.recInstance) <$> recordOf mgr sid >>= (@?= Just (Just inst))
        , testCase "retention keeps a recovery's snapshot and the last good one before it" $ withFiles $ \fs mgr _ -> do
            (sid, _, s1) <- stuckAfterEdit fs mgr
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recSpec = r.recSpec{specSnapshotKeep = Just 0}}
            Right o <- recoverSandbox mgr sid RecoverKeep 2
            Just taken <- pure o.roSnapshotTaken
            -- the next run moves on: newer snapshots, then retention
            forM_ [3, 4 :: Int] $ \n -> void (snapshotNow mgr sid ReasonManual Nothing n)
            _ <- applyRetention mgr sid
            rows <- map (.snapId) <$> mgr.smStore.sstSnapshots
            assertBool (show rows) (s1.snapId `elem` rows && taken `elem` rows)
        , testCase "a concurrent reconcile waits for the recovery, and drops nothing it took" $ do
            fs <- Fake.fakeSandbox (SandboxHostId "here") "default"
            committed <- newEmptyMVar
            let slow =
                    fs.fsBackend
                        { sbSnapshot = \i k n ls -> do
                            res <- fs.fsBackend.sbSnapshot i k n ls
                            -- the image exists and has no row yet: a stray to a reconcile
                            putMVar committed ()
                            threadDelay 300000
                            pure res
                        }
            st <- mkMemorySandboxStore
            mgr <- newSandboxManager defaultSandboxConfig (singleHost slow) st
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            Right inst <- ensureRunning mgr sid
            void (Fake.fakeWrite fs inst.irName "/work/f" "keep me")
            done <- newEmptyMVar
            _ <- forkIO (recoverSandbox mgr sid RecoverKeep 1 >>= putMVar done)
            takeMVar committed
            rep <- reconcile mgr
            Right o <- takeMVar done
            Just taken <- pure o.roSnapshotTaken
            rep.rrDroppedSnapshots @?= []
            Just row <- (\rows -> lookup taken [(x.snapId, x) | x <- rows]) <$> st.sstSnapshots
            Map.member row.snapRef <$> readTVarIO fs.fsSnapshots >>= (@?= True)
            -- the reconcile saw the recovery's result: a running instance, adopted
            rep.rrAdopted @?= [sid]
        , testCase "reconciliation keeps an unrecorded snapshot of a session it still has, drops one of none" $ withFiles $ \fs mgr _ -> do
            sid <- newSid
            gone <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec "img") False
            let name s = sidText' s <> ":snap_000000000000"
            atomically $ modifyTVar' fs.fsSnapshots (Map.insert (name sid) Map.empty . Map.insert (name gone) Map.empty)
            mapM_ (longAgo mgr . snapshotKey . name) [sid, gone]
            rep <- reconcile mgr
            rep.rrKeptSnapshots @?= [name sid]
            rep.rrDroppedSnapshots @?= [name gone]
            Map.keys <$> readTVarIO fs.fsSnapshots >>= (@?= [name sid])
        , testCase "a session with no sandbox, or one elsewhere, cannot be recovered" $ withFiles $ \_ mgr _ -> do
            sid <- newSid
            r <- recoveryPlan mgr sid
            assertBool "no sandbox" (isLeft r)
            other <- newSid
            mgr.smStore.sstPut other (recordOn "elsewhere")
            Left e <- recoverSandbox mgr other RecoverDiscard 0
            e @?= SandboxElsewhere (SandboxHostId "elsewhere")
        ]
  where
    sidText' = sidOf

sidOf :: SessionId -> Text
sidOf (SessionId u) = Data.UUID.toText u

-------------------------------------------------------------------------------
-- ToolFs
-------------------------------------------------------------------------------

{- | The laws every 'ToolFs' keeps, run against 'hostFs' and 'sandboxFs'
(the latter with its commands run on this machine, and again inside a
real instance below). The directory is absolute and empty.
-}
toolFsLaws :: ToolFs -> FilePath -> Assertion
toolFsLaws fs dir = do
    let f = dir <> "/a/b/file.txt"
    -- a missing file reads as missing and stats as nothing
    fs.fsRead f >>= (@?= Left (FsNotFound f))
    fs.fsStat f >>= (@?= Right Nothing)
    -- an atomic write creates the parents; a read gives the bytes back
    fs.fsWriteAtomic f "hello\nworld\n" >>= (@?= Right ())
    fs.fsRead f >>= (@?= Right "hello\nworld\n")
    fs.fsStat f >>= \case
        Right (Just st) -> (st.fstKind, st.fstSize) @?= (KindFile, 12)
        other -> assertFailure (show other)
    fsDirExists fs (dir <> "/a/b") >>= (@?= True)
    fsFileExists fs (dir <> "/a/b") >>= (@?= False)
    -- an in-place write replaces the content
    fs.fsWrite f "x" >>= (@?= Right ())
    fs.fsRead f >>= (@?= Right "x")
    -- a directory is not read as a file
    fs.fsRead (dir <> "/a") >>= assertBool "a directory read fails" . isLeft
    -- reading many is reading each, in order
    fs.fsWriteAtomic (dir <> "/a/.hidden") "h" >>= (@?= Right ())
    many <- fs.fsReadMany [f, dir <> "/missing", dir <> "/a/.hidden"]
    many @?= [Right "x", Left (FsNotFound (dir <> "/missing")), Right "h"]
    -- canonical paths need not exist
    fs.fsCanonical (dir <> "/a/./b/../b/new") >>= (@?= Right (dir <> "/a/b/new"))
    -- names include hidden ones; listings filter them unless asked
    fs.fsMkdir (dir <> "/a/c/d") >>= (@?= Right ())
    fs.fsListNames (dir <> "/a") >>= fmap sort . either (assertFailure . show) pure >>= (@?= [".hidden", "b", "c"])
    let names = fmap (sort . map (drop (length dir + 1) . fileEntryPath))
    fs.fsListTree (ListDirectoryOp (dir <> "/a") [] False False []) >>= either (assertFailure . show) pure . names >>= (@?= ["a/b", "a/c"])
    fs.fsListTree (ListDirectoryOp (dir <> "/a") [] True True []) >>= either (assertFailure . show) pure . names >>= (@?= ["a/.hidden", "a/b", "a/b/file.txt", "a/c", "a/c/d"])
    fs.fsListTree (ListDirectoryOp (dir <> "/nope") [] False False []) >>= assertBool "a missing directory fails" . isLeft
    -- skipped paths are left out with what is under them (a directory is pruned)
    fs.fsListTree (ListDirectoryOp (dir <> "/a") [] True True ["b/", ".hidden"]) >>= either (assertFailure . show) pure . names >>= (@?= ["a/c", "a/c/d"])
    -- remove takes a file or a tree
    fs.fsRemove (dir <> "/a/c") >>= (@?= Right ())
    fsDirExists fs (dir <> "/a/c") >>= (@?= False)
    -- a command runs and reports its output
    fs.fsExec ["sh", "-c", "echo out; echo err >&2; exit 3"] >>= \case
        Right o -> (o.eoExit, o.eoStdout, o.eoStderr) @?= (ExitFailure 3, "out\n", "err\n")
        Left e -> assertFailure (show e)

-- | A developer toolbox with the file capabilities, allowed under @root@.
devToolbox :: FilePath -> IO Dev.Toolbox
devToolbox root = do
    let desc =
            DeveloperToolboxDescription
                { developerToolboxName = "dev"
                , developerToolboxDescription = "d"
                , developerToolboxCapabilities = [DevToolReadFileRange, DevToolWriteFileRange, DevToolPatchFile, DevToolSearchFiles, DevToolListDirectory, DevToolBuildCommand]
                , developerToolboxBuildCommand = Just ["sh", "-c", "cat /work/f.txt | wc -l"]
                , developerToolboxWholeReadMaxLines = Nothing
                , developerToolboxWholeReadMaxBytes = Nothing
                , developerToolboxFileSandbox = Just (InlineFileSandbox (FileSandboxConfig (DirectoryRecursive root) Nothing Nothing))
                , developerToolboxActivation = Nothing
                }
    Dev.initializeToolbox nullTracer desc >>= either assertFailure' pure

-- | The developer toolbox's file capabilities against a filesystem whose @/work@ is @root@'s view.
devToolboxOn :: ToolFs -> FilePath -> Assertion
devToolboxOn fs root = do
    box0 <- devToolbox root
    let box = box0{Dev.toolboxFs = fs}
        f = root <> "/f.txt"
    Dev.executeWriteFileRange nullTracer box f "whole" ["one\ntwo\nthree\n"] Nothing >>= assertBool "write" . isRight
    Dev.executeReadFileRange nullTracer box f "2" >>= \case
        Right r -> Dev.readFileContent r @?= "2\ttwo\n"
        Left e -> assertFailure (show e)
    Dev.executePatchFile nullTracer box f "@@ -2,1 +2,1 @@\n-two\n+TWO\n" Nothing >>= assertBool "patch" . isRight
    fs.fsRead f >>= (@?= Right "one\nTWO\nthree\n")
    Dev.executeSearchFiles nullTracer box root "TWO" Dev.defaultSearchOptions >>= \case
        Right r -> Dev.searchTotalMatches r @?= 1
        Left e -> assertFailure (show e)
    Dev.executeListDirectory box (defaultListingArgs root) >>= \case
        Right r -> Dev.listingEntryCount r @?= 1
        Left e -> assertFailure (show e)
    -- the file sandbox reads paths of this filesystem
    Dev.executeReadFileRange nullTracer box "/etc/hostname" "1" >>= assertBool "outside the file sandbox" . isLeft

toolFsTests :: TestTree
toolFsTests =
    testGroup
        "ToolFs (§9)"
        [ testCase "the laws hold on the host" $
            withSystemTempDirectory "toolfs" $ \dir -> toolFsLaws hostFs dir
        , testCase "the laws hold for the sandbox commands, run here" $
            withSystemTempDirectory "toolfs" $ \dir -> toolFsLaws (sandboxFs (localExecRunner dir)) dir
        , testCase "sandbox paths are relative to the workdir; writes keep a file's mode" $
            withSystemTempDirectory "toolfs" $ \dir -> do
                let fs = sandboxFs (localExecRunner dir)
                fs.fsWriteAtomic "rel.txt" "r" >>= (@?= Right ())
                BS8.readFile (dir <> "/rel.txt") >>= (@?= "r")
                writeTool (dir <> "/x.sh") "#!/bin/sh\n"
                fs.fsWriteAtomic (dir <> "/x.sh") "#!/bin/sh\necho\n" >>= (@?= Right ())
                p <- getPermissions (dir <> "/x.sh")
                assertBool "still executable" (executable p)
        , testCase "the developer toolbox works the same on both" $ do
            withSystemTempDirectory "toolfs" $ \dir -> devToolboxOn hostFs dir
            withSystemTempDirectory "toolfs" $ \dir -> devToolboxOn (sandboxFs (localExecRunner dir)) dir
        , testCase "a session without a sandbox gets the host" $ do
            fs <- toolFsFor Nothing
            fsIsHost fs @?= True
        ]

-------------------------------------------------------------------------------
-- Skills' scripts (§9)
-------------------------------------------------------------------------------

{- | A skill @greet@ in @DIR/skills/greet@, with one script. It leaves a file
in @DIR/ran-here@ each time it runs where that directory can be written, so on
the host, whatever it answers.
-}
withSkill :: String -> (FilePath -> OSAgentNode -> ToolRegistration -> IO a) -> IO a
withSkill body k = withSystemTempDirectory "agents-skill" $ \dir0 -> do
    dir <- canonicalizePath dir0
    let skill = dir </> "skills" </> "greet"
    createDirectoryIfMissing True (skill </> "scripts")
    createDirectory (skill </> "references")
    createDirectory (dir </> "ran-here")
    writeFile (skill </> "SKILL.md") "---\nname: greet\ndescription: d\n---\n\n# Greet\n"
    writeFile (skill </> "references" </> "note.txt") "a note"
    writeTool (skill </> "scripts" </> "hello.sh") $
        describeThen
            "{\"slug\": \"hello\", \"description\": \"d\", \"args\": [{\"name\": \"who\", \"description\": \"d\", \"type\": \"string\", \"backing_type\": \"string\", \"arity\": \"optional\", \"mode\": \"positional\"}, {\"name\": \"TOKEN\", \"description\": \"d\", \"type\": \"string\", \"backing_type\": \"string\", \"arity\": \"optional\", \"mode\": \"env\"}, {\"name\": \"body\", \"description\": \"d\", \"type\": \"string\", \"backing_type\": \"string\", \"arity\": \"optional\", \"mode\": \"stdin\"}]}"
            (unlines ["touch '" <> dir <> "/ran-here/x' 2>/dev/null", body])
    -- named through a link, as a home directory or a deployment can be
    createDirectoryLink (dir </> "skills") (dir </> "linked")
    store <- loadSkillsFromSources nullTracer [SkillDirectory (dir </> "linked")] >>= either (assertFailure . Text.unpack) pure
    node <- testNode "{\"slug\": \"lead\", \"sessionSandbox\": {\"image\": \"img\"}}"
    let regs = concatMap skillToToolRegistrations (allSkills store)
    atomically $ writeTVar node.osNodeTools regs
    case regs of
        [_, script] -> k dir node script
        _ -> assertFailure ("expected a describe tool and a script, got " <> show (length regs))

callTool :: ToolRegistration -> ToolExecutionContext -> Aeson.Value -> IO String
callTool reg ctx args =
    ToolBase.toolRun reg.innerTool nullTracer ctx args >>= \case
        ToolBase.BlobToolSuccess _ out _ -> pure (BS8.unpack out)
        other -> assertFailure ("expected the script's output, got " <> show other)

ranOnHost :: FilePath -> IO Bool
ranOnHost dir = doesFileExist (dir </> "ran-here" </> "x")

skillTests :: TestTree
skillTests =
    testGroup
        "the scripts of skills"
        [ testCase "a sandbox that cannot run the script is the call's error, never a run on the host" $
            withSkill "echo ran" $ \dir _ script -> do
                fb <- fakeBackend "here"
                st <- mkMemorySandboxStore
                mgr <- newSandboxManager defaultSandboxConfig (singleHost fb.fbBackend) st
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec "img") False
                ctx <- sandboxCtx mgr sid
                hook <- maybe (assertFailure "no hook") pure ctx.ctxSessionSandbox
                out <- callTool script ctx{ctxSessionSandbox = Just hook{sshWrap = \_ -> pure (Left "sandbox_failed: start: no")}} (Aeson.object [])
                assertBool out ("the script was not run" `isInfixOf` out && "sandbox_failed: start: no" `isInfixOf` out)
                -- a session deleted between the question and the launch
                asked <- newIORef (0 :: Int)
                let once = modifyIORef' asked (+ 1) >> (== 1) <$> readIORef asked
                gone <- callTool script ctx{ctxSessionSandbox = Just hook{sshActive = once, sshWrap = \_ -> pure (Left "this session has no sandbox")}} (Aeson.object [])
                assertBool gone ("this session has no sandbox" `isInfixOf` gone)
                ranOnHost dir >>= (@?= False)
        , testCase "without a sandbox the script runs on the host" $
            withSkill "echo \"$HOME\"" $ \dir _ script -> do
                fb <- fakeBackend "here"
                st <- mkMemorySandboxStore
                mgr <- newSandboxManager defaultSandboxConfig (singleHost fb.fbBackend) st
                -- a server with a backend, a session whose agent asks for none
                ctx <- newSid >>= sandboxCtx mgr
                home <- readProcessWithExitCode "sh" ["-c", "echo \"$HOME\""] ""
                out <- callTool script ctx (Aeson.object [])
                (ExitSuccess, out, "") @?= home
                ranOnHost dir >>= (@?= True)
        , testCase "a skill's directory is mounted, under the operator's rules, and a helper with one needs a sandbox" $
            withSkill "echo ran" $ \dir node _ -> do
                needs <- nodeSandboxNeeds node
                needs.snToolDirs @?= [dir </> "skills" </> "greet"]
                fb <- fakeBackend "here"
                st <- mkMemorySandboxStore
                let load rule n = do
                        mgr <- newSandboxManager defaultSandboxConfig{scHostMounts = rule} (singleHost fb.fbBackend) st
                        checkSandboxNeeds (Just mgr) defaultToolRuntimeConfig n
                allowed <- either assertFailure pure (parseAllowedMount dir)
                load AnyHostMounts node >>= (@?= [])
                load (OnlyHostMounts [allowed]) node >>= (@?= [])
                load (OnlyHostMounts []) node >>= \case
                    [why] -> assertBool (Text.unpack why) (all (`Text.isInfixOf` why) ["skills/greet", "--session-sandbox-no-host-mounts", "a skill of this agent"])
                    other -> assertFailure (show other)
                parent <- testNode "{\"slug\": \"boss\", \"sessionSandbox\": {\"image\": \"img\"}, \"extraAgents\": [{\"slug\": \"lead\", \"path\": \"lead.json\", \"sandbox\": \"none\"}]}"
                helper <- testNode "{\"slug\": \"lead\"}"
                let family = parent{osNodeChildren = [helper{osNodeTools = node.osNodeTools}]}
                (.snToolDirs) <$> nodeSandboxNeeds family >>= (@?= [dir </> "skills" </> "greet"])
                load AnyHostMounts family >>= \case
                    [why] -> assertBool (Text.unpack why) ("sandbox: none" `Text.isInfixOf` why)
                    other -> assertFailure (show other)
        , testCase "in podman, the script runs in the container with its skill's files read-only (skipped without podman)" $
            withSkill
                ( unlines
                    [ "echo \"sandbox=$AGENT_SANDBOX pwd=$PWD home=$HOME path=$PATH who=$2 token=$TOKEN body=$(cat)\""
                    , "echo \"note=$(cat \"$(dirname \"$0\")/../references/note.txt\")\""
                    , "touch \"$(dirname \"$0\")/new\" 2>/dev/null && echo writable"
                    , "echo kept > made-inside; exit \"${2:-0}\""
                    ]
                )
                $ \dir node script -> withPodman $ \mgr _ -> do
                    needs <- nodeSandboxNeeds node
                    sid <- newSid
                    let mounts = [SandboxMount d d False | d <- needs.snToolDirs]
                    _ <- createRecord mgr sid (defaultSandboxSpec testImage){specMounts = mounts} False
                    ctx <- sandboxCtx mgr sid
                    out <- callTool script ctx (Aeson.object ["who" Aeson..= ("0" :: Text), "TOKEN" Aeson..= ("t" :: Text), "body" Aeson..= ("in" :: Text)])
                    out @?= "sandbox=1 pwd=/work home=/root path=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin who=0 token=t body=in\nnote=a note\n"
                    (_, made, _) <- execIn mgr sid ["cat", "/work/made-inside"]
                    made @?= "kept\n"
                    failed <- callTool script ctx (Aeson.object ["who" Aeson..= ("127" :: Text)])
                    assertBool failed ("Script failed with exit code 127" `isInfixOf` failed && "note=a note" `isInfixOf` failed)
                    ranOnHost dir >>= (@?= False)
        , testCase "in podman, a session created without the skill says so (skipped without podman)" $
            withSkill "echo ran" $ \dir _ script -> withPodman $ \mgr _ -> do
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
                ctx <- sandboxCtx mgr sid
                out <- callTool script ctx (Aeson.object [])
                assertBool out ("the script was not run" `isInfixOf` out && "Start a new session" `isInfixOf` out)
                ranOnHost dir >>= (@?= False)
        , testCase "in podman, a cancel ends the script inside (skipped without podman)" $
            withSkill "sleep 302 & sleep 303" $ \_ node script -> withPodman $ \mgr _ -> do
                needs <- nodeSandboxNeeds node
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec testImage){specMounts = [SandboxMount d d False | d <- needs.snToolDirs]} False
                ctx <- sandboxCtx mgr sid
                let sleeping = (\(_, o, _) -> "sleep 30" `isInfixOf` o) <$> execIn mgr sid ["sh", "-c", "cat /proc/[0-9]*/cmdline 2>/dev/null | tr '\\0' ' '"]
                running <- newEmptyMVar
                void (forkIO (timeout 4000000 (callTool script ctx (Aeson.object [])) >>= putMVar running))
                waitFor 3 sleeping
                takeMVar running >>= (@?= Nothing)
                waitFor 10 (not <$> sleeping)
        ]

-------------------------------------------------------------------------------
-- Real podman
-------------------------------------------------------------------------------

-- | A small image the development machine has; the test is skipped without it.
testImage :: Text
testImage = "docker.io/library/debian:bookworm-slim"

-- | An image with bubblewrap, built by the developer; the bwrap test is skipped without it.
bwrapImage :: Text
bwrapImage = "localhost/agents-exe-test-bwrap:latest"

withPodman :: (SandboxManager -> SandboxBackend -> IO ()) -> IO ()
withPodman = withPodmanImage testImage

withPodmanImage :: Text -> (SandboxManager -> SandboxBackend -> IO ()) -> IO ()
withPodmanImage = withPodmanWith id

withPodmanWith :: (PodmanConfig -> PodmanConfig) -> Text -> (SandboxManager -> SandboxBackend -> IO ()) -> IO ()
withPodmanWith tweak image k = do
    exe <- findExecutable "podman"
    case exe of
        Nothing -> putStrLn "  (skipped: no podman on this machine)"
        Just _ -> do
            (code, _, _) <- readProcessWithExitCode "podman" ["image", "exists", Text.unpack image] ""
            if code /= ExitSuccess
                then putStrLn ("  (skipped: podman has no " <> Text.unpack image <> ")")
                else do
                    store <- Text.pack . show <$> UUIDv4.nextRandom
                    let b = podmanBackend (tweak (defaultPodmanConfig (SandboxHostId ("test-" <> store))))
                    st <- mkMemorySandboxStore
                    mgr <- newSandboxManager defaultSandboxConfig{scStoreId = store} (singleHost b) st
                    r <- try (k mgr b)
                    -- clean up whatever the test left
                    recs <- st.sstList
                    void (deleteSandboxes mgr False (map fst recs))
                    either (\(e :: SomeException) -> assertFailure (show e)) pure r

{- | A minimal MCP server over stdio: one tool, @where@, answering where it
runs and how many times it was started there.
-}
mcpServerScript :: String
mcpServerScript =
    unlines
        [ "#!/bin/bash"
        , "f=/tmp/agents-mcp-test-starts-$(hostname)"
        , "n=$(( $(cat \"$f\" 2>/dev/null || echo 0) + 1 )); echo $n > \"$f\""
        , "if [ -n \"$AGENT_SANDBOX\" ]; then where=sandbox; else where=host; fi"
        , "while IFS= read -r line; do"
        , "  id=$(printf '%s' \"$line\" | sed -n 's/.*\"id\" *: *\\([0-9][0-9]*\\).*/\\1/p')"
        , "  case \"$line\" in"
        , "    *'\"method\":\"initialize\"'*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"protocolVersion\":\"2024-11-05\",\"capabilities\":{\"tools\":{}},\"serverInfo\":{\"name\":\"t\",\"version\":\"1\"}}}\\n' \"$id\" ;;"
        , "    *'\"method\":\"tools/list\"'*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"tools\":[{\"name\":\"where\",\"description\":\"d\",\"inputSchema\":{\"type\":\"object\",\"properties\":{}}}]}}\\n' \"$id\" ;;"
        , "    *'\"method\":\"tools/call\"'*) printf '{\"jsonrpc\":\"2.0\",\"id\":%s,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"%s %s %s\"}]}}\\n' \"$id\" \"$where\" \"$n\" \"$(hostname)-$$\" ;;"
        , "  esac"
        , "done"
        ]

minimalAgentJson :: LBS8.ByteString
minimalAgentJson = "{\"slug\":\"a\",\"flavor\":\"OpenAIv1\",\"modelUrl\":\"http://localhost\",\"apiKeyId\":\"k\",\"modelName\":\"m\",\"announce\":\"a\",\"systemPrompt\":[\"s\"]}"

assertFailure' :: String -> IO a
assertFailure' e = assertFailure e >> fail e

-- | A tool call's context in a session with a sandbox.
sandboxCtx :: SandboxManager -> SessionId -> IO ToolExecutionContext
sandboxCtx mgr sid = do
    let base = mkMinimalContext sid (ConversationId nil) (TurnId nil) (\_ _ -> fail "no portal")
    pure base{ctxSessionSandbox = Just (hookFor mgr (pure 0) sid)}

writeTool :: FilePath -> String -> IO ()
writeTool path content = do
    writeFile path content
    perms <- getPermissions path
    setPermissions path (setOwnerExecutable True perms)

describeThen :: String -> String -> String
describeThen json body =
    unlines ["#!/usr/bin/env bash", "if [[ \"$1\" == \"describe\" ]]; then", "  cat << 'EOF'", json, "EOF", "  exit 0", "fi", body]

loadTool :: FilePath -> IO Bash.ScriptDescription
loadTool = loadToolWith defaultToolRuntimeConfig

loadToolWith :: ToolRuntimeConfig -> FilePath -> IO Bash.ScriptDescription
loadToolWith cfg path = Bash.loadScriptWith cfg nullTracer path >>= either (\e -> assertFailure (show e)) pure

nullTracer :: Tracer IO a
nullTracer = Tracer (const (pure ()))

breakOn :: String -> String -> (String, String)
breakOn pat str = go [] str
  where
    go acc rest@(c : cs)
        | pat `isPrefixOf` rest = (reverse acc, rest)
        | otherwise = go (c : acc) cs
    go acc [] = (reverse acc, [])

-- | Poll a condition every 200 ms, for at most so many seconds.
waitFor :: Int -> IO Bool -> Assertion
waitFor seconds cond = go (seconds * 5)
  where
    go n = do
        ok <- cond
        if ok then pure () else if n <= 0 then assertFailure "timed out" else threadDelay 200000 >> go (n - 1)

execIn :: SandboxManager -> SessionId -> [String] -> IO (ExitCode, String, String)
execIn mgr sid argv =
    sshExec (hookFor mgr (pure 0) sid) (ExecRequest argv [] Nothing Nothing False) >>= \case
        Left e -> assertFailure (Text.unpack e) >> pure (ExitFailure 1, "", "")
        Right l -> readCreateProcessWithExitCode (proc (launchCommand l) (launchArgs l)) ""

podmanTests :: TestTree
podmanTests =
    testGroup
        "against real podman (skipped where podman is missing)"
        [ testCase "the file browser lists and reads inside the container, and not once it is stopped" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleStop){specImage = testImage} False
            -- nothing runs yet: nothing is started for a read
            notYet <- withRunningInstance mgr sid (\_ _ -> pure ())
            either (\case NotRunning st -> st @?= SbNone; _ -> assertFailure "expected NotRunning") (const (assertFailure "expected NotRunning")) notYet
            (c, _, e) <- execIn mgr sid ["sh", "-c", "mkdir -p d && printf 'a,b\\n1,2\\n' > 'my file.csv' && ln -s /etc etc-link && ln -s /nowhere dangling && head -c 3000 /dev/zero > big"]
            (c, e) @?= (ExitSuccess, "")
            Right (Right listing) <- withRunningInstance mgr sid (\w ex -> Files.listDirectory ex w "")
            listing.dlPath @?= "/work"
            [(x.feName, x.feType, x.feLink) | x <- listing.dlEntries]
                @?= [("d", "dir", False), ("etc-link", "dir", True), ("big", "file", False), ("dangling", "link", True), ("my file.csv", "file", False)]
            Right (Right etc) <- withRunningInstance mgr sid (\w ex -> Files.listDirectory ex w "etc-link")
            etc.dlPath @?= "/etc"
            assertBool "/etc lists debian_version" ("debian_version" `elem` map (.feName) etc.dlEntries)
            Right (Right csv) <- withRunningInstance mgr sid (\w ex -> Files.readSandboxFile ex w 1000 "my file.csv")
            (csv.fcBytes, csv.fcContentType, csv.fcName) @?= ("a,b\n1,2\n", "text/csv; charset=utf-8", "my file.csv")
            Right (Right abs') <- withRunningInstance mgr sid (\w ex -> Files.readSandboxFile ex w 1000 "/etc/debian_version")
            assertBool "an absolute path" (BS8.isPrefixOf "12" abs'.fcBytes)
            withRunningInstance mgr sid (\w ex -> Files.readSandboxFile ex w 1000 "big") >>= \case
                Right (Left (Files.FileTooLarge (Just 3000) 1000)) -> pure ()
                other -> assertFailure ("expected too large, got " <> either (const "no access") (either show (const "content")) other)
            withRunningInstance mgr sid (\w ex -> Files.readSandboxFile ex w 1000 "nope") >>= \case
                Right (Left Files.FileNotFound) -> pure ()
                _ -> assertFailure "expected not found"
            withRunningInstance mgr sid (\w ex -> Files.readSandboxFile ex w 1000 "d") >>= \case
                Right (Left (Files.FileWrongKind _)) -> pure ()
                _ -> assertFailure "expected the wrong kind"
            armIdle mgr sid
            void (idleAll mgr)
            stopped <- withRunningInstance mgr sid (\_ _ -> pure ())
            either (\case NotRunning st -> st @?= SbStopped; _ -> assertFailure "expected NotRunning") (const (assertFailure "expected NotRunning")) stopped
        , testCase "show_file reads the file inside the container, and starts it for that" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleStop){specImage = testImage} False
            (c, _, e) <- execIn mgr sid ["sh", "-c", "mkdir -p out && printf 'a,b\\n1,2\\n' > out/t.csv"]
            (c, e) @?= (ExitSuccess, "")
            armIdle mgr sid
            void (idleAll mgr)
            stateOf mgr sid >>= (@?= Just SbStopped)
            -- no file sandbox on the host: only the session sandbox can serve it
            box <- ShowFileTests.showFileToolbox [Base.SystemToolShowFile] Nothing Nothing
            let hook = hookFor mgr (pure 0) sid
            SystemTools.executeShowFile box (Just hook) "out/t.csv" (Just "the table") >>= \case
                Right p -> do
                    (p.presentedMedia.mediaMimeType, p.presentedMedia.mediaFilename, p.presentedSize) @?= ("text/csv", Just "t.csv", 8)
                    p.presentedCaption @?= Just "the table"
                Left err -> assertFailure (show err)
            SystemTools.executeShowFile box (Just hook) "/work/nope.png" Nothing >>= \case
                Left (SystemTools.SystemInfoError err) -> assertBool (Text.unpack err) ("no such file" `Text.isInfixOf` err)
                other -> assertFailure ("expected not found, got " <> either show (const "a file") other)
        , testCase "a file written in one run is read after a stop and a start" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleStop){specImage = testImage} False
            (c1, _, e1) <- execIn mgr sid ["sh", "-c", "echo hello > state.txt && pwd"]
            c1 @?= ExitSuccess
            assertBool e1 True
            armIdle mgr sid
            void (idleAll mgr)
            stateOf mgr sid >>= (@?= Just SbStopped)
            (c2, out, _) <- execIn mgr sid ["cat", "/work/state.txt"]
            (c2, out) @?= (ExitSuccess, "hello\n")
        , testCase "secrets go through exec, never create; tool variables reach the process" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            Right l <- sshWrap (hookFor mgr (pure 0) sid) (Launch "sh" ["-c", "echo $MY_SECRET $AGENT_SANDBOX"] [("MY_SECRET", "s3cr3t")] Nothing)
            (_, out, _) <- readCreateProcessWithExitCode (proc (launchCommand l) (launchArgs l)) ""
            out @?= "s3cr3t 1\n"
            Just r <- recordOf mgr sid
            forM_ r.recInstance $ \i -> do
                (_, cfg, _) <- readProcessWithExitCode "podman" ["inspect", "--format", "{{.Config.Env}}", Text.unpack i.irName] ""
                assertBool "not in the container's configuration" (not ("s3cr3t" `isInfixOf` cfg))
        , testCase "snapshot, remove, restore, and three forks from one snapshot" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = testImage} False
            void (execIn mgr sid ["sh", "-c", "echo kept > /work/f"])
            armIdle mgr sid
            idleAll mgr >>= (@?= [sid])
            stateOf mgr sid >>= (@?= Just SbSnapshotted)
            (_, out, _) <- execIn mgr sid ["cat", "/work/f"]
            out @?= "kept\n"
            forks <- forM [1 .. 3 :: Int] $ \n -> do
                f <- newSid
                Just _ <- forkRecord mgr sid f Nothing 3 ReasonFork
                void (execIn mgr f ["sh", "-c", "echo fork" <> show n <> " >> /work/f"])
                pure f
            outs <- forM forks $ \f -> (\(_, o, _) -> o) <$> execIn mgr f ["cat", "/work/f"]
            outs @?= ["kept\nfork1\n", "kept\nfork2\n", "kept\nfork3\n"]
            -- a fork's writes do not reach the source
            (_, src, _) <- execIn mgr sid ["cat", "/work/f"]
            src @?= "kept\n"
        , testCase "a bash tool (v1) and a v2 oneshot run inside, in the workdir" $ withPodman $ \mgr _ ->
            withSystemTempDirectory "sandbox-tools" $ \dir -> do
                let v1 = dir <> "/v1"
                    v2 = dir <> "/v2"
                writeTool v1 (describeThen "{\"slug\": \"v1\", \"description\": \"d\", \"args\": []}" "echo \"$(pwd) $AGENT_SANDBOX $(cat /etc/debian_version | cut -c1-2)\"; echo made > made.txt")
                writeTool v2 (describeThen "{\"protocol\": 2, \"slug\": \"v2\", \"description\": \"d\", \"args\": [], \"runtime\": {\"environment\": {\"GREETING\": \"hi\"}}}" "printf '{\"g\": \"%s\", \"made\": \"%s\"}\\n' \"$GREETING\" \"$(cat /work/made.txt)\"")
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec testImage){specMounts = [SandboxMount dir dir False]} False
                ctx <- sandboxCtx mgr sid
                d1 <- loadTool v1
                r1 <- Bash.runValueWith defaultToolRuntimeConfig nullTracer d1 (Just ctx) (Aeson.object [])
                either (assertFailure . show) (\o -> Text.strip (TextEnc.decodeUtf8 o) @?= "/work 1 12") r1
                d2 <- loadTool v2
                r2 <- Bash.runValueWith defaultToolRuntimeConfig nullTracer d2 (Just ctx) (Aeson.object [])
                case r2 of
                    Right out -> do
                        let o = TextEnc.decodeUtf8 out
                        assertBool (Text.unpack o) ("\"made\":\"made\"" `Text.isInfixOf` o && "\"g\":\"hi\"" `Text.isInfixOf` o)
                    Left e -> assertFailure (show e)
                -- nothing ran on the host
                exists <- doesFileExist (dir <> "/made.txt")
                assertBool "host untouched" (not exists)
        , testCase "runtime.sandbox is enforced by bwrap inside the instance" $ withPodmanImage bwrapImage $ \mgr _ ->
            withSystemTempDirectory "sandbox-tools" $ \dir -> do
                let t = dir <> "/confined"
                writeTool t (describeThen "{\"protocol\": 2, \"slug\": \"c\", \"description\": \"d\", \"args\": [], \"runtime\": {\"sandbox\": {\"fs\": {\"read\": [], \"write\": [\"/work/out\"]}, \"net\": \"none\"}}}" "if echo x > /work/denied 2>/dev/null; then echo work:ok; else echo work:denied; fi; if echo x > /work/out/f 2>/dev/null; then echo out:ok; else echo out:denied; fi; if (exec 3<>/dev/tcp/1.1.1.1/53) 2>/dev/null; then echo net:ok; else echo net:denied; fi")
                sid <- newSid
                _ <- createRecord mgr sid (defaultSandboxSpec bwrapImage){specMounts = [SandboxMount dir dir False]} True
                void (execIn mgr sid ["mkdir", "-p", "/work/out"])
                ctx <- sandboxCtx mgr sid
                let cfg = defaultToolRuntimeConfig{sandboxMechanism = Just SandboxAuto}
                d <- loadToolWith cfg t
                r <- Bash.runValueWith cfg nullTracer d (Just ctx) (Aeson.object [])
                case r of
                    Right out -> do
                        let o = show out
                        assertBool o ("out:ok" `isInfixOf` o && "net:denied" `isInfixOf` o)
                    Left e -> assertFailure (show e)
                -- what the tool may write reached the instance; the rest did not
                (c1, _, _) <- execIn mgr sid ["test", "-e", "/work/out/f"]
                c1 @?= ExitSuccess
                (c2, _, _) <- execIn mgr sid ["test", "-e", "/work/denied"]
                assertBool "a write outside fs.write stayed in bwrap's own tmpfs" (c2 /= ExitSuccess)
        , testCase "fail closed: bwrap missing from the image fails the start" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) True
            r <- ensureRunning mgr sid
            case r of
                Left e -> assertBool (show e) ("bwrap" `Text.isInfixOf` sandboxErrorText e)
                Right _ -> assertFailure "started without bwrap"
            -- the instance it made is recorded, so a delete removes it; a retry fails the same way
            Just rec <- recordOf mgr sid
            (rec.recState, isJust rec.recInstance) @?= (SbFailed, True)
            ensureRunning mgr sid >>= either (const (pure ())) (const (assertFailure "started without bwrap"))
            fmap (.recInstance) <$> recordOf mgr sid >>= (@?= Just rec.recInstance)
        , testCase "the file interface and the developer toolbox work inside the instance" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            let fs = sandboxFs (hookExecRunner (hookFor mgr (pure 0) sid))
            void (execIn mgr sid ["mkdir", "-p", "/work/laws"])
            toolFsLaws fs "/work/laws"
            void (execIn mgr sid ["rm", "-rf", "/work/laws"])
            devToolboxOn fs "/work"
            -- the build command runs inside too
            box0 <- devToolbox "/work"
            Dev.executeBuildCommand box0{Dev.toolboxFs = fs} >>= \case
                Right out -> assertBool (Text.unpack out) ("exit code: 0" `Text.isInfixOf` out && "\n3\n" `Text.isInfixOf` out)
                Left e -> assertFailure (show e)
            -- and none of it reached the host
            doesFileExist "/work/f.txt" >>= (@?= False)
        , testCase "MCP servers: per session in the sandbox, restarted after a stop; on the host, shared" $ withPodman $ \mgr _ ->
            withSystemTempDirectory "sandbox-mcp" $ \dir -> do
                let srv = dir <> "/srv"
                writeTool srv mcpServerScript
                setMcpProbe (McpProbe (withProbeInstance mgr))
                let spec = (idleSpec IdleStop){specImage = testImage, specMounts = [SandboxMount dir dir False]}
                    server n runs = Base.McpSimpleBinary (Base.McpSimpleBinaryConfiguration n srv [] Nothing runs Nothing)
                agent0 <- either assertFailure' pure (Aeson.eitherDecode minimalAgentJson)
                let agent = agent0{Base.sessionSandbox = Just spec, Base.mcpServers = Just [server "insandbox" Nothing, server "onhost" (Just RunsHost)]}
                toolsV <- newTVarIO []
                release <- newTVarIO []
                servers <- newTVarIO []
                loaded <- loadMcpServers nullTracer Map.empty agent toolsV release servers
                assertBool "loads" (isNothing loaded)
                -- Both servers are kept on the node, the in-sandbox one as such.
                started <- readTVarIO servers
                [(McpToolbox.name b, isJust (McpToolbox.sessionResolver b)) | b <- started] @?= [("insandbox", True), ("onhost", False)]
                regs <- readTVarIO toolsV
                length regs @?= 2
                [inSandbox] <- pure [r | r <- regs, "insandbox" `isInfixOf` show r]
                [onHost] <- pure [r | r <- regs, "onhost" `isInfixOf` show r]
                s1 <- newSid
                s2 <- newSid
                forM_ [s1, s2] $ \s -> createRecord mgr s spec False
                let callAs :: SessionId -> ToolRegistration -> IO String
                    callAs sid reg = do
                        ctx <- sandboxCtx mgr sid
                        show <$> ToolBase.toolRun reg.innerTool nullTracer ctx (Aeson.object [])
                a1 <- callAs s1 inSandbox
                a2 <- callAs s2 inSandbox
                assertBool (a1 <> " / " <> a2) ("sandbox 1 " `isInfixOf` a1 && "sandbox 1 " `isInfixOf` a2 && a1 /= a2)
                h1 <- callAs s1 onHost
                h2 <- callAs s2 onHost
                assertBool h1 ("host " `isInfixOf` h1)
                h1 @?= h2
                runningSessionMcp s1 >>= (@?= ["insandbox"])
                -- the idle step stops the session's server with its instance; the next call starts it again
                void (stopNow mgr s1 Nothing)
                runningSessionMcp s1 >>= (@?= [])
                a1' <- callAs s1 inSandbox
                assertBool a1' ("sandbox 2 " `isInfixOf` a1')
                -- the other session's server was left alone
                callAs s2 inSandbox >>= (@?= a2)
                -- release the host server
                readTVarIO release >>= sequence_
        , testCase "a cancelled exec stops the process inside, and its children" $ withPodman $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            Right l <- sshExec (hookFor mgr (pure 0) sid) (ExecRequest ["sh", "-c", "sleep 300 & sleep 301"] [] Nothing Nothing True)
            (_, _, _, ph) <- createProcess (proc l.launchCommand l.launchArgs){env = Just l.launchEnv, create_group = True, std_in = CreatePipe}
            let inside = (\(_, o, _) -> o) <$> execIn mgr sid ["sh", "-c", "cat /proc/[0-9]*/cmdline | tr '\\0' ' '"]
                sleeping = ("sleep 30" `isInfixOf`) <$> inside
            waitFor 10 sleeping
            -- as a tool runner cancels: the group, SIGTERM, then SIGKILL after its grace
            Just pid <- getPid ph
            signalProcessGroup sigTERM pid
            threadDelay 100000
            void (try (signalProcessGroup sigKILL pid) :: IO (Either SomeException ()))
            void (waitForProcess ph)
            waitFor 10 (not <$> sleeping)
            (_, shm, _) <- execIn mgr sid ["ls", "/dev/shm"]
            -- only the pid file of this very listing is left
            length (filter ("agents-exec-" `isPrefixOf`) (lines shm)) @?= 1
        , testCase "service processes stop with an idle snapshot: their handles are final, and the restore line names them" $ withPodman $ \mgr _ ->
            withSystemTempDirectory "sandbox-svc" $ \dir -> do
                let t = dir <> "/svc"
                    json = "{\"protocol\": 2, \"slug\": \"svc\", \"description\": \"d\", \"args\": [], \"process\": {\"mode\": \"service\", \"ready\": {\"kind\": \"line\", \"match\": \"ready\"}, \"input\": {\"framing\": \"jsonl\", \"event\": {\"type\": \"object\"}}}}"
                writeTool t (describeThen json "echo '{\"line\": \"ready\"}'\nwhile IFS= read -r l; do echo \"{\\\"echo\\\": $l}\"; done")
                sid <- newSid
                _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = testImage, specMounts = [SandboxMount dir dir False]} False
                ctx <- sandboxCtx mgr sid
                d <- loadTool t
                started <- Svc.startService Svc.defaultServiceOptions defaultToolRuntimeConfig Svc.globalProcessRegistry "bash_svc" d ctx (Aeson.object [])
                pid <- case started of
                    Right (Aeson.Object o) | Just (Aeson.String p) <- KeyMap.lookup "process" o -> pure p
                    other -> assertFailure' ("start failed: " <> show other)
                armIdle mgr sid
                idleAll mgr >>= (@?= [sid])
                Right st <- Svc.runProcessesCommand Svc.globalProcessRegistry ctx (Svc.ProcessesStatus pid)
                let o = show st
                assertBool o ("\"exited\"" `isInfixOf` o && "sandbox snapshotted" `isInfixOf` o)
                Right _ <- ensureRunning mgr sid
                Just line <- takeNotice mgr sid
                assertBool (Text.unpack line) (("1 service process stopped (bash_svc " <> pid <> ")") `Text.isInfixOf` line)
        , testCase "a service process holds its sandbox up and survives into the next run" $ withPodman $ \mgr _ ->
            withSystemTempDirectory "sandbox-svc" $ \dir -> do
                let t = dir <> "/svc"
                    json = "{\"protocol\": 2, \"slug\": \"svc\", \"description\": \"d\", \"args\": [], \"process\": {\"mode\": \"service\", \"ready\": {\"kind\": \"line\", \"match\": \"ready\"}, \"input\": {\"framing\": \"jsonl\", \"event\": {\"type\": \"object\"}}}}"
                writeTool t (describeThen json "echo '{\"line\": \"ready\"}'\nwhile IFS= read -r l; do echo \"{\\\"echo\\\": $l, \\\"pid\\\": $$}\"; done")
                sid <- newSid
                _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = testImage, specMounts = [SandboxMount dir dir False]} False
                ctx <- sandboxCtx mgr sid
                d <- loadTool t
                -- run 1 starts it
                started <- Svc.startService Svc.defaultServiceOptions defaultToolRuntimeConfig Svc.globalProcessRegistry "bash_svc" d ctx (Aeson.object [])
                pid <- case started of
                    Right (Aeson.Object o) | Just (Aeson.String p) <- KeyMap.lookup "process" o -> pure p
                    other -> assertFailure' ("start failed: " <> show other)
                let send = show <$> Svc.sendToService Svc.globalProcessRegistry "bash_svc" d ctx (Aeson.object ["process" Aeson..= pid, "event" Aeson..= Aeson.object ["n" Aeson..= (1 :: Int)]])
                first <- send
                -- the run ends; the idle step finds a live service (as the runner's does) and leaves the sandbox
                armIdle mgr sid
                let live = any (not . Svc.isFinal) <$> (mapM Svc.handleStatus =<< Svc.sessionHandles Svc.globalProcessRegistry sid)
                idleTick mgr (\s _ -> live >>= \held -> pure (if held then Nothing else Just (length (show s)))) >>= (@?= [])
                stateOf mgr sid >>= (@?= Just SbRunning)
                -- run 2: the same process answers
                second <- send
                assertBool first ("\"echo\"" `isInfixOf` first)
                let pidOf = takeWhile (/= ')') . drop (length marker) . snd . breakOn marker
                    marker = "\"pid\",Number "
                assertBool first (not (null (pidOf first)))
                pidOf second @?= pidOf first
                void (Svc.runProcessesCommand Svc.globalProcessRegistry ctx (Svc.ProcessesStop pid True))
        , testCase "a long chain of snapshots is squashed into one layer" $ withPodmanWith (\c -> c{pcSquashAtLayers = 3}) testImage $ \mgr _ -> do
            sid <- newSid
            _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = testImage} False
            let layers :: IO Int
                layers = do
                    Just r <- recordOf mgr sid
                    Just st <- sandboxStatus mgr sid
                    [row] <- pure [s | s <- st.stSnapshots, Just s.snapId == r.recSnapshot]
                    (_, out, _) <- readProcessWithExitCode "podman" ["image", "inspect", "--format", "{{len .RootFS.Layers}}", Text.unpack row.snapRef] ""
                    pure (read out)
            forM_ ["one", "two", "three"] $ \w -> do
                void (execIn mgr sid ["sh", "-c", "echo " <> w <> " >> /work/f"])
                armIdle mgr sid
                idleAll mgr >>= (@?= [sid])
            -- debian is one layer: the first snapshot adds one, the second would make three and is squashed
            layers >>= (@?= 2)
            (_, out, _) <- execIn mgr sid ["cat", "/work/f"]
            out @?= "one\ntwo\nthree\n"
        , testCase "reconciliation finds a stopped container" $ withPodman $ \mgr b -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            Right inst <- ensureRunning mgr sid
            void (b.sbStop inst)
            rep <- reconcile mgr
            rep.rrStopped @?= [sid]
        , testCase "a snapshot image removed behind the server's back: no pull, a clear error, and discard restarts" $ withPodman $ \mgr b -> do
            (sid, s1) <- do
                sid <- newSid
                _ <- createRecord mgr sid (idleSpec IdleSnapshot){specImage = testImage} False
                Right _ <- ensureRunning mgr sid
                Right _ <- stopNow mgr sid (Just 1)
                [row] <- mgr.smStore.sstSnapshots
                pure (sid, row)
            let ref = SnapshotRef s1.snapBackend s1.snapHost s1.snapRef
            b.sbSnapshotExists ref >>= (@?= True)
            Right () <- b.sbDropSnapshot ref
            b.sbSnapshotExists ref >>= (@?= False)
            Left e <- ensureRunning mgr sid
            assertBool (show e) ((s1.snapId <> " is gone") `Text.isInfixOf` sandboxErrorText e)
            -- the backend itself does not pull either
            Left direct <- b.sbCreate "agents-never-created" (defaultSandboxSpec testImage) [] (Just ref)
            assertBool (show direct) (not (any (`Text.isInfixOf` sandboxErrorText direct) ["https://", "pinging", "Trying to pull"]))
            Right o <- recoverSandbox mgr sid RecoverDiscard 1
            assertBool "started" (isRight o.roStarted)
        , testCase "recovery: keep commits the container and restarts with the edit; discard drops it; snapshots stay" $ withPodman $ \mgr b -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            void (execIn mgr sid ["sh", "-c", "echo good > /work/f"])
            Right s1 <- snapshotNow mgr sid ReasonManual Nothing 1
            void (execIn mgr sid ["sh", "-c", "echo edit >> /work/f"])
            Just r <- recordOf mgr sid
            mgr.smStore.sstPut sid r{recState = SbFailed, recDetail = Just "sandbox_failed: start: boom"}
            Right kept <- recoverSandbox mgr sid RecoverKeep 2
            assertBool "started" (isRight kept.roStarted)
            (_, out1, _) <- execIn mgr sid ["cat", "/work/f"]
            out1 @?= "good\nedit\n"
            -- the commit carries this store's label, so this store lists it
            Just taken <- pure kept.roSnapshotTaken
            Just row <- (\rows -> lookup taken [(x.snapId, x) | x <- rows]) <$> mgr.smStore.sstSnapshots
            listed <- map ((.snName) . fst) <$> b.sbListSnapshots
            assertBool "listed" (row.snapRef `elem` listed && s1.snapRef `elem` listed)
            void (execIn mgr sid ["sh", "-c", "echo later >> /work/f"])
            Right gone <- recoverSandbox mgr sid RecoverDiscard 3
            gone.roStartedFrom @?= taken
            (_, out2, _) <- execIn mgr sid ["cat", "/work/f"]
            out2 @?= "good\nedit\n"
            forM_ [s1.snapRef, row.snapRef] $ \ref -> b.sbSnapshotExists (SnapshotRef "podman" b.sbHost ref) >>= (@?= True)
        , testCase "reconciliation never lists, so never drops, another store's snapshot on this host" $ withPodman $ \mgr b -> do
            sid <- newSid
            _ <- createRecord mgr sid (defaultSandboxSpec testImage) False
            Right inst <- ensureRunning mgr sid
            -- a snapshot of another store's session on this host (a commit
            -- copies the container's labels: the store's is overridden)
            other <- newSid
            let image = "localhost/agents-exe/" <> Text.unpack (sidOf other) <> ":snap_foreign0000"
            (c, _, e) <- readProcessWithExitCode "podman" ["commit", "-q", "--change", "LABEL agents-exe.store=another-store", Text.unpack inst.irName, image] ""
            assertBool e (c == ExitSuccess)
            rep <- reconcile mgr
            rep.rrDroppedSnapshots @?= []
            b.sbSnapshotExists (SnapshotRef "podman" b.sbHost (Text.pack image)) >>= (@?= True)
            void (readProcessWithExitCode "podman" ["rmi", "-f", image] "")
        ]
