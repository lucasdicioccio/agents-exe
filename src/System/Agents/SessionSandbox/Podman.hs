{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The podman backend of session sandboxes (@todos/session-sandbox.md@ §4),
rootless, as the operator's user.

| interface | podman |
|---|---|
| 'sbCreate' | @podman create --init --name N --label ... IMAGE sleep infinity@ |
| 'sbStart', 'sbStop', 'sbRemove', 'sbRemoveStopped' | @podman start@, @podman stop -t 5@, @podman rm -f@, @podman rm@ |
| 'sbExec' | @podman exec -i --workdir W --env K=V ... N ARGV@, under 'execSupervisor' |
| 'sbSnapshot' (filesystem) | @podman commit --pause@ to @localhost/agents-exe/...@, with @--squash@ past 'pcSquashAtLayers' |
| 'sbDropSnapshot' | @podman rmi@, never @-f@, which removes the containers that use the image |
| 'sbDiskUsed' | @du@ on the container's overlay directory (@podman unshare@), else @podman inspect --size@ |
| 'sbImageLayers' | @podman history@ |
| 'sbPinSnapshot', 'sbSaveSnapshot' | @podman tag@, @podman save@ |

Secrets never go into @podman create@: a commit records the container's
configuration, its environment included. Values reach a tool through
@podman exec --env@ only.

Measured on the development machine (podman 5.7.0, rootless, overlay,
crun): create 0.07 s, start 0.1 s, an exec 0.11 to 0.14 s, a commit of a
small container 0.16 s. A signal to the @podman exec@ client is not
forwarded to the process inside, which goes on running after the client
dies; 'execSupervisor' makes a cancel reach it. Each commit of an instance
started from a snapshot adds one layer to the chain; @commit --squash@
flattens the whole image into one layer. @bwrap@ cannot create its namespaces in a default
rootless container; it can once the container has @CAP_SYS_ADMIN@ and
@CAP_NET_ADMIN@ (in the container's own user namespace), which
'bwrapCreateOptions' adds for sessions that need it.
-}
module System.Agents.SessionSandbox.Podman (
    PodmanConfig (..),
    defaultPodmanConfig,
    podmanBackend,
    podmanCreateArgs,
    podmanExecArgs,
    execSupervisor,
    supervisedExec,
    bwrapCreateOptions,
    labelSession,
    labelStore,
    labelHost,
    labelBwrap,
    parseHistory,
) where

import Control.Exception (IOException, try)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString.Lazy.Char8 as LBS8

import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Spec
import System.Agents.Tools.ScriptRuntime (Launch (..))

data PodmanConfig = PodmanConfig
    { pcExecutable :: FilePath
    , pcHost :: SandboxHostId
    , pcSquashAtLayers :: Int
    {- ^ A snapshot whose image would have this many layers or more is
    committed with @--squash@, into one layer (§6.4). Rootless overlay on
    podman 5.7 took a chain of 300 commits without complaint, so the default,
    100, is a bound on the cost of a deep chain more than a guard against a
    limit.
    -}
    , pcDiskMeasured :: Bool
    {- ^ The operator limits what an instance writes
    (@--session-sandbox-disk-mb@): then nothing of it may be written where
    'sbDiskUsed' does not look. An image's @VOLUME@ is a directory of the
    container rather than an anonymous volume, and the container has no log
    (its first process says nothing, but a tool could write to that
    process's output).
    -}
    }
    deriving (Show, Eq)

defaultPodmanConfig :: SandboxHostId -> PodmanConfig
defaultPodmanConfig h = PodmanConfig "podman" h 100 False

labelSession, labelStore, labelHost, labelBwrap, labelBaseBytes :: Text
labelSession = "agents-exe.session"
labelStore = "agents-exe.store"
labelHost = "agents-exe.host"
labelBwrap = "agents-exe.bwrap"
-- | On a snapshot: the size of the image its session started from, first of all.
labelBaseBytes = "agents-exe.base-bytes"

-- | What the name of every snapshot starts with.
snapshotPrefix :: Text
snapshotPrefix = "localhost/agents-exe/"

{- | The @podman create@ options that let @bwrap@ build its namespaces inside
a rootless container (§9.1, verified on podman 5.7): capabilities in the
container's user namespace, which loosen the container for the sake of the
inner confinement. Added only for sessions whose agent has a tool with
@runtime.sandbox@.
-}
bwrapCreateOptions :: [String]
bwrapCreateOptions = ["--cap-add", "SYS_ADMIN,NET_ADMIN"]

-- | The arguments of @podman create@ for an instance.
podmanCreateArgs :: PodmanConfig -> InstanceName -> SandboxSpec -> [(Text, Text)] -> Maybe SnapshotRef -> [String]
podmanCreateArgs cfg name spec extraLabels fromSnapshot =
    mconcat
        [ ["create", "--init", "--name", Text.unpack name]
        , concat [["--label", Text.unpack k <> "=" <> Text.unpack v] | (k, v) <- labels]
        -- no --workdir: podman refuses to start when it is missing from the
        -- image; the command creates it, and each exec names it
        , case spec.specNet of
            NetHost -> ["--network", "host"]
            NetNone -> ["--network", "none"]
            NetPrivate -> []
        , maybe [] (\c -> ["--cpus", show c]) spec.specResources.resCpus
        , maybe [] (\m -> ["--memory", show m <> "m"]) spec.specResources.resMemoryMb
        , concat
            [ ["--volume", m.mountHost <> ":" <> m.mountAt <> ":" <> (if m.mountRw then "rw" else "ro")]
            | m <- spec.specMounts
            ]
        , if cfg.pcDiskMeasured then ["--image-volume", "ignore", "--log-driver", "none"] else []
        , if lookup labelBwrap extraLabels == Just "1" then bwrapCreateOptions else []
        , -- the agent's capAdd, already checked against --session-sandbox-allow-cap
          concat [["--cap-add", Text.unpack c] | c <- spec.specCapAdd]
        , -- a snapshot is an image of this host only: with none, podman would
          -- ask a registry at "localhost" for it
          ["--pull=never" | isJust fromSnapshot]
        , [maybe (Text.unpack spec.specImage) (Text.unpack . (.snName)) fromSnapshot]
        , ["sh", "-c", "mkdir -p " <> shellQuote spec.specWorkdir <> " && exec sleep infinity"]
        ]
  where
    labels =
        Map.toList $
            Map.fromList ((labelHost, hostIdText cfg.pcHost) : extraLabels)

-- | The arguments of @podman exec@ for one request.
podmanExecArgs :: Text -> ExecRequest -> [String]
podmanExecArgs name req =
    mconcat
        [ ["exec"]
        , ["-i" | req.erInteractive]
        , maybe [] (\w -> ["--workdir", w]) req.erWorkdir
        , maybe [] (\u -> ["--user", u]) req.erUser
        , concat [["--env", k <> "=" <> v] | (k, v) <- req.erEnv]
        , [Text.unpack name]
        , req.erArgv
        ]

shellQuote :: String -> String
shellQuote s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"

{- | Where 'supervisedExec' puts the command inside, in the @podman exec@ arguments.
-}
execMarker :: String
execMarker = "@agents-exec@"

{- | A host shell around @podman exec@ that makes a cancel reach the process
inside (verified on podman 5.7: a @SIGTERM@ or @SIGKILL@ to the exec client
ends the client only, and the process inside goes on running).

Inside, the command runs under @sh@, which writes its pid, the leader of
the exec's process group there, to @/dev/shm@ (a tmpfs: never in a
snapshot) and removes it when the command ends. On the host, the shell runs
the client in the background and waits; on @SIGTERM@, @SIGINT@ or @SIGHUP@
it starts, in a session of its own (so the @SIGKILL@ a tool runner sends
the group after its grace period does not stop it), one more @podman exec@
that sends @SIGTERM@ to that process group inside, then @SIGKILL@ after 3
seconds, and exits. Arguments: the podman executable, the instance, then the
@podman exec@ arguments with 'execMarker' where the command goes.
-}
execSupervisor :: String
execSupervisor =
    unlines
        [ "podman=$1; ctr=$2; shift 2"
        , "f=/dev/shm/agents-exec-$$"
        , "inner='echo $$ > '\"$f\"' 2>/dev/null; \"$@\"; rc=$?; rm -f '\"$f\"'; exit $rc'"
        , "killer='p=$(cat '\"$f\"' 2>/dev/null) || exit 0; kill -s TERM -- \"-$p\" 2>/dev/null; i=0; while [ $i -lt 30 ] && kill -s 0 -- \"-$p\" 2>/dev/null; do sleep 0.1; i=$((i+1)); done; kill -s KILL -- \"-$p\" 2>/dev/null; rm -f '\"$f\""
        , "for a do"
        , "  shift"
        , "  if [ \"$a\" = " <> execMarker <> " ]; then set -- \"$@\" sh -c \"$inner\" agents-exec; else set -- \"$@\" \"$a\"; fi"
        , "done"
        , "exec 3<&0"
        , "\"$podman\" \"$@\" <&3 3<&- &"
        , "child=$!"
        , "exec 3<&-"
        , "stop() {"
        , "  trap '' TERM INT HUP"
        , "  if command -v setsid >/dev/null 2>&1; then setsid \"$podman\" exec \"$ctr\" sh -c \"$killer\" </dev/null >/dev/null 2>&1 &"
        , "  else \"$podman\" exec \"$ctr\" sh -c \"$killer\" </dev/null >/dev/null 2>&1 & fi"
        , "  kill -s TERM \"$child\" 2>/dev/null"
        , "  exit 143"
        , "}"
        , "trap stop TERM INT HUP"
        , "wait \"$child\""
        ]

-- | The host command that runs a request inside an instance, under 'execSupervisor'.
supervisedExec :: FilePath -> Text -> ExecRequest -> Launch
supervisedExec podmanExe name req =
    Launch
        "sh"
        (["-c", execSupervisor, "agents-exec-supervisor", podmanExe, Text.unpack name] <> podmanExecArgs name req{erArgv = execMarker : req.erArgv})
        []
        Nothing

podmanBackend :: PodmanConfig -> SandboxBackend
podmanBackend cfg =
    SandboxBackend
        { sbName = "podman"
        , sbHost = cfg.pcHost
        , sbProbe = probe
        , sbCreate = \name spec labels from -> do
            r <- podman "create" (podmanCreateArgs cfg name spec labels from)
            pure (InstanceRef "podman" cfg.pcHost name <$ r)
        , sbStart = \ref -> fmap (const ()) <$> podman "start" ["start", Text.unpack ref.irName]
        , sbStop = \ref -> fmap (const ()) <$> podman "stop" ["stop", "-t", "5", Text.unpack ref.irName]
        , sbRemove = \ref -> fmap (const ()) <$> podman "remove" ["rm", "-f", "-t", "2", Text.unpack ref.irName]
        , -- without -f podman refuses a container that runs
          sbRemoveStopped = \ref -> fmap (const ()) <$> podman "remove" ["rm", Text.unpack ref.irName]
        , sbStatus = \ref ->
            podman "status" ["inspect", "--type", "container", "--format", "{{.State.Running}}", Text.unpack ref.irName] >>= \case
                Right out | Text.strip (Text.pack out) == "true" -> pure InstanceRunning
                Right _ -> pure InstanceStopped
                Left _ -> pure InstanceUnknown
        , sbRanAt = \ref ->
            podman "times" ["inspect", "--type", "container", "--format", "{{.State.Status}} {{json .State.StartedAt}} {{json .State.FinishedAt}}", Text.unpack ref.irName] >>= \case
                Right out | [status, started, finished] <- words out -> pure (ranAt status (time started) (time finished))
                Right _ -> pure RanUnknown
                Left _ -> do
                    r <- try (readProcessWithExitCode cfg.pcExecutable ["container", "exists", Text.unpack ref.irName] "")
                    pure $ case r of
                        Right (ExitFailure 1, _, _) -> RanNever
                        Right _ -> RanUnknown
                        Left (_ :: IOException) -> RanUnknown
        , sbList = do
            r <- podman "list" ["ps", "-a", "--filter", "label=" <> Text.unpack labelHost <> "=" <> Text.unpack (hostIdText cfg.pcHost), "--format", "json"]
            pure $ case r of
                Left _ -> []
                Right out -> parseList out
        , sbInstanceLabels = \ref -> labelsOf "container" ".Config.Labels" ref.irName
        , sbSnapshot = \ref kind snapName extraLabels -> case kind of
            SnapshotMemory -> pure (Left (SandboxFailed "snapshot" "memory snapshots are not supported"))
            SnapshotFilesystem -> do
                let image = Text.unpack (snapshotPrefix <> snapName)
                origin <- originOf ref
                let depth = (.orLayers) <$> origin
                    baseLabel = maybe [] (\n -> ["--change", "LABEL " <> Text.unpack labelBaseBytes <> "=" <> show n]) (origin >>= (.orBaseBytes))
                -- §6.4: a long chain is flattened into one layer
                let squash = ["--squash" | maybe False (\n -> n + 1 >= cfg.pcSquashAtLayers) depth]
                r <- podman "snapshot" (["commit", "--pause", "-q"] <> squash <> concat [["--change", "LABEL " <> Text.unpack k <> "=" <> Text.unpack v] | (k, v) <- (labelHost, hostIdText cfg.pcHost) : extraLabels] <> baseLabel <> [Text.unpack ref.irName, image])
                case r of
                    Left e -> pure (Left e)
                    Right _ -> do
                        size <- podman "snapshot" ["image", "inspect", "--format", "{{.Size}}", image]
                        pure (Right (SnapshotRef "podman" cfg.pcHost (Text.pack image), either (const Nothing) (readMaybe . Text.unpack . Text.strip . Text.pack) size))
        , sbDropSnapshot = \ref -> do
            -- never -f: it removes every container that uses the image, those
            -- of another session or another server included
            r <- podman "drop-snapshot" ["rmi", Text.unpack ref.snName]
            pure $ case r of
                Left (SandboxFailed _ msg) | "image not known" `Text.isInfixOf` msg -> Right ()
                other -> () <$ other
        , sbListSnapshots = do
            r <- podman "list-snapshots" ["images", "--filter", "label=" <> Text.unpack labelHost <> "=" <> Text.unpack (hostIdText cfg.pcHost), "--format", "{{.Repository}}:{{.Tag}}\t" <> labelsFormat ".Labels"]
            pure $ case r of
                Left _ -> []
                Right out ->
                    [ (SnapshotRef "podman" cfg.pcHost name, parseLabels (Text.drop 1 rest))
                    | l <- Text.lines (Text.pack out)
                    , let (name, rest) = Text.breakOn "\t" l
                    , snapshotPrefix `Text.isPrefixOf` name
                    ]
        , sbSnapshotLabels = \ref -> labelsOf "image" ".Labels" ref.snName
        , sbSnapshotExists = \ref -> do
            -- exit 1 says there is no such image; any other failure says
            -- nothing of the image, which is then not taken for gone
            r <- try (readProcessWithExitCode cfg.pcExecutable ["image", "exists", Text.unpack ref.snName] "")
            pure $ case r of
                Right (ExitFailure 1, _, _) -> False
                Right _ -> True
                Left (_ :: IOException) -> True
        , sbPinSnapshot = \ref name -> do
            let pin = snapshotPrefix <> name
            r <- podman "pin-snapshot" ["tag", Text.unpack ref.snName, Text.unpack pin]
            pure (SnapshotRef "podman" cfg.pcHost pin <$ r)
        , sbSaveSnapshot = \ref most ->
            -- podman puts one layer after the other in a temporary file, which
            -- the limit (in blocks of 512 bytes) is for; the output is a pipe
            Launch "sh" ["-c", "ulimit -f \"$1\" && shift && exec \"$@\"", "agents-exec-save", show (max 1 (most `div` 512)), cfg.pcExecutable, "save", "--format", "docker-archive", Text.unpack ref.snName] [] Nothing
        , sbDiskUsed = diskUsed
        , sbSnapshotAdds = \ref spec -> imageOrigin True (Text.unpack ref.snName) >>= traverse (addedTo spec)
        , sbImageLayers = \name -> either (const Nothing) (parseHistory . LBS8.pack) <$> podman "layers" ["history", "--no-trunc", "--format", "json", Text.unpack name]
        , sbExec = \ref req -> supervisedExec cfg.pcExecutable ref.irName req
        }
  where
    podman :: Text -> [String] -> IO (Either SandboxError String)
    podman step args = do
        r <- try (readProcessWithExitCode cfg.pcExecutable args "")
        pure $ case r of
            Left (e :: IOException) -> Left (SandboxFailed step (Text.pack (show e)))
            Right (ExitSuccess, out, _) -> Right out
            Right (ExitFailure _, out, err) -> Left (SandboxFailed step (Text.strip (Text.pack (if null err then out else err))))

    time :: String -> Maybe UTCTime
    time = Aeson.decode . LBS8.pack

    -- paused: while a snapshot is taken of it
    ranAt :: String -> Maybe UTCTime -> Maybe UTCTime -> InstanceRan
    ranAt status started finished = case (status, started, finished) of
        ("running", Just s, _) -> RanSince s
        ("paused", Just s, _) -> RanSince s
        ("created", _, _) -> RanNever
        (_, Just s, Just e) | status `elem` ["exited", "stopped"], e >= s -> RanUntil s e
        _ -> RanUnknown

    labelsFormat :: String -> String
    labelsFormat field = concat ["{{index " <> field <> " \"" <> Text.unpack l <> "\"}}\t" | l <- [labelSession, labelStore, labelHost]]

    -- podman prints nothing for a label that is not there
    parseLabels :: Text -> InstanceLabels
    parseLabels line = case map Text.strip (Text.splitOn "\t" line) <> repeat "" of
        (session : store : host : _) -> InstanceLabels (given session) (given store) (given host)
        _ -> InstanceLabels Nothing Nothing Nothing
      where
        given t = if Text.null t then Nothing else Just t

    -- Of a "container" or an "image". That it is gone is podman's word (exit
    -- 1), never the guess of a failed inspect.
    labelsOf :: String -> String -> Text -> IO LabelsFound
    labelsOf what field name =
        podman "labels" ["inspect", "--type", what, "--format", labelsFormat field, Text.unpack name] >>= \case
            Right out -> pure (LabelsFound (parseLabels (Text.pack out)))
            Left e -> do
                r <- try (readProcessWithExitCode cfg.pcExecutable [what, "exists", Text.unpack name] "")
                pure $ case r of
                    Right (ExitFailure 1, _, _) -> LabelsGone
                    Right _ -> LabelsUnknown (sandboxErrorText e)
                    Left (io :: IOException) -> LabelsUnknown (Text.pack (show io))

    -- The image an instance was created from.
    originOf :: InstanceRef -> IO (Maybe Origin)
    originOf ref =
        podman "layers" ["inspect", "--type", "container", "--format", "{{.Image}} {{.ImageName}}", Text.unpack ref.irName] >>= \case
            Right out | (imageId : name) <- words out -> imageOrigin (any ((snapshotPrefix `Text.isPrefixOf`) . Text.pack) name) imageId
            _ -> pure Nothing

    -- The same of an image: whether it is a snapshot, and its name or id.
    imageOrigin :: Bool -> String -> IO (Maybe Origin)
    imageOrigin isSnapshot image = do
        r <- podman "layers" ["image", "inspect", "--format", "{{len .RootFS.Layers}} {{.Size}} {{index .Labels \"" <> Text.unpack labelBaseBytes <> "\"}}", image]
        pure $ case words <$> r of
            Right (l : s : label)
                | Just layers <- readMaybe l
                , Just size <- readMaybe s ->
                    Just . Origin layers size $
                        -- the label is only this backend's on a snapshot
                        if isSnapshot
                            then case label of
                                [n] -> readMaybe n
                                _ -> Nothing
                            else Just size
            _ -> Nothing

    -- What an image adds to the one its session started from.
    addedTo :: SandboxSpec -> Origin -> IO Integer
    addedTo spec o = do
        -- a snapshot taken before snapshots said the size of their first image
        base <- case o.orBaseBytes of
            Just n -> pure n
            Nothing -> either (const 0) (fromMaybe 0 . readMaybe . Text.unpack . Text.strip . Text.pack) <$> podman "disk" ["image", "inspect", "--format", "{{.Size}}", Text.unpack spec.specImage]
        pure (max 0 (o.orBytes - base))

    diskUsed :: InstanceRef -> SandboxSpec -> IO (Either SandboxError Integer)
    diskUsed ref spec =
        originOf ref >>= \case
            Nothing -> pure (Left (SandboxFailed "disk" ("the image of " <> ref.irName <> " cannot be read")))
            Just o -> do
                added <- addedTo spec o
                fmap (+ added) <$> written ref

    -- What an instance has written: its overlay directory as du counts it
    -- (blocks, so many small files count for what they take and a sparse file
    -- for what it holds), and podman's own count of the file sizes when du
    -- cannot say, or says it missed something.
    written :: InstanceRef -> IO (Either SandboxError Integer)
    written ref = do
        dirs <- podman "disk" ["inspect", "--type", "container", "--format", "{{.GraphDriver.Name}}\n{{index .GraphDriver.Data \"UpperDir\"}}\n{{.StaticDir}}\n{{.HostsPath}}", Text.unpack ref.irName]
        byDu <- case lines <$> dirs of
            Right ("overlay" : upper@('/' : _) : rest) -> do
                -- rootless, the files belong to the container's users
                let own = [d | d@('/' : _) <- take 1 rest] <> [takeDirectory h | h@('/' : _) <- take 1 (drop 1 rest)]
                    du = ["du", "-s", "-c", "-x", "-B1", upper] <> own
                rootless <- try (readProcessWithExitCode cfg.pcExecutable ("unshare" : du) "")
                r <- case rootless of
                    Right (_, out, _) | Just _ <- duTotal out -> pure rootless
                    _ -> try (readProcessWithExitCode "du" (drop 1 du) "")
                pure $ case r of
                    Left (_ :: IOException) -> Nothing
                    Right (code, out, _) -> (,) (code == ExitSuccess) <$> duTotal out
            _ -> pure Nothing
        case byDu of
            Just (True, n) -> pure (Right n)
            _ -> do
                r <- podman "disk" ["inspect", "--type", "container", "--size", "--format", "{{.SizeRw}}", Text.unpack ref.irName]
                pure $ case r of
                    Left e -> Left e
                    Right out -> case readMaybe (Text.unpack (Text.strip (Text.pack out))) of
                        Just n -> Right (max n (maybe 0 snd byDu))
                        Nothing -> Left (SandboxFailed "disk" ("podman does not say what " <> ref.irName <> " has written"))

    duTotal :: String -> Maybe Integer
    duTotal out = case reverse (lines out) of
        (l : _) -> readMaybe (takeWhile (/= '\t') l)
        [] -> Nothing

    probe :: IO BackendSupport
    probe = do
        r <- podman "probe" ["info", "--format", "{{.Host.Security.Rootless}} {{.Store.GraphDriverName}} {{.Host.OCIRuntime.Name}} {{.Version.Version}}"]
        pure $ case r of
            Left e -> BackendSupport (Left (sandboxErrorText e)) [] Nothing []
            Right out -> case words out of
                (rootless : driver : runtime : version : _) ->
                    BackendSupport
                        (Right ())
                        [SnapshotFilesystem]
                        (Just (rootless == "true"))
                        [("version", Text.pack version), ("storage", Text.pack driver), ("runtime", Text.pack runtime)]
                _ -> BackendSupport (Right ()) [SnapshotFilesystem] Nothing []

    parseList :: String -> [(InstanceRef, InstanceLabels)]
    parseList out = case Aeson.eitherDecode (LBS8.pack out) of
        Left _ -> []
        Right (vals :: [Aeson.Value]) -> mapMaybe (AesonTypes.parseMaybe entry) vals
      where
        entry = Aeson.withObject "container" $ \o -> do
            names <- o Aeson..: "Names"
            labels <- o Aeson..:? "Labels"
            let lbl k = labels >>= Map.lookup k :: Maybe Text
            case names of
                (n : _) -> pure (InstanceRef "podman" cfg.pcHost n, InstanceLabels (lbl labelSession) (lbl labelStore) (lbl labelHost))
                [] -> fail "no name"

-- | The image an instance was created from: its layers, its size, and the size of the image its session started from.
data Origin = Origin
    { orLayers :: Int
    , orBytes :: Integer
    , orBaseBytes :: Maybe Integer
    -- ^ 'Nothing' for a snapshot that does not say.
    }

{- | The layers of an image from @podman history --format json@, newest first.
An entry's time (to the nanosecond, for a commit), command and size, with its
height in the image, tell it from every other.
-}
parseHistory :: LBS8.ByteString -> Maybe [ImageLayer]
parseHistory raw = do
    entries <- Aeson.decode raw
    flip AesonTypes.parseMaybe (zip [length entries, length entries - 1 ..] entries) $ mapM $ \(height, v) ->
        flip (Aeson.withObject "history") v $ \o -> do
            created <- o Aeson..: "created"
            by <- o Aeson..:? "CreatedBy"
            size <- o Aeson..: "size"
            pure (ImageLayer (Text.unwords [Text.pack (show height), created, Text.pack (show size), fromMaybe "" by]) size)
