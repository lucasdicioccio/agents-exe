{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The podman backend of session sandboxes (@todos/session-sandbox.md@ §4),
rootless, as the operator's user.

| interface | podman |
|---|---|
| 'sbCreate' | @podman create --init --name N --label ... IMAGE sleep infinity@ |
| 'sbStart', 'sbStop', 'sbRemove' | @podman start@, @podman stop -t 5@, @podman rm -f@ |
| 'sbExec' | @podman exec -i --workdir W --env K=V ... N ARGV@ |
| 'sbSnapshot' (filesystem) | @podman commit --pause@ to @localhost/agents-exe/...@ |
| 'sbDropSnapshot' | @podman rmi@ |

Secrets never go into @podman create@: a commit records the container's
configuration, its environment included. Values reach a tool through
@podman exec --env@ only.

Measured on the development machine (podman 5.7.0, rootless, overlay,
crun): create 0.07 s, start 0.1 s, an exec 0.11 to 0.14 s, a commit of a
small container 0.16 s. @bwrap@ cannot create its namespaces in a default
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
    bwrapCreateOptions,
    labelSession,
    labelStore,
    labelHost,
    labelBwrap,
) where

import Control.Exception (IOException, try)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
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
    , pcStoreId :: Text
    -- ^ Labels this host's instances, so reconciliation leaves others alone.
    }
    deriving (Show, Eq)

defaultPodmanConfig :: SandboxHostId -> Text -> PodmanConfig
defaultPodmanConfig = PodmanConfig "podman"

labelSession, labelStore, labelHost, labelBwrap :: Text
labelSession = "agents-exe.session"
labelStore = "agents-exe.store"
labelHost = "agents-exe.host"
labelBwrap = "agents-exe.bwrap"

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
        , if lookup labelBwrap extraLabels == Just "1" then bwrapCreateOptions else []
        , [maybe (Text.unpack spec.specImage) (Text.unpack . (.snName)) fromSnapshot]
        , ["sh", "-c", "mkdir -p " <> shellQuote spec.specWorkdir <> " && exec sleep infinity"]
        ]
  where
    labels =
        Map.toList $
            Map.fromList ([(labelStore, cfg.pcStoreId), (labelHost, hostIdText cfg.pcHost)] <> extraLabels)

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
        , sbStatus = \ref ->
            podman "status" ["inspect", "--type", "container", "--format", "{{.State.Running}}", Text.unpack ref.irName] >>= \case
                Right out | Text.strip (Text.pack out) == "true" -> pure InstanceRunning
                Right _ -> pure InstanceStopped
                Left _ -> pure InstanceUnknown
        , sbList = do
            r <- podman "list" ["ps", "-a", "--filter", "label=" <> Text.unpack labelHost <> "=" <> Text.unpack (hostIdText cfg.pcHost), "--format", "json"]
            pure $ case r of
                Left _ -> []
                Right out -> parseList out
        , sbSnapshot = \ref kind snapName -> case kind of
            SnapshotMemory -> pure (Left (SandboxFailed "snapshot" "memory snapshots are not supported"))
            SnapshotFilesystem -> do
                let image = "localhost/agents-exe/" <> Text.unpack snapName
                r <- podman "snapshot" ["commit", "--pause", "-q", "--change", "LABEL " <> Text.unpack labelHost <> "=" <> Text.unpack (hostIdText cfg.pcHost), Text.unpack ref.irName, image]
                case r of
                    Left e -> pure (Left e)
                    Right _ -> do
                        size <- podman "snapshot" ["image", "inspect", "--format", "{{.Size}}", image]
                        pure (Right (SnapshotRef "podman" cfg.pcHost (Text.pack image), either (const Nothing) (readMaybe . Text.unpack . Text.strip . Text.pack) size))
        , sbDropSnapshot = \ref -> do
            r <- podman "drop-snapshot" ["rmi", "-f", Text.unpack ref.snName]
            pure $ case r of
                Left (SandboxFailed _ msg) | "image not known" `Text.isInfixOf` msg -> Right ()
                other -> () <$ other
        , sbListSnapshots = do
            r <- podman "list-snapshots" ["images", "--filter", "label=" <> Text.unpack labelHost <> "=" <> Text.unpack (hostIdText cfg.pcHost), "--format", "{{.Repository}}:{{.Tag}}"]
            pure $ case r of
                Left _ -> []
                Right out -> [SnapshotRef "podman" cfg.pcHost (Text.strip l) | l <- Text.lines (Text.pack out), "localhost/agents-exe/" `Text.isPrefixOf` Text.strip l]
        , sbExec = \ref req -> Launch cfg.pcExecutable (podmanExecArgs ref.irName req) [] Nothing
        }
  where
    podman :: Text -> [String] -> IO (Either SandboxError String)
    podman step args = do
        r <- try (readProcessWithExitCode cfg.pcExecutable args "")
        pure $ case r of
            Left (e :: IOException) -> Left (SandboxFailed step (Text.pack (show e)))
            Right (ExitSuccess, out, _) -> Right out
            Right (ExitFailure _, out, err) -> Left (SandboxFailed step (Text.strip (Text.pack (if null err then out else err))))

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
