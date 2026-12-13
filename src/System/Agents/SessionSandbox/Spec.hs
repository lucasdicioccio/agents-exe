{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- | The @sessionSandbox@ key of an agent file (@todos/session-sandbox.md@ §3):
what execution environment a session of the agent gets. The operator decides
how it is provided (@--session-sandbox@); the agent file only says what it
needs.

> { "sessionSandbox": {
>     "image": "docker.io/library/debian:13",
>     "workdir": "/work",
>     "net": "host",
>     "resources": { "cpus": 2, "memoryMb": 4096, "diskMb": 20000 },
>     "mounts": [ { "host": "./seed", "at": "/seed", "mode": "ro" } ],
>     "start": "first-run",
>     "idle": { "afterSeconds": 300, "then": "snapshot" },
>     "snapshot": { "kind": "filesystem", "keep": 3 },
>     "capAdd": [ "NET_RAW" ] } }

Parsing refuses what cannot be honoured, naming the key: an empty image, a
relative @workdir@, a @capAdd@ entry that is not a capability name (or
@ALL@), and @snapshot.kind: memory@, which is future work (§6.2).
-}
module System.Agents.SessionSandbox.Spec (
    SandboxSpec (..),
    SandboxNet (..),
    SandboxResources (..),
    SandboxMount (..),
    StartPolicy (..),
    IdleThen (..),
    SnapshotKind (..),
    HelperSandbox (..),
    ToolRuns (..),
    defaultSandboxSpec,
    normalizeCapability,
    snapshotKindText,
    idleThenText,
    resolveMountPaths,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import Data.Char (isAsciiUpper, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.FilePath (isAbsolute, takeDirectory, (</>))

-- | The network an instance gets.
data SandboxNet
    = -- | The host's network.
      NetHost
    | -- | No network at all.
      NetNone
    | -- | Its own network namespace, outgoing only (podman's default).
      NetPrivate
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SandboxNet where
    toJSON = \case
        NetHost -> "host"
        NetNone -> "none"
        NetPrivate -> "private"

instance FromJSON SandboxNet where
    parseJSON = Aeson.withText "sessionSandbox.net" $ \case
        "host" -> pure NetHost
        "none" -> pure NetNone
        "private" -> pure NetPrivate
        other -> fail ("sessionSandbox.net: unknown value " <> show other <> ", allowed: host, none, private")

-- | Limits the backend enforces.
data SandboxResources = SandboxResources
    { resCpus :: Maybe Double
    , resMemoryMb :: Maybe Int
    , resDiskMb :: Maybe Int
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SandboxResources where
    toJSON r =
        Aeson.object $
            catMaybes
                [ ("cpus" .=) <$> r.resCpus
                , ("memoryMb" .=) <$> r.resMemoryMb
                , ("diskMb" .=) <$> r.resDiskMb
                ]

instance FromJSON SandboxResources where
    parseJSON = Aeson.withObject "sessionSandbox.resources" $ \o ->
        SandboxResources <$> o .:? "cpus" <*> o .:? "memoryMb" <*> o .:? "diskMb"

{- | A host directory mounted into every instance. Read-only unless @rw@; a
@rw@ mount is outside every snapshot.
-}
data SandboxMount = SandboxMount
    { mountHost :: FilePath
    -- ^ Relative to the agent file until 'resolveMountPaths'.
    , mountAt :: FilePath
    , mountRw :: Bool
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON SandboxMount where
    toJSON m = Aeson.object ["host" .= m.mountHost, "at" .= m.mountAt, "mode" .= (if m.mountRw then "rw" else "ro" :: Text)]

instance FromJSON SandboxMount where
    parseJSON = Aeson.withObject "sessionSandbox.mounts[]" $ \o -> do
        host <- o .: "host"
        at <- o .: "at"
        mode <- o .:? "mode" .!= ("ro" :: Text)
        rw <- case mode of
            "ro" -> pure False
            "rw" -> pure True
            other -> fail ("sessionSandbox.mounts[].mode: unknown value " <> show other <> ", allowed: ro, rw")
        if not (isAbsolute at)
            then fail ("sessionSandbox.mounts[].at must be an absolute path inside the instance, got " <> show at)
            else pure (SandboxMount host at rw)

-- | When a session's instance is first created and started.
data StartPolicy
    = -- | With the session.
      StartCreate
    | -- | At the session's first run (the default).
      StartFirstRun
    | -- | At the first tool call that needs it.
      StartFirstCall
    deriving (Show, Eq, Ord, Generic)

instance ToJSON StartPolicy where
    toJSON = \case
        StartCreate -> "create"
        StartFirstRun -> "first-run"
        StartFirstCall -> "first-call"

instance FromJSON StartPolicy where
    parseJSON = Aeson.withText "sessionSandbox.start" $ \case
        "create" -> pure StartCreate
        "first-run" -> pure StartFirstRun
        "first-call" -> pure StartFirstCall
        other -> fail ("sessionSandbox.start: unknown value " <> show other <> ", allowed: create, first-run, first-call")

-- | What happens to an instance once its session has been idle long enough (§5).
data IdleThen
    = -- | Snapshot it, then remove the instance.
      IdleSnapshot
    | -- | Stop it; the instance and its disk are kept.
      IdleStop
    | -- | Nothing.
      IdleKeep
    deriving (Show, Eq, Ord, Generic)

idleThenText :: IdleThen -> Text
idleThenText = \case
    IdleSnapshot -> "snapshot"
    IdleStop -> "stop"
    IdleKeep -> "keep"

instance ToJSON IdleThen where
    toJSON = Aeson.String . idleThenText

instance FromJSON IdleThen where
    parseJSON = Aeson.withText "sessionSandbox.idle.then" $ \case
        "snapshot" -> pure IdleSnapshot
        "stop" -> pure IdleStop
        "keep" -> pure IdleKeep
        other -> fail ("sessionSandbox.idle.then: unknown value " <> show other <> ", allowed: snapshot, stop, keep")

{- | What a snapshot keeps (§6.1). Only 'SnapshotFilesystem' is built;
'SnapshotMemory' is kept in the type for the future work of §6.2, and an
agent file that asks for it fails to load.
-}
data SnapshotKind = SnapshotFilesystem | SnapshotMemory
    deriving (Show, Eq, Ord, Generic)

snapshotKindText :: SnapshotKind -> Text
snapshotKindText = \case
    SnapshotFilesystem -> "filesystem"
    SnapshotMemory -> "memory"

instance ToJSON SnapshotKind where
    toJSON = Aeson.String . snapshotKindText

instance FromJSON SnapshotKind where
    parseJSON = Aeson.withText "snapshot kind" $ \case
        "filesystem" -> pure SnapshotFilesystem
        "memory" -> pure SnapshotMemory
        other -> fail ("unknown snapshot kind " <> show other)

{- | The @sandbox@ key of a reference in @extraAgents@ (§5.2): which
sandbox a helper's session uses when its caller has one.
-}
data HelperSandbox
    = -- | The caller's instance (the default).
      HelperShare
    | -- | A new instance from a snapshot of the caller taken at the call.
      HelperFork
    | -- | A new instance from the helper's own @sessionSandbox@.
      HelperFresh
    | -- | No sandbox; only for a helper with no tool that needs one.
      HelperNone
    deriving (Show, Eq, Ord, Generic)

instance ToJSON HelperSandbox where
    toJSON = \case
        HelperShare -> "share"
        HelperFork -> "fork"
        HelperFresh -> "fresh"
        HelperNone -> "none"

instance FromJSON HelperSandbox where
    parseJSON = Aeson.withText "sandbox" $ \case
        "share" -> pure HelperShare
        "fork" -> pure HelperFork
        "fresh" -> pure HelperFresh
        "none" -> pure HelperNone
        other -> fail ("sandbox: unknown value " <> show other <> ", allowed: share, fork, fresh, none")

{- | The @runs@ key of a bash toolbox entry or an MCP server entry (§9,
§9.2): where its processes run for a session that has a sandbox. Unset
means 'RunsSandbox' for an agent with a @sessionSandbox@, and the host
otherwise.
-}
data ToolRuns = RunsSandbox | RunsHost
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ToolRuns where
    toJSON = \case
        RunsSandbox -> "sandbox"
        RunsHost -> "host"

instance FromJSON ToolRuns where
    parseJSON = Aeson.withText "runs" $ \case
        "sandbox" -> pure RunsSandbox
        "host" -> pure RunsHost
        other -> fail ("runs: unknown value " <> show other <> ", allowed: sandbox, host")

-- | An agent's @sessionSandbox@.
data SandboxSpec = SandboxSpec
    { specImage :: Text
    , specWorkdir :: FilePath
    , specNet :: SandboxNet
    , specResources :: SandboxResources
    , specMounts :: [SandboxMount]
    , specStart :: StartPolicy
    , specIdleAfterSeconds :: Maybe Int
    -- ^ 'Nothing': the operator's default (@--session-sandbox-idle-seconds@).
    , specIdleThen :: Maybe IdleThen
    -- ^ 'Nothing': 'IdleSnapshot'.
    , specIdleIgnoreServices :: Bool
    , specSnapshotKind :: SnapshotKind
    , specSnapshotKeep :: Maybe Int
    -- ^ 'Nothing': the operator's default (@--session-sandbox-keep@).
    , specSnapshotMaxAgeSeconds :: Maybe Int
    -- ^ 'Nothing': the operator's default (@--session-sandbox-snapshot-max-age@).
    , specCapAdd :: [Text]
    {- ^ @capAdd@: Linux capabilities added to the instance (@podman create
    --cap-add@), normalized by 'normalizeCapability'. Each must be allowed by
    the operator's @--session-sandbox-allow-cap@.
    -}
    }
    deriving (Show, Eq, Ord, Generic)

{- | A capability name as @capAdd@ and @--session-sandbox-allow-cap@ hold it:
upper case, without the @CAP_@ prefix (@net_raw@, @CAP_NET_RAW@ and
@NET_RAW@ are the same). @ALL@ is refused: an operator who wants that much
should say which capabilities.
-}
normalizeCapability :: Text -> Either String Text
normalizeCapability raw
    | Text.null name = Left ("capability " <> show raw <> ": empty name")
    | name == "ALL" = Left "capability ALL is not accepted: name each capability"
    | Text.all (\c -> isAsciiUpper c || isDigit c || c == '_') name = Right name
    | otherwise = Left ("capability " <> show raw <> ": not a capability name (letters, digits and _ only)")
  where
    up = Text.toUpper (Text.strip raw)
    name = fromMaybe up (Text.stripPrefix "CAP_" up)

-- | A spec for an image, with every other key at its default.
defaultSandboxSpec :: Text -> SandboxSpec
defaultSandboxSpec image =
    SandboxSpec
        { specImage = image
        , specWorkdir = "/work"
        , specNet = NetPrivate
        , specResources = SandboxResources Nothing Nothing Nothing
        , specMounts = []
        , specStart = StartFirstRun
        , specIdleAfterSeconds = Nothing
        , specIdleThen = Nothing
        , specIdleIgnoreServices = False
        , specSnapshotKind = SnapshotFilesystem
        , specSnapshotKeep = Nothing
        , specSnapshotMaxAgeSeconds = Nothing
        , specCapAdd = []
        }

instance ToJSON SandboxSpec where
    toJSON s =
        Aeson.object $
            [ "image" .= s.specImage
            , "workdir" .= s.specWorkdir
            , "net" .= s.specNet
            , "resources" .= s.specResources
            , "mounts" .= s.specMounts
            , "start" .= s.specStart
            , "idle"
                .= Aeson.object
                    ( catMaybes [("afterSeconds" .=) <$> s.specIdleAfterSeconds, ("then" .=) <$> s.specIdleThen]
                        <> ["ignoreServices" .= True | s.specIdleIgnoreServices]
                    )
            , "snapshot"
                .= Aeson.object
                    ( ["kind" .= s.specSnapshotKind]
                        <> catMaybes [("keep" .=) <$> s.specSnapshotKeep, ("maxAgeSeconds" .=) <$> s.specSnapshotMaxAgeSeconds]
                    )
            ]
                -- only when set, so records stored before the key read back the same
                <> ["capAdd" .= s.specCapAdd | not (null s.specCapAdd)]

instance FromJSON SandboxSpec where
    parseJSON = Aeson.withObject "sessionSandbox" $ \o -> do
        image <- o .: "image"
        if Text.null (Text.strip image) then fail "sessionSandbox.image must not be empty" else pure ()
        workdir <- o .:? "workdir" .!= "/work"
        if isAbsolute workdir then pure () else fail ("sessionSandbox.workdir must be an absolute path, got " <> show workdir)
        net <- o .:? "net" .!= NetPrivate
        resources <- o .:? "resources" .!= SandboxResources Nothing Nothing Nothing
        mounts <- o .:? "mounts" .!= []
        start <- o .:? "start" .!= StartFirstRun
        idle <- o .:? "idle"
        (after, thenV, ignoreSvc) <- case idle of
            Nothing -> pure (Nothing, Nothing, False)
            Just v -> Aeson.withObject "sessionSandbox.idle" parseIdle v
        rawCaps <- o .:? "capAdd" .!= []
        caps <- either (fail . ("sessionSandbox.capAdd: " <>)) pure (traverse normalizeCapability rawCaps)
        snap <- o .:? "snapshot"
        (kind, keep, maxAge) <- case snap of
            Nothing -> pure (SnapshotFilesystem, Nothing, Nothing)
            Just v -> Aeson.withObject "sessionSandbox.snapshot" parseSnapshot v
        pure
            SandboxSpec
                { specImage = image
                , specWorkdir = workdir
                , specNet = net
                , specResources = resources
                , specMounts = mounts
                , specStart = start
                , specIdleAfterSeconds = after
                , specIdleThen = thenV
                , specIdleIgnoreServices = ignoreSvc
                , specSnapshotKind = kind
                , specSnapshotKeep = keep
                , specSnapshotMaxAgeSeconds = maxAge
                , specCapAdd = nubOrd caps
                }
      where
        parseIdle :: Aeson.Object -> Aeson.Parser (Maybe Int, Maybe IdleThen, Bool)
        parseIdle i = do
            after <- i .:? "afterSeconds"
            case after of
                Just n | n < (0 :: Int) -> fail "sessionSandbox.idle.afterSeconds must not be negative"
                _ -> pure ()
            (,,) after <$> i .:? "then" <*> i .:? "ignoreServices" .!= False
        parseSnapshot :: Aeson.Object -> Aeson.Parser (SnapshotKind, Maybe Int, Maybe Int)
        parseSnapshot s = do
            kind <- s .:? "kind" .!= SnapshotFilesystem
            case kind of
                SnapshotMemory -> fail "sessionSandbox.snapshot.kind: memory snapshots are not supported (future work, todos/session-sandbox.md §6.2); use \"filesystem\""
                SnapshotFilesystem -> pure ()
            keep <- s .:? "keep"
            case keep of
                Just n | n < (0 :: Int) -> fail "sessionSandbox.snapshot.keep must not be negative"
                _ -> pure ()
            maxAge <- s .:? "maxAgeSeconds"
            case maxAge of
                Just n | n <= (0 :: Int) -> fail "sessionSandbox.snapshot.maxAgeSeconds must be positive"
                _ -> pure ()
            pure (kind, keep, maxAge)

{- | Make relative mount paths relative to the agent file's directory (the
file's path is given).
-}
resolveMountPaths :: FilePath -> SandboxSpec -> SandboxSpec
resolveMountPaths agentFile s =
    s{specMounts = [m{mountHost = if isAbsolute m.mountHost then m.mountHost else takeDirectory agentFile </> m.mountHost} | m <- s.specMounts]}
