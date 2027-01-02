{-# LANGUAGE LambdaCase #-}

{- | The backend interface of session sandboxes (@todos/session-sandbox.md@
§4) and the shapes that keep it ready for several hosts (§4.1).

Nothing above this interface knows what an image or a container is:
'InstanceRef' and 'SnapshotRef' carry the backend's name, the host's id and a
text only the backend reads. 'sbExec' returns the host command that runs an
argv inside an instance, a 'Launch' as 'System.Agents.Tools.ScriptRuntime.prepareLaunch'
produces, so a session sandbox is one more wrapper around a tool's command.
-}
module System.Agents.SessionSandbox.Backend (
    -- * Hosts
    SandboxHostId (..),
    hostIdText,

    -- * References
    InstanceRef (..),
    SnapshotRef (..),
    InstanceName,
    SnapshotName,
    InstanceStatus (..),
    InstanceRan (..),
    InstanceLabels (..),
    LabelsFound (..),

    -- * The interface
    SandboxBackend (..),
    BackendSupport (..),
    ImageLayer (..),
    ExecRequest (..),
    plainExec,
    SandboxError (..),
    sandboxErrorText,

    -- * Several hosts (§4.1)
    SandboxHosts (..),
    singleHost,
    Placement (..),
    SnapshotLocation (..),
    SnapshotStore (..),
    localSnapshots,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

import System.Agents.SessionSandbox.Spec (SandboxSpec, SnapshotKind)
import System.Agents.Tools.ScriptRuntime (Launch)

{- | A machine on which a backend runs. Set by @--session-sandbox-host-id@
(the hostname by default) and stable across restarts.
-}
newtype SandboxHostId = SandboxHostId Text
    deriving (Show, Eq, Ord)

hostIdText :: SandboxHostId -> Text
hostIdText (SandboxHostId t) = t

instance ToJSON SandboxHostId where
    toJSON = Aeson.String . hostIdText

instance FromJSON SandboxHostId where
    parseJSON = Aeson.withText "SandboxHostId" (pure . SandboxHostId)

-- | The name a backend gives a new instance (e.g. @agents-<session>@).
type InstanceName = Text

-- | The name a backend gives a new snapshot.
type SnapshotName = Text

-- | One live environment of one backend on one host.
data InstanceRef = InstanceRef
    { irBackend :: Text
    , irHost :: SandboxHostId
    , irName :: Text
    -- ^ Only the backend reads it.
    }
    deriving (Show, Eq, Ord)

instance ToJSON InstanceRef where
    toJSON r = Aeson.object ["backend" .= r.irBackend, "host" .= r.irHost, "name" .= r.irName]

instance FromJSON InstanceRef where
    parseJSON = Aeson.withObject "InstanceRef" $ \o -> InstanceRef <$> o .: "backend" <*> o .: "host" <*> o .: "name"

-- | An immutable copy of an instance, from which instances can be created.
data SnapshotRef = SnapshotRef
    { snBackend :: Text
    , snHost :: SandboxHostId
    , snName :: Text
    -- ^ Only the backend reads it.
    }
    deriving (Show, Eq, Ord)

instance ToJSON SnapshotRef where
    toJSON r = Aeson.object ["backend" .= r.snBackend, "host" .= r.snHost, "name" .= r.snName]

instance FromJSON SnapshotRef where
    parseJSON = Aeson.withObject "SnapshotRef" $ \o -> SnapshotRef <$> o .: "backend" <*> o .: "host" <*> o .: "name"

-- | What a backend says of an instance.
data InstanceStatus = InstanceRunning | InstanceStopped | InstanceUnknown
    deriving (Show, Eq)

-- | When an instance ran, as its backend knows it: the last time it was started, and its end.
data InstanceRan
    = RanSince UTCTime
    | RanUntil UTCTime UTCTime
    | -- | It was never started, or there is no such instance (any more).
      RanNever
    | -- | The backend does not say.
      RanUnknown
    deriving (Show, Eq)

-- | The labels a backend put on an instance, for reconciliation (§8).
data InstanceLabels = InstanceLabels
    { ilSession :: Maybe Text
    , ilStore :: Maybe Text
    , ilHost :: Maybe Text
    }
    deriving (Show, Eq)

-- | The labels of one instance or snapshot, asked for by name.
data LabelsFound
    = -- | The backend says it has no such thing.
      LabelsGone
    | LabelsFound InstanceLabels
    | -- | The backend did not answer, and why: the thing may exist.
      LabelsUnknown Text
    deriving (Show, Eq)

-- | What a backend can do here, and why not when something is missing.
data BackendSupport = BackendSupport
    { bsAvailable :: Either Text ()
    , bsSnapshotKinds :: [SnapshotKind]
    , bsRootless :: Maybe Bool
    , bsDetails :: [(Text, Text)]
    }
    deriving (Show, Eq)

{- | A layer of an image: what tells it from another image's layer, and its
size in bytes. Two images that share a layer have an equal one.
-}
data ImageLayer = ImageLayer
    { ilKey :: Text
    , ilBytes :: Integer
    }
    deriving (Show, Eq, Ord)

-- | One command to run inside an instance.
data ExecRequest = ExecRequest
    { erArgv :: [String]
    , erEnv :: [(String, String)]
    -- ^ Passed for this exec only (@podman exec --env@), never at create.
    , erWorkdir :: Maybe FilePath
    , erUser :: Maybe String
    , erInteractive :: Bool
    -- ^ Keep stdin open.
    }
    deriving (Show, Eq)

plainExec :: [String] -> ExecRequest
plainExec argv = ExecRequest argv [] Nothing Nothing True

data SandboxError
    = -- | The backend failed; the step and its message.
      SandboxFailed Text Text
    | -- | The cap on running instances is reached.
      SandboxCapReached Int
    | -- | The sandbox lives on another host (§4.1, §8).
      SandboxElsewhere SandboxHostId
    | -- | The disk quota of snapshots is reached.
      SandboxQuotaReached Int
    | -- | The session's container wrote more than the operator's limit: bytes, limit in MB.
      SandboxDiskExceeded Integer Int
    | {- | The container or snapshot is not provably this store's, so it is
      left as it is: its name, and why ("System.Agents.SessionSandbox.Ownership").
      -}
      SandboxNotOurs Text Text
    deriving (Show, Eq)

sandboxErrorText :: SandboxError -> Text
sandboxErrorText = \case
    SandboxFailed step msg -> "sandbox_failed: " <> step <> ": " <> msg
    SandboxCapReached n -> "sandbox_failed: the cap of " <> Text.pack (show n) <> " running session sandboxes on this host is reached (--session-sandbox-max-running). Try again once one of them has stopped: each does after its session was idle for a while, when it is asked to (POST /v1/sessions/:id/sandbox/stop), or with its session's deletion"
    SandboxElsewhere h -> "sandbox_elsewhere: this session's sandbox lives on host " <> hostIdText h
    SandboxQuotaReached n -> "sandbox_failed: snapshot: the disk quota of " <> Text.pack (show n) <> " MB for snapshots is reached (--session-sandbox-disk-quota-mb)"
    SandboxNotOurs name why -> "sandbox_failed: " <> name <> " is left as it is: " <> why
    SandboxDiskExceeded used n ->
        "sandbox_failed: disk: this session has written "
            <> Text.pack (show (used `div` (1024 * 1024)))
            <> " MB in its container, over the limit of "
            <> Text.pack (show n)
            <> " MB (--session-sandbox-disk-mb). The container was stopped and does not start again as it is: recover the sandbox with the choice \"discard\" to go back to its last snapshot or its image, or ask the operator for a higher limit"

-- | A backend on one host (§4).
data SandboxBackend = SandboxBackend
    { sbName :: Text
    , sbHost :: SandboxHostId
    -- ^ The host this value drives. Always the local one for now.
    , sbProbe :: IO BackendSupport
    , sbCreate :: InstanceName -> SandboxSpec -> [(Text, Text)] -> Maybe SnapshotRef -> IO (Either SandboxError InstanceRef)
    {- ^ From the spec's image, or from a snapshot, with these extra labels.
    Does not start it. A snapshot is on this host or nowhere: a missing one
    is an error, never looked for elsewhere.
    -}
    , sbStart :: InstanceRef -> IO (Either SandboxError ())
    , sbStop :: InstanceRef -> IO (Either SandboxError ())
    , sbRemove :: InstanceRef -> IO (Either SandboxError ())
    , sbRemoveStopped :: InstanceRef -> IO (Either SandboxError ())
    -- ^ An error, and nothing removed, when the instance runs: the backend decides, at that moment.
    , sbStatus :: InstanceRef -> IO InstanceStatus
    , sbRanAt :: InstanceRef -> IO InstanceRan
    -- ^ For what is counted of it ("System.Agents.SessionSandbox.Meter").
    , sbList :: IO [(InstanceRef, InstanceLabels)]
    -- ^ Every instance with this host's label, whichever store made it (§8).
    , sbInstanceLabels :: InstanceRef -> IO LabelsFound
    , sbSnapshot :: InstanceRef -> SnapshotKind -> SnapshotName -> [(Text, Text)] -> IO (Either SandboxError (SnapshotRef, Maybe Integer))
    -- ^ With these extra labels. The snapshot and its size in bytes, when known.
    , sbDropSnapshot :: SnapshotRef -> IO (Either SandboxError ())
    {- ^ An error while an instance still uses the snapshot: whoever made that
    instance, it is never removed for this.
    -}
    , sbListSnapshots :: IO [(SnapshotRef, InstanceLabels)]
    -- ^ Every snapshot with this host's label, whichever store took it (§8).
    , sbSnapshotLabels :: SnapshotRef -> IO LabelsFound
    , sbSnapshotExists :: SnapshotRef -> IO Bool
    {- ^ Whether the backend still has this snapshot (checked before a
    restore, and by a recovery, §8). 'False' only when it says it has not.
    -}
    , sbPinSnapshot :: SnapshotRef -> SnapshotName -> IO (Either SandboxError SnapshotRef)
    {- ^ A second name for a snapshot: what it holds stays until this name is
    dropped too ('sbDropSnapshot'), whatever happens to the first one.
    -}
    , sbSaveSnapshot :: SnapshotRef -> Integer -> Launch
    {- ^ The host command that writes a snapshot to its output as an archive
    ("System.Agents.SessionSandbox.Export"). No file it writes on the way may
    be larger than this many bytes.
    -}
    , sbDiskUsed :: InstanceRef -> SandboxSpec -> IO (Either SandboxError Integer)
    {- ^ The bytes a session has written: this instance's own files, and what
    the snapshot it was created from adds to the spec's image.
    -}
    , sbSnapshotAdds :: SnapshotRef -> SandboxSpec -> IO (Maybe Integer)
    {- ^ The bytes a snapshot adds to the image its first session started
    from, as 'sbDiskUsed' counts them; 'Nothing' when unknown. The spec names
    that image, for a snapshot that does not say its size.
    -}
    , sbImageLayers :: Text -> IO (Maybe [ImageLayer])
    -- ^ The layers of an image or a snapshot, by name; 'Nothing' when unknown.
    , sbExec :: InstanceRef -> ExecRequest -> Launch
    -- ^ The host command that runs this argv inside.
    }

{- | Backends by host (§4.1). Today the map has one entry: the machine the
server runs on.
-}
data SandboxHosts = SandboxHosts
    { shLocal :: SandboxHostId
    , shBackend :: SandboxHostId -> Maybe SandboxBackend
    }

singleHost :: SandboxBackend -> SandboxHosts
singleHost b = SandboxHosts b.sbHost (\h -> if h == b.sbHost then Just b else Nothing)

{- | Where a session's run may happen. Only 'Here' and 'Elsewhere' are ever
answered; 'Movable' is the room left for a snapshot store that can bring a
snapshot to another host.
-}
data Placement = Here | Elsewhere SandboxHostId | Movable SnapshotRef
    deriving (Show, Eq)

-- | Where a snapshot store keeps a snapshot.
data SnapshotLocation = SnapshotLocation
    { slStore :: Text
    , slWhere :: Text
    }
    deriving (Show, Eq)

-- | Moving snapshots between hosts (§4.1). Only 'localSnapshots' is built.
data SnapshotStore = SnapshotStore
    { ssName :: Text
    , ssPut :: SnapshotRef -> IO (Either SandboxError SnapshotLocation)
    -- ^ Make a host's snapshot reachable from other hosts.
    , ssFetch :: SnapshotLocation -> SnapshotRef -> SandboxHostId -> IO (Either SandboxError SnapshotRef)
    -- ^ Bring it to a host, as a snapshot that host can start from.
    , ssDrop :: SnapshotLocation -> IO (Either SandboxError ())
    }

{- | Snapshots stay on the host that took them: 'ssPut' does nothing,
'ssFetch' succeeds on that host and fails with 'SandboxElsewhere' on any
other.
-}
localSnapshots :: SnapshotStore
localSnapshots =
    SnapshotStore
        { ssName = "local"
        , ssPut = \ref -> pure (Right (SnapshotLocation "local" (hostIdText ref.snHost)))
        , ssFetch = \loc ref h ->
            pure $
                if loc.slWhere == hostIdText h
                    then Right ref
                    else Left (SandboxElsewhere (SandboxHostId loc.slWhere))
        , ssDrop = \_ -> pure (Right ())
        }
