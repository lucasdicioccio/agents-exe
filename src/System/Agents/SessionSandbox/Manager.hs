{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The sandbox side of the session lifecycle (@todos/session-sandbox.md@
§5, §6, §8): every step of a session that touches its sandbox is one call
here, made by "System.Agents.Host.Runner" from the function that already
holds the session's lock.

Servers that share a store take turns by a claim in the store, for as long as
the step takes ('withSandboxLock'): the lock is of one process.

The manager owns no thread of its own: the runner's reaper calls
'idleTick', its startup calls 'reconcile', its shutdown calls
'shutdownSandboxes'. Each sandbox (the one an owner session holds, and that
@share@ helpers use) is changed under a lock of its own, so a tool call
that starts an instance and an idle step that stops it never interleave.
-}
module System.Agents.SessionSandbox.Manager (
    -- * Configuration
    SandboxConfig (..),
    ExportLimits (..),
    defaultSandboxConfig,
    SandboxLimits (..),
    sandboxLimits,

    -- * The manager
    SandboxManager (..),
    SandboxEvent (..),
    newSandboxManager,
    setSandboxEmitter,
    setKeptReporter,
    smStoreId,

    -- * Placement (§4.1)
    sandboxPlacement,

    -- * Lifecycle (§5)
    createRecord,
    createSharedRecord,
    recordOf,
    ownerOf,
    ensureRunning,
    armIdle,
    noteUses,
    addUse,
    endUses,
    usedElsewhere,
    deadServerSince,
    idleTick,
    stopNow,
    snapshotNow,
    deleteSandboxes,
    shutdownSandboxes,
    reconcile,
    ReconcileReport (..),
    sweepOrphans,
    Sweep (..),
    orphanAge,

    -- * Recovery (§8)
    RecoverChoice (..),
    recoverChoiceText,
    parseRecoverChoice,
    ChoiceEffect (..),
    RecoveryPlan (..),
    RecoveryOutcome (..),
    recoveryPlan,
    recoverSandbox,
    takeNotice,
    takeOriginNotice,
    forkRecord,
    StartRefusal (..),
    startRecordFrom,
    archiveSnapshot,
    applyRetention,
    dropOrphanSnapshots,

    -- * Tools (§9)
    hookFor,
    InstanceAccess (..),
    withRunningInstance,
    withProbeInstance,
    insideLaunch,

    -- * Reading
    SandboxStatus (..),
    sandboxStatus,
    snapshotRow,
    localBackend,
    totalSnapshotBytes,
    totalQuotaBytes,
    distinctBytes,
    imageAllowed,
    capsNotAllowed,
    operatorRefusals,
    diskAllowed,

    -- * The disk limit of a running instance
    diskTick,
    watchDisk,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently, race, withAsync)
import Control.Concurrent.MVar (MVar, isEmptyMVar, newMVar, withMVar)
import Data.IORef (newIORef, readIORef, writeIORef)
import Control.Concurrent.STM
import Control.Exception (Exception, SomeAsyncException, SomeException, bracket, catch, fromException, mask, onException, throwIO, try)
import Control.Monad (filterM, forM, forM_, forever, unless, void, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (for_)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import System.Agents.Session.AgentConfig (matchGlob)
import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import qualified System.Agents.SessionSandbox.Files as SandboxFiles
import System.Agents.SessionSandbox.Limits (HostMounts (..), imageRefused, resolveMounts)
import System.Agents.SessionSandbox.Mcp (stopSessionMcp)
import System.Agents.SessionSandbox.Metering (Metering, newMetering)
import qualified System.Agents.SessionSandbox.Metering as Metering
import System.Agents.SessionSandbox.Ownership
import System.Agents.SessionSandbox.Podman (labelBwrap, labelSession)
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionSandbox.Store
import System.Agents.Tools.ScriptRuntime (Launch (..), setVariables)
import System.Agents.Tools.ScriptService (ProcessRegistry, finalizeSessionProcesses, globalProcessRegistry)

-------------------------------------------------------------------------------
-- Configuration
-------------------------------------------------------------------------------

{- | What the operator sets (§3): the backend is enabled by
@--session-sandbox@; the rest are defaults an agent file may override, and
limits it cannot.
-}
data SandboxConfig = SandboxConfig
    { scImages :: [Text]
    -- ^ @--session-sandbox-images@: patterns an image must match; none means any.
    , scIdleSeconds :: Int
    -- ^ @--session-sandbox-idle-seconds@, default 300.
    , scKeep :: Int
    -- ^ @--session-sandbox-keep@, default 3.
    , scSnapshotMaxAge :: Maybe Int
    -- ^ @--session-sandbox-snapshot-max-age@, default none.
    , scMaxRunning :: Int
    -- ^ @--session-sandbox-max-running@, default 8.
    , scDiskQuotaMb :: Maybe Int
    -- ^ @--session-sandbox-disk-quota-mb@, default none.
    , scStoreId :: Text
    {- ^ Labels what this store makes, in place of the id the store keeps
    itself ('StoreIdentity'); empty, the default, for the latter. For tests.
    -}
    , scFileMaxBytes :: Int
    {- ^ @--session-sandbox-file-max-mb@, default 20 MiB: the largest file
    the serve UI's file browser reads from a sandbox.
    -}
    , scAllowedCaps :: [Text]
    {- ^ @--session-sandbox-allow-cap@: the capabilities an agent's @capAdd@
    may name, normalized; none means none (unlike 'scImages').
    -}
    , scHostMounts :: HostMounts
    {- ^ @--session-sandbox-no-host-mounts@, @--session-sandbox-allow-mount@:
    the host directories a container may get, those of the agent's bash tools
    included; any by default.
    -}
    , scHostNetwork :: Bool
    -- ^ Whether @net: host@ is allowed; @--session-sandbox-no-host-network@ says no.
    , scDiskMb :: Maybe Int
    -- ^ @--session-sandbox-disk-mb@: what one session may write in its container, default no limit.
    , scExport :: Maybe ExportLimits
    -- ^ @--session-sandbox-export@: whether a session's owner may download a snapshot; no by default.
    }
    deriving (Show, Eq)

-- | The bounds of snapshot exports ("System.Agents.SessionSandbox.Export").
data ExportLimits = ExportLimits
    { elMaxBytes :: Integer
    -- ^ @--session-sandbox-export-max-mb@: a larger snapshot is refused.
    , elAtOnce :: Int
    -- ^ @--session-sandbox-exports@: how many at a time.
    }
    deriving (Show, Eq)

defaultSandboxConfig :: SandboxConfig
defaultSandboxConfig =
    SandboxConfig
        { scImages = []
        , scIdleSeconds = 300
        , scKeep = 3
        , scSnapshotMaxAge = Nothing
        , scMaxRunning = 8
        , scDiskQuotaMb = Nothing
        , scFileMaxBytes = 20 * 1024 * 1024
        , scStoreId = ""
        , scAllowedCaps = []
        , scHostMounts = AnyHostMounts
        , scHostNetwork = True
        , scDiskMb = Nothing
        , scExport = Nothing
        }

-- | The retention and limits in force for one sandbox.
data SandboxLimits = SandboxLimits
    { slIdleSeconds :: Int
    , slIdleThen :: IdleThen
    , slKeep :: Int
    , slMaxAgeSeconds :: Maybe Int
    , slMaxRunning :: Int
    , slDiskQuotaMb :: Maybe Int
    , slDiskMb :: Maybe Int
    -- ^ What this session may write in its container ('diskAllowed').
    }
    deriving (Show, Eq)

-- | The agent file's values win over the operator's defaults, never over its limits.
sandboxLimits :: SandboxConfig -> SandboxSpec -> SandboxLimits
sandboxLimits cfg spec =
    SandboxLimits
        { slIdleSeconds = fromMaybe cfg.scIdleSeconds spec.specIdleAfterSeconds
        , slIdleThen = fromMaybe IdleSnapshot spec.specIdleThen
        , slKeep = fromMaybe cfg.scKeep spec.specSnapshotKeep
        , slMaxAgeSeconds = spec.specSnapshotMaxAgeSeconds <|> cfg.scSnapshotMaxAge
        , slMaxRunning = cfg.scMaxRunning
        , slDiskQuotaMb = cfg.scDiskQuotaMb
        , slDiskMb = diskAllowed cfg spec
        }
  where
    a <|> b = maybe b Just a

instance Aeson.ToJSON SandboxLimits where
    toJSON l =
        Aeson.object
            [ "idle_seconds" .= l.slIdleSeconds
            , "idle_then" .= l.slIdleThen
            , "keep" .= l.slKeep
            , "snapshot_max_age_seconds" .= l.slMaxAgeSeconds
            , "max_running" .= l.slMaxRunning
            , "disk_quota_mb" .= l.slDiskQuotaMb
            , "disk_mb" .= l.slDiskMb
            ]

-- | Whether the operator's @--session-sandbox-images@ allow an image.
imageAllowed :: SandboxConfig -> Text -> Bool
imageAllowed cfg image = null cfg.scImages || any (`matchGlob` image) cfg.scImages

{- | The capabilities of a spec's @capAdd@ that the operator's
@--session-sandbox-allow-cap@ do not allow. Checked when the agent loads, and
again each time an instance is created, so a capability the operator stops
allowing is not given back to a session recorded with it.
-}
capsNotAllowed :: SandboxConfig -> SandboxSpec -> [Text]
capsNotAllowed cfg spec = [c | c <- spec.specCapAdd, c `notElem` cfg.scAllowedCaps]

{- | What a session may write in its container, in MB: the operator's
@--session-sandbox-disk-mb@, or less when its spec's @resources.diskMb@ says
so. Without the operator's option nothing is measured, whatever the spec says.
-}
diskAllowed :: SandboxConfig -> SandboxSpec -> Maybe Int
diskAllowed cfg spec = (\n -> maybe n (min n) spec.specResources.resDiskMb) <$> cfg.scDiskMb

{- | What a spec asks of the host that the operator's options refuse, each
naming the key and the option, or the spec with its host paths resolved, as it
is to be given to the backend. Checked when an agent loads, and each time an
instance is created or started: a record may be older than the options, and a
symlink may have changed since. The directories are the server's own
('resolveMounts').
-}
operatorRefusals :: SandboxConfig -> [FilePath] -> SandboxSpec -> IO (Either [Text] SandboxSpec)
operatorRefusals cfg own spec = do
    mounts <- resolveMounts cfg.scHostMounts own spec.specMounts
    let caps = capsNotAllowed cfg spec
        refused =
            maybe [] (\why -> ["sessionSandbox.image: " <> why]) (imageRefused cfg.scHostMounts spec.specImage)
                <> ["sessionSandbox.capAdd: " <> Text.intercalate ", " caps <> " is not allowed by --session-sandbox-allow-cap" | not (null caps)]
                <> ["sessionSandbox.net: the host's network is refused by --session-sandbox-no-host-network (use \"private\" or \"none\")" | spec.specNet == NetHost, not cfg.scHostNetwork]
                <> [ "sessionSandbox.resources.diskMb: " <> Text.pack (show asked) <> " is over the " <> Text.pack (show most) <> " MB allowed by --session-sandbox-disk-mb"
                   | Just asked <- [spec.specResources.resDiskMb]
                   , Just most <- [cfg.scDiskMb]
                   , asked > most
                   ]
                <> either (map ("sessionSandbox.mounts: " <>)) (const []) mounts
    pure $ case (refused, mounts) of
        ([], Right ms) -> Right spec{specMounts = ms}
        _ -> Left refused

-- | 'operatorRefusals' for a spec about to be used, the tool files of stored agents allowed.
refusalsNow :: SandboxManager -> SandboxSpec -> IO (Either [Text] SandboxSpec)
refusalsNow mgr spec = readTVarIO mgr.smOwnDirs >>= \own -> operatorRefusals mgr.smConfig own spec

refusedByOperator :: [Text] -> SandboxError
refusedByOperator = SandboxFailed "create" . Text.intercalate "; "

-------------------------------------------------------------------------------
-- The manager
-------------------------------------------------------------------------------

-- | A @sandbox.*@ event (§10), for the session's feed.
data SandboxEvent = SandboxEvent
    { sevSession :: SessionId
    , sevKind :: Text
    , sevFields :: Aeson.Object
    }
    deriving (Show, Eq)

data SandboxManager = SandboxManager
    { smConfig :: SandboxConfig
    , smHosts :: SandboxHosts
    , smStore :: SandboxStore
    , smSnapshots :: SnapshotStore
    , smLocks :: TVar (Map.Map SessionId (MVar ()))
    , smEmit :: TVar (SandboxEvent -> IO ())
    , smBwrapChecked :: TVar (Set.Set Text)
    -- ^ Instances in which bwrap was found usable, by name.
    , smIdleFailures :: TVar (Map.Map SessionId (Int, UTCTime))
    -- ^ Failed idle steps, for the backoff (§8).
    , smLayers :: TVar (Map.Map Text [ImageLayer])
    -- ^ The layers of snapshots, which never change, for 'totalQuotaBytes'.
    , smUnmeasured :: TVar (Map.Map SessionId Int)
    -- ^ How many times in a row 'diskTick' could not measure an instance.
    , smOwnDirs :: TVar [FilePath]
    -- ^ Where this server writes the tool files of stored agents, which are mounted for them under any rule.
    , smOwner :: Owner
    , smOurs :: TVar (Set.Set Text)
    -- ^ Instances found to be this store's, by name, before the first use of one a record names.
    , smReconcileLock :: MVar ()
    {- ^ Held by 'reconcile' and by 'recoverSandbox', so that a recovery
    never runs while reconciliation compares the records with what the
    backend has: a snapshot a recovery has committed and not yet recorded
    would look like a stray to it.
    -}
    , smProcesses :: ProcessRegistry
    -- ^ The service processes this server started; 'globalProcessRegistry' but in tests of several servers.
    , smUseLock :: MVar ()
    -- ^ Held while the uses of this server are read and noted ('noteUses').
    , smClaimTtl :: NominalDiffTime
    -- ^ How long a claim lasts without being renewed ('withSandboxLock'); shorter in tests.
    , smStarting :: TVar (Set.Set SessionId)
    -- ^ The owners whose instance this server is starting: they count as running ('scMaxRunning').
    , smStartLock :: MVar ()
    -- ^ Held while the running ones are counted and one more is let in.
    , smMetering :: Metering
    -- ^ What the containers cost the budgets of their sessions.
    , smExports :: TVar Int
    -- ^ How many snapshots are being exported ('elAtOnce').
    }

newSandboxManager :: SandboxConfig -> SandboxHosts -> SandboxStore -> IO SandboxManager
newSandboxManager cfg hosts st = do
    owner <- Owner (if Text.null cfg.scStoreId then st.sstIdentity.siId else cfg.scStoreId) st <$> newTVarIO Set.empty <*> newTVarIO (\_ -> pure ())
    metering <- newMetering st hosts
    -- each change of a record is one of what its container costs
    let noted = st{sstPut = \sid r -> st.sstPut sid r >> Metering.observe metering sid r}
    SandboxManager cfg hosts{shBackend = fmap (guarded owner) . hosts.shBackend} noted localSnapshots
        <$> newTVarIO Map.empty
        <*> newTVarIO (\_ -> pure ())
        <*> newTVarIO Set.empty
        <*> newTVarIO Map.empty
        <*> newTVarIO Map.empty
        <*> newTVarIO Map.empty
        <*> newTVarIO []
        <*> pure owner
        <*> newTVarIO Set.empty
        <*> newMVar ()
        <*> pure globalProcessRegistry
        <*> newMVar ()
        <*> pure 30
        <*> newTVarIO Set.empty
        <*> newMVar ()
        <*> pure metering
        <*> newTVarIO 0

-- | The label of what this manager makes.
smStoreId :: SandboxManager -> Text
smStoreId mgr = mgr.smOwner.owId

-- | Called when a container or snapshot is left where one of ours would be removed.
setKeptReporter :: SandboxManager -> (KeptSandboxes -> IO ()) -> IO ()
setKeptReporter mgr f = atomically $ writeTVar mgr.smOwner.owKept f

setSandboxEmitter :: SandboxManager -> (SandboxEvent -> IO ()) -> IO ()
setSandboxEmitter mgr f = atomically $ writeTVar mgr.smEmit f

emitEv :: SandboxManager -> SessionId -> Text -> SandboxHostId -> [(Aeson.Key, Aeson.Value)] -> IO ()
emitEv mgr sid kind host fields = do
    f <- readTVarIO mgr.smEmit
    f (SandboxEvent sid kind (KeyMap.fromList (("host", Aeson.toJSON host) : ("session_id", Aeson.toJSON sid) : fields)))

lockFor :: SandboxManager -> SessionId -> IO (MVar ())
lockFor mgr sid = do
    fresh <- newMVar ()
    atomically $ do
        m <- readTVar mgr.smLocks
        case Map.lookup sid m of
            Just l -> pure l
            Nothing -> writeTVar mgr.smLocks (Map.insert sid fresh m) >> pure fresh

withLocalLock :: SandboxManager -> SessionId -> IO a -> IO a
withLocalLock mgr sid act = do
    l <- lockFor mgr sid
    withMVar l (const act)

-- | What to do when another server has the claim.
data WhenClaimed = WaitForIt | LeaveIt
    deriving (Eq)

-- | Thrown by the manager a claim gives when the claim is lost, or the record is not as it was read.
data ClaimLost = ClaimLost
    deriving (Show)

instance Exception ClaimLost

{- | Change a sandbox, one at a time: in this process by a lock and, when
other servers are on the store, among them by a claim. The action gets a
manager to use in place of the given one. The other action says what is
answered when nothing, or nothing more, may be done.

The claim is renewed while the action runs, and expires when the server dies
or is cut off from the database. One that was only stalled may go on after
another took over, so with a claim, the manager given:

* asks whether the claim is still its own right before each step of the
  backend that changes something, and stops there when it is not;
* removes no instance that runs, whatever it knew a moment ago: the other one
  may have started it. So an instance is stopped first, saved, then removed;
* writes the owner's record only if the claim is its own and the record is as
  it was last read.
-}
withSandboxLock :: SandboxManager -> SessionId -> (SandboxError -> IO a) -> (SandboxManager -> IO a) -> IO a
withSandboxLock mgr sid refused act = withLocalLock mgr sid (withClaim WaitForIt mgr sid refused act)

-- | The claim of 'withSandboxLock', the lock being held.
withClaim :: WhenClaimed -> SandboxManager -> SessionId -> (SandboxError -> IO a) -> (SandboxManager -> IO a) -> IO a
withClaim how mgr sid refused act = case mgr.smStore.sstClaims of
    Nothing -> act mgr
    Just claims -> do
        token <- UUID.toText <$> UUIDv4.nextRandom
        res <- try $ mask $ \restore ->
            obtain claims token >>= \case
                NotClaimed -> pure (Left "another server is changing this sandbox")
                got -> do
                    held <- claimedManager claims token
                    r <-
                        restore
                            ( withAsync (forever (threadDelay renewMicros >> quietly (void (renew claims token)))) $ \_ -> do
                                settled <- if got == ClaimedAfter then settle held sid else pure (Right ())
                                either (pure . Left) (const (Right <$> act held)) settled
                            )
                            -- what was cut short is looked at by whoever is next
                            `onException` leave claims token
                    either (const (leave claims token)) (const (quietly (claims.scDrop sid token))) r
                    pure r
        case res of
            Right (Right a) -> pure a
            Right (Left why) -> refused (SandboxFailed "claim" why)
            Left ClaimLost -> refused (SandboxFailed "claim" "another server took over this sandbox, or changed it, meanwhile")
  where
    obtain :: SandboxClaims -> Text -> IO Claimed
    obtain claims token =
        claims.scTake sid token mgr.smClaimTtl >>= \case
            NotClaimed | how == WaitForIt -> threadDelay 250000 >> obtain claims token
            got -> pure got
    renew :: SandboxClaims -> Text -> IO Bool
    renew claims token = claims.scRenew sid token mgr.smClaimTtl
    renewMicros = max 10000 (round (realToFrac mgr.smClaimTtl * 1000000 / 3 :: Double))
    leave :: SandboxClaims -> Text -> IO ()
    leave claims token = quietly (void (claims.scRenew sid token 0))
    -- the claim expires by itself
    quietly :: IO () -> IO ()
    quietly io = io `catch` \(e :: SomeException) -> case fromException e of
        Just (async :: SomeAsyncException) -> throwIO async
        Nothing -> pure ()

    claimedManager :: SandboxClaims -> Text -> IO SandboxManager
    claimedManager claims token = do
        lastRead <- newIORef Nothing
        let st = mgr.smStore
            still :: IO a -> IO a
            still io = renew claims token >>= \ok -> if ok then io else throwIO ClaimLost
            get :: SessionId -> IO (Maybe SandboxRecord)
            get s = do
                r <- st.sstGet s
                when (s == sid) $ writeIORef lastRead r
                pure r
            put :: SessionId -> SandboxRecord -> IO ()
            put s r
                | s /= sid = st.sstPut s r
                | otherwise = do
                    expected <- readIORef lastRead
                    ok <- claims.scPut sid token expected r
                    unless ok $ throwIO ClaimLost
                    writeIORef lastRead (Just r)
                    Metering.observe mgr.smMetering s r
            careful :: SandboxBackend -> SandboxBackend
            careful b =
                b
                    { sbCreate = \name spec labels from -> still (b.sbCreate name spec labels from)
                    , sbStart = still . b.sbStart
                    , sbStop = still . b.sbStop
                    , sbRemove = still . b.sbRemoveStopped
                    , sbSnapshot = \ref kind name labels -> still (b.sbSnapshot ref kind name labels)
                    , sbDropSnapshot = still . b.sbDropSnapshot
                    }
        pure mgr{smStore = st{sstGet = get, sstPut = put}, smHosts = mgr.smHosts{shBackend = fmap careful . mgr.smHosts.shBackend}}

{- | The claim's last holder did not finish: it died, or was cut off. Make the
record say what the backend has, as 'reconcile' does at a start. What cannot be
told is left as it is, and nothing is done.
-}
settle :: SandboxManager -> SessionId -> IO (Either Text ())
settle mgr sid =
    mgr.smStore.sstGet sid >>= \case
        Just r | r.recState == SbRunning, isNothing r.recSharedFrom, Just inst <- r.recInstance, Here <- sandboxPlacement mgr.smHosts r, Right b <- localBackend mgr ->
            b.sbStatus inst >>= \case
                InstanceRunning -> pure (Right ())
                InstanceStopped -> Right <$> mgr.smStore.sstPut sid r{recState = SbStopped, recStoppedAs = Nothing}
                InstanceUnknown ->
                    instanceVerdict mgr.smOwner b inst >>= \case
                        NotThere -> Right <$> mgr.smStore.sstPut sid r{recState = SbLost, recInstance = Nothing}
                        CannotTell why -> pure (Left why)
                        _ -> pure (Left ("the state of " <> inst.irName <> " cannot be read"))
        _ -> pure (Right ())

-- | Whether servers take turns by claims.
claimed :: SandboxManager -> Bool
claimed mgr = isJust mgr.smStore.sstClaims

-- | Whether another server is changing this sandbox now.
claimedElsewhere :: SandboxManager -> SessionId -> IO Bool
claimedElsewhere mgr sid = maybe (pure False) (\c -> (== ClaimHeld) <$> c.scLook sid) mgr.smStore.sstClaims

{- | Remove an instance under the sandbox's lock, running or not. With a claim,
only one that was stopped is removed.
-}
removeInstance :: SandboxManager -> SandboxBackend -> InstanceRef -> IO (Either SandboxError ())
removeInstance mgr b inst = do
    when (claimed mgr) $ void (b.sbStop inst)
    b.sbRemove inst

{- | Remove an instance whose snapshot is the given record's newest. Never what
was not saved: the record is written first, so that a crash in between leaves an
orphan and no lost files. Without a record, the note says that it is this
store's, for one of an earlier version too.
-}
removeSaved :: SandboxManager -> SandboxBackend -> SessionId -> InstanceRef -> SandboxRecord -> IO ()
removeSaved mgr b owner inst r = do
    getCurrentTime >>= mgr.smStore.sstMade (instanceKey inst.irName)
    Metering.endFirst mgr.smMetering owner r{recInstance = Just inst} (b.sbStop inst)
    mgr.smStore.sstPut owner r
    _ <- removeInstance mgr b inst
    atomically $ modifyTVar' mgr.smBwrapChecked (Set.delete inst.irName)

localBackend :: SandboxManager -> Either SandboxError SandboxBackend
localBackend mgr = case mgr.smHosts.shBackend mgr.smHosts.shLocal of
    Just b -> Right b
    Nothing -> Left (SandboxFailed "backend" "no backend on this host")

-------------------------------------------------------------------------------
-- Placement
-------------------------------------------------------------------------------

{- | Where a run of a session with this record may happen (§4.1). The only
function that compares host ids: 'Here' when the record's host is this one,
'Elsewhere' otherwise. 'Movable' is never answered yet.
-}
sandboxPlacement :: SandboxHosts -> SandboxRecord -> Placement
sandboxPlacement hosts r
    | r.recHost == hosts.shLocal = Here
    | otherwise = Elsewhere r.recHost

-------------------------------------------------------------------------------
-- Records
-------------------------------------------------------------------------------

recordOf :: SandboxManager -> SessionId -> IO (Maybe SandboxRecord)
recordOf mgr = mgr.smStore.sstGet

{- | The session that holds the instance a session uses: itself, or the
nearest @share@ owner up the chain, with its record.
-}
ownerOf :: SandboxManager -> SessionId -> IO (Maybe (SessionId, SandboxRecord))
ownerOf mgr = go (8 :: Int)
  where
    go n sid =
        mgr.smStore.sstGet sid >>= \case
            Nothing -> pure Nothing
            Just r -> case r.recSharedFrom of
                Just owner | n > 0 -> go (n - 1) owner
                _ -> pure (Just (sid, r))

-- | A new session's record, state @none@ (§5, create).
createRecord :: SandboxManager -> SessionId -> SandboxSpec -> Bool -> IO SandboxRecord
createRecord mgr sid spec bwrap = r <$ mgr.smStore.sstPut sid r
  where
    r = newRecord mgr spec bwrap

-- | The record of a session that starts from its image.
newRecord :: SandboxManager -> SandboxSpec -> Bool -> SandboxRecord
newRecord mgr spec bwrap =
    SandboxRecord
        { recBackend = either (const "none") (.sbName) (localBackend mgr)
        , recState = SbNone
        , recDetail = Nothing
        , recSpec = spec
        , recInstance = Nothing
        , recHost = mgr.smHosts.shLocal
        , recSnapshot = Nothing
        , recSharedFrom = Nothing
        , recBwrap = bwrap
        , recLastRunEnded = Nothing
        , recLostSince = Nothing
        , recStoppedProcesses = []
        , recOrigin = Nothing
        , recStoppedAs = Nothing
        }

{- | A @share@ helper's record (§5.2): no instance of its own, the owner's
instance used through 'recSharedFrom'. 'Nothing' when the parent has no
sandbox.
-}
createSharedRecord :: SandboxManager -> SessionId -> SessionId -> IO (Maybe SandboxRecord)
createSharedRecord mgr child parent =
    ownerOf mgr parent >>= \case
        Nothing -> pure Nothing
        Just (owner, orec) -> do
            let r = orec{recState = orec.recState, recInstance = Nothing, recSnapshot = Nothing, recSharedFrom = Just owner, recLastRunEnded = Nothing, recLostSince = Nothing, recOrigin = Nothing}
            mgr.smStore.sstPut child r
            pure (Just r)

-------------------------------------------------------------------------------
-- Starting
-------------------------------------------------------------------------------

{- | Make the instance a session uses run (§5, a run starts; §8): create it
from the image, start a stopped one, restore from the newest snapshot (an
error when the backend no longer has it: the files are gone, and starting from
an older snapshot or the image is for an operator to choose, 'recoverSandbox'). On
success, the instance; a failure is stored on the record and returned, and
the next call tries again.

While another server changes the sandbox, this waits. It takes a claim itself
only to change something: with an instance that runs, it is enough that nobody
has one. Whoever takes one after that, to stop the instance, asks first who uses
it; so the caller holds the session's run lease, or a note of use, before this.
-}
ensureRunning :: SandboxManager -> SessionId -> IO (Either SandboxError InstanceRef)
ensureRunning mgr sid =
    ownerOf mgr sid >>= \case
        Nothing -> pure (Left (SandboxFailed "start" "this session has no sandbox"))
        Just (owner, _) -> withLocalLock mgr owner $ runningAlready mgr owner >>= \case
            Just inst -> pure (Right inst)
            Nothing -> withClaim WaitForIt mgr owner (pure . Left) $ \held -> startOwner held owner

-- | The instance, when it runs as it should and nobody is changing that; only asked with claims.
runningAlready :: SandboxManager -> SessionId -> IO (Maybe InstanceRef)
runningAlready mgr owner = case mgr.smStore.sstClaims of
    Nothing -> pure Nothing
    Just claims ->
        -- in this order: a step that ended before the claim was looked at has written its record
        claims.scLook owner >>= \case
            ClaimFree ->
                mgr.smStore.sstGet owner >>= \case
                    Just r | r.recState == SbRunning, Just inst <- r.recInstance, Here <- sandboxPlacement mgr.smHosts r, Right _ <- localBackend mgr -> do
                        checked <- Set.member inst.irName <$> readTVarIO mgr.smOurs
                        allowed <- refusalsNow mgr r.recSpec
                        pure (if checked && either (const False) (const True) allowed then Just inst else Nothing)
                    _ -> pure Nothing
            _ -> pure Nothing

-- | 'ensureRunning' for the owner, under its lock.
startOwner :: SandboxManager -> SessionId -> IO (Either SandboxError InstanceRef)
startOwner mgr owner =
    mgr.smStore.sstGet owner >>= \case
        Nothing -> pure (Left (SandboxFailed "start" "this session has no sandbox"))
        Just r -> case sandboxPlacement mgr.smHosts r of
            Elsewhere h -> pure (Left (SandboxElsewhere h))
            Movable _ -> pure (Left (SandboxElsewhere r.recHost))
            Here -> case localBackend mgr of
                Left e -> pure (Left e)
                Right b -> do
                    result <- startLocked mgr b owner r
                    case result of
                        Left e -> do
                            -- The start may have recorded an instance it made.
                            cur <- fromMaybe r <$> mgr.smStore.sstGet owner
                            mgr.smStore.sstPut owner cur{recState = if cur.recState == SbRunning then SbRunning else SbFailed, recDetail = Just (sandboxErrorText e)}
                            emitEv mgr owner "failed" r.recHost ["step" .= ("start" :: Text), "detail" .= sandboxErrorText e]
                            pure (Left e)
                        Right inst -> pure (Right inst)

startLocked :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> IO (Either SandboxError InstanceRef)
startLocked mgr b owner r0 =
    refusalsNow mgr r0.recSpec >>= \case
        Left why -> do
            -- it may run already: started under options that allowed it
            stopRefused mgr b owner r0 (refusedByOperator why)
            pure (Left (refusedByOperator why))
        Right spec -> startAllowed mgr b owner r0{recSpec = spec}

-- | Stop a running instance that may not go on, and say why on its record.
stopRefused :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> SandboxError -> IO ()
stopRefused mgr b owner r why =
    for_ (if r.recState == SbRunning then r.recInstance else Nothing) $ \inst -> do
        stopServersIn mgr owner
        procs <- stopProcessesIn mgr owner "sandbox stopped"
        b.sbStop inst >>= \case
            Right () -> mgr.smStore.sstPut owner r{recState = SbFailed, recDetail = Just (sandboxErrorText why), recStoppedProcesses = r.recStoppedProcesses <> procs}
            -- still running: the next call, or the next tick, tries again
            Left e -> mgr.smStore.sstPut owner r{recDetail = Just (sandboxErrorText why <> "; stopping it failed: " <> sandboxErrorText e)}

-- | 'startLocked', once the operator's options allow the spec, whose host paths are resolved.
startAllowed :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> IO (Either SandboxError InstanceRef)
startAllowed mgr b owner r = case r.recInstance of
    Just inst | r.recState `elem` [SbRunning, SbStopped, SbFailed] -> do
        -- one that another server made is never used: a copied database names
        -- the containers of the original
        checked <- Set.member inst.irName <$> readTVarIO mgr.smOurs
        verdict <- if checked then pure Ours else instanceVerdict mgr.smOwner b inst
        case verdict of
            Ours -> atomically (modifyTVar' mgr.smOurs (Set.insert inst.irName)) >> startAs
            NotOurs _ -> fromScratch (Just "lost")
            _ -> startAs
    _ -> startAs
  where
    startAs :: IO (Either SandboxError InstanceRef)
    startAs = case (r.recState, r.recInstance) of
        (SbRunning, Just inst) -> pure (Right inst)
        (SbStopped, Just inst) -> underCap $
                overIfThere inst >>= \case
                  Just e -> pure (Left e)
                  Nothing ->
                    b.sbStart inst >>= \case
                        Right () -> running inst "stopped" (Just ("[sandbox restarted from its stopped instance. Files are as they were. " <> processesLine r.recStoppedProcesses <> "]"))
                        Left e ->
                            instanceVerdict mgr.smOwner b inst >>= \case
                                NotThere -> fromScratch (Just "lost")
                                NotOurs _ -> fromScratch (Just "lost")
                                -- it is there, with its files: they are not
                                -- given up because it did not start this time
                                _ -> pure (Left e)
        (SbFailed, Just inst) -> do
            st <- b.sbStatus inst
            case st of
                InstanceRunning -> running inst "stopped" Nothing
                InstanceStopped -> startAllowed mgr b owner r{recState = SbStopped}
                InstanceUnknown ->
                    instanceVerdict mgr.smOwner b inst >>= \case
                        NotThere -> fromScratch Nothing
                        CannotTell why -> pure (Left (SandboxFailed "status" why))
                        _ -> pure (Left (SandboxFailed "status" ("the state of " <> inst.irName <> " cannot be read")))
        (SbLost, _) -> fromScratch (Just "lost")
        _ -> fromScratch Nothing

    -- Those that are being started count too: sessions that start at the
    -- same moment would each find room otherwise.
    underCap :: IO (Either SandboxError a) -> IO (Either SandboxError a)
    underCap act = bracket enter (`when` leave) $ \entered ->
        if entered then act else pure (Left (SandboxCapReached mgr.smConfig.scMaxRunning))
      where
        enter = withMVar mgr.smStartLock $ \() -> do
            running' <- runningHere mgr
            atomically $ do
                starting <- readTVar mgr.smStarting
                let room = Set.size (Set.delete owner (running' <> starting)) < mgr.smConfig.scMaxRunning
                when room $ writeTVar mgr.smStarting (Set.insert owner starting)
                pure room
        leave = atomically $ modifyTVar' mgr.smStarting (Set.delete owner)

    -- an instance that is gone is not over the limit: starting it finds out
    overIfThere :: InstanceRef -> IO (Maybe SandboxError)
    overIfThere inst =
        b.sbStatus inst >>= \case
            InstanceUnknown -> pure Nothing
            _ -> overDisk mgr b r.recSpec inst

    running inst from notice = do
        ok <- checkBwrap mgr b r inst
        case ok of
            Left e -> do
                -- Kept, stopped and recorded, so a delete removes it (§8).
                _ <- b.sbStop inst
                mgr.smStore.sstPut owner r{recState = SbStopped, recStoppedAs = Nothing, recInstance = Just inst}
                pure (Left e)
            Right () -> do
                Metering.observeStart mgr.smMetering owner r{recInstance = Just inst}
                mgr.smStore.sstPut owner r{recState = SbRunning, recInstance = Just inst, recDetail = Nothing, recLostSince = notice <|> r.recLostSince, recStoppedProcesses = [], recStoppedAs = Nothing}
                emitEv mgr owner "started" r.recHost ["backend" .= b.sbName, "from" .= (from :: Text)]
                pure (Right inst)

    -- From the newest snapshot, else from the image.
    fromScratch :: Maybe Text -> IO (Either SandboxError InstanceRef)
    fromScratch why = underCap $
              restorePoint >>= \case
               Left e -> pure (Left e)
               Right snap -> do
                -- Whatever instance the record named is replaced.
                for_ r.recInstance $ \old -> b.sbRemove old
                name <- freeName
                let labels = [(labelSession, sidText owner)] <> [(labelBwrap, "1") | r.recBwrap]
                    fromRef = (\s -> SnapshotRef s.snapBackend s.snapHost s.snapRef) <$> snap
                created <- b.sbCreate name r.recSpec labels fromRef
                case created of
                    Left e -> pure (Left e)
                    Right inst -> do
                        -- a snapshot may hold more than the limit already
                        over <- if isJust snap then overDisk mgr b r.recSpec inst else pure Nothing
                        maybe (b.sbStart inst) (pure . Left) over >>= \case
                            Left e -> b.sbRemove inst >> pure (Left e)
                            Right () -> do
                                let from = maybe "image" (.snapId) snap
                                    notice = case (why, snap) of
                                        (Just _, Just s) -> Just (restoredLine r s <> " The instance was lost: every file change since that snapshot is gone.]")
                                        (Just _, Nothing) -> Just "[sandbox lost: a new instance was started from the image, with no snapshot to restore. Every file change made in the sandbox is gone.]"
                                        -- the first start of a session made from another's: its own line says it
                                        (Nothing, Just s) | Just s.snapId == startedWith r, isJust (r.recOrigin >>= (.orNotice)) || isJust r.recLostSince -> Nothing
                                        (Nothing, Just s) -> Just (restoredLine r s <> "]")
                                        (Nothing, Nothing) -> Nothing
                                running inst from notice
    a <|> c = maybe c Just a

    -- The session's usual name, unless a container that this store did not
    -- note as its own has it (another server's session of the same id, from a
    -- copied database or session file). One it did is what a crash left
    -- behind before it was recorded, so nothing ran in it; with claims, one
    -- that runs is left for 'sweepOrphans'.
    freeName :: IO Text
    freeName = do
        let name = instanceName owner
            ref = InstanceRef b.sbName b.sbHost name
        verdict <- instanceVerdict mgr.smOwner b ref
        made <- Map.member (instanceKey name) <$> mgr.smStore.sstMadeNames
        removed <- if verdict == Ours && made then b.sbRemove ref else pure (Left (SandboxFailed "remove" ""))
        if verdict == NotThere || removed == Right ()
            then pure name
            else (\u -> name <> "-" <> Text.take 8 (UUID.toText u)) <$> UUIDv4.nextRandom

    -- The snapshot to start from, 'Nothing' for the image. A snapshot the
    -- record names and the backend no longer has is an error, found before
    -- anything is removed or created: what to lose is the operator's choice.
    restorePoint :: IO (Either SandboxError (Maybe SnapshotRow))
    restorePoint = case r.recSnapshot of
        Nothing -> pure (Right Nothing)
        Just wanted -> do
            row <- snapshotRow mgr wanted
            there <- maybe (pure False) (\s -> b.sbSnapshotExists (SnapshotRef s.snapBackend s.snapHost s.snapRef)) row
            if there
                then pure (Right row)
                else do
                    plan <- planFor mgr b owner r
                    pure . Left . SandboxFailed "restore" $
                        "snapshot "
                            <> wanted
                            <> " is gone from this host (removed to free disk, for example), and with it the files it held. Snapshots exist only on the host that took them, so nothing was pulled. To go on, recover the sandbox with the choice \"discard\": it restarts from "
                            <> plan.rpDiscard.ceStartsFrom
                            <> "."

restoreLine :: [Text] -> SnapshotRow -> Text
restoreLine procs s =
    "[sandbox restored from a "
        <> snapshotKindText s.snapKind
        <> " snapshot taken after turn "
        <> Text.pack (show s.snapTurnCount)
        <> ". Files are as they were. "
        <> processesLine procs

-- | 'restoreLine' for this record: the snapshot it started with is counted in the turns of another session.
restoredLine :: SandboxRecord -> SnapshotRow -> Text
restoredLine r s
    | Just s.snapId == startedWith r = "[sandbox restored to the files this session started with, a copy of an earlier session's. " <> processesLine r.recStoppedProcesses
    | otherwise = restoreLine r.recStoppedProcesses s

{- | What the restore line says of processes (§6.3): the service processes
the stop took, by tool and handle, when there were some.
-}
processesLine :: [Text] -> Text
processesLine = \case
    [] -> "Processes were not kept: service processes and MCP servers were stopped, and what they held in memory is gone. Start them again if needed."
    ps ->
        "Processes were not kept: "
            <> Text.pack (show (length ps))
            <> (if length ps == 1 then " service process" else " service processes")
            <> " stopped ("
            <> Text.intercalate ", " ps
            <> "), and MCP servers were restarted: what they held in memory is gone. Start them again if needed."

{- | Check once per instance that bwrap can confine a tool inside it, when an
agent of the session has such a tool (§9.1). Fail closed.
-}
checkBwrap :: SandboxManager -> SandboxBackend -> SandboxRecord -> InstanceRef -> IO (Either SandboxError ())
checkBwrap mgr b r inst
    | not r.recBwrap = pure (Right ())
    | otherwise = do
        done <- Set.member inst.irName <$> readTVarIO mgr.smBwrapChecked
        if done
            then pure (Right ())
            else do
                let Launch cmd args _ _ = b.sbExec inst (ExecRequest ["bwrap", "--ro-bind", "/", "/", "--unshare-net", "--unshare-pid", "true"] [] Nothing Nothing False)
                res <- try (readCreateProcessWithExitCode (proc cmd args) "")
                case res of
                    Right (ExitSuccess, _, _) -> do
                        atomically $ modifyTVar' mgr.smBwrapChecked (Set.insert inst.irName)
                        pure (Right ())
                    Right (_, _, err) -> pure (Left (SandboxFailed "bwrap" ("bwrap is missing or unusable in image " <> r.recSpec.specImage <> ", and a tool of this session needs it (runtime.sandbox): " <> Text.strip (Text.pack err))))
                    Left (e :: SomeException) -> pure (Left (SandboxFailed "bwrap" (Text.pack (show e))))

-- | The owners whose instance runs on this host, by their records.
runningHere :: SandboxManager -> IO (Set.Set SessionId)
runningHere mgr = do
    recs <- mgr.smStore.sstList
    pure $ Set.fromList [sid | (sid, r) <- recs, isNothing r.recSharedFrom, r.recState == SbRunning, r.recHost == mgr.smHosts.shLocal]

instanceName :: SessionId -> Text
instanceName sid = "agents-" <> sidText sid

sidText :: SessionId -> Text
sidText (SessionId u) = UUID.toText u

snapshotRow :: SandboxManager -> Text -> IO (Maybe SnapshotRow)
snapshotRow mgr i = do
    rows <- mgr.smStore.sstSnapshots
    pure $ case filter ((== i) . (.snapId)) rows of
        (s : _) -> Just s
        [] -> Nothing

{- | The line a run that starts on an instance other than the one its
previous run ended on tells the model (§6.3), once. Before it, the line of a
session that started from another's files ('recOrigin').
-}
takeNotice :: SandboxManager -> SessionId -> IO (Maybe Text)
takeNotice = takeNotices (\r -> (r.recLostSince, r{recLostSince = Nothing}))

{- | Only the line of a session that started from another's files: for an
agent whose instance starts at a tool call, which is after the run's first
step.
-}
takeOriginNotice :: SandboxManager -> SessionId -> IO (Maybe Text)
takeOriginNotice = takeNotices ((,) Nothing)

takeNotices :: (SandboxRecord -> (Maybe Text, SandboxRecord)) -> SandboxManager -> SessionId -> IO (Maybe Text)
takeNotices other mgr sid =
    ownerOf mgr sid >>= \case
        Just (owner, now) | isJust (fst (taken now)) -> withSandboxLock mgr owner (const (pure Nothing)) $ \held ->
            held.smStore.sstGet owner >>= \case
                Just r | (Just n, r') <- taken r -> Just n <$ held.smStore.sstPut owner r'
                _ -> pure Nothing
        _ -> pure Nothing
  where
    taken r =
        let (line, r') = other r
            origin = r.recOrigin >>= (.orNotice)
         in case catMaybes [origin, line] of
                [] -> (Nothing, r)
                ls -> (Just (Text.intercalate "\n\n" ls), r'{recOrigin = (\o -> o{orNotice = Nothing}) <$> r.recOrigin})

-------------------------------------------------------------------------------
-- Idle
-------------------------------------------------------------------------------

-- | A run of a session using this sandbox stopped: the idle timer starts again (§5).
armIdle :: SandboxManager -> SessionId -> IO ()
armIdle mgr sid =
    ownerOf mgr sid >>= \case
        Nothing -> pure ()
        Just (owner, _) -> withSandboxLock mgr owner (const (pure ())) $ \held -> do
            now <- getCurrentTime
            held.smStore.sstGet owner >>= \case
                Just r -> held.smStore.sstPut owner r{recLastRunEnded = Just now}
                Nothing -> pure ()

{- | Note in the store which sandboxes of this host this server uses outside
its runs, for the given time, and take back the notes of the others. The
action finds their owners. A note made by 'addUse' meanwhile waits, so this
never takes it back.
-}
noteUses :: SandboxManager -> Text -> NominalDiffTime -> IO [SessionId] -> IO ()
noteUses mgr server ttl findOwners = withMVar mgr.smUseLock $ \() -> do
    owners <- findOwners
    if null owners then pure () else mgr.smStore.sstUse server ttl owners
    mgr.smStore.sstUnuse server owners

-- | Note one more owner whose sandbox this server uses.
addUse :: SandboxManager -> Text -> NominalDiffTime -> SessionId -> IO ()
addUse mgr server ttl owner = withMVar mgr.smUseLock $ \() -> mgr.smStore.sstUse server ttl [owner]

-- | This server uses no sandbox any more.
endUses :: SandboxManager -> Text -> IO ()
endUses mgr server = withMVar mgr.smUseLock $ \() -> mgr.smStore.sstUnuse server []

-- | Whether another server than this one noted that it uses the owner's sandbox, and still does.
usedElsewhere :: SandboxManager -> Text -> SessionId -> IO Bool
usedElsewhere mgr server owner = any (\u -> u.useServer /= server && not u.useExpired) <$> mgr.smStore.sstUses owner

{- | Whether another server used this owner's sandbox after its last run, and
stopped renewing the note: it died, and what it ran there with it.
-}
deadServerSince :: SandboxManager -> Text -> SessionId -> SandboxRecord -> IO Bool
deadServerSince mgr server owner r = any (\u -> u.useServer /= server && u.useExpired && maybe True (<= u.useUntil) r.recLastRunEnded) <$> mgr.smStore.sstUses owner

{- | Apply @idle.then@ to every running sandbox of this host whose timer
expired (§5.1). The callback says whether a sandbox is idle: 'Nothing'
while something holds it up (a run of the owner or of a session sharing
it, a background call, a live service process), else the owner's turn
count, recorded with the snapshot. It is asked again once nobody else can
change the sandbox, with the record as it is then: what started to use it before
that is seen, and what starts after waits. Of several servers, one acts; the
others leave the sandbox alone meanwhile. Returns the sessions acted on.
-}
idleTick :: SandboxManager -> (SessionId -> SandboxRecord -> IO (Maybe Int)) -> IO [SessionId]
idleTick mgr idleTurns = do
    now <- getCurrentTime
    recs <- mgr.smStore.sstList
    failures <- readTVarIO mgr.smIdleFailures
    let due = [(sid, r) | (sid, r) <- recs, timerExpired now r, backoffOver now (Map.lookup sid failures)]
    acted <- forM due $ \(sid, r) ->
        idleTurns sid r >>= \case
            Nothing -> pure Nothing
            Just _ -> do
                res <- idleStep LeaveIt mgr sid ReasonIdle $ \cur -> do
                    later <- getCurrentTime
                    if timerExpired later cur then fmap Just <$> idleTurns sid cur else pure Nothing
                pure (if res == Acted then Just sid else Nothing)
    pure (catMaybes acted)
  where
    timerExpired :: UTCTime -> SandboxRecord -> Bool
    timerExpired now r =
        isNothing r.recSharedFrom
            && r.recState == SbRunning
            && r.recHost == mgr.smHosts.shLocal
            && lim.slIdleThen /= IdleKeep
            && maybe False (\ended -> diffUTCTime now ended >= fromIntegral lim.slIdleSeconds) r.recLastRunEnded
      where
        lim = sandboxLimits mgr.smConfig r.recSpec
    backoffOver now = \case
        Nothing -> True
        Just (n, at) -> diffUTCTime now at >= min 3600 (30 * 2 ^ min 7 n)

-- | What 'idleStep' did.
data IdleDone
    = Acted
    | NothingDone
    | -- | Another server is changing the sandbox, or took it over.
      LeftToOther
    deriving (Eq)

{- | @idle.then@ for one sandbox now, if the callback still says so, given the
record: the turn count to record, or 'Nothing' to do nothing.
-}
idleStep :: WhenClaimed -> SandboxManager -> SessionId -> SnapshotReason -> (SandboxRecord -> IO (Maybe (Maybe Int))) -> IO IdleDone
idleStep how mgr0 sid reason stillIdle = do
    before <- (>>= (.recSnapshot)) <$> mgr0.smStore.sstGet sid
    done <- idleStepHeld how mgr0 sid reason stillIdle
    -- It has a snapshot of its own now: the one of another session that it
    -- started from may be free. At a shutdown, the next start sees to it.
    when (done == Acted && reason /= ReasonShutdown) $ for_ before $ \old -> do
        row <- snapshotRow mgr0 old
        when (maybe False ((/= sid) . (.snapSession)) row) $ releaseSnapshots mgr0 [old]
    pure done

idleStepHeld :: WhenClaimed -> SandboxManager -> SessionId -> SnapshotReason -> (SandboxRecord -> IO (Maybe (Maybe Int))) -> IO IdleDone
idleStepHeld how mgr0 sid reason stillIdle = withLocalLock mgr0 sid $ withClaim how mgr0 sid (const (pure LeftToOther)) $ \mgr -> do
    mrec <- mgr.smStore.sstGet sid
    idle <- maybe (pure Nothing) stillIdle mrec
    case mrec of
        Just r
            | Just turnCount <- idle
            , r.recState == SbRunning
            , Just inst <- r.recInstance
            , Right b <- localBackend mgr -> do
                let lim = sandboxLimits mgr.smConfig r.recSpec
                case lim.slIdleThen of
                    IdleKeep -> pure NothingDone
                    IdleStop -> do
                        stopServersIn mgr sid
                        procs <- stopProcessesIn mgr sid "sandbox stopped"
                        res <- b.sbStop inst
                        case res of
                            Right () -> do
                                mgr.smStore.sstPut sid r{recState = SbStopped, recStoppedAs = Nothing, recLastRunEnded = Nothing, recStoppedProcesses = r.recStoppedProcesses <> procs}
                                emitEv mgr sid "stopped" r.recHost []
                                clearFailures
                                pure Acted
                            Left e -> failed r e "stop"
                    IdleSnapshot -> do
                        stopServersIn mgr sid
                        -- §6.3: service handles become final before the snapshot,
                        -- which a stopped process cannot change
                        procs <- stopProcessesIn mgr sid "sandbox snapshotted"
                        stopped <- newIORef False
                        let stopFirst
                                | claimed mgr = b.sbStop inst >>= \res -> res <$ writeIORef stopped (res == Right ())
                                | otherwise = pure (Right ())
                        snap <- takeSnapshot mgr b sid r inst reason Nothing (fromMaybe (-1) turnCount) stopFirst
                        case snap of
                            Left e -> do
                                isStopped <- readIORef stopped
                                when isStopped $ do
                                    -- its files are in it, and the next run starts it
                                    mgr.smStore.sstPut sid r{recState = SbStopped, recStoppedAs = Nothing, recLastRunEnded = Nothing, recStoppedProcesses = r.recStoppedProcesses <> procs}
                                    emitEv mgr sid "stopped" r.recHost []
                                failed r e "snapshot"
                            Right row -> do
                                removeSaved mgr b sid inst r{recState = SbSnapshotted, recInstance = Nothing, recSnapshot = Just row.snapId, recLastRunEnded = Nothing, recStoppedProcesses = r.recStoppedProcesses <> procs}
                                emitEv mgr sid "removed" r.recHost []
                                clearFailures
                                _ <- applyRetentionLocked mgr sid
                                mgr.smStore.sstGet sid >>= mapM_ (Metering.observe mgr.smMetering sid)
                                pure Acted
        _ -> pure NothingDone
  where
    clearFailures = atomically $ modifyTVar' mgr0.smIdleFailures (Map.delete sid)
    failed :: SandboxRecord -> SandboxError -> Text -> IO IdleDone
    failed r e step = do
        now <- getCurrentTime
        atomically $ modifyTVar' mgr0.smIdleFailures (Map.alter (Just . maybe (1, now) (\(n, _) -> (n + 1, now))) sid)
        emitEv mgr0 sid "failed" r.recHost ["step" .= (step :: Text), "detail" .= sandboxErrorText e]
        pure NothingDone

{- | Stop the service processes of every session using the owner's
instance (§6.3), before the instance stops: their handles become final
with @stopped: <reason>@. Returns them as @tool id@.
-}
stopProcessesIn :: SandboxManager -> SessionId -> Text -> IO [Text]
stopProcessesIn mgr owner reason = do
    recs <- mgr.smStore.sstList
    stopped <- concat <$> mapM (finalizeSessionProcesses mgr.smProcesses reason) (owner : [s | (s, r) <- recs, r.recSharedFrom == Just owner])
    pure [tool <> " " <> pid | (tool, pid) <- stopped]

{- | Stop the per-session MCP servers of every session using the owner's
instance (§9.2), before the instance stops.
-}
stopServersIn :: SandboxManager -> SessionId -> IO ()
stopServersIn mgr owner = do
    recs <- mgr.smStore.sstList
    stopSessionMcp (owner : [s | (s, r) <- recs, r.recSharedFrom == Just owner])

{- | Run an action against a probe instance of a spec (§9.2): created from
the image with the spec's mounts, started, and removed after, whatever
happens. It is noted as this store's, so a probe left behind by a crash
is removed by a later 'sweepOrphans'.
-}
withProbeInstance :: SandboxManager -> SandboxSpec -> ((ExecRequest -> Launch) -> IO a) -> IO (Either Text a)
withProbeInstance mgr spec act = case localBackend mgr of
    Left e -> pure (Left (sandboxErrorText e))
    Right b -> do
        name <- ("agents-probe-" <>) . UUID.toText <$> UUIDv4.nextRandom
        allowed <- refusalsNow mgr spec
        either (pure . Left . refusedByOperator) (\s -> b.sbCreate name s [] Nothing) allowed >>= \case
            Left e -> pure (Left (sandboxErrorText e))
            Right inst -> do
                r <- try $ do
                    started <- b.sbStart inst
                    case started of
                        Left e -> pure (Left (sandboxErrorText e))
                        Right ()
                            | isNothing (diskAllowed mgr.smConfig spec) -> Right <$> act (b.sbExec inst)
                            | otherwise -> either (Left . sandboxErrorText) Right <$> race (untilOverDisk b inst) (act (b.sbExec inst))
                _ <- b.sbRemove inst
                pure $ case r of
                    Left (e :: SomeException) -> Left (Text.pack (show e))
                    Right x -> x
  where
    untilOverDisk :: SandboxBackend -> InstanceRef -> IO SandboxError
    untilOverDisk b inst =
        threadDelay diskWatchMicros
            >> overDisk mgr b spec inst
            >>= \case
                Just e@SandboxDiskExceeded{} -> pure e
                _ -> untilOverDisk b inst

-- | How often a running instance is measured.
diskWatchMicros :: Int
diskWatchMicros = 5000000

{- | Why an instance may not run (on), for what its session has written:
'Nothing' within the limit, or without one. An instance that cannot be measured
within a minute may not either.
-}
overDisk :: SandboxManager -> SandboxBackend -> SandboxSpec -> InstanceRef -> IO (Maybe SandboxError)
overDisk mgr b spec inst = case diskAllowed mgr.smConfig spec of
    Nothing -> pure Nothing
    Just mb -> do
        used <- fromMaybe (Left (SandboxFailed "disk" "measuring took more than a minute")) <$> timeout 60000000 (b.sbDiskUsed inst spec)
        pure $ case used of
            Right n
                | n > fromIntegral mb * 1024 * 1024 -> Just (SandboxDiskExceeded n mb)
                | otherwise -> Nothing
            Left e -> Just (SandboxFailed "disk" ("what this session wrote cannot be measured, which --session-sandbox-disk-mb needs: " <> sandboxErrorText e))

{- | Measure every running instance of this host and stop those over the limit
(@--session-sandbox-disk-mb@): the record becomes @failed@ and says why, and so
does each tool call after. Returns the sessions stopped.

The instance is stopped before its lock is taken, since a call into the
container may hold the lock for as long as the container likes. One that cannot
be measured is stopped at the third time in a row; a time when its lock is held
does not count, since podman says nothing of a container it is committing.
-}
diskTick :: SandboxManager -> IO [SessionId]
diskTick mgr = case (mgr.smConfig.scDiskMb, localBackend mgr) of
    (Just _, Right b) -> do
        recs <- mgr.smStore.sstList
        let live = [(sid, r, inst) | (sid, r) <- recs, isNothing r.recSharedFrom, r.recState == SbRunning, r.recHost == mgr.smHosts.shLocal, Just inst <- [r.recInstance]]
        fmap catMaybes $ forConcurrently live $ \(sid, r, inst) ->
            (overDisk mgr b r.recSpec inst >>= confirmed sid) >>= \case
                Nothing -> pure Nothing
                Just why -> do
                    -- gone, or stopped by an idle step meanwhile: nothing to stop
                    st <- b.sbStatus inst
                    if st /= InstanceRunning
                        then pure Nothing
                        else do
                            _ <- b.sbStop inst
                            done <- timeout 60000000 $ withSandboxLock mgr sid (const (pure False)) $ \held -> do
                                cur <- held.smStore.sstGet sid
                                case (cur, localBackend held) of
                                    (Just c, Right hb) | c.recInstance == Just inst -> do
                                        stopRefused held hb sid c why
                                        -- with claims, another server may have found the same, and said so
                                        pure (not (claimed mgr) || c.recState == SbRunning)
                                    _ -> pure (not (claimed mgr))
                            when (done == Just True) $ emitEv mgr sid "failed" r.recHost ["step" .= ("disk" :: Text), "detail" .= sandboxErrorText why]
                            pure (Just sid)
    _ -> pure []
  where
    confirmed :: SessionId -> Maybe SandboxError -> IO (Maybe SandboxError)
    confirmed sid = \case
        Just why@SandboxFailed{} -> do
            here <- lockFor mgr sid >>= isEmptyMVar >>= pure . not
            free <- if here then not <$> claimedElsewhere mgr sid else pure False
            n <- atomically $ do
                modifyTVar' mgr.smUnmeasured (Map.insertWith (+) sid (if free then 1 else 0))
                Map.findWithDefault 0 sid <$> readTVar mgr.smUnmeasured
            if n < 3 then pure Nothing else forget sid >> pure (Just why)
        verdict -> forget sid >> pure verdict
    forget :: SessionId -> IO ()
    forget sid = atomically $ modifyTVar' mgr.smUnmeasured (Map.delete sid)

-- | Run an action with 'diskTick' every few seconds, when there is a limit.
watchDisk :: SandboxManager -> IO a -> IO a
watchDisk mgr act
    | isNothing mgr.smConfig.scDiskMb = act
    | otherwise = withAsync (forever (threadDelay diskWatchMicros >> tick)) (const act)
  where
    -- a failed tick is tried again; a cancel is not a failure, and ends the loop
    tick =
        void (diskTick mgr) `catch` \(e :: SomeException) -> case fromException e of
            Just (async :: SomeAsyncException) -> throwIO async
            Nothing -> pure ()

-- | @POST /v1/sessions/:id/sandbox/stop@: the idle step now.
stopNow :: SandboxManager -> SessionId -> Maybe Int -> IO (Either Text SandboxRecord)
stopNow mgr sid turns =
    ownerOf mgr sid >>= \case
        Nothing -> pure (Left "this session has no sandbox")
        Just (owner, r)
            | r.recState /= SbRunning -> pure (Right r)
            | otherwise -> do
                let lim = sandboxLimits mgr.smConfig r.recSpec
                if lim.slIdleThen == IdleKeep
                    then do
                        -- keep means nothing happens at idle; an explicit stop still stops
                        withSandboxLock mgr owner (const (pure ())) $ \held -> do
                            cur <- held.smStore.sstGet owner
                            case (cur, localBackend held) of
                                (Just c, Right b) | c.recState == SbRunning, Just inst <- c.recInstance -> do
                                    stopServersIn held owner
                                    procs <- stopProcessesIn held owner "sandbox stopped"
                                    b.sbStop inst >>= either (const (pure ())) (\() -> held.smStore.sstPut owner c{recState = SbStopped, recStoppedAs = Nothing, recStoppedProcesses = c.recStoppedProcesses <> procs} >> emitEv held owner "stopped" c.recHost [])
                                _ -> pure ()
                    else void (idleStep WaitForIt mgr owner ReasonIdle (\_ -> pure (Just turns)))
                maybe (Left "the record is gone") Right <$> mgr.smStore.sstGet owner

-------------------------------------------------------------------------------
-- Snapshots (§6)
-------------------------------------------------------------------------------

-- | The last action runs once nothing else speaks against the snapshot, right before it is taken.
takeSnapshot :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> InstanceRef -> SnapshotReason -> Maybe Text -> Int -> IO (Either SandboxError ()) -> IO (Either SandboxError SnapshotRow)
takeSnapshot mgr b sid r inst reason label turnCount before = do
    -- over its own limit, it is not saved: a session could not start from it
    over <- overDisk mgr b r.recSpec inst
    quota <- maybe quotaCheck (pure . Left) over
    ready <- either (pure . Left) (const before) quota
    case ready of
        Left e -> pure (Left e)
        Right () -> do
            u <- UUIDv4.nextRandom
            let newId = "snap_" <> Text.take 12 (Text.filter (/= '-') (UUID.toText u))
                name = sidText sid <> ":" <> newId
            started <- getCurrentTime
            res <- b.sbSnapshot inst r.recSpec.specSnapshotKind name []
            case res of
                Left e -> pure (Left e)
                Right (ref, size) -> do
                    now <- getCurrentTime
                    loc <- mgr.smSnapshots.ssPut ref
                    let row =
                            SnapshotRow
                                { snapId = newId
                                , snapSession = sid
                                , snapBackend = b.sbName
                                , snapHost = b.sbHost
                                , snapStore = either (const mgr.smSnapshots.ssName) (.slStore) loc
                                , snapLocation = either (const (hostIdText b.sbHost)) (.slWhere) loc
                                , snapKind = r.recSpec.specSnapshotKind
                                , snapRef = ref.snName
                                , snapParent = r.recSnapshot
                                , snapTurnCount = turnCount
                                , snapReason = reason
                                , snapLabel = label
                                , snapCreatedAt = now
                                , snapSizeBytes = size
                                }
                    mgr.smStore.sstPutSnapshot row
                    emitEv
                        mgr
                        sid
                        "snapshotted"
                        b.sbHost
                        [ "snapshot" .= newId
                        , "kind" .= r.recSpec.specSnapshotKind
                        , "reason" .= reason
                        , "size_bytes" .= size
                        , "seconds" .= (realToFrac (diffUTCTime now started) :: Double)
                        ]
                    pure (Right row)
  where
    quotaCheck = case mgr.smConfig.scDiskQuotaMb of
        Nothing -> pure (Right ())
        Just mb -> do
            used <- totalQuotaBytes mgr
            if used < fromIntegral mb * 1024 * 1024
                then pure (Right ())
                else do
                    -- drop what the rules allow first, then look again
                    _ <- applyRetentionLocked mgr sid
                    _ <- dropOrphanSnapshots mgr
                    used' <- totalQuotaBytes mgr
                    pure (if used' < fromIntegral mb * 1024 * 1024 then Right () else Left (SandboxQuotaReached mb))

{- | A snapshot now, the instance kept running (@POST .../sandbox/snapshot@,
the @sandbox@ capability, a continue, a fork).
-}
snapshotNow :: SandboxManager -> SessionId -> SnapshotReason -> Maybe Text -> Int -> IO (Either SandboxError SnapshotRow)
snapshotNow mgr sid reason label turnCount =
    ownerOf mgr sid >>= \case
        Nothing -> pure (Left (SandboxFailed "snapshot" "this session has no sandbox"))
        Just (owner, _) -> withSandboxLock mgr owner (pure . Left) $ \held -> snapshotHeld held owner reason label turnCount

-- | 'snapshotNow' for the owner, under its lock.
snapshotHeld :: SandboxManager -> SessionId -> SnapshotReason -> Maybe Text -> Int -> IO (Either SandboxError SnapshotRow)
snapshotHeld held owner reason label turnCount =
    held.smStore.sstGet owner >>= \case
        Just r
            | Just inst <- r.recInstance
            , r.recState `elem` [SbRunning, SbStopped]
            , Right b <- localBackend held ->
                snapshotInstance held b owner r inst reason label turnCount
        Just r
            | Just s <- r.recSnapshot ->
                -- no instance: the newest snapshot is the state
                maybe (Left (SandboxFailed "snapshot" "the newest snapshot is gone")) Right <$> snapshotRow held s
        _ -> pure (Left (SandboxFailed "snapshot" "the sandbox has nothing to snapshot yet"))

-- | Snapshot the owner's instance as it is, under its lock, and note it as the newest.
snapshotInstance :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> InstanceRef -> SnapshotReason -> Maybe Text -> Int -> IO (Either SandboxError SnapshotRow)
snapshotInstance held b owner r inst reason label turnCount = do
    res <- takeSnapshot held b owner r inst reason label turnCount (pure (Right ()))
    for_ res $ \row -> held.smStore.sstPut owner r{recSnapshot = Just row.snapId, recStoppedAs = if r.recState == SbStopped then Just row.snapId else Nothing}
    pure res

{- | The record of a session that starts from another's files (§5, fork; §7):
@snapshotted@ from the snapshot taken now (when the source has an
instance), or the newest one with at most @prefix@ turns. 'Nothing' when
the source has no sandbox. The text says which turn the files are from.

The record is written before the source's lock is given back: until then the
source's own record keeps the snapshot, and after it this one does.
-}
forkRecord :: SandboxManager -> SessionId -> SessionId -> Maybe Int -> Int -> SnapshotReason -> IO (Maybe (SandboxRecord, Maybe Text))
forkRecord mgr src dst prefix turnCount reason =
    ownerOf mgr src >>= \case
        Nothing -> pure Nothing
        Just (owner, orec) ->
            withSandboxLock
                mgr
                owner
                (const (from owner orec (newestAtMost owner prefix)))
                ( \held ->
                    from owner orec $ case prefix of
                        Nothing -> snapshotHeld held owner reason Nothing turnCount >>= either (const (newestAtMost owner Nothing)) (pure . Just)
                        Just n -> newestAtMost owner (Just n)
                )
  where
    from :: SessionId -> SandboxRecord -> IO (Maybe SnapshotRow) -> IO (Maybe (SandboxRecord, Maybe Text))
    from owner orec0 choose = do
            orec <- fromMaybe orec0 <$> mgr.smStore.sstGet owner
            chosen <- choose
            let r =
                    orec
                        { recState = if isJust chosen then SbSnapshotted else SbNone
                        , recInstance = Nothing
                        , recSnapshot = (.snapId) <$> chosen
                        , recSharedFrom = Nothing
                        , recLastRunEnded = Nothing
                        , recDetail = Nothing
                        , recLostSince = if fromOrigin && isJust (orec.recOrigin >>= (.orNotice)) then Nothing else noticeFor <$> chosen
                        , recStoppedAs = Nothing
                        }
                -- its turn count is another conversation's
                fromOrigin = isJust chosen && ((.snapId) <$> chosen) == startedWith orec
                noticeFor row
                    | fromOrigin = "[sandbox: this fork's files are those the source session started with, a copy of an earlier session's; what it changed since is not in it. " <> processesLine [] <> "]"
                    | otherwise = restoreLine [] row <> "]"
                note = case (prefix, chosen) of
                    (Just n, Just row) | row.snapTurnCount /= n, not fromOrigin -> Just ("[sandbox: this fork's files are from the snapshot taken after turn " <> Text.pack (show row.snapTurnCount) <> " of the source; later file changes are not in it.]")
                    (Just _, Nothing) -> Just "[sandbox: the source had no snapshot at or before this turn; this fork starts from the image.]"
                    _ -> Nothing
            mgr.smStore.sstPut dst r
            pure (Just (r, note))
    -- The source's own snapshots and the chain its newest one comes from
    -- (an archive's snapshot was taken by the session it archives).
    newestAtMost owner limit = do
        rows <- mgr.smStore.sstSnapshots
        orec <- mgr.smStore.sstGet owner
        let byId = Map.fromList [(s.snapId, s) | s <- rows]
            chain = maybe [] (lineage byId) orec
            candidates = [s | s <- rows, s.snapSession == owner] <> chain
            fits :: SnapshotRow -> Bool
            -- the files it started with are from before its first turn
            fits s = maybe True (\n -> s.snapTurnCount <= n || Just s.snapId == (orec >>= startedWith)) limit
        pure $ case sortOn (Down . (.snapCreatedAt)) (filter fits candidates) of
            (s : _) -> Just s
            [] -> Nothing

-- | The snapshot of another session that this one's first instance came from.
startedWith :: SandboxRecord -> Maybe Text
startedWith r = (.orSnapshot) <$> r.recOrigin

{- | The snapshots a record's files come from, newest first, by 'snapParent'.
Those before the one it started with ('recOrigin') are another conversation's,
counted in its turns: no fork of this one goes back to them.
-}
lineage :: Map.Map Text SnapshotRow -> SandboxRecord -> [SnapshotRow]
lineage byId r = go (8192 :: Int) r.recSnapshot
  where
    go n (Just i)
        | n > 0, Just s <- Map.lookup i byId = s : if Just i == startedWith r then [] else go (n - 1) s.snapParent
    go _ _ = []

-- | Why a session cannot start from another's files.
data StartRefusal
    = -- | The source has no sandbox, or no record any more.
      SourceWithoutSandbox
    | -- | The source's sandbox was never started, so it has no files.
      SourceNotStarted
    | -- | Its container is gone, and so is its newest snapshot, or there was none; what is gone.
      SourceFilesGone Text
    | -- | The two sandboxes do not fit, and why.
      SandboxMismatch Text
    | StartFailed SandboxError
    deriving (Show, Eq)

{- | The record of a new session that starts from a copy of another one's
files, with a spec of its own (@sandbox_from@ on @POST \/v1\/sessions@):
@snapshotted@, from a snapshot of the source's instance taken now, or from the
one it already has when it has no instance, or when nothing changed since.

The files fit when both specs name the same image. The network, the resources,
the mounts, the capabilities and everything else are the new spec's; a source
that holds more than the new session may write ('diskAllowed') is refused.

An instance that is there and cannot be copied is an error, never a reason to
take older files. One that is gone is as for the source's own next run: its
newest snapshot stands, and the record says so.

As for 'forkRecord', the record is written under the source's lock, so that the
snapshot is never without a record that keeps it: the source may be deleted at
any moment.
-}
startRecordFrom :: SandboxManager -> SessionId -> SessionId -> SandboxSpec -> Bool -> Int -> IO (Either StartRefusal SandboxRecord)
startRecordFrom mgr src dst spec bwrap turnCount =
    ownerOf mgr src >>= \case
        Nothing -> pure (Left SourceWithoutSandbox)
        Just (owner, _) -> withSandboxLock mgr owner (pure . Left . StartFailed) $ \held ->
            held.smStore.sstGet owner >>= \case
                Nothing -> pure (Left SourceWithoutSandbox)
                Just r
                    | r.recSpec.specImage /= spec.specImage ->
                        pure (Left (SandboxMismatch ("the earlier session's sandbox is made from the image " <> r.recSpec.specImage <> ", this agent's from " <> spec.specImage)))
                    | otherwise ->
                        withLocalRecord held r (\b -> Right <$> files held b owner r) >>= \case
                            Left e -> pure (Left (StartFailed e))
                            Right (Left e) -> pure (Left e)
                            Right (Right (row, lost)) -> do
                                let new =
                                        (newRecord mgr spec bwrap)
                                            { recState = SbSnapshotted
                                            , recSnapshot = Just row.snapId
                                            , recOrigin = Just (originOf r row lost)
                                            }
                                held.smStore.sstPut dst new
                                pure (Right new)
  where
    files :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> IO (Either StartRefusal (SnapshotRow, Bool))
    files held b owner r = case r.recInstance of
        Nothing -> newest b r (r.recState == SbLost)
        Just _ | r.recState == SbLost -> newest b r True
        Just inst ->
            instanceVerdict held.smOwner b inst >>= \case
                NotThere -> newest b r True
                -- the container of the database this one is a copy of
                NotOurs _ -> newest b r True
                CannotTell why -> pure (Left (StartFailed (SandboxFailed "status" why)))
                Ours
                    | r.recState == SbStopped, isJust r.recStoppedAs, r.recStoppedAs == r.recSnapshot ->
                        newest b r False >>= either (const (copyOf held b owner r inst)) (pure . Right)
                    | otherwise -> copyOf held b owner r inst

    copyOf :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> InstanceRef -> IO (Either StartRefusal (SnapshotRow, Bool))
    copyOf held b owner r inst =
        overDisk held b spec inst >>= \case
            Just (SandboxDiskExceeded used most) -> pure (Left (tooBig used most))
            Just e -> pure (Left (StartFailed e))
            Nothing -> either (Left . StartFailed) (\row -> Right (row, False)) <$> snapshotInstance held b owner r inst ReasonFork Nothing turnCount

    newest :: SandboxBackend -> SandboxRecord -> Bool -> IO (Either StartRefusal (SnapshotRow, Bool))
    newest b r lost = case r.recSnapshot of
        Nothing -> pure (Left (if lost then SourceFilesGone "its container is gone, and no snapshot was taken" else SourceNotStarted))
        Just wanted ->
            snapshotRow mgr wanted >>= \case
                Nothing -> gone wanted
                Just row -> do
                    let ref = SnapshotRef row.snapBackend row.snapHost row.snapRef
                    there <- b.sbSnapshotExists ref
                    if not there
                        then gone wanted
                        else do
                            adds <- maybe (pure Nothing) (const (b.sbSnapshotAdds ref spec)) limit
                            pure $ case (adds, limit) of
                                (Just used, Just most) | used > fromIntegral most * 1024 * 1024 -> Left (tooBig used most)
                                _ -> Right (row, lost)
    gone wanted = pure (Left (SourceFilesGone ("its snapshot " <> wanted <> " is gone from this host")))

    limit = diskAllowed mgr.smConfig spec

    tooBig :: Integer -> Int -> StartRefusal
    tooBig used most = SandboxMismatch ("the earlier session's files take " <> Text.pack (show (used `div` (1024 * 1024))) <> " MB on top of the image, over the " <> Text.pack (show most) <> " MB that this agent's sessions may write")

    originOf :: SandboxRecord -> SnapshotRow -> Bool -> SandboxOrigin
    originOf r row lost =
        SandboxOrigin
            { orSession = src
            , orSnapshot = row.snapId
            , orTakenAt = row.snapCreatedAt
            , orTurnCount = if row.snapTurnCount >= 0 then Just row.snapTurnCount else Nothing
            , orChangesLost = lost
            , orNotice =
                Just $
                    "[this sandbox was used before: it starts with a copy of the files of an earlier session, as they were on "
                        <> Text.take 19 (Text.replace "T" " " (Text.pack (iso8601Show row.snapCreatedAt)))
                        <> " UTC. What was installed or written there is here, in places you may not expect; that session's conversation is not. "
                        <> (if lost then "What it changed after that is lost. " else "")
                        <> (if r.recSpec.specWorkdir /= spec.specWorkdir then "It worked in " <> Text.pack r.recSpec.specWorkdir <> ". " else "")
                        <> "No process was kept: start what you need.]"
            }

{- | At a continue (compaction, tail call, client continue): the instance is
carried over, and a snapshot taken at the swap is recorded on the archive
(§5, §7). A sandbox with no instance gives the archive its newest snapshot.
-}
archiveSnapshot :: SandboxManager -> SessionId -> SessionId -> Int -> IO ()
archiveSnapshot mgr sid archive turnCount =
    mgr.smStore.sstGet sid >>= \case
        Nothing -> pure ()
        Just r
            | isJust r.recSharedFrom -> pure ()
            | otherwise -> do
                row <- either (const Nothing) Just <$> snapshotNow mgr sid ReasonContinue Nothing turnCount
                let snap = ((.snapId) <$> row) <|> r.recSnapshot
                mgr.smStore.sstPut
                    archive
                    r{recState = if isJust snap then SbSnapshotted else SbNone, recInstance = Nothing, recSnapshot = snap, recLastRunEnded = Nothing, recLostSince = Nothing, recDetail = Nothing, recStoppedAs = Nothing}
  where
    a <|> b = maybe b Just a

-------------------------------------------------------------------------------
-- Retention (§6.4)
-------------------------------------------------------------------------------

-- | Drop the snapshots of a session the rules allow. Returns how many.
applyRetention :: SandboxManager -> SessionId -> IO Int
applyRetention mgr sid = withSandboxLock mgr sid (const (pure 0)) (\held -> applyRetentionLocked held sid)

{- | The three rules: a snapshot something points at (a record: a session,
an archive, a fork) is never dropped (a backend that keeps a snapshot's
layers for the ones made from it refuses the drop, and the row stays); the newest of a session is
kept while it is @snapshotted@ (a record points at it); beyond that, a
snapshot is dropped when it is beyond @keep@ or older than the age limit.
-}
applyRetentionLocked :: SandboxManager -> SessionId -> IO Int
applyRetentionLocked mgr sid = do
    mrec <- mgr.smStore.sstGet sid
    case mrec of
        Nothing -> pure 0
        Just r -> do
            now <- getCurrentTime
            rows <- mgr.smStore.sstSnapshots
            recs <- mgr.smStore.sstList
            let lim = sandboxLimits mgr.smConfig r.recSpec
                pointed = Set.fromList (mapMaybe ((.recSnapshot) . snd) recs)
                -- a recovery's snapshot, and the one it was taken after (the
                -- last good one), are kept until the session is deleted
                recovered = Set.fromList (concat [s.snapId : maybe [] pure s.snapParent | s <- rows, s.snapReason == ReasonRecover])
                mine = sortOn (Down . (.snapCreatedAt)) [s | s <- rows, s.snapSession == sid]
                beyondKeep = map snd (filter ((>= lim.slKeep) . fst) (zip [0 :: Int ..] mine))
                tooOld = [s | Just age <- [lim.slMaxAgeSeconds], s <- drop 1 mine, diffUTCTime now s.snapCreatedAt > fromIntegral age]
                victims = [s | s <- nubById (beyondKeep <> tooOld), not (Set.member s.snapId pointed), not (Set.member s.snapId recovered)]
            dropped <- forM victims (dropSnapshot mgr)
            pure (length (filter id dropped))
  where
    nubById = Map.elems . Map.fromList . map (\s -> (s.snapId, s))

{- | The snapshots of deleted sessions that nothing needs any more. Those a
fork, an archive or a session started from another's files pointed at outlived
their session, and no session's own retention looks at them.

One is needed while a record points at it. And a session that goes back to it
by 'snapParent' keeps it among its @keep@ newest, as one of its own, so that a
fork of an early turn finds it.
-}
orphanSnapshots :: SandboxManager -> UTCTime -> Set.Set SessionId -> [(SessionId, SandboxRecord)] -> [SnapshotRow] -> [SnapshotRow]
orphanSnapshots mgr now recorded recs rows
    | null ofDeleted = []
    | otherwise = filter (\s -> not (Set.member s.snapId needed)) ofDeleted
  where
    ofDeleted = [s | s <- rows, not (Set.member s.snapSession recorded), s.snapHost == mgr.smHosts.shLocal]
    byId = Map.fromList [(s.snapId, s) | s <- rows]
    needed = Set.fromList (concat [maybeToList r.recSnapshot <> kept sid r | (sid, r) <- recs, isNothing r.recSharedFrom] <> lastGood)
    -- as in 'applyRetentionLocked': what a recovery was taken after
    lastGood = [p | s <- rows, s.snapReason == ReasonRecover, Set.member s.snapSession recorded, Just p <- [s.snapParent]]
    kept sid r =
        let lim = sandboxLimits mgr.smConfig r.recSpec
            own = [s | s <- rows, s.snapSession == sid]
            history = sortOn (Down . (.snapCreatedAt)) (Map.elems (Map.fromList [(s.snapId, s) | s <- own <> lineage byId r]))
            young :: SnapshotRow -> Bool
            young s = maybe True (\age -> diffUTCTime now s.snapCreatedAt <= fromIntegral age) lim.slMaxAgeSeconds
         in map (.snapId) (filter young (take lim.slKeep history))

{- | Drop them ('orphanSnapshots'), and return those that are gone. One that a
container still uses stays, for the next time.

Nothing new can point at one: a record only takes up what another record points
at, or what was just taken, and it is written before that other one is free to
go. The rows are read first, so that a session recorded since is seen.
-}
dropOrphanSnapshots :: SandboxManager -> IO [SnapshotRow]
dropOrphanSnapshots mgr = do
    rows <- mgr.smStore.sstSnapshots
    recs <- mgr.smStore.sstList
    recorded <- mgr.smStore.sstSessions
    now <- getCurrentTime
    -- a record that this version cannot read may point at any of them
    if recorded `Set.isSubsetOf` Set.fromList (map fst recs)
        then filterM (dropSnapshot mgr) (orphanSnapshots mgr now recorded recs rows)
        else pure []

{- | Records stopped pointing at these snapshots: apply the retention of the
sessions that took them, which may never be idle again, and drop those whose
session is gone.
-}
releaseSnapshots :: SandboxManager -> [Text] -> IO ()
releaseSnapshots mgr ids = do
    rows <- mgr.smStore.sstSnapshots
    recorded <- mgr.smStore.sstSessions
    forM_ (Set.toList (Set.fromList [s.snapSession | s <- rows, s.snapId `elem` ids] `Set.intersection` recorded)) $ \sid ->
        withLocalLock mgr sid $ withClaim LeaveIt mgr sid (const (pure 0)) (`applyRetentionLocked` sid)
    void (dropOrphanSnapshots mgr)

{- | A snapshot that is not provably this store's (a row of a copied database)
is kept, and its row is not: whoever took it still has one.
-}
dropSnapshot :: SandboxManager -> SnapshotRow -> IO Bool
dropSnapshot mgr row = case mgr.smHosts.shBackend row.snapHost of
    Nothing -> pure False
    Just b ->
        b.sbDropSnapshot (SnapshotRef row.snapBackend row.snapHost row.snapRef) >>= \case
            Right () -> do
                mgr.smStore.sstDeleteSnapshot row.snapId
                pure True
            Left SandboxNotOurs{} -> False <$ mgr.smStore.sstDeleteSnapshot row.snapId
            Left _ -> pure False

{- | What the disk quota counts (@--session-sandbox-disk-quota-mb@): the
layers of this host's snapshots, each once however many snapshots hold it, less
those of the images their sessions started from, which are on the disk without
any snapshot. An image removed or replaced since is kept by the snapshots alone,
and is counted, once. A snapshot whose layers cannot be read counts for its
whole size.
-}
totalQuotaBytes :: SandboxManager -> IO Integer
totalQuotaBytes mgr = case localBackend mgr of
    Left _ -> totalSnapshotBytes mgr
    Right b -> do
        rows <- filter ((== mgr.smHosts.shLocal) . (.snapHost)) <$> mgr.smStore.sstSnapshots
        recs <- mgr.smStore.sstList
        let refs = Set.fromList (map (.snapRef) rows)
            -- a session that names a snapshot as its image does not make it free
            images = Set.fromList [r.recSpec.specImage | (_, r) <- recs, not (isSnapshotName r.recSpec.specImage)]
        known <- readTVarIO mgr.smLayers
        found <- forM (Set.toList (refs `Set.difference` Map.keysSet known)) $ \ref -> fmap ((,) ref) <$> b.sbImageLayers ref
        let layers = (known `Map.restrictKeys` refs) <> Map.fromList (catMaybes found)
        atomically $ writeTVar mgr.smLayers layers
        base <- if null rows then pure [] else mapM b.sbImageLayers (Set.toList images)
        let unread = sum [fromMaybe 0 s.snapSizeBytes | s <- rows, Map.notMember s.snapRef layers]
        pure (unread + distinctBytes (concat (catMaybes base)) (Map.elems layers))
  where
    isSnapshotName :: Text -> Bool
    isSnapshotName i = any (`Text.isPrefixOf` i) ["localhost/agents-exe/", "agents-exe/"]

-- | The bytes of the layers that some of these images hold, each layer once, without the ones given first.
distinctBytes :: [ImageLayer] -> [[ImageLayer]] -> Integer
distinctBytes without images = sum (map (.ilBytes) (Set.toList (Set.fromList (concat images) `Set.difference` Set.fromList without)))

-- | Bytes used by every snapshot of this host, each with the whole image it holds.
totalSnapshotBytes :: SandboxManager -> IO Integer
totalSnapshotBytes mgr = do
    rows <- mgr.smStore.sstSnapshots
    pure (sum [fromMaybe 0 s.snapSizeBytes | s <- rows, s.snapHost == mgr.smHosts.shLocal])

-------------------------------------------------------------------------------
-- Delete, shutdown, restart
-------------------------------------------------------------------------------

{- | Remove the instance and the snapshots of each deleted session (§5,
delete). A sharing child drops nothing; a snapshot another record still
points at (a fork elsewhere) is kept, until nothing does
('dropOrphanSnapshots'). Returns the instances and snapshots removed, or that
would be ('True': a dry run): those of other deleted sessions that only these
needed included.
-}
deleteSandboxes :: SandboxManager -> Bool -> [SessionId] -> IO (Int, Int)
deleteSandboxes mgr dryRun sessions = do
    let gone = Set.fromList sessions
    rows <- mgr.smStore.sstSnapshots
    recs <- mgr.smStore.sstList
    let mine = [(sid, r) | (sid, r) <- recs, Set.member sid gone]
        owners = [(sid, r) | (sid, r) <- mine, isNothing r.recSharedFrom]
        instances = [inst | (_, r) <- owners, Just inst <- [r.recInstance]]
        others rs = [x | x@(sid, _) <- rs, not (Set.member sid gone)]
        unneeded :: [(SessionId, SandboxRecord)] -> [SnapshotRow] -> [SnapshotRow]
        unneeded rs ss =
            let pointedElsewhere = Set.fromList (mapMaybe ((.recSnapshot) . snd) (others rs))
             in [s | s <- ss, Set.member s.snapSession gone, not (Set.member s.snapId pointedElsewhere)]
    recorded <- mgr.smStore.sstSessions
    now <- getCurrentTime
    let orphans known rs = Set.fromList (map (.snapId) (orphanSnapshots mgr now known rs rows))
        freed =
            if recorded `Set.isSubsetOf` Set.fromList (map fst recs)
                then Set.fromList [s.snapId | s <- rows, not (Set.member s.snapSession gone)] `Set.intersection` (orphans (recorded `Set.difference` gone) (others recs) `Set.difference` orphans recorded recs)
                else Set.empty
    if dryRun
        then pure (length instances, length (unneeded recs rows) + Set.size freed)
        else do
            -- Each record goes under its lock: a session that is starting
            -- from these files has its own written by then, or finds none.
            removed <- forM owners $ \(sid, _) ->
                withSandboxLock mgr sid (const (pure False)) $ \held -> do
                    rec0 <- held.smStore.sstGet sid
                    -- its last seconds, while the backend still knows them
                    mapM_ (Metering.observe mgr.smMetering sid) rec0
                    done <- case rec0 >>= (.recInstance) of
                        Just i | Just b <- held.smHosts.shBackend i.irHost -> do
                            forM_ rec0 $ \r -> Metering.endFirst mgr.smMetering sid r (b.sbStop i)
                            removeInstance held b i >>= \case
                                Right () -> emitEv mgr sid "removed" i.irHost [] >> pure True
                                -- swept later, once its record is gone
                                Left _ -> pure False
                        _ -> pure False
                    done <$ mgr.smStore.sstDelete sid
            -- those that share, and any whose lock was not to be had
            forM_ (map fst mine) mgr.smStore.sstDelete
            forM_ owners $ \(sid, _) -> Metering.close mgr.smMetering sid
            snaps <- unneeded <$> mgr.smStore.sstList <*> mgr.smStore.sstSnapshots
            dropped <- forM snaps $ \s -> do
                done <- dropSnapshot mgr s
                -- a fork's instance may still use the image, which is then
                -- swept later
                if done then pure () else mgr.smStore.sstDeleteSnapshot s.snapId
                pure done
            stopSessionMcp sessions
            atomically $ modifyTVar' mgr.smLocks (\m -> foldr Map.delete m sessions)
            releaseSnapshots mgr (mapMaybe ((.recSnapshot) . snd) owners)
            left <- Set.fromList . map (.snapId) <$> mgr.smStore.sstSnapshots
            pure (length (filter id removed), length (filter id dropped) + Set.size (freed `Set.difference` left))

{- | At server shutdown, each running instance is treated as idle with
@afterSeconds: 0@, within a bound (§5); what is left is found again at the
next start. The callback says which are not this server's to stop: another
server of the same store and host uses them. It is asked again right before
each stop, since the ones before may take a while.
-}
shutdownSandboxes :: SandboxManager -> (SessionId -> SandboxRecord -> IO Bool) -> NominalDiffTime -> IO ()
shutdownSandboxes mgr inUse bound = do
    recs <- mgr.smStore.sstList
    running <- filterM (fmap not . uncurry inUse) [(sid, r) | (sid, r) <- recs, isNothing r.recSharedFrom, r.recState == SbRunning, r.recHost == mgr.smHosts.shLocal]
    _ <- timeout (round (realToFrac bound * 1000000 :: Double)) $ do
        busy <- filterM (fmap (== LeftToOther) . stopOne LeaveIt) running
        -- another server was at these: nearly always it stops them itself
        forM_ busy (stopOne WaitForIt)
    pure ()
  where
    free :: SessionId -> SandboxRecord -> IO (Maybe (Maybe Int))
    free sid r = (\taken -> if taken then Nothing else Just Nothing) <$> inUse sid r

    stopOne :: WhenClaimed -> (SessionId, SandboxRecord) -> IO IdleDone
    stopOne how (sid, _) = do
        done <- idleStep how mgr sid ReasonShutdown (free sid)
        -- nothing measures an instance once the server is gone, so with a limit
        -- none is left running (idle.then: keep, or a snapshot that failed)
        when (done /= LeftToOther && isJust mgr.smConfig.scDiskMb) $
            withSandboxLock mgr sid (const (pure ())) $ \held ->
                held.smStore.sstGet sid >>= \case
                    Just r | r.recState == SbRunning, Just inst <- r.recInstance, Right b <- localBackend held -> do
                        idle <- isJust <$> free sid r
                        when idle $ do
                            stopServersIn held sid
                            procs <- stopProcessesIn held sid "sandbox stopped"
                            b.sbStop inst >>= either (const (pure ())) (\() -> held.smStore.sstPut sid r{recState = SbStopped, recStoppedAs = Nothing, recStoppedProcesses = r.recStoppedProcesses <> procs})
                    _ -> pure ()
        pure done

data ReconcileReport = ReconcileReport
    { rrAdopted :: [SessionId]
    , rrStopped :: [SessionId]
    , rrLost :: [SessionId]
    , rrRemovedInstances :: [Text]
    , rrDroppedSnapshots :: [Text]
    , rrKeptSnapshots :: [Text]
    {- ^ Snapshots with no row whose session still has a record here: kept,
    since the session's owner may still want them.
    -}
    , rrKept :: [KeptSandboxes]
    -- ^ What may be this store's or another's, left for a person to decide.
    , rrStoreId :: Text
    , rrCopyOf :: Maybe Text
    -- ^ The store was found to be a copy of this one, and has a new id ('StoreIdentity').
    }
    deriving (Show, Eq)

-- | How long ago a thing must have been made to be an orphan: another server of the same store may be about to record it.
orphanAge :: NominalDiffTime
orphanAge = 600

{- | At server start (§8): compare the records of this host with what the
backend has, then 'sweepOrphans'. A recovery waits for it ('smReconcileLock').
-}
reconcile :: SandboxManager -> IO ReconcileReport
reconcile mgr = case localBackend mgr of
    Left _ -> pure (report [] (Sweep [] [] [] []))
    Right b -> withMVar mgr.smReconcileLock $ \() -> do
        recs <- mgr.smStore.sstList
        let local = [(sid, r) | (sid, r) <- recs, r.recHost == mgr.smHosts.shLocal, isNothing r.recSharedFrom]
        outcomes <- forM local $ \(sid, r) -> case (r.recState, r.recInstance) of
            (st, Just inst) | st `elem` [SbRunning, SbStopped] -> do
                verdict <- instanceVerdict mgr.smOwner b inst
                status <- b.sbStatus inst
                -- what another server of this store changed meanwhile is right
                withLocalLock mgr sid $ withClaim LeaveIt mgr sid (const (pure Nothing)) $ \held -> do
                    now <- held.smStore.sstGet sid
                    if now == Just r then outcome held (either (const b) id (localBackend held)) sid r st inst verdict status else pure Nothing
            _ -> pure Nothing
        report (catMaybes outcomes) <$> sweepLocked mgr b
  where
    outcome :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> SandboxState -> InstanceRef -> Verdict -> InstanceStatus -> IO (Maybe (Either SessionId (Either SessionId SessionId)))
    outcome held b sid r st inst verdict status = case (verdict, st, status) of
        (Ours, SbRunning, InstanceRunning) -> do
            now <- getCurrentTime
            held.smStore.sstPut sid r{recLastRunEnded = Just (fromMaybe now r.recLastRunEnded)}
            -- started by a server whose options allowed what these do not
            refusalsNow mgr r.recSpec >>= \case
                Right _ -> pure (Just (Left sid))
                Left why -> do
                    stopRefused held b sid r (refusedByOperator why)
                    pure (Just (Right (Left sid)))
        (Ours, _, InstanceStopped) -> do
            held.smStore.sstPut sid r{recState = SbStopped}
            pure (Just (Right (Left sid)))
        (NotThere, _, _) -> lost
        -- the container of the database this one was copied from
        (NotOurs why, _, _) -> do
            tell <- readTVarIO mgr.smOwner.owKept
            tell (KeptSandboxes [inst.irName] [] why False)
            lost
        -- it is there, or may be: never given up for a backend that does not answer
        _ -> pure Nothing
      where
        lost = do
            held.smStore.sstPut sid r{recState = SbLost, recInstance = Nothing}
            pure (Just (Right (Right sid)))
    report :: [Either SessionId (Either SessionId SessionId)] -> Sweep -> ReconcileReport
    report os sw =
        ReconcileReport
            { rrAdopted = [s | Left s <- os]
            , rrStopped = [s | Right (Left s) <- os]
            , rrLost = [s | Right (Right s) <- os]
            , rrRemovedInstances = sw.swRemoved
            , rrDroppedSnapshots = sw.swDropped
            , rrKeptSnapshots = sw.swWanted
            , rrKept = sw.swKept
            , rrStoreId = smStoreId mgr
            , rrCopyOf = mgr.smStore.sstIdentity.siCopyOf
            }

-- | What 'sweepOrphans' did.
data Sweep = Sweep
    { swRemoved :: [Text]
    , swDropped :: [Text]
    , swWanted :: [Text]
    -- ^ As 'rrKeptSnapshots'.
    , swKept :: [KeptSandboxes]
    -- ^ As 'rrKept'.
    }
    deriving (Show, Eq)

{- | Remove the snapshots of deleted sessions that nothing needs any more
('dropOrphanSnapshots'), and what this store made and no longer has a record of: a crash in the
middle of a step left it, or it could not be removed when its session was.
Such a thing carries this store's label, and the store noted that it made it
('sstMade'), at least 'orphanAge' ago.

Anything less is kept. What another store made is not mentioned, since a
server of its own takes care of it. What may be nobody's is, in 'swKept': made
by an earlier version, whose label every store shared, and unknown to this
one; or carrying this store's label and not noted, as after an older backup of
the database was restored.
-}
sweepOrphans :: SandboxManager -> IO Sweep
sweepOrphans mgr = case localBackend mgr of
    Left _ -> pure (Sweep [] [] [] [])
    Right b -> withMVar mgr.smReconcileLock $ \() -> sweepLocked mgr b

sweepLocked :: SandboxManager -> SandboxBackend -> IO Sweep
sweepLocked mgr b = do
    unneeded <- map (.snapRef) <$> dropOrphanSnapshots mgr
    -- In this order: what is made or recorded after the lists were read is
    -- not on them.
    listed <- b.sbList
    images <- b.sbListSnapshots
    making <- readTVarIO mgr.smOwner.owMaking
    made <- mgr.smStore.sstMadeNames
    recs <- mgr.smStore.sstList
    recorded <- mgr.smStore.sstSessions
    rows <- mgr.smStore.sstSnapshots
    now <- getCurrentTime
    let here, ours, legacy :: InstanceLabels -> Bool
        here lbl = lbl.ilHost == Just (hostIdText mgr.smHosts.shLocal)
        ours lbl = lbl.ilStore == Just (smStoreId mgr)
        legacy lbl = isLegacyStore lbl.ilStore
        known = Set.fromList [inst.irName | (_, r) <- recs, Just inst <- [r.recInstance]]
        rowRefs = Set.fromList [s.snapRef | s <- rows]
        -- a record that this version cannot read may name the instance
        unread = Set.map sidText (recorded `Set.difference` Set.fromList (map fst recs))
        ofUnread :: InstanceLabels -> Bool
        ofUnread lbl = maybe False (`Set.member` unread) lbl.ilSession
        instances = [(inst.irName, inst, lbl) | (inst, lbl) <- listed, here lbl, ours lbl || legacy lbl, not (Set.member inst.irName known)]
        unknown = [(ref.snName, ref, lbl) | (ref, lbl) <- images, here lbl, ours lbl || legacy lbl, not (Set.member ref.snName rowRefs)]
        stillWanted ref = maybe False (`Set.member` recorded) (snapshotSession ref)
        noted key = Map.member key made
        orphan key = not (Set.member key making) && maybe False (\t -> diffUTCTime now t >= orphanAge) (Map.lookup key made)
        unnoted f = (\(n, _, lbl) -> f lbl && not (noted (instanceKey n)), \(n, ref, lbl) -> f lbl && not (noted (snapshotKey n)) && not (stillWanted ref))
        kept why (ofInstances, ofSnapshots) =
            [ KeptSandboxes cs ss why True
            | let cs = [n | x@(n, _, _) <- instances, ofInstances x]
                  ss = [n | x@(n, _, _) <- unknown, ofSnapshots x]
            , not (null cs && null ss)
            ]
    removed <- forM [inst | (n, inst, lbl) <- instances, orphan (instanceKey n), not (ofUnread lbl)] $ \inst -> removeOrphan inst
    dropped <- forM [ref | (n, ref, _) <- unknown, orphan (snapshotKey n), not (stillWanted ref)] $ \ref -> done ref.snName <$> b.sbDropSnapshot ref
    pure
        Sweep
            { swRemoved = catMaybes removed
            , swDropped = unneeded <> catMaybes dropped
            , swWanted = [n | (n, ref, _) <- unknown, stillWanted ref]
            , swKept =
                kept "made by an earlier version of agents-exe, whose servers all used one label, and unknown to this server's database: another server's, or left over" (unnoted legacy)
                    <> kept "labelled as this server's, and unknown to its database: made after the backup that was restored, or by a copy of the database" (unnoted ours)
            }
  where
    -- A session's containers have the same name one after the other: this one
    -- may have been replaced since the list was read. So its session's sandbox
    -- is held, and it is looked up again.
    removeOrphan :: InstanceRef -> IO (Maybe Text)
    removeOrphan inst = case SessionId <$> UUID.fromText (Text.take 36 (fromMaybe "" (Text.stripPrefix "agents-" inst.irName))) of
        Nothing -> done inst.irName <$> b.sbRemove inst
        Just sid -> withLocalLock mgr sid $ withClaim LeaveIt mgr sid (const (pure Nothing)) $ \_ -> do
            now <- getCurrentTime
            recs <- mgr.smStore.sstList
            madeAt <- Map.lookup (instanceKey inst.irName) <$> mgr.smStore.sstMadeNames
            let named = or [i.irName == inst.irName | (_, r) <- recs, Just i <- [r.recInstance]]
            if named || maybe True (\t -> diffUTCTime now t < orphanAge) madeAt
                then pure Nothing
                else done inst.irName <$> b.sbRemove inst

    done :: Text -> Either SandboxError () -> Maybe Text
    done name = either (const Nothing) (const (Just name))

{- | The session a snapshot was taken for, from its name (@<session>:<id>@,
after the backend's prefix: 'takeSnapshot').
-}
snapshotSession :: SnapshotRef -> Maybe SessionId
snapshotSession ref = SessionId <$> UUID.fromText (Text.takeWhileEnd (/= '/') (Text.takeWhile (/= ':') ref.snName))

-------------------------------------------------------------------------------
-- Recovery (§8)
-------------------------------------------------------------------------------

{- | What an operator's recovery of a stuck sandbox does with the files of
its current instance.
-}
data RecoverChoice
    = {- | Commit the instance as a snapshot (@reason: recover@), then start
      a new instance from it: every file is kept.
      -}
      RecoverKeep
    | {- | Remove the instance and start from the last good snapshot (the
      newest one the backend still has), or from the image when there is
      none: the file changes made since are lost.
      -}
      RecoverDiscard
    deriving (Show, Eq)

recoverChoiceText :: RecoverChoice -> Text
recoverChoiceText = \case
    RecoverKeep -> "keep"
    RecoverDiscard -> "discard"

parseRecoverChoice :: Text -> Maybe RecoverChoice
parseRecoverChoice = \case
    "keep" -> Just RecoverKeep
    "discard" -> Just RecoverDiscard
    _ -> Nothing

instance Aeson.ToJSON RecoverChoice where
    toJSON = Aeson.String . recoverChoiceText

-- | What one choice would do, said before acting.
data ChoiceEffect = ChoiceEffect
    { ceAvailable :: Either Text ()
    -- ^ Why the choice cannot be made, when it cannot.
    , ceStartsFrom :: Text
    , ceKeeps :: [Text]
    , ceLoses :: [Text]
    }
    deriving (Show, Eq)

instance Aeson.ToJSON ChoiceEffect where
    toJSON c =
        Aeson.object
            [ "available" .= either (const False) (const True) c.ceAvailable
            , "unavailable_because" .= either Just (const Nothing) c.ceAvailable
            , "starts_from" .= c.ceStartsFrom
            , "keeps" .= c.ceKeeps
            , "loses" .= c.ceLoses
            ]

-- | A stuck sandbox as a recovery sees it, and what each choice would do.
data RecoveryPlan = RecoveryPlan
    { rpOwner :: SessionId
    -- ^ The session that holds the instance (a @share@ helper's owner).
    , rpRecord :: SandboxRecord
    , rpInstanceStatus :: Maybe InstanceStatus
    -- ^ What the backend says of the recorded instance; 'Nothing' when none is recorded.
    , rpLastGood :: Maybe SnapshotRow
    -- ^ The newest snapshot of the record's chain that the backend still has.
    , rpMissing :: [Text]
    -- ^ Newer snapshots the record names that the backend no longer has.
    , rpKeep :: ChoiceEffect
    , rpDiscard :: ChoiceEffect
    }
    deriving (Show, Eq)

instance Aeson.ToJSON RecoveryPlan where
    toJSON p =
        Aeson.object
            [ "owner_session_id" .= p.rpOwner
            , "sandbox_state" .= p.rpRecord.recState
            , "last_error" .= p.rpRecord.recDetail
            , "instance"
                .= ( (\i st -> Aeson.object ["name" .= i.irName, "status" .= instanceStatusText st])
                        <$> p.rpRecord.recInstance
                        <*> p.rpInstanceStatus
                   )
            , "last_good_snapshot" .= p.rpLastGood
            , "missing_snapshots" .= p.rpMissing
            , "choices" .= Aeson.object ["keep" .= p.rpKeep, "discard" .= p.rpDiscard]
            ]

instanceStatusText :: InstanceStatus -> Text
instanceStatusText = \case
    InstanceRunning -> "running"
    InstanceStopped -> "stopped"
    InstanceUnknown -> "missing"

-- | What a recovery did.
data RecoveryOutcome = RecoveryOutcome
    { roChoice :: RecoverChoice
    , roOwner :: SessionId
    , roPreviousState :: SandboxState
    , roPreviousDetail :: Maybe Text
    , roSnapshotTaken :: Maybe Text
    -- ^ 'RecoverKeep': the snapshot of the instance.
    , roStartedFrom :: Text
    -- ^ A snapshot id, or @image@.
    , roStarted :: Either Text InstanceRef
    {- ^ The new instance, or why it did not start (then the record is
    @failed@ and the next run tries again from the same place).
    -}
    , roRecord :: SandboxRecord
    }
    deriving (Show, Eq)

instance Aeson.ToJSON RecoveryOutcome where
    toJSON o =
        Aeson.object
            [ "choice" .= o.roChoice
            , "owner_session_id" .= o.roOwner
            , "previous_state" .= o.roPreviousState
            , "previous_error" .= o.roPreviousDetail
            , "snapshot_taken" .= o.roSnapshotTaken
            , "started_from" .= o.roStartedFrom
            , "started" .= either (const False) (const True) o.roStarted
            , "start_error" .= either Just (const Nothing) o.roStarted
            , "record" .= redactRecord o.roRecord
            ]

{- | What a recovery of this session's sandbox would do, for the operator to
read before choosing. Takes no lock and changes nothing.
-}
recoveryPlan :: SandboxManager -> SessionId -> IO (Either SandboxError RecoveryPlan)
recoveryPlan mgr sid =
    ownerOf mgr sid >>= \case
        Nothing -> pure (Left (SandboxFailed "recover" "this session has no sandbox"))
        Just (owner, r) -> withLocalRecord mgr r $ \b -> Right <$> planFor mgr b owner r

withLocalRecord :: SandboxManager -> SandboxRecord -> (SandboxBackend -> IO (Either SandboxError a)) -> IO (Either SandboxError a)
withLocalRecord mgr r k = case sandboxPlacement mgr.smHosts r of
    Elsewhere h -> pure (Left (SandboxElsewhere h))
    Movable _ -> pure (Left (SandboxElsewhere r.recHost))
    Here -> either (pure . Left) k (localBackend mgr)

planFor :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> IO RecoveryPlan
planFor mgr b owner r = do
    istatus <- traverse b.sbStatus r.recInstance
    rows <- mgr.smStore.sstSnapshots
    let byId = Map.fromList [(s.snapId, s) | s <- rows]
        chain = lineage byId r
        own = sortOn (Down . (.snapCreatedAt)) [s | s <- rows, s.snapSession == owner]
        candidates = dedupe (.snapId) (chain <> own)
        -- the record names a snapshot whose row is gone
        rowless = [i | Just i <- [r.recSnapshot], not (Map.member i byId)]
    (missing, good) <- firstExisting candidates
    let lastGoodText = maybe ("the image " <> r.recSpec.specImage) describe good
        hasInstance = istatus `elem` map Just [InstanceRunning, InstanceStopped]
        processes = "processes running in the sandbox (service processes, MCP servers) and what they hold in memory"
        keep =
            ChoiceEffect
                { ceAvailable = case (r.recInstance, istatus) of
                    (Just _, Just st) | st /= InstanceUnknown -> Right ()
                    (Just inst, _) -> Left ("the instance " <> inst.irName <> " is gone from the backend: there are no file changes left to keep; discard restarts from " <> lastGoodText)
                    (Nothing, _) -> Left ("the sandbox has no instance: there are no file changes since " <> lastGoodText <> " to keep")
                , ceStartsFrom = "a snapshot of the current instance, taken now"
                , ceKeeps = ["every file of the instance, with the changes made since " <> lastGoodText, "every snapshot: none is deleted"]
                , ceLoses = [processes]
                }
        discard =
            ChoiceEffect
                { ceAvailable = Right ()
                , ceStartsFrom = lastGoodText
                , ceKeeps = ["the files as they were in " <> lastGoodText, "every snapshot: none is deleted"]
                , ceLoses =
                    [ "every file change made in the instance since " <> lastGoodText
                    | hasInstance
                    ]
                        <> [ "the snapshots the backend no longer has (" <> Text.intercalate ", " (missing <> rowless) <> "): their files were already gone"
                           | not (null (missing <> rowless))
                           ]
                        <> [processes | hasInstance]
                }
    pure (RecoveryPlan owner r istatus good (rowless <> missing) keep discard)
  where
    describe :: SnapshotRow -> Text
    describe s =
        "snapshot "
            <> s.snapId
            <> ( if s.snapTurnCount >= 0
                    then " (taken after turn " <> Text.pack (show s.snapTurnCount) <> ")"
                    else " (taken at " <> snapshotReasonText s.snapReason <> ")"
               )
    dedupe :: (SnapshotRow -> Text) -> [SnapshotRow] -> [SnapshotRow]
    dedupe f = go Set.empty
      where
        go :: Set.Set Text -> [SnapshotRow] -> [SnapshotRow]
        go _ [] = []
        go seen (x : xs)
            | Set.member (f x) seen = go seen xs
            | otherwise = x : go (Set.insert (f x) seen) xs
    firstExisting :: [SnapshotRow] -> IO ([Text], Maybe SnapshotRow)
    firstExisting = go []
      where
        go :: [Text] -> [SnapshotRow] -> IO ([Text], Maybe SnapshotRow)
        go acc [] = pure (reverse acc, Nothing)
        go acc (s : rest) = do
            there <- b.sbSnapshotExists (SnapshotRef s.snapBackend s.snapHost s.snapRef)
            if there then pure (reverse acc, Just s) else go (s.snapId : acc) rest

{- | Recover a session's sandbox (@POST /v1/sessions/:id/sandbox/recover@),
as the operator chose, then start it again. Waits for a reconciliation in
progress ('smReconcileLock') and holds the sandbox's lock. Never drops a
snapshot: 'RecoverKeep' adds one, and keeps the instance when the snapshot
fails; 'RecoverDiscard' removes the instance only. Emits
@sandbox.recovered@ with the choice. The caller makes sure no run uses the
sandbox.
-}
recoverSandbox :: SandboxManager -> SessionId -> RecoverChoice -> Int -> IO (Either SandboxError RecoveryOutcome)
recoverSandbox mgr0 sid choice turnCount =
    ownerOf mgr0 sid >>= \case
        Nothing -> pure (Left (SandboxFailed "recover" "this session has no sandbox"))
        Just (owner, _) -> withMVar mgr0.smReconcileLock $ \() -> withSandboxLock mgr0 owner (pure . Left) $ \mgr ->
            mgr.smStore.sstGet owner >>= \case
                Nothing -> pure (Left (SandboxFailed "recover" "this session has no sandbox"))
                Just r -> withLocalRecord mgr r $ \b -> do
                    plan <- planFor mgr b owner r
                    case choice of
                        RecoverKeep -> case (plan.rpKeep.ceAvailable, r.recInstance) of
                            (Right (), Just inst) -> do
                                stopServersIn mgr owner
                                procs <- stopProcessesIn mgr owner "sandbox recovered"
                                takeSnapshot mgr b owner r inst ReasonRecover (Just "recover: keep") turnCount (pure (Right ())) >>= \case
                                    -- the instance is left as it is
                                    Left e -> failedRecovery r e
                                    Right row -> do
                                        let r' = r{recState = SbSnapshotted, recInstance = Nothing, recSnapshot = Just row.snapId, recDetail = Nothing, recLastRunEnded = Nothing, recStoppedProcesses = r.recStoppedProcesses <> procs}
                                        removeSaved mgr b owner inst r'
                                        restart mgr b owner r r' (Just row.snapId) row.snapId $
                                            "[sandbox recovered by an operator, keeping file changes: it was restarted from a snapshot of its instance taken now. Files are as they were. "
                                                <> processesLine (r.recStoppedProcesses <> procs)
                                                <> "]"
                            (Left why, _) -> failedRecovery r (SandboxFailed "recover" why)
                            (Right (), Nothing) -> failedRecovery r (SandboxFailed "recover" "the sandbox has no instance")
                        RecoverDiscard -> do
                            stopServersIn mgr owner
                            procs <- stopProcessesIn mgr owner "sandbox recovered"
                            forM_ r.recInstance $ \i -> Metering.endFirst mgr.smMetering owner r (b.sbStop i)
                            removed <- maybe (pure (Right ())) (removeInstance mgr b) r.recInstance
                            let done = case removed of
                                    -- another server's: it is kept, and no longer this session's
                                    Left SandboxNotOurs{} -> Right ()
                                    other -> other
                            case done of
                                Left e -> failedRecovery r e
                                Right () -> do
                                    for_ r.recInstance $ \inst -> atomically $ modifyTVar' mgr.smBwrapChecked (Set.delete inst.irName)
                                    let good = plan.rpLastGood
                                        r' =
                                            r
                                                { recState = if isJust good then SbSnapshotted else SbNone
                                                , recInstance = Nothing
                                                , recSnapshot = (.snapId) <$> good
                                                , recDetail = Nothing
                                                , recLastRunEnded = Nothing
                                                , recStoppedProcesses = r.recStoppedProcesses <> procs
                                                }
                                        from = maybe "image" (.snapId) good
                                        whence = case good of
                                            Just s -> "the snapshot taken after turn " <> Text.pack (show s.snapTurnCount) <> ". Every file change made since that snapshot is gone."
                                            Nothing -> "the image " <> r.recSpec.specImage <> ", with no snapshot to restore. Every file change made in the sandbox is gone."
                                    mgr.smStore.sstPut owner r'
                                    restart mgr b owner r r' Nothing from $
                                        "[sandbox recovered by an operator, discarding recent file changes: it was restarted from "
                                            <> whence
                                            <> " "
                                            <> processesLine (r.recStoppedProcesses <> procs)
                                            <> "]"
  where
    failedRecovery :: SandboxRecord -> SandboxError -> IO (Either SandboxError RecoveryOutcome)
    failedRecovery r e = do
        emitEv mgr0 sid "failed" r.recHost ["step" .= ("recover" :: Text), "choice" .= choice, "detail" .= sandboxErrorText e]
        pure (Left e)

    restart :: SandboxManager -> SandboxBackend -> SessionId -> SandboxRecord -> SandboxRecord -> Maybe Text -> Text -> Text -> IO (Either SandboxError RecoveryOutcome)
    restart mgr b owner r r' taken from line = do
        started <- startLocked mgr b owner r'
        cur <- fromMaybe r' <$> mgr.smStore.sstGet owner
        -- the next run tells the model what the recovery did (§6.3)
        let cur' = case started of
                Left e -> cur{recState = if cur.recState == SbRunning then SbRunning else SbFailed, recDetail = Just (sandboxErrorText e), recLostSince = Just line}
                Right _ -> cur{recLostSince = Just line}
        mgr.smStore.sstPut owner cur'
        emitEv
            mgr
            owner
            "recovered"
            r.recHost
            [ "choice" .= choice
            , "previous_state" .= r.recState
            , "previous_error" .= r.recDetail
            , "snapshot_taken" .= taken
            , "started_from" .= (from :: Text)
            , "started" .= either (const False) (const True) started
            , "detail" .= either (Just . sandboxErrorText) (const Nothing) started
            ]
        pure $
            Right
                RecoveryOutcome
                    { roChoice = choice
                    , roOwner = owner
                    , roPreviousState = r.recState
                    , roPreviousDetail = r.recDetail
                    , roSnapshotTaken = taken
                    , roStartedFrom = from
                    , roStarted = either (Left . sandboxErrorText) Right started
                    , roRecord = cur'
                    }

-------------------------------------------------------------------------------
-- Tools
-------------------------------------------------------------------------------

{- | The hook the tool calls of this session get (§9): when the session has
a sandbox, ensure its instance runs, then wrap the command. It reads the
record at each call, so a session whose record is written after its agent
was built is covered.
-}
hookFor :: SandboxManager -> IO Int -> SessionId -> SessionSandboxHook
hookFor mgr turnCount sid =
    SessionSandboxHook
        { sshActive = isJust <$> ownerOf mgr sid
        , sshStatus = fmap Aeson.toJSON <$> sandboxStatus mgr sid
        , sshSnapshot = \label -> do
            n <- turnCount
            either (Left . sandboxErrorText) (Right . Aeson.toJSON) <$> snapshotNow mgr sid ReasonManual label n
        , sshWrap = \l -> withInstance (\workdir ctxVars b inst -> insideLaunch b inst workdir ctxVars l)
        , sshExec = \req -> withInstance (\workdir ctxVars b inst -> b.sbExec inst req{erEnv = ctxVars <> req.erEnv, erWorkdir = maybe (Just workdir) Just req.erWorkdir})
        , sshReadFile = \path ->
            ownerOf mgr sid >>= \case
                Nothing -> pure (Left "this session has no sandbox")
                Just (_, r) ->
                    ensureRunning mgr sid >>= \case
                        Left e -> pure (Left (sandboxErrorText e))
                        Right inst -> case mgr.smHosts.shBackend inst.irHost of
                            Nothing -> pure (Left (sandboxErrorText (SandboxElsewhere inst.irHost)))
                            Just b ->
                                either (Left . SandboxFiles.fileErrorText) Right
                                    <$> SandboxFiles.readSandboxFile (b.sbExec inst) r.recSpec.specWorkdir mgr.smConfig.scFileMaxBytes path
        }
  where
    withInstance :: (FilePath -> [(String, String)] -> SandboxBackend -> InstanceRef -> Launch) -> IO (Either Text Launch)
    withInstance k =
        ownerOf mgr sid >>= \case
            Nothing -> pure (Left "this session has no sandbox")
            Just (_, r) -> do
                hostEnv <- getEnvironment
                let workdir = r.recSpec.specWorkdir
                    ctxVars = [("AGENT_SANDBOX", "1"), ("AGENT_SANDBOX_WORKDIR", workdir)]
                ensureRunning mgr sid >>= \case
                    Left e -> pure (Left (sandboxErrorText e))
                    Right inst -> case mgr.smHosts.shBackend inst.irHost of
                        Nothing -> pure (Left (sandboxErrorText (SandboxElsewhere inst.irHost)))
                        -- the backend's own command runs with the host's environment
                        Just b -> pure (Right (k workdir ctxVars b inst){launchEnv = hostEnv})

-- | Why 'withRunningInstance' did not run its action.
data InstanceAccess
    = -- | The session has no sandbox.
      NoSandbox
    | -- | Its instance is not running; the sandbox's state.
      NotRunning SandboxState
    | AccessFailed SandboxError

{- | Run an action against the running instance a session uses (its own, or
its @share@ owner's), with the workdir and the backend's exec builder,
under the sandbox's lock, so that an idle step never stops the instance
under it. It never starts an instance: a person reading files is not a run,
and a stopped or snapshotted sandbox stays as it is ('NotRunning').
-}
withRunningInstance :: SandboxManager -> SessionId -> (FilePath -> (ExecRequest -> Launch) -> IO a) -> IO (Either InstanceAccess a)
withRunningInstance mgr sid act =
    ownerOf mgr sid >>= \case
        Nothing -> pure (Left NoSandbox)
        Just (owner, _) -> withSandboxLock mgr owner (pure . Left . AccessFailed) $ \held -> do
            held.smStore.sstGet owner >>= \case
                Nothing -> pure (Left NoSandbox)
                Just r -> case sandboxPlacement mgr.smHosts r of
                    Here -> case (r.recState, r.recInstance, localBackend mgr) of
                        (SbRunning, Just inst, Right b) -> Right <$> act r.recSpec.specWorkdir (b.sbExec inst)
                        (_, _, Left e) -> pure (Left (AccessFailed e))
                        (st, _, _) -> pure (Left (NotRunning st))
                    Elsewhere h -> pure (Left (AccessFailed (SandboxElsewhere h)))
                    Movable _ -> pure (Left (AccessFailed (SandboxElsewhere r.recHost)))

{- | A host 'Launch' as one that runs inside an instance. All of the launch's
variables are passed, so it must hold only those the call sets, not the
host's own (its @PATH@ or @HOME@ mean nothing inside). They go through the
exec, never the create, and win over the given context variables.
-}
insideLaunch :: SandboxBackend -> InstanceRef -> FilePath -> [(String, String)] -> Launch -> Launch
insideLaunch b inst workdir ctxVars (Launch cmd args env cwd) =
    b.sbExec
        inst
        ExecRequest
            { erArgv = cmd : args
            , erEnv = setVariables ctxVars env
            , erWorkdir = Just (fromMaybe workdir cwd)
            , erUser = Nothing
            , erInteractive = True
            }

-------------------------------------------------------------------------------
-- Reading
-------------------------------------------------------------------------------

-- | What @GET /v1/sessions/:id/sandbox@ serves.
data SandboxStatus = SandboxStatus
    { stRecord :: SandboxRecord
    , stOwner :: SessionId
    , stSnapshots :: [SnapshotRow]
    , stDiskBytes :: Integer
    , stLimits :: SandboxLimits
    }

instance Aeson.ToJSON SandboxStatus where
    toJSON s =
        Aeson.object
            [ "record" .= redactRecord s.stRecord
            , "owner_session_id" .= s.stOwner
            , "snapshots" .= s.stSnapshots
            , "disk_bytes" .= s.stDiskBytes
            , "limits" .= s.stLimits
            ]

sandboxStatus :: SandboxManager -> SessionId -> IO (Maybe SandboxStatus)
sandboxStatus mgr sid =
    mgr.smStore.sstGet sid >>= \case
        Nothing -> pure Nothing
        Just r -> do
            (owner, orec) <- fromMaybe (sid, r) <$> ownerOf mgr sid
            rows <- mgr.smStore.sstSnapshots
            let mine = [s | s <- rows, s.snapSession == sid || (isJust r.recSharedFrom && s.snapSession == owner)]
                shown = if isJust r.recSharedFrom then orec{recSharedFrom = Just owner} else r
            pure (Just (SandboxStatus shown owner mine (sum (mapMaybe (.snapSizeBytes) mine)) (sandboxLimits mgr.smConfig r.recSpec)))
