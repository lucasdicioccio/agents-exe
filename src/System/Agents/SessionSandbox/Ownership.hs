{-# LANGUAGE LambdaCase #-}

{- | Whose a container or a snapshot is (@todos/session-sandbox.md@ §8).

Several servers may use one machine's podman, each with a store (a database)
of its own, and nothing about the machine tells their containers apart. So
what a store makes carries the store's id as a label ('StoreIdentity'), its
name is noted in the store before it is made ('sstMade'), and 'guarded' lets
nothing start, stop, commit or remove a container or a snapshot that is not
provably this store's:

* one with this store's label is;
* one with the label of an earlier version (@default@, or none), which every
  store shared, is when this store has a record of it;
* any other is not, and is left as it is.

Every backend a 'System.Agents.SessionSandbox.Manager.SandboxManager' uses is
guarded, so no step of a session can go around this.
-}
module System.Agents.SessionSandbox.Ownership (
    Owner (..),
    Verdict (..),
    instanceVerdict,
    snapshotVerdict,
    isLegacyStore,
    guarded,
    instanceKey,
    snapshotKey,

    -- * What is left as it is
    KeptSandboxes (..),
    keptCommands,
) where

import Control.Concurrent.STM
import Control.Exception (bracket_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)

import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Podman (labelStore)
import System.Agents.SessionSandbox.Store

-- | The store on whose behalf a backend is used.
data Owner = Owner
    { owId :: Text
    , owStore :: SandboxStore
    , owMaking :: TVar (Set.Set Text)
    -- ^ The names this process is making right now.
    , owKept :: TVar (KeptSandboxes -> IO ())
    -- ^ Told of each removal that was refused.
    }

-- | Containers and snapshots that were left as they are, and why.
data KeptSandboxes = KeptSandboxes
    { ksContainers :: [Text]
    , ksSnapshots :: [Text]
    , ksWhy :: Text
    , ksPerhapsNobodys :: Bool
    -- ^ Not known to be another server's: a person may want to remove them.
    }
    deriving (Show, Eq)

-- | How a person removes them, once sure that nobody needs them; none for what is another server's.
keptCommands :: KeptSandboxes -> [Text]
keptCommands k
  | not k.ksPerhapsNobodys = []
  | otherwise =
    [Text.unwords ("podman rm -f" : k.ksContainers) | not (null k.ksContainers)]
        <> [Text.unwords ("podman rmi" : k.ksSnapshots) | not (null k.ksSnapshots)]

data Verdict
    = Ours
    | -- | The backend has no such thing.
      NotThere
    | -- | Why.
      NotOurs Text
    | -- | The backend did not say; the thing may exist.
      CannotTell Text
    deriving (Show, Eq)

-- | The name an instance is noted under ('sstMade').
instanceKey :: Text -> Text
instanceKey = ("instance:" <>)

-- | The name a snapshot is noted under, from its full reference or without the backend's prefix.
snapshotKey :: Text -> Text
snapshotKey = ("snapshot:" <>) . Text.takeWhileEnd (/= '/')

{- | The store labels of earlier versions, which every server of a machine
used: they say nothing of whose a thing is.
-}
isLegacyStore :: Maybe Text -> Bool
isLegacyStore = maybe True (`elem` ["default", "agents-exe-run"])

instanceVerdict :: Owner -> SandboxBackend -> InstanceRef -> IO Verdict
instanceVerdict ow b ref = b.sbInstanceLabels ref >>= judge ow b (instanceKey ref.irName) recorded
  where
    recorded = do
        recs <- ow.owStore.sstList
        pure (or [i.irName == ref.irName | (_, r) <- recs, Just i <- [r.recInstance]])

snapshotVerdict :: Owner -> SandboxBackend -> SnapshotRef -> IO Verdict
snapshotVerdict ow b ref = b.sbSnapshotLabels ref >>= judge ow b (snapshotKey ref.snName) recorded
  where
    recorded = any ((== ref.snName) . (.snapRef)) <$> ow.owStore.sstSnapshots

judge :: Owner -> SandboxBackend -> Text -> IO Bool -> LabelsFound -> IO Verdict
judge ow b key recorded = \case
    LabelsGone -> pure NotThere
    LabelsUnknown why -> pure (CannotTell why)
    LabelsFound l
        | Just h <- l.ilHost, h /= hostIdText b.sbHost -> pure (NotOurs ("it was made under the host id " <> h))
        | l.ilStore == Just ow.owId -> pure Ours
        | isLegacyStore l.ilStore -> do
            known <- (||) <$> recorded <*> (Map.member key <$> ow.owStore.sstMadeNames)
            pure (if known then Ours else NotOurs "it was made by an earlier version, and this server's database does not know it")
        | otherwise -> pure (NotOurs "it was made by another server, or by the one whose database this one's is a copy of")

{- | A backend that acts for this store only: it labels and notes what it
makes, and refuses ('SandboxNotOurs') to change what is not provably the
store's.
-}
guarded :: Owner -> SandboxBackend -> SandboxBackend
guarded ow b =
    b
        { sbCreate = \name spec labels from ->
            making (instanceKey name) (b.sbInstanceLabels (InstanceRef b.sbName b.sbHost name)) $
                b.sbCreate name spec ((labelStore, ow.owId) : labels) from
        , sbSnapshot = \ref kind name labels ->
            ifOurs (instanceVerdict ow b ref) ref.irName $
                -- a snapshot's full reference is the backend's: when it was
                -- not taken, there is nothing to look for
                making (snapshotKey name) (pure LabelsGone) $
                    b.sbSnapshot ref kind name ((labelStore, ow.owId) : labels)
        , sbPinSnapshot = \ref name ->
            ifOurs (snapshotVerdict ow b ref) ref.snName $
                making (snapshotKey name) (pure LabelsGone) $
                    b.sbPinSnapshot ref name
        , sbStart = \ref -> ifOurs (instanceVerdict ow b ref) ref.irName (b.sbStart ref)
        , sbStop = \ref -> ifOurs (instanceVerdict ow b ref) ref.irName (b.sbStop ref)
        , sbRemove = removingInstance b.sbRemove
        , sbRemoveStopped = removingInstance b.sbRemoveStopped
        , sbDropSnapshot = \ref ->
            removing (snapshotVerdict ow b ref) ref.snName (snapshotKey ref.snName) (\why -> KeptSandboxes [] [ref.snName] why False) (b.sbDropSnapshot ref)
        }
  where
    removingInstance :: (InstanceRef -> IO (Either SandboxError ())) -> InstanceRef -> IO (Either SandboxError ())
    removingInstance remove ref =
        removing (instanceVerdict ow b ref) ref.irName (instanceKey ref.irName) (\why -> KeptSandboxes [ref.irName] [] why False) (remove ref)

    -- Noted before, so that what a crash leaves behind is known as this
    -- store's, and again after: it may have taken long (a pull, a big commit),
    -- and only what was made a while ago can be an orphan.
    making :: Text -> IO LabelsFound -> IO (Either SandboxError a) -> IO (Either SandboxError a)
    making key look act = bracket_ (busy Set.insert) (busy Set.delete) $ do
        note
        act >>= \case
            Right x -> Right x <$ note
            Left e -> do
                left <- look
                case left of
                    LabelsGone -> ow.owStore.sstForget key
                    _ -> pure ()
                pure (Left e)
      where
        note = getCurrentTime >>= ow.owStore.sstMade key
        busy f = atomically $ modifyTVar' ow.owMaking (f key)

    -- A thing that is not there: the backend's own error says so.
    ifOurs :: IO Verdict -> Text -> IO (Either SandboxError a) -> IO (Either SandboxError a)
    ifOurs verdict name act =
        verdict >>= \case
            NotOurs why -> pure (Left (SandboxNotOurs name why))
            CannotTell why -> pure (Left (SandboxFailed "labels" why))
            _ -> act

    removing :: IO Verdict -> Text -> Text -> (Text -> KeptSandboxes) -> IO (Either SandboxError ()) -> IO (Either SandboxError ())
    removing verdict name key kept act =
        verdict >>= \case
            NotThere -> Right () <$ ow.owStore.sstForget key
            Ours ->
                act >>= \case
                    Right () -> Right () <$ ow.owStore.sstForget key
                    -- noted, so that a sweep tries again once no record names it
                    Left e -> Left e <$ (getCurrentTime >>= ow.owStore.sstMade key)
            CannotTell why -> pure (Left (SandboxFailed "labels" why))
            NotOurs why -> do
                tell <- readTVarIO ow.owKept
                tell (kept why)
                pure (Left (SandboxNotOurs name why))
