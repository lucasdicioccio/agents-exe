{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Where a session's sandbox record and its snapshots are kept
(@todos/session-sandbox.md@ §7), on SQLite here and on Postgres in
"System.Agents.Postgres".

The record is kept in a table of its own, @session_sandboxes@, one row per
session, rather than in a column of @sessions@: its transitions (an idle
stop, a snapshot, a reconciliation) happen outside the session's runs, and a
row of its own never races the session's versioned writes. The runner joins
it into the session it serves.
-}
module System.Agents.SessionSandbox.Store (
    SandboxState (..),
    sandboxStateText,
    SandboxRecord (..),
    SandboxOrigin (..),
    SnapshotRow (..),
    SnapshotReason (..),
    snapshotReasonText,
    SandboxStore (..),
    SandboxUse (..),
    SandboxClaims (..),
    Claimed (..),
    ClaimState (..),
    StoreIdentity (..),
    newStoreId,
    mkSqliteSandboxStore,
    mkMemorySandboxStore,
    mkMemorySandboxStoreAs,
    initializeSandboxSchema,
    encodeRecord,
    decodeRecord,
    redactRecord,
    changeMeter,
) where

import Control.Monad (forM_)
import Control.Exception (IOException, SomeException, bracket, try)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import Database.SQLite.Simple (Connection, Only (..), execute, execute_, query, query_, withImmediateTransaction, (:.) (..))
import Database.SQLite.Simple.QQ (sql)
import qualified Database.SQLite3 as Direct
import System.Directory (canonicalizePath, doesPathExist)
import qualified System.Posix.Files as Posix

import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Meter (Meter, decodeMeter, encodeMeter)
import System.Agents.SessionSandbox.Spec
import System.Agents.SessionStore (Migration (..), runMigrations)

-- | The sandbox's own state, next to the session's status (§2).
data SandboxState
    = -- | The session has a spec and nothing was started yet.
      SbNone
    | -- | The instance is up.
      SbRunning
    | -- | The instance exists and is not running; its disk is kept.
      SbStopped
    | -- | No instance; the newest snapshot is what a restore starts from.
      SbSnapshotted
    | -- | The record says running or stopped and the backend does not know the instance.
      SbLost
    | -- | A start, a restore or a snapshot failed.
      SbFailed
    deriving (Show, Eq, Ord)

sandboxStateText :: SandboxState -> Text
sandboxStateText = \case
    SbNone -> "none"
    SbRunning -> "running"
    SbStopped -> "stopped"
    SbSnapshotted -> "snapshotted"
    SbLost -> "lost"
    SbFailed -> "failed"

instance ToJSON SandboxState where
    toJSON = Aeson.String . sandboxStateText

instance FromJSON SandboxState where
    parseJSON = Aeson.withText "SandboxState" $ \case
        "none" -> pure SbNone
        "running" -> pure SbRunning
        "stopped" -> pure SbStopped
        "snapshotted" -> pure SbSnapshotted
        "lost" -> pure SbLost
        "failed" -> pure SbFailed
        other -> fail ("unknown sandbox state " <> show other)

-- | A session's sandbox record (§2, §7).
data SandboxRecord = SandboxRecord
    { recBackend :: Text
    , recState :: SandboxState
    , recDetail :: Maybe Text
    -- ^ For 'SbFailed': which step, and the backend's message.
    , recSpec :: SandboxSpec
    -- ^ Copied at creation: a changed agent file applies to new sessions.
    , recInstance :: Maybe InstanceRef
    , recHost :: SandboxHostId
    , recSnapshot :: Maybe Text
    -- ^ The id of the newest snapshot ('SnapshotRow').
    , recSharedFrom :: Maybe SessionId
    -- ^ A @share@ helper: the session that owns the instance.
    , recBwrap :: Bool
    -- ^ Whether an agent of the session has a tool confined by bwrap inside (§9.1).
    , recLastRunEnded :: Maybe UTCTime
    -- ^ When the idle timer was last armed.
    , recLostSince :: Maybe Text
    {- ^ Set when a run will start on an instance that is not the one the
    previous run ended on; the next run tells the model (§6.3) and clears it.
    -}
    , recStoppedProcesses :: [Text]
    {- ^ The service processes (@tool id@) the last stop or snapshot took
    with it, final with @stopped: sandbox ...@; named by the next restore
    line (§6.3), then cleared.
    -}
    , recOrigin :: Maybe SandboxOrigin
    -- ^ The earlier session whose files this one started from, when its creation named one.
    , recStoppedAs :: Maybe Text
    {- ^ For a stopped instance: a snapshot taken since it stopped, which has
    all of its files. Nothing is gained by taking another one.
    -}
    }
    deriving (Show, Eq)

{- | Which session's files a new session started from (@sandbox_from@ on
@POST \/v1\/sessions@). That session may be gone since.
-}
data SandboxOrigin = SandboxOrigin
    { orSession :: SessionId
    , orSnapshot :: Text
    , orTakenAt :: UTCTime
    -- ^ The files are as they were then.
    , orTurnCount :: Maybe Int
    -- ^ The turns that session had then, when known.
    , orChangesLost :: Bool
    -- ^ Its container was gone, with what it changed after the snapshot.
    , orNotice :: Maybe Text
    -- ^ What the model is to be told, until it was.
    }
    deriving (Show, Eq)

instance ToJSON SandboxOrigin where
    toJSON o =
        Aeson.object $
            [ "session_id" .= o.orSession
            , "snapshot" .= o.orSnapshot
            , "taken_at" .= o.orTakenAt
            , "turn_count" .= o.orTurnCount
            , "changes_lost" .= o.orChangesLost
            ]
                <> ["notice" .= n | Just n <- [o.orNotice]]

instance FromJSON SandboxOrigin where
    parseJSON = Aeson.withObject "SandboxOrigin" $ \o ->
        SandboxOrigin
            <$> o .: "session_id"
            <*> o .: "snapshot"
            <*> o .: "taken_at"
            <*> o .:? "turn_count"
            <*> o .: "changes_lost"
            <*> o .:? "notice"

instance ToJSON SandboxRecord where
    toJSON r =
        Aeson.object $
            [ "backend" .= r.recBackend
            , "state" .= r.recState
            , "detail" .= r.recDetail
            , "spec" .= r.recSpec
            , "instance" .= r.recInstance
            , "host" .= r.recHost
            , "snapshot" .= r.recSnapshot
            , "sharedFrom" .= r.recSharedFrom
            , "bwrap" .= r.recBwrap
            , "lastRunEnded" .= r.recLastRunEnded
            , "notice" .= r.recLostSince
            , "stoppedProcesses" .= r.recStoppedProcesses
            ]
                -- only when set, as in the records of earlier versions
                <> ["startedFrom" .= o | Just o <- [r.recOrigin]]
                <> ["stoppedAs" .= s | Just s <- [r.recStoppedAs]]

instance FromJSON SandboxRecord where
    parseJSON = Aeson.withObject "SandboxRecord" $ \o ->
        SandboxRecord
            <$> o .: "backend"
            <*> o .: "state"
            <*> o .:? "detail"
            <*> o .: "spec"
            <*> o .:? "instance"
            <*> o .: "host"
            <*> o .:? "snapshot"
            <*> o .:? "sharedFrom"
            <*> (maybe False id <$> o .:? "bwrap")
            <*> o .:? "lastRunEnded"
            <*> o .:? "notice"
            <*> (maybe [] id <$> o .:? "stoppedProcesses")
            <*> o .:? "startedFrom"
            <*> o .:? "stoppedAs"

{- | The record as a client sees it: without the spec's mounts, which are
host paths (§7).
-}
redactRecord :: SandboxRecord -> Aeson.Value
redactRecord r = toJSON r{recSpec = r.recSpec{specMounts = []}}

encodeRecord :: SandboxRecord -> Text
encodeRecord = TextEnc.decodeUtf8 . LBS.toStrict . Aeson.encode

decodeRecord :: Text -> Maybe SandboxRecord
decodeRecord = Aeson.decodeStrict' . TextEnc.encodeUtf8

-- | Why a snapshot was taken (§7).
data SnapshotReason
    = ReasonIdle
    | ReasonContinue
    | ReasonFork
    | ReasonHelperFork
    | ReasonShutdown
    | ReasonManual
    | -- | An operator's recovery that kept the instance's files (§8, recovery).
      ReasonRecover
    deriving (Show, Eq, Ord)

snapshotReasonText :: SnapshotReason -> Text
snapshotReasonText = \case
    ReasonIdle -> "idle"
    ReasonContinue -> "continue"
    ReasonFork -> "fork"
    ReasonHelperFork -> "helper-fork"
    ReasonShutdown -> "shutdown"
    ReasonManual -> "manual"
    ReasonRecover -> "recover"

instance ToJSON SnapshotReason where
    toJSON = Aeson.String . snapshotReasonText

instance FromJSON SnapshotReason where
    parseJSON = Aeson.withText "SnapshotReason" $ \case
        "idle" -> pure ReasonIdle
        "continue" -> pure ReasonContinue
        "fork" -> pure ReasonFork
        "helper-fork" -> pure ReasonHelperFork
        "shutdown" -> pure ReasonShutdown
        "manual" -> pure ReasonManual
        "recover" -> pure ReasonRecover
        other -> fail ("unknown snapshot reason " <> show other)

-- | One row of @sandbox_snapshots@ (§7).
data SnapshotRow = SnapshotRow
    { snapId :: Text
    , snapSession :: SessionId
    -- ^ The owner at the time.
    , snapBackend :: Text
    , snapHost :: SandboxHostId
    , snapStore :: Text
    , snapLocation :: Text
    , snapKind :: SnapshotKind
    , snapRef :: Text
    -- ^ The backend's opaque name.
    , snapParent :: Maybe Text
    , snapTurnCount :: Int
    , snapReason :: SnapshotReason
    , snapLabel :: Maybe Text
    , snapCreatedAt :: UTCTime
    , snapSizeBytes :: Maybe Integer
    }
    deriving (Show, Eq)

instance ToJSON SnapshotRow where
    toJSON s =
        Aeson.object
            [ "id" .= s.snapId
            , "session_id" .= s.snapSession
            , "backend" .= s.snapBackend
            , "host" .= s.snapHost
            , "store" .= s.snapStore
            , "location" .= s.snapLocation
            , "kind" .= s.snapKind
            , "ref" .= s.snapRef
            , "parent" .= s.snapParent
            , "turn_count" .= s.snapTurnCount
            , "reason" .= s.snapReason
            , "label" .= s.snapLabel
            , "created_at" .= s.snapCreatedAt
            , "size_bytes" .= s.snapSizeBytes
            ]

instance FromJSON SnapshotRow where
    parseJSON = Aeson.withObject "SnapshotRow" $ \o ->
        SnapshotRow
            <$> o .: "id"
            <*> o .: "session_id"
            <*> o .: "backend"
            <*> o .: "host"
            <*> o .: "store"
            <*> o .: "location"
            <*> o .: "kind"
            <*> o .: "ref"
            <*> o .:? "parent"
            <*> o .: "turn_count"
            <*> o .: "reason"
            <*> o .:? "label"
            <*> o .: "created_at"
            <*> o .:? "size_bytes"

-- | Durable storage of records and snapshot rows.
data SandboxStore = SandboxStore
    { sstGet :: SessionId -> IO (Maybe SandboxRecord)
    , sstPut :: SessionId -> SandboxRecord -> IO ()
    , sstDelete :: SessionId -> IO ()
    , sstList :: IO [(SessionId, SandboxRecord)]
    , sstSessions :: IO (Set.Set SessionId)
    -- ^ Every session with a record, one that this version cannot read included ('sstList' has none of those).
    , sstPutSnapshot :: SnapshotRow -> IO ()
    , sstSnapshots :: IO [SnapshotRow]
    -- ^ Every row, oldest first.
    , sstDeleteSnapshot :: Text -> IO ()
    , sstIdentity :: StoreIdentity
    , sstMade :: Text -> UTCTime -> IO ()
    {- ^ Note that this store is making, or made, an instance or a snapshot of
    this name ("System.Agents.SessionSandbox.Ownership"). Again: the new time.
    -}
    , sstMadeNames :: IO (Map.Map Text UTCTime)
    -- ^ What was noted and not forgotten since.
    , sstForget :: Text -> IO ()
    -- ^ It exists no more.
    , sstUse :: Text -> NominalDiffTime -> [SessionId] -> IO ()
    {- ^ Note that this server (by its name) uses the sandboxes of these
    owners, for the given time from now. Again: for longer. A note that
    expired is kept for a day ('useExpired').
    -}
    , sstUnuse :: Text -> [SessionId] -> IO ()
    -- ^ This server uses no sandbox but those of these owners.
    , sstUses :: SessionId -> IO [SandboxUse]
    -- ^ The servers noted as using this owner's sandbox, the expired ones included.
    , sstMeter :: SessionId -> (Maybe Meter -> Maybe Meter) -> IO (Maybe Meter)
    {- ^ Change the meter of a session's sandbox in one step, and return it as
    it is then. The function may be asked again, when another server was
    faster. It outlives the record: 'sstDelete' leaves it. One that this
    version cannot read stays as it is, and is 'Nothing' here.
    -}
    , sstMeters :: IO [(SessionId, Meter)]
    , sstClaims :: Maybe SandboxClaims
    -- ^ How the servers of this store take turns with a sandbox; 'Nothing' when only one can be on it (SQLite, memory).
    }

{- | The right to change a sandbox, held by one server at a time. It lasts for
the given time from when it was taken or renewed, by the store's clock, so a
server that dies loses it. The 'Text' is a token of the one who takes it, new
each time. No transaction or lock of the database is held meanwhile.
-}
data SandboxClaims = SandboxClaims
    { scTake :: SessionId -> Text -> NominalDiffTime -> IO Claimed
    , scRenew :: SessionId -> Text -> NominalDiffTime -> IO Bool
    -- ^ 'False' when it is not this token's any more. One that expired and that nobody took is.
    , scDrop :: SessionId -> Text -> IO ()
    , scLook :: SessionId -> IO ClaimState
    , scPut :: SessionId -> Text -> Maybe SandboxRecord -> SandboxRecord -> IO Bool
    {- ^ Replace the owner's record, in one step with the checks that the claim
    is still this token's and that the record is the given one, as last read
    (a server of an earlier version writes it without a claim). 'False', and
    nothing written, otherwise.
    -}
    }

data Claimed
    = Claimed
    | -- | From one who did not give it back: it died, and may have left a step half done.
      ClaimedAfter
    | NotClaimed
    deriving (Show, Eq)

data ClaimState
    = ClaimFree
    | ClaimHeld
    | -- | It expired, and was not given back.
      ClaimLeft
    deriving (Show, Eq)

{- | A server uses a sandbox for something that outlives its runs: a service
process, a background call. The server renews the note; one that died does not.
-}
data SandboxUse = SandboxUse
    { useServer :: Text
    , useUntil :: UTCTime
    , useExpired :: Bool
    -- ^ By the store's clock, which all its servers share.
    }
    deriving (Show, Eq)

-- | How long a note of use is kept after it expired.
useKept :: NominalDiffTime
useKept = 86400

{- | Which store this is. The id is made once, kept in the database, and
written as a label on every container and snapshot: two databases never have
the same one, unless one is a copy the other could not tell from itself.
-}
data StoreIdentity = StoreIdentity
    { siId :: Text
    , siPlace :: Text
    -- ^ Where the store is, by which a copy is told from the original; empty in memory.
    , siCopyOf :: Maybe Text
    -- ^ This opening found the store to be a copy, and gave it an id of its own: the original's id.
    }
    deriving (Show, Eq)

newStoreId :: IO Text
newStoreId = ("store-" <>) . UUID.toText <$> UUIDv4.nextRandom

-- | In memory, for tests and hosts without a database.
mkMemorySandboxStore :: IO SandboxStore
mkMemorySandboxStore = newStoreId >>= \i -> mkMemorySandboxStoreAs (StoreIdentity i "" Nothing)

-- | 'mkMemorySandboxStore' for a store that already has an identity.
mkMemorySandboxStoreAs :: StoreIdentity -> IO SandboxStore
mkMemorySandboxStoreAs identity = do
    made <- newTVarIO Map.empty
    recs <- newTVarIO Map.empty
    snaps <- newTVarIO Map.empty
    uses <- newTVarIO (Map.empty :: Map.Map (SessionId, Text) UTCTime)
    meters <- newTVarIO Map.empty
    pure
        SandboxStore
            { sstGet = \sid -> Map.lookup sid <$> readTVarIO recs
            , sstPut = \sid r -> atomically $ modifyTVar' recs (Map.insert sid r)
            , sstDelete = \sid -> atomically $ do
                modifyTVar' recs (Map.delete sid)
                modifyTVar' uses (Map.filterWithKey (\(s, _) _ -> s /= sid))
            , sstList = Map.toList <$> readTVarIO recs
            , sstSessions = Map.keysSet <$> readTVarIO recs
            , sstPutSnapshot = \row -> atomically $ modifyTVar' snaps (Map.insert row.snapId row)
            , sstSnapshots = sortOn (.snapCreatedAt) . Map.elems <$> readTVarIO snaps
            , sstDeleteSnapshot = \i -> atomically $ modifyTVar' snaps (Map.delete i)
            , sstIdentity = identity
            , sstMade = \n t -> atomically $ modifyTVar' made (Map.insert n t)
            , sstMadeNames = readTVarIO made
            , sstForget = \n -> atomically $ modifyTVar' made (Map.delete n)
            , sstUse = \server ttl owners -> do
                now <- getCurrentTime
                let fresh = Map.fromList [((s, server), addUTCTime ttl now) | s <- owners]
                atomically $ modifyTVar' uses (Map.union fresh . Map.filter (> addUTCTime (negate useKept) now))
            , sstUnuse = \server owners -> atomically $ modifyTVar' uses (Map.filterWithKey (\(s, by) _ -> by /= server || s `elem` owners))
            , sstUses = \sid -> do
                now <- getCurrentTime
                noted <- readTVarIO uses
                pure [SandboxUse by t (t < now) | ((s, by), t) <- Map.toList noted, s == sid]
            , sstMeter = \sid f -> atomically $ do
                modifyTVar' meters (Map.alter f sid)
                Map.lookup sid <$> readTVar meters
            , sstMeters = Map.toList <$> readTVarIO meters
            , sstClaims = Nothing
            }

initializeSandboxSchema :: Connection -> IO ()
initializeSandboxSchema conn =
    runMigrations
        conn
        "session_sandboxes"
        [ Migration 1 $ \c -> do
            execute_
                c
                [sql| CREATE TABLE IF NOT EXISTS session_sandboxes (
                    session_id TEXT PRIMARY KEY,
                    record TEXT NOT NULL,
                    updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
                ) |]
            execute_
                c
                [sql| CREATE TABLE IF NOT EXISTS sandbox_snapshots (
                    id TEXT PRIMARY KEY,
                    session_id TEXT NOT NULL,
                    backend TEXT NOT NULL,
                    host TEXT NOT NULL,
                    store TEXT NOT NULL,
                    location TEXT NOT NULL,
                    kind TEXT NOT NULL,
                    ref TEXT NOT NULL,
                    parent TEXT,
                    turn_count INTEGER NOT NULL,
                    reason TEXT NOT NULL,
                    label TEXT,
                    created_at TIMESTAMP NOT NULL,
                    size_bytes INTEGER
                ) |]
            execute_ c [sql| CREATE INDEX IF NOT EXISTS idx_sandbox_snapshots_session ON sandbox_snapshots(session_id) |]
        , -- the store's identity, and what it made ('StoreIdentity', 'sstMade')
          Migration 2 $ \c -> do
            execute_
                c
                [sql| CREATE TABLE IF NOT EXISTS sandbox_store (
                    one INTEGER PRIMARY KEY CHECK (one = 1),
                    id TEXT NOT NULL,
                    path TEXT NOT NULL,
                    inode TEXT NOT NULL
                ) |]
            execute_
                c
                [sql| CREATE TABLE IF NOT EXISTS sandbox_made (
                    name TEXT PRIMARY KEY,
                    made_at TIMESTAMP NOT NULL
                ) |]
        , -- which servers use a sandbox outside their runs ('sstUse')
          Migration 3 $ \c ->
            execute_
                c
                [sql| CREATE TABLE IF NOT EXISTS sandbox_uses (
                    session_id TEXT NOT NULL,
                    server TEXT NOT NULL,
                    used_until TIMESTAMP NOT NULL,
                    PRIMARY KEY (session_id, server)
                ) |]
        , -- what the containers cost, not yet reported to a budget ('sstMeter')
          Migration 4 $ \c ->
            execute_ c [sql| CREATE TABLE IF NOT EXISTS sandbox_meters (session_id TEXT PRIMARY KEY, meter TEXT NOT NULL) |]
        ]

{- | The identity a SQLite database keeps, made at the first opening.

A copy of the file would have the same one, and two servers would take each
other's containers for their own. So the row says where the file was: the
same path (a backup restored in place included) or the same inode (a file
that was renamed) is the same store. At another path, the store is the same
one, moved, if the file is gone from the old path; if it is still there, or
that cannot be told, this one is a copy: it gets an id of its own and forgets
what the original made.
-}
sqliteIdentity :: Connection -> IO StoreIdentity
sqliteIdentity conn = do
    files <- query_ conn "PRAGMA database_list" :: IO [(Int, Text, Maybe Text)]
    path <- case [f | (_, "main", Just f) <- files, not (Text.null f)] of
        (f : _) -> Text.pack <$> canonicalizePath (Text.unpack f)
        [] -> pure ""
    inode <- inodeOf path
    fresh <- newStoreId
    known <- stored
    -- as nearly always: then nothing is written, nor waited for
    if [(p, n) | (_, p, n) <- known] == [(path, inode)] then pure (StoreIdentity (mconcat [i | (i, _, _) <- known]) path Nothing) else withImmediateTransaction conn $ do
        rows <- stored
        let keep i copied = do
                execute conn "INSERT OR REPLACE INTO sandbox_store (one, id, path, inode) VALUES (1, ?, ?, ?)" (i, path, inode)
                pure (StoreIdentity i path copied)
        case listToMaybe rows of
            Nothing -> keep fresh Nothing
            Just (i, path0, inode0)
                | path0 == path && inode0 == inode -> pure (StoreIdentity i path Nothing)
                | path0 == path || (inode0 == inode && not (Text.null inode)) -> keep i Nothing
                | otherwise ->
                    stillAt inode (Text.unpack path0) i >>= \case
                        False -> keep i Nothing
                        True -> do
                            execute_ conn "DELETE FROM sandbox_made"
                            keep fresh (Just i)
  where
    stored = query_ conn "SELECT id, path, inode FROM sandbox_store" :: IO [(Text, Text, Text)]

    inodeOf :: Text -> IO Text
    inodeOf "" = pure ""
    inodeOf p =
        either (\(_ :: IOException) -> "") (\s -> Text.pack (show (Posix.deviceID s) <> ":" <> show (Posix.fileID s)))
            <$> try (Posix.getFileStatus (Text.unpack p))

    -- Whether the store of this id is at this path: yes when a file is there
    -- that cannot be read.
    stillAt :: Text -> FilePath -> Text -> IO Bool
    stillAt mine p i =
        elsewhere mine p >>= \case
            False -> pure False
            True ->
                either (\(_ :: SomeException) -> True) id
                    <$> try
                        ( bracket (Direct.open2 (Text.pack p) [Direct.SQLOpenReadOnly] Direct.SQLVFSDefault) Direct.close $ \db -> do
                            tables <- column db "SELECT name FROM sqlite_master WHERE name = 'sandbox_store'"
                            if null tables then pure False else (i `elem`) <$> column db "SELECT id FROM sandbox_store"
                        )

    -- A file there, other than the one just opened (by a symbolic link).
    elsewhere :: Text -> FilePath -> IO Bool
    elsewhere mine p = (&&) <$> doesPathExist p <*> ((/= mine) <$> inodeOf (Text.pack p))

    column :: Direct.Database -> Text -> IO [Text]
    column db q = bracket (Direct.prepare db q) Direct.finalize $ \st ->
        Direct.step st >>= \case
            Direct.Row -> (: []) <$> Direct.columnText st 0
            Direct.Done -> pure []

{- | 'sstMeter' for a database: read the stored text, and write the new one if
the old is still there, as often as it takes.
-}
changeMeter :: IO (Maybe Text) -> (Maybe Text -> Maybe Text -> IO Bool) -> (Maybe Meter -> Maybe Meter) -> IO (Maybe Meter)
changeMeter readText swap f = go
  where
    go =
        readText >>= \stored -> case (stored, stored >>= decodeMeter) of
            (Just _, Nothing) -> pure Nothing
            (_, old)
                | new == old -> pure old
                | otherwise -> swap stored (encodeMeter <$> new) >>= \done -> if done then pure new else go
              where
                new = f old

mkSqliteSandboxStore :: Connection -> IO SandboxStore
mkSqliteSandboxStore conn = do
    initializeSandboxSchema conn
    identity <- sqliteIdentity conn
    pure
        SandboxStore
            { sstGet = \sid -> do
                rows <- query conn [sql| SELECT record FROM session_sandboxes WHERE session_id = ? |] (Only (sidText sid))
                pure $ case rows of
                    (Only t : _) -> decodeRecord t
                    [] -> Nothing
            , sstPut = \sid r ->
                execute
                    conn
                    [sql| INSERT INTO session_sandboxes (session_id, record, updated_at) VALUES (?, ?, CURRENT_TIMESTAMP)
                          ON CONFLICT(session_id) DO UPDATE SET record = excluded.record, updated_at = excluded.updated_at |]
                    (sidText sid, encodeRecord r)
            , sstDelete = \sid -> do
                execute conn [sql| DELETE FROM session_sandboxes WHERE session_id = ? |] (Only (sidText sid))
                execute conn [sql| DELETE FROM sandbox_uses WHERE session_id = ? |] (Only (sidText sid))
            , sstList = do
                rows <- query_ conn [sql| SELECT session_id, record FROM session_sandboxes |] :: IO [(Text, Text)]
                pure [(SessionId u, r) | (s, t) <- rows, Just u <- [UUID.fromText s], Just r <- [decodeRecord t]]
            , sstSessions = do
                rows <- query_ conn [sql| SELECT session_id FROM session_sandboxes |] :: IO [Only Text]
                pure (Set.fromList [SessionId u | Only s <- rows, Just u <- [UUID.fromText s]])
            , sstPutSnapshot = \s ->
                execute
                    conn
                    [sql| INSERT OR REPLACE INTO sandbox_snapshots
                          (id, session_id, backend, host, store, location, kind, ref, parent, turn_count, reason, label, created_at, size_bytes)
                          VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) |]
                    ( (s.snapId, sidText s.snapSession, s.snapBackend, hostIdText s.snapHost, s.snapStore, s.snapLocation, snapshotKindText s.snapKind)
                        :. (s.snapRef, s.snapParent, s.snapTurnCount, snapshotReasonText s.snapReason, s.snapLabel, s.snapCreatedAt, s.snapSizeBytes)
                    )
            , sstSnapshots = do
                rows <-
                    query_
                        conn
                        [sql| SELECT id, session_id, backend, host, store, location, kind, ref, parent, turn_count, reason, label, created_at, size_bytes
                              FROM sandbox_snapshots ORDER BY created_at |]
                pure (mapMaybe decodeSnapshotRow rows)
            , sstDeleteSnapshot = \i -> execute conn [sql| DELETE FROM sandbox_snapshots WHERE id = ? |] (Only i)
            , sstIdentity = identity
            , sstMade = \n t -> execute conn [sql| INSERT OR REPLACE INTO sandbox_made (name, made_at) VALUES (?, ?) |] (n, t)
            , sstMadeNames = Map.fromList <$> query_ conn [sql| SELECT name, made_at FROM sandbox_made |]
            , sstForget = \n -> execute conn [sql| DELETE FROM sandbox_made WHERE name = ? |] (Only n)
            , sstUse = \server ttl owners -> do
                now <- getCurrentTime
                forM_ owners $ \s ->
                    execute conn [sql| INSERT OR REPLACE INTO sandbox_uses (session_id, server, used_until) VALUES (?, ?, ?) |] (sidText s, server, addUTCTime ttl now)
                execute conn [sql| DELETE FROM sandbox_uses WHERE used_until < ? |] (Only (addUTCTime (negate useKept) now))
            , sstUnuse = \server owners -> do
                noted <- query conn [sql| SELECT session_id FROM sandbox_uses WHERE server = ? |] (Only server) :: IO [Only Text]
                forM_ [s | Only s <- noted, s `notElem` map sidText owners] $ \s ->
                    execute conn [sql| DELETE FROM sandbox_uses WHERE session_id = ? AND server = ? |] (s, server)
            , sstUses = \sid -> do
                now <- getCurrentTime
                rows <- query conn [sql| SELECT server, used_until FROM sandbox_uses WHERE session_id = ? ORDER BY server |] (Only (sidText sid))
                pure [SandboxUse by t (t < now) | (by, t) <- rows]
            , sstMeter = \sid f ->
                changeMeter
                    (listToMaybe . map fromOnly <$> query conn [sql| SELECT meter FROM sandbox_meters WHERE session_id = ? |] (Only (sidText sid)))
                    ( \old new -> do
                        done <- case (old, new) of
                            (Nothing, Just t) -> query conn [sql| INSERT INTO sandbox_meters (session_id, meter) VALUES (?, ?) ON CONFLICT(session_id) DO NOTHING RETURNING session_id |] (sidText sid, t)
                            (Just o, Just t) -> query conn [sql| UPDATE sandbox_meters SET meter = ? WHERE session_id = ? AND meter = ? RETURNING session_id |] (t, sidText sid, o)
                            (Just o, Nothing) -> query conn [sql| DELETE FROM sandbox_meters WHERE session_id = ? AND meter = ? RETURNING session_id |] (sidText sid, o)
                            (Nothing, Nothing) -> pure [Only (sidText sid)]
                        pure (not (null (done :: [Only Text])))
                    )
                    f
            , sstMeters = do
                rows <- query_ conn [sql| SELECT session_id, meter FROM sandbox_meters |] :: IO [(Text, Text)]
                pure [(SessionId u, m) | (s, t) <- rows, Just u <- [UUID.fromText s], Just m <- [decodeMeter t]]
            , sstClaims = Nothing
            }
  where
    sidText (SessionId u) = UUID.toText u
    decodeSnapshotRow ((i, s, b, h, st, loc, k) :. (ref, parent, tc, reason, label, created, size)) = do
        u <- UUID.fromText s
        kind <- Aeson.decodeStrict' (TextEnc.encodeUtf8 ("\"" <> k <> "\""))
        rsn <- Aeson.decodeStrict' (TextEnc.encodeUtf8 ("\"" <> reason <> "\""))
        pure (SnapshotRow i (SessionId u) b (SandboxHostId h) st loc kind ref parent tc rsn label created size)
