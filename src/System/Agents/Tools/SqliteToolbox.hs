{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module System.Agents.Tools.SqliteToolbox where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (SomeException, try)
import Control.Monad (filterM, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import Data.Scientific (Scientific, fromFloatDigits, scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Database.SQLite3 as Direct
import Prod.Tracer (Tracer (..), runTracer)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getModificationTime, listDirectory, removeDirectory, removeFile)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import Text.Read (readMaybe)

import System.Agents.Tools.Arguments (Arg, ArgType (..), optional, required)
import System.Agents.Base (
    SqliteRetention (..),
    SqliteSharing (..),
    SqliteToolboxDescription (..),
    SqliteVersionHandle (..),
    SqliteVersioningConfig (..),
    keepAllSnapshots,
 )
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext (..))

-- Types
data Trace
    = ConnectionOpenedTrace FilePath
    | QueryStartedTrace Text
    | -- | The retention policy deleted this many snapshots after a write
      SnapshotsPrunedTrace Int
    | -- | Applying the retention policy failed (the write itself succeeded)
      SnapshotPruneFailedTrace Text
    deriving (Show)

data SqlOperation = Select | Insert | Update | Delete | Create | Drop | Alter | Other
    deriving (Show, Eq)

data SqliteQueryInput = SqliteQueryInput
    { inputSql :: Text
    , inputRestoreFrom :: Maybe SqliteVersionHandle
    }
    deriving (Show)

instance FromJSON SqliteQueryInput where
    parseJSON = Aeson.withObject "SqliteQueryInput" $ \v ->
        SqliteQueryInput <$> v .: "sql" <*> v .:? "restore_from"

data PromoteInput = PromoteInput
    { promoteRestoreFrom :: Maybe SqliteVersionHandle
    }
    deriving (Show)

instance FromJSON PromoteInput where
    parseJSON = Aeson.withObject "PromoteInput" $ \v ->
        PromoteInput <$> v .:? "restore_from"

data PromoteResult = PromoteResult
    { promotedFrom :: FilePath
    , promotedTo   :: FilePath
    }
    deriving (Show)

instance ToJSON PromoteResult where
    toJSON r = Aeson.object
        [ "promoted_from" .= promotedFrom r
        , "promoted_to"   .= promotedTo r
        ]

-- | Input of the versions tool.
data ListVersionsInput = ListVersionsInput
    { listAllSessions :: Bool
    -- ^ List snapshots of every session, not only the calling one
    , listLimit :: Maybe Int
    -- ^ Keep at most this many (most recent first); 'defaultListLimit' when absent
    }
    deriving (Show)

instance FromJSON ListVersionsInput where
    parseJSON = Aeson.withObject "ListVersionsInput" $ \v ->
        ListVersionsInput
            <$> (v .:? "all_sessions" Aeson..!= False)
            <*> v .:? "limit"

defaultListLimit :: Int
defaultListLimit = 20

-- | One snapshot found on disk.
data VersionEntry = VersionEntry
    { versionHandle :: SqliteVersionHandle
    -- ^ Handle to pass as @restore_from@; its timestamp is the file's modification time
    , versionIsHead :: Bool
    -- ^ The snapshot is the current head of the caller's sharing scope
    }
    deriving (Show)

instance ToJSON VersionEntry where
    toJSON e =
        Aeson.object
            [ "versionHandle" .= versionHandle e
            , "is_head" .= versionIsHead e
            ]

data ListVersionsResult = ListVersionsResult
    { listedVersions :: [VersionEntry]
    , listedTotal :: Int
    -- ^ Number of snapshots found before the limit was applied
    }
    deriving (Show)

instance ToJSON ListVersionsResult where
    toJSON r =
        Aeson.object
            [ "versions" .= listedVersions r
            , "total" .= listedTotal r
            ]

data QueryResult = QueryResult
    { resultColumns :: [Text]
    , resultRows :: [[Aeson.Value]]
    , resultRowCount :: Int
    , resultExecutionTime :: NominalDiffTime
    , resultVersionHandle :: Maybe SqliteVersionHandle
    }
    deriving (Show)

instance ToJSON QueryResult where
    toJSON result =
        Aeson.object $
            [ "columns" .= resultColumns result
            , "rows" .= resultRows result
            , "rowCount" .= resultRowCount result
            , "executionTime" .= resultExecutionTime result
            ]
                ++ ["versionHandle" .= h | Just h <- [resultVersionHandle result]]

data QueryError = SqlError Text | ConnectionError Text | RestoreError Text
    deriving (Show, Eq)

-- | The error as the caller of the tool (a model, a Lua script) reads it.
queryErrorText :: QueryError -> Text
queryErrorText err = case err of
    SqlError msg -> msg
    ConnectionError msg -> "could not open the database: " <> msg
    RestoreError msg -> "could not go back to that version: " <> msg

-- | The arguments of the query, promote and versions tools.
queryArguments, promoteArguments, versionsArguments :: [Arg]
queryArguments = [required "sql" TextArg, optional "restore_from" (ObjectOf AnyValue)]
promoteArguments = [optional "restore_from" (ObjectOf AnyValue)]
versionsArguments = [optional "all_sessions" BoolArg, optional "limit" (WholeNumber Nothing)]

-- | Key identifying the current head within a sharing scope.
data HeadKey
    = GlobalHead
    | ConversationHead !SessionId
    | TurnHead !SessionId !TurnId
    deriving (Eq, Ord)

data Toolbox = Toolbox
    { toolboxName :: Text
    , toolboxDescription :: Text
    , toolboxConfig :: SqliteToolboxDescription
    , toolboxLock :: MVar ()
    , toolboxWriteCounter :: TVar Int
    , toolboxDirectDb :: Maybe Direct.Database
    -- ^ Persistent connection for ReadOnly/ReadWrite modes; Nothing for Versioned
    , toolboxVersionedHeads :: TVar (Map HeadKey FilePath)
    -- ^ Current head path per sharing scope for SqliteVersioned; empty for other modes
    }

data ToolDescription = ToolDescription
    { toolDescriptionName :: Text
    , toolDescriptionDescription :: Text
    , toolDescriptionToolboxName :: Text
    }
    deriving (Show)

-- Path resolution
getDefaultStorageRoot :: IO FilePath
getDefaultStorageRoot = do
    mXdgData <- lookupEnv "XDG_DATA_HOME"
    case mXdgData of
        Just xdg -> pure $ xdg </> "agents" </> "sqlite-versions"
        Nothing -> do
            mHome <- lookupEnv "HOME"
            case mHome of
                Just home -> pure $ home </> ".local" </> "share" </> "agents" </> "sqlite-versions"
                Nothing -> pure "/tmp/agents-sqlite-versions"

getStorageRoot :: SqliteVersioningConfig -> IO FilePath
getStorageRoot (SqliteReadOnly _)  = fail "Cannot get storage root for non-versioned toolbox"
getStorageRoot (SqliteReadWrite _) = fail "Cannot get storage root for non-versioned toolbox"
getStorageRoot (SqliteVersioned _ mRoot _ _) = case mRoot of
    Just path -> pure path
    Nothing   -> getDefaultStorageRoot

sessionIdToPath :: SessionId -> String
sessionIdToPath (SessionId uuid) = map (\c -> if c == '-' then '_' else c) (show uuid)

turnIdToPath :: TurnId -> String
turnIdToPath (TurnId uuid) = map (\c -> if c == '-' then '_' else c) (show uuid)

-- | Unique path for snapshot N produced by a specific session/turn.
buildSnapshotPath :: FilePath -> SessionId -> TurnId -> Int -> Text -> FilePath
buildSnapshotPath root session turn idx name =
    root
        </> sessionIdToPath session
        </> turnIdToPath turn
        </> ("snap-" ++ show idx)
        </> (Text.unpack name ++ ".sqlite")

-- | HeadKey for a given sharing scope.
sharingToHeadKey :: SqliteSharing -> SessionId -> TurnId -> Maybe HeadKey
sharingToHeadKey SharingGlobal       _       _    = Just GlobalHead
sharingToHeadKey SharingConversation session _    = Just (ConversationHead session)
sharingToHeadKey SharingTurn         session turn = Just (TurnHead session turn)
sharingToHeadKey SharingToolCall     _       _    = Nothing

resolveVersionPath :: SqliteVersioningConfig -> Text -> SqliteVersionHandle -> IO (Either QueryError FilePath)
resolveVersionPath config expectedName handle =
    if vhToolboxName handle /= expectedName
        then pure $ Left $ RestoreError "Version handle toolbox name mismatch"
        else do
            root <- getStorageRoot config
            case (parseUuidText (vhSessionId handle), parseUuidText (vhTurnId handle)) of
                (Just sessionUuid, Just turnUuid) -> do
                    let path = buildSnapshotPath root (SessionId sessionUuid) (TurnId turnUuid) (vhToolCallIndex handle) (vhToolboxName handle)
                    exists <- doesFileExist path
                    if exists
                        then pure $ Right path
                        else pure $ Left $ RestoreError $ "Version not found: " <> Text.pack path
                _ -> pure $ Left $ RestoreError "Invalid UUID in version handle"
  where
    parseUuidText txt = UUID.fromText (Text.pack (map (\c -> if c == '_' then '-' else c) (Text.unpack txt)))

copyFileIfExists :: FilePath -> FilePath -> IO ()
copyFileIfExists src dst = do
    exists <- doesFileExist src
    when exists $ copyFile src dst
copyDatabaseWithWAL :: FilePath -> FilePath -> IO ()
copyDatabaseWithWAL src dst = do
    createDirectoryIfMissing True (takeDirectory dst)
    copyFile src dst
    copyFileIfExists (src ++ "-wal") (dst ++ "-wal")
    copyFileIfExists (src ++ "-shm") (dst ++ "-shm")

-- Query classification
classifyQuery :: Text -> SqlOperation
classifyQuery query =
    let stripped = Text.dropWhile (`elem` [' ', '\t', '\n', '\r']) query
        firstWord = Text.toUpper $ Text.takeWhile (`elem` (['A' .. 'Z'] ++ ['a' .. 'z'])) stripped
     in case firstWord of
            "SELECT" -> Select
            "INSERT" -> Insert
            "UPDATE" -> Update
            "DELETE" -> Delete
            "CREATE" -> Create
            "DROP" -> Drop
            "ALTER" -> Alter
            "WITH" -> Select
            _ -> Other

isWriteOperation :: SqlOperation -> Bool
isWriteOperation Select = False
isWriteOperation _ = True

openDirectDb :: Tracer IO Trace -> FilePath -> IO Direct.Database
openDirectDb tracer path = do
    runTracer tracer (ConnectionOpenedTrace path)
    db <- Direct.open (Text.pack path)
    Direct.exec db "PRAGMA journal_mode = WAL"
    Direct.exec db "PRAGMA foreign_keys = ON"
    Direct.exec db "PRAGMA busy_timeout = 5000"
    pure db

-- Initialization
initializeToolbox :: Tracer IO Trace -> SqliteToolboxDescription -> IO (Either String Toolbox)
initializeToolbox tracer desc = do
    lock    <- newMVar ()
    counter <- newTVarIO 0
    heads   <- newTVarIO Map.empty
    mDbResult <- case sqliteToolboxVersioning desc of
        SqliteReadOnly path -> do
            r <- try @SomeException $ openDirectDb tracer path
            pure $ case r of
                Left e   -> Left $ "Failed to open read-only database: " ++ show e
                Right db -> Right (Just db)
        SqliteReadWrite path -> do
            r <- try @SomeException $ openDirectDb tracer path
            pure $ case r of
                Left e   -> Left $ "Failed to open read-write database: " ++ show e
                Right db -> Right (Just db)
        SqliteVersioned _ _ basePath _ -> do
            exists <- doesFileExist basePath
            unless exists $ do
                db <- Direct.open (Text.pack basePath)
                Direct.close db
            pure $ Right Nothing
    case mDbResult of
        Left err -> pure $ Left err
        Right mDb ->
            pure $
                Right $
                    Toolbox
                        { toolboxName          = sqliteToolboxName desc
                        , toolboxDescription   = sqliteToolboxDescription desc
                        , toolboxConfig        = desc
                        , toolboxLock          = lock
                        , toolboxWriteCounter  = counter
                        , toolboxDirectDb      = mDb
                        , toolboxVersionedHeads = heads
                        }

-- Query execution
executeQuery :: Tracer IO Trace -> Toolbox -> ToolExecutionContext -> SqliteQueryInput -> IO (Either QueryError QueryResult)
executeQuery tracer toolbox ctx input =
    withMVar (toolboxLock toolbox) $ \() -> do
        case sqliteToolboxVersioning (toolboxConfig toolbox) of
            SqliteReadOnly  _ -> executeDirectQuery tracer toolbox False input
            SqliteReadWrite _ -> executeDirectQuery tracer toolbox True  input
            SqliteVersioned sharing _ basePath _ -> executeVersionedQuery tracer toolbox ctx sharing basePath input

executeDirectQuery :: Tracer IO Trace -> Toolbox -> Bool -> SqliteQueryInput -> IO (Either QueryError QueryResult)
executeDirectQuery tracer toolbox allowWrites input = do
    let op = classifyQuery (inputSql input)
    if not allowWrites && isWriteOperation op
        then pure $ Left $ SqlError ("this database is read-only: only a statement that starts with SELECT or WITH runs, so no PRAGMA and no comment before it. " <> schemaHint)
        else case toolboxDirectDb toolbox of
            Nothing -> pure $ Left $ ConnectionError "No persistent connection for direct-access toolbox"
            Just db -> do
                runTracer tracer (QueryStartedTrace (inputSql input))
                startTime <- getCurrentTime
                result <- try @SomeException $ executeWithDb db (inputSql input) startTime
                pure $ case result of
                    Left e  -> Left $ SqlError $ Text.pack $ show e
                    Right r -> Right r

executeVersionedQuery :: Tracer IO Trace -> Toolbox -> ToolExecutionContext -> SqliteSharing -> FilePath -> SqliteQueryInput -> IO (Either QueryError QueryResult)
executeVersionedQuery tracer toolbox ctx sharing basePath input = do
    runTracer tracer (QueryStartedTrace (inputSql input))
    startTime <- getCurrentTime

    let config  = sqliteToolboxVersioning (toolboxConfig toolbox)
    let headKey = sharingToHeadKey sharing (ctxSessionId ctx) (ctxTurnId ctx)

    -- Resolve source: restore_from > current head > basePath.
    -- An unresolvable restore_from handle is an error, never a silent
    -- fallback to another database.
    resolved <- resolveSourcePath toolbox config headKey basePath (inputRestoreFrom input)
    case resolved of
        Left err -> pure (Left err)
        Right sourcePath -> executeVersionedOnSource tracer toolbox ctx config headKey sourcePath input startTime

-- | Pick the database a versioned call reads from: the snapshot named by
-- restore_from when given (failing if it cannot be resolved), else the
-- current head for the sharing scope, else the base database.
resolveSourcePath :: Toolbox -> SqliteVersioningConfig -> Maybe HeadKey -> FilePath -> Maybe SqliteVersionHandle -> IO (Either QueryError FilePath)
resolveSourcePath toolbox config headKey basePath restoreFrom =
    case restoreFrom of
        Just handle -> resolveVersionPath config (toolboxName toolbox) handle
        Nothing -> case headKey of
            Nothing  -> pure (Right basePath)
            Just key -> Right . Map.findWithDefault basePath key <$> readTVarIO (toolboxVersionedHeads toolbox)

executeVersionedOnSource :: Tracer IO Trace -> Toolbox -> ToolExecutionContext -> SqliteVersioningConfig -> Maybe HeadKey -> FilePath -> SqliteQueryInput -> UTCTime -> IO (Either QueryError QueryResult)
executeVersionedOnSource tracer toolbox ctx config headKey sourcePath input startTime = do
    let operation = classifyQuery (inputSql input)

    if isWriteOperation operation
        then do
            -- Allocate a unique snapshot index
            callIdx <- atomically $ do
                idx <- readTVar (toolboxWriteCounter toolbox)
                modifyTVar' (toolboxWriteCounter toolbox) (+ 1)
                pure idx

            root <- getStorageRoot config
            let snapshotPath = buildSnapshotPath root (ctxSessionId ctx) (ctxTurnId ctx) callIdx (toolboxName toolbox)

            -- Copy source → snapshot, run write on snapshot
            copyDatabaseWithWAL sourcePath snapshotPath
            result <- executeOnPath tracer snapshotPath (inputSql input) startTime

            -- Advance head for this sharing scope
            case headKey of
                Nothing  -> pure ()
                Just key -> atomically $ modifyTVar' (toolboxVersionedHeads toolbox) (Map.insert key snapshotPath)

            -- Apply the retention policy; a failure here does not fail the write
            let retention = case config of
                    SqliteVersioned _ _ _ r -> r
                    _ -> keepAllSnapshots
            unless (retention == keepAllSnapshots) $ do
                heads <- Map.elems <$> readTVarIO (toolboxVersionedHeads toolbox)
                now <- getCurrentTime
                pruned <- try @SomeException $ pruneSnapshots retention root (toolboxName toolbox) now (snapshotPath : heads)
                runTracer tracer $ case pruned of
                    Left e -> SnapshotPruneFailedTrace (Text.pack (show e))
                    Right paths -> SnapshotsPrunedTrace (length paths)

            -- Build version handle so the LLM can reference this snapshot
            timestamp <- formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime
            let handle = SqliteVersionHandle
                    { vhSessionId      = Text.pack $ sessionIdToPath (ctxSessionId ctx)
                    , vhTurnId         = Text.pack $ turnIdToPath (ctxTurnId ctx)
                    , vhToolCallIndex  = callIdx
                    , vhToolboxName    = toolboxName toolbox
                    , vhTimestamp      = Text.pack timestamp
                    }

            pure $ case result of
                Left err -> Left err
                Right r  -> Right $ r{resultVersionHandle = Just handle}
        else do
            -- Read: run on current source, no snapshot, no head update
            executeOnPath tracer sourcePath (inputSql input) startTime

executeWithDb :: Direct.Database -> Text -> UTCTime -> IO QueryResult
executeWithDb db query startTime = do
    stmt <- Direct.prepare db query
    colCount <- Direct.columnCount stmt
    columnNames <-
        mapM
            ( \i -> do
                mName <- Direct.columnName stmt i
                pure $ maybe (Text.pack $ "column_" ++ show i) id mName
            )
            [0 .. fromIntegral colCount - 1]
    rows <- collectRows stmt colCount
    Direct.finalize stmt
    endTime <- getCurrentTime
    let execTime = diffUTCTime endTime startTime
    pure $
        QueryResult
            { resultColumns = columnNames
            , resultRows = rows
            , resultRowCount = length rows
            , resultExecutionTime = execTime
            , resultVersionHandle = Nothing
            }
  where
    collectRows stmt colCount = do
        stepResult <- Direct.step stmt
        case stepResult of
            Direct.Row -> do
                row <- mapM (\i -> sqlColumnToJson stmt (fromIntegral i)) [0 .. colCount - 1]
                rest <- collectRows stmt colCount
                pure (row : rest)
            Direct.Done -> pure []

executeOnPath :: Tracer IO Trace -> FilePath -> Text -> UTCTime -> IO (Either QueryError QueryResult)
executeOnPath tracer path query startTime = do
    result <- try @SomeException $ do
        db <- openDirectDb tracer path
        r <- executeWithDb db query startTime
        Direct.close db
        pure r
    pure $ case result of
        Left e  -> Left $ SqlError $ Text.pack $ show e
        Right r -> Right r

sqlColumnToJson :: Direct.Statement -> Direct.ColumnIndex -> IO Aeson.Value
sqlColumnToJson stmt colIdx = do
    colType <- Direct.columnType stmt colIdx
    case colType of
        Direct.IntegerColumn -> do
            val <- Direct.columnInt64 stmt colIdx
            pure $ Aeson.Number (fromIntegral val)
        Direct.FloatColumn -> do
            val <- Direct.columnDouble stmt colIdx
            pure $ Aeson.Number (realToScientific val)
        Direct.TextColumn -> do
            val <- Direct.columnText stmt colIdx
            pure $ Aeson.String val
        Direct.BlobColumn -> do
            val <- Direct.columnBlob stmt colIdx
            pure $ Aeson.String (TextEnc.decodeUtf8 val)
        Direct.NullColumn -> pure Aeson.Null

{- | The number a REAL is written as: the shortest digits that read back as the
same double (@2.35@, not its whole binary expansion).

JSON has no infinity: an infinite REAL is written as @1.0e9999@ (or
@-1.0e9999@), too large for a double, so that it reads back as infinity. There
is no case for NaN, which SQLite stores as NULL. Negative zero becomes @0@.
-}
realToScientific :: Double -> Scientific
realToScientific val
    | isInfinite val = scientific (if val > 0 then 1 else -1) 9999
    | otherwise = fromFloatDigits val

-- | Promote a snapshot (or the current head) to basePath, making it the new baseline.
promoteSnapshot :: Toolbox -> ToolExecutionContext -> PromoteInput -> IO (Either QueryError PromoteResult)
promoteSnapshot toolbox ctx input =
    withMVar (toolboxLock toolbox) $ \() ->
        case sqliteToolboxVersioning (toolboxConfig toolbox) of
            SqliteReadOnly  _ -> pure $ Left $ SqlError "Cannot promote a read-only toolbox"
            SqliteReadWrite _ -> pure $ Left $ SqlError "Cannot promote a read-write toolbox (writes go directly to the file)"
            SqliteVersioned sharing _ basePath _ -> do
                let config  = sqliteToolboxVersioning (toolboxConfig toolbox)
                let headKey = sharingToHeadKey sharing (ctxSessionId ctx) (ctxTurnId ctx)
                resolved <- resolveSourcePath toolbox config headKey basePath (promoteRestoreFrom input)
                case resolved of
                    Left err -> pure (Left err)
                    Right sourcePath -> do
                        result <- try @SomeException $ copyDatabaseWithWAL sourcePath basePath
                        pure $ case result of
                            Left e  -> Left $ SqlError $ Text.pack $ show e
                            Right _ -> Right $ PromoteResult { promotedFrom = sourcePath, promotedTo = basePath }

{- | List the snapshots of a versioned toolbox, most recent first.

Reads the snapshot directory rather than the in-memory heads, so snapshots
written before a restart are listed too. Without 'listAllSessions', only
the calling session's snapshots are listed.
-}
listVersions :: Toolbox -> ToolExecutionContext -> ListVersionsInput -> IO (Either QueryError ListVersionsResult)
listVersions toolbox ctx input =
    case sqliteToolboxVersioning (toolboxConfig toolbox) of
        SqliteReadOnly _ -> pure $ Left $ SqlError "Cannot list versions of a read-only toolbox"
        SqliteReadWrite _ -> pure $ Left $ SqlError "Cannot list versions of a read-write toolbox (it keeps no snapshots)"
        config@(SqliteVersioned sharing _ _ _) -> do
            root <- getStorageRoot config
            let sessionFilter
                    | listAllSessions input = Nothing
                    | otherwise = Just (ctxSessionId ctx)
            result <- try @SomeException $ scanSnapshots root (toolboxName toolbox) sessionFilter
            case result of
                Left e -> pure $ Left $ SqlError $ Text.pack $ show e
                Right found -> do
                    mHead <- case sharingToHeadKey sharing (ctxSessionId ctx) (ctxTurnId ctx) of
                        Nothing -> pure Nothing
                        Just key -> Map.lookup key <$> readTVarIO (toolboxVersionedHeads toolbox)
                    let limit = max 0 (maybe defaultListLimit id (listLimit input))
                        entries =
                            [ VersionEntry{versionHandle = h, versionIsHead = Just path == mHead}
                            | (h, path) <- found
                            ]
                    pure $ Right ListVersionsResult{listedVersions = take limit entries, listedTotal = length entries}

{- | Find the snapshots of toolbox @name@ under @root@ (laid out as
'buildSnapshotPath' writes them), most recent first, with their paths.
-}
scanSnapshots :: FilePath -> Text -> Maybe SessionId -> IO [(SqliteVersionHandle, FilePath)]
scanSnapshots root name sessionFilter = do
    ordered <- scanSnapshotsTimed root name sessionFilter
    pure
        [ (h{vhTimestamp = Text.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" t)}, p)
        | (t, h, p) <- ordered
        ]

-- | Like 'scanSnapshots', with each snapshot's modification time (handles have an empty timestamp).
scanSnapshotsTimed :: FilePath -> Text -> Maybe SessionId -> IO [(UTCTime, SqliteVersionHandle, FilePath)]
scanSnapshotsTimed root name sessionFilter = do
    sessions <- case sessionFilter of
        Just sid -> pure [sessionIdToPath sid]
        Nothing -> subdirs root
    found <- concat <$> mapM scanSession sessions
    pure $ sortBy (comparing (\(t, h, _) -> (Down t, Down (vhToolCallIndex h)))) found
  where
    fileName = Text.unpack name ++ ".sqlite"

    subdirs dir = do
        exists <- doesDirectoryExist dir
        if not exists
            then pure []
            else listDirectory dir >>= filterM (doesDirectoryExist . (dir </>))

    scanSession session = do
        turns <- subdirs (root </> session)
        concat <$> mapM (scanTurn session) turns

    scanTurn session turn = do
        let turnDir = root </> session </> turn
        snaps <- subdirs turnDir
        concat <$> mapM (scanSnap session turn turnDir) snaps

    scanSnap session turn turnDir snap =
        case snapIndex snap of
            Nothing -> pure []
            Just idx -> do
                let path = turnDir </> snap </> fileName
                exists <- doesFileExist path
                if not exists
                    then pure []
                    else do
                        mtime <- getModificationTime path
                        let handle =
                                SqliteVersionHandle
                                    { vhSessionId = Text.pack session
                                    , vhTurnId = Text.pack turn
                                    , vhToolCallIndex = idx
                                    , vhToolboxName = name
                                    , vhTimestamp = ""
                                    }
                        pure [(mtime, handle, path)]

    snapIndex :: FilePath -> Maybe Int
    snapIndex snap = case splitAt 5 snap of
        ("snap-", digits) -> readMaybe digits
        _ -> Nothing

{- | Apply a retention policy to the snapshots of toolbox @name@ under @root@.

Selects, among all sessions' snapshots, those beyond the newest
'retentionMaxSnapshots' or older than 'retentionMaxAgeDays' at @now@, skips
the @keep@ paths (live heads, the snapshot just written), deletes them with
their @-wal@/@-shm@ files, and removes the directories left empty. Returns
the deleted paths. 'keepAllSnapshots' deletes nothing.
-}
pruneSnapshots :: SqliteRetention -> FilePath -> Text -> UTCTime -> [FilePath] -> IO [FilePath]
pruneSnapshots retention root name now keep
    | retention == keepAllSnapshots = pure []
    | otherwise = do
        found <- scanSnapshotsTimed root name Nothing
        let tooMany i = maybe False (i >=) (retentionMaxSnapshots retention)
            tooOld t = maybe False (\days -> diffUTCTime now t > realToFrac (days * 86400)) (retentionMaxAgeDays retention)
            doomed =
                [ p
                | (i, (t, _, p)) <- zip [0 :: Int ..] found
                , tooMany i || tooOld t
                , p `notElem` keep
                ]
        mapM_ deleteSnapshot doomed
        pure doomed
  where
    deleteSnapshot path = do
        mapM_ removeFileIfExists [path, path ++ "-wal", path ++ "-shm"]
        -- snap-N, then the turn, then the session directory, when empty
        let snapDir = takeDirectory path
            turnDir = takeDirectory snapDir
            sessionDir = takeDirectory turnDir
        mapM_ removeDirIfEmpty [snapDir, turnDir, sessionDir]

    removeFileIfExists p = do
        exists <- doesFileExist p
        when exists $ removeFile p

    removeDirIfEmpty dir = do
        exists <- doesDirectoryExist dir
        when exists $ do
            entries <- listDirectory dir
            when (null entries) $ removeDirectory dir

{- | What the model reads about the query tool: the toolbox's own description,
then how this kind of database answers.

Each sentence is there because a 35B model got it wrong without it: it sent
several statements at once and believed all had run, asked for the columns
with one @PRAGMA@ per table (refused on a read-only database), read the
@rowCount@ of a write as the rows changed, and took a read with
@restore_from@ for going back to that version, or the handle of a write for the
state before it.
-}
queryToolDescription :: SqliteVersioningConfig -> Text -> Text
queryToolDescription versioning description =
    Text.intercalate "\n\n" $
        description : case versioning of
            SqliteReadOnly{} -> ["Read-only SQLite database: one SELECT, or WITH ... SELECT, per call, and no PRAGMA. " <> schemaHint]
            SqliteReadWrite{} -> ["SQLite database. " <> oneStatement <> " " <> schemaHint, returningHint]
            SqliteVersioned{} -> ["SQLite database with versions. " <> oneStatement <> " " <> schemaHint, returningHint, versionsHint]
  where
    oneStatement = "One statement per call: of several, only the first is run and the others are dropped without an error. So no BEGIN and COMMIT: each statement is saved by itself. To copy a table: CREATE TABLE b AS SELECT * FROM a (SQLite has no CREATE TABLE ... LIKE). Foreign keys are enforced: delete the rows that point to a row before that row."
    returningHint = "rowCount counts the rows returned: it is 0 after a write that worked, unless the write ends with RETURNING, which returns the rows it wrote. So for the new ids or to see what changed: INSERT INTO t (a) VALUES (1), (2) RETURNING id or UPDATE t SET a = 3 WHERE a = 1 RETURNING id, a"
    versionsHint = "A write leaves the database file as it is: it makes a new version, which becomes the current one, and answers with its versionHandle, which names the state after that write. With restore_from, a statement runs on the version of that handle. A SELECT only looks at it: the current version stays. A write continues from it, without what was written since. The state before your first write has no handle, so to try something and go back: first run PRAGMA user_version, which changes nothing and answers with a versionHandle, then write, then give the next write that versionHandle as restore_from. The promote tool saves a version to the database file."

-- | How to see the tables and their columns in one call.
schemaHint :: Text
schemaHint = "For all tables with their columns: SELECT sql FROM sqlite_master"

makeToolDescription :: Toolbox -> ToolDescription
makeToolDescription toolbox =
    ToolDescription
        { toolDescriptionName = toolboxName toolbox <> "_query"
        , toolDescriptionDescription = "Execute SQL on " <> toolboxDescription toolbox
        , toolDescriptionToolboxName = toolboxName toolbox
        }

buildToolSchema :: Toolbox -> Aeson.Value
buildToolSchema toolbox =
    Aeson.object
        [ "name" .= ("sqlite_" <> toolboxName toolbox <> "_query")
        , "description" .= (toolboxDescription toolbox <> " Supports restore_from for versioned rollbacks.")
        , "parameters"
            .= Aeson.object
                [ "type" .= ("object" :: Text)
                , "properties"
                    .= Aeson.object
                        [ "sql" .= Aeson.object ["type" .= ("string" :: Text), "description" .= ("SQL query to execute" :: Text)]
                        , "restore_from" .= Aeson.object ["type" .= ("object" :: Text), "description" .= ("Version handle for restoration" :: Text)]
                        ]
                , "required" .= (["sql"] :: [Text])
                ]
        ]
