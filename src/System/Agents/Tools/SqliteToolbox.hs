{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

module System.Agents.Tools.SqliteToolbox where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (Exception, SomeAsyncException, SomeException, bracket, catch, displayException, evaluate, fromException, onException, throwIO, try)
import Control.Monad (filterM, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LBS
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import Data.Ord (Down (..), comparing)
import Data.Scientific (Scientific, fromFloatDigits, scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import qualified Database.SQLite3 as Direct
import qualified Database.SQLite3.Direct as Raw
import Prod.Tracer (Tracer (..), runTracer)
import System.Directory (doesDirectoryExist, doesFileExist, getModificationTime, listDirectory, removeDirectory, removeFile)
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
import System.Agents.Tools.SqliteToolbox.ReadOnly
import System.Agents.Tools.SqliteToolbox.Statements
import System.Agents.Tools.SqliteToolbox.Versions

-- Types
data Trace
    = ConnectionOpenedTrace FilePath
    | QueryStartedTrace Text
    | -- | The retention policy deleted this many snapshots after a write
      SnapshotsPrunedTrace Int
    | -- | Applying the retention policy failed (the write itself succeeded)
      SnapshotPruneFailedTrace Text
    deriving (Show)

{- | The state a call of a versioned toolbox starts from, when it isn't the current
version: that of a snapshot, or the original, which is the database file as it is.
Any scope has the original, without a snapshot of it: only a promote changes the file.

The original is written @{"original": true}@, an object like a handle, so that the
argument has one type. Some servers hold a model to the declared type.
-}
data RestoreFrom
    = RestoreOriginal
    | RestoreSnapshot SqliteVersionHandle
    deriving (Show, Eq)

instance FromJSON RestoreFrom where
    parseJSON v = case v of
        Aeson.Object o | Just original <- KeyMap.lookup "original" o ->
            if original == Aeson.Bool True && KeyMap.size o == 1
                then pure RestoreOriginal
                else fail "expected {\"original\": true} alone, or the versionHandle of a write"
        _ -> RestoreSnapshot <$> parseJSON v

data SqliteQueryInput = SqliteQueryInput
    { inputSql :: Text
    , inputRestoreFrom :: Maybe RestoreFrom
    }
    deriving (Show)

instance FromJSON SqliteQueryInput where
    parseJSON = Aeson.withObject "SqliteQueryInput" $ \v ->
        SqliteQueryInput <$> v .: "sql" <*> v .:? "restore_from"

data PromoteInput = PromoteInput
    { promoteRestoreFrom :: Maybe RestoreFrom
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

{- | What a call answers: the rows of its last statement that returns any. When
it holds several such statements, the rows of the others are in
'resultEarlier'.

The rows changed are written out per statement when several write: a total would
read as the number of rows moved after an @INSERT ... SELECT@ and a @DELETE@, and
hide a write that matched nothing.
-}
data QueryResult = QueryResult
    { resultColumns :: [Text]
    , resultRows :: [[Aeson.Value]]
    , resultRowCount :: Int
    , resultExecutionTime :: NominalDiffTime
    , resultVersionHandle :: Maybe SqliteVersionHandle
    , resultStatementsRun :: Int
    -- ^ How many statements the call held; written out when more than one
    , resultEarlier :: [StatementRows]
    , resultChanged :: [StatementChanges]
    -- ^ One for each statement that writes rows, those that changed none included
    }
    deriving (Show)

-- | The rows of one statement of a call.
data StatementRows = StatementRows
    { statementNumber :: Int
    -- ^ Its place in the call, from 1
    , statementColumns :: [Text]
    , statementRows :: [[Aeson.Value]]
    }
    deriving (Show)

-- | The rows that one statement of a call inserted, updated or deleted.
data StatementChanges = StatementChanges
    { changesNumber :: Int
    -- ^ The statement's place in the call, from 1
    , changesOwn :: Int
    -- ^ Rows of the table the statement names, as SQLite's @changes()@ counts them
    , changesCaused :: Int
    {- ^ Rows changed as a consequence: by triggers, by foreign key actions, and in
    the tables that a full-text table keeps
    -}
    }
    deriving (Show, Eq)

instance ToJSON StatementRows where
    toJSON s =
        Aeson.object
            [ "statement" .= statementNumber s
            , "columns" .= statementColumns s
            , "rows" .= statementRows s
            , "rowCount" .= length (statementRows s)
            ]

instance ToJSON QueryResult where
    toJSON result =
        Aeson.object $
            [ "columns" .= resultColumns result
            , "rows" .= resultRows result
            , "rowCount" .= resultRowCount result
            , "executionTime" .= resultExecutionTime result
            ]
                ++ ["versionHandle" .= h | Just h <- [resultVersionHandle result]]
                ++ ["statementsRun" .= resultStatementsRun result | resultStatementsRun result > 1]
                ++ ["earlierResults" .= resultEarlier result | not (null (resultEarlier result))]
                ++ case resultChanged result of
                    [] -> []
                    [one] -> changedKeys one
                    several -> ["changedRowsByStatement" .= [Aeson.object ("statement" .= changesNumber c : changedKeys c) | c <- several]]
      where
        changedKeys c = ("changedRows" .= changesOwn c) : ["alsoChangedRows" .= changesCaused c | changesCaused c > 0]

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
    , toolboxInMemory :: Maybe InMemory
    -- ^ For a ReadWrite database that is in no file. Each call of any mode opens a connection of its own
    , toolboxVersionedHeads :: TVar (Map HeadKey FilePath)
    -- ^ Current head path per sharing scope for SqliteVersioned; empty for other modes
    }

{- | A database that is in no file (@:memory:@). It is gone with its last
connection, so one stays open; no call runs on it.
-}
data InMemory = InMemory
    { inMemoryName :: FilePath
    -- ^ What another connection opens to get the same database
    , inMemoryKeeper :: Direct.Database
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

openDirectDb :: Tracer IO Trace -> FilePath -> IO Direct.Database
openDirectDb tracer path = do
    runTracer tracer (ConnectionOpenedTrace path)
    db <- Direct.open (Text.pack path)
    flip onException (void (Raw.close db)) $ do
        Direct.exec db "PRAGMA busy_timeout = 5000"
        Direct.exec db "PRAGMA journal_mode = WAL"
    pure db

{- | Makes a read-write database ready for its calls: creates a missing file, and
switches it to WAL mode. That is in the file and done once, so a call that
chooses another journal mode is not overruled by the next one.

Nothing for a database in a file: no connection to it stays open.
-}
prepareReadWrite :: Tracer IO Trace -> FilePath -> IO (Maybe InMemory)
prepareReadWrite tracer path = do
    inFile <- bracket (openDirectDb tracer path) Direct.close isInFile
    if inFile
        then pure Nothing
        else do
            unique <- UUID.nextRandom
            -- each connection to @:memory:@ would have a database of its own
            let name
                    | any (`Text.isInfixOf` Text.pack path) ["cache=shared", "vfs=memdb"] = path
                    | otherwise = "file:/agents-exe-" <> show unique <> "?vfs=memdb"
            Just . InMemory name <$> openForCall name
  where
    isInFile db =
        bracket (Direct.prepare db "SELECT file <> '' FROM pragma_database_list WHERE name = 'main'") Direct.finalize $ \statement -> do
            _ <- Direct.step statement
            (/= 0) <$> Direct.columnInt64 statement 0

{- | A connection for one call. A file that is gone since the agent was loaded is
an error: an empty database in its place would look like one without tables.

It isn't left to SQLite's flags: without the one to create files, an @ATTACH@
couldn't make a new one either. A URI says itself what it creates.
-}
openForCall :: FilePath -> IO Direct.Database
openForCall name = do
    exists <- if isUri then pure True else doesFileExist name
    unless exists $
        throwIO (Refused ("the database file " <> Text.pack name <> " is gone. It was there when the agent was loaded, and a call doesn't create it again"))
    db <- Direct.open2 (Text.pack name) ([Direct.SQLOpenReadWrite, Direct.SQLOpenCreate] <> [Direct.SQLOpenURI | isUri]) Direct.SQLVFSDefault
    flip onException (void (Raw.close db)) $ Direct.exec db "PRAGMA busy_timeout = 5000"
    pure db
  where
    isUri = take 5 name == "file:"

-- Initialization
initializeToolbox :: Tracer IO Trace -> SqliteToolboxDescription -> IO (Either String Toolbox)
initializeToolbox tracer desc = do
    lock    <- newMVar ()
    counter <- newTVarIO 0
    heads   <- newTVarIO Map.empty
    prepared <- case sqliteToolboxVersioning desc of
        SqliteReadOnly path -> do
            -- each call opens it again; this is to say early that it can't be read
            r <- try @SomeException $ withReadingDatabase path (const (pure ()))
            pure $ case r of
                Left e   -> Left $ "Failed to open read-only database: " ++ Text.unpack (exceptionText e)
                Right () -> Right Nothing
        SqliteReadWrite path -> do
            r <- try @SomeException $ prepareReadWrite tracer path
            pure $ case r of
                Left e         -> Left $ "Failed to open read-write database: " ++ show e
                Right inMemory -> Right inMemory
        SqliteVersioned _ _ basePath _ -> do
            exists <- doesFileExist basePath
            unless exists $ do
                db <- Direct.open (Text.pack basePath)
                Direct.close db
            pure $ Right Nothing
    case prepared of
        Left err -> pure $ Left err
        Right inMemory ->
            pure $
                Right $
                    Toolbox
                        { toolboxName          = sqliteToolboxName desc
                        , toolboxDescription   = sqliteToolboxDescription desc
                        , toolboxConfig        = desc
                        , toolboxLock          = lock
                        , toolboxWriteCounter  = counter
                        , toolboxInMemory      = inMemory
                        , toolboxVersionedHeads = heads
                        }

-- Query execution
executeQuery :: Tracer IO Trace -> Toolbox -> ToolExecutionContext -> SqliteQueryInput -> IO (Either QueryError QueryResult)
executeQuery tracer toolbox ctx input =
    withMVar (toolboxLock toolbox) $ \() -> do
        case sqliteToolboxVersioning (toolboxConfig toolbox) of
            SqliteReadOnly path -> do
                runTracer tracer (QueryStartedTrace (inputSql input))
                startTime <- getCurrentTime
                toQueryError <$> try (executeReading tracer OnlyReads path (inputSql input) startTime)
            SqliteReadWrite path -> executeDirectQuery tracer (maybe path inMemoryName (toolboxInMemory toolbox)) input
            SqliteVersioned sharing _ basePath _ -> executeVersionedQuery tracer toolbox ctx sharing basePath input

{- | A call that writes to the database itself. Its connection is its own, so
that nothing it sets there (a @PRAGMA@, an @ATTACH@, a temporary table) is there
for the next call, which may be another session's.
-}
executeDirectQuery :: Tracer IO Trace -> FilePath -> SqliteQueryInput -> IO (Either QueryError QueryResult)
executeDirectQuery tracer name input = do
    runTracer tracer (QueryStartedTrace (inputSql input))
    startTime <- getCurrentTime
    runTracer tracer (ConnectionOpenedTrace name)
    toQueryError <$> try (bracket (openForCall name) Direct.close $ \db -> runCall MayWrite db (inputSql input) startTime)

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
        Right sourcePath -> executeVersionedOnSource tracer toolbox ctx config headKey basePath sourcePath input startTime

-- | Pick the database a versioned call reads from: the snapshot named by
-- restore_from when given (failing if it cannot be resolved), or the base
-- database when that names the original; else the current head for the sharing
-- scope, else the base database.
resolveSourcePath :: Toolbox -> SqliteVersioningConfig -> Maybe HeadKey -> FilePath -> Maybe RestoreFrom -> IO (Either QueryError FilePath)
resolveSourcePath toolbox config headKey basePath restoreFrom =
    case restoreFrom of
        Just RestoreOriginal -> pure (Right basePath)
        Just (RestoreSnapshot handle) -> resolveVersionPath config (toolboxName toolbox) handle
        Nothing -> case headKey of
            Nothing  -> pure (Right basePath)
            Just key -> Right . Map.findWithDefault basePath key <$> readTVarIO (toolboxVersionedHeads toolbox)

executeVersionedOnSource :: Tracer IO Trace -> Toolbox -> ToolExecutionContext -> SqliteVersioningConfig -> Maybe HeadKey -> FilePath -> FilePath -> SqliteQueryInput -> UTCTime -> IO (Either QueryError QueryResult)
executeVersionedOnSource tracer toolbox ctx config headKey basePath sourcePath input startTime = do
    -- A call that only reads runs on the source: no snapshot, no head update.
    -- The source can't be written there: at the first statement that would, the
    -- call stops and all of it runs again on a snapshot.
    onSource <- try $ executeReading tracer ReadsOrVersion sourcePath (inputSql input) startTime
    case onSource of
        Left e
            | Just WriteFound <- fromException e -> executeOnSnapshot
        _ -> pure (toQueryError onSource)
  where
    executeOnSnapshot = do
        -- Allocate a unique snapshot index
        callIdx <- atomically $ do
            idx <- readTVar (toolboxWriteCounter toolbox)
            modifyTVar' (toolboxWriteCounter toolbox) (+ 1)
            pure idx

        root <- getStorageRoot config
        let snapshotPath = buildSnapshotPath root (ctxSessionId ctx) (ctxTurnId ctx) callIdx (toolboxName toolbox)

        -- Copy source → snapshot, run the whole call on the snapshot
        result <- try $ do
            startVersion (if sourcePath == basePath then FromDatabase else FromVersion) sourcePath snapshotPath
            executeOnPath tracer snapshotPath (inputSql input) startTime
        case result of
            Left _ -> do
                -- A failed call changed nothing: it is no version, and the head stays
                void $ try @SomeException $ deleteSnapshot snapshotPath
                pure (toQueryError result)
            Right r -> do
                -- Advance head for this sharing scope
                case headKey of
                    Nothing -> pure ()
                    Just key -> atomically $ modifyTVar' (toolboxVersionedHeads toolbox) (Map.insert key snapshotPath)
                applyRetention root snapshotPath

                -- Build version handle so the LLM can reference this snapshot
                timestamp <- formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime
                let handle =
                        SqliteVersionHandle
                            { vhSessionId = Text.pack $ sessionIdToPath (ctxSessionId ctx)
                            , vhTurnId = Text.pack $ turnIdToPath (ctxTurnId ctx)
                            , vhToolCallIndex = callIdx
                            , vhToolboxName = toolboxName toolbox
                            , vhTimestamp = Text.pack timestamp
                            }
                pure $ Right r{resultVersionHandle = Just handle}

    -- Apply the retention policy; a failure here does not fail the write
    applyRetention root snapshotPath = do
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

-- | A call was refused, or one of its statements failed; the text is for the caller.
newtype Refused = Refused Text
    deriving (Show)

instance Exception Refused where
    displayException (Refused why) = Text.unpack why

-- | A call that was run where it can only read holds a statement that does more.
data WriteFound = WriteFound
    deriving (Show)

instance Exception WriteFound

toQueryError :: Either SomeException a -> Either QueryError a
toQueryError = either (Left . SqlError . exceptionText) Right

exceptionText :: SomeException -> Text
exceptionText e = case fromException e of
    Just (Refused why) -> why
    Nothing -> case fromException e of
        Just (CannotRead why) -> why
        Nothing -> case fromException e of
            Just (VersionProblem why) -> why
            Nothing -> Text.pack (show e)

-- | What the statements of a call may do.
data Access
    = MayWrite
    | -- | One that does more than read is refused, with a text for the caller
      OnlyReads
    | {- | One that does more than read ends the call with 'WriteFound', and so
      does @PRAGMA user_version@: with @restore_from@ it goes back to that version
      without a change
      -}
      ReadsOrVersion
    deriving (Show, Eq)

{- | Run every statement of a call, in order, or none: throws when one fails, and
then nothing of the call is kept.

Several statements run in one transaction. A single one runs without, as SQLite
does it, because some can't run in one (@VACUUM@, a change of the journal mode).
A @BEGIN@ of the caller becomes a savepoint in that transaction and has to be
closed in the same call: the connection is closed after it, and what was written
in a transaction left open would be lost.

SQLite says what a statement does before it runs, for what the call may not do.
-}
runCall :: Access -> Direct.Database -> Text -> UTCTime -> IO QueryResult
runCall access db sql startTime = do
    text <- maybe (refuse "the SQL holds a zero character (\\u0000), so nothing was run") pure (withSqlText sql)
    when (isBlank text) $ refuse "there is no SQL statement in this call"
    Direct.exec db "PRAGMA foreign_keys = ON"
    (count, (results, changed)) <- guarded $ \guard -> statements guard (1 :: Int) Outside text `onException` undo
    endTime <- getCurrentTime
    let (earlier, StatementRows _ columns rows) = case reverse results of
            [] -> ([], StatementRows count [] [])
            final : before -> (reverse before, final)
    pure $
        QueryResult
            { resultColumns = columns
            , resultRows = rows
            , resultRowCount = length rows
            , resultExecutionTime = diffUTCTime endTime startTime
            , resultVersionHandle = Nothing
            , resultStatementsRun = count
            , resultEarlier = earlier
            , resultChanged = changed
            }
  where
    refuse :: Text -> IO a
    refuse = throwIO . Refused

    -- SQLite ends the transaction by itself after some errors
    undo = do
        closed <- Raw.getAutoCommit db
        unless closed $ void $ try @SomeException $ Direct.exec db "ROLLBACK"

    guarded = flip withGuard db $ case access of
        MayWrite -> Writes
        OnlyReads -> Reads
        ReadsOrVersion -> ReadsButUserVersion

    -- What was refused is what is wrong, whatever error SQLite made of it, or none.
    unlessRefused guard act = do
        result <- try act
        case result of
            Left e | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
            _ -> refusalOf guard >>= maybe (either throwIO pure result) refused

    refused :: Refusal -> IO a
    refused refusal = case access of
        OnlyReads -> refuse (readOnlyText refusal)
        ReadsOrVersion -> throwIO WriteFound
        MayWrite -> refuse (processWideText refusal)

    -- Gives the number of statements, the rows of those that return any, and what those that write changed.
    statements guard n scope text
        | isBlank text = do
            finish scope
            pure (n - 1, mempty)
        | otherwise = do
            (ran, scope', rest, result) <- named n text $ unlessRefused guard $ do
                when (access /= OnlyReads && switchesForeignKeysOff text) $
                    refuse "foreign keys can't be switched off. To delete or insert rows in any order, start the call with PRAGMA defer_foreign_keys = ON: they are then checked at the end of the call"
                withNextStatement db text $ \(Next mStatement rest) -> case mStatement of
                    Nothing -> pure (False, scope, rest, mempty)
                    Just statement -> do
                        scope1 <-
                            if scope == Outside && not (isBlank rest)
                                then InCall <$ Direct.exec db "BEGIN"
                                else pure scope
                        (scope2, result) <- one n scope1 text statement
                        pure (True, scope2, rest, result)
            (count, more) <- statements guard (if ran then n + 1 else n) scope' rest
            pure (count, result <> more)

    one n scope text statement = case (transactionStep text, scope) of
        (Nothing, _) -> do
            allowed <- if access == MayWrite then pure True else onlyReads statement
            unless allowed $ refused RefusedWrite
            result <- counting n text statement (rowsOf n statement)
            when (scope == Outside) $ do
                closed <- Raw.getAutoCommit db
                unless closed $ refuse leftOpen
            pure (scope, result)
        (Just Begin, Outside) -> refuse leftOpen
        (Just Begin, InCall) -> (InBegin, mempty) <$ Direct.exec db "SAVEPOINT agents_exe_begin"
        (Just Begin, InBegin) -> refuse "a transaction is open already"
        (Just Commit, InBegin) -> (InCall, mempty) <$ Direct.exec db "RELEASE agents_exe_begin"
        (Just Rollback, InBegin) -> (InCall, mempty) <$ Direct.exec db "ROLLBACK TO agents_exe_begin; RELEASE agents_exe_begin"
        (Just _, _) -> refuse "no transaction is open. What earlier calls wrote is saved already: each call is one transaction, which ends with it"

    finish scope = case scope of
        Outside -> pure ()
        InCall ->
            Direct.exec db "COMMIT"
                `catch` \e -> refuse ("nothing of this call was kept, because saving it failed: " <> Text.pack (show (e :: Direct.SQLError)))
        InBegin -> refuse ("nothing of this call was kept: " <> leftOpen)

    leftOpen = "a transaction can't stay open after the call. Send all its statements in one call, which is one transaction even without BEGIN and COMMIT"

    -- changes() leaves out triggers and foreign key actions, total_changes() has them.
    counting n text statement act = do
        writes <- if access == MayWrite && writesRows text then not <$> onlyReads statement else pure False
        before <- Raw.totalChanges db
        rows <- act
        own <- Raw.changes db
        after <- Raw.totalChanges db
        pure (rows, [StatementChanges n own (max 0 (after - before - own)) | writes])

    rowsOf n statement = do
        columnCount <- Direct.columnCount statement
        columns <-
            mapM
                (\i -> maybe (Text.pack ("column_" ++ show i)) (\(Raw.Utf8 name) -> TextEnc.decodeUtf8Lenient name) <$> Raw.columnName statement i)
                [0 .. fromIntegral columnCount - 1]
        rows <- collectRows statement columnCount
        pure [StatementRows n columns rows | columnCount > 0]

    collectRows statement columnCount = do
        stepResult <- Direct.step statement
        case stepResult of
            Direct.Row -> do
                row <- mapM (sqlColumnToJson statement . fromIntegral) [0 .. columnCount - 1]
                rest <- collectRows statement columnCount
                pure (row : rest)
            Direct.Done -> pure []

    -- Of several statements, an error names the one it comes from.
    named :: Int -> SqlText -> IO a -> IO a
    named n text act =
        act `catch` \e ->
            if isJust (fromException e :: Maybe WriteFound) || isJust (fromException e :: Maybe SomeAsyncException)
                then throwIO e
                else case fromException e of
                    Just sqlError
                        | not (n > 1 || hasSeveral text) -> throwIO (sqlError :: Direct.SQLError){Direct.sqlErrorContext = alone (Direct.sqlErrorContext sqlError)}
                    _
                        | n > 1 || hasSeveral text ->
                            refuse ("nothing of this call was kept, because statement " <> Text.pack (show n) <> " failed (" <> excerpt text <> "): " <> exceptionText e)
                        | otherwise -> throwIO e

    alone context
        | context == "prepare" = "prepare " <> Text.pack (show sql)
        | otherwise = context

-- | Where a call stands: 'InBegin' is between a @BEGIN@ and a @COMMIT@ of its own.
data Scope = Outside | InCall | InBegin
    deriving (Show, Eq)

-- | 'runCall' on a connection of its own.
executeOnPath :: Tracer IO Trace -> FilePath -> Text -> UTCTime -> IO QueryResult
executeOnPath tracer path query startTime = do
    runTracer tracer (ConnectionOpenedTrace path)
    bracket (openForCall path) Direct.close $ \db -> runCall MayWrite db query startTime

{- | 'runCall' on a connection of its own that can't write. Nothing a call does to
its connection is there for the next one.
-}
executeReading :: Tracer IO Trace -> Access -> FilePath -> Text -> UTCTime -> IO QueryResult
executeReading tracer access path query startTime = do
    runTracer tracer (ConnectionOpenedTrace path)
    withReadingDatabase path $ \db -> runCall access db query startTime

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
            Raw.Utf8 val <- Raw.columnText stmt colIdx
            evaluate $ Aeson.String (TextEnc.decodeUtf8Lenient val)
        Direct.BlobColumn -> evaluate . blobToJson =<< Direct.columnBlob stmt colIdx
        Direct.NullColumn -> pure Aeson.Null

{- | A BLOB that is UTF-8 is its text. Any other is described by an object, which
no other column value gives: its size, and all its bytes when they are few (an
identifier, a hash), else the first ones, which tell the kind of file. A model
can't use more, and would pay for it. The digits are those of SQLite's @hex()@.
-}
blobToJson :: BS.ByteString -> Aeson.Value
blobToJson bytes = case TextEnc.decodeUtf8' bytes of
    Right text -> Aeson.String text
    Left _
        | size <= 32 -> described "hex" bytes
        | otherwise -> described "startsWithHex" (BS.take 16 bytes)
  where
    size = BS.length bytes
    -- strict, so that no row holds on to a large BLOB
    described key shown =
        let !digits = hexDigits shown
            !count = size
         in Aeson.object ["blobBytes" .= count, key .= digits]
    hexDigits = Text.toUpper . TextEnc.decodeLatin1 . LBS.toStrict . Builder.toLazyByteString . Builder.byteStringHex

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

{- | Promote a snapshot (or the current head) to basePath, making it the new baseline.

It is an error, and basePath stays as it is, when that would lose changes that the
snapshot doesn't have: another program's, or those that another session promoted. A
session can go back to an earlier version of its own, as the later one stays stored.
-}
promoteSnapshot :: Toolbox -> ToolExecutionContext -> PromoteInput -> IO (Either QueryError PromoteResult)
promoteSnapshot toolbox ctx input =
    withMVar (toolboxLock toolbox) $ \() ->
        case sqliteToolboxVersioning (toolboxConfig toolbox) of
            SqliteReadOnly  _ -> pure $ Left $ SqlError "Cannot promote a read-only toolbox"
            SqliteReadWrite _ -> pure $ Left $ SqlError "Cannot promote a read-write toolbox (writes go directly to the file)"
            SqliteVersioned{}
                | promoteRestoreFrom input == Just RestoreOriginal ->
                    -- a success would look like an earlier promote undone
                    pure $ Left $ SqlError "nothing was promoted: the original is the database file itself, as it is now"
            SqliteVersioned sharing _ basePath _ -> do
                let config  = sqliteToolboxVersioning (toolboxConfig toolbox)
                let headKey = sharingToHeadKey sharing (ctxSessionId ctx) (ctxTurnId ctx)
                resolved <- resolveSourcePath toolbox config headKey basePath (promoteRestoreFrom input)
                case resolved of
                    Left err -> pure (Left err)
                    Right sourcePath -> do
                        result <- try $
                            if sourcePath == basePath
                                then withReadingDatabase basePath checkIntegrity >>= mapM_ (\problem -> throwIO (Refused ("the database file is damaged. PRAGMA integrity_check says: " <> problem)))
                                else do
                                    root <- getStorageRoot config
                                    -- a global scope is of all sessions
                                    let session = if sharing == SharingGlobal then Nothing else Just (ctxSessionId ctx)
                                    own <- scanSnapshots root (toolboxName toolbox) session >>= mapM (readLineage . snd)
                                    replaceContent root (openForCall basePath) basePath sourcePath (catMaybes own)
                        pure $ PromoteResult{promotedFrom = sourcePath, promotedTo = basePath} <$ toQueryError result

-- | What the undo_all tool answers.
newtype UndoResult = UndoResult
    { undoneVersions :: Bool
    -- ^ Whether there was something to undo: the scope had a version of its own
    }
    deriving (Show, Eq)

instance ToJSON UndoResult where
    toJSON r =
        Aeson.object
            [ "current_version" .= ("original" :: Text)
            , "changed" .= undoneVersions r
            ]

{- | Goes back to the original: the caller's scope has no head any more, as before
its first write. The base database isn't touched, and the snapshots stay, so
their handles still resolve.
-}
undoAll :: Toolbox -> ToolExecutionContext -> IO (Either QueryError UndoResult)
undoAll toolbox ctx =
    withMVar (toolboxLock toolbox) $ \() ->
        case sqliteToolboxVersioning (toolboxConfig toolbox) of
            SqliteVersioned sharing _ _ _
                | Just key <- sharingToHeadKey sharing (ctxSessionId ctx) (ctxTurnId ctx) ->
                    atomically $ do
                        heads <- readTVar (toolboxVersionedHeads toolbox)
                        modifyTVar' (toolboxVersionedHeads toolbox) (Map.delete key)
                        pure (Right (UndoResult (Map.member key heads)))
                | otherwise -> pure $ Left $ SqlError "there is nothing to undo: every call without restore_from starts from the original"
            _ -> pure $ Left $ SqlError "Cannot undo the writes of a toolbox without versions"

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
the files beside them, and removes the directories left empty. Returns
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

-- | Delete a snapshot with the files beside it, and the directories left empty.
deleteSnapshot :: FilePath -> IO ()
deleteSnapshot path = do
    mapM_ removeFileIfExists (versionFiles path)
    -- snap-N, then the turn, then the session directory, when empty
    let snapDir = takeDirectory path
        turnDir = takeDirectory snapDir
        sessionDir = takeDirectory turnDir
    mapM_ removeDirIfEmpty [snapDir, turnDir, sessionDir]
  where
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

Most sentences are there because a 35B model got it wrong without them: it asked
for the columns with one @PRAGMA@ per table, read the @rowCount@ of a write as
the rows changed, ran a write again to learn how many it had changed, undid a
write by writing the old values back (@price / 1.1@), and took a read with
@restore_from@ for going back to that version, or the handle of a write for the
state before it.
-}
queryToolDescription :: SqliteVersioningConfig -> Text -> Text
queryToolDescription versioning description =
    Text.intercalate "\n\n" $
        description : case versioning of
            SqliteReadOnly{} -> ["Read-only SQLite database: only what reads runs, such as SELECT, WITH ... SELECT, EXPLAIN or PRAGMA table_info(t). " <> earlierHint <> " " <> blobHint <> " " <> schemaHint]
            SqliteReadWrite{} -> ["SQLite database. " <> severalStatements <> " " <> schemaHint, returningHint]
            SqliteVersioned{} -> ["SQLite database with versions. " <> severalStatements <> " " <> schemaHint, returningHint, versionsHint]
  where
    severalStatements = "A call may hold several statements, separated by semicolons. They run in order as one transaction, without BEGIN and COMMIT: when one fails, the call is an error and nothing of it is kept. Each call has a connection of its own: a transaction, a temporary table, an ATTACH, a PRAGMA setting and last_insert_rowid() end with the call. " <> earlierHint <> " " <> blobHint <> " To copy a table: CREATE TABLE b AS SELECT * FROM a (SQLite has no CREATE TABLE ... LIKE). Foreign keys are enforced: delete the rows that point to a row before that row."
    earlierHint = "Of several statements, rows has those of the last one that returns any, and earlierResults those of the others."
    blobHint = "A BLOB that is not text comes as {\"blobBytes\": its size, \"hex\": all its bytes}, a long one with startsWithHex, its first bytes: read more of it with hex(substr(b, 1, 100)), and write or compare one as x'FF00'."
    returningHint = "An INSERT, UPDATE or DELETE answers with changedRows, the number of rows it changed: 0 when it matched none. After several, changedRowsByStatement has it for each. alsoChangedRows counts what triggers and foreign keys changed on top. rowCount counts the rows returned: it is 0 after a write, unless it ends with RETURNING, as for the new ids: INSERT INTO t (a) VALUES (1), (2) RETURNING id"
    versionsHint = "A write never changes the database file: a call that writes makes a new version, which becomes the current one, and answers with its versionHandle, for the state after that write. " <> undoHint <> "With restore_from, a call runs on another version: a SELECT only looks at it, and the current version stays; a write continues from it. The promote tool saves a version to the database file."
    -- in the tool-call scope there is no current version, and no undo_all tool
    undoHint = case versioning of
        SqliteVersioned{vSharing = SharingToolCall} -> ""
        _ -> "To undo your writes, use the undo_all tool, don't write the old values back. "

-- | How to see the tables and their columns in one call.
schemaHint :: Text
schemaHint = "For all tables with their columns: SELECT sql FROM sqlite_master"

-- | Why a read-only database refuses a statement, and what works instead.
readOnlyText :: Refusal -> Text
readOnlyText refusal = "this database is read-only: " <> why <> ". " <> schemaHint
  where
    why = case refusal of
        RefusedWrite -> "only what reads runs, such as SELECT, WITH ... SELECT, EXPLAIN or PRAGMA table_info(t). Nothing can be changed or created, temporary tables included: name a step of a query with WITH ... AS (SELECT ...)"
        RefusedAttach -> "other files can't be attached, only its own tables can be read"
        RefusedPragma name -> "PRAGMA " <> name <> " is refused here, because it sets something or can. PRAGMAs that only read work, such as table_info(t), index_list(t), foreign_key_list(t) or user_version"

-- | Why a call that may write is refused a pragma.
processWideText :: Refusal -> Text
processWideText refusal = what <> " is refused here, because it would hold for the whole program and all its databases, not only for this call"
  where
    what = case refusal of
        RefusedPragma name -> "PRAGMA " <> name <> " with a value"
        _ -> "this"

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
