{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

{- | The files of a versioned toolbox: how a version is taken from a database, and
how one replaces the content of the database file.

Other programs may have the database file open, so all of it goes through SQLite's
backup API, never through the file itself:

* A copy has what is in the @-wal@ file, and is of one moment.
* The content is replaced in one transaction of SQLite. Other connections keep
  their file and see the new content, and a crash leaves the old or the new one.
* Opening and closing the file beside SQLite would drop the locks that this
  process has on it (POSIX locks belong to the process, not to the descriptor).
-}
module System.Agents.Tools.SqliteToolbox.Versions (
    -- * Taking a version
    startVersion,
    Origin (..),
    versionFiles,

    -- * Replacing the content of the database file
    replaceContent,
    checkIntegrity,
    VersionProblem (..),

    -- * What a version knows
    State,
    stateOfFile,
    Lineage (..),
    readLineage,
    nothingLost,
) where

import Control.Exception (Exception (..), IOException, bracket, bracket_, catch, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Crypto.Hash (Blake2b_256 (..), Context, hashFinalize, hashInitWith, hashUpdate)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, isSuffixOf, nub)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID.V4 as UUID
import qualified Database.SQLite3 as Direct
import qualified Database.SQLite3.Bindings.Types as Bindings
import qualified Database.SQLite3.Direct as Raw
import Foreign (Ptr)
import Foreign.C (CInt (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime, listDirectory, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hSeek, withBinaryFile)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Types (FileMode)

import System.Agents.Tools.SqliteToolbox.ReadOnly

-- | Where a version starts from.
data Origin
    = -- | The database file, which other programs may write
      FromDatabase
    | FromVersion
    deriving (Show, Eq)

{- | Copies a database, as it is at one moment, to a new file, and notes what the
new version knows. The file is as private as the source.
-}
startVersion :: Origin -> FilePath -> FilePath -> IO ()
startVersion origin source version = do
    createDirectoryIfMissing True (takeDirectory version)
    mode <- fileMode <$> getFileStatus source
    saying "no version could be made, so nothing was run: " $
        withReadingDatabase source $ \db -> copyToNewFile mode db version
    lineage <- case origin of
        FromDatabase -> do
            state <- stateOfFile version
            pure (Just (Lineage [state] Nothing))
        FromVersion -> fmap inherited <$> readLineage source
    mapM_ (writeLineage version) lineage
  where
    inherited l = Lineage (nub (lineageKnows l <> maybeToList (lineagePromoted l))) Nothing

-- | All files of a version.
versionFiles :: FilePath -> [FilePath]
versionFiles path = [path, path <> "-wal", path <> "-shm", path <> "-journal", lineagePath path]

-- | The new file needs no care for a crash: it counts once it is complete.
copyToNewFile :: FileMode -> Direct.Database -> FilePath -> IO ()
copyToNewFile mode source path = do
    BS.writeFile path ""
    setFileMode path ((mode .&. 0o777) .|. 0o600)
    bracket (Direct.open (Text.pack path)) Direct.close $ \new -> do
        Direct.exec new "PRAGMA journal_mode = OFF"
        Direct.exec new "PRAGMA synchronous = OFF"
        withBackup new source copyAll

-- Backups

withBackup :: Direct.Database -> Direct.Database -> (Raw.Backup -> IO a) -> IO a
withBackup destination source =
    bracket
        (Raw.backupInit destination "main" source "main" >>= either (throwIO . CopyFailed) pure)
        Raw.backupFinish

{- | The package's own import of it is an unsafe one, which would stop the whole
program while SQLite copies, or waits for another program's lock.
-}
foreign import ccall safe "sqlite3_backup_step"
    c_backup_step :: Ptr Bindings.CBackup -> CInt -> IO CInt

-- | 'True' once all is copied and saved.
step :: Raw.Backup -> CInt -> IO Bool
step (Raw.Backup _ backup) pages = do
    code <- c_backup_step backup pages
    case Bindings.decodeError (Bindings.CError (code .&. 0xff)) of
        Direct.ErrorOK -> pure False
        Direct.ErrorDone -> pure True
        err -> throwIO (CopyFailed err)

copyAll :: Raw.Backup -> IO ()
copyAll backup = do
    done <- step backup (-1)
    unless done $ throwIO (CopyFailed Direct.ErrorError)

newtype CopyFailed = CopyFailed Direct.Error
    deriving (Show)

instance Exception CopyFailed

-- | A copy that fails is an error that starts with these words.
saying :: Text -> IO a -> IO a
saying what act =
    act `catch` \(CopyFailed err) ->
        throwIO . VersionProblem $
            what <> case err of
                Direct.ErrorBusy -> "another program is using the database file, and did not finish within 5 seconds. Try again later"
                Direct.ErrorFull -> "the disk is full"
                Direct.ErrorReadOnly -> "the database file can't be written"
                _ -> "copying the database failed (" <> Text.pack (show err) <> ")"

-- Replacing

-- | Why no version was made, or why the database file didn't get its content, for the caller.
newtype VersionProblem = VersionProblem Text
    deriving (Show)

instance Exception VersionProblem where
    displayException (VersionProblem why) = Text.unpack why

{- | Gives the database file the content of a version, when nothing is lost by it.

No other program can write from before the check until the new content is saved, so
none can commit something in between that nobody looked at.
-}
replaceContent ::
    -- | For a copy of the database that is only there during the call
    FilePath ->
    -- | Opens the database file
    IO Direct.Database ->
    -- | The database file
    FilePath ->
    -- | The version
    FilePath ->
    -- | Those that the caller made
    [Lineage] ->
    IO ()
replaceContent scratchDirectory openDatabase database version own = do
    -- A program that was killed right after it made the version has left part of it in its -wal file.
    unsettled <- holdsChanges version ["-wal"]
    new <- if unsettled then stateThrough withReadingDatabase version else stateOfFile version
    lineage <- readLineage version
    withReadingDatabase version $ \source -> do
        sound <- try (checkIntegrity source)
        case sound of
            Right Nothing -> pure ()
            Right (Just problem) -> notReplaced ("this version is damaged, so it was not promoted, and the database file is as before. PRAGMA integrity_check says: " <> problem)
            -- such as an index with a collation, or a CHECK with a function, that another program defines
            Left e -> notReplaced ("nothing was promoted, and the database file is as before: PRAGMA integrity_check can't check this version: " <> Text.pack (displayException (e :: Direct.SQLError)))
        bracket openDatabase Direct.close $ \db -> do
            inWal <- (== "wal") <$> oneText db "PRAGMA journal_mode"
            pages <- mapM (`oneText` "PRAGMA page_size") [source, db]
            when (inWal && length (nub pages) > 1) $
                notReplaced ("nothing was promoted: the pages of the database file are of another size than those of this version (" <> Text.intercalate " and " (reverse pages) <> " bytes), which SQLite can't change in WAL mode")
            saying "nothing was promoted, and the database file is as before: " $ withBackup db source $ \backup -> do
                -- Copies nothing yet, but takes the lock.
                emptySource <- step backup 0
                when emptySource $ throwIO (CopyFailed Direct.ErrorError)
                -- In WAL mode others can read beside the one that writes. Else nobody can,
                -- but nobody can change the file either.
                old <- stateThrough (if inWal then withReadingDatabase else withUnchangingDatabase) database
                if old == new
                    then writeLineage version (maybe (Lineage [new]) (Lineage . lineageKnows) lineage (Just new))
                    else do
                        case lineage of
                            Nothing -> notReplaced ("nothing was promoted: an earlier release of this program made this version, and it isn't known whether the database file has changed since. " <> again)
                            Just l
                                | nothingLost own l old -> writeLineage version l{lineagePromoted = Just new}
                                | otherwise -> notReplaced ("nothing was promoted: the database file has changes that this version doesn't have, made since by another program or promoted by another session, and they would be lost. " <> again)
                        copyAll backup
            after <- try (checkIntegrity db)
            case after of
                Right Nothing -> pure ()
                Right (Just problem) -> notReplaced ("the version was written to the database file, but that is damaged now. PRAGMA integrity_check says: " <> problem)
                Left e -> notReplaced ("the version was written to the database file, but it could not be checked after that: " <> Text.pack (displayException (e :: Direct.SQLError)))
            -- For who copies the file without its -wal. Not needed, and others may be reading.
            when inWal $ void (try (Direct.exec db "PRAGMA wal_checkpoint(PASSIVE)") :: IO (Either Direct.SQLError ()))
  where
    again = "To keep them, make your changes again, starting with restore_from {\"original\": true}, which is the file as it is now, and promote that version"

    notReplaced :: Text -> IO a
    notReplaced = throwIO . VersionProblem

    stateThrough :: (FilePath -> (Direct.Database -> IO ()) -> IO ()) -> FilePath -> IO State
    stateThrough reading path = do
        name <- UUID.nextRandom
        let copy = scratchDirectory </> ("promote-" <> show name <> ".sqlite")
        bracket_ (createDirectoryIfMissing True scratchDirectory >> removeOldCopies) (mapM_ removeIfThere (versionFiles copy)) $ do
            reading path $ \db -> copyToNewFile 0o600 db copy
            stateOfFile copy

    -- Those of a program that was killed meanwhile.
    removeOldCopies = do
        now <- getCurrentTime
        names <- filter (\n -> "promote-" `isPrefixOf` n && ".sqlite" `isSuffixOf` n) <$> listDirectory scratchDirectory
        forM_ names $ \name -> do
            let path = scratchDirectory </> name
            -- another program may remove it at the same time
            void $ try @IOException $ do
                changed <- getModificationTime path
                when (diffUTCTime now changed > 3600) $ removeFile path

removeIfThere :: FilePath -> IO ()
removeIfThere path = do
    there <- doesFileExist path
    when there $ removeFile path

-- | The first problem that SQLite finds in a database.
checkIntegrity :: Direct.Database -> IO (Maybe Text)
checkIntegrity db = do
    answer <- oneText db "PRAGMA integrity_check(1)"
    pure (if answer == "ok" then Nothing else Just answer)

oneText :: Direct.Database -> Text -> IO Text
oneText db sql = bracket (Direct.prepare db sql) Direct.finalize $ \statement -> do
    _ <- Direct.step statement
    Raw.Utf8 text <- Raw.columnText statement 0
    pure (TextEnc.decodeUtf8Lenient text)

-- What a version knows

{- | Tells one content of a database from another: a hash of the file.

Leaves out what differs between two copies of the same content: the journal mode,
the counters that SQLite moves with each change, and the page at 1 GiB that it
keeps free for its locks.
-}
newtype State = State Text
    deriving (Show, Eq)

instance ToJSON State where
    toJSON (State s) = toJSON s

instance FromJSON State where
    parseJSON v = State <$> parseJSON v

-- | Of a file that no program has open.
stateOfFile :: FilePath -> IO State
stateOfFile path = withBinaryFile path ReadMode $ \h -> do
    header <- BS.hGet h headerSize
    let pageSize = case BS.unpack (BS.take 2 (BS.drop 16 header)) of
            [0, 1] -> 65536
            [high, low] -> fromIntegral high * 256 + fromIntegral low
            _ -> 0
    State . Text.pack . show . hashFinalize <$> go h pageSize headerSize (hashUpdate (hashInitWith Blake2b_256) (settled header))
  where
    headerSize = 100
    lockPage = 0x40000000

    settled header = BS.pack [if any (within i) moving then 0 else byte | (i, byte) <- zip [0 ..] (BS.unpack header)]
    within :: Int -> (Int, Int) -> Bool
    within i (from, to) = i >= from && i <= to
    -- read and write version, change counter, schema cookie, version-valid-for and SQLite's version
    moving = [(18, 19), (24, 27), (40, 43), (92, 99)]

    go :: Handle -> Int -> Int -> Context Blake2b_256 -> IO (Context Blake2b_256)
    go h pageSize offset context
        | offset == lockPage = do
            hSeek h AbsoluteSeek (fromIntegral (lockPage + pageSize))
            go h pageSize (lockPage + max 1 pageSize) context
        | otherwise = do
            chunk <- BS.hGet h (if offset < lockPage then min chunkSize (lockPage - offset) else chunkSize)
            if BS.null chunk
                then pure context
                else let next = hashUpdate context chunk in next `seq` go h pageSize (offset + BS.length chunk) next
    chunkSize = 1024 * 1024

-- | Noted in a file beside a version.
data Lineage = Lineage
    { lineageKnows :: [State]
    {- ^ The contents of the database file that this version goes back to: the one
    it was copied from, and those that an earlier version it continues was promoted to
    -}
    , lineagePromoted :: Maybe State
    -- ^ The content the database file got when this version was promoted
    }
    deriving (Show, Eq)

instance ToJSON Lineage where
    toJSON l = Aeson.object (("knows" .= lineageKnows l) : ["promoted" .= s | Just s <- [lineagePromoted l]])

instance FromJSON Lineage where
    parseJSON = Aeson.withObject "Lineage" $ \o -> Lineage <$> o .: "knows" <*> o .:? "promoted"

lineagePath :: FilePath -> FilePath
lineagePath version = version <> ".lineage"

-- | Nothing for a version of an earlier release.
readLineage :: FilePath -> IO (Maybe Lineage)
readLineage version = do
    there <- doesFileExist (lineagePath version)
    if there then Aeson.decodeStrict' <$> BS.readFile (lineagePath version) else pure Nothing

writeLineage :: FilePath -> Lineage -> IO ()
writeLineage version = Aeson.encodeFile (lineagePath version)

{- | Whether a version can replace this content of the database file: it goes back
to it, or the content is that of another version the caller made and promoted, which
stays stored. That one may not have known more of others' changes either.
-}
nothingLost :: [Lineage] -> Lineage -> State -> Bool
nothingLost own version = go []
  where
    go seen state
        | state `elem` lineageKnows version = True
        | state `elem` seen = False
        | otherwise = any (\o -> lineagePromoted o == Just state && all (go (state : seen)) (lineageKnows o)) own
