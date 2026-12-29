{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A SQLite connection that can only read, whatever the SQL is.

SQLite decides, not the words of a statement, and three things of it do:

* the file is opened read-only ('withReadingDatabase'), so SQLite can't write it;
* the guard ('withGuard', @cbits/sqlite_read_only.c@) refuses what a read-only
  connection still allows: @ATTACH@ of another file, temporary tables, pragmas
  that set something;
* 'onlyReads' (@sqlite3_stmt_readonly@) refuses @VACUUM INTO@, which writes
  another file, before it starts.

A call that may write has a guard too ('Writes'), for the few pragmas that set
something for the whole process.
-}
module System.Agents.Tools.SqliteToolbox.ReadOnly (
    withReadingDatabase,
    withUnchangingDatabase,
    holdsChanges,
    CannotRead (..),
    Guard,
    Allowed (..),
    withGuard,
    Refusal (..),
    refusalOf,
    onlyReads,
) where

import Control.Exception (Exception (..), bracket, bracket_, onException, throwIO, try)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.Text.Encoding.Error as TextEnc
import qualified Database.SQLite3 as Direct
import qualified Database.SQLite3.Bindings.Types as Bindings
import qualified Database.SQLite3.Direct as Raw
import Foreign (Ptr, allocaBytes, peekByteOff, plusPtr)
import Foreign.C (CInt (..))
import System.Directory (canonicalizePath, doesFileExist, getFileSize)

-- | Why a database can't be read, for the caller.
newtype CannotRead = CannotRead Text
    deriving (Show)

instance Exception CannotRead where
    displayException (CannotRead why) = Text.unpack why

{- | A connection of its own to the file, opened read-only: nothing is written to
the file, and a missing one is an error instead of a new empty database.

A database in WAL mode needs a @-shm@ file beside it, also to be read. Where it
can't be made (a read-only directory) and no @-wal@ or @-journal@ file holds
changes to miss, the file is opened as one that nobody changes meanwhile.
-}
withReadingDatabase :: FilePath -> (Direct.Database -> IO a) -> IO a
withReadingDatabase path = bracket open Direct.close
  where
    open = do
        opened <- try (openReading (Text.pack path) [Direct.SQLOpenReadOnly])
        case opened of
            Right db -> pure db
            Left err
                | Direct.sqlError err `elem` [Direct.ErrorCan'tOpen, Direct.ErrorReadOnly] && not isUri -> do
                    exists <- doesFileExist path
                    unsettled <- holdsChanges path ["-wal", "-journal"]
                    case (exists, unsettled) of
                        (False, _) -> throwIO (CannotRead ("there is no database file " <> Text.pack path <> ", and a database that is only read isn't created"))
                        (True, True) -> throwIO (CannotRead ("the database file " <> Text.pack path <> " can't be read without writing to it, because its -wal or -journal file holds changes of a program that didn't finish. Open it once with something that may write it"))
                        (True, False) -> openReading (immutableUri path) [Direct.SQLOpenReadOnly, Direct.SQLOpenURI]
                | otherwise -> throwIO err

    isUri = take 5 path == "file:"

{- | A connection to a file that nobody can write meanwhile, because this program has
SQLite's exclusive lock on it. The connection asks for no lock, so it gets past that one.
-}
withUnchangingDatabase :: FilePath -> (Direct.Database -> IO a) -> IO a
withUnchangingDatabase path = bracket open Direct.close
  where
    open = do
        unsettled <- holdsChanges path ["-wal"]
        when unsettled $ throwIO (CannotRead ("the -wal file of " <> Text.pack path <> " holds changes, though the database was not in WAL mode a moment ago"))
        openReading (immutableUri path) [Direct.SQLOpenReadOnly, Direct.SQLOpenURI]

-- | Whether one of these files beside the database has content. They are beside the file that a link leads to.
holdsChanges :: FilePath -> [String] -> IO Bool
holdsChanges path suffixes = do
    file <- canonicalizePath path
    or <$> mapM (holdsSomething . (file ++)) suffixes
  where
    holdsSomething file = do
        there <- doesFileExist file
        if there then (> 0) <$> getFileSize file else pure False

-- | The first read is what fails when the file is no database, or can't be read.
openReading :: Text -> [Direct.SQLOpenFlag] -> IO Direct.Database
openReading name flags = do
    db <- Direct.open2 name flags Direct.SQLVFSDefault
    flip onException (void (Raw.close db)) $ do
        Direct.exec db "PRAGMA busy_timeout = 5000"
        Direct.exec db "SELECT count(*) FROM sqlite_master"
    pure db

immutableUri :: FilePath -> Text
immutableUri path = "file:" <> (if take 1 path == "/" then "//" else "") <> Text.concatMap escaped (Text.pack path) <> "?immutable=1"
  where
    escaped c = case c of
        '%' -> "%25"
        '?' -> "%3f"
        '#' -> "%23"
        _ -> Text.singleton c

-- | Only what reads runs on the connection while there is one.
newtype Guard = Guard (Ptr Guard)

foreign import ccall unsafe "agents_sqlite_guard_on"
    c_guard_on :: Ptr Bindings.CDatabase -> Ptr Guard -> CInt -> IO CInt

foreign import ccall unsafe "agents_sqlite_guard_off"
    c_guard_off :: Ptr Bindings.CDatabase -> IO CInt

foreign import ccall unsafe "sqlite3_stmt_readonly"
    c_stmt_readonly :: Ptr Bindings.CStatement -> IO CInt

-- | What the guard lets through.
data Allowed
    = -- | What only reads
      Reads
    | -- | The same without @PRAGMA user_version@: a versioned toolbox answers it with a version
      ReadsButUserVersion
    | -- | All but pragmas that set something for the whole process, such as @hard_heap_limit@
      Writes
    deriving (Show, Eq)

-- | Runs the action with the guard on.
withGuard :: Allowed -> Direct.Database -> (Guard -> IO a) -> IO a
withGuard allowed (Raw.Database db) act =
    allocaBytes 64 $ \ptr ->
        bracket_
            (switchedOn ptr)
            (c_guard_off db)
            (act (Guard ptr))
  where
    switchedOn ptr = do
        code <- c_guard_on db ptr mode
        when (code /= 0) $ throwIO (CannotRead "the database can't be protected against writes, so nothing was run")
    mode = case allowed of
        Reads -> 0
        ReadsButUserVersion -> 1
        Writes -> 2

-- | What was refused.
data Refusal
    = RefusedWrite
    | RefusedAttach
    | -- | This pragma, or its form with a value
      RefusedPragma Text
    deriving (Show, Eq)

-- | The first refusal since the guard is on. It counts also when the statement went on without what was refused.
refusalOf :: Guard -> IO (Maybe Refusal)
refusalOf (Guard ptr) = do
    action <- peekByteOff ptr 0 :: IO CInt
    case action of
        0 -> pure Nothing
        19 -> Just . RefusedPragma . TextEnc.decodeUtf8With TextEnc.lenientDecode <$> pragmaName
        24 -> pure (Just RefusedAttach)
        25 -> pure (Just RefusedAttach)
        _ -> pure (Just RefusedWrite)
  where
    pragmaName = BC.takeWhile (/= '\0') <$> BS.packCStringLen (ptr `plusPtr` 8, 56)

-- | SQLite says that the statement changes no database file, directly at least.
onlyReads :: Direct.Statement -> IO Bool
onlyReads (Raw.Statement statement) = (/= 0) <$> c_stmt_readonly statement
