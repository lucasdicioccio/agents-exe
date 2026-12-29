{-# LANGUAGE OverloadedStrings #-}

{- | A read-only SQLite toolbox changes nothing, whatever the SQL is: the files
of the database's directory are the same bytes after each call. And it reads
what can be read: pragmas, WAL databases, files without write permission.

A versioned toolbox uses the same reading connection for its own database file.
-}
module SqliteReadOnlyTests (tests) where

import Control.Exception (bracket_)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.List (isInfixOf, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Database.SQLite.Simple as Simple
import Prod.Tracer (silent)
import System.Directory (copyFile, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.User (getEffectiveUserID)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), SqliteSharing (..), SqliteToolboxDescription (..), SqliteVersioningConfig (..), keepAllSnapshots)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox

tests :: TestTree
tests =
    testGroup
        "SQLite read-only toolbox"
        [ testGroup
            "nothing is written, and the refusal says what works"
            [ testCase (Text.unpack label) $
                forM_ ["DELETE", "WAL"] $ \journal ->
                    withShop journal $ \dir -> do
                        box <- open (SqliteReadOnly (dir </> "db.sqlite"))
                        before <- databaseFiles dir
                        message <- failed box (Text.replace "$DIR" (Text.pack dir) sql)
                        message `says` "this database is read-only"
                        message `says` "SELECT sql FROM sqlite_master"
                        databaseFiles dir >>= (@?= before)
                        -- and the next call is as protected, and still reads
                        _ <- failed box "WITH x AS (SELECT 1) DELETE FROM t"
                        values box >>= (@?= [1, 2, 3])
                        databaseFiles dir >>= (@?= before)
            | (label, sql) <- writes
            ]
        , testCase "what a read-only connection has for itself does not outlive a call, and failed calls neither" $
            withShop "DELETE" $ \dir -> do
                box <- open (SqliteReadOnly (dir </> "db.sqlite"))
                mapM_ (failed box) ["BEGIN", "SAVEPOINT s", "SELECT 1; COMMIT; DELETE FROM t", "SELECT nope", "BEGIN; DELETE FROM t; COMMIT"]
                r <- ok box "BEGIN; SELECT count(*) FROM t; COMMIT"
                resultRows r @?= [[Aeson.Number 3]]
                Simple.withConnection (dir </> "db.sqlite") $ \other -> Simple.execute_ other "INSERT INTO t (a) VALUES (4)"
                values box >>= (@?= [1, 2, 3, 4])
        , testCase "statements that only read run, whatever their first word" $
            forM_ [readOnly, versioned] $ \kind ->
                withShop "WAL" $ \dir -> do
                    box <- open (kind dir)
                    forM_ reads' $ \(sql, expected) -> do
                        r <- ok box sql
                        resultVersionHandle r @?= Nothing
                        assertBool (Text.unpack sql <> ": " <> show (resultRows r)) (expected `isInfixOf` show (resultRows r))
                    doesFileExist (dir </> "versions") >>= (@?= False)
        , testCase "a missing database file is not created, and the error names it" $
            withSystemTempDirectory "sqlite-ro" $ \dir -> do
                r <- initializeToolbox silent (describe (SqliteReadOnly (dir </> "typo.sqlite")))
                case r of
                    Left message -> message @?= "Failed to open read-only database: there is no database file " <> (dir </> "typo.sqlite") <> ", and a database that is only read isn't created"
                    Right _ -> assertFailure "a toolbox on no file"
                listDirectory dir >>= (@?= [])
        , testCase "a file that is no database is an error" $
            withSystemTempDirectory "sqlite-ro" $ \dir -> do
                writeFile (dir </> "db.sqlite") (replicate 200 'x')
                r <- initializeToolbox silent (describe (readOnly dir))
                either (const (pure ())) (const (assertFailure "a toolbox on no database")) r
        , testCase "a file or directory without write permission is read, in both journal modes" $
            forM_ ["DELETE", "WAL"] $ \journal ->
                forM_ [("db ?#%41.sqlite", False), ("db ?#%41.sqlite", True)] $ \(name, wholeDirectory) ->
                    withShopAt name journal $ \dir -> do
                        root <- (== 0) <$> getEffectiveUserID
                        unless root $ do
                            setFileMode (dir </> name) 0o444
                            bracket_
                                (if wholeDirectory then setFileMode dir 0o555 else pure ())
                                (setFileMode dir 0o755)
                                $ do
                                    box <- open (SqliteReadOnly (dir </> name))
                                    values box >>= (@?= [1, 2, 3])
                                    message <- failed box "WITH x AS (SELECT 1) DELETE FROM t"
                                    message `says` "read-only"
        , testCase "a database that a program left unfinished is an error that says so, not half its data" $
            forM_ [("DELETE", "-journal", False), ("WAL", "-wal", True)] $ \(journal, suffix, lockDirectory) ->
                withShop journal $ \dir -> withSystemTempDirectory "sqlite-ro-left" $ \left -> do
                    root <- (== 0) <$> getEffectiveUserID
                    unless (root && lockDirectory) $ do
                        Simple.withConnection (dir </> "db.sqlite") $ \writer -> do
                            Simple.execute_ writer "PRAGMA cache_size = 1"
                            Simple.execute_ writer "BEGIN"
                            Simple.execute_ writer "WITH RECURSIVE n (i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 20000) INSERT INTO t (a) SELECT i FROM n"
                            forM_ ["", suffix] $ \end -> copyFile (dir </> "db.sqlite" <> end) (left </> "db.sqlite" <> end)
                            Simple.execute_ writer "ROLLBACK"
                        bracket_ (when lockDirectory (setFileMode left 0o555)) (setFileMode left 0o755) $ do
                            r <- initializeToolbox silent (describe (readOnly left))
                            either ((`says` "holds changes of a program that didn't finish") . Text.pack) (const (assertFailure "it was read")) r
                        -- something that may write it settles it
                        _ <- open (SqliteReadWrite (left </> "db.sqlite")) >>= values
                        box <- open (readOnly left)
                        values box >>= (@?= [1, 2, 3])
        , testCase "what another connection writes meanwhile is seen, also before it is checkpointed" $
            withShop "WAL" $ \dir -> do
                box <- open (readOnly dir)
                Simple.withConnection (dir </> "db.sqlite") $ \other -> do
                    Simple.execute_ other "INSERT INTO t (a) VALUES (4)"
                    values box >>= (@?= [1, 2, 3, 4])
                    Simple.execute_ other "INSERT INTO t (a) VALUES (5)"
                    values box >>= (@?= [1, 2, 3, 4, 5])
        , testCase "versioned: no form of a write reaches the database file or an earlier version" $
            forM_ ["DELETE", "WAL"] $ \journal ->
                withShop journal $ \dir -> do
                    box <- open (versioned dir)
                    before <- databaseFiles dir
                    first <- ok box "WITH x AS (SELECT 1) DELETE FROM t WHERE a IN (SELECT * FROM x)"
                    assertBool "a version" (resultVersionHandle first /= Nothing)
                    values box >>= (@?= [2, 3])
                    second <- ok box "SELECT 1; /* and */ WITH x AS (SELECT 2) UPDATE t SET a = 9 WHERE a IN (SELECT * FROM x)"
                    assertBool "another version" (resultVersionHandle second /= resultVersionHandle first)
                    values box >>= (@?= [9, 3])
                    old <- executeQuery silent box context (SqliteQueryInput "SELECT a FROM t ORDER BY id" (RestoreSnapshot <$> resultVersionHandle first))
                    fmap resultRows old @?= Right [[Aeson.Number 2], [Aeson.Number 3]]
                    databaseFiles dir >>= (@?= before)
        , testCase "versioned: PRAGMA user_version still gives the state before the first write a handle" $
            withShop "DELETE" $ \dir -> do
                box <- open (versioned dir)
                forM_ ["PRAGMA user_version", "/* x */ pragma main.User_Version;"] $ \sql -> do
                    r <- ok box sql
                    resultRows r @?= [[Aeson.Number 7]]
                    assertBool "a version" (resultVersionHandle r /= Nothing)
        ]
  where
    readOnly dir = SqliteReadOnly (dir </> "db.sqlite")
    versioned dir = SqliteVersioned SharingConversation (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots

-- | Each is refused. @$DIR@ is the directory of the database.
writes :: [(Text, Text)]
writes =
    [ (sql, sql)
    | sql <-
        [ "DELETE FROM t"
        , "WITH x AS (SELECT 1) DELETE FROM t WHERE a IN (SELECT * FROM x)"
        , "with x as (select 1) insert into t (a) select 9 from x returning id"
        , "WITH x AS (SELECT 1) UPDATE t SET a = 9"
        , "WITH x AS (SELECT 1) REPLACE INTO t (id, a) VALUES (1, 9)"
        , "/* SELECT */ DELETE FROM t"
        , "-- SELECT\nDROP TABLE t"
        , "SELECT 1; WITH x AS (SELECT 1) DELETE FROM t"
        , "SELECT ';'; SELECT 2; DROP TABLE t"
        , "CREATE TABLE u (a)"
        , "CREATE INDEX i ON t (a)"
        , "ALTER TABLE t ADD COLUMN b"
        , "CREATE TEMP TABLE u AS SELECT * FROM t"
        , "CREATE TEMP VIEW v AS SELECT * FROM t"
        , "CREATE VIRTUAL TABLE temp.w USING fts5(a)"
        , "ANALYZE"
        , "REINDEX"
        , "VACUUM"
        , "VACUUM INTO '$DIR/copy.sqlite'"
        , "ATTACH '$DIR/other.sqlite' AS other"
        , "ATTACH 'file:$DIR/other.sqlite?mode=rwc' AS other; CREATE TABLE other.u (a)"
        , "DETACH main"
        , "PRAGMA journal_mode = DELETE"
        , "PRAGMA journal_mode = WAL"
        , "PRAGMA user_version = 8"
        , "PRAGMA user_version(8)"
        , "PRAGMA main.application_id = 8"
        , "PRAGMA query_only = 0"
        , "PRAGMA query_only = 0; DELETE FROM t"
        , "PRAGMA writable_schema = ON"
        , "PRAGMA foreign_keys = OFF"
        , "PRAGMA wal_checkpoint(TRUNCATE)"
        , "PRAGMA optimize"
        , "PRAGMA incremental_vacuum"
        , "PRAGMA temp_store_directory = '$DIR'"
        , "SELECT * FROM pragma_optimize"
        , "SELECT load_extension('$DIR/x.so')"
        , -- a SELECT that writes: SQLite says that the statement only reads
          "SELECT optimize(old_words) FROM old_words LIMIT 1"
        , "INSERT INTO words (words) VALUES ('optimize')"
        , "EXPLAIN DELETE FROM t"
        ]
    ]

-- | Each runs, and its rows hold this text.
reads' :: [(Text, String)]
reads' =
    [ ("PRAGMA table_info(t)", "INTEGER")
    , ("pragma main.table_info('t')", "INTEGER")
    , ("PRAGMA table_xinfo(t)", "INTEGER")
    , ("PRAGMA table_list", "child")
    , ("PRAGMA index_list(child)", "by_t")
    , ("PRAGMA index_info(by_t)", "t_id")
    , ("PRAGMA foreign_key_list(child)", "t_id")
    , ("PRAGMA foreign_key_check", "")
    , ("PRAGMA quick_check(t)", "ok")
    , ("PRAGMA integrity_check(child)", "ok")
    , ("PRAGMA application_id", "0")
    , ("PRAGMA page_count", "Number")
    , ("PRAGMA database_list", "main")
    , ("PRAGMA encoding", "UTF-8")
    , ("SELECT name FROM pragma_table_info('t') WHERE pk = 0", "a")
    , ("SELECT m.name, c.name FROM sqlite_master m, pragma_table_info(m.name) c WHERE m.type = 'table'", "t_id")
    , ("EXPLAIN QUERY PLAN SELECT * FROM t WHERE id = 1", "SEARCH t")
    , ("EXPLAIN SELECT 1", "Goto")
    , ("-- the shops\nSELECT 5", "5.0")
    , ("VALUES (6)", "6.0")
    , ("WITH RECURSIVE n (i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 4) SELECT sum(i) FROM n", "10.0")
    , ("SELECT a FROM v", "2.0")
    , ("SELECT rowid FROM words WHERE words MATCH 'blue'", "1.0")
    , ("SELECT snippet(old_words) FROM old_words WHERE old_words MATCH 'red'", "red")
    , ("SELECT value FROM json_each('[8]')", "8.0")
    , ("SELECT name FROM dbstat LIMIT 1", "sqlite_schema")
    , ("PRAGMA table_info(t); SELECT max(a) FROM t", "3.0")
    ]

{- | A directory with a database whose table @t@ holds 1, 2 and 3, and another
database. The journal mode is that of the file.
-}
withShop :: Text -> (FilePath -> IO a) -> IO a
withShop = withShopAt "db.sqlite"

withShopAt :: FilePath -> Text -> (FilePath -> IO a) -> IO a
withShopAt name journal act =
    withSystemTempDirectory "sqlite-ro" $ \dir -> do
        writeDatabase (dir </> name) $
            [ "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
            , "INSERT INTO t (a) VALUES (1), (2), (3)"
            , "CREATE TABLE child (t_id INTEGER REFERENCES t (id))"
            , "CREATE INDEX by_t ON child (t_id)"
            , "CREATE VIEW v AS SELECT a FROM t"
            , "CREATE VIRTUAL TABLE words USING fts5(word)"
            , "INSERT INTO words VALUES ('blue')"
            , "CREATE VIRTUAL TABLE old_words USING fts4(word)"
            , "INSERT INTO old_words VALUES ('red')"
            , "INSERT INTO old_words VALUES ('green')"
            , "PRAGMA user_version = 7"
            ]
        writeDatabase (dir </> "other.sqlite") ["CREATE TABLE o (a)"]
        act dir
  where
    writeDatabase path statements =
        Simple.withConnection path $ \conn -> do
            _ <- Simple.query_ conn (Simple.Query ("PRAGMA journal_mode = " <> journal)) :: IO [Simple.Only Text]
            mapM_ (Simple.execute_ conn) statements

{- | The files of the directory with their bytes. Without the files beside a
database in WAL mode, which a reader makes too; but no @-wal@ may hold anything.
-}
databaseFiles :: FilePath -> IO [(FilePath, BS.ByteString)]
databaseFiles dir = do
    names <- filter (`notElem` ["versions"]) . sort <$> listDirectory dir
    files <- forM names $ \name -> (,) name <$> BS.readFile (dir </> name)
    pure [f | f@(name, bytes) <- files, not ("-shm" `isInfixOf` name), not ("-wal" `isInfixOf` name && BS.null bytes)]

open :: SqliteVersioningConfig -> IO Toolbox
open versioning = initializeToolbox silent (describe versioning) >>= either assertFailure pure

describe :: SqliteVersioningConfig -> SqliteToolboxDescription
describe versioning =
    SqliteToolboxDescription
        { sqliteToolboxName = "shop"
        , sqliteToolboxDescription = "The shop."
        , sqliteToolboxVersioning = versioning
        , sqliteToolboxActivation = Nothing
        }

ok :: Toolbox -> Text -> IO QueryResult
ok box sql = executeQuery silent box context (SqliteQueryInput sql Nothing) >>= either (\e -> assertFailure (Text.unpack sql <> ": " <> show e)) pure

failed :: Toolbox -> Text -> IO Text
failed box sql =
    executeQuery silent box context (SqliteQueryInput sql Nothing)
        >>= either (pure . queryErrorText) (\r -> assertFailure (Text.unpack sql <> ": " <> show r))

values :: Toolbox -> IO [Integer]
values box = do
    r <- ok box "SELECT a FROM t ORDER BY id"
    pure [round n | [Aeson.Number n] <- resultRows r]

says :: Text -> Text -> Assertion
text `says` part = assertBool (Text.unpack part <> " is not in: " <> Text.unpack text) (part `Text.isInfixOf` text)

context :: ToolExecutionContext
context = mkMinimalContext (SessionId (uuid 1)) (ConversationId (uuid 1)) (TurnId (uuid 2)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
