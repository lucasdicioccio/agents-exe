{-# LANGUAGE OverloadedStrings #-}

{- | Each call of the SQLite query tool has a connection of its own: what one
session sets there (a pragma, an attached file, a temporary table) is not there
for the next call, of another session or its own.
-}
module SqliteOwnConnectionTests (tests) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Data.Word (Word32)
import qualified Database.SQLite.Simple as Simple
import Prod.Tracer (silent)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), SqliteSharing (..), SqliteToolboxDescription (..), SqliteVersioningConfig (..), keepAllSnapshots)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox

tests :: TestTree
tests =
    testGroup
        "SQLite query tool: nothing of a call's connection is there for the next"
        [ writable "query_only of one session doesn't stop the writes of another, nor its own" $ \_ box -> do
            _ <- ok box 1 "PRAGMA query_only = ON"
            _ <- ok box 2 "INSERT INTO t VALUES (2)"
            _ <- ok box 1 "INSERT INTO t VALUES (3)"
            rows box 1 "SELECT a FROM t ORDER BY a" >>= (@?= [1, 2, 3])
        , writable "an attached file is there for the rest of its call only" $ \dir box -> do
            let attach = "ATTACH '" <> Text.pack (dir </> "other.sqlite") <> "' AS o"
            _ <- ok box 1 (attach <> "; CREATE TABLE o.u (b); INSERT INTO o.u SELECT a + 6 FROM t")
            Simple.withConnection (dir </> "other.sqlite") (\c -> Simple.query_ c "SELECT b FROM u") >>= (@?= [Simple.Only (7 :: Int)])
            forM_ [1, 2] $ \session -> do
                rows box session "SELECT count(*) FROM pragma_database_list WHERE name = 'o'" >>= (@?= [0])
                failed box session "SELECT b FROM o.u" >>= (`says` "no such table")
            rows box 2 (attach <> "; SELECT b FROM o.u") >>= (@?= [7])
        , writable "temporary tables, views and triggers end with their call" $ \_ box -> do
            rows box 1 "CREATE TEMP TABLE x AS SELECT 5 AS b; SELECT b FROM x" >>= (@?= [5])
            _ <- ok box 1 "CREATE TEMP VIEW t AS SELECT 99 AS a"
            _ <- ok box 1 "CREATE TEMP TRIGGER tr AFTER INSERT ON main.t BEGIN DELETE FROM t; END"
            forM_ [1, 2] $ \session -> do
                failed box session "SELECT b FROM x" >>= (`says` "no such table")
                rows box session "SELECT count(*) FROM temp.sqlite_master" >>= (@?= [0])
            _ <- ok box 2 "INSERT INTO t VALUES (2)"
            rows box 1 "SELECT a FROM t ORDER BY a" >>= (@?= [1, 2])
        , writable "last_insert_rowid() and changes() are those of the call" $ \_ box -> do
            rows box 1 "INSERT INTO t VALUES (2); SELECT last_insert_rowid()" >>= (@?= [2])
            rows box 2 "SELECT last_insert_rowid() + changes() + total_changes()" >>= (@?= [0])
        , writable "other pragmas are back to what they were, foreign keys stay on" $ \_ box -> do
            let settings =
                    [ ("case_sensitive_like = ON", "SELECT 'a' LIKE 'A'")
                    , ("cache_size = 17", "PRAGMA cache_size")
                    , ("synchronous = OFF", "PRAGMA synchronous")
                    , ("busy_timeout = 1", "PRAGMA busy_timeout")
                    , ("recursive_triggers = ON", "PRAGMA recursive_triggers")
                    ]
            forM_ settings $ \(setting, reading) -> do
                before <- rows box 2 reading
                _ <- ok box 1 ("PRAGMA " <> setting)
                rows box 2 reading >>= (@?= before)
                rows box 1 reading >>= (@?= before)
            rows box 1 "PRAGMA foreign_keys" >>= (@?= [1])
        , writable "a pragma that sets something for the whole program is refused, and reads" $ \_ box -> do
            forM_ ["hard_heap_limit = 100000", "main.soft_heap_limit(5)", "/* x */ \"temp_store_directory\" = '/'"] $ \setting -> do
                failed box 1 ("PRAGMA " <> setting) >>= (`says` "whole program")
                failed box 1 ("INSERT INTO t VALUES (2); PRAGMA " <> setting) >>= (`says` "statement 2 failed")
            rows box 1 "PRAGMA hard_heap_limit" >>= (@?= [0])
            rows box 1 "SELECT a FROM t" >>= (@?= [1])
        , testCase "read-write: what is in the file stays, the journal mode included" $
            withBox readWrite $ \dir box -> do
                _ <- ok box 1 "PRAGMA user_version = 4"
                rows box 2 "PRAGMA user_version" >>= (@?= [4])
                journal box >>= (@?= [[Aeson.String "wal"]])
                _ <- ok box 1 "PRAGMA journal_mode = DELETE"
                _ <- ok box 2 "INSERT INTO t VALUES (2)"
                journal box >>= (@?= [[Aeson.String "delete"]])
                Simple.withConnection (dir </> "db.sqlite") onDisk >>= (@?= [1, 2])
        , testCase "read-write: VACUUM works, alone in its call" $
            withBox readWrite $ \_ box -> ok box 1 "VACUUM" >> rows box 1 "SELECT a FROM t" >>= (@?= [1])
        , testCase "read-write: calls of many sessions at once, and another program that writes" $
            withBox readWrite $ \dir box -> do
                Simple.withConnection (dir </> "db.sqlite") $ \other -> do
                    Simple.execute_ other "PRAGMA busy_timeout = 5000"
                    forConcurrently_ [0 .. 8] $ \session ->
                        forM_ [1 .. 10 :: Int] $ \_ ->
                            if session == 0
                                then Simple.execute_ other "INSERT INTO t VALUES (2)"
                                else () <$ ok box session "INSERT INTO t VALUES (2)"
                    length <$> onDisk other >>= (@?= 91)
        , testCase "read-write: a deleted file is an error and stays deleted, one put in its place is used" $
            withBox readWrite $ \dir box -> do
                let file = dir </> "db.sqlite"
                Simple.withConnection (dir </> "new.sqlite") $ \c -> do
                    Simple.execute_ c "CREATE TABLE t (a INTEGER)"
                    Simple.execute_ c "INSERT INTO t VALUES (8)"
                removeFile file
                failed box 1 "INSERT INTO t VALUES (2)" >>= (`says` "is gone")
                doesFileExist file >>= (@?= False)
                renameFile (dir </> "new.sqlite") file
                rows box 1 "SELECT a FROM t" >>= (@?= [8])
        , testCase "read-write: a missing file is created when the toolbox starts" $
            withSystemTempDirectory "sqlite-own" $ \dir -> do
                box <- start (SqliteReadWrite (dir </> "fresh.sqlite"))
                doesFileExist (dir </> "fresh.sqlite") >>= (@?= True)
                _ <- ok box 1 "CREATE TABLE t (a)"
                rows box 2 "SELECT count(*) FROM t" >>= (@?= [0])
        , testCase "read-write: a database in memory keeps its content, and each toolbox has its own" $
            forM_ [":memory:", "", "file::memory:", "file:own?mode=memory&cache=shared", "file:/own-test?vfs=memdb"] $ \name -> do
                box <- start (SqliteReadWrite name)
                _ <- ok box 1 "CREATE TABLE t (a); INSERT INTO t VALUES (1); CREATE TEMP TABLE x (b)"
                _ <- ok box 1 "PRAGMA query_only = ON"
                _ <- ok box 2 "INSERT INTO t VALUES (2)"
                _ <- ok box 2 "VACUUM"
                failed box 1 "SELECT * FROM x" >>= (`says` "no such table")
                rows box 1 "SELECT a FROM t ORDER BY a" >>= (@?= [1, 2])
                other <- start (SqliteReadWrite ":memory:")
                failed other 1 "SELECT a FROM t" >>= (`says` "no such table")
        , testCase "read-write: a file named by a URI" $
            withSystemTempDirectory "sqlite-own" $ \dir ->
                forM_ ["", "?mode=rwc"] $ \mode -> do
                    box <- start (SqliteReadWrite ("file:" <> dir </> "uri.sqlite" <> mode))
                    _ <- ok box 1 "DROP TABLE IF EXISTS t; CREATE TABLE t (a); INSERT INTO t VALUES (1)"
                    Simple.withConnection (dir </> "uri.sqlite") onDisk >>= (@?= [1])
        ]
  where
    writable name act = testCase name $ mapM_ (`withBox` act) [readWrite, versioned]
    readWrite dir = SqliteReadWrite (dir </> "db.sqlite")
    -- one chain of versions for all sessions, as the file is for a read-write one
    versioned dir = SqliteVersioned SharingGlobal (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots
    journal box = resultRows <$> ok box 1 "PRAGMA journal_mode"

-- | A toolbox of this kind on a database whose table @t@ holds 1.
withBox :: (FilePath -> SqliteVersioningConfig) -> (FilePath -> Toolbox -> IO ()) -> IO ()
withBox kind act =
    withSystemTempDirectory "sqlite-own" $ \dir -> do
        Simple.withConnection (dir </> "db.sqlite") $ \conn -> do
            Simple.execute_ conn "CREATE TABLE t (a INTEGER)"
            Simple.execute_ conn "INSERT INTO t VALUES (1)"
        start (kind dir) >>= act dir

start :: SqliteVersioningConfig -> IO Toolbox
start versioning =
    initializeToolbox
        silent
        SqliteToolboxDescription
            { sqliteToolboxName = "shop"
            , sqliteToolboxDescription = "The shop."
            , sqliteToolboxVersioning = versioning
            , sqliteToolboxActivation = Nothing
            }
        >>= either assertFailure pure

-- | A call of the session with this number.
call :: Toolbox -> Word32 -> Text -> IO (Either QueryError QueryResult)
call box session sql = executeQuery silent box (context session) (SqliteQueryInput sql Nothing)

ok :: Toolbox -> Word32 -> Text -> IO QueryResult
ok box session sql = call box session sql >>= either (\e -> assertFailure (Text.unpack sql <> ": " <> show e)) pure

failed :: Toolbox -> Word32 -> Text -> IO Text
failed box session sql = call box session sql >>= either (pure . queryErrorText) (\r -> assertFailure (Text.unpack sql <> ": " <> show r))

-- | The numbers of the first column.
rows :: Toolbox -> Word32 -> Text -> IO [Integer]
rows box session sql = do
    r <- ok box session sql
    pure [round n | Aeson.Number n : _ <- resultRows r]

onDisk :: Simple.Connection -> IO [Int]
onDisk conn = map Simple.fromOnly <$> Simple.query_ conn "SELECT a FROM t ORDER BY a"

says :: Text -> Text -> Assertion
text `says` part = assertBool (Text.unpack part <> " is not in: " <> Text.unpack text) (part `Text.isInfixOf` text)

context :: Word32 -> ToolExecutionContext
context session = mkMinimalContext (SessionId (uuid session)) (ConversationId (uuid session)) (TurnId (uuid 100)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
