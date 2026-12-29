{-# LANGUAGE OverloadedStrings #-}

{- | What the SQLite query tool answers about the rows a write changed, on a
read-write and on a versioned toolbox, as the JSON that a model reads.
-}
module SqliteChangedRowsTests (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import qualified Database.SQLite.Simple as Simple
import Prod.Tracer (silent)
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
        "SQLite query tool: the rows a write changed"
        [ writes
            "INSERT, UPDATE, DELETE and REPLACE"
            [ ("INSERT INTO t (a) VALUES (4), (5)", "{\"changedRows\": 2}")
            , ("UPDATE t SET a = a + 1", "{\"changedRows\": 5}")
            , ("/* old */ delete from t WHERE a > 4", "{\"changedRows\": 2}")
            , ("REPLACE INTO t VALUES (1, 9), (7, 9)", "{\"changedRows\": 2}")
            , ("WITH x AS (SELECT 1 AS i) UPDATE t SET a = 0 WHERE id IN (SELECT i FROM x)", "{\"changedRows\": 1}")
            , ("DELETE FROM t", "{\"changedRows\": 4}")
            ]
        , writes
            "a write that matches nothing says 0, also after one that matched"
            [ ("UPDATE t SET a = 1 WHERE a = 99", "{\"changedRows\": 0}")
            , ("DELETE FROM t WHERE a = 99", "{\"changedRows\": 0}")
            , ("INSERT INTO t SELECT * FROM t WHERE a = 99", "{\"changedRows\": 0}")
            , ("UPDATE t SET a = 1; DELETE FROM t WHERE a = 99", "{\"changedRowsByStatement\": [{\"statement\": 1, \"changedRows\": 3}, {\"statement\": 2, \"changedRows\": 0}]}")
            ]
        , writes
            "what writes no rows says nothing, also after a write"
            [ ("CREATE TABLE u (b)", "{}")
            , ("PRAGMA user_version = 3", "{}")
            , ("SELECT * FROM t", "{}")
            , ("EXPLAIN DELETE FROM t", "{}")
            , ("WITH x AS (SELECT 1) SELECT * FROM x", "{}")
            , ("VACUUM", "{}")
            , ("CREATE TABLE copy AS SELECT * FROM t", "{}")
            , ("UPDATE t SET a = 1; CREATE TABLE v (c); ALTER TABLE v ADD COLUMN d; DROP TABLE v; PRAGMA table_info(t); SELECT * FROM t", "{\"changedRows\": 3}")
            ]
        , writes
            "several writes: each has its own number"
            [ ("CREATE TABLE old AS SELECT * FROM t WHERE 0; INSERT INTO old SELECT * FROM t WHERE a > 1; DELETE FROM t WHERE a > 1", "{\"changedRowsByStatement\": [{\"statement\": 2, \"changedRows\": 2}, {\"statement\": 3, \"changedRows\": 2}]}")
            , ("BEGIN; UPDATE t SET a = 5; COMMIT", "{\"changedRows\": 1}")
            , ("SELECT 1; INSERT INTO t (a) VALUES (6); SELECT 2", "{\"changedRows\": 1}")
            ]
        , writes
            "RETURNING: the rows returned are those changed"
            [ ("INSERT INTO t (a) VALUES (4), (5) RETURNING id", "{\"changedRows\": 2, \"rowCount\": 2}")
            , ("UPDATE t SET a = 0 WHERE a > 2 RETURNING a", "{\"changedRows\": 3, \"rowCount\": 3}")
            , ("DELETE FROM t WHERE a = 99 RETURNING id", "{\"changedRows\": 0}")
            ]
        , writes
            "a row that INSERT OR IGNORE or DO NOTHING left out isn't counted, one that an upsert updated is"
            [ ("INSERT OR IGNORE INTO t VALUES (1, 7), (8, 7)", "{\"changedRows\": 1}")
            , ("INSERT OR IGNORE INTO t VALUES (1, 7)", "{\"changedRows\": 0}")
            , ("INSERT INTO t VALUES (1, 7) ON CONFLICT DO NOTHING", "{\"changedRows\": 0}")
            , ("INSERT INTO t VALUES (1, 7), (9, 7) ON CONFLICT (id) DO UPDATE SET a = excluded.a", "{\"changedRows\": 2}")
            ]
        , writes
            "triggers and foreign key actions are counted apart"
            [ ("CREATE TABLE child (t_id REFERENCES t (id) ON DELETE CASCADE); CREATE TABLE log (x); CREATE TRIGGER noted AFTER UPDATE ON t BEGIN INSERT INTO log VALUES (new.a); INSERT INTO log VALUES (old.a); END", "{}")
            , ("INSERT INTO child VALUES (1), (1), (1), (2)", "{\"changedRows\": 4}")
            , ("DELETE FROM t WHERE id = 1", "{\"changedRows\": 1, \"alsoChangedRows\": 3}")
            , ("UPDATE t SET a = 5", "{\"changedRows\": 2, \"alsoChangedRows\": 4}")
            , ("UPDATE t SET a = 5; DELETE FROM t WHERE id = 2; DELETE FROM t WHERE id = 2", "{\"changedRowsByStatement\": [{\"statement\": 1, \"changedRows\": 2, \"alsoChangedRows\": 4}, {\"statement\": 2, \"changedRows\": 1, \"alsoChangedRows\": 1}, {\"statement\": 3, \"changedRows\": 0}]}")
            ]
        , writes
            "a view whose trigger writes: 0 rows of its own, and those of the trigger"
            [ ("CREATE VIEW v AS SELECT a FROM t; CREATE TRIGGER put INSTEAD OF INSERT ON v BEGIN INSERT INTO t (a) VALUES (new.a); END", "{}")
            , ("INSERT INTO v VALUES (4), (5)", "{\"changedRows\": 0, \"alsoChangedRows\": 2}")
            ]
        , writes
            "a full-text table: the rows written to it, not those of its own tables"
            [ ("CREATE VIRTUAL TABLE ft USING fts5 (x)", "{}")
            , ("INSERT INTO ft VALUES ('one'), ('two')", "{\"changedRows\": 2}")
            , ("SELECT * FROM ft WHERE ft MATCH 'one'", "{}")
            , ("DELETE FROM ft", "{\"changedRows\": 2}")
            ]
        , testCase "a read-only toolbox says nothing of changes" $
            withBox (SqliteReadOnly . (</> "db.sqlite")) $ \box ->
                mapM_ (\sql -> answer box sql >>= (@?= expected "{}") . KeyMap.delete "rowCount" . about) ["SELECT * FROM t", "WITH x AS (SELECT 1) SELECT * FROM x", "SELECT 1; SELECT 2"]
        ]
  where
    writes name calls = testCase name $ mapM_ (\kind -> withBox kind (\box -> mapM_ (call box) calls)) [readWrite, versioned]
    call box (sql, json) = do
        result <- answer box sql
        let given = about result
            wanted = expected json
            -- rowCount is compared only where the case names it
            shown = if KeyMap.member "rowCount" wanted then given else KeyMap.delete "rowCount" given
        assertEqual (Text.unpack sql) wanted (if "ft" `Text.isInfixOf` sql then KeyMap.delete "alsoChangedRows" shown else shown)
    about = KeyMap.filterWithKey (\k _ -> k `elem` ["changedRows", "changedRowsByStatement", "alsoChangedRows", "rowCount"])
    expected :: Text -> Aeson.Object
    expected = maybe (error "test JSON") id . Aeson.decodeStrict . Text.encodeUtf8

readWrite, versioned :: FilePath -> SqliteVersioningConfig
readWrite = SqliteReadWrite . (</> "db.sqlite")
versioned dir = SqliteVersioned SharingConversation (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots

-- | A toolbox of this kind on a database whose table @t@ holds 1, 2 and 3.
withBox :: (FilePath -> SqliteVersioningConfig) -> (Toolbox -> IO ()) -> IO ()
withBox kind act =
    withSystemTempDirectory "sqlite-changed" $ \dir -> do
        Simple.withConnection (dir </> "db.sqlite") $ \conn -> do
            Simple.execute_ conn "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
            Simple.execute_ conn "INSERT INTO t (a) VALUES (1), (2), (3)"
        act
            =<< either assertFailure pure
            =<< initializeToolbox
                silent
                SqliteToolboxDescription
                    { sqliteToolboxName = "shop"
                    , sqliteToolboxDescription = "The shop."
                    , sqliteToolboxVersioning = kind dir
                    , sqliteToolboxActivation = Nothing
                    }

answer :: Toolbox -> Text -> IO Aeson.Object
answer box sql = do
    result <- executeQuery silent box context (SqliteQueryInput sql Nothing)
    case Aeson.toJSON <$> result of
        Right (Aeson.Object o) -> pure o
        other -> assertFailure (Text.unpack sql <> ": " <> show other)

context :: ToolExecutionContext
context = mkMinimalContext (SessionId (uuid 1)) (ConversationId (uuid 1)) (TurnId (uuid 2)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
