{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What the description of the SQLite query tool tells a model is how the
tool behaves, for each kind of database: the statements it suggests run, and
what it warns of happens. When a behaviour changes, its sentence has to
change too.
-}
module SqliteQueryDescriptionTests (tests) where

import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), SqliteSharing (..), SqliteToolboxDescription (..), SqliteVersionHandle, SqliteVersioningConfig (..), keepAllSnapshots)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerSqliteTool)
import System.Agents.ToolSchema (ToolDescription (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox hiding (ToolDescription (..))

tests :: TestTree
tests =
    testGroup
        "SQLite query tool: description and behaviour agree"
        [ testCase "each kind starts with the agent file's text and shows how to see the tables" $
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    text <- described box
                    assertBool (Text.unpack text) ("The shop. " `Text.isPrefixOf` text)
                    text `says` "SELECT sql FROM sqlite_master"
                    r <- query box "SELECT sql FROM sqlite_master"
                    fmap resultRows r @?= Right [[Aeson.String "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"]]
                )
                [readOnly, readWrite, versioned]
        , testCase "read-only: what the description and the refusals name runs, and a write is refused" $
            withBox readOnly $ \box -> do
                text <- described box
                text `says` "only what reads runs, such as SELECT, WITH ... SELECT, EXPLAIN or PRAGMA table_info(t)"
                let runs sql = right =<< query box sql
                mapM_ runs ["-- all\nSELECT * FROM t", "WITH x AS (SELECT 1) SELECT * FROM x", "EXPLAIN SELECT 1", "PRAGMA table_info(t)"]
                let refusal sql =
                        query box sql >>= \r -> case r of
                            Left (SqlError msg) -> msg `says` "read-only" >> msg `says` "SELECT sql FROM sqlite_master" >> pure msg
                            other -> assertFailure (show other)
                mapM_ refusal ["DELETE FROM t", "WITH x AS (SELECT 1) DELETE FROM t"]
                pragmas <- refusal "PRAGMA user_version = 3"
                pragmas `says` "PRAGMA user_version is refused"
                pragmas `says` "such as table_info(t), index_list(t), foreign_key_list(t) or user_version"
                mapM_ runs ["PRAGMA index_list(t)", "PRAGMA foreign_key_list(t)", "PRAGMA user_version"]
        , testCase "only a versioned database speaks of versions, only one that can be written of writes" $ do
            withBox readOnly $ \box -> described box >>= \t -> mapM_ (t `omits`) ["RETURNING", "changedRows", "versionHandle"]
            withBox readWrite $ \box -> described box >>= \t -> t `says` "RETURNING" >> t `omits` "versionHandle"
            withBox versioned $ \box -> described box >>= \t -> mapM_ (t `says`) ["RETURNING", "versionHandle"]
        , testCase "of several statements all run or none does, and the rows are those of the last that returns any" $ do
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    text <- described box
                    text `says` "when one fails, the call is an error and nothing of it is kept"
                    _ <- right =<< query box "INSERT INTO t (a) VALUES (7); DELETE FROM t WHERE a = 1"
                    values box >>= (@?= [2, 7])
                    failed <- query box "DELETE FROM t; SELECT nope"
                    either (const (pure ())) (assertFailure . show) failed
                    values box >>= (@?= [2, 7])
                )
                [readWrite, versioned]
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    described box >>= (`says` "rows has those of the last one that returns any, and earlierResults those of the others")
                    r <- right =<< query box "SELECT 1; SELECT 2"
                    resultRows r @?= [[Aeson.Number 2]]
                    map statementRows (resultEarlier r) @?= [[[Aeson.Number 1]]]
                )
                [readOnly, readWrite, versioned]
        , testCase "what a call sets on its connection ends with it" $
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    described box >>= (`says` "a temporary table, an ATTACH, a PRAGMA setting and last_insert_rowid() end with the call")
                    _ <- right =<< query box "CREATE TEMP TABLE x AS SELECT 1; INSERT INTO t (a) VALUES (3); PRAGMA query_only = ON"
                    query box "SELECT * FROM x" >>= either (const (pure ())) (assertFailure . show)
                    r <- right =<< query box "SELECT last_insert_rowid()"
                    resultRows r @?= [[Aeson.Number 0]]
                )
                [readWrite, versioned]
        , testCase "foreign keys are enforced, and a table is copied with CREATE TABLE ... AS" $
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    text <- described box
                    text `says` "Foreign keys are enforced"
                    text `says` "CREATE TABLE b AS SELECT * FROM a"
                    mapM_ (\sql -> right =<< query box sql) ["CREATE TABLE child (t_id INTEGER REFERENCES t (id))", "INSERT INTO child VALUES (1)", "CREATE TABLE copy AS SELECT * FROM t"]
                    refused <- query box "DELETE FROM t"
                    either (const (pure ())) (assertFailure . show) refused
                    mapM_ (\sql -> right =<< query box sql) ["DELETE FROM child", "DELETE FROM t"]
                    copied <- right =<< query box "SELECT a FROM copy ORDER BY id"
                    resultRows copied @?= [[Aeson.Number 1], [Aeson.Number 2]]
                )
                [readWrite, versioned]
        , testCase "changedRows has the rows a write changed, and rowCount is 0 unless RETURNING gives them" $
            mapM_
                ( \kind -> withBox kind $ \box -> do
                    text <- described box
                    text `says` "answers with changedRows, the number of rows it changed: 0 when it matched none. After several, changedRowsByStatement has it for each"
                    plain <- right =<< query box "UPDATE t SET a = 5 WHERE a = 2"
                    resultRowCount plain @?= 0
                    map changesOwn (resultChanged plain) @?= [1]
                    several <- right =<< query box "SELECT 1; UPDATE t SET a = 5 WHERE a = 5; DELETE FROM t WHERE a = 9"
                    [(changesNumber c, changesOwn c) | c <- resultChanged several] @?= [(2, 1), (3, 0)]
                    let run example = text `says` example >> query box example >>= right
                    ids <- run "INSERT INTO t (a) VALUES (1), (2) RETURNING id"
                    resultRows ids @?= [[Aeson.Number 3], [Aeson.Number 4]]
                    values box >>= (@?= [1, 5, 1, 2])
                )
                [readWrite, versioned]
        , testCase "versioned: a SELECT with restore_from leaves the current version, a write goes on from it" $
            withBox versioned $ \box -> do
                described box >>= (`says` "PRAGMA user_version")
                original <- handleOf =<< query box "PRAGMA user_version"
                _ <- right =<< query box "UPDATE t SET a = a * 10"
                old <- right =<< queryAt box (Just original) "SELECT a FROM t ORDER BY id"
                resultRows old @?= [[Aeson.Number 1], [Aeson.Number 2]]
                values box >>= (@?= [10, 20])
                _ <- right =<< queryAt box (Just original) "UPDATE t SET a = a + 1"
                values box >>= (@?= [2, 3])
        ]

readOnly, readWrite, versioned :: FilePath -> SqliteVersioningConfig
readOnly = SqliteReadOnly . (</> "db.sqlite")
readWrite = SqliteReadWrite . (</> "db.sqlite")
versioned dir = SqliteVersioned SharingConversation (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots

-- | A toolbox of this kind on a database with one table of two rows.
withBox :: (FilePath -> SqliteVersioningConfig) -> (Toolbox -> IO a) -> IO a
withBox kind act =
    withSystemTempDirectory "sqlite-description" $ \dir -> do
        writer <- open (readWrite dir)
        _ <- right =<< query writer "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
        _ <- right =<< query writer "INSERT INTO t (a) VALUES (1), (2)"
        _ <- right =<< query writer "PRAGMA wal_checkpoint(TRUNCATE)"
        act =<< open (kind dir)
  where
    open versioning =
        either (\e -> assertFailure e) pure
            =<< initializeToolbox
                silent
                SqliteToolboxDescription
                    { sqliteToolboxName = "shop"
                    , sqliteToolboxDescription = "The shop."
                    , sqliteToolboxVersioning = versioning
                    , sqliteToolboxActivation = Nothing
                    }

-- | The description as it is declared to a model, on one line.
described :: Toolbox -> IO Text
described box = either assertFailure (pure . Text.unwords . Text.words . toolDescriptionText . declareTool) (registerSqliteTool box)

query :: Toolbox -> Text -> IO (Either QueryError QueryResult)
query box = queryAt box Nothing

queryAt :: Toolbox -> Maybe SqliteVersionHandle -> Text -> IO (Either QueryError QueryResult)
queryAt box handle sql = executeQuery silent box context (SqliteQueryInput sql handle)

-- | Column @a@ in the order of the ids.
values :: Toolbox -> IO [Integer]
values box = do
    r <- right =<< query box "SELECT a FROM t ORDER BY id"
    pure [round n | [Aeson.Number n] <- resultRows r]

handleOf :: Either QueryError QueryResult -> IO SqliteVersionHandle
handleOf r = right r >>= maybe (assertFailure "no version handle") pure . resultVersionHandle

right :: (Show e) => Either e a -> IO a
right = either (assertFailure . show) pure

says, omits :: Text -> Text -> Assertion
text `says` part = assertBool (Text.unpack part <> " is not in: " <> Text.unpack text) (part `Text.isInfixOf` text)
text `omits` part = assertBool (Text.unpack part <> " is in: " <> Text.unpack text) (not (part `Text.isInfixOf` text))

context :: ToolExecutionContext
context = mkMinimalContext (SessionId (uuid 1)) (ConversationId (uuid 1)) (TurnId (uuid 2)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
