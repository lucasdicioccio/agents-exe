{-# LANGUAGE OverloadedStrings #-}

{- | A call of the SQLite query tool that holds several statements: all of them
run, or none does and the call is an error that says so. And no call leaves a
transaction open, in which later writes would be lost with the process.

What was kept is read from a second connection, as another process sees it.
-}
module SqliteSeveralStatementsTests (tests) where

import qualified Control.Exception as Exception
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
        "SQLite query tool: several statements in one call"
        [ writable "all statements run, in order" $ \box -> do
            r <- ok box "CREATE TABLE u (b); INSERT INTO u VALUES (5); INSERT INTO t SELECT NULL, b FROM u; UPDATE t SET a = a + 1"
            resultStatementsRun r @?= 4
            values box >>= (@?= [2, 3, 6])
        , writable "BEGIN; ...; COMMIT is saved, and so is what comes after" $ \box -> do
            _ <- ok box "BEGIN; INSERT INTO t (a) VALUES (3); COMMIT"
            _ <- ok box "begin immediate transaction; INSERT INTO t (a) VALUES (4); end transaction;"
            _ <- ok box "INSERT INTO t (a) VALUES (5)"
            values box >>= (@?= [1, 2, 3, 4, 5])
        , writable "ROLLBACK undoes what follows its BEGIN, savepoints work" $ \box -> do
            _ <- ok box "INSERT INTO t (a) VALUES (3); BEGIN; DELETE FROM t; ROLLBACK; INSERT INTO t (a) VALUES (4)"
            _ <- ok box "SAVEPOINT s; DELETE FROM t; ROLLBACK /* back */ TO s; RELEASE s; INSERT INTO t (a) VALUES (5)"
            _ <- ok box "SAVEPOINT s; INSERT INTO t (a) VALUES (6)"
            values box >>= (@?= [1, 2, 3, 4, 5, 6])
        , writable "a failing statement undoes those before it, and the error names it" $ \box -> do
            let gone sql number = do
                    message <- failed box sql
                    message `says` "nothing of this call was kept"
                    message `says` ("statement " <> number <> " failed")
                    values box >>= (@?= [1, 2])
            gone "INSERT INTO t (a) VALUES (3); INSERT INTO nope VALUES (1); INSERT INTO t (a) VALUES (4)" "2"
            gone "INSERT INTO t (id, a) VALUES (9, 3), (1, 3); SELECT 1" "1"
            gone "INSERT INTO t (a) VALUES (3); INSERT OR ROLLBACK INTO t (id) VALUES (1); INSERT INTO t (a) VALUES (4)" "2"
            gone "INSERT INTO t (a) VALUES (3); SELEC 1" "2"
            gone "BEGIN; INSERT INTO t (a) VALUES (3); COMMIT; BEGIN; INSERT INTO nope VALUES (1); COMMIT" "5"
            gone "INSERT INTO t (a) VALUES (3); VACUUM" "2"
            gone "INSERT INTO t (a) VALUES (3); COMMIT; INSERT INTO t (a) VALUES (4)" "2"
        , writable "a transaction left open is an error, and nothing of the call is kept" $ \box -> do
            let refused sql = failed box sql >>= (`says` "transaction can't stay open") >> values box >>= (@?= [1, 2])
            mapM_ refused ["BEGIN", "BEGIN;", "SAVEPOINT s", "BEGIN; DELETE FROM t", "DELETE FROM t; BEGIN; SELECT 1"]
            failed box "COMMIT" >>= (`says` "no transaction is open")
            failed box "ROLLBACK" >>= (`says` "no transaction is open")
            failed box "BEGIN; BEGIN; COMMIT" >>= (`says` "open already")
        , testCase "read-write: writes after an unfinished or failed transaction are in the file, and others can write" $
            withBox readWrite $ \dir box -> do
                mapM_ (failed box) ["BEGIN", "BEGIN; DELETE FROM t", "BEGIN; INSERT INTO t (id) VALUES (1); COMMIT", "SAVEPOINT s"]
                _ <- ok box "INSERT INTO t (a) VALUES (3)"
                Simple.withConnection (dir </> "db.sqlite") $ \other -> do
                    onDisk other >>= (@?= [1, 2, 3])
                    Simple.execute_ other "INSERT INTO t (a) VALUES (4)"
                values box >>= (@?= [1, 2, 3, 4])
        , testCase "read-write: a failing statement is finalized, so the table it read can be dropped" $
            withBox readWrite $ \_ box -> do
                _ <- failed box "SELECT abs(CASE WHEN a = 2 THEN -9223372036854775807 - 1 ELSE a END) FROM t ORDER BY rowid"
                _ <- ok box "DROP TABLE t"
                pure ()
        , writable "a semicolon in a string, a name, a comment or a trigger ends no statement" $ \box -> do
            r <- ok box "INSERT INTO t (a) VALUES (';'); -- a ; b\nUPDATE t SET a = 7 WHERE a = ';' /* ; */; SELECT 1 AS \"x;y\";"
            resultStatementsRun r @?= 3
            resultColumns r @?= ["x;y"]
            r2 <- ok box "CREATE TRIGGER tr AFTER INSERT ON t WHEN new.a < 100 BEGIN UPDATE t SET a = 100 WHERE id = new.id; DELETE FROM t WHERE a = 1; END; INSERT INTO t (a) VALUES (8)"
            resultStatementsRun r2 @?= 2
            values box >>= (@?= [2, 7, 100])
        , every "nothing but semicolons and comments after a statement: still one statement" $ \box ->
            mapM_
                ( \sql -> do
                    r <- ok box sql
                    (resultStatementsRun r, resultRows r) @?= (1, [[Aeson.Number 1]])
                )
                ["SELECT 1", "SELECT 1;", "SELECT 1 ; ;\n", "SELECT 1; -- done; really", "SELECT 1; /* done; */ ;", "SELECT 1 -- done"]
        , every "a call without a statement, or with a zero character, is an error" $ \box -> do
            mapM_ (failed box) ["", " ;", "-- only this"]
            message <- failed box "SELECT 1;\0 SELECT 2"
            message `says` "zero character"
        , every "the rows of every statement are answered" $ \box -> do
            r <- ok box "SELECT 1 AS x; SELECT a FROM t; SELECT 3 AS z"
            Aeson.toJSON r `has` ("rows", "[[3]]")
            Aeson.toJSON r `has` ("rowCount", "1")
            Aeson.toJSON r `has` ("statementsRun", "3")
            Aeson.toJSON r `has` ("earlierResults", "[{\"statement\":1,\"columns\":[\"x\"],\"rows\":[[1]],\"rowCount\":1},{\"statement\":2,\"columns\":[\"a\"],\"rows\":[[1],[2]],\"rowCount\":2}]")
        , writable "the rows are those of the last statement that returns any" $ \box -> do
            r <- ok box "BEGIN; UPDATE t SET a = a * 2; SELECT sum(a) FROM t; DELETE FROM t; COMMIT"
            resultRows r @?= [[Aeson.Number 6]]
            null (resultEarlier r) @? "no earlier results"
        , every "one statement: the answer has the keys it always had" $ \box -> do
            r <- ok box "SELECT 1"
            case Aeson.toJSON r of
                Aeson.Object o -> length o @?= 4
                other -> assertFailure (show other)
        , testCase "read-only: a write anywhere in the call is refused" $
            withBox readOnly $ \dir box -> do
                mapM_
                    ( \sql -> do
                        message <- failed box sql
                        message `says` "read-only"
                        message `says` "statement 2"
                    )
                    ["SELECT 1; DELETE FROM t", "SELECT 1; DELETE FROM t; SELECT 2", "SELECT ';'; /* x */ DELETE FROM t", "SELECT 1; PRAGMA query_only = 0"]
                mapM_ (failed box) ["SELECT 1; COMMIT; DELETE FROM t", ";DELETE FROM t"]
                Simple.withConnection (dir </> "db.sqlite") onDisk >>= (@?= [1, 2])
        , testCase "read-write: foreign keys stay enforced for the calls that follow" $
            withBox readWrite $ \_ box -> do
                _ <- ok box "PRAGMA foreign_keys = ON; CREATE TABLE child (t_id REFERENCES t (id)); INSERT INTO child VALUES (1)"
                mapM_
                    (\sql -> failed box sql >>= (`says` "defer_foreign_keys"))
                    ["PRAGMA foreign_keys = OFF", "pragma main.\"foreign_keys\"(0)", "PRAGMA /* x */ foreign_keys=off; DELETE FROM t"]
                _ <- failed box "DELETE FROM t"
                message <- failed box "PRAGMA defer_foreign_keys = ON; DELETE FROM t"
                message `says` "saving it failed"
                _ <- ok box "PRAGMA defer_foreign_keys = ON; DELETE FROM t; DELETE FROM child"
                values box >>= (@?= [])
        , testCase "versioned: one version per call, of the call as a whole" $
            withBox versioned $ \dir box -> do
                r <- ok box "SELECT 1; INSERT INTO t (a) VALUES (3); INSERT INTO t (a) VALUES (4)"
                (resultVersionHandle r /= Nothing) @? "a handle"
                found <- versions dir
                length found @?= 1
                old <- ok box "INSERT INTO t (a) VALUES (5); DELETE FROM t WHERE a < 5"
                values box >>= (@?= [5])
                seen <- executeQuery silent box context (SqliteQueryInput "SELECT 0; SELECT a FROM t ORDER BY id" (RestoreSnapshot <$> resultVersionHandle r))
                fmap resultRows seen @?= Right [[Aeson.Number n] | n <- [1, 2, 3, 4]]
                (resultVersionHandle old /= resultVersionHandle r) @? "another handle"
                Simple.withConnection (dir </> "db.sqlite") onDisk >>= (@?= [1, 2])
        , testCase "versioned: a call that failed makes no version, and the current one stays" $
            withBox versioned $ \dir box -> do
                r <- ok box "INSERT INTO t (a) VALUES (3)"
                _ <- ok box "INSERT INTO t (a) VALUES (4)"
                back <- executeQuery silent box context (SqliteQueryInput "DELETE FROM t; INSERT INTO nope VALUES (1)" (RestoreSnapshot <$> resultVersionHandle r))
                either (const (pure ())) (assertFailure . show) back
                mapM_ (failed box) ["SELECT 1; DELETE FROM t; BEGIN", "DELETE FROM nope"]
                values box >>= (@?= [1, 2, 3, 4])
                versions dir >>= (@?= 2) . length
        ]
  where
    writable name act = testCase name $ mapM_ (\kind -> withBox kind (const act)) [readWrite, versioned]
    every name act = testCase name $ mapM_ (\kind -> withBox kind (const act)) [readOnly, readWrite, versioned]
    versions dir = scanSnapshots (dir </> "versions") "shop" Nothing

readOnly, readWrite, versioned :: FilePath -> SqliteVersioningConfig
readOnly = SqliteReadOnly . (</> "db.sqlite")
readWrite = SqliteReadWrite . (</> "db.sqlite")
versioned dir = SqliteVersioned SharingConversation (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots

-- | A toolbox of this kind on a database whose table @t@ holds 1 and 2.
withBox :: (FilePath -> SqliteVersioningConfig) -> (FilePath -> Toolbox -> IO ()) -> IO ()
withBox kind act =
    withSystemTempDirectory "sqlite-several" $ \dir -> do
        Simple.withConnection (dir </> "db.sqlite") $ \conn -> do
            Simple.execute_ conn "CREATE TABLE t (id INTEGER PRIMARY KEY, a INTEGER)"
            Simple.execute_ conn "INSERT INTO t (a) VALUES (1), (2)"
        box <-
            either assertFailure pure
                =<< initializeToolbox
                    silent
                    SqliteToolboxDescription
                        { sqliteToolboxName = "shop"
                        , sqliteToolboxDescription = "The shop."
                        , sqliteToolboxVersioning = kind dir
                        , sqliteToolboxActivation = Nothing
                        }
        act dir box

ok :: Toolbox -> Text -> IO QueryResult
ok box sql = executeQuery silent box context (SqliteQueryInput sql Nothing) >>= either (\e -> assertFailure (Text.unpack sql <> ": " <> show e)) pure

failed :: Toolbox -> Text -> IO Text
failed box sql =
    executeQuery silent box context (SqliteQueryInput sql Nothing)
        >>= either (Exception.evaluate . queryErrorText) (\r -> assertFailure (Text.unpack sql <> ": " <> show r))

values :: Toolbox -> IO [Integer]
values box = do
    r <- ok box "SELECT a FROM t ORDER BY id"
    pure [round n | [Aeson.Number n] <- resultRows r]

onDisk :: Simple.Connection -> IO [Int]
onDisk conn = map Simple.fromOnly <$> Simple.query_ conn "SELECT a FROM t ORDER BY id"

says :: Text -> Text -> Assertion
text `says` part = assertBool (Text.unpack part <> " is not in: " <> Text.unpack text) (part `Text.isInfixOf` text)

-- | The object holds this key, with this JSON.
has :: Aeson.Value -> (Aeson.Key, Text) -> Assertion
has (Aeson.Object o) (key, expected) = KeyMap.lookup key o @?= Aeson.decodeStrict (Text.encodeUtf8 expected)
has other _ = assertFailure (show other)

context :: ToolExecutionContext
context = mkMinimalContext (SessionId (uuid 1)) (ConversationId (uuid 1)) (TurnId (uuid 2)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
