{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : SqliteVersionedBehaviourTests
Description : End-to-end behaviour of a versioned SQLite toolbox

Write, take the returned handle, restore from it, check what it holds;
branch from an older snapshot; promote a snapshot to the base database; and
the four sharing scopes. Listing, retention and unresolvable handles have
their own modules ('SqliteVersionsTests', 'SqliteRestoreFromTests').
-}
module SqliteVersionedBehaviourTests (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Database.SQLite.Simple as Simple
import Prod.Tracer (silent)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (
    ConversationId (..),
    SqliteSharing (..),
    SqliteToolboxDescription (..),
    SqliteVersionHandle (..),
    SqliteVersioningConfig (..),
    keepAllSnapshots,
 )
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox

tests :: TestTree
tests =
    testGroup
        "SQLite versioned behaviour"
        [ testGroup
            "write, handle, restore"
            [ testCase "a write returns a handle naming its snapshot; a read returns none and stores nothing" $
                withVersioned SharingConversation $ \env box -> do
                    h <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    vhToolboxName h @?= "mem"
                    vhToolCallIndex h @?= 0
                    path <- expectRight =<< resolveVersionPath (versioning box) "mem" h
                    path @?= buildSnapshotPath (envRoot env) (sid 1) (tid 1) 0 "mem"
                    r <- expectRight =<< executeQuery silent box (ctx 1 1) (SqliteQueryInput "SELECT x FROM t" Nothing)
                    resultVersionHandle r @?= Nothing
                    found <- scanSnapshots (envRoot env) "mem" Nothing
                    length found @?= 1
            , testCase "writes never touch the base database" $
                withVersioned SharingConversation $ \env box -> do
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    baseCount env >>= (@?= 0)
            , testCase "a handle keeps reading its own state after later writes" $
                withVersioned SharingConversation $ \_ box -> do
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    _ <- write box (ctx 1 1) "DELETE FROM t WHERE x = 1"
                    values box (ctx 1 1) (Just h1) >>= (@?= [1])
                    values box (ctx 1 1) Nothing >>= (@?= [2])
            , testCase "a write from restore_from branches off that snapshot and becomes the head" $
                withVersioned SharingConversation $ \_ box -> do
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    branch <- writeFrom box (ctx 1 1) h1 "INSERT INTO t VALUES (9)"
                    values box (ctx 1 1) Nothing >>= (@?= [1, 9])
                    values box (ctx 1 1) (Just branch) >>= (@?= [1, 9])
                    values box (ctx 1 1) (Just h1) >>= (@?= [1])
            , testCase "a read from restore_from leaves the head where it was" $
                withVersioned SharingConversation $ \_ box -> do
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    values box (ctx 1 1) (Just h1) >>= (@?= [1])
                    values box (ctx 1 1) Nothing >>= (@?= [1, 2])
            ]
        , testGroup
            "the original"
            ( [ testCase (show sharing <> ": back to the original twice, and forward again") $
                    withVersioned sharing $ \env box -> do
                        Simple.withConnection (envBase env) $ \conn -> Simple.execute_ conn "INSERT INTO t VALUES (1)"
                        before <- BS.readFile (envBase env)
                        first <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                        _ <- writeFrom box (ctx 1 1) first "UPDATE t SET x = x * 10"
                        valuesFrom box (ctx 1 1) RestoreOriginal >>= (@?= [1])
                        -- a write goes on from it
                        third <- writeWith box (ctx 1 1) (Just RestoreOriginal) "INSERT INTO t VALUES (3)"
                        values box (ctx 1 1) (Just third) >>= (@?= [1, 3])
                        fourth <- writeWith box (ctx 1 1) (Just RestoreOriginal) "DELETE FROM t; INSERT INTO t VALUES (4)"
                        values box (ctx 1 1) (Just fourth) >>= (@?= [4])
                        -- without a change
                        back <- writeWith box (ctx 1 1) (Just RestoreOriginal) "PRAGMA user_version"
                        values box (ctx 1 1) (Just back) >>= (@?= [1])
                        -- and to the versions made meanwhile
                        values box (ctx 1 1) (Just first) >>= (@?= [1, 2])
                        forward <- writeFrom box (ctx 1 1) fourth "INSERT INTO t VALUES (5)"
                        values box (ctx 1 1) (Just forward) >>= (@?= [4, 5])
                        valuesFrom box (ctx 1 1) RestoreOriginal >>= (@?= [1])
                        BS.readFile (envBase env) >>= (@?= before)
                        doesFileExist (envBase env <> "-wal") >>= (@?= False)
              | sharing <- [SharingGlobal, SharingConversation, SharingTurn, SharingToolCall]
              ]
                <> [ testCase "a read from it makes no version and leaves the current one" $
                        withVersioned SharingConversation $ \env box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            r <- expectRight =<< executeQuery silent box (ctx 1 1) (SqliteQueryInput "SELECT x FROM t" (Just RestoreOriginal))
                            (resultRows r, resultVersionHandle r) @?= ([], Nothing)
                            values box (ctx 1 1) Nothing >>= (@?= [1])
                            length <$> scanSnapshots (envRoot env) "mem" Nothing >>= (@?= 1)
                   , testCase "a failed write from it leaves the current version and makes none" $
                        withVersioned SharingConversation $ \env box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            r <- executeQuery silent box (ctx 1 1) (SqliteQueryInput "INSERT INTO t VALUES (2); SELECT nope" (Just RestoreOriginal))
                            either (const (pure ())) (assertFailure . show) r
                            values box (ctx 1 1) Nothing >>= (@?= [1])
                            length <$> scanSnapshots (envRoot env) "mem" Nothing >>= (@?= 1)
                   , testCase "it goes back for every session of a global scope, and for no other of a conversation" $
                        mapM_
                            ( \(sharing, other) -> withVersioned sharing $ \_ box -> do
                                _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                                _ <- write box (ctx 2 1) "INSERT INTO t VALUES (2)"
                                _ <- writeWith box (ctx 1 1) (Just RestoreOriginal) "PRAGMA user_version"
                                values box (ctx 1 1) Nothing >>= (@?= [])
                                values box (ctx 2 1) Nothing >>= (@?= other)
                            )
                            [(SharingGlobal, []), (SharingConversation, [2])]
                   , testCase "undo_all goes back to it, twice, makes no version, and leaves the others" $
                        mapM_
                            ( \sharing -> withVersioned sharing $ \env box -> do
                                before <- BS.readFile (envBase env)
                                undo box (ctx 1 1) >>= (@?= UndoResult False)
                                first <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                                _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                                undo box (ctx 1 1) >>= (@?= UndoResult True)
                                values box (ctx 1 1) Nothing >>= (@?= [])
                                second <- write box (ctx 1 1) "INSERT INTO t VALUES (3)"
                                values box (ctx 1 1) Nothing >>= (@?= [3])
                                undo box (ctx 1 1) >>= (@?= UndoResult True)
                                undo box (ctx 1 1) >>= (@?= UndoResult False)
                                values box (ctx 1 1) Nothing >>= (@?= [])
                                length <$> scanSnapshots (envRoot env) "mem" Nothing >>= (@?= 3)
                                -- forward again
                                _ <- writeFrom box (ctx 1 1) first "INSERT INTO t VALUES (4)"
                                values box (ctx 1 1) Nothing >>= (@?= [1, 4])
                                values box (ctx 1 1) (Just second) >>= (@?= [3])
                                BS.readFile (envBase env) >>= (@?= before)
                            )
                            [SharingGlobal, SharingConversation, SharingTurn]
                   , testCase "undo_all concerns the caller's scope only" $
                        mapM_
                            ( \(sharing, sameTurn, otherTurn, otherSession) -> withVersioned sharing $ \_ box -> do
                                mapM_ (\c -> write box c "INSERT INTO t VALUES (1)") [ctx 1 1, ctx 1 2, ctx 2 1]
                                _ <- undo box (ctx 1 1)
                                seen <- mapM (\c -> length <$> values box c Nothing) [ctx 1 1, ctx 1 2, ctx 2 1]
                                seen @?= [sameTurn, otherTurn, otherSession]
                            )
                            [ (SharingGlobal, 0, 0, 0)
                            , (SharingConversation, 0, 0, 1)
                            , (SharingTurn, 0, 1, 1)
                            ]
                   , testCase "undo_all after a promote goes back to what was promoted" $
                        withVersioned SharingConversation $ \_ box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                            _ <- undo box (ctx 1 1)
                            values box (ctx 1 1) Nothing >>= (@?= [1])
                   , testCase "undo_all where there is no current version is an error" $ do
                        withVersioned SharingToolCall $ \_ box -> undoAll box (ctx 1 1) >>= either (const (pure ())) (assertFailure . show)
                        withSystemTempDirectory "sqlite-behaviour" $ \dir -> do
                            rw <- expectRightS =<< initializeToolbox silent (plainDesc (SqliteReadWrite (dir </> "plain.sqlite")))
                            undoAll rw (ctx 1 1) >>= either (const (pure ())) (assertFailure . show)
                   , testCase "after a restart, versions stored before are still there beside it" $
                        withVersioned SharingConversation $ \env box -> do
                            old <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            fresh <- expectRightS =<< initializeToolbox silent (versionedDesc SharingConversation env)
                            values fresh (ctx 1 1) (Just old) >>= (@?= [1])
                            valuesFrom fresh (ctx 1 1) RestoreOriginal >>= (@?= [])
                   , testCase "after a promote it is what was promoted, and promoting it is an error that says so" $
                        withVersioned SharingConversation $ \env box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                            valuesFrom box (ctx 1 1) RestoreOriginal >>= (@?= [1])
                            before <- BS.readFile (envBase env)
                            r <- promoteSnapshot box (ctx 1 1) (PromoteInput (Just RestoreOriginal))
                            case r of
                                Left (SqlError msg) -> assertBool (show msg) ("the original is the database file itself, as it is now" `Text.isInfixOf` msg)
                                other -> assertFailure (show other)
                            BS.readFile (envBase env) >>= (@?= before)
                   ]
            )
        , testGroup
            "promote"
            [ testCase "without a handle, the current head becomes the base for new conversations" $
                withVersioned SharingConversation $ \env box -> do
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    r <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    promotedTo r @?= envBase env
                    baseCount env >>= (@?= 2)
                    values box (ctx 2 1) Nothing >>= (@?= [1, 2])
            , testCase "with a handle, that snapshot becomes the base" $
                withVersioned SharingConversation $ \env box -> do
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    r <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h1)))
                    promotedFrom r @?= buildSnapshotPath (envRoot env) (sid 1) (tid 1) 0 "mem"
                    baseCount env >>= (@?= 1)
                    values box (ctx 2 1) Nothing >>= (@?= [1])
                    -- the promoting conversation keeps its own head
                    values box (ctx 1 1) Nothing >>= (@?= [1, 2])
            , testCase "a promoted base survives a restart" $
                withVersioned SharingConversation $ \env box -> do
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (7)"
                    _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    fresh <- expectRightS =<< initializeToolbox silent (versionedDesc SharingConversation env)
                    values fresh (ctx 1 1) Nothing >>= (@?= [7])
            , testCase "read-only and read-write toolboxes cannot promote" $
                withSystemTempDirectory "sqlite-behaviour" $ \dir -> do
                    let path = dir </> "plain.sqlite"
                    seedBase path
                    ro <- expectRightS =<< initializeToolbox silent (plainDesc (SqliteReadOnly path))
                    rw <- expectRightS =<< initializeToolbox silent (plainDesc (SqliteReadWrite path))
                    mapM_
                        ( \b -> do
                            r <- promoteSnapshot b (ctx 1 1) (PromoteInput Nothing)
                            either (const (pure ())) (\_ -> assertFailure "promote succeeded") r
                        )
                        [ro, rw]
            ]
        , testGroup
            "sharing scopes"
            [ scopeCase SharingGlobal [1] [1] [1]
            , scopeCase SharingConversation [1] [1] []
            , scopeCase SharingTurn [1] [] []
            , scopeCase SharingToolCall [] [] []
            , testCase "tool-call: every write starts from the base, its handle still restores it" $
                withVersioned SharingToolCall $ \_ box -> do
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    h2 <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    values box (ctx 1 1) (Just h1) >>= (@?= [1])
                    values box (ctx 1 1) (Just h2) >>= (@?= [2])
                    -- chaining is explicit: write from a handle
                    h3 <- writeFrom box (ctx 1 1) h2 "INSERT INTO t VALUES (3)"
                    values box (ctx 1 1) (Just h3) >>= (@?= [2, 3])
            , testCase "turn: a new turn of the same conversation starts from the base again" $
                withVersioned SharingTurn $ \_ box -> do
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    _ <- write box (ctx 1 2) "INSERT INTO t VALUES (2)"
                    values box (ctx 1 1) Nothing >>= (@?= [1])
                    values box (ctx 1 2) Nothing >>= (@?= [2])
            ]
        , testCase "a read-only toolbox refuses writes" $
            withSystemTempDirectory "sqlite-behaviour" $ \dir -> do
                let path = dir </> "plain.sqlite"
                seedBase path
                ro <- expectRightS =<< initializeToolbox silent (plainDesc (SqliteReadOnly path))
                r <- executeQuery silent ro (ctx 1 1) (SqliteQueryInput "INSERT INTO t VALUES (1)" Nothing)
                either (const (pure ())) (\_ -> assertFailure "write succeeded") r
                values ro (ctx 1 1) Nothing >>= (@?= [])
        , testCase "a versioned toolbox creates a missing base database" $
            withSystemTempDirectory "sqlite-behaviour" $ \dir -> do
                let env = Env (dir </> "versions") (dir </> "new.sqlite")
                _ <- expectRightS =<< initializeToolbox silent (versionedDesc SharingConversation env)
                doesFileExist (envBase env) >>= (@?= True)
        ]

{- | One write in session 1, turn 1; then the rows seen, without a handle,
by the same turn, the next turn of the same session, and another session.
-}
scopeCase :: SqliteSharing -> [Int] -> [Int] -> [Int] -> TestTree
scopeCase sharing sameTurn nextTurn otherSession =
    testCase (show sharing <> ": who sees a write") $
        withVersioned sharing $ \_ box -> do
            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
            seen <- mapM (\c -> values box c Nothing) [ctx 1 1, ctx 1 2, ctx 2 1]
            seen @?= [sameTurn, nextTurn, otherSession]

data Env = Env
    { envRoot :: FilePath
    , envBase :: FilePath
    }

-- | A versioned toolbox named @mem@ whose base holds an empty table @t (x INTEGER)@.
withVersioned :: SqliteSharing -> (Env -> Toolbox -> IO a) -> IO a
withVersioned sharing act =
    withSystemTempDirectory "sqlite-behaviour" $ \dir -> do
        let env = Env (dir </> "versions") (dir </> "base.sqlite")
        seedBase (envBase env)
        box <- expectRightS =<< initializeToolbox silent (versionedDesc sharing env)
        act env box

versionedDesc :: SqliteSharing -> Env -> SqliteToolboxDescription
versionedDesc sharing env =
    plainDesc (SqliteVersioned sharing (Just (envRoot env)) (envBase env) keepAllSnapshots)

plainDesc :: SqliteVersioningConfig -> SqliteToolboxDescription
plainDesc v =
    SqliteToolboxDescription
        { sqliteToolboxName = "mem"
        , sqliteToolboxDescription = "memory"
        , sqliteToolboxVersioning = v
        , sqliteToolboxActivation = Nothing
        }

versioning :: Toolbox -> SqliteVersioningConfig
versioning = sqliteToolboxVersioning . toolboxConfig

seedBase :: FilePath -> IO ()
seedBase path =
    Simple.withConnection path $ \conn ->
        Simple.execute_ conn "CREATE TABLE t (x INTEGER)"

-- | Rows of @t@ in the base database, read without the toolbox.
baseCount :: Env -> IO Int
baseCount env =
    Simple.withConnection (envBase env) $ \conn -> do
        rows <- Simple.query_ conn "SELECT count(*) FROM t" :: IO [Simple.Only Int]
        pure $ case rows of
            [Simple.Only n] -> n
            _ -> -1

-- | The values of @t@, in order, as the toolbox reads them.
values :: Toolbox -> ToolExecutionContext -> Maybe SqliteVersionHandle -> IO [Int]
values box c Nothing = valuesOf =<< executeQuery silent box c (SqliteQueryInput "SELECT x FROM t ORDER BY rowid" Nothing)
values box c (Just h) = valuesFrom box c (RestoreSnapshot h)

valuesOf :: Either QueryError QueryResult -> IO [Int]
valuesOf result = do
    r <- expectRight result
    mapM cell (resultRows r)
  where
    cell [Aeson.Number n] = pure (round n)
    cell other = assertFailure ("unexpected row: " <> show other)

undo :: Toolbox -> ToolExecutionContext -> IO UndoResult
undo box c = expectRight =<< undoAll box c

valuesFrom :: Toolbox -> ToolExecutionContext -> RestoreFrom -> IO [Int]
valuesFrom box c from = valuesOf =<< executeQuery silent box c (SqliteQueryInput "SELECT x FROM t ORDER BY rowid" (Just from))

write :: Toolbox -> ToolExecutionContext -> Text -> IO SqliteVersionHandle
write box c = writeWith box c Nothing

writeFrom :: Toolbox -> ToolExecutionContext -> SqliteVersionHandle -> Text -> IO SqliteVersionHandle
writeFrom box c h = writeWith box c (Just (RestoreSnapshot h))

writeWith :: Toolbox -> ToolExecutionContext -> Maybe RestoreFrom -> Text -> IO SqliteVersionHandle
writeWith box c from sql = do
    r <- expectRight =<< executeQuery silent box c (SqliteQueryInput sql from)
    maybe (assertFailure "write returned no versionHandle") pure (resultVersionHandle r)

sid :: Int -> SessionId
sid n = SessionId (UUID.fromWords 0 0 0 (fromIntegral n))

tid :: Int -> TurnId
tid t = TurnId (UUID.fromWords 0 0 0 (fromIntegral (100 + t)))

ctx :: Int -> Int -> ToolExecutionContext
ctx s t =
    mkMinimalContext
        (sid s)
        (ConversationId (UUID.fromWords 0 0 0 (fromIntegral s)))
        (tid t)
        (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\e -> assertFailure ("unexpected error: " ++ show e)) pure

expectRightS :: Either String a -> IO a
expectRightS = either (\e -> assertFailure ("unexpected error: " ++ e)) pure
