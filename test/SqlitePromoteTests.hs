{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : SqlitePromoteTests
Description : Promoting a version to a database file that other programs use

The other program is a connection of its own, which stays open during the promote
and reads and writes after it.
-}
module SqlitePromoteTests (tests) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, forever, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Bits ((.&.))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Database.SQLite3 as Direct
import Prod.Tracer (silent)
import System.Directory (copyFile, createDirectory, doesFileExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileID, fileMode, getFileStatus, getSymbolicLinkStatus, isSymbolicLink, setFileMode)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (
    ConversationId (..),
    SqliteRetention (..),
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
        "SQLite promote"
        [ testGroup
            "another program has the database open"
            [ testCase (show sharing <> ", " <> Text.unpack mode <> ": it reads the new content, and its next write is kept") $
                withBase mode sharing $ \env box ->
                    withProgram (envBase env) $ \program -> do
                        -- in WAL mode this stays in the -wal file
                        Direct.exec program "INSERT INTO t VALUES (1)"
                        h <- write box (ctx 1 1) "CREATE TABLE extra (y); INSERT INTO t VALUES (2)"
                        _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
                        valuesIn program >>= (@?= [1, 2])
                        textOf program "PRAGMA integrity_check" >>= (@?= "ok")
                        Direct.exec program "INSERT INTO t VALUES (3)"
                        valuesOnDisk env >>= (@?= [1, 2, 3])
                        textOf program "PRAGMA journal_mode" >>= (@?= mode)
            | mode <- ["wal", "delete"]
            , sharing <- [SharingGlobal, SharingConversation, SharingTurn, SharingToolCall]
            ]
        , testGroup
            "changes made since the version was taken"
            ( [ testCase (Text.unpack mode <> ": the promote is refused, nothing changes, and both can be kept") $
                withBase mode SharingConversation $ \env box ->
                    withProgram (envBase env) $ \program -> do
                        _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                        Direct.exec program "INSERT INTO t VALUES (1)"
                        refusedWith "they would be lost" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                        valuesIn program >>= (@?= [1])
                        valuesOnDisk env >>= (@?= [1])
                        -- what the error says to do
                        _ <- writeWith box (ctx 1 1) (Just RestoreOriginal) "INSERT INTO t VALUES (2)"
                        _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                        valuesIn program >>= (@?= [1, 2])
              | mode <- ["wal", "delete"]
              ]
                <> [ testCase "a write that is still in a -wal file nobody has open counts too" $
                        withBase "wal" SharingConversation $ \env box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                            leaveWal (envBase env) "INSERT INTO t VALUES (1)"
                            refusedWith "they would be lost" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            valuesOnDisk env >>= (@?= [1])
                   , testCase "a checkpoint, or another journal mode, is no change" $
                        withBase "wal" SharingConversation $ \env box -> do
                            withProgram (envBase env) $ \program -> do
                                Direct.exec program "INSERT INTO t VALUES (1)"
                                _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                                Direct.exec program "PRAGMA wal_checkpoint(TRUNCATE)"
                            withProgram (envBase env) $ \program -> Direct.exec program "PRAGMA journal_mode = DELETE"
                            _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            valuesOnDisk env >>= (@?= [1, 2])
                   , testCase "what another session promoted is not lost, except in a global scope, where all work on one version" $ do
                        withBase "wal" SharingConversation $ \env box -> do
                            _ <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            _ <- write box (ctx 2 1) "INSERT INTO t VALUES (2)"
                            _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            refusedWith "promoted by another session" =<< promoteSnapshot box (ctx 2 1) (PromoteInput Nothing)
                            valuesOnDisk env >>= (@?= [1])
                        withBase "wal" SharingGlobal $ \env box -> do
                            h <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                            _ <- write box (ctx 2 1) "INSERT INTO t VALUES (2)"
                            _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                            valuesOnDisk env >>= (@?= [1, 2])
                            _ <- expectRight =<< promoteSnapshot box (ctx 2 1) (PromoteInput (Just (RestoreSnapshot h)))
                            valuesOnDisk env >>= (@?= [1])
                   ]
            )
        , testGroup
            "promoting again"
            [ testCase "a session goes on after its promote, promotes again, and goes back to an earlier version" $
                withBase "wal" SharingConversation $ \env box -> do
                    h0 <- write box (ctx 1 1) "PRAGMA user_version"
                    h1 <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    let promoteOf h = expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
                    _ <- promoteOf h1
                    h2 <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    -- the second one changes nothing
                    forM_ [(h2, [1, 2]), (h2, [1, 2]), (h1, [1]), (h0, []), (h2, [1, 2]), (h0, [])] $ \(h, rows) -> do
                        _ <- promoteOf h
                        valuesOnDisk env >>= (@?= rows)
                    -- but not once somebody else has written
                    withProgram (envBase env) $ \program -> Direct.exec program "INSERT INTO t VALUES (9)"
                    forM_ [h0, h1, h2] $ \h -> refusedWith "they would be lost" =<< promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
                    -- a later version that has the write doesn't make up for one that hasn't
                    h3 <- writeWith box (ctx 1 1) (Just RestoreOriginal) "INSERT INTO t VALUES (10)"
                    _ <- promoteOf h3
                    refusedWith "they would be lost" =<< promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h2)))
                    valuesOnDisk env >>= (@?= [9, 10])
            , testCase "with a retention that deletes the version promoted before, and after a restart" $
                withBaseKeeping (SqliteRetention (Just 1) Nothing) "wal" SharingConversation $ \env box -> do
                    forM_ [1 .. 3 :: Int] $ \n -> do
                        _ <- write box (ctx 1 1) ("INSERT INTO t VALUES (" <> Text.pack (show n) <> ")")
                        expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    h <- write box (ctx 1 1) "INSERT INTO t VALUES (4)"
                    fresh <- newBox SharingConversation keepAllSnapshots env
                    _ <- expectRight =<< promoteSnapshot fresh (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
                    valuesOnDisk env >>= (@?= [1, 2, 3, 4])
            , testCase "a version of an earlier release: refused, as it isn't known what it lacks" $
                withBase "wal" SharingConversation $ \env box -> do
                    h <- write box (ctx 1 1) "INSERT INTO t VALUES (1)"
                    path <- expectRight =<< resolveVersionPath (sqliteToolboxVersioning (toolboxConfig box)) "mem" h
                    removeFile (path <> ".lineage")
                    refusedWith "an earlier release" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    refusedWith "an earlier release" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    valuesOnDisk env >>= (@?= [])
            , testCase "without a version of its own there is nothing to do, but a damaged file is said" $
                withBase "delete" SharingConversation $ \env box -> do
                    before <- BS.readFile (envBase env)
                    _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    BS.readFile (envBase env) >>= (@?= before)
                    damage (envBase env)
                    failed =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
            ]
        , testGroup
            "when it can't be done, the database file stays as it was"
            [ testCase (Text.unpack mode <> ": another program is in the middle of a write") $
                withBase mode SharingConversation $ \env box -> do
                    _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                    withProgram (envBase env) $ \program -> do
                        Direct.exec program "BEGIN IMMEDIATE; INSERT INTO t VALUES (1)"
                        refusedWith "another program is using the database file" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                        Direct.exec program "ROLLBACK"
                    valuesOnDisk env >>= (@?= [])
                    _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                    valuesOnDisk env >>= (@?= [2])
            | mode <- ["wal", "delete"]
            ]
        , testGroup
            "the file"
            [ testCase (Text.unpack mode <> ": it stays the same one behind a link, with its mode") $
                withSystemTempDirectory "sqlite-promote" $ \dir -> do
                    createDirectory (dir </> "real")
                    let real = dir </> "real" </> "base.sqlite"
                        env = Env (dir </> "versions") (dir </> "link.sqlite")
                    seed mode real
                    setFileMode real 0o640
                    createSymbolicLink real (envBase env)
                    box <- newBox SharingConversation keepAllSnapshots env
                    before <- getFileStatus real
                    withProgram real $ \program -> do
                        Direct.exec program "INSERT INTO t VALUES (1)"
                        h <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                        version <- expectRight =<< resolveVersionPath (sqliteToolboxVersioning (toolboxConfig box)) "mem" h
                        modeOf version >>= (@?= 0o640)
                        _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                        valuesIn program >>= (@?= [1, 2])
                    after <- getFileStatus real
                    (fileID after, fileMode after) @?= (fileID before, fileMode before)
                    isSymbolicLink <$> getSymbolicLinkStatus (envBase env) >>= (@?= True)
                    -- no copy is left behind
                    filter (/= "00000000_0000_0000_0000_000000000001") <$> listDirectory (envRoot env) >>= (@?= [])
            | mode <- ["wal", "delete"]
            ]
        , testCase "a deleted database file is not created again" $
            withBase "delete" SharingConversation $ \env box -> do
                _ <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                removeFile (envBase env)
                refusedWith "is gone" =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                doesFileExist (envBase env) >>= (@?= False)
        , testCase "a damaged version is refused" $
            withBase "delete" SharingConversation $ \env box -> do
                h <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
                path <- expectRight =<< resolveVersionPath (sqliteToolboxVersioning (toolboxConfig box)) "mem" h
                damage path
                failed =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                valuesOnDisk env >>= (@?= [])
        , testCase "a version whose last write is still in its -wal file, as its program was killed, is promoted whole" $
            withBase "wal" SharingConversation $ \env box -> do
                -- without that write it is the same as the database file
                h <- write box (ctx 1 1) "PRAGMA user_version"
                path <- expectRight =<< resolveVersionPath (sqliteToolboxVersioning (toolboxConfig box)) "mem" h
                leaveWal path "INSERT INTO t VALUES (2)"
                _ <- expectRight =<< promoteSnapshot box (ctx 1 1) (PromoteInput Nothing)
                valuesOnDisk env >>= (@?= [2])
        , testCase "a version with another page size: promoted, but refused in WAL mode" $
            forM_ ["delete", "wal"] $ \mode ->
                withBase mode SharingConversation $ \env box -> do
                    versions <- mapM (\n -> writeWith box (ctx 1 1) (Just RestoreOriginal) ("INSERT INTO t VALUES (" <> n <> ")")) ["1", "2"]
                    let promoteOf h = promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
                    forM_ (zip versions ["1024", "16384"]) $ \(h, size) -> do
                        path <- expectRight =<< resolveVersionPath (sqliteToolboxVersioning (toolboxConfig box)) "mem" h
                        withProgram path $ \db -> mapM_ (Direct.exec db) ["PRAGMA journal_mode = DELETE", "PRAGMA page_size = " <> size, "VACUUM"]
                    withProgram (envBase env) $ \program ->
                        forM_ (zip3 versions ["1024", "16384"] [1, 2]) $ \(h, size, row) ->
                            if mode == "wal"
                                then do
                                    refusedWith size =<< promoteOf h
                                    valuesIn program >>= (@?= [])
                                else do
                                    _ <- expectRight =<< promoteOf h
                                    valuesIn program >>= (@?= [row])
                                    textOf program "PRAGMA integrity_check" >>= (@?= "ok")
                                    withProgram (envBase env) (`textOf` "PRAGMA page_size") >>= (@?= size)
        , testGroup
            "another program keeps writing"
            [ testCase (Text.unpack mode <> ": every version is of one moment, and no write is lost") $
                withBase mode SharingToolCall $ \env box -> do
                    withProgram (envBase env) $ \program -> Direct.exec program "CREATE TABLE pairs (a, b); INSERT INTO pairs VALUES (0, 0)"
                    written <- newIORef (0 :: Int)
                    stopped <- newEmptyMVar
                    let writeOn = withProgram (envBase env) $ \program -> forever $ do
                            Direct.exec program "INSERT INTO t VALUES (1); BEGIN IMMEDIATE; UPDATE pairs SET a = a + 1; UPDATE pairs SET b = b + 1; INSERT INTO t VALUES (1); COMMIT"
                            modifyIORef' written (+ 1)
                            threadDelay 1000
                    writer <- forkIO (void (try writeOn :: IO (Either SomeException ())) `finally` putMVar stopped ())
                    promoted <- flip finally (killThread writer >> takeMVar stopped) $
                        fmap sum . mapM (const (roundOf box)) $ [1 .. 100 :: Int]
                    n <- readIORef written
                    withProgram (envBase env) $ \program -> do
                        textOf program "PRAGMA integrity_check" >>= (@?= "ok")
                        textOf program "SELECT a = b FROM pairs" >>= (@?= "1")
                        a <- read . Text.unpack <$> textOf program "SELECT a FROM pairs"
                        assertBool (show (n, a :: Int)) (a == n || a == n + 1)
                        textOf program "SELECT count(*) FROM t WHERE x = 2" >>= (@?= Text.pack (show promoted))
            | mode <- ["wal", "delete"]
            ]
        ]
  where
    -- 1 when its promote went through
    roundOf :: Toolbox -> IO Int
    roundOf box = do
        h <- write box (ctx 1 1) "INSERT INTO t VALUES (2)"
        r <- expectRight =<< executeQuery silent box (ctx 1 1) (SqliteQueryInput "SELECT a = b FROM pairs" (Just (RestoreSnapshot h)))
        resultRows r @?= [[Aeson.Number 1]]
        result <- promoteSnapshot box (ctx 1 1) (PromoteInput (Just (RestoreSnapshot h)))
        case result of
            Right _ -> pure 1
            Left _ -> 0 <$ refusedWith "nothing was promoted" result

data Env = Env
    { envRoot :: FilePath
    , envBase :: FilePath
    }

withBase :: Text -> SqliteSharing -> (Env -> Toolbox -> IO a) -> IO a
withBase = withBaseKeeping keepAllSnapshots

-- | A versioned toolbox named @mem@ whose base, in this journal mode, holds an empty table @t (x INTEGER)@.
withBaseKeeping :: SqliteRetention -> Text -> SqliteSharing -> (Env -> Toolbox -> IO a) -> IO a
withBaseKeeping retention mode sharing act =
    withSystemTempDirectory "sqlite-promote" $ \dir -> do
        let env = Env (dir </> "versions") (dir </> "base.sqlite")
        seed mode (envBase env)
        newBox sharing retention env >>= act env

seed :: Text -> FilePath -> IO ()
seed mode path = withProgram path $ \db -> Direct.exec db ("PRAGMA journal_mode = " <> mode <> "; CREATE TABLE t (x INTEGER)")

newBox :: SqliteSharing -> SqliteRetention -> Env -> IO Toolbox
newBox sharing retention env =
    either assertFailure pure
        =<< initializeToolbox
            silent
            SqliteToolboxDescription
                { sqliteToolboxName = "mem"
                , sqliteToolboxDescription = "memory"
                , sqliteToolboxVersioning = SqliteVersioned sharing (Just (envRoot env)) (envBase env) retention
                , sqliteToolboxActivation = Nothing
                }

-- | Another program's connection.
withProgram :: FilePath -> (Direct.Database -> IO a) -> IO a
withProgram path act = bracket (Direct.open (Text.pack path)) Direct.close $ \db -> do
    Direct.exec db "PRAGMA busy_timeout = 20000"
    act db

-- | A program wrote this in WAL mode, and ended without closing the database.
leaveWal :: FilePath -> Text -> IO ()
leaveWal database sql = do
    let files = [database <> suffix | suffix <- ["", "-wal", "-shm"]]
    withProgram database $ \program -> do
        Direct.exec program sql
        mapM_ (\f -> copyFile f (f <> ".kept")) files
    mapM_ (\f -> copyFile (f <> ".kept") f >> removeFile (f <> ".kept")) files

-- | Breaks the page of the table.
damage :: FilePath -> IO ()
damage path = do
    bytes <- BS.readFile path
    BS.writeFile path (BS.take 4096 bytes <> BS.replicate 4096 0x55 <> BS.drop 8192 bytes)

modeOf :: FilePath -> IO Int
modeOf path = fromIntegral . (.&. 0o777) . fileMode <$> getFileStatus path

valuesIn :: Direct.Database -> IO [Int]
valuesIn db = map read . words . Text.unpack <$> textOf db "SELECT coalesce(group_concat(x, ' '), '') FROM (SELECT x FROM t ORDER BY rowid)"

-- | As a program that opens the database now sees it.
valuesOnDisk :: Env -> IO [Int]
valuesOnDisk env = withProgram (envBase env) valuesIn

textOf :: Direct.Database -> Text -> IO Text
textOf db sql = bracket (Direct.prepare db sql) Direct.finalize $ \statement -> do
    _ <- Direct.step statement
    Direct.columnText statement 0

refusedWith :: Text -> Either QueryError PromoteResult -> IO ()
refusedWith words' result = case result of
    Left err -> assertBool (Text.unpack (queryErrorText err)) (words' `Text.isInfixOf` queryErrorText err)
    Right _ -> assertFailure "the promote succeeded"

failed :: Either QueryError PromoteResult -> IO ()
failed = either (const (pure ())) (const (assertFailure "the promote succeeded"))

write :: Toolbox -> ToolExecutionContext -> Text -> IO SqliteVersionHandle
write box c = writeWith box c Nothing

writeWith :: Toolbox -> ToolExecutionContext -> Maybe RestoreFrom -> Text -> IO SqliteVersionHandle
writeWith box c from sql = do
    r <- expectRight =<< executeQuery silent box c (SqliteQueryInput sql from)
    maybe (assertFailure "write returned no versionHandle") pure (resultVersionHandle r)

ctx :: Int -> Int -> ToolExecutionContext
ctx s t =
    mkMinimalContext
        (SessionId (UUID.fromWords 0 0 0 (fromIntegral s)))
        (ConversationId (UUID.fromWords 0 0 0 (fromIntegral s)))
        (TurnId (UUID.fromWords 0 0 0 (fromIntegral (100 + t))))
        (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (\e -> assertFailure ("unexpected error: " ++ show e)) pure
