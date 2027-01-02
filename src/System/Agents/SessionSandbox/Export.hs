{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A snapshot of a session's sandbox as an archive that @podman load@ takes,
read piece by piece while the backend writes it.

Nothing here touches the session's container, and no lock of its sandbox is
held: the snapshot gets a second name for the time of the export
('sbPinSnapshot'), so retention, a deletion and a sweep take the first one
away and leave what is being read. The second name is noted in the store like
any snapshot, again and again while the export lasts, so that what a crash
leaves behind is swept.

What is not on the snapshot is not exported in its place: a container that has
changed since is refused ('ExportUnsaved'), unless the snapshot is named.
-}
module System.Agents.SessionSandbox.Export (
    SnapshotExport (..),
    ExportRefusal (..),
    ExportBroken (..),
    exportCode,
    exportText,
    withSnapshotExport,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, wait, withAsync)
import Control.Concurrent.STM
import Control.Exception (Exception, IOException, SomeAsyncException, SomeException, bracket, catch, fromException, throwIO, try)
import Control.Monad (forever, unless, void, when)
import qualified Data.ByteString as ByteString
import Data.Foldable (for_)
import Data.IORef
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUIDv4
import System.Directory (removePathForcibly)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, IOMode (..), hClose, hSetBinaryMode, withFile)
import System.IO.Temp (createTempDirectory)
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcessGroup)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc)
import System.Timeout (timeout)

import System.Agents.Session.Types (SessionId (..))
import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Manager
import System.Agents.SessionSandbox.Ownership (snapshotKey)
import System.Agents.SessionSandbox.Store
import System.Agents.Tools.ScriptRuntime (Launch (..))

-- | An export that has begun: the backend gave its first bytes.
data SnapshotExport = SnapshotExport
    { seSnapshot :: SnapshotRow
    , seBytes :: Integer
    -- ^ What the backend says of its size: the archive is a little larger.
    , seImage :: Text
    -- ^ The name of the image in the archive.
    , seNext :: IO ByteString.ByteString
    {- ^ The next piece; empty at the end, which is only reached when the
    backend says that it has written everything. Throws 'ExportBroken'
    otherwise.
    -}
    }

-- | The archive ended before it was complete.
newtype ExportBroken = ExportBroken Text
    deriving (Show)

instance Exception ExportBroken

-- | Why there is no export.
data ExportRefusal
    = -- | The operator did not allow it.
      ExportOff
    | ExportNoSandbox
    | -- | The sandbox was never snapshotted.
      ExportNoSnapshot
    | -- | The named snapshot is none of this session's.
      ExportUnknown
    | -- | The session uses the sandbox of this one.
      ExportShared SessionId
    | -- | No snapshot was named, and the container has files that the newest one may lack.
      ExportUnsaved SandboxState
    | ExportElsewhere SandboxHostId
    | -- | Bytes, and the most allowed.
      ExportTooLarge Integer Integer
    | -- | This many are going on.
      ExportBusy Int
    | -- | It is recorded, and the backend does not have it.
      ExportGone Text
    | ExportFailed SandboxError
    deriving (Show, Eq)

-- | The code of a refusal, for clients.
exportCode :: ExportRefusal -> Text
exportCode = \case
    ExportOff -> "sandbox_export_disabled"
    ExportNoSandbox -> "no_sandbox"
    ExportNoSnapshot -> "no_snapshot"
    ExportUnknown -> "unknown_snapshot"
    ExportShared _ -> "sandbox_shared"
    ExportUnsaved SbRunning -> "sandbox_running"
    ExportUnsaved _ -> "snapshot_outdated"
    ExportElsewhere _ -> "sandbox_elsewhere"
    ExportTooLarge _ _ -> "sandbox_export_too_large"
    ExportBusy _ -> "sandbox_export_busy"
    ExportGone _ -> "snapshot_gone"
    ExportFailed _ -> "sandbox_failed"

exportText :: ExportRefusal -> Text
exportText = \case
    ExportOff -> "this server does not let snapshots of sandboxes be downloaded (--session-sandbox-export)"
    ExportNoSandbox -> "this session has no sandbox"
    ExportNoSnapshot -> "the sandbox has no snapshot yet; POST /v1/sessions/:id/sandbox/snapshot takes one, once the sandbox was started"
    ExportUnknown -> "no such snapshot of this session; GET /v1/sessions/:id/sandbox lists them"
    ExportShared (SessionId owner) -> "this session uses the sandbox of session " <> UUID.toText owner <> ", which has the snapshots"
    ExportUnsaved st ->
        "the sandbox is "
            <> sandboxStateText st
            <> ", and its container may have changed since the newest snapshot. Take one with POST /v1/sessions/:id/sandbox/snapshot and name its id here (?snapshot=), or name an earlier one"
    ExportElsewhere h -> "the snapshot is on host " <> hostIdText h <> ": ask the server that runs there"
    ExportTooLarge n most -> "the snapshot takes " <> mb n <> " MB, over the limit of " <> mb most <> " MB (--session-sandbox-export-max-mb)"
    ExportBusy n -> "as many downloads as allowed are going on: " <> Text.pack (show n) <> " (--session-sandbox-exports). Try again later"
    ExportGone i -> "the snapshot " <> i <> " is recorded, but is no longer on this machine"
    ExportFailed e -> sandboxErrorText e
  where
    mb :: Integer -> Text
    mb n = Text.pack (show (n `div` (1024 * 1024)))

{- | Export a session's newest snapshot, or the one named, and hand it to the
action once its first bytes are there. When the action ends, in whatever way,
the backend's command is stopped and nothing is left of the export.
-}
withSnapshotExport :: SandboxManager -> SessionId -> Maybe Text -> (SnapshotExport -> IO a) -> IO (Either ExportRefusal a)
withSnapshotExport mgr sid asked act = case mgr.smConfig.scExport of
    Nothing -> pure (Left ExportOff)
    Just limits ->
        chosenSnapshot mgr sid asked >>= \case
            Left why -> pure (Left why)
            Right row -> case localBackend mgr of
                Left e -> pure (Left (ExportFailed e))
                Right b -> do
                    size <- maybe (maybe 0 (sum . map (.ilBytes)) <$> b.sbImageLayers row.snapRef) pure row.snapSizeBytes
                    if size > limits.elMaxBytes
                        then pure (Left (ExportTooLarge size limits.elMaxBytes))
                        else withSlot limits.elAtOnce $ withPinned mgr b row $ \pin ->
                            withArchive b pin (limits.elMaxBytes + limits.elMaxBytes `div` 4 + 16 * 1024 * 1024) $ \next ->
                                act (SnapshotExport row size pin.snName next)
  where
    withSlot most go = bracket take1 (`when` give) $ \ok -> if ok then go else pure (Left (ExportBusy most))
      where
        give = atomically $ modifyTVar' mgr.smExports (subtract 1)
        take1 = atomically $ do
            n <- readTVar mgr.smExports
            if n >= most then pure False else True <$ writeTVar mgr.smExports (n + 1)

{- | The snapshot to export, by the store alone. One that is named is the
session's when the session took it, or starts from it (as a fork does).
-}
chosenSnapshot :: SandboxManager -> SessionId -> Maybe Text -> IO (Either ExportRefusal SnapshotRow)
chosenSnapshot mgr sid asked =
    mgr.smStore.sstGet sid >>= \case
        Nothing -> pure (Left ExportNoSandbox)
        Just r | isJust r.recSharedFrom -> Left . ExportShared . maybe sid fst <$> ownerOf mgr sid
        Just r -> do
            rows <- mgr.smStore.sstSnapshots
            let byId i = find ((== i) . (.snapId)) rows
                saved = isJust r.recStoppedAs && r.recStoppedAs == r.recSnapshot
            pure $ case asked of
                Just i -> case byId i of
                    Just row | row.snapSession == sid || r.recSnapshot == Just i -> here row
                    _ -> Left ExportUnknown
                Nothing
                    | r.recHost /= mgr.smHosts.shLocal -> Left (ExportElsewhere r.recHost)
                    | isJust r.recInstance, not saved -> Left (ExportUnsaved r.recState)
                    | otherwise -> case r.recSnapshot of
                        Nothing -> Left ExportNoSnapshot
                        Just i -> maybe (Left (ExportGone i)) here (byId i)
  where
    here :: SnapshotRow -> Either ExportRefusal SnapshotRow
    here row
        | row.snapHost == mgr.smHosts.shLocal = Right row
        | otherwise = Left (ExportElsewhere row.snapHost)

-- | The snapshot under a name of its own, for as long as the action runs.
withPinned :: SandboxManager -> SandboxBackend -> SnapshotRow -> (SnapshotRef -> IO (Either ExportRefusal a)) -> IO (Either ExportRefusal a)
withPinned mgr b row act = do
    unique <- Text.take 12 . Text.filter (/= '-') . UUID.toText <$> UUIDv4.nextRandom
    let SessionId owner = row.snapSession
        -- not a session's id where a snapshot's name has it: a sweep takes it
        name = "export-" <> UUID.toText owner <> ":" <> row.snapId <> "-" <> unique
    bracket (pin name) (either (const (pure ())) (void . b.sbDropSnapshot)) $ \case
        Left why -> pure (Left why)
        Right ref -> withAsync (forever (threadDelay 60000000 >> quietly (note ref))) $ \_ -> act ref
  where
    source = SnapshotRef row.snapBackend row.snapHost row.snapRef
    -- again, so that it is not taken for what a crash left
    note :: SnapshotRef -> IO ()
    note ref = getCurrentTime >>= mgr.smStore.sstMade (snapshotKey ref.snName)
    pin name =
        b.sbPinSnapshot source name >>= \case
            Right ref -> pure (Right ref)
            Left e -> do
                there <- b.sbSnapshotExists source
                pure (Left (if there then ExportFailed e else ExportGone row.snapId))

{- | Run the backend's command, with a directory of its own for the files it
needs on the way, and give its output. At most so many bytes: a size that the
backend states does not count what an archive adds to each file.
-}
withArchive :: SandboxBackend -> SnapshotRef -> Integer -> (IO ByteString.ByteString -> IO a) -> IO (Either ExportRefusal a)
withArchive b ref most act =
    bracket scratch removePathForcibly $ \dir -> do
        inherited <- getEnvironment
        let Launch cmd args extra dirOf = b.sbSaveSnapshot ref most
            -- its own group, to be stopped with what it starts; no connection of the server stays open in it
            command nul = (proc cmd args){env = Just (("TMPDIR", dir) : extra <> filter ((`notElem` ("TMPDIR" : map fst extra)) . fst) inherited), cwd = dirOf, std_in = UseHandle nul, std_out = CreatePipe, std_err = CreatePipe, create_group = True, close_fds = True}
        withFile "/dev/null" ReadMode $ \nul ->
            bracket (try (createProcess (command nul))) (either (\(_ :: IOException) -> pure ()) (\(_, out, err, ph) -> stop ph >> mapM_ (mapM_ (quietly . hClose)) [out, err])) $ \case
                Right (_, Just out, Just err, ph) -> do
                    hSetBinaryMode out True
                    hSetBinaryMode err True
                    withAsync (lastOf err) $ \said -> do
                        given <- newIORef (0 :: Integer)
                        let next = piece given out ph said
                        try next >>= \case
                            Left (ExportBroken why) -> pure (Left (ExportFailed (SandboxFailed "export" why)))
                            Right first -> do
                                waiting <- newIORef (Just first)
                                Right <$> act (atomicModifyIORef' waiting (\w -> (Nothing, w)) >>= maybe next pure)
                Right _ -> pure (Left (ExportFailed (SandboxFailed "export" "its output cannot be read")))
                Left e -> pure (Left (ExportFailed (SandboxFailed "export" (Text.pack (show e)))))
  where
    scratch = do
        base <- fromMaybe "/var/tmp" <$> lookupEnv "TMPDIR"
        createTempDirectory base "agents-exe-export-"

    piece :: IORef Integer -> Handle -> ProcessHandle -> Async ByteString.ByteString -> IO ByteString.ByteString
    piece given out ph said = do
        chunk <- timeout 600000000 (ByteString.hGetSome out 65536) >>= maybe (throwIO (ExportBroken "nothing came for 10 minutes")) pure
        total <- atomicModifyIORef' given (\n -> let n' = n + fromIntegral (ByteString.length chunk) in (n', n'))
        when (total > most) $ throwIO (ExportBroken "the archive is larger than the snapshot's size and the limit allow (--session-sandbox-export-max-mb)")
        when (ByteString.null chunk) $
            ended ph 1500 >>= \case
                Just ExitSuccess | total > 0 -> pure ()
                code -> do
                    why <- timeout 1000000 (wait said)
                    throwIO . ExportBroken $
                        maybe "its command does not end" (\c -> "its command ended with " <> Text.pack (show c)) code
                            <> maybe "" ((": " <>) . Text.strip . Text.decodeUtf8Lenient) why
        pure chunk

    lastOf :: Handle -> IO ByteString.ByteString
    lastOf h = go ByteString.empty
      where
        go kept =
            ByteString.hGetSome h 4096 >>= \chunk ->
                if ByteString.null chunk then pure kept else go (ByteString.takeEnd 2000 (kept <> chunk))

-- | Its exit code, looked for this many times, 20 ms apart.
ended :: ProcessHandle -> Int -> IO (Maybe ExitCode)
ended ph n =
    getProcessExitCode ph >>= \case
        Nothing | n > 0 -> threadDelay 20000 >> ended ph (n - 1)
        code -> pure code

-- | Stop a command that still runs, and wait for its end.
stop :: ProcessHandle -> IO ()
stop ph = do
    over <- getProcessExitCode ph
    unless (isJust over) $ do
        signal sigTERM
        gone <- ended ph 250
        unless (isJust gone) $ signal sigKILL >> void (ended ph 250)
  where
    signal :: Signal -> IO ()
    signal s = getPid ph >>= \pid -> for_ pid (quietly . signalProcessGroup s)

quietly :: IO () -> IO ()
quietly io = io `catch` \(e :: SomeException) -> case fromException e of
    Just (async :: SomeAsyncException) -> throwIO async
    Nothing -> pure ()
