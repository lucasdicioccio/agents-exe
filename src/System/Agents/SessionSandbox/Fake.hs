{-# LANGUAGE LambdaCase #-}

{- | A backend that keeps its instances and snapshots in memory, files
included, for tests of the session sandbox lifecycle and its lineage
(@todos/session-sandbox.md@ §5, §7): an instance created from a snapshot
gets that snapshot's files, a snapshot copies its instance's files, and
nothing is shared between instances. A test writes and reads an
instance's files directly, as a tool inside would. It runs no command:
'sbExec' gives @true@.
-}
module System.Agents.SessionSandbox.Fake (
    FakeSandbox (..),
    FakeBox (..),
    fakeSandbox,
    fakeWrite,
    fakeFiles,
    fakeFileOf,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Monad (when)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)

import System.Agents.SessionSandbox.Backend
import System.Agents.SessionSandbox.Podman (labelHost, labelSession, labelStore)
import System.Agents.SessionSandbox.Spec (SnapshotKind (..))
import System.Agents.Tools.ScriptRuntime (Launch (..))

-- | One instance: whether it runs, its files, and the snapshot it was created from.
data FakeBox = FakeBox
    { fbRunning :: Bool
    , fbFiles :: Map.Map FilePath Text
    , fbFrom :: Maybe Text
    , fbLabels :: [(Text, Text)]
    }
    deriving (Show, Eq)

data FakeSandbox = FakeSandbox
    { fsBackend :: SandboxBackend
    , fsInstances :: TVar (Map.Map Text FakeBox)
    , fsSnapshots :: TVar (Map.Map Text (Map.Map FilePath Text))
    , fsSnapshotLabels :: TVar (Map.Map Text [(Text, Text)])
    -- ^ Those a snapshot was taken with; one put in 'fsSnapshots' by hand has the store id given to 'fakeSandbox'.
    , fsFailCreate :: TVar Bool
    , fsTimes :: TVar (Map.Map Text (UTCTime, Maybe UTCTime))
    -- ^ When each instance last started, and ended.
    }

{- | A fake backend on this host. The store id labels what is made without a
manager, which gives its own store's.
-}
fakeSandbox :: SandboxHostId -> Text -> IO FakeSandbox
fakeSandbox host store = do
    insts <- newTVarIO Map.empty
    snaps <- newTVarIO Map.empty
    snapLabels <- newTVarIO Map.empty
    failCreate <- newTVarIO False
    times <- newTVarIO Map.empty
    let ref = InstanceRef "fake" host
        own = [(labelHost, hostIdText host), (labelStore, store)]
        labelsFrom ls = InstanceLabels (lookup labelSession ls) (lookup labelStore ls) (lookup labelHost ls)
        b =
            SandboxBackend
                { sbName = "fake"
                , sbHost = host
                , sbProbe = pure (BackendSupport (Right ()) [SnapshotFilesystem] (Just True) [])
                , sbCreate = \name _ labels from -> atomically $ do
                    failing <- readTVar failCreate
                    if failing
                        then pure (Left (SandboxFailed "create" "refused by the fake"))
                        else do
                            m <- readTVar snaps
                            case from of
                                Just s | Nothing <- Map.lookup s.snName m -> pure (Left (SandboxFailed "create" "no such snapshot"))
                                _ -> do
                                    let files = maybe Map.empty (\s -> Map.findWithDefault Map.empty s.snName m) from
                                        allLabels = labels <> own
                                    modifyTVar' insts (Map.insert name (FakeBox False files ((.snName) <$> from) allLabels))
                                    pure (Right (ref name))
                , sbStart = \r -> getCurrentTime >>= \now -> atomically $ do
                    m <- readTVar insts
                    when (maybe False (not . (.fbRunning)) (Map.lookup r.irName m)) $ modifyTVar' times (Map.insert r.irName (now, Nothing))
                    case Map.lookup r.irName m of
                        Nothing -> pure (Left (SandboxFailed "start" "no such instance"))
                        Just i -> Right () <$ writeTVar insts (Map.insert r.irName i{fbRunning = True} m)
                , sbStop = \r -> getCurrentTime >>= \now -> atomically $ do
                    modifyTVar' times (Map.adjust (\(s, e) -> (s, e <|> Just now)) r.irName)
                    Right () <$ modifyTVar' insts (Map.adjust (\i -> i{fbRunning = False}) r.irName)
                , sbRemove = \r -> atomically $ Right () <$ modifyTVar' insts (Map.delete r.irName)
                , sbRemoveStopped = \r -> atomically $ do
                    runs <- maybe False (.fbRunning) . Map.lookup r.irName <$> readTVar insts
                    if runs then pure (Left (SandboxFailed "remove" "it is running")) else Right () <$ modifyTVar' insts (Map.delete r.irName)
                , sbStatus = \r ->
                    readTVarIO insts >>= \m -> pure $ case Map.lookup r.irName m of
                        Nothing -> InstanceUnknown
                        Just i -> if i.fbRunning then InstanceRunning else InstanceStopped
                , sbRanAt = \r -> do
                    m <- readTVarIO insts
                    ts <- readTVarIO times
                    pure $ case (Map.lookup r.irName m, Map.lookup r.irName ts) of
                        (Just _, Just (s, Nothing)) -> RanSince s
                        (Just _, Just (s, Just e)) -> RanUntil s e
                        _ -> RanNever
                , sbList = do
                    m <- readTVarIO insts
                    pure [(ref n, labelsFrom i.fbLabels) | (n, i) <- Map.toList m]
                , sbInstanceLabels = \r -> maybe LabelsGone (LabelsFound . labelsFrom . (.fbLabels)) . Map.lookup r.irName <$> readTVarIO insts
                , sbSnapshot = \r _ name labels -> atomically $ do
                    m <- readTVar insts
                    case Map.lookup r.irName m of
                        Nothing -> pure (Left (SandboxFailed "snapshot" "no such instance"))
                        Just i -> do
                            modifyTVar' snaps (Map.insert name i.fbFiles)
                            modifyTVar' snapLabels (Map.insert name (labels <> own))
                            pure (Right (SnapshotRef "fake" host name, Just (fromIntegral (100 + Map.size i.fbFiles))))
                , sbDropSnapshot = \r -> atomically $ do
                    used <- any ((== Just r.snName) . (.fbFrom)) <$> readTVar insts
                    if used
                        then pure (Left (SandboxFailed "drop-snapshot" "image is in use by a container"))
                        else Right () <$ modifyTVar' snaps (Map.delete r.snName)
                , sbListSnapshots = do
                    ls <- readTVarIO snapLabels
                    map (\n -> (SnapshotRef "fake" host n, labelsFrom (Map.findWithDefault own n ls))) . Map.keys <$> readTVarIO snaps
                , sbSnapshotLabels = \r -> do
                    ls <- readTVarIO snapLabels
                    m <- readTVarIO snaps
                    pure (if Map.member r.snName m then LabelsFound (labelsFrom (Map.findWithDefault own r.snName ls)) else LabelsGone)
                , sbSnapshotExists = \r -> Map.member r.snName <$> readTVarIO snaps
                , sbPinSnapshot = \r name -> atomically $ do
                    m <- readTVar snaps
                    case Map.lookup r.snName m of
                        Nothing -> pure (Left (SandboxFailed "pin-snapshot" "image not known"))
                        Just files -> do
                            writeTVar snaps (Map.insert name files m)
                            modifyTVar' snapLabels (\ls -> maybe ls (\l -> Map.insert name l ls) (Map.lookup r.snName ls))
                            pure (Right (SnapshotRef "fake" host name))
                , sbSaveSnapshot = \r _ -> Launch "echo" ["archive of " <> Text.unpack r.snName] [] Nothing
                , sbDiskUsed = \r _ -> do
                    m <- readTVarIO insts
                    pure $ case Map.lookup r.irName m of
                        Nothing -> Left (SandboxFailed "disk" "no such instance")
                        Just i -> Right (sum (map (fromIntegral . Text.length) (Map.elems i.fbFiles)))
                , sbSnapshotAdds = \r _ -> fmap (sum . map (fromIntegral . Text.length) . Map.elems) . Map.lookup r.snName <$> readTVarIO snaps
                , sbImageLayers = \n -> do
                    m <- readTVarIO snaps
                    pure (Just (ImageLayer "image" 100 : [ImageLayer n (fromIntegral (Map.size fs)) | Just fs <- [Map.lookup n m]]))
                , sbExec = \_ _ -> Launch "true" [] [] Nothing
                }
    pure (FakeSandbox b insts snaps snapLabels failCreate times)

-- | Write a file in an instance, as a tool inside would. 'False' when there is no such instance.
fakeWrite :: FakeSandbox -> Text -> FilePath -> Text -> IO Bool
fakeWrite fs name path content = atomically $ do
    m <- readTVar fs.fsInstances
    case Map.lookup name m of
        Nothing -> pure False
        Just i -> True <$ writeTVar fs.fsInstances (Map.insert name i{fbFiles = Map.insert path content i.fbFiles} m)

-- | The files of an instance.
fakeFiles :: FakeSandbox -> Text -> IO (Maybe (Map.Map FilePath Text))
fakeFiles fs name = fmap (.fbFiles) . Map.lookup name <$> readTVarIO fs.fsInstances

-- | One file of an instance.
fakeFileOf :: FakeSandbox -> Text -> FilePath -> IO (Maybe Text)
fakeFileOf fs name path = (>>= Map.lookup path) <$> fakeFiles fs name
