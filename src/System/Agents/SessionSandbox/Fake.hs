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

import Control.Concurrent.STM
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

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
    , fsFailCreate :: TVar Bool
    }

-- | A fake backend on this host, labelling its instances with this store id.
fakeSandbox :: SandboxHostId -> Text -> IO FakeSandbox
fakeSandbox host store = do
    insts <- newTVarIO Map.empty
    snaps <- newTVarIO Map.empty
    failCreate <- newTVarIO False
    let ref = InstanceRef "fake" host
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
                                        allLabels = [(labelHost, hostIdText host), (labelStore, store)] <> labels
                                    modifyTVar' insts (Map.insert name (FakeBox False files ((.snName) <$> from) allLabels))
                                    pure (Right (ref name))
                , sbStart = \r -> atomically $ do
                    m <- readTVar insts
                    case Map.lookup r.irName m of
                        Nothing -> pure (Left (SandboxFailed "start" "no such instance"))
                        Just i -> Right () <$ writeTVar insts (Map.insert r.irName i{fbRunning = True} m)
                , sbStop = \r -> atomically $ Right () <$ modifyTVar' insts (Map.adjust (\i -> i{fbRunning = False}) r.irName)
                , sbRemove = \r -> atomically $ Right () <$ modifyTVar' insts (Map.delete r.irName)
                , sbStatus = \r ->
                    readTVarIO insts >>= \m -> pure $ case Map.lookup r.irName m of
                        Nothing -> InstanceUnknown
                        Just i -> if i.fbRunning then InstanceRunning else InstanceStopped
                , sbList = do
                    m <- readTVarIO insts
                    pure [(ref n, InstanceLabels (lookup labelSession i.fbLabels) (lookup labelStore i.fbLabels) (lookup labelHost i.fbLabels)) | (n, i) <- Map.toList m]
                , sbSnapshot = \r _ name -> atomically $ do
                    m <- readTVar insts
                    case Map.lookup r.irName m of
                        Nothing -> pure (Left (SandboxFailed "snapshot" "no such instance"))
                        Just i -> do
                            modifyTVar' snaps (Map.insert name i.fbFiles)
                            pure (Right (SnapshotRef "fake" host name, Just (fromIntegral (100 + Map.size i.fbFiles))))
                , sbDropSnapshot = \r -> atomically $ Right () <$ modifyTVar' snaps (Map.delete r.snName)
                , sbListSnapshots = map (SnapshotRef "fake" host) . Map.keys <$> readTVarIO snaps
                , sbSnapshotExists = \r -> Map.member r.snName <$> readTVarIO snaps
                , sbDiskUsed = \r _ -> do
                    m <- readTVarIO insts
                    pure $ case Map.lookup r.irName m of
                        Nothing -> Left (SandboxFailed "disk" "no such instance")
                        Just i -> Right (sum (map (fromIntegral . Text.length) (Map.elems i.fbFiles)))
                , sbImageLayers = \n -> do
                    m <- readTVarIO snaps
                    pure (Just (ImageLayer "image" 100 : [ImageLayer n (fromIntegral (Map.size fs)) | Just fs <- [Map.lookup n m]]))
                , sbExec = \_ _ -> Launch "true" [] [] Nothing
                }
    pure (FakeSandbox b insts snaps failCreate)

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
