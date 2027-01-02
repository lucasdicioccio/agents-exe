{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The sandbox of an @agents-exe run@ session, kept in its session file
(@todos/session-sandbox.md@ §10, "agents-exe run"): the records of the
session and of its archives, and the rows of their snapshots, under the
file's @sandbox@ key. The next @run --session-file@ starts from them, and
@session-print@ prints them.

A run has no database: its records live in memory while it runs and are
written into the file with each session write. The file is read with
'Session'\'s own parser, which ignores the key.
-}
module System.Agents.SessionSandbox.RunFile (
    SandboxSection (..),
    sandboxSectionKey,
    sandboxSection,
    loadSandboxSection,
    readSandboxSection,
    openRunStore,
    writeSessionWithSandbox,
    renderSandboxSection,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import System.Directory (canonicalizePath)

import System.Agents.Session.Types (Session, SessionId (..))
import System.Agents.SessionSandbox.Backend (InstanceRef (..), hostIdText)
import System.Agents.SessionSandbox.Meter (Meter)
import System.Agents.SessionSandbox.Spec (SandboxSpec (..), snapshotKindText)
import System.Agents.SessionSandbox.Store
import System.Agents.SessionStore (replaceFile)

-- | What a session file keeps of its sandbox.
data SandboxSection = SandboxSection
    { ssRecords :: [(SessionId, SandboxRecord)]
    , ssSnapshots :: [SnapshotRow]
    , ssStore :: Maybe (Text, Text)
    -- ^ The store id of the file's containers and snapshots, and where the file was; none in a file of an earlier version.
    , ssMeters :: [(SessionId, Meter)]
    }
    deriving (Show, Eq)

instance ToJSON SandboxSection where
    toJSON s =
        Aeson.object $
            [ "records" .= [Aeson.object ["session_id" .= sid, "record" .= r] | (sid, r) <- s.ssRecords]
            , "snapshots" .= s.ssSnapshots
            ]
                <> ["store" .= Aeson.object ["id" .= i, "file" .= f] | Just (i, f) <- [s.ssStore]]
                <> ["meters" .= [Aeson.object ["session_id" .= sid, "meter" .= m] | (sid, m) <- s.ssMeters] | not (null s.ssMeters)]

instance FromJSON SandboxSection where
    parseJSON = Aeson.withObject "SandboxSection" $ \o -> do
        recs <- o .: "records"
        SandboxSection
            <$> mapM (Aeson.withObject "record" (\r -> (,) <$> r .: "session_id" <*> r .: "record")) recs
            <*> o .: "snapshots"
            <*> (o .:? "store" >>= traverse (Aeson.withObject "store" (\st -> (,) <$> st .: "id" <*> st .: "file")))
            <*> (o .:? "meters" >>= mapM (Aeson.withObject "meter" (\m -> (,) <$> m .: "session_id" <*> m .: "meter")) . fromMaybe [])

-- | The key of the section in a session file.
sandboxSectionKey :: Text
sandboxSectionKey = "sandbox"

-- | Everything a store holds: a run's store holds its own session's and archives' only.
sandboxSection :: SandboxStore -> IO SandboxSection
sandboxSection st = SandboxSection <$> st.sstList <*> st.sstSnapshots <*> pure (Just (st.sstIdentity.siId, st.sstIdentity.siPlace)) <*> st.sstMeters

-- | Put a section's records and rows into a store.
loadSandboxSection :: SandboxStore -> SandboxSection -> IO ()
loadSandboxSection st s = do
    forM_ s.ssRecords $ \(sid, r) -> st.sstPut sid r
    forM_ s.ssSnapshots st.sstPutSnapshot
    forM_ s.ssMeters $ \(sid, m) -> st.sstMeter sid (const (Just m))

-- | The section of a session file, if it has one.
readSandboxSection :: FilePath -> IO (Either String (Maybe SandboxSection))
readSandboxSection path = do
    raw <- try (LBS.readFile path)
    pure $ case raw of
        Left (_ :: IOException) -> Right Nothing
        Right bytes -> case Aeson.eitherDecode bytes of
            Left _ -> Right Nothing
            Right (Aeson.Object o) -> case KeyMap.lookup (Key.fromText sandboxSectionKey) o of
                Nothing -> Right Nothing
                Just v -> Just <$> Aeson.parseEither parseJSON v
            Right _ -> Right Nothing

{- | The store of a run: in memory, with what the session file holds, under
the file's own store id. A copy of a session file gets another id, so that it
never touches the container of the original's session: the file is a copy when
the one it says it was is still there, with the same id.
-}
openRunStore :: Maybe FilePath -> IO (Either String SandboxStore)
openRunStore mFile = do
    fresh <- newStoreId
    place <- maybe (pure "") (fmap Text.pack . canonicalizePath) mFile
    maybe (pure (Right Nothing)) readSandboxSection mFile >>= \case
        Left err -> pure (Left err)
        Right section -> do
            identity <- case section >>= (.ssStore) of
                Nothing -> pure (StoreIdentity fresh place Nothing)
                Just (i, was) -> do
                    original <- if was == place then pure (Right Nothing) else readSandboxSection (Text.unpack was)
                    let copied = either (const True) (maybe False (\s -> fmap fst s.ssStore == Just i)) original
                    pure (if copied then StoreIdentity fresh place (Just i) else StoreIdentity i place Nothing)
            st <- mkMemorySandboxStoreAs identity
            mapM_ (loadSandboxSection st) section
            pure (Right st)

-- | Write a session file with the store's section, when the store has records.
writeSessionWithSandbox :: SandboxStore -> FilePath -> Session -> IO ()
writeSessionWithSandbox st path sess = do
    section <- sandboxSection st
    let value = case toJSON sess of
            Aeson.Object o | not (null section.ssRecords) -> Aeson.Object (KeyMap.insert (Key.fromText sandboxSectionKey) (toJSON section) o)
            other -> other
    replaceFile path (Aeson.encode value <> "\n")

{- | The section as markdown, for @session-print@: the state of the
session's record and its snapshot chain, newest first; with the archives
('True'), each archive's record and chain after it.
-}
renderSandboxSection :: Bool -> SessionId -> SandboxSection -> Text
renderSandboxSection withArchives sid s =
    Text.unlines $
        ["## Sandbox", ""]
            <> concat [recordLines r | r <- ordered]
  where
    byId = Map.fromList [(row.snapId, row) | row <- s.ssSnapshots]
    ordered = [x | x@(k, _) <- s.ssRecords, k == sid] <> [x | withArchives, x@(k, _) <- s.ssRecords, k /= sid]
    recordLines :: (SessionId, SandboxRecord) -> [Text]
    recordLines (k, r) =
        [ (if k == sid then "- **this session** (" else "- archive " <> sidText k <> " (")
            <> sandboxStateText r.recState
            <> "): "
            <> r.recBackend
            <> " on "
            <> hostIdText r.recHost
            <> ", image `"
            <> r.recSpec.specImage
            <> "`"
            <> maybe "" (\i -> ", instance `" <> i.irName <> "`") r.recInstance
            <> maybe "" (\d -> ", " <> d) r.recDetail
        ]
            <> [ "    - snapshot `" <> row.snapId <> "`: " <> snapshotKindText row.snapKind <> ", after turn " <> tshow row.snapTurnCount <> ", " <> snapshotReasonText row.snapReason <> maybe "" (\l -> " \"" <> l <> "\"") row.snapLabel <> maybe "" (\b -> ", " <> tshow b <> " bytes") row.snapSizeBytes <> ", " <> tshow row.snapCreatedAt
               | row <- chain (8192 :: Int) r.recSnapshot
               ]
    chain :: Int -> Maybe Text -> [SnapshotRow]
    chain n = \case
        Just i | n > 0, Just row <- Map.lookup i byId -> row : chain (n - 1) row.snapParent
        _ -> []
    sidText (SessionId u) = UUID.toText u
    tshow :: (Show a) => a -> Text
    tshow = Text.pack . show
