{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeOperators #-}

{- | Session storage management with multi-location support.

This module provides functionality to store and list sessions
using configurable file prefixes. Sessions can be read from multiple
locations while always writing to a single designated location.

The file naming pattern is @conv.<uuid>.json@.

Multi-location support allows:
- Reading sessions from multiple directories (e.g., project-local, global)
- Writing all new sessions to a single unified location
- Deduplication by ConversationId with priority based on location order

In addition to the legacy file-based 'SessionStore', this module defines a
pluggable 'SessionBackend' interface with SQLite and composite fallback
implementations for durable workflow support.
-}
module System.Agents.SessionStore (
    -- * Session Backend Interface
    SessionBackend (..),
    sessionIdToConversationId,
    conversationIdToSessionId,

    -- * Session Metadata
    SessionLabels (..),
    noLabels,
    SessionMeta (..),
    SessionSecurity (..),
    noSecurity,
    encodeSecurity,
    decodeSecurity,
    encodeSessionTools,
    decodeSessionTools,
    encodeCause,
    decodeCause,
    freshSessionMeta,
    maxSessionNameLength,
    normalizeSessionName,
    HelperCallInfo (..),
    StoredNarrow (..),
    storedNarrow,
    smNarrow,
    encodeHelperCall,
    decodeHelperCall,
    effectiveRelation,
    SessionQuery (..),
    allSessionsQuery,
    hidesArchives,
    matchesQuery,
    VersionConflict (..),

    -- * Session Catalog
    SessionCatalog (..),
    CatalogEntry (..),
    SessionNode (..),
    SessionFamily (..),
    emptyCatalog,
    fileCatalog,
    backendCatalog,
    unionCatalog,
    defaultSessionsDatabase,
    withSqliteBackendIfPresent,
    withStoredSessions,
    isFileBusy,

    -- * File Backend
    FileSessionStore (..),
    mkFileSessionStore,
    fileSessionBackend,

    -- * SQLite Backend
    SqliteSessionStore (..),
    mkSqliteSessionStore,
    initializeSessionSchema,
    Migration (..),
    runMigrations,

    -- * Composite Backend
    CompositeSessionStore (..),
    mkCompositeSessionStore,

    -- * Legacy Session Store
    SessionStore (..),
    defaultSessionStore,
    mkSessionStore,
    mkSimpleSessionStore,

    -- * Path resolution
    resolveSessionPath,

    -- * Low-level operations, mostly to implement command-line bypasses
    readSessionFromFile,
    storeSessionToFile,
    loadSessionFile,
    replaceFile,

    -- * File path operations
    sessionFilePath,
    sessionWritePath,

    -- * Session storage operations
    storeSession,
    storeSessionBelow,
    readSession,

    -- * Listing sessions
    listSessions,
    SessionFileInfo (..),
    findSessionFiles,
    isSessionFile,
) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, catch, evaluate, finally, onException, try)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Monad (filterM, forM, forM_, join, unless)
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isControl, isSpace)
import Data.Functor.Identity (Identity (..))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (UTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import Database.SQLite.Simple (Connection, Only (..), Query (..), execute, execute_, query, query_, withConnection, withTransaction, (:.) (..))
import Database.SQLite.Simple.QQ (sql)
import Database.SQLite.Simple.ToField (toField)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, getFileSize, getHomeDirectory, getModificationTime, listDirectory, removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (..), hClose, openBinaryFile, openBinaryTempFileWithDefaultPermissions)
import System.IO.Error (ioeGetErrorString)
import qualified System.Posix.Files as Posix

import System.Agents.Base (ConversationId (..), DeclaredToolSpec)
import System.Agents.ExpectedAddress (Expected (..), decodeExpected, encodeExpected, expectAddress, expectedOwn, isExpecting, noExpected)
import System.Agents.FailureCause (FailureCause, failureCausePairs, parseFailureCause)
import System.Agents.ModelAddress (parseExpectedAddress, renderAddress)
import System.Agents.SessionBudget (SessionBudget, decodeSessionBudget, encodeSessionBudget)
import System.Agents.Session.Narrow (SessionNarrow, isNoNarrow)
import System.Agents.SessionSandbox.Spec (HelperSandbox)
import System.Agents.Session.Types (
    HelperReportMode (..),
    Session (..),
    SessionId (..),
    SessionRelation (..),
    SessionStatus (..),
    parseSessionRelation,
    sessionRelationText,
    parseSessionStatus,
    sessionStatusOf,
    sessionStatusText,
 )
import System.Agents.Tools.Bindings.Types (ScopedBinding)
import System.Agents.Tools.Params.Types (ParamName)

-------------------------------------------------------------------------------
-- Session Backend Interface
-------------------------------------------------------------------------------

{- | Abstract backend interface for durable session storage.

A 'SessionBackend' hides the details of where and how sessions are persisted,
allowing agents to store sessions in files, SQLite, or a composite of multiple
backends without changing the caller.

Every stored session carries a 'SessionMeta'. Each write increments its
version: 'sbCompareAndStore' only writes when the version is the one the
caller loaded, so concurrent writers detect each other.
-}
data SessionBackend = SessionBackend
    { sbStore :: SessionId -> Session -> IO ()
    {- ^ Persist a session under the given session id, unconditionally. The
    status is refreshed from 'sessionStatusOf', unless it is 'StatusRunning'.
    -}
    , sbLoad :: SessionId -> IO (Maybe Session)
    -- ^ Load a session by id. Returns 'Nothing' if not found or unreadable.
    , sbList :: IO [(SessionId, UTCTime)]
    -- ^ List all stored sessions with their last update time.
    , sbDelete :: SessionId -> IO ()
    -- ^ Delete a session by id.
    , sbStoreLabelled :: SessionLabels -> SessionId -> Session -> IO ()
    -- ^ Like 'sbStore', also recording the given labels.
    , sbLoadMeta :: SessionId -> IO (Maybe (Session, SessionMeta))
    -- ^ Load a session with its metadata.
    , sbCompareAndStore :: SessionMeta -> Session -> IO (Either VersionConflict SessionMeta)
    {- ^ Store the session with exactly the given metadata, if the stored
    version still equals 'smVersion' (0 when the session was never stored).
    Returns the metadata as written, with the incremented version.
    -}
    , sbQuery :: SessionQuery -> IO [SessionMeta]
    -- ^ Metadata of matching sessions, most recently updated first.
    , sbRename :: SessionId -> Maybe Text -> IO Bool
    {- ^ Set or clear the session's name ('smName'); 'False' when there is
    no such session. Neither the version nor the update time change: a
    rename never conflicts with a run writing the session. The name is
    written by this operation only: the stores ignore 'smName' otherwise.
    -}
    , sbSize :: SessionId -> IO (Maybe Int)
    {- ^ The bytes a stored session takes, known without reading it into
    memory; 'Nothing' when there is no such session. Answers also for one
    that 'sbLoad' can't read.
    -}
    }

-- | Convert a 'SessionId' to a 'ConversationId'.
sessionIdToConversationId :: SessionId -> ConversationId
sessionIdToConversationId (SessionId uuid) = ConversationId uuid

-- | Convert a 'ConversationId' to a 'SessionId'.
conversationIdToSessionId :: ConversationId -> SessionId
conversationIdToSessionId (ConversationId uuid) = SessionId uuid

-------------------------------------------------------------------------------
-- Session Metadata
-------------------------------------------------------------------------------

-- | Labels recorded next to a session. 'Nothing' keeps the stored value.
data SessionLabels = SessionLabels
    { slAgent :: Maybe Text
    -- ^ Slug of the agent running the session.
    , slParent :: Maybe SessionId
    -- ^ Session of the agent that called this one as a tool.
    , slOwner :: Maybe Text
    {- ^ Who the session belongs to, when a host authenticates its callers.
    Sub-sessions have none: they belong to the owner of their root session.
    -}
    }
    deriving (Show, Eq)

noLabels :: SessionLabels
noLabels = SessionLabels Nothing Nothing Nothing

-- | What a backend records next to each session.
data SessionMeta = SessionMeta
    { smSessionId :: SessionId
    , smAgent :: Maybe Text
    , smParent :: Maybe SessionId
    , smOwner :: Maybe Text
    , smStatus :: SessionStatus
    , smStatusDetail :: Maybe Text
    -- ^ Why the session failed, for 'StatusFailed'.
    , smCause :: Maybe FailureCause
    {- ^ The same as a code, for clients: of a failed run, and of one the
    budget or a limit paused. 'Nothing' for any other status and for what
    failed before causes were kept.
    -}
    , smVersion :: Int
    -- ^ Incremented on every write; 0 for a session never stored.
    , smCreatedAt :: UTCTime
    , smUpdatedAt :: UTCTime
    , smParams :: Map ParamName Aeson.Value
    {- ^ Non-secret session-scope parameter values
    (@todos/tool-partial-application.md@, Phase 4). Secret values never
    reach this field; they live only in the caller's in-memory session
    state.
    -}
    , smSecurity :: SessionSecurity
    {- ^ Whether the session is sealed and the digest of its session token
    (@todos/tool-partial-application.md@ §5.1). Persisted with the session,
    but only 'ssSealed' is ever serialized to a client: the digest never
    leaves the server ('Aeson.ToJSON' omits it).
    -}
    , smTools :: [DeclaredToolSpec]
    {- ^ Tools declared for this session only, on top of its agent's own
    (@POST \/v1\/sessions@ @tools@): schema-only tools whose calls are
    always deferred. Fixed at creation, inherited by a fork, persisted so a
    restarted host rebuilds the session's agent with them.
    -}
    , smRelation :: Maybe SessionRelation
    {- ^ How the session relates to its parent (@todos/helper-call-modes.md@
    §7.1): a call\/return helper call, a detached helper, an archive.
    'Nothing' for a root session and for rows stored before the column
    existed; see 'effectiveRelation'.
    -}
    , smHelperCall :: Maybe HelperCallInfo
    {- ^ What the helper call that created this session added to its agent
    (§4.6): kept so that a host that rebuilds the agent (after a restart or
    an eviction) narrows it the same way, or refuses to run it. Also holds
    what the session's creator removed from its agent ('hciNarrow'), which is
    the only part a client is shown (@narrow@).
    -}
    , smName :: Maybe Text
    {- ^ A name a person gave the session, shown by the UIs instead of its
    agent. Set and cleared by 'sbRename' only (see 'normalizeSessionName'
    for what a name may be); 'Nothing' is unnamed.
    -}
    , smTemplateParams :: Map ParamName Aeson.Value
    {- ^ The values of the parameters its agent's @.tramaj@ template reads
    and the operator did not supply ('System.Agents.Tools.Params.Types.TemplateParam'),
    given when the session was created. Pinned: every host that rebuilds the
    session's agent (a restart, an eviction, a fork) evaluates the template
    with these. Empty for an agent that is not such a template. A template
    never reads a secret parameter, so nothing secret is kept here.
    -}
    , smExpected :: Expected
    {- ^ The address it is to call its model at ("System.Agents.ExpectedAddress"):
    for every run of it, wherever that runs. Clients are shown the session's
    own (@expected_model_address@).
    -}
    , smBudget :: Maybe SessionBudget
    {- ^ The budget the session, or the one whose helper it is, was given: the
    bucket, its address and the labels ("System.Agents.SessionBudget"). Not
    the key, which is stored nowhere. Clients see it in the session's @budget@.
    -}
    }
    deriving (Show, Eq)

-- | The longest session name, in characters.
maxSessionNameLength :: Int
maxSessionNameLength = 120

{- | A session name as stored: trimmed of surrounding white space, empty (or
only white space) meaning unnamed. Refused, with the reason: longer than
'maxSessionNameLength' characters once trimmed, or containing a control
character (a line break, a tab). Names need not be unique.
-}
normalizeSessionName :: Text -> Either Text (Maybe Text)
normalizeSessionName raw
    | Text.null name = Right Nothing
    | Text.length name > maxSessionNameLength =
        Left ("a session name has at most " <> Text.pack (show maxSessionNameLength) <> " characters")
    | Text.any isControl name = Left "a session name cannot contain control characters (line breaks, tabs)"
    | otherwise = Right (Just name)
  where
    name = Text.strip raw

{- | The relation of a session to its parent, reading a session with a
parent and no recorded relation as a call\/return child.
-}
effectiveRelation :: SessionMeta -> Maybe SessionRelation
effectiveRelation m = case (m.smRelation, m.smParent) of
    (Just rel, _) -> Just rel
    (Nothing, Just _) -> Just RelationCall
    (Nothing, Nothing) -> Nothing

{- | The part of a helper call's narrowing that may be stored
(@todos/helper-call-modes.md@ §4.6): bindings and @with@ values that are not
secret, and whether a secret part existed. A secret value is never stored;
a session whose secret part is no longer in memory does not run again
(@narrowing_lost@): fail closed, never wider.
-}
data HelperCallInfo = HelperCallInfo
    { hciHere :: [ScopedBinding]
    -- ^ Non-secret bindings addressed at the helper itself.
    , hciRest :: [ScopedBinding]
    -- ^ Non-secret bindings addressed below the helper.
    , hciWith :: Map ParamName Aeson.Value
    -- ^ Non-secret resolved @with@ values.
    , hciSecretPart :: Bool
    -- ^ Whether the call also carried secret bindings or @with@ values.
    , hciReport :: HelperReportMode
    -- ^ For a detached helper: whether its run ends are mailed to its parent.
    , hciSandbox :: Maybe HelperSandbox
    -- ^ @todos/session-sandbox.md@ §5.2: the helper's sandbox; 'Nothing' is @share@.
    , hciNarrow :: StoredNarrow
    -- ^ What the creator of the session, or of the one that called it, removed.
    }
    deriving (Show, Eq)

-- | The session narrowing in what is stored.
data StoredNarrow
    = NoNarrow
    | Narrowed SessionNarrow
    | {- | What is stored cannot be read (damaged, or written by a newer
      server), with what it is. The session does not run: fail closed.
      -}
      NarrowUnreadable Aeson.Value
    deriving (Show, Eq)

-- | 'NoNarrow' for a narrowing that does nothing.
storedNarrow :: SessionNarrow -> StoredNarrow
storedNarrow n
    | isNoNarrow n = NoNarrow
    | otherwise = Narrowed n

-- | A session's stored narrowing.
smNarrow :: SessionMeta -> StoredNarrow
smNarrow = maybe NoNarrow (.hciNarrow) . (.smHelperCall)

{- | A session with a narrowing is written with @secret_part@ set, and the
real value beside it: a server that does not know @narrow@ then refuses to
run the session, as one whose narrowing it lost, instead of running it with
all its tools.
-}
instance Aeson.ToJSON HelperCallInfo where
    toJSON h = case h.hciNarrow of
        NarrowUnreadable raw -> raw
        NoNarrow -> Aeson.object (base h.hciSecretPart)
        Narrowed n -> Aeson.object (base True <> ["narrow" Aeson..= n, "call_secret_part" Aeson..= h.hciSecretPart])
      where
        base secret =
            [ "here" Aeson..= h.hciHere
            , "rest" Aeson..= h.hciRest
            , "with" Aeson..= h.hciWith
            , "secret_part" Aeson..= secret
            , "report" Aeson..= h.hciReport
            ]
                <> maybe [] (\m -> ["sandbox" Aeson..= m]) h.hciSandbox

instance Aeson.FromJSON HelperCallInfo where
    parseJSON = Aeson.withObject "HelperCallInfo" $ \o -> do
        narrow <- o Aeson..:? "narrow"
        secret <- o Aeson..:? "secret_part"
        ownSecret <- o Aeson..:? "call_secret_part"
        HelperCallInfo
            <$> (fromMaybe [] <$> o Aeson..:? "here")
            <*> (fromMaybe [] <$> o Aeson..:? "rest")
            <*> (fromMaybe Map.empty <$> o Aeson..:? "with")
            <*> pure (fromMaybe False (if isJust narrow then ownSecret <|> secret else secret))
            <*> (fromMaybe ReportFinal <$> o Aeson..:? "report")
            <*> o Aeson..:? "sandbox"
            <*> pure (maybe NoNarrow storedNarrow narrow)

-- | What is stored, or that it cannot be read.
helperCallFromValue :: Aeson.Value -> HelperCallInfo
helperCallFromValue raw = case Aeson.fromJSON raw of
    Aeson.Success call -> call
    Aeson.Error _ -> HelperCallInfo [] [] Map.empty True ReportFinal Nothing (NarrowUnreadable raw)

-- | The JSON kept in the @helper_call@ column.
encodeHelperCall :: HelperCallInfo -> Text
encodeHelperCall = TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode

{- | Read the @helper_call@ column back. What cannot be read counts as a
narrowing that is lost ('NarrowUnreadable'), never as none.
-}
decodeHelperCall :: Text -> HelperCallInfo
decodeHelperCall raw = helperCallFromValue (fromMaybe (Aeson.String raw) (Aeson.decodeStrict' (TextEnc.encodeUtf8 raw)))

{- | The delegation controls of a session (@todos/tool-partial-application.md@
§5.1): @seal@ freezes its parameters against everyone but its owner, and a
session token is a bearer credential valid for that one session only.
-}
data SessionSecurity = SessionSecurity
    { ssSealed :: Bool
    -- ^ Parameters on messages, resumes and continuations are refused for non-owners.
    , ssTokenDigest :: Maybe Text
    -- ^ Lowercase hex SHA-256 of the session token, when one was minted. The token itself is never stored.
    }
    deriving (Show, Eq)

-- | Not sealed, no session token.
noSecurity :: SessionSecurity
noSecurity = SessionSecurity False Nothing

-- | The JSON kept in the @security@ column.
encodeSecurity :: SessionSecurity -> Text
encodeSecurity sec =
    TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode $
        Aeson.object ["sealed" Aeson..= sec.ssSealed, "token_digest" Aeson..= sec.ssTokenDigest]

-- | Read the @security@ column back; anything unreadable is 'noSecurity'.
decodeSecurity :: Text -> SessionSecurity
decodeSecurity txt =
    fromMaybe noSecurity $ do
        v <- Aeson.decodeStrict' (TextEnc.encodeUtf8 txt)
        AesonTypes.parseMaybe (Aeson.withObject "security" $ \o -> SessionSecurity <$> (fromMaybe False <$> o Aeson..:? "sealed") <*> o Aeson..:? "token_digest") v

-- | The JSON kept in the @tools@ column: the session's declared tools.
encodeSessionTools :: [DeclaredToolSpec] -> Text
encodeSessionTools = TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode

{- | The JSON kept in the @cause@ column, for the version of the session it is
written with. A server from before the column leaves it as it is when it
writes the session, which 'decodeCause' sees by that version.
-}
encodeCause :: Int -> FailureCause -> Text
encodeCause version cause =
    TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode $
        Aeson.object (("version" Aeson..= version) : failureCausePairs (Just cause))

-- | Read the @cause@ column of a session at that version back.
decodeCause :: Int -> Text -> Maybe FailureCause
decodeCause version txt = do
    v <- Aeson.decodeStrict' (TextEnc.encodeUtf8 txt)
    join $ flip AesonTypes.parseMaybe v $ Aeson.withObject "cause" $ \o -> do
        written <- o Aeson..: "version"
        if written == version then parseFailureCause o else pure Nothing

-- | Read the @tools@ column back; anything unreadable is no tools.
decodeSessionTools :: Text -> [DeclaredToolSpec]
decodeSessionTools = fromMaybe [] . Aeson.decodeStrict' . TextEnc.encodeUtf8

instance Aeson.ToJSON SessionMeta where
    toJSON m =
        Aeson.object $
            [ "session_id" Aeson..= m.smSessionId
            , "agent" Aeson..= m.smAgent
            , "parent_session_id" Aeson..= m.smParent
            , "owner" Aeson..= m.smOwner
            , "status" Aeson..= m.smStatus
            , "status_detail" Aeson..= m.smStatusDetail
            , "version" Aeson..= m.smVersion
            , "created_at" Aeson..= m.smCreatedAt
            , "updated_at" Aeson..= m.smUpdatedAt
            , "params" Aeson..= m.smParams
            , "sealed" Aeson..= m.smSecurity.ssSealed
            ]
                <> failureCausePairs m.smCause
                <> ["tools" Aeson..= m.smTools | not (null m.smTools)]
                <> ["relation" Aeson..= rel | Just rel <- [effectiveRelation m]]
                <> ["name" Aeson..= n | Just n <- [m.smName]]
                <> ["template_params" Aeson..= m.smTemplateParams | not (Map.null m.smTemplateParams)]
                <> ["expected_model_address" Aeson..= renderAddress a | Just a <- [expectedOwn m.smExpected]]
                <> case smNarrow m of
                    NoNarrow -> []
                    Narrowed n -> ["narrow" Aeson..= n]
                    NarrowUnreadable _ -> ["narrow" Aeson..= Aeson.object ["unreadable" Aeson..= True]]

instance Aeson.FromJSON SessionMeta where
    parseJSON = Aeson.withObject "SessionMeta" $ \v ->
        SessionMeta
            <$> v Aeson..: "session_id"
            <*> v Aeson..:? "agent"
            <*> v Aeson..:? "parent_session_id"
            <*> v Aeson..:? "owner"
            <*> v Aeson..: "status"
            <*> v Aeson..:? "status_detail"
            <*> parseFailureCause v
            <*> v Aeson..: "version"
            <*> v Aeson..: "created_at"
            <*> v Aeson..: "updated_at"
            <*> (fromMaybe Map.empty <$> v Aeson..:? "params")
            <*> ((\sealed -> SessionSecurity (fromMaybe False sealed) Nothing) <$> v Aeson..:? "sealed")
            <*> (fromMaybe [] <$> v Aeson..:? "tools")
            <*> v Aeson..:? "relation"
            <*> helperCallOf v
            <*> v Aeson..:? "name"
            <*> (fromMaybe Map.empty <$> v Aeson..:? "template_params")
            <*> expectedOf v
            <*> v Aeson..:? "session_budget"
      where
        -- The same: a server's answer has the session's own address only.
        expectedOf v =
            v Aeson..:? "expected_address" >>= \case
                Just stored -> pure stored
                Nothing -> maybe noExpected (\a -> either (const (ExpectedUnreadable (Aeson.String a))) (`expectAddress` noExpected) (parseExpectedAddress a)) <$> v Aeson..:? "expected_model_address"
        -- A file's sidecar has all of it; a server's answer has @narrow@ only.
        helperCallOf v =
            v Aeson..:? "helper_call" >>= \case
                Just raw -> pure (Just (helperCallFromValue raw))
                Nothing ->
                    fmap (\n -> helperCallFromValue (Aeson.object ["narrow" Aeson..= (n :: Aeson.Value)])) <$> v Aeson..:? "narrow"

-- | Metadata for a session that was never stored (version 0).
freshSessionMeta :: SessionId -> UTCTime -> SessionMeta
freshSessionMeta sid now =
    SessionMeta
        { smSessionId = sid
        , smAgent = Nothing
        , smParent = Nothing
        , smOwner = Nothing
        , smStatus = StatusReady
        , smStatusDetail = Nothing
        , smCause = Nothing
        , smVersion = 0
        , smCreatedAt = now
        , smUpdatedAt = now
        , smParams = Map.empty
        , smSecurity = noSecurity
        , smTools = []
        , smRelation = Nothing
        , smHelperCall = Nothing
        , smName = Nothing
        , smTemplateParams = Map.empty
        , smExpected = noExpected
        , smBudget = Nothing
        }

{- | The metadata an unconditional store ('sbStoreLabelled') writes, given the
stored metadata.
-}
storedMeta :: UTCTime -> SessionLabels -> Session -> SessionMeta -> SessionMeta
storedMeta now labels sess old =
    old
        { smAgent = labels.slAgent <|> old.smAgent
        , smParent = labels.slParent <|> old.smParent
        , smOwner = labels.slOwner <|> old.smOwner
        , smStatus = if running then StatusRunning else sessionStatusOf sess
        , smStatusDetail = if running then old.smStatusDetail else Nothing
        , smCause = if running then old.smCause else Nothing
        , smVersion = old.smVersion + 1
        , smUpdatedAt = now
        }
  where
    running = old.smStatus == StatusRunning

-- | Which sessions 'sbQuery' returns. Absent criteria match everything.
data SessionQuery = SessionQuery
    { sqAgent :: Maybe Text
    , sqStatuses :: Maybe [SessionStatus]
    , sqParent :: Maybe SessionId
    , sqOwner :: Maybe Text
    , sqUpdatedBefore :: Maybe UTCTime
    , sqLimit :: Maybe Int
    , sqRelation :: Maybe SessionRelation
    {- ^ Only sessions with this relation to their parent
    (@todos/helper-call-modes.md@ §7.1); @call@ also matches a session with
    a parent and no recorded relation.
    -}
    , sqHideArchives :: Bool
    {- ^ Leave archives out (@todos/helper-call-modes.md@ §5.4, §7.1), unless
    'sqRelation' asks for them. Off in 'allSessionsQuery', which the runtime
    uses to find everything below a session; on in what a client lists
    unless it says @include_archived@.
    -}
    }
    deriving (Show, Eq)

instance Aeson.ToJSON SessionQuery where
    toJSON q =
        Aeson.object
            [ "agent" Aeson..= sqAgent q
            , "statuses" Aeson..= sqStatuses q
            , "parent" Aeson..= sqParent q
            , "owner" Aeson..= sqOwner q
            , "updated_before" Aeson..= sqUpdatedBefore q
            , "limit" Aeson..= sqLimit q
            , "relation" Aeson..= sqRelation q
            , "include_archived" Aeson..= not (sqHideArchives q)
            ]

instance Aeson.FromJSON SessionQuery where
    parseJSON = Aeson.withObject "SessionQuery" $ \o ->
        SessionQuery
            <$> o Aeson..:? "agent"
            <*> o Aeson..:? "statuses"
            <*> o Aeson..:? "parent"
            <*> o Aeson..:? "owner"
            <*> o Aeson..:? "updated_before"
            <*> o Aeson..:? "limit"
            <*> o Aeson..:? "relation"
            <*> (maybe True not <$> o Aeson..:? "include_archived")

-- | A query matching every session.
allSessionsQuery :: SessionQuery
allSessionsQuery = SessionQuery Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

-- | Whether a query leaves archives out: it hides them and does not ask for them.
hidesArchives :: SessionQuery -> Bool
hidesArchives q = q.sqHideArchives && q.sqRelation /= Just RelationArchive

-- | Whether metadata matches a query's criteria (ignoring its limit).
matchesQuery :: SessionQuery -> SessionMeta -> Bool
matchesQuery q m =
    maybe True (\a -> m.smAgent == Just a) q.sqAgent
        && maybe True (m.smStatus `elem`) q.sqStatuses
        && maybe True (\p -> m.smParent == Just p) q.sqParent
        && maybe True (\o -> m.smOwner == Just o) q.sqOwner
        && maybe True (m.smUpdatedAt <) q.sqUpdatedBefore
        && maybe True (\r -> effectiveRelation m == Just r) q.sqRelation
        && not (hidesArchives q && m.smRelation == Just RelationArchive)

-- | Apply a query to metadata listed from a backend that cannot filter itself.
applyQuery :: SessionQuery -> [SessionMeta] -> [SessionMeta]
applyQuery q =
    maybe id take q.sqLimit . sortOn (Down . (.smUpdatedAt)) . filter (matchesQuery q)

-- | A compare-and-store found another version than the one expected.
data VersionConflict = VersionConflict
    { vcSessionId :: SessionId
    , vcExpected :: Int
    , vcActual :: Int
    }
    deriving (Show, Eq)

-------------------------------------------------------------------------------
-- File Backend
-------------------------------------------------------------------------------

{- | File-backed session backend.

Stores sessions as JSON files in a single directory using the same
@conv.<uuid>.json@ naming scheme as the legacy 'SessionStore', and their
metadata in @meta.<uuid>.json@ next to them. A session file without metadata
(e.g. written by the legacy store) reads as version 0.

Compare-and-store is not atomic across processes: it reads, compares, then
writes. Use SQLite when several processes write the same sessions.
-}
newtype FileSessionStore = FileSessionStore FilePath
{- | Create a file-backed session backend, ensuring the directory exists.

Example:

> backend <- mkFileSessionStore "./sessions/"
-}
mkFileSessionStore :: FilePath -> IO SessionBackend
mkFileSessionStore path = do
    createDirectoryIfMissing True path
    pure $ fileSessionBackend (FileSessionStore path)

-- | Build a 'SessionBackend' from an existing 'FileSessionStore'.
fileSessionBackend :: FileSessionStore -> SessionBackend
fileSessionBackend (FileSessionStore path) =
    SessionBackend
        { sbStore = storeLabelled noLabels
        , sbLoad = \sid -> readSession simpleStore (sessionIdToConversationId sid)
        , sbList = do
            files <- findSessionFiles simpleStore
            pure $ map (\info -> (conversationIdToSessionId info.sessionInfoConversationId, info.sessionInfoModTime)) files
        , sbDelete = \sid -> do
            removeIfPresent $ sessionWritePath simpleStore (sessionIdToConversationId sid)
            removeIfPresent $ metaPath sid
        , sbStoreLabelled = storeLabelled
        , sbLoadMeta = loadMeta
        , sbCompareAndStore = \meta sess -> do
            stored <- readMeta meta.smSessionId
            let current = maybe 0 (.smVersion) stored
            if current /= meta.smVersion
                then pure $ Left $ VersionConflict meta.smSessionId meta.smVersion current
                else do
                    now <- getCurrentTime
                    -- The name is 'sbRename''s: keep the stored one.
                    let written = meta{smVersion = current + 1, smUpdatedAt = now, smName = stored >>= (.smName)}
                    write written sess
                    pure $ Right written
        , sbQuery = \q -> do
            files <- findSessionFiles simpleStore
            metas <- mapM (fmap (fmap snd) . loadMeta . conversationIdToSessionId . (.sessionInfoConversationId)) files
            pure $ applyQuery q (catMaybes metas)
        , sbRename = \sid name ->
            loadMeta sid >>= \case
                Nothing -> pure False
                Just (sess, meta) -> True <$ write meta{smName = name} sess
        , sbSize = \sid -> do
            size <- try (getFileSize (sessionWritePath simpleStore (sessionIdToConversationId sid)))
            pure (either (\(_ :: IOException) -> Nothing) (Just . fromIntegral) size)
        }
  where
    simpleStore = mkSimpleSessionStore path

    metaPath :: SessionId -> FilePath
    metaPath (SessionId uuid) = path </> ("meta." <> UUID.toString uuid <> ".json")

    readMeta :: SessionId -> IO (Maybe SessionMeta)
    readMeta sid = do
        let p = metaPath sid
        exists <- doesFileExist p
        if exists
            then do
                raw <- ByteString.readFile p
                case Aeson.decodeStrict' raw of
                    Just meta -> pure (Just meta)
                    -- It may have held a narrowing: the session does not run.
                    Nothing -> do
                        mtime <- getModificationTime p
                        pure (Just (freshSessionMeta sid mtime){smHelperCall = Just (decodeHelperCall (TextEnc.decodeUtf8Lenient raw)), smExpected = ExpectedUnreadable Aeson.Null, smBudget = Just (decodeSessionBudget "")})
            else pure Nothing

    write :: SessionMeta -> Session -> IO ()
    write meta sess = do
        storeSession simpleStore (sessionIdToConversationId meta.smSessionId) sess
        -- The helper call is never part of the JSON a client reads, so the
        -- sidecar adds it here; 'Aeson.FromJSON' reads it back.
        -- So is what the session expects, as the JSON has its own address only.
        -- And where a budget of its own is.
        let sidecar = case Aeson.toJSON meta of
                Aeson.Object o -> Aeson.Object (maybe id (KeyMap.insert "session_budget" . Aeson.toJSON) meta.smBudget $ maybe id (KeyMap.insert "helper_call" . Aeson.toJSON) meta.smHelperCall (if isExpecting meta.smExpected then KeyMap.insert "expected_address" (Aeson.toJSON meta.smExpected) o else o))
                value -> value
        LByteString.writeFile (metaPath meta.smSessionId) (Aeson.encode sidecar)

    storeLabelled :: SessionLabels -> SessionId -> Session -> IO ()
    storeLabelled labels sid sess = do
        now <- getCurrentTime
        old <- fromMaybe (freshSessionMeta sid now) <$> readMeta sid
        write (storedMeta now labels sess old) sess

    loadMeta :: SessionId -> IO (Maybe (Session, SessionMeta))
    loadMeta sid = do
        mSess <- readSession simpleStore (sessionIdToConversationId sid)
        case mSess of
            Nothing -> pure Nothing
            Just sess -> do
                mMeta <- readMeta sid
                meta <- case mMeta of
                    Just m -> pure m
                    Nothing -> do
                        mtime <- getModificationTime (sessionWritePath simpleStore (sessionIdToConversationId sid))
                        pure (freshSessionMeta sid mtime){smStatus = sessionStatusOf sess}
                pure $ Just (sess, meta)

    removeIfPresent :: FilePath -> IO ()
    removeIfPresent p = removeFile p `catch` \(_ :: IOException) -> pure ()

-------------------------------------------------------------------------------
-- SQLite Backend
-------------------------------------------------------------------------------

{- | SQLite-backed session backend.

Stores sessions as JSON rows in a @sessions@ table, with their metadata in
columns. Compare-and-store is a single conditional statement, so it is
atomic across threads and processes sharing the database.
-}
newtype SqliteSessionStore = SqliteSessionStore Connection

{- | A schema migration: applied once, in version order, inside a transaction,
and recorded in @schema_migrations@ under a component name.
-}
data Migration = Migration
    { migrationVersion :: Int
    , migrationApply :: Connection -> IO ()
    }

-- | Apply the migrations of a component that were not applied yet.
runMigrations :: Connection -> Text -> [Migration] -> IO ()
runMigrations conn component migrations = do
    execute_
        conn
        [sql| CREATE TABLE IF NOT EXISTS schema_migrations (
            component TEXT NOT NULL,
            version INTEGER NOT NULL,
            applied_at TIMESTAMP NOT NULL,
            PRIMARY KEY (component, version)
        ) |]
    applied <-
        map fromOnly
            <$> (query conn [sql| SELECT version FROM schema_migrations WHERE component = ? |] (Only component) :: IO [Only Int])
    forM_ (sortOn (.migrationVersion) migrations) $ \m ->
        unless (m.migrationVersion `elem` applied) $
            withTransaction conn $ do
                m.migrationApply conn
                now <- getCurrentTime
                execute
                    conn
                    [sql| INSERT INTO schema_migrations (component, version, applied_at) VALUES (?, ?, ?) |]
                    (component, m.migrationVersion, now)

-- | Migrations of the @sessions@ table.
sessionMigrations :: [Migration]
sessionMigrations =
    [ Migration 1 $ \conn -> do
        execute_
            conn
            [sql| CREATE TABLE IF NOT EXISTS sessions (
                session_id TEXT PRIMARY KEY,
                created_at TIMESTAMP NOT NULL,
                updated_at TIMESTAMP NOT NULL,
                json TEXT NOT NULL
            ) |]
        execute_ conn [sql| CREATE INDEX IF NOT EXISTS idx_sessions_updated ON sessions(updated_at) |]
    , Migration 2 $ \conn -> do
        mapM_
            (execute_ conn)
            [ [sql| ALTER TABLE sessions ADD COLUMN agent_slug TEXT |]
            , [sql| ALTER TABLE sessions ADD COLUMN parent_session_id TEXT |]
            , [sql| ALTER TABLE sessions ADD COLUMN owner TEXT |]
            , [sql| ALTER TABLE sessions ADD COLUMN status TEXT NOT NULL DEFAULT 'ready' |]
            , [sql| ALTER TABLE sessions ADD COLUMN status_detail TEXT |]
            , [sql| ALTER TABLE sessions ADD COLUMN version INTEGER NOT NULL DEFAULT 0 |]
            , [sql| CREATE INDEX IF NOT EXISTS idx_sessions_status ON sessions(status, updated_at) |]
            , [sql| CREATE INDEX IF NOT EXISTS idx_sessions_parent ON sessions(parent_session_id) |]
            ]
        -- Derive the status of sessions stored before this migration.
        rows <- query_ conn [sql| SELECT session_id, json FROM sessions |] :: IO [(Text, Text)]
        forM_ rows $ \(sid, json) ->
            forM_ (Aeson.decodeStrict' (TextEnc.encodeUtf8 json)) $ \sess ->
                execute
                    conn
                    [sql| UPDATE sessions SET status = ? WHERE session_id = ? |]
                    (sessionStatusText (sessionStatusOf sess), sid)
    , Migration 3 $ \conn ->
        execute_ conn [sql| CREATE INDEX IF NOT EXISTS idx_sessions_owner ON sessions(owner, updated_at) |]
    , Migration 4 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN params TEXT NOT NULL DEFAULT '{}' |]
    , Migration 5 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN security TEXT NOT NULL DEFAULT '{}' |]
    , Migration 6 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN tools TEXT NOT NULL DEFAULT '[]' |]
    , -- Helper call modes (todos/helper-call-modes.md §7.1, §4.6): how a
      -- session relates to its parent, and what its helper call added.
      -- Both stay null for the sessions stored before.
      Migration 7 $ \conn -> do
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN relation TEXT |]
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN helper_call TEXT |]
    , -- Named sessions: a name a person gave the session, NULL when unnamed.
      Migration 8 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN name TEXT |]
    , -- The values of an agent template's parameters, pinned per session.
      Migration 9 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN template_params TEXT NOT NULL DEFAULT '{}' |]
    , -- Why the last run failed, as a code ('encodeCause'); NULL without one.
      Migration 10 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN cause TEXT |]
    , -- The address a session expects its model at ('encodeExpected'); NULL without one.
      Migration 11 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN expected_address TEXT |]
    , -- Where a session with a budget of its own reports ('encodeSessionBudget'); NULL without one.
      Migration 12 $ \conn ->
        execute_ conn [sql| ALTER TABLE sessions ADD COLUMN session_budget TEXT |]
    ]

-- | Create or migrate the SQLite session schema.
initializeSessionSchema :: Connection -> IO ()
initializeSessionSchema conn = runMigrations conn "sessions" sessionMigrations

{- | Create a SQLite-backed session backend and initialize its schema.

Example:

> conn <- open ":memory:"
> backend <- mkSqliteSessionStore conn
-}
mkSqliteSessionStore :: Connection -> IO SessionBackend
mkSqliteSessionStore conn = do
    initializeSessionSchema conn
    pure $ sqliteSessionBackend conn

-- | Build a 'SessionBackend' from an existing SQLite connection.
sqliteSessionBackend :: Connection -> SessionBackend
sqliteSessionBackend conn =
    SessionBackend
        { sbStore = sqliteStoreSession conn noLabels
        , sbLoad = fmap (fmap fst) . sqliteLoadMeta conn
        , sbList = sqliteListSessions conn
        , sbDelete = sqliteDeleteSession conn
        , sbStoreLabelled = sqliteStoreSession conn
        , sbLoadMeta = sqliteLoadMeta conn
        , sbCompareAndStore = sqliteCompareAndStore conn
        , sbQuery = sqliteQuerySessions conn
        , sbRename = sqliteRenameSession conn
        , sbSize = \sid -> do
            rows <- query conn [sql| SELECT length(CAST(json AS BLOB)) FROM sessions WHERE session_id = ? |] (Only (sessionIdText sid)) :: IO [Only Int]
            pure (fromOnly <$> listToMaybe rows)
        }

sessionIdText :: SessionId -> Text
sessionIdText (SessionId uuid) = UUID.toText uuid

encodeSession :: Session -> Text
encodeSession = TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode

-- | Columns read into a 'SessionMeta', in 'MetaRow' order.
metaColumns :: Text
metaColumns = "session_id, agent_slug, parent_session_id, owner, status, status_detail, version, created_at, updated_at, params, security, tools, relation, helper_call, name, template_params, cause, expected_address, session_budget"

type MetaRow = (Text, Maybe Text, Maybe Text, Maybe Text, Text) :. (Maybe Text, Int, UTCTime, UTCTime, Text, Text, Text, Maybe Text, Maybe Text) :. (Maybe Text, Text, Maybe Text, Maybe Text, Maybe Text)

metaFromRow :: MetaRow -> Maybe SessionMeta
metaFromRow ((sid, agent, parent, owner, status) :. (detail, version, created, updated, params, security, tools, relation, helperCall) :. (name, templateParams, cause, expected, budget)) = do
    uuid <- UUID.fromText sid
    pure
        SessionMeta
            { smSessionId = SessionId uuid
            , smAgent = agent
            , smParent = SessionId <$> (UUID.fromText =<< parent)
            , smOwner = owner
            , smStatus = fromMaybe StatusReady (parseSessionStatus status)
            , smStatusDetail = detail
            , smCause = cause >>= decodeCause version
            , smVersion = version
            , smCreatedAt = created
            , smUpdatedAt = updated
            , smParams = fromMaybe Map.empty (Aeson.decodeStrict' (TextEnc.encodeUtf8 params))
            , smSecurity = decodeSecurity security
            , smTools = decodeSessionTools tools
            , smRelation = relation >>= parseSessionRelation
            , smHelperCall = decodeHelperCall <$> helperCall
            , smName = name
            , smTemplateParams = fromMaybe Map.empty (Aeson.decodeStrict' (TextEnc.encodeUtf8 templateParams))
            , smExpected = decodeExpected expected
            , smBudget = decodeSessionBudget <$> budget
            }

-- | JSON-encode a map of session parameters for the @params@ column.
encodeParams :: Map ParamName Aeson.Value -> Text
encodeParams = TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode

sqliteStoreSession :: Connection -> SessionLabels -> SessionId -> Session -> IO ()
sqliteStoreSession conn labels sid sess = do
    now <- getCurrentTime
    execute
        conn
        [sql| INSERT INTO sessions
                (session_id, created_at, updated_at, json, agent_slug, parent_session_id, owner, status, version)
              VALUES (?, ?, ?, ?, ?, ?, ?, ?, 1)
              ON CONFLICT(session_id) DO UPDATE SET
                updated_at = excluded.updated_at,
                json = excluded.json,
                agent_slug = COALESCE(excluded.agent_slug, sessions.agent_slug),
                parent_session_id = COALESCE(excluded.parent_session_id, sessions.parent_session_id),
                owner = COALESCE(excluded.owner, sessions.owner),
                status = CASE WHEN sessions.status = 'running' THEN sessions.status ELSE excluded.status END,
                status_detail = CASE WHEN sessions.status = 'running' THEN sessions.status_detail ELSE NULL END,
                cause = NULL,
                version = sessions.version + 1 |]
        ( (sessionIdText sid, now, now, encodeSession sess, labels.slAgent)
            :. (sessionIdText <$> labels.slParent, labels.slOwner, sessionStatusText (sessionStatusOf sess))
        )

sqliteLoadMeta :: Connection -> SessionId -> IO (Maybe (Session, SessionMeta))
sqliteLoadMeta conn sid = do
    rows <-
        query
            conn
            (Query $ "SELECT json, " <> metaColumns <> " FROM sessions WHERE session_id = ?")
            (Only $ sessionIdText sid) ::
            IO [Only Text :. MetaRow]
    pure $ case rows of
        [Only json :. row] -> (,) <$> Aeson.decodeStrict' (TextEnc.encodeUtf8 json) <*> metaFromRow row
        _ -> Nothing

sqliteCompareAndStore :: Connection -> SessionMeta -> Session -> IO (Either VersionConflict SessionMeta)
sqliteCompareAndStore conn meta sess = do
    now <- getCurrentTime
    let sid = sessionIdText meta.smSessionId
        columns =
            (now, encodeSession sess, meta.smAgent, sessionIdText <$> meta.smParent)
                :. (meta.smOwner, sessionStatusText meta.smStatus, meta.smStatusDetail, encodeParams meta.smParams, encodeSecurity meta.smSecurity, encodeSessionTools meta.smTools)
                :. (sessionRelationText <$> meta.smRelation, encodeHelperCall <$> meta.smHelperCall, encodeParams meta.smTemplateParams, encodeCause (meta.smVersion + 1) <$> meta.smCause, encodeExpected meta.smExpected, encodeSessionBudget <$> meta.smBudget)
    rows <-
        if meta.smVersion == 0
            then
                query
                    conn
                    [sql| INSERT INTO sessions
                            (session_id, created_at, updated_at, json, agent_slug, parent_session_id, owner, status, status_detail, version, params, security, tools, relation, helper_call, template_params, cause, expected_address, session_budget)
                          VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                          ON CONFLICT(session_id) DO UPDATE SET
                            updated_at = excluded.updated_at,
                            json = excluded.json,
                            agent_slug = excluded.agent_slug,
                            parent_session_id = excluded.parent_session_id,
                            owner = excluded.owner,
                            status = excluded.status,
                            status_detail = excluded.status_detail,
                            version = sessions.version + 1,
                            params = excluded.params,
                            security = excluded.security,
                            tools = excluded.tools,
                            relation = excluded.relation,
                            helper_call = excluded.helper_call,
                            template_params = excluded.template_params,
                            cause = excluded.cause,
                            expected_address = excluded.expected_address,
                            session_budget = excluded.session_budget
                          WHERE sessions.version = 0
                          RETURNING version, created_at, name |]
                    ((sid, now) :. columns)
            else
                query
                    conn
                    [sql| UPDATE sessions SET
                            updated_at = ?, json = ?, agent_slug = ?, parent_session_id = ?,
                            owner = ?, status = ?, status_detail = ?, version = version + 1, params = ?, security = ?, tools = ?,
                            relation = ?, helper_call = ?, template_params = ?, cause = ?, expected_address = ?, session_budget = ?
                          WHERE session_id = ? AND version = ?
                          RETURNING version, created_at, name |]
                    (columns :. (sid, meta.smVersion))
    case rows of
        [(version, created, name)] ->
            pure $ Right meta{smVersion = version, smCreatedAt = created, smUpdatedAt = now, smName = name}
        _ -> do
            current <-
                query conn [sql| SELECT version FROM sessions WHERE session_id = ? |] (Only sid) ::
                    IO [Only Int]
            pure $ Left $ VersionConflict meta.smSessionId meta.smVersion (maybe 0 fromOnly (listToMaybe current))

sqliteQuerySessions :: Connection -> SessionQuery -> IO [SessionMeta]
sqliteQuerySessions conn q
    | q.sqStatuses == Just [] = pure []
    | otherwise = do
        let criteria =
                catMaybes
                    [ (\a -> ("agent_slug = ?", [toField a])) <$> q.sqAgent
                    , (\ss -> ("status IN (" <> Text.intercalate ", " ("?" <$ ss) <> ")", map (toField . sessionStatusText) ss)) <$> q.sqStatuses
                    , (\p -> ("parent_session_id = ?", [toField (sessionIdText p)])) <$> q.sqParent
                    , (\o -> ("owner = ?", [toField o])) <$> q.sqOwner
                    , (\t -> ("updated_at < ?", [toField t])) <$> q.sqUpdatedBefore
                    , relationCriterion <$> q.sqRelation
                    , if hidesArchives q then Just ("(relation IS NULL OR relation <> 'archive')", []) else Nothing
                    ]
            relationCriterion RelationCall = ("(relation = ? OR (relation IS NULL AND parent_session_id IS NOT NULL))", [toField (sessionRelationText RelationCall)])
            relationCriterion rel = ("relation = ?", [toField (sessionRelationText rel)])
            whereClause
                | null criteria = ""
                | otherwise = " WHERE " <> Text.intercalate " AND " (map fst criteria)
            statement =
                "SELECT " <> metaColumns <> " FROM sessions" <> whereClause <> " ORDER BY updated_at DESC LIMIT ?"
        rows <-
            query conn (Query statement) (concatMap snd criteria <> [toField (fromMaybe (-1) q.sqLimit)]) ::
                IO [MetaRow]
        pure $ mapMaybe metaFromRow rows

sqliteListSessions :: Connection -> IO [(SessionId, UTCTime)]
sqliteListSessions conn =
    map (\m -> (m.smSessionId, m.smUpdatedAt)) <$> sqliteQuerySessions conn allSessionsQuery

sqliteRenameSession :: Connection -> SessionId -> Maybe Text -> IO Bool
sqliteRenameSession conn sid name = do
    rows <-
        query conn [sql| UPDATE sessions SET name = ? WHERE session_id = ? RETURNING session_id |] (name, sessionIdText sid) ::
            IO [Only Text]
    pure (not (null rows))

sqliteDeleteSession :: Connection -> SessionId -> IO ()
sqliteDeleteSession conn sid =
    execute conn [sql| DELETE FROM sessions WHERE session_id = ? |] (Only $ sessionIdText sid)

-------------------------------------------------------------------------------
-- Composite Backend
-------------------------------------------------------------------------------

{- | Composite session backend.

Reads fall back across all provided backends in order. Writes (store/delete)
and metadata queries go to the first backend only, which acts as the primary
target.

Listing aggregates entries from all backends and deduplicates by 'SessionId',
keeping the first occurrence (highest-priority backend).
-}
newtype CompositeSessionStore = CompositeSessionStore [SessionBackend]

-- | Build a composite backend from a non-empty list of backends.
mkCompositeSessionStore :: [SessionBackend] -> SessionBackend
mkCompositeSessionStore backends =
    SessionBackend
        { sbStore = \sid sess -> onPrimary () $ \p -> sbStore p sid sess
        , sbLoad = fallback sbLoad
        , sbList = dedupeBy fst . concat <$> mapM sbList backends
        , sbDelete = \sid -> onPrimary () $ \p -> sbDelete p sid
        , sbStoreLabelled = \labels sid sess -> onPrimary () $ \p -> sbStoreLabelled p labels sid sess
        , sbLoadMeta = fallback sbLoadMeta
        , sbCompareAndStore = \meta sess ->
            onPrimary (Left $ VersionConflict meta.smSessionId meta.smVersion 0) $ \p -> sbCompareAndStore p meta sess
        , sbQuery = \q -> onPrimary [] $ \p -> sbQuery p q
        , sbRename = \sid name -> onPrimary False $ \p -> sbRename p sid name
        , sbSize = fallback sbSize
        }
  where
    onPrimary :: a -> (SessionBackend -> IO a) -> IO a
    onPrimary none f = case backends of
        (primary : _) -> f primary
        [] -> pure none

    -- Try each backend in order until one has the session.
    fallback :: (SessionBackend -> SessionId -> IO (Maybe a)) -> SessionId -> IO (Maybe a)
    fallback get sid = go backends
      where
        go [] = pure Nothing
        go (b : bs) = get b sid >>= maybe (go bs) (pure . Just)

-------------------------------------------------------------------------------
-- Legacy Session Store Configuration
-------------------------------------------------------------------------------

{- | The default session file pattern prefix.
Files are named: @conv.<uuid>.json@
-}
defaultSessionPattern :: String
defaultSessionPattern = "conv."

-- | The default session file suffix.
defaultSessionSuffix :: String
defaultSessionSuffix = ".json"

{- | Session store with multi-location support.

The store supports reading from multiple locations while writing
to a single designated location. This enables:

1. Unified view of sessions scattered across directories
2. Project-local sessions overriding global ones
3. Archived or shared sessions in separate directories

Deduplication is done by ConversationId, with the first location
in 'sessionReadPrefixes' having the highest priority.
-}
data SessionStore = SessionStore
    { sessionWritePrefix :: FilePath
    {- ^ Directory where new sessions are written.
    This path is used for all write operations.
    -}
    , sessionReadPrefixes :: [FilePath]
    {- ^ Directories to search for existing sessions, in priority order.
    Earlier locations take precedence when the same session ID exists
    in multiple locations.
    -}
    }
    deriving (Show, Eq)

-- | Create an ineffective session store (no read or write locations).
defaultSessionStore :: SessionStore
defaultSessionStore = SessionStore "" []

{- | Create a new session store with separate write and read locations.

If the write location is not in the read locations list, it is automatically
prepended to ensure newly written sessions are immediately readable.

Example:

> mkSessionStore "./sessions/" ["./sessions/", "~/.config/agents-exe/sessions/"]
-}
mkSessionStore :: FilePath -> [FilePath] -> SessionStore
mkSessionStore writePrefix readPrefixes =
    SessionStore
        { sessionWritePrefix = writePrefix
        , sessionReadPrefixes =
            if writePrefix `elem` readPrefixes
                then readPrefixes
                else writePrefix : readPrefixes
        }

{- | Create a simple session store with a single location for both reading and writing.

This is the backwards-compatible constructor for single-location stores.

Example:

> mkSimpleSessionStore "./sessions/"
-}
mkSimpleSessionStore :: FilePath -> SessionStore
mkSimpleSessionStore prefix = mkSessionStore prefix [prefix]

-------------------------------------------------------------------------------
-- Path Resolution
-------------------------------------------------------------------------------

{- | Resolve a session path, expanding tilde (~) to the user's home directory.

Examples:

> resolveSessionPath "~/.config/agents-exe/sessions/"
> -- Returns: "/home/user/.config/agents-exe/sessions/"

> resolveSessionPath "./sessions/"
> -- Returns: "./sessions/" (unchanged)
-}
resolveSessionPath :: FilePath -> IO FilePath
resolveSessionPath path =
    if "~" `isPrefixOf` path
        then do
            home <- getHomeDirectory
            pure $ home ++ drop 1 path
        else pure path

{- | Resolve all paths in a SessionStore.

This expands tilde (~) prefixes in both write and read locations.
-}
resolveSessionStorePaths :: SessionStore -> IO SessionStore
resolveSessionStorePaths store = do
    writePath <- resolveSessionPath store.sessionWritePrefix
    readPaths <- mapM resolveSessionPath store.sessionReadPrefixes
    pure $ SessionStore writePath readPaths

-------------------------------------------------------------------------------
-- File Path Operations
-------------------------------------------------------------------------------

{- | Generate the file path for a session given a ConversationId.
The pattern is: @<prefix>conv.<uuid>.json@

Note: This uses the first read prefix to construct the path.
For write operations, use 'sessionWritePath' instead.
-}
sessionFilePath :: SessionStore -> ConversationId -> FilePath
sessionFilePath store convId =
    case sessionReadPrefixes store of
        [] -> conversationIdToFileName convId
        (prefix : _) -> prefix </> conversationIdToFileName convId

{- | Generate the write file path for a session.

This always uses the 'sessionWritePrefix' location, ensuring
new sessions are written to the correct directory.
-}
sessionWritePath :: SessionStore -> ConversationId -> FilePath
sessionWritePath store convId =
    store.sessionWritePrefix </> conversationIdToFileName convId

-- | Convert a ConversationId to a file name using the default pattern.
conversationIdToFileName :: ConversationId -> FilePath
conversationIdToFileName (ConversationId cid) =
    defaultSessionPattern ++ show cid ++ defaultSessionSuffix

{- | Parse a ConversationId from a file name using the default pattern.
Returns 'Nothing' if the file name doesn't match the expected pattern.
-}
parseConversationIdFromFileName :: FilePath -> Maybe ConversationId
parseConversationIdFromFileName name =
    let baseName = takeFileName name
        prefixLen = length defaultSessionPattern
        suffixLen = length defaultSessionSuffix
     in if defaultSessionPattern `isPrefixOf` baseName
            && defaultSessionSuffix `isSuffixOf` baseName
            then
                let uuidStr =
                        take (length baseName - prefixLen - suffixLen) $
                            drop prefixLen baseName
                 in case reads uuidStr of
                        [(uuid, "")] -> Just (ConversationId uuid)
                        _ -> Nothing
            else Nothing
  where
    isSuffixOf suffix str = reverse suffix `isInfixOf` reverse str

-------------------------------------------------------------------------------
-- Low-level File Operations
-------------------------------------------------------------------------------

{- | Check if an IOException indicates a "resource busy" (file locked) condition.
This checks the error message for common patterns indicating a locked file.
-}
isResourceBusyError :: IOException -> Bool
isResourceBusyError e =
    let errStr = ioeGetErrorString e
        errTxt = Text.toLower $ Text.pack errStr
     in "resource busy" `Text.isInfixOf` errTxt
            || "file is locked" `Text.isInfixOf` errTxt
            || "locked" `Text.isInfixOf` errTxt

{- | Read a session from a file path.
Returns 'Nothing' if:
- The file doesn't exist
- The file is locked (resource busy)
- The file can't be parsed

Note: This function forces strict evaluation of the file content to ensure
the file handle is closed promptly, preventing "resource busy" errors when
listing sessions concurrently.
-}
readSessionFromFile :: FilePath -> IO (Maybe Session)
readSessionFromFile = readJsonFromFile

-- | 'readSessionFromFile', for whatever part of the session is asked for.
readJsonFromFile :: (Aeson.FromJSON a) => FilePath -> IO (Maybe a)
readJsonFromFile path = do
    fileExists <- doesFileExist path
    if fileExists
        then do
            -- Try to read the file, handling locked files gracefully
            result <- try $ BSL.readFile path
            case result of
                Left (e :: IOException)
                    | isResourceBusyError e -> pure Nothing -- File is locked, return Nothing
                    | otherwise -> pure Nothing -- Other IO errors, return Nothing
                Right dat ->
                    -- Force strict evaluation by using `seq` on the length.
                    -- This ensures the file handle is closed before we return,
                    -- preventing "resource busy" errors when listing sessions.
                    LByteString.length dat `seq`
                        pure $
                            Aeson.decode =<< lastLine dat
        else do
            pure Nothing
  where
    lastLine :: LByteString.ByteString -> Maybe LByteString.ByteString
    lastLine dat = case BSL.lines dat of [] -> Nothing; rows -> Just (last rows)

{- | Read a session file that will be written again. Unlike
'readSessionFromFile', which skips what it cannot read, this tells a missing
or empty file ('Nothing': a new session) from one that holds something else
('Left'), which must not be overwritten.
-}
loadSessionFile :: FilePath -> IO (Either Text (Maybe Session))
loadSessionFile path = do
    exists <- doesFileExist path
    if not exists
        then pure (Right Nothing)
        else
            try (ByteString.readFile path) >>= \case
                Left (e :: IOException) -> pure (Left (Text.pack (ioeGetErrorString e)))
                Right strict -> pure $ case filter (not . BSL.all isSpace) (BSL.lines dat) of
                    [] -> Right Nothing
                    -- The last line, as 'readSessionFromFile' takes it, else
                    -- the whole file: one that was indented by hand.
                    rows -> either (const whole) (Right . Just) (Aeson.eitherDecode (last rows))
                  where
                    dat = LByteString.fromStrict strict
                    whole = either (Left . Text.pack) (Right . Just) (Aeson.eitherDecode dat)

-- | Store a session to a file path.
storeSessionToFile :: Session -> FilePath -> IO ()
storeSessionToFile sess path =
    replaceFile path (Aeson.encode sess <> "\n")

{- | Write a file in one go: the content goes to a temporary file next to it,
which then takes its name. A process that ends in the middle leaves the old
file whole, and a reader never sees half of one. A symbolic link stays one,
and the file keeps its permissions.

Something that is not a regular file (@\/dev\/stdout@), a file made
read-only (which is an error), or a file in a directory where no other can be
made, is written in place.
-}
replaceFile :: FilePath -> LByteString.ByteString -> IO ()
replaceFile path content = do
    target <- canonicalizePath path
    status <- try (Posix.getFileStatus target)
    let mode = either (\(_ :: IOException) -> Nothing) (Just . Posix.fileMode) status
        special = either (const False) (not . Posix.isRegularFile) status
    readOnly <- maybe (pure False) (const (not <$> Posix.fileAccess target False True False)) mode
    opened <-
        if special || readOnly
            then pure Nothing
            else either (\(_ :: IOException) -> Nothing) Just <$> try (openBinaryTempFileWithDefaultPermissions (takeDirectory target) ("." <> takeFileName target <> ".tmp"))
    case opened of
        Nothing -> LByteString.writeFile path content
        Just (tmp, h) ->
            ( do
                LByteString.hPut h content `finally` hClose h
                forM_ mode (Posix.setFileMode tmp)
                renameFile tmp target
            )
                `onException` (try (removeFile tmp) :: IO (Either IOException ()))

-------------------------------------------------------------------------------
-- Session Storage Operations
-------------------------------------------------------------------------------

{- | Store a session to disk at the appropriate path for the given ConversationId.
Always writes to the 'sessionWritePrefix' location.
-}
storeSession :: SessionStore -> ConversationId -> Session -> IO ()
storeSession store convId sess =
    storeSessionToFile sess (sessionWritePath store convId)

{- | 'storeSession' for the session of a helper: the file also names the
session that called it, as @parentSessionId@. The file store has no metadata
next to a session, and a 'Session' doesn't know its caller; what reads the
file as a 'Session' skips the field.
-}
storeSessionBelow :: SessionStore -> SessionId -> ConversationId -> Session -> IO ()
storeSessionBelow store parent convId sess =
    replaceFile (sessionWritePath store convId) (Aeson.encode withParent <> "\n")
  where
    withParent = case Aeson.toJSON sess of
        Aeson.Object o -> Aeson.Object (KeyMap.insert "parentSessionId" (Aeson.toJSON parent) o)
        other -> other

-- | What a session file says about where the session comes from.
data FileLinks = FileLinks SessionId (Maybe SessionId) (Maybe SessionId)

instance Aeson.FromJSON FileLinks where
    parseJSON = Aeson.withObject "Session" $ \o ->
        FileLinks <$> o Aeson..: "sessionId" <*> o Aeson..:? "forkedFromSessionId" <*> o Aeson..:? "parentSessionId"

{- | Read a session from disk for the given ConversationId.

Searches through all read locations in priority order.
Returns 'Nothing' if the session file doesn't exist in any location,
is locked, or can't be parsed.
-}
readSession :: SessionStore -> ConversationId -> IO (Maybe Session)
readSession store convId = go (sessionReadPrefixes store)
  where
    go [] = pure Nothing
    go (prefix : rest) = do
        let path = prefix </> conversationIdToFileName convId
        mSession <- readSessionFromFile path
        case mSession of
            Just session -> pure (Just session)
            Nothing -> go rest

-------------------------------------------------------------------------------
-- Session File Discovery
-------------------------------------------------------------------------------

-- | Information about a discovered session file.
data SessionFileInfo = SessionFileInfo
    { sessionInfoPath :: FilePath
    -- ^ Full path to the session file
    , sessionInfoModTime :: UTCTime
    -- ^ Last modification time of the file
    , sessionInfoConversationId :: ConversationId
    -- ^ The ConversationId extracted from the file name
    }
    deriving (Show, Eq)

{- | Check if a filename matches the session file pattern.
Pattern: @conv.<uuid>.json@
-}
isSessionFile :: String -> Bool
isSessionFile name =
    let baseName = takeFileName name
     in defaultSessionPattern `isPrefixOf` baseName
            && defaultSessionSuffix `isSuffixOf` baseName
  where
    isSuffixOf suffix str = reverse suffix `isInfixOf` reverse str

{- | Find all session files in a single directory.
Returns files matching the @conv.<uuid>.json@ pattern with their metadata.
-}
findSessionsInDir :: FilePath -> IO [SessionFileInfo]
findSessionsInDir dir = do
    exists <- doesFileExist dir
    if exists
        then -- If the path is a file, return empty list
            pure []
        else do
            entries <- listDirectory dir
            let candidates = [dir </> entry | entry <- entries, isSessionFile entry]
            -- Filter to only existing files and get modification times
            existing <- filterM doesFileExist candidates
            -- Build session info, handling locked files gracefully
            catMaybes <$> mapM mkSessionInfo existing
  where
    mkSessionInfo :: FilePath -> IO (Maybe SessionFileInfo)
    mkSessionInfo path = do
        -- Try to get modification time, handling locked files
        mtimeResult <- try $ getModificationTime path
        case mtimeResult of
            Left (_ :: IOException) -> do
                -- File is locked or inaccessible, skip it
                pure Nothing
            Right mtime ->
                case parseConversationIdFromFileName (takeFileName path) of
                    Just cid -> pure $ Just $ SessionFileInfo path mtime cid
                    Nothing -> error $ "Unexpected: file passed isSessionFile but failed parse: " ++ path

{- | Find all session files across all read locations.

This function:
1. Collects sessions from all read locations
2. Deduplicates by ConversationId (first location wins)
3. Returns sessions sorted by modification time (most recent first)

The deduplication strategy ensures that if the same session exists
in multiple locations, the one from the earliest location in
'sessionReadPrefixes' is kept.
-}
findSessionFiles :: SessionStore -> IO [SessionFileInfo]
findSessionFiles store = do
    -- Resolve all paths first (expand tildes)
    resolvedStore <- resolveSessionStorePaths store

    -- Collect sessions from all read locations, preserving order
    allSessions <- concat <$> mapM findSessionsInDir resolvedStore.sessionReadPrefixes

    -- Deduplicate by ConversationId, keeping first occurrence (highest priority)
    let deduplicated = dedupeBy sessionInfoConversationId allSessions

    -- Sort by modification time (most recent first)
    pure $ sortOn (Down . sessionInfoModTime) deduplicated

{- | Deduplicate a list by a key function, keeping the first occurrence.

The first occurrence of each key is kept, subsequent duplicates are discarded.
This maintains the priority order of the input list.
-}
dedupeBy :: (Eq k) => (a -> k) -> [a] -> [a]
dedupeBy keyFn = foldl' addItem []
  where
    addItem acc item =
        let k = keyFn item
         in if k `elem` map keyFn acc
                then acc
                else acc ++ [item]

{- | List all sessions from files matching the store's prefix pattern.
Returns a list of @(FilePath, Maybe Session, ConversationId)@ triples,
sorted by file modification time (most recent first).

The 'Maybe Session' is 'Nothing' if:
- The session file couldn't be parsed
- The session file is locked (resource busy)
- The session file is inaccessible

This function aggregates sessions from all read locations and deduplicates
by ConversationId. The first location in 'sessionReadPrefixes' has the
highest priority for resolving duplicates.
-}
listSessions :: SessionStore -> IO [(FilePath, Maybe Session, ConversationId)]
listSessions store = do
    sessionFiles <- findSessionFiles store
    -- Load each session file (locked/inaccessible files will return Nothing)
    mapM (\info -> (sessionInfoPath info,,sessionInfoConversationId info) <$> readSessionFromFile (sessionInfoPath info)) sessionFiles


-------------------------------------------------------------------------------
-- Session Catalog
-------------------------------------------------------------------------------

-- | One session as listed by a 'SessionCatalog'.
data CatalogEntry = CatalogEntry
    { ceConversationId :: ConversationId
    , ceUpdatedAt :: Maybe UTCTime
    , ceSession :: Maybe Session
    -- ^ 'Nothing' when the session cannot be read, e.g. a locked file.
    , ceBusy :: Bool
    -- ^ Being written: a locked file, or a running session.
    , cePath :: Maybe FilePath
    -- ^ The file holding the session; 'Nothing' outside the file store.
    }

{- | Read-only access to stored sessions, for tools that inspect them.

Sessions are identified by conversation ID: the file name in the file store,
and the same UUID as the session ID in a 'SessionBackend'.
-}
data SessionCatalog = SessionCatalog
    { catList :: IO [CatalogEntry]
    -- ^ All sessions, most recently updated first.
    , catRead :: ConversationId -> IO (Maybe Session)
    , catFamily :: SessionId -> IO SessionFamily
    {- ^ The sessions that may be related to this one: those of the same
    owner. A session belongs to the owner of the session at the top of its
    parents, as over HTTP. One that is not stored has no owner, and is only
    related to sessions without one.
    -}
    }

{- | The sessions of one owner, to follow where a session comes from and what
comes from it. Neither operation gives a session of another owner.
-}
data SessionFamily = SessionFamily
    { sfAll :: IO [SessionNode]
    -- ^ All of them, most recently updated first.
    , sfFind :: SessionId -> IO [SessionNode]
    {- ^ Those with this id. In the file store it can be several: each run
    that goes on with a session file stores the session under a new name.
    -}
    }

-- | A session's place among the others.
data SessionNode = SessionNode
    { snConversationId :: ConversationId
    -- ^ What 'catRead' takes.
    , snIds :: [SessionId]
    -- ^ The ids other sessions name it by.
    , snComesFrom :: [SessionId]
    -- ^ The session it was forked from, and the one that called it as a helper.
    , snUpdatedAt :: Maybe UTCTime
    , snBusy :: Bool
    }
    deriving (Show, Eq)

-- | A catalog without any session.
emptyCatalog :: SessionCatalog
emptyCatalog =
    SessionCatalog
        { catList = pure []
        , catRead = const (pure Nothing)
        , catFamily = const (pure (SessionFamily (pure []) (const (pure []))))
        }

instance Show SessionCatalog where
    show _ = "SessionCatalog"

-- | The sessions of a file 'SessionStore', across all its read locations.
fileCatalog :: SessionStore -> SessionCatalog
fileCatalog store =
    SessionCatalog
        { catList = do
            files <- findSessionFiles store
            forM files $ \info -> do
                mSess <- readSessionFromFile info.sessionInfoPath
                busy <- isFileBusy info.sessionInfoPath
                pure
                    CatalogEntry
                        { ceConversationId = info.sessionInfoConversationId
                        , ceUpdatedAt = Just info.sessionInfoModTime
                        , ceSession = mSess
                        , ceBusy = busy
                        , cePath = Just info.sessionInfoPath
                        }
        , catRead = readSession store
        , catFamily = \_ -> do
            -- No owners here. The files are read once, and only when asked for.
            nodes <- newMVar Nothing
            let scan = modifyMVar nodes $ \case
                    Just known -> pure (Just known, known)
                    Nothing -> (\found -> (Just found, found)) <$> (mapM fileNode =<< findSessionFiles store)
            pure
                SessionFamily
                    { sfAll = scan
                    , sfFind = \sid -> filter ((sid `elem`) . (.snIds)) <$> scan
                    }
        }
  where
    fileNode :: SessionFileInfo -> IO SessionNode
    fileNode info = do
        links <- readJsonFromFile info.sessionInfoPath
        busy <- isFileBusy info.sessionInfoPath
        let fileId = conversationIdToSessionId info.sessionInfoConversationId
        pure
            SessionNode
                { snConversationId = info.sessionInfoConversationId
                , snIds = fileId : [sid | Just (FileLinks sid _ _) <- [links], sid /= fileId]
                , snComesFrom = concat [catMaybes [forked, parent] | Just (FileLinks _ forked parent) <- [links]]
                , snUpdatedAt = Just info.sessionInfoModTime
                , snBusy = busy
                }

-- | The sessions of a 'SessionBackend'.
backendCatalog :: SessionBackend -> SessionCatalog
backendCatalog backend =
    SessionCatalog
        { catList = do
            metas <- sbQuery backend allSessionsQuery
            forM metas $ \meta -> do
                mSess <- sbLoad backend meta.smSessionId
                pure
                    CatalogEntry
                        { ceConversationId = sessionIdToConversationId meta.smSessionId
                        , ceUpdatedAt = Just meta.smUpdatedAt
                        , ceSession = mSess
                        , ceBusy = meta.smStatus == StatusRunning
                        , cePath = Nothing
                        }
        , catRead = sbLoad backend . conversationIdToSessionId
        , catFamily = \asking -> do
            let stored sid = fmap snd <$> sbLoadMeta backend sid
            owner <- maybe (pure Nothing) (topOwner stored) =<< stored asking
            pure
                SessionFamily
                    { sfFind = \sid ->
                        sbLoadMeta backend sid >>= \case
                            Nothing -> pure []
                            Just (sess, meta) -> do
                                itsOwner <- topOwner stored meta
                                pure [nodeOf meta (Just sess) | itsOwner == owner]
                    , sfAll = do
                        metas <- sbQuery backend allSessionsQuery
                        let byId = Map.fromList [(m.smSessionId, m) | m <- metas]
                            ownerOf = runIdentity . topOwner (Identity . (`Map.lookup` byId))
                        -- One session in memory at a time: only its links are kept.
                        forM (filter ((== owner) . ownerOf) metas) $ \meta -> do
                            node <- nodeOf meta <$> sbLoad backend meta.smSessionId
                            node <$ evaluate (length node.snComesFrom)
                    }
        }
  where
    nodeOf :: SessionMeta -> Maybe Session -> SessionNode
    nodeOf meta mSess =
        SessionNode
            { snConversationId = sessionIdToConversationId meta.smSessionId
            , snIds = [meta.smSessionId]
            , snComesFrom = catMaybes [mSess >>= (.forkedFromSessionId), meta.smParent]
            , snUpdatedAt = Just meta.smUpdatedAt
            , snBusy = meta.smStatus == StatusRunning
            }

{- | Who a session belongs to: the owner of the topmost of its parents that
records one, as sub-sessions may record none.
-}
topOwner :: (Monad m) => (SessionId -> m (Maybe SessionMeta)) -> SessionMeta -> m (Maybe Text)
topOwner look = go Set.empty Nothing
  where
    go seen nearest meta = do
        let here = meta.smOwner <|> nearest
            seen' = Set.insert meta.smSessionId seen
        above <- case meta.smParent of
            Just parent | parent `Set.notMember` seen' -> look parent
            _ -> pure Nothing
        maybe (pure here) (go seen' here) above

{- | Several catalogs as one: sessions are deduplicated by conversation ID,
the earliest catalog winning, and read from the first catalog that has them.
-}
unionCatalog :: [SessionCatalog] -> SessionCatalog
unionCatalog cats =
    SessionCatalog
        { catList = do
            entries <- concat <$> mapM catList cats
            pure $ dedupeEntries entries
        , catRead = \cid -> firstJust [catRead c cid | c <- cats]
        , catFamily = \sid -> do
            families <- mapM (`catFamily` sid) cats
            pure
                SessionFamily
                    { sfAll = dedupeBy snConversationId . concat <$> mapM sfAll families
                    , sfFind = \other -> dedupeBy snConversationId . concat <$> mapM (`sfFind` other) families
                    }
        }
  where
    dedupeEntries :: [CatalogEntry] -> [CatalogEntry]
    dedupeEntries = go []
      where
        go :: [ConversationId] -> [CatalogEntry] -> [CatalogEntry]
        go _ [] = []
        go seen (e : es)
            | e.ceConversationId `elem` seen = go seen es
            | otherwise = e : go (e.ceConversationId : seen) es
    firstJust [] = pure Nothing
    firstJust (a : as) = a >>= maybe (firstJust as) (pure . Just)

{- | Where @agents-exe serve@ and the TUI keep their SQLite sessions, unless
told otherwise: next to the sessions directory.
-}
defaultSessionsDatabase :: SessionStore -> FilePath
defaultSessionsDatabase store = store.sessionWritePrefix </> "agents-server.db"

{- | Open the SQLite sessions database if there is one, without creating it,
and run the action with its backend. Migrates the schema like a host does.
-}
withSqliteBackendIfPresent :: FilePath -> (Maybe SessionBackend -> IO a) -> IO a
withSqliteBackendIfPresent path action = do
    exists <- doesFileExist path
    if not exists
        then action Nothing
        else withConnection path $ \conn -> do
            _ <- query_ conn "PRAGMA busy_timeout = 5000" :: IO [Only Int]
            mkSqliteSessionStore conn >>= action . Just

{- | The sessions a CLI command can see: those in the SQLite database (the
given path, else 'defaultSessionsDatabase') when it exists, then those in
the file store. The backend is passed too, for commands that write back.
-}
withStoredSessions ::
    SessionStore ->
    Maybe FilePath ->
    (SessionCatalog -> Maybe SessionBackend -> IO a) ->
    IO a
withStoredSessions store mdb action =
    withSqliteBackendIfPresent (fromMaybe (defaultSessionsDatabase store) mdb) $ \mBackend ->
        action (unionCatalog (maybe [] (pure . backendCatalog) mBackend <> [fileCatalog store])) mBackend

-- | Whether a file is locked by a writer, so that it cannot be opened now.
isFileBusy :: FilePath -> IO Bool
isFileBusy path = do
    result <- try $ bracket (openBinaryFile path ReadMode) hClose (\_ -> pure ())
    case result of
        Left (ioe :: IOException) -> pure $ isResourceBusyError ioe
        Right _ -> pure False
