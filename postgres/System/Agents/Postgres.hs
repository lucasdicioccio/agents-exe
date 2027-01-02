{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

{- | Sessions and continuations in Postgres.

The schema and the semantics match the SQLite stores in @agents-lib@:
versioned compare-and-store, metadata columns, and component-scoped
migrations in @schema_migrations@. Connections come from a pool, so the
stores can be used from many threads.

Several processes may run sessions on one database. 'withPostgresStores'
gives each a 'Coordination': a lease per run in the @run_owner@ and
@run_lease_until@ columns of @sessions@, measured on the database's clock,
and a @NOTIFY@ on the @agents_sessions@ channel for each session written
and each mail accepted, which the other processes @LISTEN@ to.

@
withPostgresStores "postgresql://localhost/agents" $ \\stores ->
    withHostStores cfg stores tracer $ \\host -> …
@
-}
module System.Agents.Postgres (
    -- * Stores
    withPostgresStores,
    openPostgresPool,
    mkPostgresSessionStore,
    mkPostgresContinuationStore,
    mkPostgresMailStore,
    mkPostgresWatchStore,
    mkPostgresSandboxStore,
    mkPostgresAgentStore,
    isPostgresUrl,

    -- * Several processes on one database
    PgInstance (..),
    newPgInstance,
    mkPostgresSessionStoreAs,
    mkPostgresMailStoreAs,
    mkPostgresCoordination,
    PgListener,
    withPgListener,

    -- * Migrations
    PgMigration (..),
    runPostgresMigrations,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, stateTVar)
import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, withResource)
import qualified Data.Set as Set
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (NominalDiffTime, UTCTime (..), getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Database.PostgreSQL.Simple (
    Connection,
    In (..),
    Only (..),
    Query,
    SqlError,
    close,
    connectPostgreSQL,
    execute,
    execute_,
    query,
    query_,
    withTransaction,
    (:.) (..),
 )
import Database.PostgreSQL.Simple.Notification (Notification (..), getNotification)
import Database.PostgreSQL.Simple.ToField (Action, ToField (..))
import System.Timeout (timeout)

import System.Agents.ExpectedAddress (decodeExpected, encodeExpected)
import System.Agents.AgentStore (AgentStore (..), StoredAgent (..))
import qualified System.Agents.Base as Base
import System.Agents.Host (HostStores (..))
import System.Agents.Host.Coordination (Coordination (..), LeaseResult (..), SessionSignal (..))
import System.Agents.SessionBudget (decodeSessionBudget, encodeSessionBudget)
import System.Agents.Session.Async (ContinuationStore (..), ContinuationToken (..), ToolContinuationSnapshot (..))
import System.Agents.Session.Base (Envelope (..), Session, SessionId (..), SessionRelation (..), SessionStatus (..), UserToolResponse, messageIdText, parseSessionRelation, parseSessionStatus, sessionRelationText, sessionStatusOf, sessionStatusText)
import System.Agents.Session.Mailbox (MailStore (..))
import System.Agents.Session.WatchStore (PersistedWatch (..), WatchStore (..), decodeWatchRequest, encodeWatchRequest)
import System.Agents.SessionSandbox.Backend (hostIdText)
import System.Agents.SessionSandbox.Meter (decodeMeter)
import System.Agents.SessionSandbox.Spec (snapshotKindText)
import System.Agents.SessionSandbox.Store (ClaimState (..), Claimed (..), SandboxClaims (..), SandboxStore (..), SandboxUse (..), SnapshotRow (..), StoreIdentity (..), changeMeter, decodeRecord, encodeRecord, newStoreId)
import System.Agents.SessionStore (
    hidesArchives,
    SessionBackend (..),
    SessionLabels (..),
    SessionMeta (..),
    SessionQuery (..),
    VersionConflict (..),
    decodeHelperCall,
    decodeSecurity,
    decodeCause,
    decodeSessionTools,
    encodeHelperCall,
    encodeSecurity,
    encodeCause,
    encodeSessionTools,
    noLabels,
 )

-------------------------------------------------------------------------------
-- Stores
-------------------------------------------------------------------------------

{- | Open a pool on a connection string (a @postgresql://@ URL or
@key=value@ pairs), migrate, and run the action with the stores.

The stores come with the 'Coordination' that lets other processes use the
same database: this process gets a fresh 'PgInstance', and one more
connection, outside the pool, listens to what the others write.
-}
withPostgresStores :: ByteString -> (HostStores -> IO a) -> IO a
withPostgresStores url action =
    bracket (openPostgresPool url 10) destroyAllResources $ \pool -> do
        me <- newPgInstance
        sessions <- mkPostgresSessionStoreAs me pool
        continuations <- mkPostgresContinuationStore pool
        mail <- mkPostgresMailStoreAs me pool
        watches <- mkPostgresWatchStore pool
        agents <- mkPostgresAgentStore pool
        sandboxes <- mkPostgresSandboxStore pool
        withPgListener url me $ \listener ->
            action (HostStores sessions continuations mail watches (Just agents) (mkPostgresCoordination me pool listener) sandboxes)

-- | A pool of at most the given number of connections, idle ones closed after a minute.
openPostgresPool :: ByteString -> Int -> IO (Pool Connection)
openPostgresPool url size = newPool (defaultPoolConfig (connectPostgreSQL url) close 60 size)

-- | Whether a @--db@ value names a Postgres database rather than a SQLite file.
isPostgresUrl :: String -> Bool
isPostgresUrl db = any (`isPrefixOf` db) ["postgres://", "postgresql://"]

-------------------------------------------------------------------------------
-- Migrations
-------------------------------------------------------------------------------

data PgMigration = PgMigration
    { pgMigrationVersion :: Int
    , pgMigrationApply :: Connection -> IO ()
    }

{- | Apply the migrations of a component that were not applied yet, in one
transaction holding an advisory lock, so that processes starting together
do not race.
-}
runPostgresMigrations :: Pool Connection -> Text -> [PgMigration] -> IO ()
runPostgresMigrations pool component migrations =
    withResource pool $ \conn -> withTransaction conn $ do
        _ <- query_ conn "SELECT pg_advisory_xact_lock(7236871069110195828)::text" :: IO [Only Text]
        -- "already exists, skipping" notices would land on stderr.
        void $ execute_ conn "SET LOCAL client_min_messages = warning"
        void $
            execute_
                conn
                "CREATE TABLE IF NOT EXISTS schema_migrations (\
                \ component TEXT NOT NULL,\
                \ version INTEGER NOT NULL,\
                \ applied_at TIMESTAMPTZ NOT NULL DEFAULT now(),\
                \ PRIMARY KEY (component, version))"
        applied <-
            map fromOnly
                <$> (query conn "SELECT version FROM schema_migrations WHERE component = ?" (Only component) :: IO [Only Int])
        forM_ (sortOn (.pgMigrationVersion) migrations) $ \m ->
            unless (m.pgMigrationVersion `elem` applied) $ do
                m.pgMigrationApply conn
                void $ execute conn "INSERT INTO schema_migrations (component, version) VALUES (?, ?)" (component, m.pgMigrationVersion)

statements :: [Query] -> Connection -> IO ()
statements qs conn = mapM_ (execute_ conn) qs

sessionMigrations :: [PgMigration]
sessionMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS sessions (\
              \ session_id TEXT PRIMARY KEY,\
              \ created_at TIMESTAMPTZ NOT NULL,\
              \ updated_at TIMESTAMPTZ NOT NULL,\
              \ json TEXT NOT NULL,\
              \ agent_slug TEXT,\
              \ parent_session_id TEXT,\
              \ owner TEXT,\
              \ status TEXT NOT NULL DEFAULT 'ready',\
              \ status_detail TEXT,\
              \ version INTEGER NOT NULL DEFAULT 0)"
            , "CREATE INDEX IF NOT EXISTS idx_sessions_updated ON sessions(updated_at)"
            , "CREATE INDEX IF NOT EXISTS idx_sessions_status ON sessions(status, updated_at)"
            , "CREATE INDEX IF NOT EXISTS idx_sessions_parent ON sessions(parent_session_id)"
            , "CREATE INDEX IF NOT EXISTS idx_sessions_owner ON sessions(owner, updated_at)"
            ]
    , PgMigration 2 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS params TEXT NOT NULL DEFAULT '{}'"
            ]
    , PgMigration 3 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS security TEXT NOT NULL DEFAULT '{}'"
            ]
    , -- The run lease: which process runs the session, and until when
      -- without a renewal. Both NULL when no run holds the session.
      PgMigration 4 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS run_owner TEXT"
            , "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS run_lease_until TIMESTAMPTZ"
            , "CREATE INDEX IF NOT EXISTS idx_sessions_run_lease ON sessions(run_lease_until) WHERE run_owner IS NOT NULL"
            ]
    , -- The tools declared for one session only (POST /v1/sessions @tools@).
      PgMigration 5 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS tools TEXT NOT NULL DEFAULT '[]'"
            ]
    , -- Helper call modes (todos/helper-call-modes.md §7.1, §4.6): how a
      -- session relates to its parent, and what its helper call added.
      PgMigration 6 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS relation TEXT"
            , "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS helper_call TEXT"
            ]
    , -- Named sessions: a name a person gave the session, NULL when unnamed.
      PgMigration 7 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS name TEXT"
            ]
    , -- The values of an agent template's parameters, pinned per session.
      PgMigration 8 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS template_params TEXT NOT NULL DEFAULT '{}'"
            ]
    , -- Why the last run failed, as a code ('encodeCause'); NULL without one.
      PgMigration 9 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS cause TEXT"
            ]
    , -- The address a session expects its model at ('encodeExpected'); NULL without one.
      PgMigration 10 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS expected_address TEXT"
            ]
    , -- Where a session with a budget of its own reports ('encodeSessionBudget'); NULL without one.
      PgMigration 11 $
        statements
            [ "ALTER TABLE sessions ADD COLUMN IF NOT EXISTS session_budget TEXT"
            ]
    ]

continuationMigrations :: [PgMigration]
continuationMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS tool_continuations (\
              \ token TEXT PRIMARY KEY,\
              \ session_id TEXT NOT NULL,\
              \ tool_call_json TEXT NOT NULL,\
              \ context_json TEXT NOT NULL,\
              \ created_at TIMESTAMPTZ NOT NULL DEFAULT now(),\
              \ expires_at TIMESTAMPTZ,\
              \ completed_at TIMESTAMPTZ,\
              \ result_json TEXT)"
            , "CREATE INDEX IF NOT EXISTS idx_continuations_session_completed ON tool_continuations(session_id, completed_at)"
            , "CREATE INDEX IF NOT EXISTS idx_continuations_expires ON tool_continuations(expires_at)"
            ]
    ]

-------------------------------------------------------------------------------
-- Sessions
-------------------------------------------------------------------------------

{- | A session backend on the pool, after migrating its table. It signals
nothing: for a database only this process runs sessions on. See
'mkPostgresSessionStoreAs'.
-}
mkPostgresSessionStore :: Pool Connection -> IO SessionBackend
mkPostgresSessionStore = mkPostgresSessionStoreAs silentInstance

{- | Like 'mkPostgresSessionStore', signalling each write and each deletion
to the other processes on the database, as coming from the given instance.
-}
mkPostgresSessionStoreAs :: PgInstance -> Pool Connection -> IO SessionBackend
mkPostgresSessionStoreAs me pool = do
    runPostgresMigrations pool "sessions" sessionMigrations
    let with = withResource pool
        stored c sid = signal c me SessionStored sid
    pure
        SessionBackend
            { sbStore = \sid sess -> with $ \c -> storeLabelled c noLabels sid sess >> stored c sid
            , sbLoad = \sid -> fmap fst <$> with (\c -> loadMeta c sid)
            , sbList = with listSessions
            , sbDelete = \sid -> with $ \c -> do
                void $ execute c "DELETE FROM sessions WHERE session_id = ?" (Only (sessionIdText sid))
                stored c sid
            , sbStoreLabelled = \labels sid sess -> with $ \c -> storeLabelled c labels sid sess >> stored c sid
            , sbLoadMeta = \sid -> with $ \c -> loadMeta c sid
            , sbCompareAndStore = \meta sess -> with $ \c -> do
                result <- compareAndStore c meta sess
                when (either (const False) (const True) result) $ stored c meta.smSessionId
                pure result
            , sbQuery = \q -> with $ \c -> querySessions c q
            , sbRename = \sid name -> with $ \c -> do
                rows <-
                    query c "UPDATE sessions SET name = ? WHERE session_id = ? RETURNING session_id" (name, sessionIdText sid) ::
                        IO [Only Text]
                -- Other processes re-read the session and tell their subscribers.
                unless (null rows) $ stored c sid
                pure (not (null rows))
            , sbSize = \sid -> with $ \c -> do
                rows <- query c "SELECT octet_length(json) FROM sessions WHERE session_id = ?" (Only (sessionIdText sid)) :: IO [Only Int]
                pure (case rows of [Only n] -> Just n; _ -> Nothing)
            }

sessionIdText :: SessionId -> Text
sessionIdText (SessionId uuid) = UUID.toText uuid

encodeJson :: (Aeson.ToJSON a) => a -> Text
encodeJson = TextEnc.decodeUtf8 . LByteString.toStrict . Aeson.encode

decodeJson :: (Aeson.FromJSON a) => Text -> Maybe a
decodeJson = Aeson.decodeStrict' . TextEnc.encodeUtf8

-- | Postgres keeps microseconds; so do the times this backend hands out.
nowMicros :: IO UTCTime
nowMicros = do
    t <- getCurrentTime
    pure t{utctDayTime = fromInteger (floor (utctDayTime t * 1000000)) / 1000000}

metaColumns :: Query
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
            , smParams = fromMaybe mempty (decodeJson params)
            , smSecurity = decodeSecurity security
            , smTools = decodeSessionTools tools
            , smRelation = relation >>= parseSessionRelation
            , smHelperCall = decodeHelperCall <$> helperCall
            , smName = name
            , smTemplateParams = fromMaybe mempty (decodeJson templateParams)
            , smExpected = decodeExpected expected
            , smBudget = decodeSessionBudget <$> budget
            }

storeLabelled :: Connection -> SessionLabels -> SessionId -> Session -> IO ()
storeLabelled conn labels sid sess = do
    now <- nowMicros
    void $
        execute
            conn
            "INSERT INTO sessions\
            \ (session_id, created_at, updated_at, json, agent_slug, parent_session_id, owner, status, version)\
            \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, 1)\
            \ ON CONFLICT (session_id) DO UPDATE SET\
            \ updated_at = excluded.updated_at,\
            \ json = excluded.json,\
            \ agent_slug = COALESCE(excluded.agent_slug, sessions.agent_slug),\
            \ parent_session_id = COALESCE(excluded.parent_session_id, sessions.parent_session_id),\
            \ owner = COALESCE(excluded.owner, sessions.owner),\
            \ status = CASE WHEN sessions.status = 'running' THEN sessions.status ELSE excluded.status END,\
            \ status_detail = CASE WHEN sessions.status = 'running' THEN sessions.status_detail ELSE NULL END,\
            \ cause = NULL,\
            \ version = sessions.version + 1"
            ( (sessionIdText sid, now, now, encodeJson sess, labels.slAgent)
                :. (sessionIdText <$> labels.slParent, labels.slOwner, sessionStatusText (sessionStatusOf sess))
            )

loadMeta :: Connection -> SessionId -> IO (Maybe (Session, SessionMeta))
loadMeta conn sid = do
    rows <-
        query conn ("SELECT json, " <> metaColumns <> " FROM sessions WHERE session_id = ?") (Only (sessionIdText sid)) ::
            IO [Only Text :. MetaRow]
    pure $ case rows of
        [Only json :. row] -> (,) <$> decodeJson json <*> metaFromRow row
        _ -> Nothing

compareAndStore :: Connection -> SessionMeta -> Session -> IO (Either VersionConflict SessionMeta)
compareAndStore conn meta sess = do
    now <- nowMicros
    let sid = sessionIdText meta.smSessionId
        columns =
            (now, encodeJson sess, meta.smAgent, sessionIdText <$> meta.smParent)
                :. (meta.smOwner, sessionStatusText meta.smStatus, meta.smStatusDetail, encodeJson meta.smParams, encodeSecurity meta.smSecurity, encodeSessionTools meta.smTools)
                :. (sessionRelationText <$> meta.smRelation, encodeHelperCall <$> meta.smHelperCall, encodeJson meta.smTemplateParams, encodeCause (meta.smVersion + 1) <$> meta.smCause, encodeExpected meta.smExpected, encodeSessionBudget <$> meta.smBudget)
    rows <-
        if meta.smVersion == 0
            then
                query
                    conn
                    "INSERT INTO sessions\
                    \ (session_id, created_at, updated_at, json, agent_slug, parent_session_id, owner, status, status_detail, version, params, security, tools, relation, helper_call, template_params, cause, expected_address, session_budget)\
                    \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?)\
                    \ ON CONFLICT (session_id) DO UPDATE SET\
                    \ updated_at = excluded.updated_at,\
                    \ json = excluded.json,\
                    \ agent_slug = excluded.agent_slug,\
                    \ parent_session_id = excluded.parent_session_id,\
                    \ owner = excluded.owner,\
                    \ status = excluded.status,\
                    \ status_detail = excluded.status_detail,\
                    \ version = sessions.version + 1,\
                    \ params = excluded.params,\
                    \ security = excluded.security,\
                    \ tools = excluded.tools,\
                    \ relation = excluded.relation,\
                    \ helper_call = excluded.helper_call,\
                    \ template_params = excluded.template_params,\
                    \ cause = excluded.cause,\
                    \ expected_address = excluded.expected_address,\
                    \ session_budget = excluded.session_budget\
                    \ WHERE sessions.version = 0\
                    \ RETURNING version, created_at, name"
                    ((sid, now) :. columns)
            else
                query
                    conn
                    "UPDATE sessions SET\
                    \ updated_at = ?, json = ?, agent_slug = ?, parent_session_id = ?,\
                    \ owner = ?, status = ?, status_detail = ?, version = version + 1, params = ?, security = ?, tools = ?,\
                    \ relation = ?, helper_call = ?, template_params = ?, cause = ?, expected_address = ?, session_budget = ?\
                    \ WHERE session_id = ? AND version = ?\
                    \ RETURNING version, created_at, name"
                    (columns :. (sid, meta.smVersion))
    case rows of
        [(version, created, name)] ->
            pure $ Right meta{smVersion = version, smCreatedAt = created, smUpdatedAt = now, smName = name}
        _ -> do
            current <- query conn "SELECT version FROM sessions WHERE session_id = ?" (Only sid) :: IO [Only Int]
            pure $ Left $ VersionConflict meta.smSessionId meta.smVersion (maybe 0 fromOnly (listToMaybe current))

querySessions :: Connection -> SessionQuery -> IO [SessionMeta]
querySessions conn q
    | q.sqStatuses == Just [] = pure []
    | otherwise = do
        let criteria :: [(Text, [Action])]
            criteria =
                catMaybes
                    [ (\a -> ("agent_slug = ?", [toField a])) <$> q.sqAgent
                    , (\ss -> ("status IN (" <> Text.intercalate ", " ("?" <$ ss) <> ")", map (toField . sessionStatusText) ss)) <$> q.sqStatuses
                    , (\p -> ("parent_session_id = ?", [toField (sessionIdText p)])) <$> q.sqParent
                    , (\o -> ("owner = ?", [toField o])) <$> q.sqOwner
                    , (\t -> ("updated_at < ?", [toField t])) <$> q.sqUpdatedBefore
                    , relationCriterion <$> q.sqRelation
                    , if hidesArchives q then Just ("(relation IS NULL OR relation <> 'archive')", []) else Nothing
                    ]
            relationCriterion :: SessionRelation -> (Text, [Action])
            relationCriterion RelationCall = ("(relation = ? OR (relation IS NULL AND parent_session_id IS NOT NULL))", [toField (sessionRelationText RelationCall)])
            relationCriterion rel = ("relation = ?", [toField (sessionRelationText rel)])
            whereClause
                | null criteria = ""
                | otherwise = " WHERE " <> Text.intercalate " AND " (map fst criteria)
            (limitClause, limitArgs) = case q.sqLimit of
                Just n -> (" LIMIT ?", [toField n])
                Nothing -> ("", [])
            statement =
                "SELECT " <> metaColumns <> " FROM sessions" <> fromString (Text.unpack (whereClause <> " ORDER BY updated_at DESC" <> limitClause))
        rows <- query conn statement (concatMap snd criteria <> limitArgs) :: IO [MetaRow]
        pure $ mapMaybe metaFromRow rows

listSessions :: Connection -> IO [(SessionId, UTCTime)]
listSessions conn = do
    rows <- query_ conn "SELECT session_id, updated_at FROM sessions" :: IO [(Text, UTCTime)]
    pure [(SessionId uuid, t) | (sid, t) <- rows, Just uuid <- [UUID.fromText sid]]

-------------------------------------------------------------------------------
-- Continuations
-------------------------------------------------------------------------------

-- | A continuation store on the pool, after migrating its table.
mkPostgresContinuationStore :: Pool Connection -> IO ContinuationStore
mkPostgresContinuationStore pool = do
    runPostgresMigrations pool "continuations" continuationMigrations
    let with = withResource pool
    pure
        ContinuationStore
            { csStore = \snap -> with $ \c -> storeContinuation c snap
            , csLoad = \token -> with $ \c -> loadContinuation c token
            , csFindSession = \token -> with $ \c -> findSession c token
            , csComplete = \token result -> with $ \c -> completeContinuation c token result
            , csDelete = \token -> with $ \c -> void $ execute c "DELETE FROM tool_continuations WHERE token = ?" (Only (tokenText token))
            , csListPending = \sid -> with $ \c -> listPending c sid
            , csCleanupExpired = with $ \c -> do
                now <- getCurrentTime
                void $ execute c "DELETE FROM tool_continuations WHERE expires_at IS NOT NULL AND expires_at < ?" (Only now)
            , csCountSession = \sid -> with $ \c -> do
                rows <- query c "SELECT COUNT(*)::int FROM tool_continuations WHERE session_id = ?" (Only (sessionIdText sid)) :: IO [Only Int]
                pure $ maybe 0 fromOnly (listToMaybe rows)
            , csDeleteSession = \sid -> with $ \c -> fromIntegral <$> execute c "DELETE FROM tool_continuations WHERE session_id = ?" (Only (sessionIdText sid))
            }

tokenText :: ContinuationToken -> Text
tokenText (ContinuationToken uuid) = UUID.toText uuid

-- | The whole snapshot goes in @context_json@, as in the SQLite store.
storeContinuation :: Connection -> ToolContinuationSnapshot -> IO ()
storeContinuation conn snap =
    void $
        execute
            conn
            "INSERT INTO tool_continuations\
            \ (token, session_id, tool_call_json, context_json, created_at, expires_at)\
            \ VALUES (?, ?, ?, ?, ?, ?)\
            \ ON CONFLICT (token) DO UPDATE SET\
            \ session_id = excluded.session_id,\
            \ tool_call_json = excluded.tool_call_json,\
            \ context_json = excluded.context_json,\
            \ expires_at = excluded.expires_at"
            (tokenText snap.tcsToken, sessionIdText snap.tcsSessionId, encodeJson snap.tcsToolCall, encodeJson snap, snap.tcsCreatedAt, snap.tcsExpiresAt)

loadContinuation :: Connection -> ContinuationToken -> IO (Maybe ToolContinuationSnapshot)
loadContinuation conn token = do
    rows <-
        query conn "SELECT context_json FROM tool_continuations WHERE token = ? AND completed_at IS NULL" (Only (tokenText token)) ::
            IO [Only Text]
    pure $ case rows of
        [Only json] -> decodeJson json
        _ -> Nothing

completeContinuation :: Connection -> ContinuationToken -> UserToolResponse -> IO Bool
completeContinuation conn token result = do
    now <- getCurrentTime
    rows <-
        query
            conn
            "UPDATE tool_continuations SET completed_at = ?, result_json = ?\
            \ WHERE token = ? AND completed_at IS NULL\
            \ RETURNING token"
            (now, encodeJson result, tokenText token) ::
            IO [Only Text]
    pure $ not (null rows)

findSession :: Connection -> ContinuationToken -> IO (Maybe SessionId)
findSession conn token = do
    rows <- query conn "SELECT session_id FROM tool_continuations WHERE token = ?" (Only (tokenText token)) :: IO [Only Text]
    pure $ case rows of
        [Only sid] -> SessionId <$> UUID.fromText sid
        _ -> Nothing

listPending :: Connection -> SessionId -> IO [(ContinuationToken, ToolContinuationSnapshot)]
listPending conn sid = do
    rows <-
        query conn "SELECT token, context_json FROM tool_continuations WHERE session_id = ? AND completed_at IS NULL" (Only (sessionIdText sid)) ::
            IO [(Text, Text)]
    pure [(ContinuationToken uuid, snap) | (t, json) <- rows, Just uuid <- [UUID.fromText t], Just snap <- [decodeJson json]]

-------------------------------------------------------------------------------
-- Mail (@todos/session-mailbox.md@, Phase 3)
-------------------------------------------------------------------------------

mailMigrations :: [PgMigration]
mailMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS session_mail (\
              \ session_id TEXT NOT NULL,\
              \ seq INTEGER NOT NULL,\
              \ id TEXT NOT NULL,\
              \ body_json TEXT NOT NULL,\
              \ accepted_at TIMESTAMPTZ NOT NULL DEFAULT now(),\
              \ PRIMARY KEY (session_id, id))"
            , "CREATE INDEX IF NOT EXISTS idx_session_mail_session_seq ON session_mail(session_id, seq)"
            ]
    ]

-- | A durable 'MailStore' on the pool, after migrating its table. Mirrors
-- "System.Agents.Session.MailStore"'s SQLite implementation: one row per
-- envelope, the envelope itself serialized whole into @body_json@,
-- idempotent on @(session_id, id)@. It signals nothing; see
-- 'mkPostgresMailStoreAs'.
mkPostgresMailStore :: Pool Connection -> IO MailStore
mkPostgresMailStore = mkPostgresMailStoreAs silentInstance

{- | Like 'mkPostgresMailStore', signalling each accepted envelope to the
other processes on the database, as coming from the given instance.
-}
mkPostgresMailStoreAs :: PgInstance -> Pool Connection -> IO MailStore
mkPostgresMailStoreAs me pool = do
    runPostgresMigrations pool "session_mail" mailMigrations
    let with = withResource pool
    pure
        MailStore
            { msAppend = \sid envelope -> with $ \c -> do
                stored <- appendMail c sid envelope
                signal c me MailAccepted sid
                pure stored
            , msLoad = \sid -> with $ \c -> loadMail c sid
            , msDelete = \sid mids -> with $ \c ->
                mapM_
                    (\mid -> void $ execute c "DELETE FROM session_mail WHERE session_id = ? AND id = ?" (sessionIdText sid, messageIdText mid))
                    mids
            }

{- | Append an envelope, and answer with it as stored.

Several processes may append to one session, each numbering from what it
last loaded. So the sequence number is settled here, under a lock on the
session's mail held for the transaction: the envelope keeps its number when
that is past every stored one, and takes the next free one otherwise. An id
that is already stored answers with the envelope stored under it.
-}
appendMail :: Connection -> SessionId -> Envelope -> IO Envelope
appendMail conn sid envelope = withTransaction conn $ do
    _ <- query conn "SELECT pg_advisory_xact_lock(hashtextextended(?, 7236871069110195829))::text" (Only (sessionIdText sid)) :: IO [Only Text]
    existing <-
        query conn "SELECT body_json FROM session_mail WHERE session_id = ? AND id = ?" (sessionIdText sid, messageIdText envelope.envId) ::
            IO [Only Text]
    case mapMaybe (decodeJson . fromOnly) existing of
        (found : _) -> pure found
        [] -> do
            latest <- query conn "SELECT COALESCE(MAX(seq), 0) FROM session_mail WHERE session_id = ?" (Only (sessionIdText sid)) :: IO [Only Int]
            let stored = envelope{envSeq = max envelope.envSeq (1 + maybe 0 fromOnly (listToMaybe latest))}
            void $
                execute
                    conn
                    "INSERT INTO session_mail (session_id, seq, id, body_json)\
                    \ VALUES (?, ?, ?, ?)\
                    \ ON CONFLICT (session_id, id) DO NOTHING"
                    (sessionIdText sid, stored.envSeq, messageIdText stored.envId, encodeJson stored)
            pure stored

loadMail :: Connection -> SessionId -> IO [Envelope]
loadMail conn sid = do
    rows <-
        query conn "SELECT body_json FROM session_mail WHERE session_id = ? ORDER BY seq ASC" (Only (sessionIdText sid)) ::
            IO [Only Text]
    pure $ mapMaybe (decodeJson . fromOnly) rows

-------------------------------------------------------------------------------
-- Watches (@todos/os-as-standalone-server.md@ G11)
-------------------------------------------------------------------------------

watchMigrations :: [PgMigration]
watchMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS session_watches (\
              \ watch_id TEXT PRIMARY KEY,\
              \ watcher_session_id TEXT NOT NULL,\
              \ request_json TEXT NOT NULL,\
              \ deadline TIMESTAMPTZ NOT NULL,\
              \ created_at TIMESTAMPTZ NOT NULL DEFAULT now())"
            , "CREATE INDEX IF NOT EXISTS idx_session_watches_watcher ON session_watches(watcher_session_id)"
            ]
    ]

-- | A durable 'WatchStore' on the pool, after migrating its table. Mirrors
-- "System.Agents.Session.WatchStore"'s SQLite implementation, reusing its
-- 'WatchRequest' JSON shape ('encodeWatchRequest'\/'decodeWatchRequest') so
-- the two backends agree on the wire format.
mkPostgresWatchStore :: Pool Connection -> IO WatchStore
mkPostgresWatchStore pool = do
    runPostgresMigrations pool "session_watches" watchMigrations
    let with = withResource pool
    pure
        WatchStore
            { wsSave = \pw -> with $ \c -> saveWatch c pw
            , wsDelete = \watchId -> with $ \c -> void $ execute c "DELETE FROM session_watches WHERE watch_id = ?" (Only watchId)
            , wsLoadAll = with loadAllWatches
            }

saveWatch :: Connection -> PersistedWatch -> IO ()
saveWatch conn pw =
    void $
        execute
            conn
            "INSERT INTO session_watches (watch_id, watcher_session_id, request_json, deadline)\
            \ VALUES (?, ?, ?, ?)\
            \ ON CONFLICT (watch_id) DO UPDATE SET\
            \ watcher_session_id = excluded.watcher_session_id,\
            \ request_json = excluded.request_json,\
            \ deadline = excluded.deadline"
            (pw.pwWatchId, sessionIdText pw.pwWatcher, encodeJson (encodeWatchRequest pw.pwRequest), pw.pwDeadline)

loadAllWatches :: Connection -> IO [PersistedWatch]
loadAllWatches conn = do
    rows <-
        query_ conn "SELECT watch_id, watcher_session_id, request_json, deadline FROM session_watches" ::
            IO [(Text, Text, Text, UTCTime)]
    pure $ mapMaybe decodeRow rows
  where
    decodeRow (watchId, watcherText, bodyJson, deadline) = do
        watcherUuid <- UUID.fromText watcherText
        value <- decodeJson bodyJson :: Maybe Aeson.Value
        req <- either (const Nothing) Just (parseEither decodeWatchRequest value)
        pure $ PersistedWatch watchId (SessionId watcherUuid) req deadline

-------------------------------------------------------------------------------
-- Session sandboxes (@todos/session-sandbox.md@ §7)
-------------------------------------------------------------------------------

sandboxMigrations :: [PgMigration]
sandboxMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS session_sandboxes (\
              \ session_id TEXT PRIMARY KEY,\
              \ record TEXT NOT NULL,\
              \ updated_at TIMESTAMPTZ NOT NULL DEFAULT now())"
            , "CREATE TABLE IF NOT EXISTS sandbox_snapshots (\
              \ id TEXT PRIMARY KEY,\
              \ session_id TEXT NOT NULL,\
              \ host TEXT NOT NULL,\
              \ store TEXT NOT NULL,\
              \ location TEXT NOT NULL,\
              \ kind TEXT NOT NULL,\
              \ created_at TIMESTAMPTZ NOT NULL,\
              \ json TEXT NOT NULL)"
            , "CREATE INDEX IF NOT EXISTS idx_sandbox_snapshots_session ON sandbox_snapshots(session_id)"
            ]
    , -- the store's identity, and what it made ('StoreIdentity', 'sstMade')
      PgMigration 2 $
        statements
            [ "CREATE TABLE IF NOT EXISTS sandbox_store (\
              \ one INTEGER PRIMARY KEY CHECK (one = 1),\
              \ id TEXT NOT NULL,\
              \ cluster TEXT NOT NULL,\
              \ database TEXT NOT NULL)"
            , "CREATE TABLE IF NOT EXISTS sandbox_made (\
              \ name TEXT PRIMARY KEY,\
              \ made_at TIMESTAMPTZ NOT NULL)"
            ]
    , -- which servers use a sandbox outside their runs ('sstUse')
      PgMigration 3 $
        statements
            [ "CREATE TABLE IF NOT EXISTS sandbox_uses (\
              \ session_id TEXT NOT NULL,\
              \ server TEXT NOT NULL,\
              \ used_until TIMESTAMPTZ NOT NULL,\
              \ PRIMARY KEY (session_id, server))"
            ]
    , -- which server may change a sandbox now ('SandboxClaims')
      PgMigration 4 $
        statements
            [ "CREATE TABLE IF NOT EXISTS sandbox_claims (\
              \ session_id TEXT PRIMARY KEY,\
              \ holder TEXT NOT NULL,\
              \ claimed_until TIMESTAMPTZ NOT NULL,\
              \ taken_from TEXT)"
            ]
    , -- what the containers cost, not yet reported to a budget ('sstMeter')
      PgMigration 5 $
        statements
            [ "CREATE TABLE IF NOT EXISTS sandbox_meters (\
              \ session_id TEXT PRIMARY KEY,\
              \ meter TEXT NOT NULL)"
            ]
    ]

{- | The identity a database keeps, made at the first opening, and shared by
every server on it. A copy (a restored dump, a database made from this one as
a template) has the same row, so the row says which database of which cluster
it was written in. Another one is the original, moved, only when it is in the
same cluster and the original is gone. Else it is taken for a copy, which gets
an id of its own and forgets what the original made: a dump restored in
another cluster does not tell whether the original is still in use.
-}
postgresIdentity :: Pool Connection -> IO StoreIdentity
postgresIdentity pool = do
    -- not every provider lets one read it
    asked <- try (withResource pool $ \c -> query_ c "SELECT system_identifier::text FROM pg_control_system()") :: IO (Either SqlError [Only Text])
    let cluster = either (const "") (maybe "" fromOnly . listToMaybe) asked
    fresh <- newStoreId
    withResource pool $ \c -> withTransaction c $ do
        _ <- query_ c "SELECT pg_advisory_xact_lock(7236871069110195828)::text" :: IO [Only Text]
        here <- maybe "" fromOnly . listToMaybe <$> (query_ c "SELECT oid::text FROM pg_database WHERE datname = current_database()" :: IO [Only Text])
        rows <- query_ c "SELECT id, cluster, database FROM sandbox_store" :: IO [(Text, Text, Text)]
        let place = cluster <> "/" <> here
            keep i copied = do
                void $
                    execute
                        c
                        "INSERT INTO sandbox_store (one, id, cluster, database) VALUES (1, ?, ?, ?)\
                        \ ON CONFLICT (one) DO UPDATE SET id = excluded.id, cluster = excluded.cluster, database = excluded.database"
                        (i, cluster, here)
                pure (StoreIdentity i place copied)
        case listToMaybe rows of
            Nothing -> keep fresh Nothing
            Just (i, cluster0, here0)
                | cluster0 == cluster && here0 == here -> pure (StoreIdentity i place Nothing)
                | otherwise -> do
                    original <- query c "SELECT 1 FROM pg_database WHERE oid::text = ?" (Only here0) :: IO [Only Int]
                    if cluster0 == cluster && cluster /= "" && null original
                        then keep i Nothing
                        else do
                            void $ execute_ c "DELETE FROM sandbox_made"
                            keep fresh (Just i)

-- | Session sandbox records and snapshot rows on the pool, after migrating their tables.
mkPostgresSandboxStore :: Pool Connection -> IO SandboxStore
mkPostgresSandboxStore pool = do
    runPostgresMigrations pool "session_sandboxes" sandboxMigrations
    identity <- postgresIdentity pool
    let with = withResource pool
    pure
        SandboxStore
            { sstGet = \sid -> with $ \c -> do
                rows <- query c "SELECT record FROM session_sandboxes WHERE session_id = ?" (Only (sessionIdText sid))
                pure $ case rows of
                    (Only t : _) -> decodeRecord t
                    [] -> Nothing
            , sstPut = \sid r -> with $ \c ->
                void $
                    execute
                        c
                        "INSERT INTO session_sandboxes (session_id, record, updated_at) VALUES (?, ?, now())\
                        \ ON CONFLICT (session_id) DO UPDATE SET record = excluded.record, updated_at = excluded.updated_at"
                        (sessionIdText sid, encodeRecord r)
            , sstDelete = \sid -> with $ \c -> do
                void $ execute c "DELETE FROM session_sandboxes WHERE session_id = ?" (Only (sessionIdText sid))
                void $ execute c "DELETE FROM sandbox_uses WHERE session_id = ?" (Only (sessionIdText sid))
                void $ execute c "DELETE FROM sandbox_claims WHERE session_id = ?" (Only (sessionIdText sid))
            , sstList = with $ \c -> do
                rows <- query_ c "SELECT session_id, record FROM session_sandboxes" :: IO [(Text, Text)]
                pure [(SessionId u, r) | (t, j) <- rows, Just u <- [UUID.fromText t], Just r <- [decodeRecord j]]
            , sstSessions = with $ \c -> do
                rows <- query_ c "SELECT session_id FROM session_sandboxes" :: IO [Only Text]
                pure (Set.fromList [SessionId u | Only t <- rows, Just u <- [UUID.fromText t]])
            , sstPutSnapshot = \row -> with $ \c ->
                void $
                    execute
                        c
                        "INSERT INTO sandbox_snapshots (id, session_id, host, store, location, kind, created_at, json) VALUES (?, ?, ?, ?, ?, ?, ?, ?)\
                        \ ON CONFLICT (id) DO UPDATE SET json = excluded.json"
                        (row.snapId, sessionIdText row.snapSession, hostIdText row.snapHost, row.snapStore, row.snapLocation, snapshotKindText row.snapKind, row.snapCreatedAt, encodeJson row)
            , sstSnapshots = with $ \c -> do
                rows <- query_ c "SELECT json FROM sandbox_snapshots ORDER BY created_at" :: IO [Only Text]
                pure (mapMaybe (decodeJson . fromOnly) rows)
            , sstDeleteSnapshot = \i -> with $ \c -> void $ execute c "DELETE FROM sandbox_snapshots WHERE id = ?" (Only i)
            , sstIdentity = identity
            , sstMade = \n t -> with $ \c -> void $ execute c "INSERT INTO sandbox_made (name, made_at) VALUES (?, ?) ON CONFLICT (name) DO UPDATE SET made_at = excluded.made_at" (n, t)
            , sstMadeNames = with $ \c -> Map.fromList <$> query_ c "SELECT name, made_at FROM sandbox_made"
            , sstForget = \n -> with $ \c -> void $ execute c "DELETE FROM sandbox_made WHERE name = ?" (Only n)
            , -- the time is the database's, as for the run leases
              sstUse = \server ttl owners -> with $ \c -> do
                forM_ owners $ \s ->
                    execute
                        c
                        "INSERT INTO sandbox_uses (session_id, server, used_until) VALUES (?, ?, now() + (? * interval '1 second'))\
                        \ ON CONFLICT (session_id, server) DO UPDATE SET used_until = excluded.used_until"
                        (sessionIdText s, server, realToFrac ttl :: Double)
                void $ execute_ c "DELETE FROM sandbox_uses WHERE used_until < now() - interval '1 day'"
            , sstUnuse = \server owners -> with $ \c ->
                void $
                    if null owners
                        then execute c "DELETE FROM sandbox_uses WHERE server = ?" (Only server)
                        else execute c "DELETE FROM sandbox_uses WHERE server = ? AND session_id NOT IN ?" (server, In (map sessionIdText owners))
            , sstUses = \sid -> with $ \c -> do
                rows <- query c "SELECT server, used_until, used_until < now() FROM sandbox_uses WHERE session_id = ? ORDER BY server" (Only (sessionIdText sid))
                pure [SandboxUse by t expired | (by, t, expired) <- rows]
            , sstMeter = \sid f ->
                changeMeter
                    (with $ \c -> listToMaybe . map fromOnly <$> query c "SELECT meter FROM sandbox_meters WHERE session_id = ?" (Only (sessionIdText sid)))
                    ( \old new -> with $ \c ->
                        (> 0) <$> case (old, new) of
                            (Nothing, Just t) -> execute c "INSERT INTO sandbox_meters (session_id, meter) VALUES (?, ?) ON CONFLICT (session_id) DO NOTHING" (sessionIdText sid, t)
                            (Just o, Just t) -> execute c "UPDATE sandbox_meters SET meter = ? WHERE session_id = ? AND meter = ?" (t, sessionIdText sid, o)
                            (Just o, Nothing) -> execute c "DELETE FROM sandbox_meters WHERE session_id = ? AND meter = ?" (sessionIdText sid, o)
                            (Nothing, Nothing) -> pure 1
                    )
                    f
            , sstMeters = with $ \c -> do
                rows <- query_ c "SELECT session_id, meter FROM sandbox_meters" :: IO [(Text, Text)]
                pure [(SessionId u, m) | (t, j) <- rows, Just u <- [UUID.fromText t], Just m <- [decodeMeter j]]
            , sstClaims = Just (postgresClaims pool)
            }

{- | Claims in @sandbox_claims@, each step one short statement or transaction,
on the database's clock. A row that expired stays until somebody takes it: it
says that its holder did not finish.
-}
postgresClaims :: Pool Connection -> SandboxClaims
postgresClaims pool =
    SandboxClaims
        { scTake = \sid token ttl -> with $ \c -> do
            rows <-
                query
                    c
                    "INSERT INTO sandbox_claims (session_id, holder, claimed_until) VALUES (?, ?, now() + (? * interval '1 second'))\
                    \ ON CONFLICT (session_id) DO UPDATE\
                    \ SET holder = excluded.holder, claimed_until = excluded.claimed_until, taken_from = sandbox_claims.holder\
                    \ WHERE sandbox_claims.claimed_until < now()\
                    \ RETURNING taken_from IS NOT NULL"
                    (sessionIdText sid, token, seconds ttl) ::
                    IO [Only Bool]
            pure $ case rows of
                [] -> NotClaimed
                (Only after : _) -> if after then ClaimedAfter else Claimed
        , scRenew = \sid token ttl -> with $ \c ->
            (> 0) <$> execute c "UPDATE sandbox_claims SET claimed_until = now() + (? * interval '1 second') WHERE session_id = ? AND holder = ?" (seconds ttl, sessionIdText sid, token)
        , scDrop = \sid token -> with $ \c -> void $ execute c "DELETE FROM sandbox_claims WHERE session_id = ? AND holder = ?" (sessionIdText sid, token)
        , scLook = \sid -> with $ \c -> do
            rows <- query c "SELECT claimed_until < now() FROM sandbox_claims WHERE session_id = ?" (Only (sessionIdText sid)) :: IO [Only Bool]
            pure $ case rows of
                [] -> ClaimFree
                (Only expired : _) -> if expired then ClaimLeft else ClaimHeld
        , scPut = \sid token expected r -> with $ \c -> withTransaction c $ do
            -- the row lock keeps a claim from changing hands between the check and the write
            mine <- query c "SELECT 1 FROM sandbox_claims WHERE session_id = ? AND holder = ? FOR UPDATE" (sessionIdText sid, token) :: IO [Only Int]
            stored <- query c "SELECT record FROM session_sandboxes WHERE session_id = ? FOR UPDATE" (Only (sessionIdText sid)) :: IO [Only Text]
            let same = case stored of
                    (Only t : _) -> maybe True ((== decodeRecord t) . Just) expected
                    [] -> False
            if null mine || not same
                then pure False
                else True <$ execute c "UPDATE session_sandboxes SET record = ?, updated_at = now() WHERE session_id = ?" (encodeRecord r, sessionIdText sid)
        }
  where
    with :: (Connection -> IO a) -> IO a
    with = withResource pool
    seconds :: NominalDiffTime -> Double
    seconds = realToFrac

-------------------------------------------------------------------------------
-- Agents
-------------------------------------------------------------------------------

agentMigrations :: [PgMigration]
agentMigrations =
    [ PgMigration 1 $
        statements
            [ "CREATE TABLE IF NOT EXISTS agents (\
              \ slug TEXT PRIMARY KEY,\
              \ json TEXT NOT NULL,\
              \ updated_at TIMESTAMPTZ NOT NULL,\
              \ updated_by TEXT)"
            ]
    , -- The files of the agent's bash tools: a JSON object, contents by path.
      PgMigration 2 $
        statements ["ALTER TABLE agents ADD COLUMN IF NOT EXISTS files TEXT NOT NULL DEFAULT '{}'"]
    ]

-- | An agent store on the pool, after migrating its table.
mkPostgresAgentStore :: Pool Connection -> IO AgentStore
mkPostgresAgentStore pool = do
    runPostgresMigrations pool "agents" agentMigrations
    let with = withResource pool
    pure
        AgentStore
            { asList = with $ \c -> do
                rows <- query_ c "SELECT json, files, updated_at, updated_by FROM agents ORDER BY slug" :: IO [(Text, Text, UTCTime, Maybe Text)]
                pure
                    [ StoredAgent agent storedFiles updated by
                    | (json, files, updated, by) <- rows
                    , Just agent <- [decodeJson json]
                    , Just storedFiles <- [decodeJson files]
                    ]
            , asPut = \by agent files -> with $ \c -> do
                now <- nowMicros
                void $
                    execute
                        c
                        "INSERT INTO agents (slug, json, files, updated_at, updated_by) VALUES (?, ?, ?, ?, ?)\
                        \ ON CONFLICT (slug) DO UPDATE SET\
                        \ json = excluded.json, files = excluded.files,\
                        \ updated_at = excluded.updated_at, updated_by = excluded.updated_by"
                        (Base.slug agent, encodeJson agent, encodeJson files, now, by)
                pure $ StoredAgent agent files now by
            , asDelete = \slug -> with $ \c -> (> 0) <$> execute c "DELETE FROM agents WHERE slug = ?" (Only slug)
            }

-------------------------------------------------------------------------------
-- Several processes on one database
-------------------------------------------------------------------------------

{- | The name of one process among those sharing a database: the owner it
writes in @run_owner@, and the origin of the signals it sends, which is how
a process recognises (and skips) its own.
-}
newtype PgInstance = PgInstance {pgInstanceName :: Text}
    deriving (Show, Eq)

-- | A fresh, unique instance name.
newPgInstance :: IO PgInstance
newPgInstance = PgInstance . UUID.toText <$> UUID.nextRandom

-- | The instance of a store that signals nothing.
silentInstance :: PgInstance
silentInstance = PgInstance ""

-- | The channel every process on the database listens to.
signalChannel :: Text
signalChannel = "agents_sessions"

signalName :: SessionSignal -> Text
signalName = \case
    MailAccepted -> "mail"
    SessionStored -> "stored"

-- | Tell the other processes about a session. The payload is @origin kind session@.
signal :: Connection -> PgInstance -> SessionSignal -> SessionId -> IO ()
signal conn me kind sid =
    unless (me == silentInstance) $ do
        let payload = Text.unwords [me.pgInstanceName, signalName kind, sessionIdText sid]
        _ <- query conn "SELECT pg_notify(?, ?)::text" (signalChannel, payload) :: IO [Only Text]
        pure ()

parseSignal :: ByteString -> Maybe (PgInstance, SessionSignal, SessionId)
parseSignal payload = case Text.words (TextEnc.decodeUtf8Lenient payload) of
    [origin, kind, sid] -> do
        uuid <- UUID.fromText sid
        parsed <- case kind of
            "mail" -> Just MailAccepted
            "stored" -> Just SessionStored
            _ -> Nothing
        pure (PgInstance origin, parsed, SessionId uuid)
    _ -> Nothing

-- | The handlers called for each signal from another process.
newtype PgListener = PgListener (TVar (Map.Map Int (SessionId -> SessionSignal -> IO ())))

{- | Listen to the other processes' signals for as long as the action runs,
on a connection of its own. A connection that breaks is opened again after a
second; the signals sent in between are lost, which is why a runner also
looks at the store on a timer.

Waits (at most five seconds) for the first @LISTEN@, so that a signal sent
right after this returns is heard.
-}
withPgListener :: ByteString -> PgInstance -> (PgListener -> IO a) -> IO a
withPgListener url me action = do
    handlers <- newTVarIO Map.empty
    listening <- newEmptyMVar
    let dispatch :: Notification -> IO ()
        dispatch notification =
            forM_ (parseSignal notification.notificationData) $ \(origin, kind, sid) ->
                unless (origin == me) $ do
                    current <- readTVarIO handlers
                    forM_ (Map.elems current) $ \handler -> handler sid kind
        session = bracket (connectPostgreSQL url) close $ \conn -> do
            void $ execute_ conn (fromString ("LISTEN " <> Text.unpack signalChannel))
            void $ tryPutMVar listening ()
            forever $ getNotification conn >>= dispatch
        loop =
            forever $
                try session >>= \case
                    Left (e :: SomeException)
                        | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
                        | otherwise -> threadDelay 1000000
                    Right () -> pure ()
    withAsync loop $ \_ -> do
        _ <- timeout 5000000 (readMVar listening)
        action (PgListener handlers)

{- | Run leases on the @sessions@ table, and the listener's signals.

Every time is the database's (@now()@), so the processes need not agree on
the clock.
-}
mkPostgresCoordination :: PgInstance -> Pool Connection -> PgListener -> Coordination
mkPostgresCoordination me pool (PgListener handlers) =
    Coordination
        { coEnabled = True
        , coInstance = owner
        , coAcquire = \sid ttl -> with $ \c -> do
            taken <-
                query
                    c
                    "UPDATE sessions SET run_owner = ?, run_lease_until = now() + (? * interval '1 second')\
                    \ WHERE session_id = ?\
                    \ AND (run_owner IS NULL OR run_owner = ? OR run_lease_until IS NULL OR run_lease_until < now())\
                    \ RETURNING session_id"
                    (owner, seconds ttl, sessionIdText sid, owner) ::
                    IO [Only Text]
            if not (null taken)
                then pure LeaseAcquired
                else do
                    holder <- query c "SELECT run_owner FROM sessions WHERE session_id = ?" (Only (sessionIdText sid)) :: IO [Only (Maybe Text)]
                    pure $ case holder of
                        [] -> LeaseNoSession
                        (Only by : _) -> LeaseHeldBy (fromMaybe "" by)
        , coRenew = \sids ttl ->
            if null sids
                then pure []
                else with $ \c -> do
                    rows <-
                        query
                            c
                            "UPDATE sessions SET run_lease_until = now() + (? * interval '1 second')\
                            \ WHERE run_owner = ? AND session_id IN ?\
                            \ RETURNING session_id"
                            (seconds ttl, owner, In (map sessionIdText sids)) ::
                            IO [Only Text]
                    pure (sessionIds rows)
        , coRelease = \sid -> with $ \c ->
            void $
                execute
                    c
                    "UPDATE sessions SET run_owner = NULL, run_lease_until = NULL WHERE session_id = ? AND run_owner = ?"
                    (sessionIdText sid, owner)
        , coHolder = \sid -> with $ \c -> do
            rows <-
                query
                    c
                    "SELECT run_owner FROM sessions\
                    \ WHERE session_id = ? AND run_owner IS NOT NULL AND run_owner <> ? AND run_lease_until >= now()"
                    (sessionIdText sid, owner) ::
                    IO [Only Text]
            pure (fromOnly <$> listToMaybe rows)
        , coExpired = with $ \c ->
            sessionIds
                <$> query
                    c
                    "SELECT session_id FROM sessions\
                    \ WHERE status = 'running' AND run_owner IS NOT NULL AND run_owner <> ? AND run_lease_until < now()"
                    (Only owner)
        , coAbandoned = with $ \c ->
            sessionIds
                <$> query_
                    c
                    "SELECT session_id FROM sessions\
                    \ WHERE status = 'running' AND (run_owner IS NULL OR run_lease_until IS NULL OR run_lease_until < now())"
        , coListen = \handler -> do
            key <- atomically $ stateTVar handlers $ \current ->
                let k = maybe 0 ((+ 1) . fst) (Map.lookupMax current) in (k, Map.insert k handler current)
            pure $ atomically $ modifyTVar' handlers (Map.delete key)
        }
  where
    with :: (Connection -> IO a) -> IO a
    with = withResource pool
    owner = me.pgInstanceName
    seconds :: NominalDiffTime -> Double
    seconds = realToFrac
    sessionIds :: [Only Text] -> [SessionId]
    sessionIds rows = [SessionId uuid | Only sid <- rows, Just uuid <- [UUID.fromText sid]]
