{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The HTTP API of @agents-server@: JSON over a 'SessionRunner', and a
server-sent events stream per session.

Every endpoint that can start a run takes @wait@ and @timeout@ query
parameters; see @documentation/agents-server.md@ for the full reference.
-}
module AgentsServer.Api (
    ServerEnv (..),
    newServerEnv,
    AuthTokens,
    requestShutdown,
    application,
) where

import Control.Concurrent.Async (race, race_)
import Control.Concurrent.STM
import Control.Exception (Exception, SomeAsyncException, SomeException, bracket, displayException, fromException, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import Data.ByteString.Builder (Builder, byteString, lazyByteString)
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.CaseInsensitive as CI
import Data.Foldable (asum, for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (NominalDiffTime, UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import qualified Data.UUID as UUID
import Network.HTTP.Types
import Network.Wai
import System.Timeout (timeout)
import Text.Read (readMaybe)

import AgentsServer.Build (serverFeatures, serverVersion)
import AgentsServer.Auth (AuthTokens, authenticate, bearerToken, mintSessionToken, tokenDigest)
import AgentsServer.Mcp (McpContext (..), handleMcp)
import AgentsServer.OpenApi (apiDocument)
import AgentsServer.Trace
import AgentsServer.UI (faviconPng, uiPage)
import System.Agents.AgentStore (HelperError (..))
import System.Agents.Host (AgentEditError (..), Host (..), deleteStoredAgent, formatHelperError, hostAllAgents, putStoredAgentWithFiles)
import System.Agents.Budget.Session (SessionBudgets (..))
import System.Agents.Host.Runner hiding (getAgent, listAgents)
import qualified System.Agents.Host.Runner as Runner
import System.Agents.ModelAddress (ModelAddress, parseExpectedAddress)
import System.Agents.Host.ToolList (agentToolList, sessionToolList)
import System.Agents.Protocol (
    ContinueParams (..),
    runModeFromText,
    runnerErrorCode,
    runnerErrorMessage,
 )
import System.Agents.Session.Base (ContinuationToken (..), MessageId (..), Priority (..), laneCounts, mailboxMaxInterrupts, mailboxMaxUnread, Session, SessionId (..), SessionStatus (..), UserToolResponse (..), parseSessionRelation, parseSessionStatus, pendingDeferredCalls)
import System.Agents.Session.Narrow (parseNarrowRequest)
import System.Agents.Session.Wake (findSessionForToken)
import System.Agents.SessionSandbox.Export
import System.Agents.SessionSandbox.Files (FileContent (..))
import qualified System.Agents.SessionSandbox.Manager as Sandbox
import System.Agents.SessionSandbox.Store (SandboxOrigin (..), SnapshotRow (..))
import System.Agents.SessionBudget (BudgetAsk, parseBudgetAsk)
import System.Agents.SessionStore (SessionBackend (..), SessionMeta (..), SessionQuery (..), SessionSecurity (..), allSessionsQuery, normalizeSessionName)
import System.Agents.SessionValues (ruleSummary)
import System.Agents.Tools.Params.Types (ParamName)

data ServerEnv = ServerEnv
    { envHost :: Host
    , envRunner :: SessionRunner
    , envShutdown :: TVar Bool
    -- ^ Set on shutdown: event streams end, waiting requests answer at once.
    , envKeepAlive :: Int
    -- ^ Microseconds of silence before an event stream sends a keepalive.
    , envAuth :: Maybe AuthTokens
    {- ^ With tokens, every endpoint but @/healthz@ needs a bearer token, and
    callers only see their own sessions. Without, everything is open.
    -}
    , envAdmins :: [Text]
    {- ^ Owners allowed to store and delete agents. Empty: nobody can, which
    is the default, as an agent definition can start MCP servers (commands
    run on this machine).
    -}
    , envUI :: Bool
    -- ^ Serve the chat page at @/@; see "AgentsServer.UI".
    , envDocument :: Aeson.Value
    {- ^ The OpenAPI document, built once: it is the same for every
    request, and deriving it again per request would be wasted work.
    -}
    , envCorsOrigins :: [Text]
    {- ^ Origins allowed to call this server cross-origin (@--cors-origin@,
    repeatable). @"*"@ matches any origin and is only ever set when
    'envAuth' is 'Nothing' (checked at startup in "AgentsServer.Server").
    An origin here passes 'checkOrigin' even without authentication, and
    every response to a matching request carries @Access-Control-*@
    headers; see 'corsHeadersFor'.
    -}
    , envTraces :: TVar Int
    -- ^ How many traces are being written ('maxTraces').
    }

newServerEnv :: Host -> SessionRunner -> Maybe AuthTokens -> IO ServerEnv
newServerEnv host runner auth = do
    shutdown <- newTVarIO False
    ServerEnv host runner shutdown 15_000_000 auth [] False (Aeson.toJSON (apiDocument Nothing)) [] <$> newTVarIO 0

-- | Who is calling: an owner when authentication is on, 'Nothing' when off.
newtype Caller = Caller (Maybe Text)

-- | End event streams and release waiting requests; runs carry on.
requestShutdown :: ServerEnv -> IO ()
requestShutdown env = atomically $ writeTVar env.envShutdown True

-------------------------------------------------------------------------------
-- Errors
-------------------------------------------------------------------------------

-- | An error answer: status, code, and message.
data ApiError
    = ApiError Status Text Text
    | -- | One whose answer has more than that.
      ApiErrorWith Status Aeson.Value
    deriving (Show)

instance Exception ApiError

errorResponse :: ApiError -> Response
errorResponse err =
    responseLBS status headers (Aeson.encode body)
  where
    (status, body) = case err of
        ApiError s code msg -> (s, Aeson.object ["error" .= code, "message" .= msg])
        ApiErrorWith s b -> (s, b)
    headers =
        (hContentType, jsonType)
            : [("WWW-Authenticate", "Bearer") | status == status401]

{- | The HTTP status for a 'RunnerError', by its Protocol 'runnerErrorCode'
(the @{error, message}@ body itself comes straight from
"System.Agents.Protocol", so the two cannot drift).
-}
fromRunnerError :: RunnerError -> ApiError
fromRunnerError e = case e of
    ModelAddressMismatch{} -> ApiErrorWith (runnerErrorStatus e) (Aeson.toJSON e)
    _ -> ApiError (runnerErrorStatus e) (runnerErrorCode e) (runnerErrorMessage e)

runnerErrorStatus :: RunnerError -> Status
runnerErrorStatus = statusFor . runnerErrorCode
  where
    statusFor = \case
        "unknown_agent" -> status404
        "unknown_session" -> status404
        "unknown_token" -> status404
        "unknown_turn" -> status404
        "token_already_completed" -> status409
        "run_in_progress" -> status409
        "no_active_run" -> status409
        "not_accepting_messages" -> status409
        "conflict" -> status409
        "unknown_params" -> status422
        "forbidden_params" -> status403
        "invalid_params" -> status422
        "params_required" -> status422
        "template_params_required" -> status422
        "unknown_template_params" -> status422
        "template_failed" -> status422
        "tool_name_clash" -> status422
        "mailbox_full" -> status429
        "narrowing_lost" -> status409
        "narrowing_not_allowed" -> status403
        "unknown_tools" -> status422
        "invalid_narrow" -> status422
        "archived" -> status409
        "continue_refused" -> status422
        "sandbox_failed" -> status503
        "sandbox_elsewhere" -> status409
        "sandbox_recover_refused" -> status409
        "no_sandbox" -> status404
        "agent_without_sandbox" -> status422
        "source_without_sandbox" -> status409
        "source_sandbox_gone" -> status409
        "sandbox_mismatch" -> status422
        "sandbox_not_running" -> status409
        "sandbox_file_not_found" -> status404
        "sandbox_file_wrong_kind" -> status400
        "sandbox_file_denied" -> status403
        "sandbox_file_too_large" -> status413
        "budget_not_configured" -> status409
        "budget_not_accepted" -> status422
        "budget_address_refused" -> status403
        "invalid_budget" -> status422
        "budget_fixed" -> status409
        "budget_key_required" -> status409
        "model_address_mismatch" -> status409
        "unknown_mail" -> status404
        _ -> status500

{- | On an existing session a missing required parameter is a conflict with
its state (its values lapsed, e.g. after a restart), not a malformed request:
@409 params_required@, where creation keeps @422@.
-}
orThrowLapsed :: IO (Either RunnerError a) -> IO a
orThrowLapsed action =
    action >>= \case
        Left e@(MissingRequiredParams _) ->
            throwIO (ApiError status409 (runnerErrorCode e) (runnerErrorMessage e))
        Left e -> throwIO (fromRunnerError e)
        Right a -> pure a

orThrow :: IO (Either RunnerError a) -> IO a
orThrow action = action >>= either (throwIO . fromRunnerError) pure

badRequest :: Text -> IO a
badRequest = throwIO . ApiError status400 "bad_request"

-------------------------------------------------------------------------------
-- Routing
-------------------------------------------------------------------------------

application :: ServerEnv -> Application
application env req respond = do
    let corsHdrs = corsHeadersFor env req
        respond' rsp = respond (addHeaders corsHdrs rsp)
    result <- try (route env req)
    case result of
        Right (Now rsp) -> respond' rsp
        -- what fails once the answer has begun cuts it short
        Right (Streaming go) -> go (either (respond' . errorResponse) respond')
        Left (e :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | Just apiError <- fromException e -> respond' (errorResponse apiError)
            | otherwise -> respond' $ errorResponse $ ApiError status500 "internal_error" (Text.pack (displayException e))

{- | An answer, or one that holds something (a process, a place among few) for
as long as it is sent: that is given back when the client goes away too. It
calls its argument once, with the response or with the refusal.
-}
data Answer
    = Now Response
    | Streaming ((Either ApiError Response -> IO ResponseReceived) -> IO ResponseReceived)

{- | The endpoints a client can reach before it has a token describe
the server itself (and its icon); everything else needs one, when tokens are in use.
@OPTIONS@ (a CORS preflight) is answered on any path, before both auth and
'checkOrigin': see 'preflightResponse'.
-}
route :: ServerEnv -> Request -> IO Answer
route env req = case (requestMethod req, path) of
    ("OPTIONS", _) -> Now <$> preflightResponse env req
    ("GET", ["healthz"]) -> Now <$> healthz env
    ("GET", ["openapi.json"]) -> pure $ Now $ json status200 env.envDocument
    ("GET", []) | env.envUI -> pure (Now uiResponse)
    ("GET", ["favicon.ico"]) -> pure (Now faviconResponse)
    ("GET", ["favicon.png"]) -> pure (Now faviconResponse)
    _ -> do
        checkOrigin env req
        identify env req path >>= \case
            AsOwner caller -> case (requestMethod req, path) of
                ("GET", ["v1", "sessions", sid, "trace"]) -> Streaming . traceH env caller <$> ownSession env caller sid
                ("GET", ["v1", "sessions", sid, "sandbox", "export"]) -> Streaming . sandboxExportH env req <$> ownSession env caller sid
                _ -> Now <$> routeAuthenticated env req caller path
            AsSession sid -> Now <$> routeSessionToken env req sid path
  where
    path = filter (not . Text.null) (pathInfo req)

{- | The project icon, at @\/favicon.ico@ and @\/favicon.png@. Public, like
@\/healthz@: a browser asks for it on any page it shows (the chat page,
@\/openapi.json@), without a token.
-}
faviconResponse :: Response
faviconResponse =
    responseLBS
        status200
        [(hContentType, "image/png"), ("Cache-Control", "public, max-age=86400")]
        (LByteString.fromStrict faviconPng)

uiResponse :: Response
uiResponse =
    responseLBS
        status200
        [(hContentType, "text/html; charset=utf-8")]
        (LByteString.fromStrict (Text.encodeUtf8 uiPage))

{- | What a session token holder may do (@todos/tool-partial-application.md@
§5.1), on the one session the token is bound to: read it and its events,
post a message and cancel a run. Never parameters (on messages either),
listing, continuations, agents, mail, forking or deleting. 'identify' only
accepts the token on its own session's paths, so any other session is a 401.
-}
routeSessionToken :: ServerEnv -> Request -> SessionId -> [Text] -> IO Response
routeSessionToken env req sid path = case (requestMethod req, path) of
    ("GET", ["v1", "sessions", s]) | ours s -> getH env req sid
    ("GET", ["v1", "sessions", s, "events"]) | ours s -> eventsH env req sid
    ("POST", ["v1", "sessions", s, "messages"]) | ours s -> messagesH env req ParamsForbidden sid
    ("POST", ["v1", "sessions", s, "cancel"]) | ours s -> cancelH env sid
    _ -> throwIO $ ApiError status403 "forbidden" "a session token only reads, messages and cancels its own session"
  where
    SessionId ownUuid = sid
    ours s = UUID.fromText s == Just ownUuid

routeAuthenticated :: ServerEnv -> Request -> Caller -> [Text] -> IO Response
routeAuthenticated env req caller path = case (requestMethod req, path) of
    ("GET", ["v1", "server"]) -> pure (serverH env)
    ("GET", ["v1", "agents"]) -> listAgents env
    ("GET", ["v1", "agents", slug]) -> getAgentH env slug
    ("GET", ["v1", "agents", slug, "tools"]) -> agentToolsH env slug
    ("POST", ["v1", "agents", slug, "model-address"]) -> modelAddressH env req slug
    ("PUT", ["v1", "agents", slug]) -> requireAdmin env caller >>= \by -> putAgentH env req by slug
    ("DELETE", ["v1", "agents", slug]) -> requireAdmin env caller >> deleteAgentH env slug
    ("POST", ["v1", "sessions"]) -> createH env req caller
    ("GET", ["v1", "sessions"]) -> listSessionsH env req caller
    ("GET", ["v1", "sessions", sid]) -> withSession sid (getH env req)
    ("DELETE", ["v1", "sessions", sid]) -> withSession sid (deleteH env req)
    ("POST", ["v1", "sessions", sid, "messages"]) -> withSession sid (messagesH env req ParamsAllowed)
    ("DELETE", ["v1", "sessions", sid, "token"]) -> withSession sid (revokeTokenH env)
    ("PUT", ["v1", "sessions", sid, "name"]) -> withSession sid (renameH env req)
    ("POST", ["v1", "sessions", sid, "resume"]) -> withSession sid (resumeH env req)
    ("POST", ["v1", "sessions", sid, "cancel"]) -> withSession sid (cancelH env)
    ("POST", ["v1", "sessions", sid, "cancel-attached"]) -> withSession sid (cancelAttachedH env)
    ("POST", ["v1", "sessions", sid, "pause"]) -> withSession sid (pauseH env)
    ("GET", ["v1", "sessions", sid, "pending"]) -> withSession sid (pendingH env)
    ("GET", ["v1", "sessions", sid, "tools"]) -> withSession sid (sessionToolsH env)
    ("POST", ["v1", "sessions", sid, "mail"]) -> withSession sid (mailPostH env req caller)
    ("GET", ["v1", "sessions", sid, "mail"]) -> withSession sid (mailListH env req)
    ("DELETE", ["v1", "sessions", sid, "mail"]) -> withSession sid (mailDropH env caller Nothing)
    ("DELETE", ["v1", "sessions", sid, "mail", mail]) -> withSession sid (mailDropH env caller (Just mail))
    ("PUT", ["v1", "sessions", sid, "params"]) -> withSession sid (paramsPutH env req)
    ("PUT", ["v1", "sessions", sid, "budget"]) -> withSession sid (budgetPutH env req)
    ("POST", ["v1", "sessions", sid, "fork"]) -> withSession sid (forkH env req caller)
    ("POST", ["v1", "sessions", sid, "continue"]) -> withSession sid (continueH env req)
    ("POST", ["v1", "sessions", sid, "budget-decision"]) -> withSession sid (budgetDecisionH env req caller)
    ("GET", ["v1", "sessions", sid, "sandbox"]) -> withSession sid (sandboxGetH env)
    ("POST", ["v1", "sessions", sid, "sandbox", "stop"]) -> withSession sid (sandboxStopH env)
    ("POST", ["v1", "sessions", sid, "sandbox", "snapshot"]) -> withSession sid (sandboxSnapshotH env req)
    ("GET", ["v1", "sessions", sid, "sandbox", "recover"]) -> withSession sid (sandboxRecoverPlanH env)
    ("POST", ["v1", "sessions", sid, "sandbox", "recover"]) -> withSession sid (sandboxRecoverH env req)
    ("GET", ["v1", "sessions", sid, "sandbox", "files"]) -> withSession sid (sandboxFilesH env req)
    ("GET", ["v1", "sessions", sid, "sandbox", "file"]) -> withSession sid (sandboxFileH env req)
    ("GET", ["v1", "sessions", sid, "events"]) -> withSession sid (eventsH env req)
    ("GET", ["v1", "events"]) -> allEventsH env req caller
    ("POST", ["v1", "continuations", token]) -> continuationH env req caller token
    ("POST", ["mcp"]) -> mcpH env req caller
    _
        | knownPath path -> throwIO $ ApiError status405 "method_not_allowed" "method not allowed on this path"
        | otherwise -> throwIO $ ApiError status404 "not_found" "no such endpoint"
  where
    withSession :: Text -> (SessionId -> IO Response) -> IO Response
    withSession txt k = ownSession env caller txt >>= k

    knownPath = \case
        [] -> env.envUI
        ["healthz"] -> True
        ["openapi.json"] -> True
        ["v1", "server"] -> True
        ["v1", "agents"] -> True
        ["v1", "agents", _] -> True
        ["v1", "agents", _, "tools"] -> True
        ["v1", "agents", _, "model-address"] -> True
        ["v1", "sessions"] -> True
        ["v1", "sessions", _, "name"] -> True
        ["v1", "sessions", _] -> True
        ["v1", "sessions", _, action] -> action `elem` ["messages", "resume", "cancel", "cancel-attached", "pause", "pending", "mail", "fork", "continue", "budget", "budget-decision", "events", "params", "token", "sandbox", "tools", "trace"]
        ["v1", "sessions", _, "sandbox", action] -> action `elem` ["stop", "snapshot", "recover", "files", "file", "export"]
        ["v1", "sessions", _, "mail", _] -> True
        ["v1", "events"] -> True
        ["v1", "continuations", _] -> True
        ["mcp"] -> True
        _ -> False

-------------------------------------------------------------------------------
-- Authentication
-------------------------------------------------------------------------------

{- | Without authentication, refuse requests that a browser sends from a
page that is not on this machine. This blocks DNS-rebinding attacks, where a
remote page reaches the server through a name that resolves to 127.0.0.1. An
origin named by @--cors-origin@ is allowed too, even without authentication:
the operator opted it in explicitly. Requests without an @Origin@ header
(curl, servers, MCP clients) pass.
-}
checkOrigin :: ServerEnv -> Request -> IO ()
checkOrigin env req = case (env.envAuth, lookup "Origin" (requestHeaders req)) of
    (Nothing, Just origin)
        | isLoopbackOrigin origin -> pure ()
        | Just _ <- matchOrigin env.envCorsOrigins origin -> pure ()
        | otherwise ->
            throwIO $ ApiError status403 "forbidden_origin" "cross-origin requests need authentication (--auth-tokens), or list the origin with --cors-origin"
    _ -> pure ()

-- | @http(s)://localhost@, @127.0.0.1@, or @[::1]@, with any port.
isLoopbackOrigin :: ByteString.ByteString -> Bool
isLoopbackOrigin origin = case Text.breakOn "://" (Text.decodeUtf8Lenient origin) of
    (scheme, rest)
        | scheme `elem` ["http", "https"]
        , Just hostPort <- Text.stripPrefix "://" rest ->
            hostOf hostPort `elem` ["localhost", "127.0.0.1", "[::1]"]
    _ -> False
  where
    hostOf hp
        | "[" `Text.isPrefixOf` hp = Text.takeWhile (/= ']') hp <> "]"
        | otherwise = Text.takeWhile (/= ':') hp

-------------------------------------------------------------------------------
-- CORS
-------------------------------------------------------------------------------

{- | Whether a request's @Origin@ is allowed by @--cors-origin@, and what to
echo back in @Access-Control-Allow-Origin@ if so: the request's own origin,
verbatim, never a literal @"*"@ (so the header is meaningful even when a
browser sends credentials). Matching is exact on scheme and port; the host
is compared case-insensitively. A configured @"*"@ matches any origin.
-}
matchOrigin :: [Text] -> ByteString.ByteString -> Maybe Text
matchOrigin allowed originBytes
    | "*" `elem` allowed = Just originText
    | any ((== normalizeOrigin originText) . normalizeOrigin) allowed = Just originText
    | otherwise = Nothing
  where
    originText = Text.decodeUtf8Lenient originBytes

-- | Lower-cases the scheme and host of an origin; the port is left as-is.
normalizeOrigin :: Text -> Text
normalizeOrigin o = case Text.breakOn "://" o of
    (scheme, rest)
        | Just hostPort <- Text.stripPrefix "://" rest ->
            Text.toLower scheme <> "://" <> Text.toLower hostPort
    _ -> Text.toLower o

{- | @Access-Control-*@ headers to add to every response to a request whose
@Origin@ matches @--cors-origin@: the origin echoed back, @Vary: Origin@ (a
cache must not serve this response to a different origin), and
@Access-Control-Expose-Headers: Location@, which a fetch client needs to
read the @Location@ header @POST \/v1\/sessions@ answers with. Applied in
'application' to every response, success or error, so it also covers the
SSE stream and CORS-refused answers alike.
-}
corsHeadersFor :: ServerEnv -> Request -> [Header]
corsHeadersFor env req = case lookup "Origin" (requestHeaders req) of
    Nothing -> []
    Just origin -> case matchOrigin env.envCorsOrigins origin of
        Nothing -> []
        Just matched ->
            [ ("Access-Control-Allow-Origin", Text.encodeUtf8 matched)
            , ("Vary", "Origin")
            , ("Access-Control-Expose-Headers", "Location")
            ]

addHeaders :: [Header] -> Response -> Response
addHeaders hdrs = mapResponseHeaders (hdrs <>)

{- | A CORS preflight: answered on any path, before authentication and
before 'checkOrigin' rejects a request outright. It still runs the same
origin check 'checkOrigin' would (so a non-loopback, non-listed origin
without authentication gets @403 forbidden_origin@ here too, rather than a
misleading 204 that the real request would then refuse), then answers with
no body and:

* @204@ (no content);
* the 'corsHeadersFor' headers, when the origin matches @--cors-origin@;
* @Access-Control-Allow-Methods@, @Access-Control-Allow-Headers@ (the ones
  every route reads: @Authorization@, @Content-Type@, and @Last-Event-ID@
  for a reconnecting event stream), and @Access-Control-Max-Age@, always.
-}
preflightResponse :: ServerEnv -> Request -> IO Response
preflightResponse env req = do
    checkOrigin env req
    pure $ responseLBS status204 (corsHeadersFor env req <> preflightHeaders) ""

preflightHeaders :: [Header]
preflightHeaders =
    [ ("Access-Control-Allow-Methods", "GET, POST, PUT, DELETE, OPTIONS")
    , ("Access-Control-Allow-Headers", "Authorization, Content-Type, Last-Event-ID")
    , ("Access-Control-Max-Age", "600")
    ]

-- | Who is calling: an owner, or the holder of one session's token.
data Identity = AsOwner Caller | AsSession SessionId

{- | The bearer token of a request. The event stream also accepts it as an
@access_token@ query parameter, because @EventSource@ cannot set headers;
no other endpoint does, and the request log records no query strings.

With tokens in use, a token is an owner's (from the tokens file) or, on a
@\/v1\/sessions\/:id\/...@ path, the session token minted for session @:id@
(its digest is kept with the session, and compared here). Anything else is a
401, the same for an unknown session as for a wrong token.
-}
identify :: ServerEnv -> Request -> [Text] -> IO Identity
identify env req path = case env.envAuth of
    Nothing -> pure (AsOwner (Caller Nothing))
    Just tokens -> case asum [headerToken, queryToken] of
        Nothing -> unauthorized
        Just token -> case authenticate tokens token of
            Just owner -> pure (AsOwner (Caller (Just owner)))
            Nothing -> case path of
                ("v1" : "sessions" : sidText : _) | Just uuid <- UUID.fromText sidText -> do
                    let sid = SessionId uuid
                    stored <- getSession env.envRunner sid
                    case stored >>= (.ssTokenDigest) . (.smSecurity) . snd of
                        Just digest | digest == tokenDigest token -> pure (AsSession sid)
                        _ -> unauthorized
                _ -> unauthorized
  where
    unauthorized = throwIO $ ApiError status401 "unauthorized" "a valid bearer token is required"
    headerToken = lookup hAuthorization (requestHeaders req) >>= bearerToken
    queryToken = case path of
        ["v1", "sessions", _, "events"] -> Text.encodeUtf8 <$> param "access_token" (queryParams req)
        ["v1", "events"] -> Text.encodeUtf8 <$> param "access_token" (queryParams req)
        _ -> Nothing

{- | Refuse access to another owner's session. It answers as if the session
did not exist, so callers cannot probe for other owners' sessions.
-}
authorize :: ServerEnv -> Caller -> SessionId -> IO ()
authorize _ (Caller Nothing) _ = pure ()
authorize env (Caller (Just owner)) sid =
    sessionOwner env.envRunner sid >>= \case
        Just (Just o) | o == owner -> pure ()
        _ -> throwIO $ fromRunnerError (UnknownSession sid)

-- | The session of a path, if the caller may use it ('authorize').
ownSession :: ServerEnv -> Caller -> Text -> IO SessionId
ownSession env caller txt = case UUID.fromText txt of
    Just uuid -> SessionId uuid <$ authorize env caller (SessionId uuid)
    Nothing -> throwIO $ ApiError status404 "unknown_session" ("not a session id: " <> txt)

-------------------------------------------------------------------------------
-- Handlers
-------------------------------------------------------------------------------

healthz :: ServerEnv -> IO Response
healthz env = do
    stats <- runnerStats env.envRunner
    pure $ json status200 $ Aeson.object (["ok" .= True, "service" .= serviceName, "version" .= serverVersion, "live_sessions" .= stats.rsLiveSessions, "active_runs" .= stats.rsActiveRuns] <> ["sandboxes" .= t | Just t <- [stats.rsSandboxes]])

{- | What this server is and can do (@GET \/v1\/server@): 'serverFeatures'.
Behind the key, unlike the version in @\/healthz@, since it says how the
server is set up.
-}
serverH :: ServerEnv -> Response
serverH env = json status200 $ Aeson.object (["service" .= serviceName, "version" .= serverVersion, "features" .= serverFeatures env.envHost] <> ["session_values" .= ruleSummary rules | Just rules <- [env.envHost.hostSessionValues]] <> ["session_budget" .= Aeson.object ["url" .= b.sbsUrl] | Just b <- [env.envHost.hostSessionBudgets]])

-- | The name by which a client knows this server from any other.
serviceName :: Text
serviceName = "agents-server"

{- | Every root agent, as an 'AgentDescriptor' (G6, @todos/os-as-standalone-server.md@
Phase 3a): its description, model, system prompt, tools (name, description,
activation), declared parameters, helpers, and where it comes from. A
parameter's value is never included, only whether the process already
supplies one (@bound@) and whether it can be overridden (@pinned@: false
when the operator locked it down with @--pin@, or when it is process-scope).
-}
listAgents :: ServerEnv -> IO Response
listAgents env = json status200 <$> Runner.listAgents env.envRunner

getAgentH :: ServerEnv -> Text -> IO Response
getAgentH env slug =
    Runner.getAgent env.envRunner slug >>= \case
        Nothing -> throwIO $ fromRunnerError (UnknownAgent slug)
        Just descriptor -> pure $ json status200 descriptor

{- | @POST \/v1\/agents\/:slug\/model-address@: where a session of the agent
with these @template_params@ would call its model, without creating one.
-}
modelAddressH :: ServerEnv -> Request -> Text -> IO Response
modelAddressH env req slug = do
    body <- jsonBodyOrEmpty req
    values <- parseBody body (objectField "template_params")
    json status200 <$> orThrow (modelAddressesFor env.envRunner slug values)

{- | @GET \/v1\/agents\/:slug\/tools@: the agent's tools as a new session
of it would get them, read now ("System.Agents.Host.ToolList").
-}
agentToolsH :: ServerEnv -> Text -> IO Response
agentToolsH env slug =
    agentToolList env.envHost slug >>= \case
        Nothing -> throwIO $ fromRunnerError (UnknownAgent slug)
        Just tools -> pure $ json status200 tools

{- | @GET \/v1\/sessions\/:id\/tools@: the session's tools now, whether or
not it runs ("System.Agents.Host.ToolList").
-}
sessionToolsH :: ServerEnv -> SessionId -> IO Response
sessionToolsH env sid =
    sessionToolList env.envHost env.envRunner sid >>= \case
        Left err -> throwIO $ fromRunnerError err
        Right tools -> pure $ json status200 tools

{- | Store an agent. The body is the @contents@ of an agent file; its slug
is the one in the path. A @files@ object next to the configuration's fields
gives the files of the agent's bash tools, contents by relative path.
-}
putAgentH :: ServerEnv -> Request -> Maybe Text -> Text -> IO Response
putAgentH env req by slug = do
    body <- jsonBody req
    case KeyMap.lookup "slug" body of
        Just (Aeson.String other) | other /= slug -> badRequest ("the body's slug is " <> other <> ", the path's " <> slug)
        _ -> pure ()
    files <- parseBody body (\o -> fromMaybe Map.empty <$> o .:? "files")
    agent <- parseBody (KeyMap.insert "slug" (Aeson.String slug) (KeyMap.delete "files" body)) (Aeson.parseJSON . Aeson.Object)
    putStoredAgentWithFiles env.envHost by agent files >>= \case
        Left err -> throwIO $ fromEditError err
        Right (_, created) ->
            getAgentH env slug >>= \rsp ->
                pure $ if created then mapResponseStatus (const status201) rsp else rsp

deleteAgentH :: ServerEnv -> Text -> IO Response
deleteAgentH env slug =
    deleteStoredAgent env.envHost slug >>= \case
        Left err -> throwIO $ fromEditError err
        Right () -> pure $ json status200 $ Aeson.object ["deleted" .= slug]

fromEditError :: AgentEditError -> ApiError
fromEditError = \case
    EditsUnsupported -> ApiError status403 "agent_edits_disabled" "this server stores no agents"
    AgentDefinedByFile slug -> ApiError status409 "agent_defined_by_file" (slug <> " comes from an agent file and cannot be changed over the API")
    AgentUsesFiles fields -> ApiError status400 "agent_uses_files" ("stored agents cannot use file-based fields: " <> Text.intercalate ", " fields)
    AgentInvalidPaths errs -> ApiError status400 "agent_invalid_paths" (Text.intercalate "; " errs)
    AgentHelperError err@(UnknownHelper _ _) -> ApiError status400 "unknown_helper" (formatHelperError err)
    AgentHelperError err@(HelperCycle _) -> ApiError status400 "helper_cycle" (formatHelperError err)
    AgentInUse slug referrers -> ApiError status409 "agent_in_use" (slug <> " is a helper of " <> Text.intercalate ", " referrers)
    AgentFailedToLoad err -> ApiError status400 "agent_failed_to_load" err
    NoStoredAgent slug -> ApiError status404 "unknown_agent" ("no stored agent named " <> slug)

-- | The caller, if allowed to edit agents.
requireAdmin :: ServerEnv -> Caller -> IO (Maybe Text)
requireAdmin env (Caller owner)
    | null env.envAdmins = throwIO $ ApiError status403 "agent_edits_disabled" "storing agents is disabled (see --admin-owners)"
    | Just o <- owner, o `elem` env.envAdmins = pure owner
    | otherwise = throwIO $ ApiError status403 "forbidden" "only admin owners can store or delete agents"

createH :: ServerEnv -> Request -> Caller -> IO Response
createH env req (Caller owner) = do
    w <- waitParams req
    body <- jsonBody req
    (agent, msg, mode, params, parent, seal, wantToken, tools, rawName, templateParams, narrow, sandboxFrom, rawExpected, rawBudget) <- parseBody body $ \o -> do
        agent <- o .: "agent"
        msg <- optionalMessageFields o
        mode <- runField o
        params <- paramsField o
        parent <- o .:? "parent"
        seal <- fromMaybe False <$> o .:? "seal"
        wantToken <- fromMaybe False <$> o .:? "session_token"
        -- Declared tools for this session only, on top of the agent's own;
        -- each entry is validated like a DeclaredToolbox tool.
        tools <- fromMaybe [] <$> o .:? "tools"
        rawName <- o .:? "name"
        -- Values for the parameters the agent's template reads (see
        -- GET /v1/agents template_parameters), pinned on the session.
        templateParams <- objectField "template_params" o
        -- What the session goes without, and what its agent is told besides.
        narrow <- o .:? "narrow" >>= traverse parseNarrowRequest
        -- The session whose sandbox's files this one's starts with.
        sandboxFrom <- o .:? "sandbox_from"
        rawExpected <- o .:? "expected_model_address"
        rawBudget <- o .:? "budget"
        pure (agent, msg, mode, params, parent, seal, wantToken, tools, rawName, templateParams, narrow, sandboxFrom, rawExpected, rawBudget)
    name <- maybe (pure Nothing) sessionName rawName
    expected <- traverse expectedModelAddress rawExpected
    budget <- traverse askedBudget rawBudget
    when (wantToken && isNothing env.envAuth) $
        badRequest "session_token needs authentication (--auth-tokens): without it every caller already has full access"
    -- The token is shown once, here; only its digest is stored.
    minted <- if wantToken then Just <$> mintSessionToken else pure Nothing
    -- A parent must be one the caller can see (same answer as for an
    -- unknown session otherwise, see 'authorize'). Owner-wise the child
    -- is still the caller's: 'sessionOwner' walks up to the root anyway.
    mapM_ (authorize env (Caller owner)) parent
    -- The same of the session whose files are copied: another owner's is unknown.
    mapM_ (authorize env (Caller owner)) sandboxFrom
    created <- createSessionBringing env.envRunner budget expected sandboxFrom parent owner agent msg mode params (SessionSecurity seal (tokenDigest . Text.encodeUtf8 <$> minted)) tools templateParams narrow
    -- One whose run was refused is there all the same: it is named, and its
    -- id and token are in the error's answer.
    sid <- case created of
        Right meta -> pure meta.smSessionId
        Left (CreatedNotRunning sid _) -> pure sid
        Left err -> throwIO (fromRunnerError err)
    -- Named right after it is stored: a name is no part of its version.
    mapM_ (\n -> orThrow (renameSession env.envRunner sid (Just n))) name
    origin <- if isJust sandboxFrom then sessionSandboxOrigin env.envRunner sid else pure Nothing
    let answer status answered =
            responseLBS
                status
                [(hContentType, jsonType), ("Location", "/v1/sessions/" <> Text.encodeUtf8 (showId sid))]
                (Aeson.encode (withToken minted (withFields answered ["sandbox_from" .= o{orNotice = Nothing} | Just o <- [origin]])))
    case created of
        Left err -> pure (answer (runnerErrorStatus err) (Aeson.toJSON err))
        Right _ -> answer status201 <$> afterRun env w sid
  where
    withToken (Just token) (Aeson.Object o) = Aeson.Object (KeyMap.insert "session_token" (Aeson.String token) o)
    withToken _ v = v

{- | @PUT /v1/sessions/:id/name@ @{"name": "..."}@: name the session, or
clear its name with @null@ or an empty string. See 'sessionName' for what a
name may be. Works while a run is active; @409 archived@ on an archive.
Answers the session's metadata.
-}
renameH :: ServerEnv -> Request -> SessionId -> IO Response
renameH env req sid = do
    body <- jsonBody req
    unless (KeyMap.member "name" body) $ badRequest "the body needs a name (a string, or null to clear it)"
    rawName <- parseBody body (.:? "name")
    name <- maybe (pure Nothing) sessionName rawName
    json status200 <$> orThrow (renameSession env.envRunner sid name)

-- | An address a client expects, read: 422 @invalid_expected_model_address@ when it is none.
expectedModelAddress :: Text -> IO ModelAddress
expectedModelAddress = either (throwIO . ApiError status422 "invalid_expected_model_address") pure . parseExpectedAddress

{- | The budget a request brings, read: 422 @invalid_budget@ when it is none.
No message quotes it, since it holds a key.
-}
askedBudget :: Aeson.Value -> IO BudgetAsk
askedBudget = either (throwIO . ApiError status422 "invalid_budget" . ("budget: " <>)) pure . parseBudgetAsk

-- | Give a stored session the budget (or the new key) a request brings, before what else it asks.
bringAsked :: ServerEnv -> SessionId -> Aeson.Object -> IO ()
bringAsked env sid body = do
    raw <- parseBody body (.:? "budget")
    for_ raw $ \v -> askedBudget v >>= orThrow . bringBudget env.envRunner sid

{- | @PUT /v1/sessions/:id/budget@: a new key for the session's budget, also
during a run, or the budget of a session that has none. Starts no run.
Answers the session's @budget@, which never has the key.
-}
budgetPutH :: ServerEnv -> Request -> SessionId -> IO Response
budgetPutH env req sid = do
    body <- jsonBody req
    asked <- askedBudget (Aeson.Object body)
    meta <- orThrow (bringBudget env.envRunner sid asked)
    budget <- sessionBudgetJSON env.envRunner meta
    pure $ json status200 (Aeson.object ["budget" .= budget])

-- | A session name as given, normalized: 422 @invalid_name@ when refused.
sessionName :: Text -> IO (Maybe Text)
sessionName raw = either (throwIO . ApiError status422 "invalid_name") pure (normalizeSessionName raw)

listSessionsH :: ServerEnv -> Request -> Caller -> IO Response
listSessionsH env req caller@(Caller owner) = do
    let params = queryParams req
    statuses <- traverse (mapM parseStatus . Text.splitOn ",") (param "status" params)
    parent <- traverse (maybe (badRequest "parent must be a session id") (pure . SessionId) . UUID.fromText) (param "parent" params)
    limit <- maybe (pure 50) (parseNumber "limit") (param "limit" params)
    unless (limit >= 1 && limit <= 500) $ badRequest "limit must be between 1 and 500"
    before <- traverse parseTime (param "before" params)
    relation <- traverse (\txt -> maybe (badRequest "relation must be one of: call, detached, archive") pure (parseSessionRelation txt)) (param "relation" params)
    let includeArchived = param "include_archived" params `elem` [Just "true", Just "1"]
    -- Sub-sessions record no owner: list them through their parent.
    mapM_ (authorize env caller) parent
    let query =
            allSessionsQuery
                { sqAgent = param "agent" params
                , sqStatuses = statuses
                , sqParent = parent
                , sqOwner = maybe owner (const Nothing) parent
                , sqUpdatedBefore = before
                , sqLimit = Just limit
                , sqRelation = relation
                , -- Archives (the turns a tail call or a compaction replaced)
                  -- are left out unless asked for.
                  sqHideArchives = not includeArchived
                }
    metas <- listSessions env.envRunner query
    let nextBefore
            | length metas == limit, (m : _) <- reverse metas = Just m.smUpdatedAt
            | otherwise = Nothing
    pure $ json status200 $ Aeson.object ["sessions" .= metas, "next_before" .= nextBefore]
  where
    parseStatus s = maybe (badRequest ("unknown status: " <> s)) pure (parseSessionStatus s)
    parseTime :: Text -> IO UTCTime
    parseTime t = maybe (badRequest "before must be an ISO 8601 time") pure (iso8601ParseM (Text.unpack t))

{- | One session's view. With @?wait=true@ (and optionally @timeout=@),
first wait for its active run to stop (or the timeout, or shutdown), then
answer @202@ if a run is still active, @200@ otherwise: the HTTP form of
'awaitRun', which @System.Agents.Host.Client.Http@ uses for 'AwaitRun'.
Without @wait@, always @200@, as before.
-}
getH :: ServerEnv -> Request -> SessionId -> IO Response
getH env req sid = do
    w <- waitParams req
    if w.wpWait
        then do
            waitForRun env sid w.wpTimeout
            -- A zero timeout only reads whether a run is still active.
            (_, active) <- orThrow $ awaitRun env.envRunner sid 0
            view <- loadView env sid
            pure $ json (if active then status202 else status200) view
        else json status200 <$> loadView env sid

deleteH :: ServerEnv -> Request -> SessionId -> IO Response
deleteH env req sid = do
    dryRun <- boolParam "dry_run" False req
    cancelRunning <- boolParam "cancel_running" False req
    let mode
            | dryRun = DryRun
            | cancelRunning = DeleteCancellingRuns
            | otherwise = DeleteForReal
    plan <- orThrow $ deleteSession env.envRunner sid mode
    pure $ json status200 (Aeson.toJSON plan)

-- | Whether a request may carry @params@: a session token holder never may.
data ParamsPolicy = ParamsAllowed | ParamsForbidden

messagesH :: ServerEnv -> Request -> ParamsPolicy -> SessionId -> IO Response
messagesH env req policy sid = do
    w <- waitParams req
    body <- jsonBody req
    (msg, mode, params) <- parseBody body $ \o -> (,,) <$> messageFields o <*> runField o <*> paramsField o
    -- A session's own tools are fixed when it is created.
    when (KeyMap.member "tools" body) $
        throwIO $
            ApiError status422 "tools_fixed" "a session's tools are declared when it is created (POST /v1/sessions); a message cannot change them"
    case policy of
        ParamsForbidden
            | not (null params) -> throwIO $ ApiError status403 "forbidden_params" "a session token cannot set parameters"
            | KeyMap.member "budget" body -> throwIO $ ApiError status403 "forbidden_budget" "a session token cannot set the session's budget"
        _ -> bringAsked env sid body
    _ <- orThrowLapsed $ postMessage env.envRunner sid msg mode params
    runResponse <$> afterRun env w sid

resumeH :: ServerEnv -> Request -> SessionId -> IO Response
resumeH env req sid = do
    w <- waitParams req
    body <- jsonBodyOrEmpty req
    (mode, params, rawExpected) <- parseBody body $ \o -> do
        mode <-
            o .:? "mode" >>= \case
                Nothing -> pure UntilBlocked
                Just m -> maybe (fail "mode must be \"step\" or \"until_blocked\"") pure (runModeFromText m)
        params <- paramsField o
        (,,) mode params <$> o .:? "expected_model_address"
    expected <- traverse expectedModelAddress rawExpected
    bringAsked env sid body
    _ <- orThrowLapsed $ resumeExpecting env.envRunner expected sid mode params
    runResponse <$> afterRun env w sid

cancelH :: ServerEnv -> SessionId -> IO Response
cancelH env sid = json status200 <$> orThrow (cancelRun env.envRunner sid)

{- | Hard-cancel every tool call currently attached to a session, without
stopping the run itself (unlike 'cancelH', a full teardown). Posts
'Control' mail directly; a cancelled call's result never arrives.
-}
cancelAttachedH :: ServerEnv -> SessionId -> IO Response
cancelAttachedH env sid = json status200 <$> orThrow (cancelAttachedCalls env.envRunner sid)

{- | Pause a session's run: posts 'Pause' 'Control' mail, which the runner
loop reacts to at its next iteration by stopping the run and persisting
'StatusPaused' (attached calls keep running unless the agent's config sets
'pauseCancelsCalls' -- see 'cancelAttachedH' to cancel them explicitly).
Resume with 'resumeH', which drops this mail if no run read it.
-}
pauseH :: ServerEnv -> SessionId -> IO Response
pauseH env sid = json status200 <$> orThrow (pauseSession env.envRunner sid)

{- | Continue a session in a new frame, in place
(@todos/helper-call-modes.md@ §5.6, §6): @{agent?, prompt, params?}@
continues it with another agent (or the same one) from @prompt@;
@{compact: true}@ replaces its conversation by a summary. The turns so far
go to an archive session. An idle session starts a run; a running one
applies the request between two steps. Answers the session's metadata.
-}
continueH :: ServerEnv -> Request -> SessionId -> IO Response
continueH env req sid = do
    body <- jsonBodyOrEmpty req
    request <- parseBody body $ \o ->
        ContinueParams <$> o .:? "agent" <*> o .:? "prompt" <*> paramsField o <*> (fromMaybe False <$> o .:? "compact")
    bringAsked env sid body
    json status200 <$> orThrow (continueSession env.envRunner sid request)

{- | @POST /v1/sessions/:id/budget-decision@ (@todos/buckette-integration.md@
§4.4): the answer to a @budget.refused@ event with @needs_decision@, for a
run the budget paused under @onRefused: ask@. @{"decision": "retry"}@ asks
the budget again (a run starts), @{"decision": "unreserved", "turns": N}@
runs the next N completions unreserved (reporting only, the caller recorded
as the author), @{"decision": "stop"}@ leaves the session paused. Answers
the session's metadata; 409 @budget_not_configured@ on a server without
buckette.
-}
budgetDecisionH :: ServerEnv -> Request -> Caller -> SessionId -> IO Response
budgetDecisionH env req (Caller owner) sid = do
    body <- jsonBodyOrEmpty req
    decision <- parseBody body (Aeson.parseJSON . Aeson.Object . KeyMap.delete "budget")
    bringAsked env sid body
    json status200 <$> orThrow (decideBudget env.envRunner sid owner decision)

{- | @GET /v1/sessions/:id/sandbox@ (@todos/session-sandbox.md@ §10): the
session's sandbox record (without host paths), its snapshots, disk use and
the retention and limits in force. 404 @no_sandbox@ when it has none.
-}
sandboxGetH :: ServerEnv -> SessionId -> IO Response
sandboxGetH env sid =
    orThrow (sessionSandboxStatus env.envRunner sid) >>= \case
        Nothing -> throwIO $ ApiError status404 "no_sandbox" "this session has no sandbox"
        Just v -> pure (json status200 v)

-- | @POST /v1/sessions/:id/sandbox/stop@: the idle step now. Answers as the GET.
sandboxStopH :: ServerEnv -> SessionId -> IO Response
sandboxStopH env sid = json status200 <$> orThrow (stopSessionSandbox env.envRunner sid)

-- | @POST /v1/sessions/:id/sandbox/snapshot@ @{label?}@: a snapshot now (@reason: manual@).
sandboxSnapshotH :: ServerEnv -> Request -> SessionId -> IO Response
sandboxSnapshotH env req sid = do
    body <- jsonBodyOrEmpty req
    label <- parseBody body (.:? "label")
    json status201 <$> orThrow (snapshotSessionSandbox env.envRunner sid label)

{- | @GET /v1/sessions/:id/sandbox/files?path=@: a directory's listing in
the session's running sandbox, @{path, entries: [{name, type, link, size,
mtime}], truncated}@; a relative path (or none) is taken from the
sandbox's workdir and the answer's @path@ is resolved inside it. 409
@sandbox_not_running@ when the instance is not running (it is not started
for this), 404 @no_sandbox@ or @sandbox_file_not_found@, 400
@sandbox_file_wrong_kind@ for a file.
-}
sandboxFilesH :: ServerEnv -> Request -> SessionId -> IO Response
sandboxFilesH env req sid = do
    let path = maybe "" Text.unpack (param "path" (queryParams req))
    json status200 <$> orThrow (listSandboxFiles env.envRunner sid path)

{- | @GET /v1/sessions/:id/sandbox/file?path=[&download=1]@: one file's
bytes, with a @Content-Type@ from its extension (or @text/plain@ for
UTF-8 text). The content is the sandbox's, so it is never given this
origin's authority: @Content-Security-Policy: sandbox@ (opened directly, an
HTML or SVG file runs no script and gets an opaque origin),
@X-Content-Type-Options: nosniff@, and a @Content-Disposition@
(@attachment@ with @download@, @inline@ otherwise). 413
@sandbox_file_too_large@ past @--session-sandbox-file-max-mb@; the rest as
@/sandbox/files@.
-}
sandboxFileH :: ServerEnv -> Request -> SessionId -> IO Response
sandboxFileH env req sid = do
    path <- maybe (badRequest "path is required") (pure . Text.unpack) (param "path" (queryParams req))
    download <- boolParam "download" False req
    fc <- orThrow (readSandboxFileOf env.envRunner sid path)
    pure $
        responseLBS
            status200
            [ (hContentType, Text.encodeUtf8 fc.fcContentType)
            , ("Content-Disposition", contentDisposition download fc.fcName)
            , ("X-Content-Type-Options", "nosniff")
            , ("Content-Security-Policy", "sandbox; default-src 'none'; img-src data: blob:; style-src 'unsafe-inline'")
            , ("Cache-Control", "no-store")
            ]
            (LByteString.fromStrict fc.fcBytes)

{- | @attachment@ or @inline@, with the name twice: an ASCII fallback
(quotes, backslashes, controls and non-ASCII replaced) and the exact one
as RFC 5987 @filename*@.
-}
contentDisposition :: Bool -> Text -> ByteString.ByteString
contentDisposition download name =
    (if download then "attachment" else "inline")
        <> "; filename=\""
        <> Text.encodeUtf8 (Text.map safe (if Text.null name then "file" else name))
        <> "\"; filename*=UTF-8''"
        <> urlEncode True (Text.encodeUtf8 name)
  where
    safe c
        | c < ' ' || c > '~' || c == '"' || c == '\\' = '_'
        | otherwise = c

{- | @GET /v1/sessions/:id/sandbox/export[?snapshot=]@: a snapshot of the
session's sandbox as an archive for @podman load@, only with
@--session-sandbox-export@ ("System.Agents.SessionSandbox.Export"). Its exact
length is not known before its end. An answer cut short is an error in
HTTP/1.1, which sends it in chunks; in HTTP/1.0 and in Warp's HTTP/2 it would
look complete, so these are refused.
-}
sandboxExportH :: ServerEnv -> Request -> SessionId -> (Either ApiError Response -> IO ResponseReceived) -> IO ResponseReceived
sandboxExportH env req sid respond = case env.envHost.hostSandbox of
    Just mgr
        | isJust mgr.smConfig.scExport && httpVersion req /= http11 ->
            respond (Left (ApiError status505 "http_1_1_required" "this download needs HTTP/1.1, where one that was cut short can't be taken for complete"))
        | otherwise ->
            withSnapshotExport mgr sid (param "snapshot" (queryParams req)) (respond . Right . answer) >>= either (respond . Left . refused) pure
    Nothing -> respond (Left (refused ExportOff))
  where
    refused why = ApiError (status why) (exportCode why) (exportText why)
    status = \case
        ExportOff -> status403
        ExportNoSandbox -> status404
        ExportNoSnapshot -> status404
        ExportUnknown -> status404
        ExportShared _ -> status409
        ExportUnsaved _ -> status409
        ExportElsewhere _ -> status409
        ExportTooLarge _ _ -> status413
        ExportBusy _ -> status429
        ExportGone _ -> status410
        ExportFailed _ -> status503
    answer :: SnapshotExport -> Response
    answer ex =
        responseStream
            status200
            [ (hContentType, "application/x-tar")
            , ("Content-Disposition", contentDisposition True (showId sid <> "-" <> ex.seSnapshot.snapId <> ".tar"))
            , ("X-Content-Type-Options", "nosniff")
            , ("Cache-Control", "no-store")
            , ("X-Sandbox-Snapshot", Text.encodeUtf8 ex.seSnapshot.snapId)
            , ("X-Sandbox-Snapshot-Created-At", Text.encodeUtf8 (Text.pack (iso8601Show ex.seSnapshot.snapCreatedAt)))
            , ("X-Sandbox-Snapshot-Bytes", Text.encodeUtf8 (Text.pack (show ex.seBytes)))
            , ("X-Sandbox-Image", Text.encodeUtf8 ex.seImage)
            ]
            $ \write flush ->
                let loop = do
                        chunk <- orShutdown env ex.seNext
                        unless (ByteString.null chunk) $ sending (write (byteString chunk)) >> loop
                 in loop >> sending flush

{- | @GET /v1/sessions/:id/trace@: the session with its archives and its
helpers, at any depth, in one document ("AgentsServer.Trace").
-}
traceH :: ServerEnv -> Caller -> SessionId -> (Either ApiError Response -> IO ResponseReceived) -> IO ResponseReceived
traceH env caller sid respond = bracket enter leave $ \entered ->
    if not entered
        then respond (Left (ApiError status429 "trace_busy" "the server is writing as many traces as it does at once; try again later"))
        else
            try planned >>= \case
                Left err -> respond (Left err)
                Right plan ->
                    respond $ Right $ responseStream status200 [(hContentType, jsonType), ("Cache-Control", "no-store")] $ \write flush -> do
                        writeTrace env.envHost env.envRunner traceLimits serverVersion view visible plan (\c -> orShutdown env (pure ()) >> sending (write (byteString c)))
                        sending flush
  where
    enter = atomically $ do
        n <- readTVar env.envTraces
        if n >= maxTraces then pure False else True <$ writeTVar env.envTraces (n + 1)
    leave entered = when entered $ atomically $ modifyTVar' env.envTraces (subtract 1)
    planned = do
        (_, meta) <- loadSession env sid
        planTrace env.envHost env.envRunner traceLimits meta >>= \case
            Right plan -> pure plan
            Left why -> throwIO $ ApiError status413 "trace_too_large" $ tooLarge why <> ". Read the sessions one by one: GET /v1/sessions/:id, and ?parent= with include_archived=true"
    tooLarge = \case
        TraceSessions n -> "there are more than " <> Text.pack (show n) <> " sessions in this trace"
        TraceBytes n most -> "the sessions of this trace take " <> Text.pack (show n) <> " bytes, over the limit of " <> Text.pack (show most)
    view s = fmap (\(sess, meta) -> (sess, sessionView sess meta)) <$> getSession env.envRunner s
    visible s = do
        stored <- env.envHost.hostBackend.sbSize s
        if isNothing stored then pure False else either (\(_ :: ApiError) -> False) (const True) <$> try (authorize env caller s)

-- | Traces written at once: each holds one session in memory.
maxTraces :: Int
maxTraces = 4

{- | Send a piece of a long answer. A client that takes nothing for a minute is
taken for gone.
-}
sending :: IO () -> IO ()
sending io = timeout 60_000_000 io >>= maybe (throwIO (ExportBroken "the client takes nothing any more")) pure

-- | Wait for the next piece of a long answer, unless the server stops.
orShutdown :: ServerEnv -> IO a -> IO a
orShutdown env io = race (atomically (readTVar env.envShutdown >>= check)) io >>= either (const (throwIO (ExportBroken "the server stops"))) pure

{- | @GET /v1/sessions/:id/sandbox/recover@ (@todos/session-sandbox.md@ §8):
what recovering a stuck sandbox would do, before choosing: the session's
status, the sandbox's state and last error, the last good snapshot, and
what @keep@ and @discard@ each keep and lose. Changes nothing.
-}
sandboxRecoverPlanH :: ServerEnv -> SessionId -> IO Response
sandboxRecoverPlanH env sid = json status200 <$> orThrow (sandboxRecoveryPlan env.envRunner sid)

{- | @POST /v1/sessions/:id/sandbox/recover@ @{choice: "keep"|"discard",
resume?: bool, mode?}@: recover the sandbox as chosen and start it again;
with @resume@, resume the session after (with @mode@, as a resume). 409
@run_in_progress@ while a run uses the sandbox, 409
@sandbox_recover_refused@ when the choice cannot be made (@keep@ with no
instance left), 503 @sandbox_failed@ when the backend fails (a failed
@keep@ snapshot leaves the instance as it was). No snapshot is ever
deleted.
-}
sandboxRecoverH :: ServerEnv -> Request -> SessionId -> IO Response
sandboxRecoverH env req sid = do
    body <- jsonBodyOrEmpty req
    (choice, resumeMode) <- parseBody body $ \o -> do
        c <- o .: "choice"
        choice <- maybe (fail "choice must be \"keep\" or \"discard\"") pure (Sandbox.parseRecoverChoice c)
        again <- fromMaybe False <$> o .:? "resume"
        mode <-
            o .:? "mode" >>= \case
                Nothing -> pure UntilBlocked
                Just m -> maybe (fail "mode must be \"step\" or \"until_blocked\"") pure (runModeFromText m)
        pure (choice, if again then Just mode else Nothing)
    json status200 <$> orThrow (recoverSessionSandbox env.envRunner sid choice resumeMode)

{- | Fork a session (G6): @{at_turn?, agent?, params?}@. @params@ are new
values overlaid on the source's non-secret ones (§5.2), validated like any
request's. @at_turn@ is a 0-based
turn index, newest first (as the TUI's own turn navigation counts them);
absent, the whole session is copied. @agent@ rebinds the fork to another
agent (also covers "continue with another agent" in a copy: a fork with no
@at_turn@, or @at_turn: 0@, and an @agent@). Starts no run.
-}
forkH :: ServerEnv -> Request -> Caller -> SessionId -> IO Response
forkH env req (Caller owner) sid = do
    body <- jsonBodyOrEmpty req
    (atTurn, agentSlug, params) <- parseBody body $ \o -> (,,) <$> o .:? "at_turn" <*> o .:? "agent" <*> paramsField o
    budget <- parseBody body (.:? "budget") >>= traverse askedBudget
    meta <- orThrow $ forkSessionBringing env.envRunner budget owner sid atTurn agentSlug params
    let newSid = meta.smSessionId
    view <- loadView env newSid
    pure $
        responseLBS
            status201
            [(hContentType, jsonType), ("Location", "/v1/sessions/" <> Text.encodeUtf8 (showId newSid))]
            (Aeson.encode view)

{- | @PUT /v1/sessions/:id/params@: @{params}@ sets session-scope values
without starting a run (§5.1), e.g. to rotate a credential or to re-supply
secrets after a restart. Answers the session view.
-}
paramsPutH :: ServerEnv -> Request -> SessionId -> IO Response
paramsPutH env req sid = do
    body <- jsonBody req
    params <- parseBody body $ \o -> do
        _ <- o .: "params" :: Aeson.Parser Aeson.Value
        paramsField o
    _ <- orThrow $ setSessionParams env.envRunner sid params
    json status200 <$> loadView env sid

{- | @DELETE /v1/sessions/:id/token@ (owner only, as every route reaching
'routeAuthenticated'): revoke the session's token. Works also during a run.
-}
revokeTokenH :: ServerEnv -> SessionId -> IO Response
revokeTokenH env sid = do
    _ <- orThrow $ updateSessionSecurity env.envRunner sid (\sec -> sec{ssTokenDigest = Nothing})
    json status200 <$> loadView env sid

pendingH :: ServerEnv -> SessionId -> IO Response
pendingH env sid = do
    (sess, _) <- loadSession env sid
    pure $ json status200 $ Aeson.object ["calls" .= pendingDeferredCalls sess]

{- | Generic mail to a session (G6): @{body, priority?}@, where @body@ is any
tagged 'MailBody' JSON. The sender is this caller's own owner (or none when
authentication is off), mirroring how 'createH' attributes a new session
rather than trusting a claim in the body. Answers the mailbox's 'Receipt'.
-}
mailPostH :: ServerEnv -> Request -> Caller -> SessionId -> IO Response
mailPostH env req (Caller owner) sid = do
    body <- jsonBody req
    (mailBody, priority) <- parseBody body $ \o -> do
        raw <- o .: "body"
        mailBody <- Aeson.parseJSON raw
        priority <-
            o .:? "priority" >>= \case
                Nothing -> pure Normal
                Just ("normal" :: Text) -> pure Normal
                Just "interrupt" -> pure Interrupt
                Just other -> fail ("priority must be \"normal\" or \"interrupt\": " <> Text.unpack other)
        pure (mailBody, priority)
    receipt <- orThrow $ sendMail env.envRunner sid owner priority mailBody
    pure $ json status202 receipt

-- | This session's mail, oldest first (G6); @?unread=true@ for only what
-- has not yet been folded into a turn.
mailListH :: ServerEnv -> Request -> SessionId -> IO Response
mailListH env req sid = do
    unreadOnly <- boolParam "unread" False req
    unread <- orThrow $ listMail env.envRunner sid True
    mail <- if unreadOnly then pure unread else orThrow (listMail env.envRunner sid False)
    let (normal, interrupts) = laneCounts unread
        lane n limit = Aeson.object ["unread" .= n, "limit" .= limit]
    pure $
        json status200 $
            Aeson.object
                [ "mail" .= mail
                , "unread" .= length unread
                , "lanes" .= Aeson.object ["normal" .= lane normal mailboxMaxUnread, "interrupt" .= lane interrupts mailboxMaxInterrupts]
                ]

{- | Drop pending mail unread (@DELETE .../mail@: all of it; @DELETE
.../mail/:mail@: one envelope), on the session's owner's request. Each
dropped envelope emits @mail.dropped@, naming this caller as who dropped
it. Answers @{dropped: [Envelope]}@; 404 @unknown_mail@ for an id that is
not pending.
-}
mailDropH :: ServerEnv -> Caller -> Maybe Text -> SessionId -> IO Response
mailDropH env (Caller owner) target sid = do
    mid <- case target of
        Nothing -> pure Nothing
        Just t -> case UUID.fromText t of
            Just uuid -> pure (Just (MessageId uuid))
            Nothing -> throwIO $ ApiError status404 "unknown_mail" ("not a mail id: " <> t)
    dropped <- orThrow $ dropMail env.envRunner sid owner mid
    pure $ json status200 $ Aeson.object ["dropped" .= dropped]

continuationH :: ServerEnv -> Request -> Caller -> Text -> IO Response
continuationH env req caller tokenText = do
    token <- case UUID.fromText tokenText of
        Just uuid -> pure (ContinuationToken uuid)
        Nothing -> throwIO $ ApiError status404 "unknown_token" "not a continuation token"
    case caller of
        Caller Nothing -> pure ()
        Caller (Just _) -> do
            let host = env.envHost
            findSessionForToken (Just host.hostContinuations) host.hostBackend token >>= \case
                Nothing -> throwIO $ fromRunnerError (UnknownToken token)
                Just sid -> do
                    owned <- try (authorize env caller sid)
                    either (\(_ :: ApiError) -> throwIO (fromRunnerError (UnknownToken token))) pure owned
    w <- waitParams req
    body <- jsonBody req
    (result, autoResume, params) <- parseBody body $ \o -> do
        result <-
            o .: "result" >>= \case
                Aeson.String txt -> pure (TextResponse txt)
                other -> Aeson.parseJSON other
        autoResume <- fromMaybe True <$> o .:? "resume"
        params <- paramsField o
        pure (result, autoResume, params)
    when (KeyMap.member "budget" body) $ do
        let host = env.envHost
        findSessionForToken (Just host.hostContinuations) host.hostBackend token >>= \case
            Nothing -> throwIO $ fromRunnerError (UnknownToken token)
            Just sid -> bringAsked env sid body
    meta <- orThrow $ completeCall env.envRunner token result autoResume params
    runResponse <$> afterRun env w meta.smSessionId

mcpH :: ServerEnv -> Request -> Caller -> IO Response
mcpH env req (Caller owner) = do
    raw <- readBody req
    agents <- Map.map snd <$> hostAllAgents env.envHost
    let ctx =
            McpContext
                { mcRunner = env.envRunner
                , mcAgents = agents
                , mcOwner = owner
                , mcWait = \sid -> waitForRun env sid 120
                , mcHeaderParams = headerParams req
                }
    (status, answer) <- handleMcp ctx raw
    pure $ case answer of
        Just value -> json status value
        Nothing -> responseLBS status [] ""

{- | Parameter values from this request's @Agents-Param-<name>@ headers
(@todos/tool-partial-application.md@, Phase 5). Every value is a string;
a @tools/call@'s @_meta@ can carry any JSON value and overrides these.
-}
headerParams :: Request -> Map Text Aeson.Value
headerParams req =
    Map.fromList
        [ (pName, Aeson.String (Text.decodeUtf8 value))
        | (name, value) <- requestHeaders req
        , let nameText = Text.decodeUtf8 (CI.original name)
        , Text.toLower (Text.take (Text.length prefix) nameText) == prefix
        , let pName = Text.drop (Text.length prefix) nameText
        , not (Text.null pName)
        ]
  where
    prefix = "agents-param-"

-------------------------------------------------------------------------------
-- Events
-------------------------------------------------------------------------------

data Wake = ShuttingDown | Delivered (Maybe Event) | KeepAlive

{- | Follow one session. Honours @Last-Event-ID@\/@?after=@ (G5): when the
requested sequence number is still in the runner's ring, the missed events
replay before the stream goes live, with no gap or duplicate at the
boundary ('subscribeSTM'). When it is not (or none was given, a plain
fresh connect), a @snapshot@ of the session opens the stream as before.
-}
eventsH :: ServerEnv -> Request -> SessionId -> IO Response
eventsH env req sid = do
    after <- parseAfter req
    -- Subscribe before the snapshot, so no live event falls between the two.
    subscribed <- subscribeSTM env.envRunner (OneSession sid) after
    (_, meta) <- loadSession env sid
    pure $ responseStream status200 (replayHeader after subscribed : headers) $ \write flush -> do
        let send frame = write frame >> flush
        -- Send the status line and headers now: warp holds them back until
        -- the first flush, and a replayed stream may have nothing to say
        -- for a while (see 'allEventsH').
        flush
        case subscribed of
            Right next -> do
                when (after == Nothing) $ send (sseFrame "snapshot" (Aeson.toJSON meta))
                eventLoop env next send
            Left ReplayUnavailable -> do
                send (sseFrame "snapshot" (Aeson.toJSON meta))
                subscribeSTM env.envRunner (OneSession sid) Nothing >>= \case
                    Right next -> eventLoop env next send
                    -- Unreachable: after = Nothing never reports unavailable.
                    Left ReplayUnavailable -> pure ()
  where
    headers = eventStreamHeaders

{- | Every session's events, or one owner's (G5's cross-session feed).
@?scope=all@ needs authentication off, or an admin owner; @?scope=owner@
(the default when a caller has an owner) is that caller's own events. No
single snapshot makes sense across sessions, so a stream that cannot
replay just resumes live, same as a first connection.
-}
allEventsH :: ServerEnv -> Request -> Caller -> IO Response
allEventsH env req caller = do
    scope <- resolveScope env req caller
    after <- parseAfter req
    subscribed <- subscribeSTM env.envRunner scope after
    pure $ responseStream status200 (replayHeader after subscribed : eventStreamHeaders) $ \write flush -> do
        let send frame = write frame >> flush
        -- Send the status line and headers now: warp holds them back until
        -- the first flush, and with no snapshot on this stream a quiet
        -- server would otherwise leave a client waiting for them (and for
        -- the @Agents-Replay@ header) until the first event or keepalive.
        flush
        case subscribed of
            Right next -> eventLoop env next send
            Left ReplayUnavailable ->
                subscribeSTM env.envRunner scope Nothing >>= \case
                    Right next -> eventLoop env next send
                    Left ReplayUnavailable -> pure ()

-- | Which sessions' events a caller of @GET \/v1\/events@ may see.
resolveScope :: ServerEnv -> Request -> Caller -> IO SubscribeScope
resolveScope env req (Caller owner) = case (param "scope" (queryParams req), owner) of
    (Just "all", Nothing) -> pure AllSessions
    (Just "all", Just o)
        | o `elem` env.envAdmins -> pure AllSessions
        | otherwise -> throwIO $ ApiError status403 "forbidden" "scope=all needs an admin owner (--admin-owners)"
    (Just "owner", o) -> pure (Owner o)
    (Nothing, Just o) -> pure (Owner (Just o))
    (Nothing, Nothing) -> pure AllSessions
    (Just other, _) -> throwIO $ ApiError status400 "bad_request" ("unknown scope: " <> other)

-- | @Last-Event-ID@ (the SSE reconnect header) or @?after=@, whichever is given.
parseAfter :: Request -> IO (Maybe EventSeq)
parseAfter req = case asum [headerVal, param "after" (queryParams req)] of
    Nothing -> pure Nothing
    Just txt -> case readMaybe (Text.unpack txt) of
        Just n -> pure (Just (EventSeq n))
        Nothing -> badRequest "after/Last-Event-ID must be an integer event sequence number"
  where
    headerVal = Text.decodeUtf8 <$> lookup "Last-Event-ID" (requestHeaders req)

{- | @Agents-Replay@, on every event stream: @live@ when no
@Last-Event-ID@\/@after@ was given, @replayed@ when the missed events are
replayed from the runner's ring, @unavailable@ when they are not (too old,
or from another server process). A client learns this from the response
headers alone, without waiting for a first frame: @httpClient@'s initial
subscribe answers 'ReplayUnavailable' on @unavailable@, like the in-process
client does.
-}
replayHeader :: Maybe EventSeq -> Either ReplayUnavailable a -> Header
replayHeader after subscribed = ("Agents-Replay", value)
  where
    value = case (after, subscribed) of
        (Nothing, _) -> "live"
        (Just _, Right _) -> "replayed"
        (Just _, Left ReplayUnavailable) -> "unavailable"

eventStreamHeaders :: [Header]
eventStreamHeaders =
    [ (hContentType, "text/event-stream")
    , (hCacheControl, "no-cache")
    , ("X-Accel-Buffering", "no")
    ]

-- | The shutdown\/keepalive\/deliver loop shared by every event stream.
eventLoop :: ServerEnv -> STM (Maybe Event) -> (Builder -> IO ()) -> IO ()
eventLoop env next send = loop
  where
    loop = do
        timer <- registerDelay env.envKeepAlive
        let wake =
                asum
                    [ ShuttingDown <$ (readTVar env.envShutdown >>= check)
                    , Delivered <$> next
                    , KeepAlive <$ (readTVar timer >>= check)
                    ]
            -- Skip non-matching events without resetting the timer.
            await =
                atomically wake >>= \case
                    Delivered Nothing -> await
                    other -> pure other
        await >>= \case
            ShuttingDown -> pure ()
            KeepAlive -> send ": keepalive\n\n" >> loop
            Delivered (Just event) -> send (eventFrame event) >> loop
            Delivered Nothing -> loop

-- | An 'Event' as an SSE frame: @id@ is the sequence number ('EventSeq'),
-- so a reconnecting client's @Last-Event-ID@ is exactly what to pass back.
eventFrame :: Event -> Builder
eventFrame ev =
    "id: "
        <> byteString (Text.encodeUtf8 (Text.pack (show seqInt)))
        <> "\n"
        <> sseFrame (eventKind ev.evBody) (Aeson.toJSON ev)
  where
    EventSeq seqInt = ev.evSeq

-- | One event; JSON encoding has no raw newlines, so @data@ is one line.
sseFrame :: Text -> Aeson.Value -> Builder
sseFrame kind value =
    "event: " <> byteString (Text.encodeUtf8 kind) <> "\ndata: " <> lazyByteString (Aeson.encode value) <> "\n\n"

-------------------------------------------------------------------------------
-- Waiting and views
-------------------------------------------------------------------------------

data WaitParams = WaitParams
    { wpWait :: Bool
    , wpTimeout :: NominalDiffTime
    }

waitParams :: Request -> IO WaitParams
waitParams req = do
    wait <- boolParam "wait" False req
    seconds <- maybe (pure 120) (parseNumber "timeout") (param "timeout" (queryParams req))
    when (seconds < (0 :: Double)) $ badRequest "timeout must not be negative"
    pure $ WaitParams wait (realToFrac (min 600 seconds))

-- | Wait for the run if asked (or until shutdown), then load the session.
afterRun :: ServerEnv -> WaitParams -> SessionId -> IO Aeson.Value
afterRun env w sid = do
    when w.wpWait $ waitForRun env sid w.wpTimeout
    loadView env sid

-- | Wait for a session's run to stop, the timeout, or shutdown.
waitForRun :: ServerEnv -> SessionId -> NominalDiffTime -> IO ()
waitForRun env sid limit =
    race_
        (atomically (readTVar env.envShutdown >>= check))
        (awaitRun env.envRunner sid limit)

-- | @202@ while a run is going, @200@ once it stopped (or none started).
runResponse :: Aeson.Value -> Response
runResponse view = json status view
  where
    status = case view of
        Aeson.Object o | KeyMap.lookup "status" o == Just (Aeson.toJSON StatusRunning) -> status202
        _ -> status200

loadSession :: ServerEnv -> SessionId -> IO (Session, SessionMeta)
loadSession env sid =
    getSession env.envRunner sid >>= maybe (throwIO (fromRunnerError (UnknownSession sid))) pure

-- | The session's metadata, its turns, and its pending deferred calls.
loadView :: ServerEnv -> SessionId -> IO Aeson.Value
loadView env sid = do
    (sess, meta) <- loadSession env sid
    -- @todos/buckette-integration.md@ §9: the session's budget, with buckette.
    budget <- sessionBudgetJSON env.envRunner meta
    -- Whether the session has the LLM key its agent asks a person for: never the key.
    llmKey <- sessionLlmKey env.envRunner meta
    pure $
        withFields
            (sessionView sess meta)
            ( maybe [] (\b -> ["budget" .= b]) budget
                <> [ "llm_key" .= Aeson.object ["param" .= k.lkParam, "endpoint" .= k.lkEndpoint, "set" .= isSet]
                   | Just (k, isSet) <- [llmKey]
                   ]
            )

-- | A session as its readers see it, without what is not stored with it.
sessionView :: Session -> SessionMeta -> Aeson.Value
sessionView sess meta = withFields (Aeson.toJSON meta) ["session" .= sess, "pending" .= pendingDeferredCalls sess]

withFields :: Aeson.Value -> [Aeson.Pair] -> Aeson.Value
withFields (Aeson.Object o) pairs = Aeson.Object (o <> KeyMap.fromList pairs)
withFields other _ = other

-------------------------------------------------------------------------------
-- Bodies and parameters
-------------------------------------------------------------------------------

-- | Largest accepted body: prompts may carry base64 media.
maxBodyBytes :: Int
maxBodyBytes = 32 * 1024 * 1024

readBody :: Request -> IO LByteString.ByteString
readBody req = go 0 []
  where
    go size acc = do
        chunk <- getRequestBodyChunk req
        if ByteString.null chunk
            then pure (LByteString.fromChunks (reverse acc))
            else do
                let size' = size + ByteString.length chunk
                when (size' > maxBodyBytes) $
                    throwIO $
                        ApiError status413 "payload_too_large" "the request body is larger than 32 MiB"
                go size' (chunk : acc)

jsonBody :: Request -> IO Aeson.Object
jsonBody req = do
    raw <- readBody req
    case Aeson.eitherDecode raw of
        Right (Aeson.Object o) -> pure o
        Right _ -> badRequest "the body must be a JSON object"
        Left _ -> badRequest invalidJson

{- | The parser's own message quotes the body where it stopped reading, which
may be a secret (a password in @params@): it is not repeated.
-}
invalidJson :: Text
invalidJson = "invalid JSON body"

-- | Like 'jsonBody', with an empty body read as @{}@.
jsonBodyOrEmpty :: Request -> IO Aeson.Object
jsonBodyOrEmpty req = do
    raw <- readBody req
    if LByteString.null raw
        then pure mempty
        else case Aeson.eitherDecode raw of
            Right (Aeson.Object o) -> pure o
            Right _ -> badRequest "the body must be a JSON object"
            Left _ -> badRequest invalidJson

parseBody :: Aeson.Object -> (Aeson.Object -> Aeson.Parser a) -> IO a
parseBody o parser = either (badRequest . Text.pack) pure (Aeson.parseEither parser o)

{- | @prompt@, optional @media: [{mime, base64, filename?}]@, and optional
@interrupt: false@ (@todos/session-mailbox.md@ R3a\/R4: only has an effect
against a busy session, where it detaches attached tool calls -- and, with
@interruptCompletions@ on, cancels an in-flight completion -- rather than
waiting behind them).
-}
messageFields :: Aeson.Object -> Aeson.Parser NewMessage
messageFields o = Aeson.parseJSON (Aeson.Object o)

{- | Like 'messageFields', for @POST \/v1\/sessions@ (G2): absent or @null@
@prompt@ means no first message at all (an idle session with no turn),
rather than a parse failure over a missing required field.
-}
optionalMessageFields :: Aeson.Object -> Aeson.Parser (Maybe NewMessage)
optionalMessageFields o =
    o .:? "prompt" >>= \case
        Nothing -> pure Nothing
        Just (_ :: Text) -> Just <$> messageFields o

-- | @run@: @none@, @step@, or @until_blocked@ (the default).
runField :: Aeson.Object -> Aeson.Parser (Maybe RunMode)
runField o =
    o .:? "run" >>= \case
        Nothing -> pure (Just UntilBlocked)
        Just ("none" :: Text) -> pure Nothing
        Just other -> maybe (fail "run must be \"none\", \"step\", or \"until_blocked\"") (pure . Just) (runModeFromText other)

{- | @params@: an object of parameter name to value. A @null@ value clears a
session-scope value rather than setting one
(@todos/tool-partial-application.md@, Phase 4).
-}
paramsField :: Aeson.Object -> Aeson.Parser (Map ParamName Aeson.Value)
paramsField = objectField "params"

-- | A field holding an object of parameter name to value; absent is empty.
objectField :: Text -> Aeson.Object -> Aeson.Parser (Map ParamName Aeson.Value)
objectField name o =
    o .:? Key.fromText name >>= \case
        Nothing -> pure Map.empty
        Just (Aeson.Object obj) -> pure $ Map.fromList [(Key.toText k, v) | (k, v) <- KeyMap.toList obj]
        Just _ -> fail (Text.unpack name <> " must be an object")

param :: Text -> QueryText -> Maybe Text
param name params = case lookup name params of
    Just (Just v) | not (Text.null v) -> Just v
    _ -> Nothing

-- | @?name@ and @?name=true@ mean true; absent means the default.
boolParam :: Text -> Bool -> Request -> IO Bool
boolParam name def req = case lookup name (queryParams req) of
    Nothing -> pure def
    Just Nothing -> pure True
    Just (Just v)
        | v `elem` ["true", "1", ""] -> pure True
        | v `elem` ["false", "0"] -> pure False
        | otherwise -> badRequest (name <> " must be true or false")

parseNumber :: (Read a) => Text -> Text -> IO a
parseNumber name v = maybe (badRequest (name <> " must be a number")) pure (readMaybe (Text.unpack v))

queryParams :: Request -> QueryText
queryParams = queryToQueryText . queryString

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

json :: (Aeson.ToJSON a) => Status -> a -> Response
json status value = responseLBS status [(hContentType, jsonType)] (Aeson.encode value)

jsonType :: ByteString.ByteString
jsonType = "application/json"

showId :: SessionId -> Text
showId (SessionId uuid) = UUID.toText uuid
