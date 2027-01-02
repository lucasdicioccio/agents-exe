{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

{- | The OpenAPI document served at @\/openapi.json@.

It is derived from 'DocumentedAPI', so the paths, parameters and bodies
cannot drift from the routes. What generation cannot know is added here:
the orientation text, the bearer scheme, the error answers every endpoint
shares, and the two endpoints OpenAPI cannot express (the event stream and
the MCP transport).

The point of serving this is that a client which has never heard of
agents-exe can learn the whole protocol from the server itself. agents-exe
agents in particular can consume it directly as an @openApiToolboxes@
@SpecUrl@.
-}
module AgentsServer.OpenApi (
    apiDocument,
    documentedPaths,
) where

import Control.Lens ((%~), (&), (.~), (?~))
import Data.HashMap.Strict.InsOrd.Compat (InsOrdHashMap)
import qualified Data.HashMap.Strict.InsOrd.Compat as InsOrd
import Data.OpenApi
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Servant.OpenApi (toOpenApi)

import AgentsServer.Routes (DocumentedAPI)
import AgentsServer.Types (ErrorBody)

-- | The document, with the server's own base URL when one is known.
apiDocument :: Maybe Text -> OpenApi
apiDocument baseUrl =
    toOpenApi (Proxy @DocumentedAPI)
        & info . title .~ "agents-server"
        & info . version .~ "1"
        & info . description ?~ orientation
        & servers .~ [Server base Nothing mempty | Just base <- [baseUrl]]
        & components . securitySchemes .~ SecurityDefinitions [("bearerAuth", bearerScheme)]
        & components . schemas %~ InsOrd.insert "ErrorBody" (toSchema (Proxy @ErrorBody))
        & security .~ [SecurityRequirement [("bearerAuth", [])]]
        & allOperations . responses . responses %~ (<> sharedErrors)
        & paths %~ InsOrd.union handWritten

{- | What a client needs to know before reading the endpoints: this is the
first thing an unfamiliar agent will read.
-}
orientation :: Text
orientation =
    "Run AI agents over HTTP.\n\n\
    \An **agent** is a named assistant this server can run; `GET /v1/agents` lists them. \
    \A **session** is one conversation with an agent. A **run** steps a session in the \
    \background: it calls the model, runs or defers tool calls, and stops when the agent \
    \answers or when only deferred calls remain.\n\n\
    \To get an answer: `POST /v1/sessions` with an agent slug and a prompt, passing \
    \`?wait=true` to be answered when the run stops. The session's `status` says what \
    \happened: `idle` means the agent answered (read the last turn of `session`), \
    \`waiting_external` means it is blocked on the deferred calls listed in `pending`.\n\n\
    \A **deferred call** is a tool the server will not run itself: your worker computes \
    \the result and posts it to `POST /v1/continuations/{token}` using the \
    \`continuation_token` from `pending`. The session then resumes on its own. Tokens stay \
    \valid across restarts.\n\n\
    \To follow a session as it goes, open the server-sent event stream at \
    \`GET /v1/sessions/{id}/events`.\n\n\
    \When the server is started with bearer tokens, every endpoint but `/healthz` needs an \
    \`Authorization: Bearer <token>` header, and each caller sees only their own sessions."

bearerScheme :: SecurityScheme
bearerScheme =
    SecurityScheme
        (SecuritySchemeHttp (HttpSchemeBearer Nothing))
        (Just "Sent only when the server was started with --auth-tokens; open otherwise.")

-- | The answers every endpoint can give, on top of its own.
sharedErrors :: InsOrdHashMap Int (Referenced Response)
sharedErrors =
    InsOrd.fromList
        [ (400, errorResponse "The body or a query parameter could not be read.")
        , (401, errorResponse "No valid bearer token, when the server requires one.")
        , (403, errorResponse "Refused: a cross-origin request, or an edit the caller may not make.")
        , (404, errorResponse "No such session, token, agent, or path. Also another owner's session.")
        , (409, errorResponse "The session is not in a state that allows this, or another writer won.")
        , (413, errorResponse "The body is larger than 32 MiB.")
        , (500, errorResponse "The server failed.")
        ]

errorResponse :: Text -> Referenced Response
errorResponse d =
    Inline $
        mempty
            & description .~ d
            & content .~ [("application/json", mempty & schema ?~ Ref (Reference "ErrorBody"))]

-------------------------------------------------------------------------------
-- The two endpoints OpenAPI cannot express
-------------------------------------------------------------------------------

-- | Paths added by hand; see the module header for why.
handWritten :: InsOrdHashMap FilePath PathItem
handWritten =
    InsOrd.fromList
        [ ("/v1/sessions/{id}/events", mempty & get ?~ eventsOperation)
        , ("/v1/events", mempty & get ?~ allEventsOperation)
        , ("/mcp", mempty & post ?~ mcpOperation)
        , ("/v1/sessions/{id}/sandbox/files", mempty & get ?~ sandboxFilesOperation)
        , ("/v1/sessions/{id}/sandbox/file", mempty & get ?~ sandboxFileOperation)
        , ("/v1/sessions/{id}/sandbox/export", mempty & get ?~ sandboxExportOperation)
        , ("/v1/sessions/{id}/trace", mempty & get ?~ traceOperation)
        ]

-- | The paths this module documents without generating them.
documentedPaths :: [FilePath]
documentedPaths = InsOrd.keys handWritten

eventsOperation :: Operation
eventsOperation =
    mempty
        & summary ?~ "Follow a session as it runs"
        & description
            ?~ "A server-sent event stream. Each frame carries an `id:` (the event's \
               \sequence number). It opens with a `snapshot` of the session's metadata (unless \
               \a replay from `Last-Event-ID`/`after` is available -- see below), then sends \
               \one event per change: `session.updated` (metadata plus `head_turn`, the newest \
               \turn), `run.started`, `calls.deferred` (the run stopped on these deferred \
               \calls), `run.stopped`, `session.failed` (`message`, `cause` and, for a time \
               \limit, `cause_limit_seconds`, as on the session), and, when the server runs with \
               \--stream-tokens, `text.delta` as the answer is written. A `: keepalive` \
               \comment is sent after 15 seconds of silence. A reconnecting client sends \
               \`Last-Event-ID` (set automatically by `EventSource`) or `?after=<seq>`: when \
               \that sequence number is still in the server's event ring (the last 4096 events \
               \by default), the missed events replay before the stream goes live, with no gap \
               \or duplicate; otherwise the stream falls back to a fresh `snapshot`, as if \
               \reconnecting for the first time."
        & parameters .~ [Inline sessionIdParam, Inline afterParam]
        & responses . responses
            .~ [
                   ( 200
                   , Inline $
                        mempty
                            & description .~ "The stream, until the client disconnects or the server stops."
                            & content .~ [("text/event-stream", mempty)]
                   )
               ]

allEventsOperation :: Operation
allEventsOperation =
    mempty
        & summary ?~ "Follow every session, or one owner's, across the server"
        & description
            ?~ "Like `GET /v1/sessions/{id}/events`, without a `snapshot` (there is no single \
               \session to snapshot) but with the same `Last-Event-ID`/`after` replay, and two \
               \events besides the session ones: `session.created` and `session.deleted`. \
               \`?scope=owner` (the default when the caller has an owner) is that caller's own \
               \sessions; `?scope=all` is every session, and needs authentication off or the \
               \caller to be an admin owner (`--admin-owners`)."
        & parameters .~ [Inline afterParam, Inline scopeParam]
        & responses . responses
            .~ [
                   ( 200
                   , Inline $
                        mempty
                            & description .~ "The stream, until the client disconnects or the server stops."
                            & content .~ [("text/event-stream", mempty)]
                   )
               , (403, errorResponse "`scope=all` without authentication off or an admin owner.")
               ]

mcpOperation :: Operation
mcpOperation =
    mempty
        & summary ?~ "Model Context Protocol, over the Streamable HTTP transport"
        & description
            ?~ "Serves each agent as one MCP tool, `ask_<slug>`, taking a `prompt`. The body \
               \is a JSON-RPC message or a batch; every request is answered with plain JSON, \
               \and notifications answer 202. A call creates a session and waits for its run \
               \(up to 120 seconds); its `_meta.session_id` names the session, which stays \
               \visible through the REST endpoints. Supported protocol versions: 2025-06-18, \
               \2025-03-26, 2024-11-05."
        & requestBody
            ?~ Inline
                ( mempty
                    & description ?~ "A JSON-RPC 2.0 message, or an array of them."
                    & content .~ [("application/json", mempty)]
                )
        & responses . responses
            .~ [ (200, Inline (mempty & description .~ "The JSON-RPC answer." & content .~ [("application/json", mempty)]))
               , (202, Inline (mempty & description .~ "Accepted; the message needed no answer."))
               , (400, errorResponse "The body is not a JSON-RPC message.")
               ]

sandboxFilesOperation :: Operation
sandboxFilesOperation =
    mempty
        & summary ?~ "List a directory of the session's sandbox"
        & description
            ?~ "For a session with a session sandbox (a podman container): the entries of a \
               \directory inside it, read with an exec in the container, never from the host. \
               \The answer is `{path, entries: [{name, type, link, size, mtime}], truncated}`: \
               \`path` is the directory resolved inside the container, `type` is `dir`, `file`, \
               \`link` (dangling) or `other`, `link` says a symbolic link, `mtime` is in seconds \
               \since the epoch; directories come first. At most 5000 entries (`truncated`). The \
               \container is not started for this: a sandbox that is not running answers 409 \
               \`sandbox_not_running`."
        & parameters .~ [Inline sessionIdParam, Inline (pathParam False "The directory, absolute or relative to the sandbox's workdir (the default).")]
        & responses . responses
            .~ [ (200, Inline (mempty & description .~ "The listing." & content .~ [("application/json", mempty)]))
               , (400, errorResponse "`sandbox_file_wrong_kind`: not a directory.")
               , (404, errorResponse "`no_sandbox`, or `sandbox_file_not_found`.")
               , (409, errorResponse "`sandbox_not_running` (the message says the sandbox's state), or `sandbox_elsewhere`.")
               ]

sandboxFileOperation :: Operation
sandboxFileOperation =
    mempty
        & summary ?~ "Read one file of the session's sandbox"
        & description
            ?~ "The file's bytes, with a `Content-Type` from its extension (`text/plain` for other \
               \UTF-8 text, `application/octet-stream` otherwise), `X-Content-Type-Options: nosniff`, \
               \`Content-Security-Policy: sandbox` (an HTML or SVG file opened directly runs no \
               \script) and `Content-Disposition` (`attachment` with `download`, `inline` otherwise). \
               \Files past `--session-sandbox-file-max-mb` (20 MiB by default) answer 413. As for \
               \the listing, the sandbox must be running."
        & parameters
            .~ [ Inline sessionIdParam
               , Inline (pathParam True "The file, absolute or relative to the sandbox's workdir.")
               , Inline
                    ( mempty
                        & name .~ "download"
                        & in_ .~ ParamQuery
                        & description ?~ "Ask for `Content-Disposition: attachment`."
                        & required ?~ False
                        & schema ?~ Inline (mempty & type_ ?~ OpenApiBoolean)
                    )
               ]
        & responses . responses
            .~ [ (200, Inline (mempty & description .~ "The file's bytes." & content .~ [("application/octet-stream", mempty)]))
               , (400, errorResponse "No `path`, or `sandbox_file_wrong_kind`: a directory or not a regular file.")
               , (403, errorResponse "`sandbox_file_denied`: not readable inside the sandbox.")
               , (404, errorResponse "`no_sandbox`, or `sandbox_file_not_found`.")
               , (409, errorResponse "`sandbox_not_running`, or `sandbox_elsewhere`.")
               , (413, errorResponse "`sandbox_file_too_large`.")
               ]

sandboxExportOperation :: Operation
sandboxExportOperation =
    mempty
        & summary ?~ "Download a snapshot of the session's sandbox"
        & description
            ?~ "An image archive that `podman load` takes, for the session's owner only, and only on \
               \a server started with `--session-sandbox-export` (`sandbox_export` in the `features` \
               \of `GET /v1/server`). It holds every file of the container but those of host \
               \directories, secrets that the agent wrote down included. The container is never \
               \touched: while it may have changed since the newest snapshot the answer is 409, \
               \unless `snapshot` names one. `X-Sandbox-Snapshot` is the snapshot's id, \
               \`X-Sandbox-Snapshot-Bytes` its size (the archive is a little larger), \
               \`X-Sandbox-Image` the image's name in the archive. There is no `Content-Length`. A \
               \download that fails halfway ends without the last chunk, which an HTTP client \
               \reports as an error: don't keep what it gave. HTTP/1.1 only."
        & parameters
            .~ [ Inline sessionIdParam
               , Inline
                    ( mempty
                        & name .~ "snapshot"
                        & in_ .~ ParamQuery
                        & description ?~ "The id of one of the session's snapshots; the newest by default."
                        & required ?~ False
                        & schema ?~ Inline (mempty & type_ ?~ OpenApiString)
                    )
               ]
        & responses . responses
            .~ [ (200, Inline (mempty & description .~ "The archive." & content .~ [("application/x-tar", mempty)]))
               , (403, errorResponse "`sandbox_export_disabled`; `forbidden` for a session token.")
               , (404, errorResponse "`unknown_session`, `no_sandbox`, `no_snapshot`, or `unknown_snapshot`: none of this session's.")
               , (409, errorResponse "`sandbox_running` or `snapshot_outdated`: take a snapshot and name it. `sandbox_shared`: another session has the sandbox. `sandbox_elsewhere`: the snapshot is on another host.")
               , (410, errorResponse "`snapshot_gone`: recorded, and no longer on the host.")
               , (413, errorResponse "`sandbox_export_too_large`.")
               , (429, errorResponse "`sandbox_export_busy`: too many downloads at once.")
               , (503, errorResponse "`sandbox_failed`.")
               , (505, errorResponse "`http_1_1_required`.")
               ]

traceOperation :: Operation
traceOperation =
    mempty
        & summary ?~ "A session with its archives and helpers, in one document"
        & description
            ?~ "`{format, format_version, exported_at, server_version, session_id, media, not_included, \
               \sessions, missing, settled, unsettled, complete}`. `sessions` has the session and \
               \everything below it, at any depth, each after the one it comes from: as in \
               \`GET /v1/sessions/{id}`, without `budget` and `llm_key`, and with `depth` (0 for the \
               \session itself); `parent_session_id` and `relation` say how they belong together. \
               \`missing` names the sessions that should be there and aren't, with a `reason` \
               \(`deleted`, `unreadable`, `not_found`, `elsewhere`). `settled` is false when one of \
               \them ran or changed meanwhile (`unsettled`): each is then whole, but they may be of \
               \different moments. `complete` comes last: a document without it was cut short."
        & parameters .~ [Inline sessionIdParam]
        & responses . responses
            .~ [ (200, Inline (mempty & description .~ "The trace." & content .~ [("application/json", mempty)]))
               , (403, errorResponse "`forbidden` for a session token.")
               , (404, errorResponse "`unknown_session`.")
               , (413, errorResponse "`trace_too_large`: more than 2000 sessions, or 256 MiB as stored.")
               , (429, errorResponse "`trace_busy`: too many traces at once.")
               ]

pathParam :: Bool -> Text -> Param
pathParam isRequired what =
    mempty
        & name .~ "path"
        & in_ .~ ParamQuery
        & description ?~ what
        & required ?~ isRequired
        & schema ?~ Inline (mempty & type_ ?~ OpenApiString)

sessionIdParam :: Param
sessionIdParam =
    mempty
        & name .~ "id"
        & in_ .~ ParamPath
        & required ?~ True
        & schema ?~ Inline (mempty & type_ ?~ OpenApiString & format ?~ "uuid")

afterParam :: Param
afterParam =
    mempty
        & name .~ "after"
        & in_ .~ ParamQuery
        & description ?~ "Replay events after this sequence number (an alternative to the `Last-Event-ID` header, which `EventSource` sets on its own)."
        & required ?~ False
        & schema ?~ Inline (mempty & type_ ?~ OpenApiInteger)

scopeParam :: Param
scopeParam =
    mempty
        & name .~ "scope"
        & in_ .~ ParamQuery
        & description ?~ "\"owner\" (the caller's own sessions, the default) or \"all\" (every session; needs authentication off or an admin owner)."
        & required ?~ False
        & schema ?~ Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["owner", "all"])
