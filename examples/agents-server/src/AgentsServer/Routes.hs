{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

{- | The HTTP API as a servant type.

This is the single description of the endpoints: @\/openapi.json@ is derived
from it (see "AgentsServer.OpenApi"), so the published document cannot drift
from the routes.

Two endpoints are deliberately absent from 'DocumentedAPI' and described by
hand instead, because OpenAPI models neither of them well:

* @GET \/v1\/sessions\/:id\/events@ is a @text\/event-stream@ whose frames
  are a sum of six event kinds;
* @POST \/mcp@ is JSON-RPC, whose shape is set by the MCP specification.
-}
module AgentsServer.Routes (
    DocumentedAPI,
    HealthAPI,
    ServerAPI,
    AgentsAPI,
    SessionsAPI,
    ContinuationsAPI,
    WaitParams,
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Servant.API

import AgentsServer.Types
import System.Agents.Session.Base (ContinuationToken, SessionId)

{- | Every endpoint whose shape OpenAPI can express. The order matches the
reference table of @docs\/agents-server.md@.
-}
type DocumentedAPI =
    HealthAPI
        :<|> ServerAPI
        :<|> AgentsAPI
        :<|> SessionsAPI
        :<|> ContinuationsAPI

{- | How far a request waits for the run it starts. Absent @wait@ answers as
soon as the run has started.
-}
type WaitParams rest =
    QueryParam "wait" Bool
        :> QueryParam "timeout" Double
        :> rest

type HealthAPI =
    Summary "Liveness, and how much the server is doing"
        :> Description "The only endpoint that needs no bearer token. `service` and `version` say who answers."
        :> "healthz"
        :> Get '[JSON] HealthBody

type ServerAPI =
    Summary "What this server is, and can do"
        :> Description
            "The same service and version as /healthz, and the names of what this server can do that an \
            \older one could not. A server without this path (404) has none of them."
        :> "v1"
        :> "server"
        :> Get '[JSON] ServerBody

type AgentsAPI =
    "v1"
        :> "agents"
        :> ( Summary "The agents this server can run"
                :> Description "Both agents loaded from files and agents stored in the database."
                :> Get '[JSON] [AgentBody]
                :<|> Capture "slug" Text
                    :> ( Summary "One agent"
                            :> Get '[JSON] AgentBody
                            :<|> Summary "Store or replace an agent"
                                :> Description
                                    "The body is what goes under `contents` in an agent file; the slug \
                                    \comes from the path. Needs an owner named by --admin-owners. An \
                                    \optional `files` object gives the files of the agent's bash tools \
                                    \(contents by path, relative like `toolDirectory`), and \
                                    \`extraAgents` name other stored agents by slug. The other fields \
                                    \that refer to files cannot be used."
                                :> ReqBody '[JSON] RawJson
                                :> Put '[JSON] AgentBody
                            :<|> Summary "Delete a stored agent"
                                :> Delete '[JSON] DeletedBody
                            :<|> Summary "The agent's tools now"
                                :> Description
                                    "Every tool a new session of this agent can call, read at the time of the request: \
                                    \its source, argument schema and flags, and each MCP server's tool list as the \
                                    \server last gave it."
                                :> "tools"
                                :> Get '[JSON] ToolListBody
                            :<|> Summary "Where a session of the agent would call its model"
                                :> Description
                                    "For the given template_params, without creating a session: the address the agent's \
                                    \run would call, and those of its helpers. The values are checked as POST /v1/sessions \
                                    \checks them, with the same errors (404 unknown_agent, 422 template_params_required, \
                                    \unknown_template_params, template_failed). No tool of the agent is started, so what \
                                    \only shows then is not reported. Look for model_address in GET /v1/server first."
                                :> "model-address"
                                :> ReqBody '[JSON] ModelAddressRequest
                                :> Post '[JSON] ModelAddressBody
                       )
           )

type SessionsAPI =
    "v1"
        :> "sessions"
        :> ( Summary "Start a conversation"
                :> Description
                    "Creates a session and, unless `run` is \"none\", starts a run. The answer \
                    \carries a Location header naming the new session. When the run cannot start \
                    \for its sandbox (503 `sandbox_failed`, for example with as many running as the \
                    \server allows), the session exists all the same: the error has its `session_id`."
                :> WaitParams
                    ( ReqBody '[JSON] CreateSessionBody
                        :> PostCreated '[JSON] SessionBody
                    )
                :<|> Summary "List sessions, newest first"
                    :> Description
                        "Only the caller's own sessions when authentication is on. Sub-sessions \
                        \are listed through their parent."
                    :> QueryParam "agent" Text
                    :> QueryParam "status" Text
                    :> QueryParam "parent" SessionId
                    :> QueryParam "relation" Text
                    :> QueryParam "include_archived" Bool
                    :> QueryParam "limit" Int
                    :> QueryParam "before" UTCTime
                    :> Get '[JSON] SessionListBody
                :<|> Capture "id" SessionId
                    :> ( Summary "One session, with its conversation and pending calls"
                            :> Description
                                "With `wait`, first waits (up to `timeout` seconds) for the session's \
                                \active run to stop, then answers 202 if a run is still active, 200 \
                                \otherwise. This is how an attached client's `awaitRun` works."
                            :> WaitParams (Get '[JSON] SessionBody)
                            :<|> Summary "Delete a session and everything below it"
                                :> Description
                                    "Removes the session, its sub-sessions, and their continuation \
                                    \tokens. Refused while a run is active."
                                :> QueryParam "dry_run" Bool
                                :> QueryParam "cancel_running" Bool
                                :> Delete '[JSON] DeletePlanBody
                            :<|> Summary "Send another message"
                                :> "messages"
                                :> WaitParams
                                    ( ReqBody '[JSON] MessageBody
                                        :> Post '[JSON] SessionBody
                                    )
                            :<|> Summary "Step a session that can progress"
                                :> "resume"
                                :> WaitParams
                                    ( ReqBody '[JSON] ResumeBody
                                        :> Post '[JSON] SessionBody
                                    )
                            :<|> Summary "Stop the active run and its background calls"
                                :> "cancel"
                                :> Post '[JSON] SessionMetaBody
                            :<|> Summary "Kill the session's currently-attached tool calls"
                                :> Description
                                    "Cancels every tool call still tracked as running, through the \
                                    \async engine, without stopping the run itself. A cancelled \
                                    \call's result never arrives; contrast with posting a message \
                                    \with `interrupt: true`, which only detaches attached calls \
                                    \and lets them finish."
                                :> "cancel-attached"
                                :> Post '[JSON] SessionMetaBody
                            :<|> Summary "Pause the run"
                                :> Description
                                    "Stops the run at its next iteration and persists `StatusPaused`. \
                                    \Attached calls keep running unless the agent's config sets \
                                    \`pauseCancelsCalls`; cancel them explicitly with `cancel-attached` \
                                    \instead. Resume with `resume`, which is over with every pause \
                                    \requested before it, whether it took effect or not."
                                :> "pause"
                                :> Post '[JSON] SessionMetaBody
                            :<|> Summary "The deferred calls this session waits on"
                                :> "pending"
                                :> Get '[JSON] PendingBody
                            :<|> Summary "The session's tools now"
                                :> Description
                                    "What the session's agent can call at the time of the request: the agent's tools, \
                                    \the ones the session declared, `active` as its activated toolgroups leave them, and \
                                    \arguments its parameters bind hidden again. Works on a session that is not running."
                                :> "tools"
                                :> Get '[JSON] ToolListBody
                            :<|> Summary "Send mail to this session"
                                :> Description
                                    "Generalizes the interrupt on POST .../messages (G6): any MailBody \
                                    \-- a user or agent message, or a control instruction (pause, \
                                    \resume, cancel calls, stop the run) -- from any sender. A stored, \
                                    \not-currently-live session still accepts it (its durable mailbox), \
                                    \and a paused session may wake on it (see the Mail section of \
                                    \documentation/agents-server.md)."
                                :> "mail"
                                :> ReqBody '[JSON] MailPostBody
                                :> Post '[JSON] RawJson
                            :<|> Summary "This session's mail"
                                :> Description
                                    "Every envelope accepted and not dropped, oldest first, or only the unread \
                                    \(pending) ones, with how many are unread against each bound."
                                :> "mail"
                                :> QueryParam "unread" Bool
                                :> Get '[JSON] MailListBody
                            :<|> Summary "Purge this session's pending mail"
                                :> Description
                                    "Drops every unread envelope before the session reads it, e.g. when a \
                                    \full mailbox refuses an interrupt (429 mailbox_full). Each dropped envelope \
                                    \emits a mail.dropped event, on the session's stream and on the sender's \
                                    \when another session sent it. Mail a run is reading at that moment may \
                                    \still be delivered."
                                :> "mail"
                                :> Delete '[JSON] MailDroppedBody
                            :<|> Summary "Cancel one pending mail"
                                :> Description
                                    "Drops one unread envelope, by its id, before the session reads it. 404 \
                                    \unknown_mail when it is not pending (already read, or dropped). Emits \
                                    \mail.dropped like a purge."
                                :> "mail"
                                :> Capture "mail" Text
                                :> Delete '[JSON] MailDroppedBody
                            :<|> Summary "Set parameter values without running"
                                :> Description
                                    "Sets session-scope values, e.g. to rotate a credential or to supply \
                                    \secrets again after a restart. A null value clears one. Starts no run."
                                :> "params"
                                :> ReqBody '[JSON] SetParamsBody
                                :> Put '[JSON] SessionBody
                            :<|> Summary "Give the session's budget a new key, or the session a budget"
                                :> Description
                                    "A new key works also during a run: what waited for it is reported then, once. A \
                                    \session without a budget of its own gets one while it is not running (409 \
                                    \run_in_progress). Starts no run, and does not ask buckette whether the key works: \
                                    \`budget.key` in the answer says held, and refused once buckette refused it. Not \
                                    \for the holder of a session token."
                                :> "budget"
                                :> ReqBody '[JSON] BudgetBody
                                :> Put '[JSON] BudgetAnswerBody
                            :<|> Summary "Revoke the session's token"
                                :> Description "Works also during a run. Answers the session."
                                :> "token"
                                :> Delete '[JSON] SessionBody
                            :<|> Summary "Name or rename the session"
                                :> Description
                                    "Sets the name the UIs show for the session, or clears it with null or an \
                                    \empty string. The name is trimmed; at most 120 characters, no control \
                                    \characters (422 invalid_name); names need not be unique. Works while a run \
                                    \is active and changes neither the version nor updated_at. 409 archived on \
                                    \an archive."
                                :> "name"
                                :> ReqBody '[JSON] RenameBody
                                :> Put '[JSON] SessionMetaBody
                            :<|> Summary "Fork this session"
                                :> Description
                                    "Copies the session, or a prefix of it up to and including one turn, into \
                                    \a fresh session with its own id and forkedFromSessionId set. Starts no \
                                    \run. The answer carries a Location header naming the new session."
                                :> "fork"
                                :> ReqBody '[JSON] ForkBody
                                :> PostCreated '[JSON] SessionBody
                            :<|> Summary "Continue this session in a new frame (tail call, compaction)"
                                :> Description
                                    "Replaces the session's conversation in place and keeps its id. With a prompt \
                                    \(and optionally an agent) the session continues with that agent from that \
                                    \message; with compact set, its conversation is replaced by a summary of it. \
                                    \The turns so far go to an archive session (relation archive, read-only, \
                                    \listed with include_archived), which can be forked. An idle session starts a \
                                    \run; a running one applies the request between two steps. 409 archived on \
                                    \an archive."
                                :> "continue"
                                :> ReqBody '[JSON] ContinueBody
                                :> Post '[JSON] SessionMetaBody
                            :<|> Summary "Decide about a run the budget paused"
                                :> Description
                                    "The answer to a budget.refused event with needs_decision, for a run its agent's \
                                    \budget paused under onRefused ask: retry asks the budget again (a run starts), \
                                    \unreserved runs the next turns completions unreserved (reporting only, the caller \
                                    \recorded as the author), stop leaves the session paused. 409 \
                                    \budget_not_configured on a server without buckette."
                                :> "budget-decision"
                                :> ReqBody '[JSON] BudgetDecisionBody
                                :> Post '[JSON] SessionMetaBody
                       )
           )

type ContinuationsAPI =
    Summary "Complete a deferred tool call"
        :> Description
            "The session resumes on its own unless `resume` is false. The token comes from \
            \a session's `pending` calls, or from a calls.deferred event."
        :> "v1"
        :> "continuations"
        :> Capture "token" ContinuationToken
        :> WaitParams
            ( ReqBody '[JSON] ContinuationBody
                :> Post '[JSON] SessionBody
            )
