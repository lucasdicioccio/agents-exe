# agents-server: agents over HTTP

`agents-server` runs agents as a long-lived HTTP service. Sessions live in a
SQLite database rather than in files, so a web application can start
conversations, follow them live, complete deferred tool calls from its own
workers, and pick sessions up again after a restart.

It uses the same agent files as `agents-exe`, and the same durable-session
machinery as the `session` CLI commands (see
[durable-workflows-howto.md](durable-workflows-howto.md)): an agent can pause on
deferred tool calls, and the server resumes it when the results arrive.

> **Authentication is off by default.** Without `--auth-tokens`, anyone who
> can reach the server can run its agents, with its API keys. It binds to
> `127.0.0.1` by default. See [Authentication](#authentication) before exposing
> it.

---

## Running the server

```bash
cabal build agents-server
cabal run agents-server -- \
    --agent-file ./weather.json \
    --api-keys ./secrets/keys.json \
    --db ./agents-server.db \
    --port 8080
```

| Flag | Default | Meaning |
|---|---|---|
| `--agent-file FILE` | (required) | A root agent file. Repeat it to serve several agents; each is addressed by its `slug`, which must be unique. |
| `--api-keys FILE` | (none) | The API keys file, as for `agents-exe`. Optional: without it the agents call their models without authentication. See [Unauthenticated LLM endpoints](#unauthenticated-llm-endpoints). |
| `--db FILE\|URL` | `agents-server.db` | Where sessions and continuation tokens live: a SQLite file, or a `postgresql://` URL (see [Postgres](#postgres)). Created or migrated on start. |
| `--bind HOST` | `127.0.0.1` | Address to listen on. |
| `--port PORT` | `8080` | Port to listen on. |
| `--live-session-ttl SECONDS` | `900` | How long an idle session keeps its in-memory state (including background tool calls) before it is dropped. It is reloaded from the database on next use. |
| `--shutdown-grace SECONDS` | `10` | How long open requests get to finish on shutdown. |
| `--auth-tokens FILE` | (none) | Bearer tokens and their owners. See [Authentication](#authentication). |
| `--admin-owners OWNER,…` | (none) | Owners allowed to store and delete agents over the API. Needs `--auth-tokens`. See [Storing agents](#storing-agents). |
| `--stream-tokens` | off | Stream LLM answers: the events stream gets `text.delta` events as the text arrives. See [Streaming answers](#streaming-answers). |
| `--no-ui` | off | Do not serve the chat page at `/`. See [Finding your way around](#finding-your-way-around). |
| `--cors-origin ORIGIN` | (none) | Allow this origin to call the server cross-origin (a browser page on another host or port). Repeatable, or `*` for any origin — refused at startup together with `--auth-tokens`. See [Authentication](#authentication). |
| `--socket PATH` | (none) | Also listen on this Unix domain socket, in addition to `--bind`/`--port` (or alone, with `--no-tcp`). A stale file at the path is removed at start; the socket is created with mode `0600`. Requests over it need no bearer token beyond what `--auth-tokens` imposes elsewhere: the socket, and who can reach it on the filesystem, is the trust boundary. A request that carries an `Origin` gets the same [origin check](#authentication) as over TCP. Closed and unlinked on shutdown. |
| `--no-tcp` | off | Listen on `--socket` only: no TCP port is opened, and `--bind`/`--port` are not used. Refused at startup without `--socket`. See [On a Unix socket only](#on-a-unix-socket-only). |
| `--acme-domain DOMAIN` | (none) | Serve HTTPS on `--bind`/`--port`, with a certificate for this domain that the server gets and renews itself. Repeatable. Needs the next three. See [HTTPS with its own certificate](#https-with-its-own-certificate). |
| `--acme-contact EMAIL` | (none) | Contact given to the ACME server for the account. Repeatable. |
| `--acme-directory NAME\|URL` | (none) | The ACME server: `letsencrypt`, `letsencrypt-staging` (untrusted certificates, for trying things out), or the URL of a directory. |
| `--acme-state-dir DIR` | (none) | Where the account key, the private keys and the certificates are kept. Created `0700`; refused when other users can access it. |
| `--acme-challenge tls-alpn-01\|http-01` | `tls-alpn-01` | How the ACME server checks the domains: on port 443, or on port 80. |
| `--acme-http-port PORT` | `80` with `http-01`, else none | Port, on `--bind`, of a plain HTTP listener that answers `http-01` challenges and redirects to HTTPS, and does nothing else. |
| `--acme-public-port PORT` | `443` | Port on which clients reach the HTTPS server, named in the redirects and in `/openapi.json`. |
| `--owner-api-keys OWNER=FILE` | (none) | This owner's sessions call the LLM with the keys in `FILE` instead of the ones in `--api-keys`. Repeatable. Needs `--auth-tokens`. See [API keys per owner](#api-keys-per-owner). |
| `--session-values-listed` | off | What a session gives to an agent's template may only be chosen from a list in the agent's file where it decides an address, an image, a directory, the network, a command or a stored key ([details](#what-a-session-may-type)) |
| `--session-typed-model-urls PATTERN\|any` | none | As `--session-values-listed`, but a session may type a model's address that matches; repeatable |
| `--session-typed-images` | off | As `--session-values-listed`, but a session may type an image within `--session-sandbox-images` |
| `--isolate-tools docker:IMAGE\|process:PATH` | (none) | Run bash and MCP tool calls outside the server process. See [Isolating tool calls](#isolating-tool-calls). |
| `--session-sandbox podman` and `--session-sandbox-*` | (none) | Give each session of an agent that declares `sessionSandbox` its own podman container, and limit these containers. See [Session sandboxes](#session-sandboxes). |
| `--sandbox bwrap\|landlock\|auto` | (none) | How bash tools declaring `runtime.sandbox` are confined. Without it such a tool fails its agent's load. See [Sandboxing bash tools](#sandboxing-bash-tools). |
| `--envdir-root DIR` | (none) | Directory of the envdirs bash tools may declare (`runtime.envdir`). See [Sandboxing bash tools](#sandboxing-bash-tools). |
| `--run-as-mechanism setpriv\|sudo\|runuser` | (none) | How bash tools declaring `runtime.run_as` are run as their user. See [Sandboxing bash tools](#sandboxing-bash-tools). |
| `--backend CAPABILITY=BACKEND` | (none) | Try this backend of a capability first. Repeatable. See [Sandboxing bash tools](#sandboxing-bash-tools). |
| `--set NAME=VALUE`, `--set-json NAME=JSON` | (none) | Set a process-scope parameter value, shared by every session. Repeatable. See [Parameters](#parameters). |
| `--pin NAME=VALUE`, `--pin-json NAME=JSON` | (none) | Like `--set`, but sessions cannot override it. Repeatable. See [Parameters](#parameters). |
| `--buckette-url URL`, `--buckette-key KEY-ID`, `--budget-*`, `--no-budget`, `--agent-class SLUG=CLASS`, `--owner-budget OWNER=BUCKET[:CLASS]` | (none) | Spend from a buckette budget. See [budgets.md](budgets.md). |
| `--session-budget-url URL` | (none) | A session may bring a budget of its own, reported to the buckette at this address. See [A session with its own budget](budgets.md#a-session-with-its-own-budget). |

A helper called `detached` runs next to its caller instead of inside one
tool call: see [Detached helpers](#detached-helpers).

Sub-agents (`prompt_agent_<slug>` calls) run as real sessions of their own:
the child is created, stored in the same database and linked to the calling
session as its parent (`smParent` / `GET /v1/sessions?parent=`), *before*
the parent's tool call returns — a client watching the parent's `parent=`
listing, or subscribing with `scope=owner`/`scope=all`, sees `session.created`
for it right away, and the child's own `session.updated` events (its stream,
not the parent's) show its progress live, the same as any other session.
The parent's tool call waits for the child to stop and returns its final
answer as the tool result, same as before; cancelling the parent's call
cancels the child (`cancelRun`), and the child can also be cancelled,
inspected or subscribed to directly and independently through its own id.
`subcall.started`/`subcall.completed`/`subcall.failed` (below) still appear
on the *parent's* stream for convenience, now carrying the child's real
session id. A call with narrowing (`bindings`/`with`/`as`) still runs
in-tool, inside the parent's own call, with no session of its own — the
older behaviour, kept for that case until it is supported the same way.

### Configuration

`agents-server` itself only ever takes agent files from `--agent-file`: it has
no config file of its own. `agents-exe serve` is the same code (see
[Embedding the runner in your own program](#embedding-the-runner-in-your-own-program))
behind agents-exe's own config loading: it reads `agents-exe.cfg.json` and
resolves agent files the way the TUI and every other `agents-exe` command do
(`agentsFiles`, `agentsDirectories`, the `~/.config/agents-exe/default`
fallback, `--agent-file`, `--agent SLUG` to pick one agent by name), and
shares agents-exe's global `--api-keys`, `--set`/`--pin`/`--set-json`/
`--pin-json` and `--params-file`. Its own flags are the rest of this table
(`--db`, `--bind`, `--port`, `--live-session-ttl`, `--shutdown-grace`,
`--auth-tokens`, `--stream-tokens`, `--admin-owners`, `--no-ui`,
`--cors-origin`, `--socket`, `--no-tcp`, `--acme-*`, `--owner-api-keys`, `--isolate-tools`,
`--session-sandbox` and its options); `--db`
defaults next to the resolved sessions
directory instead of `./agents-server.db`. The bash-tool runtime options
(`--sandbox`, `--envdir-root`, `--run-as-mechanism`, `--backend`) are
agents-exe global options there, given before `serve`
(`agents-exe --sandbox bwrap serve …`):

```bash
agents-exe --agent-file ./weather.json serve --port 8080
# or, from a directory with an agents-exe.cfg.json:
agents-exe serve --port 8080
```

See [cli-commands.md](cli-commands.md#serve) for the full flag list.

### Finding your way around

The server describes itself, so a client that knows only its URL can start
using it:

| Path | What it is |
|---|---|
| `GET /` | A small chat page, for a person at this machine. Served on a loopback bind, with `--no-tcp`, or when `--auth-tokens` is on; `--no-ui` turns it off. |
| `GET /openapi.json` | The whole API as an OpenAPI 3 document, generated from the routes. |
| `GET /healthz` | Who answers, liveness and counters. |
| `GET /favicon.ico`, `GET /favicon.png` | The project's icon (a PNG, embedded in the binary), so browser tabs show it. |

None of these needs a bearer token: they describe the server, not its
sessions or its agents.

The OpenAPI document is the machine-readable reference, and it is generated
from the same servant types that route the requests, so it cannot drift from
the server. An agents-exe agent can use it directly as a toolbox:

```json
"openApiToolboxes": [
  {"tag": "OpenAPIServer", "contents": {"SpecUrl": "http://127.0.0.1:8080/openapi.json"}}
]
```

The chat page is one self-contained HTML document with no build step and no
assets. It starts sessions, follows their event streams, offers a box to
complete deferred tool calls, and attaches files, so it doubles as a worked
example of the API. Its session list follows `GET /v1/events` (see
[Following every session](#following-every-session)), so sessions created,
deleted or changed by any other client (another tab, an attached TUI, a
script) show up without a reload.

**Replies.** An agent's reply is drawn as markdown: headings, lists (nested
too), blockquotes, horizontal rules, pipe tables, fenced code blocks, and
within lines bold, italics, inline code and links. Links open in a new tab,
and only for `http`, `https` and `mailto` targets. The page builds the reply
from DOM nodes and never parses it as HTML, so HTML in a reply shows as text.
Wide code blocks and tables scroll sideways inside their bubble. Text still
streaming in is plain until the turn ends.

**Names.** A session is shown by its name when it has one, else by its
agent: in the sidebar, the header, and the history. Click the title in the
header (or *Rename* next to it) to name the open session in place: Enter or
leaving the field saves, Escape cancels, and an empty name clears it. The page
sends `PUT /v1/sessions/:id/name`, and every page following the session list
updates on the `session.updated` event that follows. See
[Naming a session](#naming-a-session) for the rules.

**Lineage.** A session's children are drawn under it in the sidebar,
indented: the helpers it called, and its [detached helpers](#detached-helpers),
which carry a `detached` badge. Any of them opens like a session of your own;
a message typed into a detached helper is mail to it. The page finds children
with `GET /v1/sessions?parent=<id>` (three levels down), since a helper's
session has no owner and is not in the plain listing of an authenticated
caller.

**History, compact, continue.** A session whose context was replaced (a
[tail call, a continue or a compaction](#tail-calls-and-compaction)) shows a
line at the top of its conversation saying so, with a link to the *earlier
turns*, and a **history (N)** link in the header that lists its N archives,
oldest first. An archive opens read-only: no message box, and a *Fork from
here* button that makes a normal session of it, which is the undo. Two header
buttons act on the open session:

* **Compact** asks for a compaction (`POST /v1/sessions/:id/continue
  {"compact": true}`);
* **Continue with agent** continues it in place with the agent chosen in the
  sidebar, in a fresh context whose first message is the text in the message
  box (`{"agent", "prompt", "params"}`). It asks for confirmation first.

Both are followed live: on `session.continued` the conversation is redrawn
with the line naming the reason and the two agents (`compaction: @lead →
@lead`), and the history count goes up; a `compaction.skipped` is shown with
its reason.

**Mailbox.** A **mail N** button in the header says how much mail the open
session has not read yet (it is hidden when there is none, and marked
*full* when a lane is at its limit). It opens the session's mailbox in place
of the conversation: each pending envelope with its sender, kind, time and a
preview, a **Cancel** button on each, and **Purge all** (after a
confirmation). When a message or an interrupt is refused because the mailbox
is full (`429 mailbox_full`), the page says so and offers **Open mailbox**
and **Purge pending mail**. See [Pending mail: see, cancel,
purge](#pending-mail-see-cancel-purge).

**Tool calls.** Each tool call the agent makes is a collapsed `<details>`
under its reply: the summary names the tool and says how the call went (the
size of its result, `running`, `deferred`, `failed`, or `error`); opened, it
shows the call's arguments and its whole result, JSON indented, in a box that
scrolls rather than cuts. An error is marked in red: a call in state `Failed`,
a result that is only `{"error": ...}` (how the server reports a tool that
failed, such as a bash script exiting non-zero), or an MCP result with
`isError`. Media in a result is named with its type and size, not shown. The
page takes all of this from the session (`GET /v1/sessions/:id`): a call is
in an `LlmTurn`'s `llmToolCalls`, and its result in the next turn, in the
`[call, response]` pairs of a `UserTurn`'s `userToolResponses`, or in the
`trackedToolCalls` of a `PartialUserTurn` while some calls are still out
(matched by the call's `id`). So the same view is drawn live, after a reload,
and for an archive. While the session runs, each turn redraws the
conversation; the calls you opened stay open and, if you had scrolled up, the
page keeps your place.

**Attachments.** *Attach* adds files to the next message, up to 20 MB in
total (the body limit is 32 MiB and base64 adds a third). They are sent as
the `media` field described under
[API reference](#api-reference), and the agent's model must accept them: see
[A refused image or PDF](#a-refused-image-or-pdf).

A PDF is sent as a `file` content part, text is inlined into the message,
and anything else is sent as an image. So images, PDFs and text files
(including CSV, JSON, YAML and Markdown) all work; audio and video depend
on the provider.

### Who answers, and what it can do

`GET /healthz` needs no key. It says `"service": "agents-server"`, so that a
client can tell this server from anything else on the port, and a `version` such
as `0.1.0.0+1f0c9a7be2d4`: the version of the package, and a digest of the
program. Two different programs have different versions; compare them only for
being equal.

`GET /v1/server` needs the key. It adds `features`, what the server can do that
an older one could not:

| Feature | |
|---|---|
| `session_narrowing` | `POST /v1/sessions` takes [`narrow`](#narrowing-a-session). An older server ignores it. |
| `script_client_calls` | A Lua script can call the tools the client runs ([Calls of a script](#calls-of-a-script)). Not on a server with a Postgres database, which refuses such a call. |
| `agent_reload` | `SIGHUP` [reads the agent files again](#reading-the-agent-files-again). It stops an older server. |
| `failure_cause` | A failed session and its `session.failed` event have a [`cause`](#why-a-run-failed-cause). |
| `model_timeout` | An agent file's [`modelTimeoutSeconds`](#how-long-a-model-may-take-modeltimeoutseconds) is followed. An older server ignores it. |
| `sandbox_from` | `POST /v1/sessions` takes [`sandbox_from`](session-sandboxes.md#starting-from-an-earlier-sessions-sandbox): the new session's sandbox starts with a copy of an earlier one's files. An older server ignores it. |
| `session_value_rules` | `input` and `used_for` in `template_parameters`, and the rules for [what a session may type](#what-a-session-may-type). An older server has no such rules: any typed value is accepted. |
| `model_address` | `GET /v1/agents` has [`model_address`](#which-address-an-agent-calls), and `POST /v1/agents/:slug/model-address` gives it for given values. |
| `expected_model_address` | `POST /v1/sessions` and `/resume` take [`expected_model_address`](#only-at-the-address-you-expect). An older server ignores it. |
| `container_budget` | An agent's `budget.report` may have [`container`](budgets.md#the-sessions-container-reportcontainer). An older server doesn't load such an agent. |
| `session_trace` | `GET /v1/sessions/:id/trace` gives [the whole trace of a session](#the-whole-trace-of-a-session). An older server answers `404 not_found`. |
| `sandbox_export` | `GET /v1/sessions/:id/sandbox/export` gives [a snapshot of a session's sandbox](session-sandboxes.md#taking-a-snapshot-elsewhere). Only with `--session-sandbox-export`. |
| `session_budget` | A session may bring [its own budget](budgets.md#a-session-with-its-own-budget). Only with `--session-budget-url`; the answer then also has `session_budget`, `{"url": ...}`. A server without the option refuses the field, an older one ignores it. |

With such rules, the answer also has `session_values`: for each of `model_url`,
`image`, `directory`, `network`, `command` and `key`, `"typed"` when a session
may type one and `"list"` when it may only choose. Without rules it is not there.

A server from before this answers `404`: it has none of them, or can't say
(`script_client_calls` is older than this list). Ignore names you don't know. They
are behind the key as they say how the server is set up.

### An agent for the examples

The examples below use an agent with one tool, `get_weather`, that the
server does not run itself: the agent file declares it by its schema only,
in a `DeclaredToolbox`, and a worker outside the server runs it.

```json
{
  "tag": "OpenAIAgentDescription",
  "contents": {
    "slug": "weather",
    "apiKeyId": "openai",
    "flavor": "OpenAIv1",
    "modelUrl": "https://api.openai.com/v1",
    "modelName": "gpt-4o-mini",
    "announce": "answers weather questions",
    "systemPrompt": ["You answer weather questions. Use get_weather."],
    "builtinToolboxes": [
      {
        "tag": "DeclaredToolbox",
        "contents": {
          "Name": "weather-service",
          "Description": "Tools the weather worker runs",
          "Tools": [
            {
              "name": "get_weather",
              "description": "Current weather for a city",
              "inputSchema": {
                "type": "object",
                "properties": {
                  "city": {"type": "string", "description": "City name"}
                },
                "required": ["city"]
              }
            }
          ]
        }
      }
    ],
    "mcpServers": []
  }
}
```

`agents-exe --agent-file ./weather.json check --tools list` lists
`get_weather` with the agent's other tools.

The server always runs agents in asynchronous mode. Agents run their other
tools in the server process, unless their `toolCallPolicyConfig` defers
them too (`"default": {"tag": "defer", "reason": "…"}` defers every call).

### Declared tools

A `DeclaredToolbox` declares tools by schema only: the server gives them
to the model and never runs them. Its `contents`:

| Field | Meaning |
|---|---|
| `Name` | Names the toolbox. |
| `Description` | What the toolbox is for (optional). |
| `Tools` | The tools, each `{name, description, inputSchema}`, the shape of an MCP `tools/list` entry. |

* `name` is what the model calls the tool by, as given, without a prefix:
  1 to 64 letters, digits, `_` or `-`, distinct within the toolbox.
* `inputSchema` is a JSON Schema with `"type": "object"`. Each entry of
  `properties` reaches the model as written (nested objects, arrays and
  enums included), and `required` names the properties the model must
  send. Without `inputSchema` the tool takes no arguments.

Every call to a declared tool is **deferred**, whatever the agent's
`toolCallPolicyConfig` says: its rules and wrappers do not apply to these
tools, but for the [`givenAddresses`](async-tool-calls.md#only-addresses-the-session-was-given)
check, which refuses a call before it is deferred. The call shows up like any deferred call: the session stops in
`waiting_external`, a `calls.deferred` event carries it, and `pending` lists
it with its `continuation_token`. Its `disposition` is
`{"tag": "defer", "reason": "declared"}`, so a worker can tell declared
tools from calls the policy deferred.

Each pending call has a `tool_call_id`, set when the model made the call
and stored with the session: it stays the same in the `calls.deferred`
event, in `GET /v1/sessions/:id/pending`, in the session view, and across
server restarts. A worker that may run a call twice (it crashed after
running it, but before posting the result) can use it as an idempotency
key. Posting a second result to the same token answers `409
token_already_completed`.

Outside agents-server (`agents-exe run`), nothing can take the call over,
so a call to a declared tool answers the model an error saying so.

### Calls of a script

A Lua script of the agent can call declared tools too, when its toolbox's
`AllowedTools` names them
([Calling the client's tools](tools.md#calling-the-clients-tools)). The
script then waits, and its call is pending like one of the model's own: same
`waiting_external`, same `calls.deferred` event, same
`POST /v1/continuations/:token`. A worker that answers deferred calls answers
these without a change. Each has one field more:

```json
{"tool_call_id": "0f6c…", "continuation_token": "77ab…", "tool": "file_card",
 "disposition": {"tag": "defer", "reason": "declared"},
 "call": {"id": "0f6c…", "type": "function",
          "function": {"name": "file_card", "arguments": "{\"title\":\"Mill\"}"}},
 "script": {"tool_call_id": "5d1e…", "tool": "lua_box_execute", "index": 212}}
```

`script.tool_call_id` is the model's call that runs the script, the same for all
of its calls, and `index` counts them from 1. Calls of the model have no
`script` field.

* A script has one pending call at a time: a loop over 300 items stops the
  session 300 times, without a completion in between. Post each result with
  `resume` (the default), and the script goes on.
* `tool_call_id` and the token are set when the script makes the call, and the
  call is stored before any client can see it. They stay the same in the event,
  in `pending` and after a restart.
* The script stops waiting after `MaxClientWaitSeconds` (default an hour). The
  call then leaves `pending`, the model reads that its outcome is unknown, and
  the session goes on by itself.
* `POST /v1/sessions/:id/cancel` also works while no run is active, when a script
  waits: the script is stopped, its call closed, and the session is stored as
  `ready`. (With only calls of the model pending it answers
  `409 no_active_run`, as before.)
* A session paused while its script waits keeps an answer that comes meanwhile,
  and the script gets it at the resume.
* A result for a call that is closed answers `409 token_already_completed`.
* After a server restart the session still waits for the same call, with the same
  token, now without a time limit. Its answer, or a cancel, leads to a report for
  the model: the script itself was lost and is not run again. When the server went
  down between two calls of the script, the session is `ready`, and `resume` leads
  to the report.
* A fork of a session whose script waits has no pending call of it, and its model
  reads that the script goes on in the original session.
* Each call stores the session again. With a client that answers at once, a loop
  makes roughly ten calls a second on a laptop's disk, and the database grows by
  about 1.4 KB a call: one row that lets a second answer be refused. The session
  itself keeps only the newest 20 or so calls of a running script.
* Sessions in Postgres: the script gets an error instead.

### Tools for one session

`POST /v1/sessions` takes an optional `tools`: a list of tools in the shape
of a `DeclaredToolbox` tool (`{name, description, inputSchema}`, same
rules). They are added to that one session, on top of its agent's tools,
and they behave like declared tools: the model sees them, and every call to
one is deferred with `{"tag": "defer", "reason": "declared"}`. A client can
so give each conversation the tools it may use without storing a new agent
(`PUT /v1/agents`).

```bash
curl -s localhost:8080/v1/sessions -H 'content-type: application/json' -d '{
  "agent": "weather",
  "prompt": "Is ACME up today?",
  "tools": [{"name": "lookup_stock", "description": "Latest price of a stock",
             "inputSchema": {"type": "object",
                             "properties": {"ticker": {"type": "string"}},
                             "required": ["ticker"]}}]
}'
```

* The session view lists them as `tools` (absent when the session has none).
* They are stored with the session: after a restart the server adds them
  again when it rebuilds the session's agent. A fork inherits them.
* A name that the agent's tools already have, or one given twice, answers
  `422 tool_name_clash`, and so does a fork with `agent` whose tools have
  one of the session's names. A tool entry that breaks the declared-tool
  rules (a bad name, a non-object `inputSchema`) answers `400 bad_request`.
* They are fixed when the session is created: a message with `tools`
  answers `422 tools_fixed`.
* If the agent later gains a tool with the same name (its file changed,
  `PUT /v1/agents`), the agent's tool wins and the session's is left out.

### Narrowing a session

Whoever creates a session can take tools away from it, and tell its agent
more, when the agent's file allows it:

```json
{ "sessionNarrowing": true }
```

```bash
curl -s localhost:8080/v1/sessions -H 'content-type: application/json' -d '{
  "agent": "robot",
  "prompt": "Review the open pull request.",
  "narrow": {"instructions": "You only review. Change nothing.",
             "without_tools": ["bash_deploy", "mcp_github_merge"]}
}'
```

Narrowing removes tools and adds text, nothing else: `narrow` with any other
field answers `400 bad_request`. It is set when the session is created and
can't be changed afterwards, not by a message and not by the holder of a
session token.

An agent without the setting answers `403 narrowing_not_allowed`, also for an
empty `narrow: {}`; `null` is no `narrow`. **A server from before this ignores
`narrow`** and runs the session with every tool: look for `session_narrowing`
in [`GET /v1/server`](#who-answers-and-what-it-can-do) first.

**`without_tools`** names tools as the model calls them (see [The tools
now](#the-tools-now)), at most 1000.

* The model is not told of a removed tool. A call it makes all the same is
  refused, and so is one from a Lua script's `tools.call`. The tools that
  describe or activate other tools leave it out.
* It holds for the whole life of the session: after another agent takes over
  (a tail call, `continue`), after a compaction, in a fork, after a restart,
  and on another server of the same database.
* It holds for its helpers and theirs, for a tool of the same name.
* Remove `io_prompt_agent_<slug>` to take a helper away, from the session and from
  its other helpers.
* A name goes for good: a tool that appears later under it is removed as well.
* A name that no tool has answers `422 unknown_tools`, which lists them, since
  it is most likely misspelled. These count as known, as the tool may come
  later:
  - a tool behind an activation (a skill, a tool group);
  - one of the session's own `tools`;
  - `mcp_<server>_…` for a configured MCP server that is down or has not
    listed its tools yet. Such a name can't be checked: compare it yourself.
* A tool from an MCP server that is renamed by its server has another name,
  and is not removed. To be sure, give the agent's file only the tools it
  needs.

**`instructions`** follow the agent's system prompt, which stays whole. At most
32768 bytes of UTF-8 (`422 invalid_narrow`).

* They are part of every request, so a compaction does not lose them.
* They are for the agent they were given for. An agent that takes the session
  over gets them only when its own file says `sessionNarrowing: true`, and
  a helper never does.
* **They are not secret.** They are stored with the session and shown to whoever
  can read it, a session token's holder included, and the model may repeat them.
  Instructions are a request to the model; only `without_tools` is enforced.

The session's view has `narrow: {without_tools, instructions?, agent?}`; the web
UI shows it behind the **narrowed** badge. A helper's session shows the tools
it has removed from its caller. When a stored narrowing can't be read, the
session does not run: `409 narrowing_lost`. A server from before this
refuses a narrowed session in the same way.

### The tools now

`GET /v1/agents/:slug/tools` lists the tools a new session of an agent can
call, and `GET /v1/sessions/:id/tools` those of one session, read at the
time of the request (the session need not be running). The chat page's
**tools** header button shows the same list, for the open session or, on
New chat, for the agent chosen in the sidebar; it reads it again every 5
seconds while it is open.

```bash
curl -s localhost:8080/v1/sessions/$SID/tools | jq '.tools[] | {name, source, active}'
```

```json
{
  "agent": "weather", "session_id": "…", "at": "…", "live": true, "sandbox": null,
  "tools": [
    {"name": "mcp_net_ping", "description": "…", "source": {"kind": "mcp", "name": "net"},
     "parameters": {"type": "object", "properties": {"host": {"type": "string", "description": "…"}}, "required": ["host"]},
     "activation": {"tag": "on-demand", "toolgroup": "net"}, "active": false,
     "isolated": false, "run_as": null, "budgeted": false, "resources": [], "background": false, "deferred": false}
  ],
  "mcp_servers": [
    {"name": "net", "runs": "host", "running": true, "listed": ["mcp_net_ping", "mcp_net_traceroute"],
     "not_registered": ["mcp_net_traceroute"], "no_longer_listed": []}
  ],
  "fingerprint": "…"
}
```

* `tools` has the meta tools (`meta_activate_tool`, …) first, then every
  registered tool. `active` is what the model is given now: `false` for a
  tool of an on-demand toolgroup the session has not activated (for an
  agent: in a new session). A session's list also has its own declared
  tools (source `session`), and hides again an argument that a
  `whenUnbound: "expose"` binding exposes once the session's parameters
  bind it.
* `source.kind` is `bash` (name: the script file), `mcp` (the server),
  `openapi`, `postgrest`, `helper` (the helper's slug), `builtin`, `lua`,
  `skill`, `declared` (the toolbox), `session` or `meta`.
* `isolated`: calls run outside the process (`--isolate-tools`). `run_as`:
  a bash tool's `runtime.run_as`. `budgeted`: the agent has a `budget` and
  buckette is on; `resources` are what the tool declares for its calls.
  `background`: a bash tool's `process.background`. `deferred`: a declared
  tool, always deferred.
* `mcp_servers[].listed` is the server's tool list as it last gave it: it
  follows `notifications/tools/list_changed` (a server that does not
  announce changes is asked every 30 seconds). The agent keeps the tools it
  registered when it was loaded, so a tool added since is in
  `not_registered` (the model cannot call it until the agent is loaded
  again: a restart, or `PUT /v1/agents` for a stored agent), and one the
  server dropped is in `no_longer_listed`. `running`: a host server's
  connection is up; a `sandbox` server's (one per session) is running for
  this session, `null` for an agent.
* `live` (a session): this process holds the session's built agent;
  otherwise the list is what its next run builds.
* `fingerprint` changes when anything but `at` does: poll and compare.

---

## A first conversation

Ask a question and wait for the run to stop:

```bash
curl -s -X POST 'localhost:8080/v1/sessions?wait=true' \
     -d '{"agent": "weather", "prompt": "Weather in Paris?"}'
```

The LLM called `get_weather`, a declared tool, so the session is waiting on
the outside world (turns elided):

```json
{
  "session_id": "4ed40545-d192-4230-aed0-39cd09117123",
  "agent": "weather",
  "parent_session_id": null,
  "owner": null,
  "status": "waiting_external",
  "status_detail": null,
  "version": 5,
  "created_at": "2026-09-19T07:31:55.703930717Z",
  "updated_at": "2026-09-19T07:31:55.713658207Z",
  "session": {"turns": ["…"]},
  "pending": [
    {
      "tool_call_id": "017bb633-3306-4f95-8512-534427a4c030",
      "continuation_token": "0dd070c1-eada-4669-9755-bb75a2783df1",
      "tool": "get_weather",
      "disposition": {"tag": "defer", "reason": "declared"},
      "call": {
        "id": "call_1",
        "type": "function",
        "function": {"name": "get_weather", "arguments": "{\"city\": \"Paris\"}"}
      }
    }
  ]
}
```

A worker computes the result and posts it with the continuation token. The
session resumes on its own; with `wait=true` the answer holds the LLM's
final turn:

```bash
curl -s -X POST 'localhost:8080/v1/continuations/0dd070c1-eada-4669-9755-bb75a2783df1?wait=true' \
     -d '{"result": "sunny, 24°C"}'
# 200, "status": "idle", "pending": []
```

Continue the conversation with another message:

```bash
curl -s -X POST 'localhost:8080/v1/sessions/4ed40545-…/messages?wait=true' \
     -d '{"prompt": "And tomorrow?"}'
```

---

## Sessions and runs

A **session** is one conversation. A **run** steps it in the background: it
calls the LLM, runs or defers tool calls, and stops when the LLM answers,
when only deferred calls remain, or after one step in `step` mode. A session
has at most one run at a time.

Each session has a `status`:

| Status | Meaning | What moves it on |
|---|---|---|
| `ready` | Can progress: a prompt or tool results are waiting for the LLM. | `resume` |
| `running` | A run is active. | Wait for it, or `cancel` it. |
| `waiting_external` | Only deferred calls remain. | Post their results to `/v1/continuations/:token`. |
| `idle` | The LLM answered. | Post a new message. |
| `paused` | Stopped by `pause`. | `resume`, or any mail if the agent's `resumeOnAnyMail` option is set. |
| `failed` | The last run failed; `status_detail` says why, and [`cause`](#why-a-run-failed-cause) as a code. | `resume` retries from the last stored version. A new message is refused until then, with `409 not_accepting_messages`. |

Every stored change increments the session's `version`.

### Why a run failed: `cause`

A session whose last run failed has a `cause` beside its `status_detail`, and so
does the `session.failed` event. `status_detail` is a text for people, and may
change; `cause` is a code of this list, for programs:

| `cause` | The run failed because |
|---|---|
| `llm_connection` | the LLM endpoint could not be reached (connection refused, unresolved, timed out connecting) |
| `llm_timeout` | the LLM endpoint was reached but its answer, or the next piece of it, did not come [in time](#how-long-a-model-may-take-modeltimeoutseconds) |
| `llm_context_overflow` | the LLM endpoint answered with an error status saying the request is too long for the model's context (the provider's message names a context size or length, or too many tokens) |
| `llm_http_status` | the LLM endpoint answered with any other error status |
| `llm_bad_response` | the LLM endpoint answered something that is not a completion |
| `llm_error` | any other failed LLM call |
| `narrowing_lost` | a narrowed helper session lost its narrowing |
| `model_address_mismatch` | the agent would call its model at [another address than the session expects](#only-at-the-address-you-expect) |
| `conflict` | another writer changed the session under the run |
| `tool_error` | a tool failed in a way that ended the run (a hook tool's bad answer, a toolbox that could not start) |
| `budget_refused` | a budget, or a limit of the agent's `runLimits`, refused. This normally doesn't fail the run but pauses the session, which then has this `cause` too |
| `cancelled` | the run was cancelled (a cancelled run normally stops without failing) |
| `other` | none of the above |

When a time limit was reached, `cause_limit_seconds` is that limit: always with
`llm_timeout`, and with `llm_connection` when the connection was not made within
the limit.

```json
{ "status": "failed", "status_detail": "llm.example.com did not answer in time",
  "cause": "llm_timeout", "cause_limit_seconds": 600 }
```

* Both fields are absent otherwise: on a session in another state, and on one
  that failed under a server from before this. They hold no text of the
  provider, no address and no key.
* A session that a budget or a limit of its agent paused is `paused`, not
  `failed`: no `session.failed` comes, `status_detail` starts with `budget_` as
  before, and `cause` is `budget_refused`. A session paused by a person has none.
* They are stored with the session: a restarted server and another server on the
  same database show them. The next run clears them as it starts.
* Codes may be added. Take one you don't know for `other`.
* `GET /v1/server` has `failure_cause` in its `features`.

### A refused image or PDF

When the model's provider refuses the image or the PDF a user has just attached
(a model without vision, one that reads no PDF, a damaged or oversized file),
the session is `failed` and `status_detail` holds the provider's message and the
way on: **`resume`** (`POST /v1/sessions/:id/resume`, the web UI's Resume
button, the terminal UI's pause key). The model is asked once more with the
attachment, in case the refusal was of the moment, and when it is refused again,
without it:

* The model reads `[an image you can't see: image/png, 34 KB; this model did not
  take it]` in its place, for a PDF `[a file you can't see: report.pdf,
  application/pdf, 34 KB; this model did not take it]`.
* The answer's turn says what was left out, in
  `contents.llmResponse.rawResponse.agents_exe_images_left_out`: `{images:
  ["image/png, 34 KB"], files?: ["report.pdf, application/pdf, 34 KB"],
  reason?}`, where `images` is empty when only files were left out, and `reason`
  is the provider's message. The web UI shows it under the answer.
* The stored message keeps the attachment. A fork with another agent, one whose
  model takes it, sends it again.

Then the conversation goes on with new messages. This works after a restart too.
Of a message with images and a PDF, only the kind that is refused is left out.
Text files are part of the message's text, and never left out.
What counts as such a refusal is in
[A model that takes no images](tools.md#a-model-that-takes-no-images).

### Waiting for a run

Endpoints that can start a run (create, messages, resume, continuations)
take two query parameters:

* `wait=true|false` (default `false`). Without waiting, the server answers
  as soon as the run has started. With `wait=true`, it answers when the run
  stops.
* `timeout=SECONDS` (default `120`, at most `600`), used with `wait=true`. When
  it expires, the server answers with the current state (`status: "running"`)
  and the run carries on.

The answer is always the session as it is at that moment, including its
pending deferred calls. Creation answers `201`. The other endpoints answer
`202` while a run is still going and `200` otherwise. A client that
disconnects while waiting does not cancel the run.

How far a run goes is set in the body: `run` on create and messages (`none`,
`step`, or `until_blocked`, the default), `mode` on resume (`step` or
`until_blocked`). With `run: "none"`, the session is stored as `ready` and
nothing runs until `resume`.

With `wait=true`, a run that starts the next one (see below) is not the end of
the wait: the server answers when no run is going any more.

### A message posted during a run

A message posted while the session is `running` is accepted (`202`) as
[mail](#mail), and the run reads it before it asks the model again. While the
model is writing its last answer there is no such moment left. The run then
ends, and **the message starts the next run**, as if it had been posted a moment
later:

* `run.stopped` (`idle`) is followed by `run.started`, and the session is
  `running` again. Several messages are read by one run.
* Its `params` are used for the run it starts. They are not used when the run
  that was going read the message. They are kept in memory by the server that
  took the message: gone after a restart, and when another server on the same
  database starts the run.
* That is for `run: "until_blocked"`. With `"none"` or `"step"` the run that is
  going may still read the message, but if it doesn't, the message starts
  nothing: it stays unread until the next run, which reads it at its start.
* Nothing starts when the run ends in another way: `paused` (also by a budget or
  a limit), `failed`, `waiting_external`, cancelled or stopped, or a run in
  `step` mode. The message stays unread, and the run that goes on with the
  session reads it.
* The run that it starts is an ordinary one, with the session's owner, budget
  and limits. When it fails, the session is `failed` and the message is part of
  the conversation: `resume` asks the model again. It is not started a second
  time.
* When a required parameter or the LLM key is missing, no run starts: the session
  stays `idle`, `status_detail` is `params_required: <names>`, and the message
  stays unread until the next run.

`GET .../mail?unread=true` shows what is not read yet; a message that will start
a run has `"startsRun": true`. Mail of `POST .../mail` never has it.

### Deferred results arriving during a run

A result posted while a run is active is checked and queued, and the run
applies it before its next step. If the result makes the session able to
progress, a run about to stop keeps going instead. Posting with
`"resume": false` stores the result without starting a run; `resume` later.
While a run is active the result is queued for it, and `resume` is ignored:
the run applies it either way.

---

### Naming a session

A session may carry a name, which the UIs show instead of its agent. Give it
at creation (`POST /v1/sessions` `{"agent": "lead", "name": "release
notes"}`), or set, change and clear it later:

```bash
curl -s -X PUT localhost:8080/v1/sessions/$SID/name \
  -H 'Content-Type: application/json' -d '{"name": "release notes"}'
curl -s -X PUT localhost:8080/v1/sessions/$SID/name \
  -H 'Content-Type: application/json' -d '{"name": null}'
```

* The name is trimmed of surrounding white space. An empty (or blank) name,
  or `null`, means unnamed; the metadata then has no `name` field.
* At most 120 characters, and no control characters (line breaks, tabs):
  `422 invalid_name` otherwise.
* Names need not be unique: they are labels, the id is the identity.
* A rename is allowed during a run. It changes neither the session's
  `version` nor its `updated_at`, so it never conflicts with the run writing
  the session and does not move it in a listing. It is announced as a
  `session.updated` event carrying the new metadata.
* It needs the same authorization as other writes to the session: its owner
  (another owner gets `404`), never a session token (`403`). An archive is
  read-only: `409 archived`.
* A fork starts unnamed, and so does an archive; a session keeps its name
  across a tail call, a continue or a compaction.

The TUI's session list shows the name in place of `@agent`, and
`agents-exe session-print` prints it (`**🏷 Name:**`) when the file store's
`meta.<uuid>.json`, or the `agents-server.db` in the session file's
directory, records one.

## Detached helpers

A call to a helper agent (`prompt_agent_<slug>`) has a **call mode**. The
agent file says which modes a helper allows, and the call picks one.

```json
{ "extraAgents": [
    { "slug": "reviewer", "path": "reviewer.json",
      "call-modes": ["return", "detached"] } ] }
```

| key | where | meaning |
|---|---|---|
| `call-modes` | an `extraAgents` reference | A non-empty list among `return`, `detached`, `tail`. The first one is the default. |
| `helperCallModes` | the agent | The same list, for every helper that does not say otherwise (a helper found through `toolDirectory` has no reference). |
| `report` | an `extraAgents` reference | `"final"` (default) or `"none"`: whether the helper, called detached, mails its parent each time one of its runs stops. |
| `maxDetachedHelpers` | the agent | How many live (not deleted) detached helper sessions one session may have. Default 8. |

With nothing set, every helper allows `["return"]` and its tool schema is
exactly what it was. With more than one mode the tool gains an optional
`mode` argument; with exactly one there is nothing to choose and no
argument. `tail` is parsed and refused when called: it comes with tail calls
and compaction (`todos/helper-call-modes.md`, Delivery 2).

The tool's description names the helper and gives its `announce`: write there
what the helper is for, in a sentence, since that is what the caller's model
chooses by. The helper sees only the call's `what`, not the caller's
conversation.

* **`return`**: the helper runs to its final answer, which is the tool
  result. When its run fails, the call fails and the caller's model reads why. The child session has `"relation": "call"`. This is the sub-agent
  call described above, under any `toolCallPolicyConfig` disposition.
* **`detached`**: the helper runs in a session of its own next to the
  caller's. The call returns at once:

  ```json
  { "mode": "detached", "session_id": "9c1e...", "agent": "reviewer",
    "status": "running", "note": "This helper is at work on your request, alongside you. ..." }
  ```

  The child session has `"relation": "detached"`. There are no `subcall.*`
  events for it (they are a started/completed pair around a call that
  returns); it is announced by `session.created`. Its first message is the
  call's `what`, after a header saying whose helper it is and how its
  answers travel.

The mode brings two tools, added by the runtime and not listed in an agent
file. In a tool list they carry the `io_` prefix of every built-in tool, as
`io_prompt_agent_<slug>` does:

* The helper gets **`message_parent`** `{"text", "expects_reply"?,
  "interrupt"?}`: it writes to its direct parent before it is done, for
  instance to ask a question. It is allowed whatever the helper's `mailScope`
  and `interruptScope` say, `interrupt` included. That permission belongs to
  the pair: `send-message` still follows the scopes, so a helper cannot
  write to a grandparent or a sibling this way.
* The parent (any agent with a helper that allows `detached`, or with the
  `spawn-session` capability) gets **`helpers`**:

  | `op` | arguments | result |
  |---|---|---|
  | `list` | | its detached helpers: session id, agent, status, unread reports |
  | `send` | `session`, `text`, `expects_reply`?, `interrupt`? | a receipt and the helper's status; the text is the helper's next message. `interrupt` follows the parent's `interruptScope` (default `children`, so it is allowed) |
  | `status` | `session` | status, turn count, the start of its last answer |
  | `stop` | `session` | cancels the helper's run; the session stays |
  | `wait` | `timeout_seconds`? | waits for mail, such as a helper's answer (the `wait` capability, for agents that do not list it): `{"woken_by": "mail"}` or `{"woken_by": "timeout"}`. The mail follows in the same turn |

**From a Lua script.** A Lua toolbox whose `AllowedTools` lists them can
call `io_prompt_agent_<slug>` (`return` or `detached`), `io_helpers` and
`io_message_parent` with `tools.call`, and they behave as when the model
calls them: a detached helper started from a script is a helper of the
calling session (its reports are that session's mail, `maxDetachedHelpers`
counts it), and `io_helpers` works on that session's helpers. `tail` stays
the model's own. A script's `io_helpers {"op": "wait"}` blocks the script and
is refused when it would outlast the toolbox's `MaxExecutionTimeSeconds`
(see `documentation/tools.md`, Tool Portal).

**Reports.** Each time a detached helper's run stops, the server mails its
parent a `helperReport` (`{tag, sessionId, status, answer}`): the status and,
when the run ended on a final answer, that answer (cut at 16 KiB, with a
line saying how to read the rest), or the detail of a failure. The parent's
model reads it as:

```
[helper "reviewer" (session 9c1e...) stopped: idle]
The migration drops an index that report_daily depends on.
```

So any agent can be used detached without knowing about mail: its final
answer of each run is its message to the parent, and the parent's `helpers
send` is its next user message. A run that stops `paused` or
`waiting_external` is not reported. A parent whose mailbox is full, or a
report past the hop limit, is dropped and logged
(`sessions.helper_report_dropped`): the answer stays in the helper's
session.

**Waking.** Mail from another session, and a helper's report, start a run
(`until_blocked`) on a recipient that is `idle` or `ready` with no run, when
the sender's kind is in the recipient agent's `wakeOn`. The kind uses the
lineage: mail from the recipient's parent is `parent`, mail from one of its
children is `child`, anything else from a session is `peer`. The default
`wakeOn` (`user`, `tool`, `parent`, `child`) therefore wakes a parent on its
helper's mail and a helper on its parent's, and an agent can remove `child`
to be left alone. A burst of mail costs one run: a run folds in everything
unread. A `paused` recipient also needs `resumeOnAnyMail`; one that is
`waiting_external` or `failed` is not woken, and the mail stays queued.
Mail from the system starts no run on a session that has none: the output of a
[service tool](binary-tool.md#when-the-model-reads-a-services-mail), the events
of a `watch-session`, the notices of a background call. `tool` in `wakeOn`
doesn't change that. Such mail waits, and the first request to the model of the
next run has it.
Mail a user posts (`POST .../mail`) wakes a paused session only. A user's
message (`POST .../messages`) starts a run whatever `wakeOn` says, also when it
came too late for the run that was going (see
[A message posted during a run](#a-message-posted-during-a-run)).

**Hops.** `message_parent`, `helpers send` and reports are stamped with one
more than the highest hop count among the agent mail folded into the
sender's turns since its last message from a user (0 when there is none).
With the mailbox's limit of 16 hops, a parent and a helper that keep
answering each other stop after about eight rounds unless a user speaks.

**Lifetime.**

| event | a `call` child | a `detached` child |
|---|---|---|
| the parent's call is interrupted or times out | cancelled | (there is no call) |
| the parent's run ends | | keeps running; its report wakes the parent |
| the parent's run is cancelled | cancelled through the call | keeps running; stop it with `helpers stop`, `POST .../cancel`, or a delete |
| the parent is deleted | deleted with it | deleted with it; refused while it runs unless `cancel_running=true` |
| it is deleted while its parent runs | refused | allowed |
| the server restarts | recovered | recovered; see below |

**Narrowing across restarts.** What a call narrows (`bindings`, `with`,
`as`) is stored with the child session when it is not secret, so a server
that rebuilds the child's agent, after a restart or an eviction, narrows it
the same way. A secret binding or `with` value is never stored. A child that
had one and lost it with the process does not run again: it is marked
`failed` with the detail `narrowing_lost` (requests on it answer `409
narrowing_lost`), and a detached helper's parent gets a report saying so.
This holds for `call` children too, which used to resume un-narrowed.

The `spawn-session` capability takes the same path as a detached call: the
helper is looked up among the caller's own helpers, at any depth, then
among the server's agents; it gets the header, it reports, and it counts in
`maxDetachedHelpers`. A session a client creates under a parent (`POST
/v1/sessions` with `parent`) is `detached` too, with no header and no
report.

`GET /v1/sessions` takes `relation=call|detached|archive` next to `parent=`,
and every session with a parent shows its `relation` (a session stored
before the column existed reads as `call`). Archives (see [Tail calls and
compaction](#tail-calls-and-compaction)) are left out unless
`include_archived=true` or `relation=archive` is given.

## Tail calls and compaction

A helper whose reference allows the `tail` call mode can be **tail-called**:
the call ends the caller's conversation, and the session continues with the
helper in a fresh context. **Compaction** is the same operation with the
agent calling itself and a summary as the prompt. Both keep the session's
id, so whoever waits on it, mails it or owns it notices nothing but the new
agent; the turns that are replaced go to an **archive**.

```json
{ "slug": "lead",
  "extraAgents": [
    { "slug": "writer", "path": "writer.json", "call-modes": ["tail"] } ] }
```

With `tail` as the only mode, `prompt_agent_writer` has no `mode` argument
and can only be tail-called; with several modes the call picks with `"mode":
"tail"`.

### What a tail call does

`prompt_agent_writer {"what": "write the report from these findings: ..."}`
records `{"mode": "tail", "continued_as": "writer", "request": "..."}` as its
result, and before the next completion:

1. the turns so far are stored as an archive session;
2. the session's turns become one user message: a generated header, then
   `what`, then any mail that had not been answered yet;
3. the session is rebound to the called agent (its system prompt, its tools,
   the call's `bindings` and `with`);
4. the same run goes on: no `run.stopped`, no `run.started`, only a
   `session.continued` event.

```
[continued from session 7c1e... (agent "lead", 42 turns). The earlier
conversation is not in your context. Live helper sessions: 9c1e...
(reviewer, running).]

write the report from these findings: ...
```

The called agent's final answer is the session's answer. A client that was
waiting (`?wait=true`, `awaitRun`) gets it; if the session is itself a helper
called for its answer, its caller gets it as the tool result. A later
message goes to the called agent: the session does not go back to the first
one.

| | carried over? |
|---|---|
| the conversation | no: archived |
| the call's `what` | yes: the new first message |
| session id, owner, parent, seal, session token | yes |
| unread mail, and mail read with the call's result | yes |
| detached helpers | yes: they keep their parent, their reports reach the called agent, the header lists them |
| session parameters | the values whose names the called agent declares (secret ones included); the call's `with` on top |
| the session's own tools | yes; a name clash with the called agent's tools refuses the call |
| running background tool calls | no, see below |

Restrictions, each answered with an error as the call's result and nothing
else done:

* a tail call must be the only tool call of its turn;
* no tool call may still be running in the background, unless the call passes
  `"abandon_calls": true`, which cancels them;
* the target must be known to the session's agent, and its tools must not
  clash with the session's own.

### The archive

An archive is a stored session with relation `archive`, the live session as
its parent, and the turns as they were. The live session's `continuedFrom`
names its newest archive, and each archive names the one before it, which
gives the whole history in order.

* It is **read-only**: a message, mail, a resume or a continue on it answers
  `409 archived`.
* It is **hidden from default listings**: `GET /v1/sessions` leaves archives
  out unless `include_archived=true` (or `relation=archive`) is given.
* It is **deleted with its session**.
* **Forking it is the undo**: `POST /v1/sessions/<archive>/fork` gives a
  normal session with the old turns and the old agent, at the place in the
  lineage the session had.

### Continuing from a client

```sh
curl -s -X POST localhost:8080/v1/sessions/$SID/continue \
  -H 'content-type: application/json' \
  -d '{"agent": "writer", "prompt": "Write the report from the findings so far."}'
```

`POST /v1/sessions/:id/continue {"agent"?, "prompt", "params"?}` is the same
operation asked by a client: "continue with another agent" in place, where a
fork with `agent` does it in a copy. `agent` is one of the server's agents or
a helper of the session's agent; absent, the session keeps its agent and
only gets a fresh context. An idle session starts a run at once; a running
one applies the request between two steps (and refuses it, with a
`compaction.skipped` event, when tool calls are still running in the
background).

### Compaction

Compaction replaces the conversation by a summary of it. Three triggers:

1. **The model.** With the System Toolbox capability `compact`, the agent
   calls `compact {"summary": "..."}` when it decides to: it writes what it
   needs to keep, and its conversation is replaced by it. The restrictions of
   a tail call apply.
2. **The runner, on a threshold.**

   ```json
   { "compaction": { "trigger": { "contextBytes": 400000 },
                     "summarizer": "self",
                     "instructions": "Keep decisions, open tasks, file paths." } }
   ```

   Before an LLM completion, when nothing runs in the background and the
   session's measured bytes are at or over `contextBytes`, the runner obtains
   a summary and continues the session from it. `summarizer` is `"self"` (the
   default: one completion of the agent, with no tools, over the rendered
   conversation and the instructions) or the slug of one of the agent's
   helpers, which is called for its answer. The last user message, when it is
   still unanswered, is kept verbatim after the summary.
3. **The user.** `POST /v1/sessions/:id/continue {"compact": true}`, or the
   TUI's compact key: the same as 2, on demand, with or without a
   `compaction` option on the agent.

A summary that fails or comes back empty cancels the compaction: the run goes
on in the frame it had, a `compaction.skipped` event says why, and the
threshold is tried again once the session has grown by a tenth.

The measure is `sessionTotalBytes`, an estimate of what the next request
holds: the system prompt and the tool catalogue, once, plus every message,
tool result and answer of the session. Messages count whether they were posted
over HTTP, sent as mail or typed in the TUI, by the UTF-8 bytes of their text;
their attachments do not count. The system prompt and plain-text tool results
are counted at four bytes per character, so with ASCII text they weigh more
than they do in the request.

### How long a model may take: `modelTimeoutSeconds`

An agent's `modelTimeoutSeconds` is how long its model may leave a request
without an answer, from 1 to 86400 (a day):

```json
{ "modelTimeoutSeconds": 1800 }
```

What is measured depends on whether the answer is streamed. It is on a server with
`--stream-tokens`, and nowhere else:

| | With the setting | Without it |
|---|---|---|
| Not streamed | The whole answer has to be there within the limit | The answer has to begin (its HTTP headers) within 10 minutes. What follows has no limit |
| Streamed | The first piece has to be there within the limit. After it, the limit is on each silence between two pieces | The same: 10 minutes to begin, then no limit |

- The time counts from before the connection is made, and includes sending the
  request.
- A stream that stops halfway is cut after that many seconds of silence. One
  that is slow but alive is never cut, however long it takes in all. Anything
  the server sends counts as a sign of life, a comment that keeps the
  connection open too. To stop such an answer, cancel the run.
- Many servers send the headers of a stream at once and then think. Without the
  setting such a server can stay silent for good: set `600` for 10 minutes that
  hold there too.
- **The limit is for one request.** A run makes many. After an answer that says
  the provider is overloaded the request is made again, after a wait that
  doesn't count, and has the whole limit again. So has the one made again
  without an image the model refused. A request that reached its limit is not
  made again.
- **When it is reached**, the run fails with the
  [`cause`](#why-a-run-failed-cause) `llm_timeout`, the connection is closed, and
  what a budget held for the run is given back. What was streamed until then is
  not kept. `resume` asks again. The provider may still charge for the answer.
- `cancel` takes effect at once while a request waits, and `pause` at the end of
  the step, as without the setting.
- **Each agent has its own.** A helper doesn't inherit its caller's: it may call
  another model. Without the setting in its own file it has the 10 minutes. The
  time a helper takes doesn't count for its caller's model. After a tail call,
  the limit is the next agent's. The summary of a compaction is a request of
  the agent or of the helper that writes it, and has that one's limit; when it
  is reached, the compaction is skipped.
- It holds wherever the agent runs: on the server, in the terminal UI, with
  `run`, and with a [key a person types](#a-key-each-person-types). Requests of
  tools (OpenAPI, PostgREST, MCP, Lua) keep their own limits.
- Another value is refused when the agent is loaded. An older server ignores the
  setting: look for `model_timeout` in the `features` of `GET /v1/server`.

### One tool result's size: `toolResultMaxBytes`

Compaction runs before a completion, on the session as a whole; it can't help
when a single tool result is bigger than what the model has room for. An
agent's `toolResultMaxBytes` caps the text of each tool result that a request
to the LLM carries:

```json
{ "toolResultMaxBytes": 32768 }
```

A result whose text is longer than that many UTF-8 bytes is sent as its first
and last halves of the budget, cut on character boundaries, with a line in
between saying how many bytes were left out of how many and suggesting a
narrower command. The tail is kept because that is where a build or a test
run puts its errors.

- **Default: on, 32768 bytes** (about 8k tokens; an eighth of a 64k-token
  context). `0` turns the cap off; a negative value is refused at load.
- **The session keeps the whole result.** The cut is made each time a request
  is built, not when the result is stored: the UI, `session print`, the
  archive and a later change of the cap all see the full output, and a
  session that stored an oversized result before the cap existed resumes
  once it is set (or with the default).
- It applies to the text of every tool message of the request, earlier turns
  included: a text or JSON response, a media response or part that goes as
  text (a text attachment, mostly-text bytes). An image or a PDF goes as it
  is. The text parts of a mixed response share the budget (each gets its
  share, at least 1 KiB).
- `sessionTotalBytes` still counts the whole results (an image for at most
  6000 bytes), so the compaction
  threshold sees more bytes than the model does and triggers a little early,
  not late.

### Events

`session.continued` carries `archive`, `from_agent`, `to_agent` and `reason`
(`tail-call`, `compaction` or `api`), on the session's feed and on `GET
/v1/events`; the usual `session.updated` with the new head turn follows.
`compaction.skipped` carries a `message`.

### In `agents-exe run`

The root session of a run can be tail-called and compacted (by the model and
by the threshold); its archives are stored next to it as
`conv.<archive id>.json`. A helper that runs inside its caller's tool call
has no session of its own: a tail call from it is refused with an error
saying so. Under the server and the TUI such a helper is a real session, and
its tail call works: its caller gets the called agent's answer.

## The whole trace of a session

`GET /v1/sessions/:id/trace` gives a session with everything below it, in one
JSON document: the archives that [tail calls and
compaction](#tail-calls-and-compaction) left, its helpers, their archives and
helpers, and so on.

```json
{ "format": "agents-exe.session-trace", "format_version": 1,
  "exported_at": "2027-01-02T10:00:00Z", "server_version": "0.1.0.0+1f0c9a7be2d4",
  "session_id": "7c1e...",
  "media": "inline",
  "not_included": ["budget", "llm_key", "mail", "sandbox", "events"],
  "sessions": [
    { "session_id": "7c1e...", "depth": 0, "agent": "lead", "status": "idle", "version": 14, "session": {"turns": []} },
    { "session_id": "9c1e...", "depth": 1, "parent_session_id": "7c1e...", "relation": "detached", "...": "..." },
    { "session_id": "b0aa...", "depth": 1, "parent_session_id": "7c1e...", "relation": "archive", "...": "..." } ],
  "missing": [
    { "session_id": "41d2...", "reason": "not_found", "referred_by": "7c1e...", "as": "helper" } ],
  "settled": true, "unsettled": [],
  "complete": true }
```

* `sessions`: each one as `GET /v1/sessions/:id` gives it, without `budget` and
  `llm_key`, which are not part of what is stored. `depth` is new. The asked
  session comes first, and each one after its parent. `parent_session_id` and
  `relation` (`call`, `detached` or `archive`) say how they belong together, and
  `continuedFrom` in a `session` names its newest archive. What the asked session
  itself came from isn't there, only named (`parent_session_id`,
  `forkedFromSessionId`).
* `media`: images and files are in the turns, in base64, as the session has
  them.
* `not_included`: what has routes of its own.
* `missing`: what should be there and isn't. `deleted`: while the trace was
  written. `unreadable`: stored, but this server can't read it. `not_found`: a
  turn names it as a helper, or a session as its archive, and there is no such
  session, or it isn't yours. `elsewhere`: it exists, below another session, as
  for a fork, whose turns name the helpers of the original. A helper that was
  called for its answer is only named in its caller's turns while the call
  goes on. Once it is deleted, nothing says that it was there.
* `settled`: `false` when one of the sessions ran, or changed while the trace
  was written; `unsettled` names them, new ones included. A running session is
  not refused and not waited for. Each session is whole, as stored after one of
  its steps, but two of them may be of different moments. Ask again once it is
  idle for the final one.
* `complete` is the last field. A document that was cut short has none, and
  doesn't parse.

It shows its reader nothing that the other routes don't, so no option turns it
on: the session's owner gets it, another owner gets `404 unknown_session`, and
the holder of a [session token](#session-tokens-and-sealed-sessions), who can't
read helpers, gets `403 forbidden`. Values of secret parameters are in no
session. A conversation can still quote a secret that somebody typed or a tool
printed.

It is written one session after the other, so the server holds one at a time.
More than 2000 sessions, or 256 MiB as stored, is `413 trace_too_large`, known
before anything is sent: read the sessions one by one then. Four traces are
written at once; one more is `429 trace_busy`. With a Postgres database, any of
its servers can be asked. The files of the session's sandbox are
[another download](session-sandboxes.md#taking-a-snapshot-elsewhere).

## Mail

`POST /v1/sessions/:id/mail` generalizes the `interrupt` flag on
`POST .../messages`: any piece of mail, from a control instruction to a
message from another session, to a session that may not even be live in
this process (a stored, idle session still has its durable mailbox, and
gets one opened for it). Unlike `messages`, this never refuses on a
session's status: the mail just queues, folded into the session's next
turn (or the current one, if a run is already going) the same way every
other mail is (see [Following a session live](#following-a-session-live)
for the events a run produces along the way). A `paused` session may wake
on it if the agent's `resumeOnAnyMail` option is set and the mail's sender
is in its `wakeOn` list (the same rule an ordinary message follows against
a paused session).

The request body is `{body, priority?}`. `priority` is `"normal"` (the
default) or `"interrupt"`. `body` is a `MailBody`, tagged JSON:

```json
{"tag": "userMessage", "query": "are you there?"}
{"tag": "userMessage", "query": {"text": "look at this", "media": [{"mimeType": "image/png", "base64Data": "…"}]}}
{"tag": "agentMessage", "text": "status update", "inReplyTo": null, "expectsReply": false}
{"tag": "control", "message": {"tag": "pause"}}
{"tag": "control", "message": {"tag": "resume"}}
{"tag": "control", "message": {"tag": "stopRun"}}
{"tag": "control", "message": {"tag": "cancelAllAttached"}}
{"tag": "control", "message": {"tag": "cancelCalls", "toolCallIds": ["017bb633-…"]}}
```

`toolCallFinished`, `continuationResult`, `watchedEvent` and `toolCallNotice`
are also valid `MailBody` tags (the async engine, `completeCall`,
`watch-session`, and a tool reporting notify-level progress produce them
respectively), but there is no reason to post one by hand over
this endpoint. `POST /v1/sessions/:id/mail` answers `202` with the mail's
`Receipt`: `{"id": "<message id>", "seq": <int>, "duplicate": false}`.

`GET /v1/sessions/:id/mail?unread=true|false` lists the session's mail,
oldest first, as `{"mail": [Envelope, …], "unread": N, "lanes": {…}}`.
`unread=true` (default `false`) limits it to what is still unread past the
session's stored cursor -- what its next turn, or a run already going, has not
folded in yet. `unread` and `lanes` always count the unread mail (see
[Limits](#limits-a-full-mailbox)). An `Envelope` is:

```json
{
  "id": "2cdb9b15-…",
  "seq": 4,
  "from": {"tag": "user", "owner": "alice"},
  "priority": "normal",
  "hops": 0,
  "sentAt": "2026-09-23T19:08:06Z",
  "body": {"tag": "agentMessage", "text": "status update", "inReplyTo": null, "expectsReply": false}
}
```

`"startsRun": true` is there on a message of `POST .../messages` that starts the
next run if the one that is going doesn't read it.

`from` (a `Sender`) is one of `{"tag": "user", "owner"?}` (a client's own
mail, `owner` set when the server authenticates callers -- this is what
`POST .../mail` always sends as), `{"tag": "session", "sessionId", "agent"?}`
(another session, e.g. `send-message`), `{"tag": "toolCall", "toolCallId"}`,
or `{"tag": "system", "source"}` (the runner itself, e.g. `watch-session`).

A `watch-session` forwards each event that matches it and happens after the
tool has answered, once and in order. The mail is sent after the event: it may
come a moment later than the same event on a stream, so read the mailbox again
if you don't see it yet. Not forwarded are events while the server is stopped
or stopping, and events that come while the watcher's mailbox is
[full](#limits-a-full-mailbox).

### Limits: a full mailbox

A mailbox refuses new mail with `429 mailbox_full` ("has too much unread
mail") when the lane the mail belongs to is full. Only unread mail counts:
what the session has read stays in the history but frees its place.

| Lane | What | Limit |
|---|---|---|
| `normal` | messages, agent mail, notices, helper reports | 256 unread |
| `interrupt` | mail sent with `priority: "interrupt"` (and `interrupt: true` on `messages` while a run is going) | 16 unread |
| none | control mail (`pause`, `resume`, `stopRun`, `cancelAllAttached`, `cancelCalls`, a `continue`) and finished tool calls | no limit |

So a session flooded with mail can still be interrupted, paused, cancelled
(`POST .../cancel`, `.../cancel-attached`) or stopped: those never wait
behind the mail they are meant to cut short. `lanes` in `GET .../mail` is
`{"normal": {"unread", "limit"}, "interrupt": {"unread", "limit"}}`.

### Pending mail: see, cancel, purge

Mail a session has not read yet can be dropped before it is delivered, by the
session's owner (a session token cannot):

* `DELETE /v1/sessions/:id/mail/:mail` cancels one envelope, by its `id`
  (`404 unknown_mail` when it is not pending: already read, already dropped,
  or not droppable);
* `DELETE /v1/sessions/:id/mail` purges all of it.

Both answer `{"dropped": [Envelope, …]}`. Control mail and finished tool calls
are never dropped: the first is the operator's own way to stop a session, the
second a result a call is waiting on. Each dropped envelope emits a
`mail.dropped` event (`{session_id, to_session_id, mail_id, mail_seq, from,
reason, by}`, `reason` being `cancelled` or `purged` and `by` the owner who
dropped it) on the session's stream, and also on the sender's stream when
another session sent it, so the sender (and a session watching it) can tell
its mail was not delivered. Mail a run is folding into a turn at that very
moment may still be delivered. With several servers on one database, a run
held by another server keeps its own copy of the mail until it next loads
the session.

The [chat page](#finding-your-way-around) and the TUI (`Meta+M`) show the
same mailbox with the same actions.

---

## Parameters

An agent's declared `parameters` (see
[Parameters, Bindings & Narrowing Sub-Agents](parameters-and-bindings.md))
can be bound straight into tool arguments the model never sees — a tenant
id, an API token, anything the caller of this session knows and the model
does not need to. `agents-server` is where a `session`- or `message`-scope
parameter actually varies per caller: give it a value in the same `params`
object every request that can start a run accepts:

```console
curl -sS localhost:8080/v1/sessions \
    -d '{"agent": "invoices-agent", "prompt": "how many invoices are overdue?", "params": {"tenant": "acme-corp"}}'
```

`params` is an object of parameter name to value; a `null` value clears a
previously-set session-scope value. A `session`-scope value is kept for the
life of the session: a non-secret one is stored with the session and comes
back after a restart or an idle eviction; a secret one lives only in this
process's memory, so a client must resupply it after either, or the next
run that needs it fails with `params_required`. A `message`-scope value applies to that one run
only and is never stored. A secret value is never returned by any endpoint:
`GET /v1/sessions/:id`'s own `params` field only ever holds the
non-secret session-scope values (the current, actual values); `GET
/v1/agents/:slug`'s `parameters` field describes the agent's own
declarations generically — one entry per parameter, with `bound` and
`pinned` flags, never a value.

A request whose `params` do not check out is refused before anything runs:

| Error | Meaning |
|---|---|
| `422 unknown_params` | A name the agent does not declare. |
| `403 forbidden_params` | A `process`-scope parameter, or one pinned with `--pin`/`--pin-json` at server start: only the operator may set it. |
| `422 invalid_params` | A `secret` parameter's value was not given as a string, or the value of an `apiKeyParam` cannot be a key. |
| `422 params_required` | A required parameter has no value once this request's `params` are applied — process value or default, session value, and message value combined. On a message or resume to an existing session (whose values lapsed, e.g. after a restart) the status is `409` instead: supply them with `PUT /v1/sessions/:id/params` or in the request's `params`. |

A parameter that an agent names in `apiKeyParam` is the key its model is
called with: see [A key each person types](#a-key-each-person-types).

`--set NAME=VALUE`, `--set-json NAME=JSON`, `--pin NAME=VALUE`, and
`--pin-json NAME=JSON` on `agents-server` itself set process-scope values
every session shares, the same flags and meaning as `agents-exe` (except
`--params-file`, which only `agents-exe` has).

### Agent templates: values a session supplies

A root agent file that is a `.tramaj` template (see
[Agent templates](agent-templates.md)) and reads a parameter none of these
flags supplied is loaded per session instead: `GET /v1/agents` lists it with
`template_parameters` (what to supply), and `POST /v1/sessions` takes the
values in `template_params`, passed to the template as `--set-json` would
pass them (a JSON string as `--set`):

```console
curl -sS localhost:8080/v1/sessions \
    -d '{"agent": "coder", "prompt": "hello", "template_params": {"workspace": "/srv/app"}}'
```

A template can annotate a parameter with values to choose from
(`!constraint("one-of", $ctx.model, [...])`, or `"proposed"` for a list
that still accepts other values, see
[Agent templates](agent-templates.md#proposed-values-one-of-and-proposed)).
Each entry of `template_parameters` lists them as `proposed`, with
`closed: true` for a `one-of` list, which `POST /v1/sessions` enforces.
The web UI draws a select for them. Each entry also has:

- `input`: `"choice"` when only a value of `proposed` is accepted, `"text"` when
  any may be typed.
- `used_for`: what the value decides about, a list of `model`, `model_url`,
  `image`, `directory`, `network`, `command` and `key`. It is empty for anything
  else, such as a piece of a prompt. The server finds out by evaluating the
  files, those of helpers included, with other values. It is a help for drawing a
  form, no promise: a use that only shows for certain values is not in it.

The values are pinned on the session (its `template_params`, read-only):
a resume, a restart or a fork evaluates the template with them again.

| Error | Meaning |
|---|---|
| `422 template_params_required` | A value the template reads is missing from `template_params`. |
| `422 unknown_template_params` | A name the template does not ask for, or any `template_params` for an agent that is not such a template. |
| `422 template_failed` | The template did not load with these values (the message says why), or a value of a `closed` parameter is not one of its `proposed` values, or a typed value breaks the rules below. |

### What a session may type

Without an option, a template can use a typed value for anything: whoever starts
a session of `{"toolDirectory": $ctx.dir}` chooses a directory of the server.
Three options restrict that. Each of them turns the rules on for all kinds:

| A value that decides | with the rules |
|---|---|
| the model's address (`modelUrl`) | list, or typed with `--session-typed-model-urls` |
| the container image (`sessionSandbox.image`) | list, or typed with `--session-typed-images` |
| a host directory or file (`toolDirectory`, `fileSandboxes`, a toolbox's sandbox or database, `skillSources`, a helper's `path`, `sessionSandbox.mounts`) | list |
| the network (`sessionSandbox.net`, the Lua toolbox's hosts, OpenAPI and PostgREST toolboxes) | list |
| a command or what a tool may do (`bashToolboxes`, `mcpServers` with their `args` and `env`, the other settings of `builtinToolboxes`, `toolCallPolicyConfig`, `capAdd`, whether there is a `sessionSandbox`, a parameter's default that is read from a file, a command or a key) | list |
| which stored key is used (`apiKeyId`) | list |
| anything else (the model's name, prompts, limits, the arguments bound to a tool) | typed |

"List" means the values of a [`one-of`](agent-templates.md#proposed-values-one-of-and-proposed)
annotation in the agent's file. A `proposed` list is open, so its values count as
typed.

```console
agents-server --agent-file coder.tramaj \
    --session-typed-model-urls 'https://*.example.com/v1' \
    --session-typed-images --session-sandbox-images 'docker.io/library/*'
```

- **It counts where a value ends up**, not how: used directly, passed through a
  function, joined with text, or in a helper's file. The server evaluates each file
  again with other values in place of the typed ones, and compares. A typed value
  that only chooses between things written in the file counts too, and so does a
  file that does not evaluate with another value: give it a `one-of` list.
- **A file that breaks the rules is left out**, with the value and the option in the
  log (`agents.file_not_loaded`). The server starts with the others, and
  `GET /v1/agents` doesn't list it. Creating a session with it answers
  `422 template_failed` with the same sentence. So does a session whose values
  break the rules in a way that the file alone did not show.
- **Patterns for addresses** are `https://HOST[:PORT][/PATH]`. They match that
  path and what is below it. `HOST` may start with `*.` for the names below a
  domain, and `PORT` may be `*`. Without a port it is that of the scheme.
  `any` allows every address, those of your own network included. Scheme, host,
  port and path are compared one by one. An address with user info, a query, an
  encoded character, `..` or a host that ends in a dot is refused, also with `any`.
- **A typed address never gets a stored key**: an agent that names one (`apiKeyId`)
  is refused then, whether it is the operator's or an owner's. It is called with the
  [key that came with the session](#a-key-each-person-types) (`apiKeyParam`), or
  without one. Redirects are not followed.
- **A typed image** has to be a plain reference, `[HOST[:PORT]/]NAME[:TAG][@DIGEST]`,
  and match `--session-sandbox-images`. The server does not start with
  `--session-typed-images` and no such pattern; write `'*'` for any image.
- **Sessions from before** are looked at again when they next run after a restart. One
  whose values break the rules answers `422 template_failed` and can still be read.
  A value that is not in the file's list any more counts as typed.

What this does not cover: the arguments of a tool, which the model chooses anyway
unless they are bound; and agents stored over the API (`--admin-owners`), which are
no templates.

### `whenUnbound: "expose"` and live sessions

A binding's argument marked `whenUnbound: "expose"` reappears in a tool's
schema for as long as its parameter is unbound *for that session* — the
tool list a session sees changes the moment `params` sets or clears the
value, with no agent rebuild or restart.

### Setting parameters over MCP

A `tools/call` sets parameters two ways, both string-keyed to the JSON
values requests use, and both scoped to that one call, like a
message-scope value: `Agents-Param-<name>: <value>` request headers (every
value is a string), and/or `_meta."agents-exe/params"` on the call itself
(any JSON value; overrides a same-named header). Both go through the same
validation table above.

---

## Following a session live

`GET /v1/sessions/:id/events` is a
[server-sent events](https://html.spec.whatwg.org/multipage/server-sent-events.html)
stream. Each frame carries an `id:` line (the event's sequence number, unique
and increasing per server) alongside the usual `event:`/`data:`. It first
sends a `snapshot` of the session's metadata (unless it is a replay -- see
[Reconnecting](#reconnecting) below), then one event per change:

| Event | Data |
|---|---|
| `snapshot` | Session metadata (the object above without `session` and `pending`). |
| `session.updated` | Session metadata after a stored change, plus `head_turn`: the newest turn. |
| `run.started` | `{session_id, mode}` |
| `calls.deferred` | `{session_id, calls}`: the run stopped on these deferred calls. |
| `run.stopped` | `{session_id, status}` |
| `session.failed` | `{session_id, message, cause, cause_limit_seconds?}` (see [`cause`](#why-a-run-failed-cause)), followed by `run.stopped` with status `failed`. |
| `text.delta` | `{session_id, text}`: the next piece of the LLM's answer, with `--stream-tokens` only. |
| `tool.started` | `{session_id, tool_call_id, tool}`: a tool call still attached to the session (not deferred) started running. |
| `tool.completed` | `{session_id, tool_call_id, tool, succeeded}`: that call reached a final state. `succeeded` is `false` for a failed or cancelled call. A call that both starts and finishes within one step is not reported (informational only; the stored session remains the source of truth). |
| `tool.progressed` | `{session_id, tool_call_id, tool, phase, payload?, error?, provider_call_id?, at}`: a background (async-engine) tool call's lifecycle -- `phase` is one of `started`, `progressed` (with a `payload`), `completed`, `failed` (with an `error`), `cancelled`. Reported for every phase, not only intermediate progress; complements `tool.started`/`tool.completed` above, which are derived separately by diffing the stored session. |
| `subcall.started` | `{session_id, parent_session_id, child_session_id, agent, depth}`: a `prompt_agent_<slug>` call started a sub-agent run. `session_id` (the event's own, top-level field) is the *parent* -- the session actually running the call, whose stream this shows up on -- and `parent_session_id` repeats it explicitly alongside `child_session_id`, the sub-agent's own id. When the call runs as a real session (the common case), `child_session_id` is a session a client can `GetSession`/subscribe to on its own, already created (`session.created` fired) by the time this event is reported; a still-narrowed call (`bindings`/`with`/`as`) runs in-tool instead, and `child_session_id` there is just the id generated for it, not a session of its own. |
| `subcall.completed` | `{session_id, child_session_id, result?}`: that sub-agent run finished, with its result text when it produced one. |
| `subcall.failed` | `{session_id, child_session_id, message}`: that sub-agent run failed. |
| `session.created` | `{session_id, …}` (full session metadata): a new session was created. Only seen on `GET /v1/events` (below); a single session's own stream never reports its own creation. |
| `session.deleted` | `{session_id}`: a session (and everything under it) was deleted. Only seen on `GET /v1/events`. |
| `hook.failed` | `{session_id, message}`: a tool-call hook (a before/after command hook) failed outside of the normal tool-call result path. Not a session failure -- the run continues, unlike `session.failed`. |
| `mail.dropped` | `{session_id, to_session_id, mail_id, mail_seq, from, reason, by}`: pending mail of `to_session_id` was dropped unread (`reason`: `cancelled` or `purged`). Also sent on the sender's stream when another session sent it. See [Pending mail](#pending-mail-see-cancel-purge). |

A typical run, from a `resume`:

```
id: 101
event: snapshot
data: {"session_id":"4ed4…","status":"ready","version":1,…}

id: 102
event: session.updated
data: {"session_id":"4ed4…","status":"running","version":2,"head_turn":{…},…,"kind":"session.updated","seq":102}

id: 103
event: run.started
data: {"mode":"until_blocked","session_id":"4ed4…","kind":"run.started","seq":103}

id: 104
event: session.updated
data: {"session_id":"4ed4…","status":"running","version":3,"head_turn":{…},…,"kind":"session.updated","seq":104}

id: 105
event: calls.deferred
data: {"session_id":"4ed4…","calls":[{"continuation_token":"0dd0…",…}],"kind":"calls.deferred","seq":105}

id: 106
event: run.stopped
data: {"session_id":"4ed4…","status":"waiting_external","kind":"run.stopped","seq":106}
```

(The `snapshot` frame has no `id:`: it is a point-in-time read, not an event
in the sequence. `kind` and `seq` inside `data` are additive -- every field
this doc's table names was already there.)

### Streaming answers

With `--stream-tokens`, the server asks the LLM for a streamed answer
(`"stream": true`) and forwards each piece of text as a `text.delta` event,
before the answer is stored. Concatenating a step's deltas gives the text of
the LLM turn that the following `session.updated` carries. Tool calls
are not streamed: they appear in the stored turn as usual. A sub-agent that
runs as its own session streams like any other session, on its own id (its
own `text.delta`s, not the parent's); a still-narrowed sub-agent call
running in-tool does not (see "Sub-agents" above).

The option applies to every agent of the server. It needs an endpoint that
supports streaming: OpenAI and most OpenAI-compatible APIs do. For the
`OpenAIv1` flavor the server also asks for token usage in the last chunk
(`stream_options.include_usage`).

The stream stays open across runs. It sends a `: keepalive` comment after 15
seconds without events.

### Reconnecting

The server keeps a ring of the last 4096 events (across every session, not
per session). A reconnecting client sends `Last-Event-ID` -- set
automatically by the browser's `EventSource` on a dropped connection -- or,
for any other client, `?after=<seq>` naming the same thing explicitly. Two
cases:

* The sequence number is still in the ring: the missed events replay first,
  in order, with no gap and no duplicate at the point where the stream goes
  live (the server takes the ring snapshot and subscribes to new events in
  one atomic step). No `snapshot` frame is sent in this case -- the client
  already has a consistent view and only needs what it missed.
* It is older than everything still in the ring (a long disconnect, or a
  server restart, which starts the sequence over): the stream falls back to
  a fresh `snapshot` followed by live events, exactly like a first
  connection. There is no way to tell "missed too much" apart from "never
  connected before" other than this: either way, a `snapshot` means re-read
  anything you need from it (and `GET /v1/sessions/:id` for the full turns).

The ring is in-memory only: it does not survive a restart, and does not
replace `session_mail`/the stored session as the durable record.

Every event stream answers with an `Agents-Replay` header saying which case
applies before any frame arrives: `live` (no `Last-Event-ID`/`after` was
given), `replayed`, or `unavailable`. A client that must know whether it
missed events (the attached TUI's `httpClient`) reads it rather than
waiting for a first frame, which on a quiet stream could take a while.

### Following every session

`GET /v1/events?scope=&after=` is the same stream, server-wide instead of
per session: every event above, plus `session.created` and
`session.deleted`, and the same `Last-Event-ID`/`after` reconnect (no
`snapshot` here -- there is no single session to snapshot). `scope=owner`
(the default when the caller has an owner) is that caller's own sessions;
`scope=all` is every session on the server, and needs authentication off or
the caller to be one of `--admin-owners`, since it would otherwise let any
authenticated caller watch every other owner's sessions. This is what a
live session list, or a dashboard across sessions, follows instead of
polling `GET /v1/sessions`.

### Attaching the TUI

`agents-exe tui --attach` runs the terminal UI against this server instead
of a runner of its own:

```sh
agents-exe serve --port 8080 --socket /run/agents/agents.sock   # on the server
agents-exe tui --attach http://127.0.0.1:8080                   # over TCP
agents-exe tui --attach unix:///run/agents/agents.sock          # over the socket
agents-exe tui --attach https://agents.example --token-file ~/.agents-token
```

The TUI is then one more client of this API, like the chat page: it lists
agents from `GET /v1/agents`, drives sessions through the routes above,
follows `GET /v1/events` (`scope=all`, or `scope=owner` when a non-admin
token is used), and fetches `GET /v1/sessions/:id` on each
`session.updated`. It sees the sessions of its token's owner (or every
session, without authentication), including ones created by other clients,
and quitting it leaves its sessions running here. Its `--params-file`
values travel as `params` on each create and message, as the chat page's
do. See [tui.md](tui.md#architecture) for what differs from the embedded
TUI.

### Watching with spectate

`agents-exe spectate --attach` takes the same addresses and tokens, and
only reads: it lists the running sessions once (`GET /v1/sessions`), then
follows `GET /v1/events` and shows the session tree, the tool calls and
the model's text live. With `--stream-tokens` the text arrives as it is
written; without, turn by turn from `session.updated`. See
[cli-commands.md](cli-commands.md#spectate).

```sh
agents-exe spectate --attach unix:///run/agents/agents.sock
```

---

## API reference

All bodies are JSON. Errors are `{"error": "<code>", "message": "<text>"}`.

| Method and path | Body | Success | Errors |
|---|---|---|---|
| `GET /` | | `200 text/html` chat page | 404 when the page is off |
| `GET /openapi.json` | | `200` OpenAPI 3 document | |
| `GET /healthz` | | `200 {ok, service, version, live_sessions, active_runs}`, see [Who answers, and what it can do](#who-answers-and-what-it-can-do) | |
| `GET /v1/server` | | `200 {service, version, features, session_budget?, session_values?}` | |
| `GET /favicon.ico`, `GET /favicon.png` | | `200 image/png` | |
| `POST /mcp` | JSON-RPC message or batch | `200` JSON-RPC answer, or `202` | see [MCP over HTTP](#mcp-over-http) |
| `GET /v1/agents` | | `200 [{slug, description, model, system_prompt, tools, parameters, helpers, source, template_parameters?, …}]` | |
| `GET /v1/agents/:slug` | | `200` agent (same shape) | 404 `unknown_agent` |
| `GET /v1/agents/:slug/tools` | | `200` tool list, see [The tools now](#the-tools-now) | 404 `unknown_agent` |
| `POST /v1/agents/:slug/model-address` | `{template_params?}` | `200` where the agent calls its model with these values, see [Which address an agent calls](#which-address-an-agent-calls) | 404 `unknown_agent`, 422 `template_params_required` / `unknown_template_params` / `template_failed` |
| `PUT /v1/agents/:slug` | agent configuration | `201` (new) or `200` agent | 403 `agent_edits_disabled` / `forbidden`, 400 `agent_uses_files` / `agent_invalid_paths` / `unknown_helper` / `helper_cycle` / `agent_failed_to_load` / `bad_request`, 409 `agent_defined_by_file` |
| `DELETE /v1/agents/:slug` | | `200 {deleted}` | 403, 404 `unknown_agent`, 409 `agent_defined_by_file` / `agent_in_use` |
| `POST /v1/sessions?wait=&timeout=` | `{agent, prompt?, media?, run?, params?, parent?, seal?, session_token?, tools?, name?, template_params?, narrow?, sandbox_from?, expected_model_address?, budget?}` | `201` session (with `session_token` once, when asked; with `sandbox_from` when given), with a `Location` header | 404 `unknown_agent`, 404 `unknown_session` (parent, `sandbox_from`), 503 `sandbox_failed` with the `session_id` of a session that was created and whose run did not start, the refusals of [`sandbox_from`](session-sandboxes.md#starting-from-an-earlier-sessions-sandbox), 400 `bad_request`, 422 `invalid_name`, 422 `tool_name_clash` (see [Tools for one session](#tools-for-one-session)), 403 `narrowing_not_allowed` and 422 `unknown_tools` / `invalid_narrow` (see [Narrowing a session](#narrowing-a-session)), 409 `model_address_mismatch` and 422 `invalid_expected_model_address` (see [Only at the address you expect](#only-at-the-address-you-expect)), see [Parameters](#parameters) and [Session tokens](#session-tokens-and-sealed-sessions) |
| `DELETE /v1/sessions/:id/token` | none | `200` session | 404; revokes the session's token, also during a run |
| `PUT /v1/sessions/:id/name` | `{name}` (a string, or `null`) | `200` session metadata | 404, 400 `bad_request`, 422 `invalid_name`, 409 `archived`; see [Naming a session](#naming-a-session) |
| `GET /v1/sessions?agent=&status=&parent=&limit=&before=` | | `200 {sessions, next_before}` | 400 `bad_request` |
| `GET /v1/sessions/:id?wait=&timeout=` | | `200` session, or `202` when `wait` expired with a run still active | 404 `unknown_session` |
| `GET /v1/sessions/:id/trace` | | `200` trace, see [The whole trace of a session](#the-whole-trace-of-a-session) | 404 `unknown_session`, 413 `trace_too_large`, 429 `trace_busy` |
| `POST /v1/sessions/:id/messages?wait=&timeout=` | `{prompt, media?, run?, params?, interrupt?, budget?}` | `202` or `200` session | 404, 409 `run_in_progress`, 409 `not_accepting_messages`, 409 [`model_address_mismatch`](#only-at-the-address-you-expect), 422 `tools_fixed`, see [Parameters](#parameters) |
| `POST /v1/sessions/:id/resume?wait=&timeout=` | `{mode?, params?, expected_model_address?, budget?}` or no body | `202` or `200` session | 404, 409 `run_in_progress`, 409 `model_address_mismatch` and 422 `invalid_expected_model_address` (see [Only at the address you expect](#only-at-the-address-you-expect)), see [Parameters](#parameters) |
| `POST /v1/sessions/:id/cancel` | | `200` session metadata | 404, 409 `no_active_run` (no run, and [no script](#calls-of-a-script) that waits) |
| `POST /v1/sessions/:id/cancel-attached` | | `200` session metadata | 404 |
| `POST /v1/sessions/:id/pause` | | `200` session metadata | 404 |
| `POST /v1/sessions/:id/mail` | `{body, priority?}` | `202` mail `Receipt`: `{id, seq, duplicate}` | 404, see [Mail](#mail) |
| `GET /v1/sessions/:id/mail?unread=` | | `200 {mail: [Envelope], unread, lanes}` | 404 |
| `DELETE /v1/sessions/:id/mail` | | `200 {dropped: [Envelope]}` | 404; see [Pending mail](#pending-mail-see-cancel-purge) |
| `DELETE /v1/sessions/:id/mail/:mail` | | `200 {dropped: [Envelope]}` | 404 `unknown_session` / `unknown_mail` |
| `POST /v1/sessions/:id/continue` | `{agent?, prompt, params?, budget?}` or `{compact: true}` | `200` session metadata | 404 `unknown_session` / `unknown_agent`, 409 `archived`, 422 `continue_refused` / `tool_name_clash`, see [Tail calls and compaction](#tail-calls-and-compaction) |
| `POST /v1/sessions/:id/fork` | `{at_turn?, agent?, params?, budget?}` | `201` new session, with a `Location` header | 404 `unknown_session` / `unknown_turn` / `unknown_agent`, 422 `tool_name_clash`, see [Parameters](#parameters) |
| `PUT /v1/sessions/:id/budget` | `{key, bucket?, labels?, url?}` | `200 {budget}` | 404, 409 `run_in_progress` / `budget_fixed`, 403 `budget_address_refused`, 422 `invalid_budget` / `budget_not_accepted`; every request with a `budget` has these, and 409 `budget_key_required`: see [A session with its own budget](budgets.md#a-session-with-its-own-budget) |
| `PUT /v1/sessions/:id/params` | `{params}` | `200` session | 404, 409 `run_in_progress`, 422/403 as in [Parameters](#parameters); `message`-scope names are `422 invalid_params` |
| `GET /v1/sessions/:id/pending` | | `200 {calls}` | 404 |
| `GET /v1/sessions/:id/tools` | | `200` tool list, see [The tools now](#the-tools-now) | 404 `unknown_session` / `unknown_agent` |
| `GET /v1/sessions/:id/events?after=` | | `200 text/event-stream` | 404 |
| `GET /v1/events?scope=&after=` | | `200 text/event-stream` | 403 `forbidden` (`scope=all` without authentication off or an admin owner) |
| `POST /v1/continuations/:token?wait=&timeout=` | `{result, resume?, params?}` | `202` or `200` session | 404 `unknown_token`, 409 `token_already_completed`, 409 `conflict`, see [Parameters](#parameters) |
| `DELETE /v1/sessions/:id?dry_run=&cancel_running=` | | `200 {sessions, continuations, dry_run}` | 404, 409 `run_in_progress` |

`prompt` on create may be omitted (with no `media` either): this stores an
idle session with no turn at all, `status: "ready"`, ready for a later
message, mail, or `resume` -- nothing runs. A `prompt` behaves as before.

`parent` on create (a session id) records the new session as a child of
that one, for lineage only: it is listed through `?parent=`, deleted with
its parent, and is never told anything by its parent or vice versa. The
caller must be able to see the parent (another owner's answers
`404 unknown_session`). This is what an attached TUI sends for
`createSessionAsChild` and `spawnSession`.

`wait=true` on `GET /v1/sessions/:id` first waits (up to `timeout` seconds,
default 120, at most 600) for the session's active run to stop, then
answers the session with `200`, or `202` if a run is still active once the
time is up. Without `wait`, it answers at once, always `200`.

`at_turn` on fork is a 0-based index into the session's `turns`, **newest
first** (`turns[0]` is the most recent turn): the fork keeps that turn and
every older one, dropping anything newer. Absent, the whole session is
copied. `agent` rebinds the fork to another agent's slug (also how to
"continue with another agent": fork with no `at_turn`, or `at_turn: 0`, and
an `agent`). `params` on a fork are overlaid on the source's persisted, non-secret session values and validated like any request's; secrets are never inherited and have to be given again. `PUT /v1/sessions/:id/params` sets session-scope values (a `null` clears one) without starting a run, e.g. to rotate a credential or re-supply secrets after a restart. The fork gets a fresh `session_id`, `forkedFromSessionId` set
to the source, the source's parent link, non-secret parameters and own `tools`, and
`status` derived from the turns it kept -- never the source's own status,
and it starts no run, so it never picks up a later change to the source.

Any endpoint that reads a body or a query parameter can answer
`400 bad_request`; the table names it only where it is the usual outcome.
Other errors: `401 unauthorized` when authentication is on (with a
`WWW-Authenticate: Bearer` header),
`403 forbidden_origin` when it is off (see [Authentication](#authentication)),
`404 not_found` for an unknown path, `405 method_not_allowed`,
`413 payload_too_large` for bodies over 32 MiB, and `500 internal_error`.

**Messages** (`prompt`, `media`, `interrupt`). `media` is a list of
`{"mime": "image/png", "base64": "…", "filename": "optional"}`. `interrupt`
(default `false`) only matters against a busy session (`status: "running"`):
instead of being refused with `409 not_accepting_messages`, the message is
posted as interrupt-priority mail, which detaches the session's currently
attached tool calls (and, with the agent's `interruptCompletions` on,
cancels an in-flight LLM completion) and asks the model again with this
message folded in. A detached call's result, if it still arrives, is
reported on a later run rather than lost. On an idle session `interrupt` has
no effect: there is nothing to interrupt. A message that comes too late to
interrupt the run [starts the next one](#a-message-posted-during-a-run), like
any other.

Mail (a message, or any other envelope R1 folds into a turn) normally
becomes a separate user message after a round of attached tool results. For
a provider that rejects a user message directly after tool results, set the
agent's `mailInToolResult` (default `false`): R1 then appends the folded
mail, with the same `[mail …]` header, as a trailing block of the *last*
tool result of that round instead. Only applies when the round actually had
tool calls; a plain user turn (no tool results) is unaffected, and
a detached call's result arrives in a notice of its own (see `documentation/async-tool-calls.md`).

**Results** (`result`). A JSON string is a text result. Other forms are
`{"type": "text", "content": "…"}`, `{"type": "json", "content": <any>}`,
`{"type": "media", "mimeType": "…", "base64Data": "…"}`, and
`{"type": "mixed", "parts": [...]}`.

**Listing.** Sessions come newest first (by `updated_at`). Filters:
`agent=<slug>`, `status=<s1,s2,…>`, `parent=<session id>` (the sub-sessions
of a session; another owner's session answers `404 unknown_session`). `limit` is 1 to 500 (default 50). When a page is full,
`next_before` holds the `updated_at` of its last session: pass it as
`before=` to get the next page.

**Cancelling** stops the active run and its background tool calls. The
session is stored with the status its turns imply, usually `ready`. The
cancelled calls are reported to the LLM on the next run.

**`cancel-attached`** hard-cancels every tool call currently attached to the
session, through the async engine, *without* stopping the run itself. A
cancelled call's result never arrives. Contrast with posting a message with
`interrupt: true`, which only detaches attached calls and lets them finish.

**`pause`** posts `Pause` control mail: the run stops at its next iteration
and the session is stored as `status: "paused"`. Attached calls keep running
unless the agent's config sets `pauseCancelsCalls` — cancel them explicitly
with `cancel-attached` instead. While the run waits for a background call, its
next iteration comes when that call ends.

A pause request is kept until a run acts on it: without a run, it pauses the
next one that a message or a tool's answer starts. `resume` is over with all
pause requests from before it, so one `resume` is enough however many there
were, and after a restart too. A pause request that comes after the `resume`
pauses the session again.

**Deleting** removes the session, all its sub-sessions, and their
continuation tokens. It is refused while a run is active on any of them or on
a parent session whose helper call it is. `dry_run=true` answers with what
would be removed and changes nothing. `cancel_running=true` first cancels the
runs below the session (its [detached helpers](#detached-helpers), which may
well be running while the session itself is idle) instead of refusing because
of them; a run on the session itself still refuses the delete. A detached
helper can be deleted while its parent runs: unlike a helper call that
returns, nothing of the parent writes into it.

### Postgres

`--db postgresql://user:password@host:5432/agents` stores sessions in
Postgres instead of SQLite. The server creates its tables on start
(`sessions`, `tool_continuations`, `agents`, `schema_migrations`); the
database must exist and the user must be allowed to create tables. The logs show the URL
without its user and password.

#### Several servers on one database

Several servers may share one Postgres database, and a request for a session
may go to any of them. A session's run is on one server at a time:

* The server that starts a run takes a **lease** on the session (the
  `run_owner` and `run_lease_until` columns of `sessions`) and renews it
  every 10 seconds while the run lasts. The lease is given back when the run
  stops. Times are the database's, so the servers' clocks need not agree.
* While another server holds the lease, the session is busy here too. A
  message is accepted as mail for the run, as it is on the server that runs
  it. `resume` and deleting answer `409 run_in_progress`. `cancel` asks the
  owner to stop, which it does at its next step, not at once. A completed
  deferred call is queued for the run. `GET /v1/sessions/:id?wait=true`
  waits for the run wherever it is.
* A server that dies stops renewing. Once its lease is 30 seconds old,
  another server **takes the session over**: it stores the session as a
  restart would (the interrupted step is lost, its background calls are
  orphaned, the status is the one the turns imply) and logs
  `sessions.taken_over`. Nothing is resumed: resume the session, on any
  server, to continue. Secret parameters lived in the dead server's memory
  and must be supplied again.
* On one machine, the servers share the session sandboxes as well. None stops a
  sandbox in which another has a run, a `service` process or a background call:
  see [session-sandboxes.md](session-sandboxes.md#servers-that-share-a-database-and-a-machine).
* A server that was only cut off (from the database, or by a long pause)
  and comes back after its session was taken over stops its run without
  storing anything, and logs `run.lease_lost`.
* Servers tell each other what they write with `LISTEN`/`NOTIFY` (channel
  `agents_sessions`), on one extra connection per server. Mail accepted by
  one server reaches the run on another at once. Each stored version of a
  session is announced as `session.updated` on every server's event
  streams, and a session that stops running as `run.stopped`. The other
  events of a run (`text.delta`, `tool.*`, `run.started`, ...) are only on
  the streams of the server that runs it: follow a session's events on the
  server you started its run on.

All the servers must run a version with leases: an older one neither takes
nor honours them. A server started with other servers already running
recovers only the sessions no live server holds.

Not shared between servers: agent files and `--set` parameters (give every
server the same ones), and stored agents edited while the servers run (a
server loads them at startup). A `watch-session` registration is followed
by the server that runs the watched session, if it knows the registration: a
server knows the ones made on it and the ones stored when it started.

---

## Storing agents

Besides `--agent-file`, agents can live in the server's database and be
created, replaced, and deleted over the API. Storing agents is off unless
`--admin-owners` names the owners allowed to do it, which needs
`--auth-tokens`: an agent definition can start MCP servers, which are
commands run on the server's machine.

```bash
curl -X PUT localhost:8080/v1/agents/helper -H 'Authorization: Bearer <admin token>' -d '{
  "apiKeyId": "openai", "flavor": "OpenAIv1",
  "modelUrl": "https://api.openai.com/v1", "modelName": "gpt-4o-mini",
  "announce": "a helpful assistant", "systemPrompt": ["You help."],
  "builtinToolboxes": [], "mcpServers": []
}'
```

* The body is what goes under `contents` in an agent file. The slug comes
  from the path.
* A stored agent cannot use `openApiToolboxes`, `postgrestToolboxes`,
  `skillSources`, or `autoEnableSkills`, which refer to files on the server
  (`400 agent_uses_files`). Builtin toolboxes and MCP servers work, as do the
  execution mode and tool-call policy. Bash tools and helpers work as
  described below.
* The agent is loaded before it is stored: if an MCP server fails to start,
  the answer is `400 agent_failed_to_load` and nothing is stored.
* A slug used by an agent file cannot be stored (`409
  agent_defined_by_file`). If an agent file with the slug of a stored agent
  appears later, the file wins, and the stored agent is skipped at startup
  (logged as `agents.stored_skipped`).
* `GET /v1/agents` lists both kinds, with `source: "file"` or `"database"`.
  Stored agents also show `config`, `updated_at`, and `updated_by`.
* New sessions use a replaced agent at once. Sessions already in memory keep
  the version they built until they are idle long enough to be dropped
  (`--live-session-ttl`). Sessions of a deleted agent stay, but runs on them
  fail with `unknown_agent` until an agent with that slug exists again.
* MCP servers started for a stored agent keep running when the agent is
  replaced or deleted, until the server stops.

### Bash tools of a stored agent

The files of a stored agent's bash tools are stored with it. Next to the
configuration's fields, the body takes a `files` object: contents by path.

```json
{
  "apiKeyId": "openai", "flavor": "OpenAIv1",
  "modelUrl": "https://api.openai.com/v1", "modelName": "gpt-4o-mini",
  "announce": "greets people", "systemPrompt": ["You greet."],
  "toolDirectory": "tools",
  "files": {
    "tools/greet.sh": "#!/bin/sh\n..."
  }
}
```

For instance, to send a configuration (`greeter.json`, without `files`) with
a script from disk:

```bash
jq --rawfile greet tools/greet.sh '. + {files: {"tools/greet.sh": $greet}}' greeter.json \
  | curl -X PUT localhost:8080/v1/agents/greeter -H 'Authorization: Bearer <admin token>' -d @-
```

* `toolDirectory` and the paths of `bashToolboxes` are relative to the
  directory the files are written to. Paths, of tools and of files, are
  relative and without `..` (`400 agent_invalid_paths`); `bashToolboxes`
  entries take no `root`.
* When the agent is loaded, the server writes the files to a temporary
  directory of its own, makes each one executable, and loads the tools from
  there. The directory goes away with that version of the agent, and with
  the server. Tools run on the server's machine, as the server's user: this
  is the reason storing agents needs an admin owner.
* Files are text (UTF-8). A `PUT` replaces the agent and all its files: send
  `files` again to keep them. `GET /v1/agents/:slug` shows them under
  `config.files`, so that `config` can be sent back as a body.

### Helpers of a stored agent

`extraAgents` of a stored agent name other stored agents by slug, without a
`path`; `with`, `narrowable` and the agent's `narrowableHelpers` work as in
agent files.

```json
{"extraAgents": [{"slug": "greeter"}]}
```

* A helper must be stored before the agent that names it (`400
  unknown_helper`). Agents from files cannot be named.
* The references of stored agents cannot form a cycle, and an agent cannot
  name itself (`400 helper_cycle`). This is stricter than agent files.
* Replacing a helper reloads the stored agents that reach it, so that new
  sessions call the new version.
* An agent that others name as a helper cannot be deleted (`409
  agent_in_use`): delete or change the agents that name it first.
* At startup, a stored agent whose helpers cannot be resolved (for instance
  because an agent file now has a helper's slug) is skipped, and logged as
  `agents.stored_skipped`.

---

## Authentication

With `--auth-tokens tokens.json`, every endpoint except `/healthz` needs an
`Authorization: Bearer <token>` header, and each caller only sees their own
sessions. The file maps tokens to owners:

```json
{"tokens": [
  {"owner": "alice", "sha256": "42f5d7b6be1957766e51c84756eb7a7c19a0e690a75d628238e2ab78f0ba9d19"},
  {"owner": "bob", "token": "a-long-random-token"}
]}
```

`sha256` is the hex SHA-256 of the token (`printf %s TOKEN | sha256sum`), so
the file need not hold the token itself. `token` holds it in plain text.
Several tokens may share an owner. The file is read at startup.

* A missing or unknown token answers `401 unauthorized`.
* A session belongs to the caller who created it. Sub-sessions, created by
  sub-agents, belong to the owner of their root session.
* Another owner's session answers `404`, exactly as a session that does not
  exist, including its continuation tokens (`404 unknown_token`).
* `GET /v1/sessions` lists the caller's own sessions. Sub-sessions are
  listed through their parent: `?parent=<session id>`.
* Sessions created while authentication was off have no owner, and no caller
  sees them once it is on.
* `GET /v1/sessions/:id/events` also accepts the token as an `access_token`
  query parameter, because a browser's `EventSource` cannot set headers. No
  other endpoint does, and the request log records no query strings.

All owners share the agents of the server, and its API keys unless they
have their own (see [API keys per owner](#api-keys-per-owner)) or the agent
asks each person for one ([A key each person types](#a-key-each-person-types)).

### Unauthenticated LLM endpoints

Some LLM endpoints need no key: a llama.cpp, vLLM or ollama server on the
LAN, for instance. The server does not need an API keys file for them.

* `agents-server` without `--api-keys` starts with no keys.
* `agents-exe serve` without `--api-keys` uses
  `~/.config/agents-exe/secret-keys` (or `secret-keys` in the configured
  config directory) when it exists, and starts with no keys when it does
  not, logging a `server.no-api-keys` line. A file named with `--api-keys`
  must exist, as before.

Without a keys file, every agent calls its `modelUrl` without an
`Authorization` header, whatever its `apiKeyId`. With a keys file:

* `"apiKeyId": ""` is an agent without a key: it calls its `modelUrl` without
  an `Authorization` header, next to agents that use the file's keys.
* An `apiKeyId` the file holds sends that key as a bearer token.
* An `apiKeyId` the file does not hold is an error: the agent does not load,
  and the server does not start. The message names the agent and the key id.
  This covers helpers too. A stored agent is skipped at start and refused on
  `PUT`; a template that waits for its parameters is refused when a session
  supplies them.
* A file that does not parse stops the server from starting.

A tool
secret sourced from an API key (`{"tag": "ApiKey", ...}`) does not resolve
without a keys file, as for a key id missing from the file.

```bash
agents-server --agent-file ./qwen-lan.json --port 8080
```

### API keys per owner

By default every owner's sessions call the LLM with the keys in
`--api-keys`. `--owner-api-keys OWNER=FILE` gives one owner a keys file of
their own, in the same format; repeat it for several owners:

```bash
agents-server --agent-file ./weather.json --api-keys ./secrets/keys.json \
    --auth-tokens ./tokens.json \
    --owner-api-keys alice=./secrets/alice-keys.json \
    --owner-api-keys bob=./secrets/bob-keys.json
```

* The agents of that owner's sessions are built with that file: root
  sessions, and the sub-sessions their sub-agents run in. An agent still
  names its key by `apiKeyId`; the id is looked up in the owner's file.
* The owner's file replaces `--api-keys` for that owner, it is not merged
  with it. A key id it does not hold is not looked up in `--api-keys`: the
  LLM call fails, without a request, and the session's error names the agent
  and the key id. At startup, a key id is missing only when neither
  `--api-keys` nor any owner's file holds it.
* Owners without an entry, and sessions without an owner, use `--api-keys`,
  as before.
* The files are read at startup. A file that is missing or does not parse,
  an owner listed twice, or the flag without `--auth-tokens`, stops the
  server from starting.
* This covers the LLM calls only. A tool parameter whose value comes from
  the keys file is still resolved from `--api-keys` when the agent loads,
  for every owner.
* A sub-agent call that cannot run as a session of its own falls back to
  running inside the calling tool, which does not know the owner. With
  `--owner-api-keys` in use, such a call does not get the shared keys: it
  fails, unless the sub-agent's `apiKeyId` is `""`.

### A key each person types

An agent can call its model with a key that the person starting the session
types, instead of one of the operator's. The agent file names a secret,
session-scope parameter in `apiKeyParam`, and no key of the keys file:

```json
{"tag": "OpenAIAgentDescription", "contents": {
  "slug": "writer",
  "apiKeyId": "", "apiKeyParam": "llm_key",
  "flavor": "OpenAIv1", "modelUrl": "https://api.example.com/v1", "modelName": "a-model",
  "announce": "writes with your own key", "systemPrompt": ["You help."], "mcpServers": [],
  "parameters": [{"name": "llm_key", "description": "Your API key", "secret": true, "scope": "session"}]
}}
```

In the web UI, a new chat with this agent shows a password box naming the
endpoint the key goes to. Over HTTP, the key is one of the request's
`params`:

```console
curl -sS localhost:8080/v1/sessions \
    -d '{"agent": "writer", "prompt": "hello", "params": {"llm_key": "'"$MY_KEY"'"}}'
```

**Where the key is.** In the server's memory, next to the session, and in
the `Authorization` header of the calls to that agent's `modelUrl`. It is
never written to the database, a file, a log or an event, and no endpoint
answers it. It is not one of the values tools can read: a binding, a toolbox
secret, a helper's `with` or a budget naming the parameter is refused when
the agent loads. If the model's server quotes the key in an answer or an
error, whole or with its end masked, it is replaced by `<redacted>`; the text of a `401` or `403` is left
out altogether, since providers quote parts of a wrong key.

**When it is forgotten.** At a restart, when the session has been idle for
`--live-session-ttl` (15 minutes by default), when the model's server refuses
it with a `401`, when the session is deleted, and on
`PUT /v1/sessions/:id/params` with a `null` value. A fork starts without it,
and so does another server on the same database. The session then asks again:
the web UI shows the box, a request that would start a run answers
`409 params_required` (`422` when creating a session), and no call is made
without a key. Give it with `PUT /v1/sessions/:id/params`, or in the `params`
of the next message or `resume`.

To be sure of the address, see [which address an agent calls](#which-address-an-agent-calls)
and [`expected_model_address`](#only-at-the-address-you-expect).

`GET /v1/agents/:slug` has `"llm_key": {"param": "llm_key", "endpoint": "https://api.example.com/v1"}`,
and `GET /v1/sessions/:id` the same with `"set"`: whether the server has a
key now.

**Who uses it.** The session it was typed for, its own compaction included.
A helper that session calls uses it only when the helper has the same
`apiKeyParam` and the same `modelUrl`; any other helper with an
`apiKeyParam` fails its calls, saying so. A tail call or a continue to an
agent with another `modelUrl` needs a key of its own.

**The endpoint is the operator's choice.** A key typed for one `modelUrl` is
never sent to another, and redirects are not followed. An agent stored over
the API (`PUT /v1/agents/:slug`) cannot have an `apiKeyParam`, since whoever
stores it would choose where people's keys go. In a
[template](agent-templates.md) a session fills in, `modelUrl` may depend only
on parameters closed with `one-of`, unless the operator allows typed addresses
with [`--session-typed-model-urls`](#what-a-session-may-type): then the person
who gives the key gives the address too.

**What a key may be.** 8 to 4096 visible ASCII characters, without quotes or
backslashes; spaces around it are dropped. Anything else answers
`422 invalid_params`, without quoting it.

What this does not cover:

* Serve the web UI over TLS (a reverse proxy): the key crosses the network
  once, in the request body. A proxy must not log request bodies.
* A bash tool runs as the server's user, unless [sandboxed](#sandboxing-bash-tools),
  and a process of the same user can read the server's memory on some
  systems. Sandbox the tools of an agent that asks for keys.
* A key pasted into the message instead of the box is ordinary conversation:
  stored, and sent to the model.
* Whoever may post to a session (its owner, a session token's holder) has its
  runs paid by the session's key, without seeing it.
* `run`, `tui`, `mcp-server` and the other commands have no way to type a
  key: such an agent loads, and its calls to the model fail, saying so.

### Which address an agent calls

Before it gives a key to a session, a client may want to know where the key goes.
Each agent of `GET /v1/agents` has a `model_address`:

```json
{"depends_on": ["model"], "determined": true,
 "helpers": [{"agent": "reviewer", "address": "https://api.example.com/v1", "depends_on": [], "same_key": true}],
 "helpers_complete": true}
```

- `address` is there only when it is the same whatever values a session gives.
- `depends_on` names the template's values that can change the address, which key the
  agents use, or the address of a helper with the same key. A value that is not named
  has no influence: a free text that only goes into the prompt is not there. One that
  picks the model is, also when the address does not contain it.
- `determined` is `false` when the server can't tell, such as when a value decides which
  file a helper is read from. `depends_on` then names every value, and is no promise.
- `helpers` are the agents below it, at any depth. `same_key` says that one uses the
  key that the agent uses, or may do so; its own `depends_on` is about its address.
  `helpers_complete` is `false` when it may call others: they are not known, or it may
  start sessions of any agent (`spawn-session`).

`POST /v1/agents/:slug/model-address` gives the same for given values, and creates no session:

```console
curl -sS localhost:8080/v1/agents/writer/model-address \
    -d '{"template_params": {"model": "small", "topic": "anything"}}'
# {"address": "https://api.example.com/v1", "depends_on": [], "determined": true, "helpers": [], "helpers_complete": true}
```

The values are checked as for a new session, with the same errors (`404 unknown_agent`,
`422 template_params_required`, `unknown_template_params`, `template_failed`), and the agent
files are read the way a session reads them. No tool is started, so what only shows then
(an MCP server that does not start) is not reported. An address never has the user name,
password, query or fragment of the `modelUrl`. Two keys of the keys file with the same
value count as two keys.

### Only at the address you expect

The address can change after a client has looked at it: an edited agent file, another
server. With `expected_model_address`, no request leaves for another one:

```console
curl -sS localhost:8080/v1/sessions \
    -d '{"agent": "writer", "prompt": "hello", "expected_model_address": "https://api.example.com/v1"}'
# 409 {"error": "model_address_mismatch", "message": "...",
#      "expected": "https://api.example.com/v1", "actual": "https://other.example.com/v1"}
```

- **When it is refused**, nothing was sent, and no session is created. `422
  invalid_expected_model_address`: not an `http` or `https` address, or one with user info,
  a query or a fragment.
- **It is kept with the session** (`expected_model_address` in `GET /v1/sessions/:id`) and
  holds for every run: of a message, a `resume`, a `continue`, a deferred result, mail,
  after a restart, and on another server with the same Postgres. A refused message is not
  stored, and a key that came with it is not kept. A deferred result is stored, and its run
  refused. A run that nobody waits for does not start, and `status_detail` says why.
- **The same address** is the same scheme, host, port and path. Letter case of the scheme
  and the host, the scheme's own port and one `/` at the end don't count. Everything else
  does: `localhost` is not `127.0.0.1`.
- **`resume` may change it**, to the address the agent calls now. Any other is refused, and
  the session keeps what it had. Without the field it keeps it too. It can't be removed.
- **Redirects** from the model's server are not followed in such a session.
- **Helpers** that use the agent's key (the same `apiKeyParam`, or the same `apiKeyId`) are
  held to the same address, at any depth, also when they run in sessions of their own. One
  with another key, or none, is not. A call that is refused is an error for the agent.
- **Forks and archives** keep it. A tail call or a `continue` to an agent at another address is
  refused. A session that a client creates with `parent` only expects what its own request says.

Every server on a shared database has to know this: an older one keeps the expectation and
does not follow it. Without the field nothing changes.

### Session tokens and sealed sessions

A backend that opens a chat for an end user should not have to proxy every
message and event stream, but must not hand the browser its own token either.
Two options on `POST /v1/sessions` (with `--auth-tokens`) cover that:

* `"seal": true` marks the session sealed (shown as `"sealed": true`). `params` on
  a message, resume or continuation is then refused with `403 forbidden_params`
  for every caller but the session's owner, who keeps `PUT /v1/sessions/:id/params`
  to rotate values. The parameters of a sealed session are those its creator chose.
* `"session_token": true` adds a `session_token` to the creation answer, once:
  32 random bytes in hex, prefixed `st_`. Only its SHA-256 digest is stored, with
  the session, on either backend; reads never show it. It is refused with `400`
  without `--auth-tokens`, where every caller has full access anyway.

`Authorization: Bearer <session token>` allows exactly, on that one session:
`GET /v1/sessions/:id`, `GET /v1/sessions/:id/events`, `POST /v1/sessions/:id/messages`
(without `params`: `403 forbidden_params`) and `POST /v1/sessions/:id/cancel`.
The other paths of the session answer `403 forbidden`; every path outside it
(other sessions, the listing, agents, `/v1/events`) answers `401`, so a token
cannot probe for other sessions. The owner revokes a token with
`DELETE /v1/sessions/:id/token`; it also dies with the session. A fork or a
child session does not inherit the seal or the token.

**Browser origins.** Without `--auth-tokens`, requests carrying an `Origin`
header that is not `localhost`, `127.0.0.1`, `[::1]`, or a `--cors-origin`
answer `403 forbidden_origin`. This stops a web page from reaching a local
server through DNS rebinding. Clients that send no `Origin` (curl, servers,
MCP clients) are not affected. With authentication on, origins are not
checked (a bearer token already proves the caller is authorized; there is no
cookie to leak). `/healthz`, `/openapi.json` and `/` are answered before the
check, so a monitor or a documentation browser reaches them from anywhere.

**Cross-origin browser access (CORS).** `--cors-origin ORIGIN` (repeatable)
lets a page served by a *different* origin — another host, port, or scheme —
call the API and open its event stream directly, instead of proxying
through that page's own backend. An origin must match exactly: scheme and
port are significant, host is compared case-insensitively (so
`http://app.example:5173` and `https://app.example` are different origins,
and each needs its own `--cors-origin`). `--cors-origin '*'` allows any
origin and is refused at startup together with `--auth-tokens`, since with
tokens in play a bearer credential must not be sent to a page the operator
never named.

A listed origin:

* passes the origin check above even without `--auth-tokens` — it was opted
  in explicitly, unlike an arbitrary non-loopback origin;
* gets `Access-Control-Allow-Origin` (echoing the request's own `Origin`,
  never a literal `*`), `Vary: Origin`, and
  `Access-Control-Expose-Headers: Location` on every response, including
  errors and the event stream (`fetch` needs `Location` to read the
  `Location` header `POST /v1/sessions` answers with; `EventSource`/`fetch`
  need the others to read the response at all);
* gets its `OPTIONS` preflight requests answered with `204` and
  `Access-Control-Allow-Methods: GET, POST, PUT, DELETE, OPTIONS`,
  `Access-Control-Allow-Headers: Authorization, Content-Type, Last-Event-ID`,
  and `Access-Control-Max-Age: 600`. Preflight is answered on any path,
  before authentication and before the origin check the real request would
  otherwise get — except that a non-loopback origin not on the list still
  gets `403 forbidden_origin` here too, when there is no `--auth-tokens`,
  matching what the real request would get.

`GET /v1/sessions/:id/events` keeps working cross-origin the same way it
works same-origin: `EventSource` cannot set the `Authorization` header, so
with `--auth-tokens` the token still goes as `?access_token=` (see above);
without tokens, a listed origin needs nothing extra.

---

## Isolating tool calls

By default the server runs every tool in its own process, on its own host,
for every owner. `--isolate-tools` sends the calls of bash tools and MCP
tools to a worker instead:

| Value | Each call is handed to |
|---|---|
| `docker:IMAGE` | `docker run --rm -i IMAGE`, one container per call |
| `process:PATH` | the executable at `PATH`, one process per call |

The worker reads one JSON envelope on stdin and writes one result envelope
on stdout:

```json
{"token": "<uuid>", "toolCall": {"id": "call_1", "type": "function", "function": {"name": "bash_weather", "arguments": "{}"}},
 "contextSnapshot": {"tecsSessionId": "…", "tecsParams": {}},
 "policy": {"tag": "runIsolated", "spec": {"tag": "docker", "image": "IMAGE"}}}
```

```json
{"token": "<the same uuid>", "status": "success", "result": {"type": "text", "content": "sunny"}}
{"token": "<the same uuid>", "status": "error", "error": "what went wrong"}
```

For a budgeted call the envelope also has `"reportResources": true`, and
the result envelope may carry what the call used: `"resources"` (what the
tool reported) and `"measured"` (the worker's measures), both objects of
non-negative numbers. Without them the call is charged its declared amount
([budgets.md](budgets.md#one-call), "Where a tool runs").

The image, or the executable, is yours to provide: this repository ships no
worker. It has to hold whatever the tools need (the scripts of a bash
toolbox, the MCP server to start) and to find the tool from its name.

What is enforced:

* It applies to every agent the server builds, for every owner and for
  sub-agents, and an agent's own `toolCallPolicyConfig` cannot turn it off.
  That policy still decides whether a call is deferred or run in the
  background; when the call is executed, it goes to the worker.
* There is no fallback. If the worker cannot be started, exits with an
  error, or answers something else than a result envelope for the call,
  the call fails and its result is `isolation error: …`.
* A bash or MCP tool called from another tool (a Lua script, through the
  tool portal) is refused.

What is not:

* Only bash tools and MCP tools are covered. Skill scripts, Lua, SQLite,
  OpenAPI, PostgREST, the system and developer toolboxes, and agents called
  as tools still run inside the server.
* MCP servers are still started by the server when it loads an agent, to
  list their tools; only the calls go to the worker.
* Secret parameter values are not written into the envelope. A tool that
  needs one fails in the worker.
* The server sets no limit on the worker: no timeout, no network or
  filesystem restriction beyond what the image and your Docker setup give.
* It is off unless the flag is given, and applies to this server only:
  `agents-exe run` and the TUI's own loop run tools in-process.

## Sandboxing bash tools

A bash tool (protocol 2) can declare a `runtime` the operator has to
configure: `sandbox` (filesystem, network and `/tmp` confinement), `envdir`
(secrets read from a directory) and `run_as` (another user). The server
never guesses: a tool declaring one fails its agent's load, and the server
does not start, until the matching option is given. `agents-server` takes
the same options as `agents-exe`, with the same meanings
([tools.md](tools.md), `todos/bash-tools-v2.md` §1.2):

```bash
agents-server --agent-file ./workbench.json --sandbox bwrap
```

| Option | For tools declaring |
|---|---|
| `--sandbox bwrap\|landlock\|auto` | `runtime.sandbox`. `auto` picks bwrap where it works, else Landlock. |
| `--envdir-root DIR` | `runtime.envdir`: `DIR/<name>/` holds one file per variable. |
| `--run-as-mechanism setpriv\|sudo\|runuser` | `runtime.run_as`. |
| `--backend CAPABILITY=BACKEND` | Capabilities with several backends: try this one first. Repeatable. |

They apply to every agent the server loads, including stored agents, and are
read before the first agent file is loaded, so load-time checks see them.

* Landlock cannot honour `net: "none"` or `tmp: "private"`: under
  `--sandbox landlock` (or `auto` resolving to Landlock) a tool asking for
  either fails to load. Use bwrap for those.
* Under Landlock a tool is started by re-executing the server binary as its
  launcher (`agents-server __agents-exe-landlock-exec …`), which confines
  itself and then executes the tool. bwrap has no such step.
* With `--isolate-tools`, bash tool calls go to the worker and these options
  do not confine them there: the worker's own setup does. They still decide
  whether the tool loads.

---

## Session sandboxes

An agent can ask for each of its sessions to carry a whole execution
environment: a podman container whose life follows the session's
(`todos/session-sandbox.md`). The agent file says what it needs; the
operator says how it is provided. [session-sandboxes.md](session-sandboxes.md)
is the guide, with a worked example; this section is the server's side.

```json
{ "sessionSandbox": {
    "image": "docker.io/library/debian:13",
    "workdir": "/work",
    "net": "private",
    "resources": { "cpus": 2, "memoryMb": 4096 },
    "mounts": [ { "host": "./seed", "at": "/seed", "mode": "ro" } ],
    "start": "first-run",
    "idle": { "afterSeconds": 300, "then": "snapshot" },
    "snapshot": { "kind": "filesystem", "keep": 3 } } }
```

```bash
agents-server --agent-file ./workbench.json --session-sandbox podman \
  --session-sandbox-images 'docker.io/library/*'
```

| key | values | default |
|---|---|---|
| `image` | the OCI image a new instance starts from | required |
| `workdir` | where tools run (created if missing) | `/work` |
| `net` | `host`, `none`, `private` (podman's own network, outgoing only) | `private` |
| `resources` | `cpus`, `memoryMb`; `diskMb`, enforced only when the operator sets `--session-sandbox-disk-mb`, and at most that | none |
| `mounts` | host directories (relative to the agent file), read-only unless `"mode": "rw"`; a `rw` mount is outside every snapshot | none |
| `start` | `create` (with the session), `first-run`, `first-call` | `first-run` |
| `idle.afterSeconds`, `idle.then` | how long after a run stops, then `snapshot` (snapshot and remove the instance), `stop` (stop it, its disk kept) or `keep` | the operator's default, `snapshot` |
| `idle.ignoreServices` | whether live `service` processes stop holding the sandbox up | `false` |
| `snapshot.kind` | `filesystem`. `memory` is not supported and fails to load | `filesystem` |
| `snapshot.keep`, `snapshot.maxAgeSeconds` | retention, see below | the operator's defaults |

**What follows the session.** A run starts the instance (from the image, a
stopped instance, or the newest snapshot) before its first step; a run
that cannot get it fails with `503 sandbox_failed`, and its tools never
run on the host instead. When a run stops, the idle timer starts; when it
fires and nothing holds the sandbox (a run of the session or of a helper
sharing it, a background call, a live `service` process), `idle.then`
applies. A compaction, a tail call and a client's `continue` keep the
instance, and record a snapshot taken at the swap on the archive, so
forking the archive brings back the files of that moment. A fork starts
from a snapshot of its source: taken now for a fork at the head, the
newest one at or before the turn for a fork of a prefix. A helper session
shares its caller's instance. Deleting a session removes its instance and
its snapshots. When a run starts on an instance other than the one the
last run ended on, the model is told: the line leads the message that
starts the run (`[sandbox restored from a filesystem snapshot taken after
turn 41. ...]`), or comes as mail from `sandbox` when the run has no new
message. A new session can
[start from the sandbox of an earlier one](session-sandboxes.md#starting-from-an-earlier-sessions-sandbox)
with `sandbox_from`: a copy of its files, without its conversation.

**Helpers.** A helper reference in `extraAgents` takes `"sandbox"`:
`share` (the default: the helper's session uses its caller's instance),
`fork` (its own instance, from a snapshot of the caller's taken at the
call; its writes do not reach the caller), `fresh` (its own instance from
its own `sessionSandbox`, or the caller's spec) or `none` (no sandbox;
refused at load for a helper with bash tools, skills with scripts or a
`sessionSandbox` of its own, when the tree has any). A tail call or a continue into another agent
keeps the session's sandbox; when that agent declares a different one, the
server logs `sandbox.declaration_ignored`.

**What runs inside.** Bash tools (v1 and v2 `oneshot`, `stream` and
`service`) run through `podman exec` in the instance, in `workdir`. The
directories of the agent's bash tools are mounted read-only at the same
paths. The scripts of skills run the same way, and the directory of each
skill that has scripts is mounted too. Only the variables a tool's call sets on top of the server's
environment (its envdir, `environment`, arguments, the session variables)
are passed, through the exec, never at create: a snapshot keeps the
container's configuration, and no secret is in it. Two variables are
added: `AGENT_SANDBOX=1` and `AGENT_SANDBOX_WORKDIR`. A tool with
`runtime.sandbox` is confined by bwrap inside the instance: the image has
to provide `bwrap`, the container gets `CAP_SYS_ADMIN` and `CAP_NET_ADMIN`
in its own user namespace so that bwrap can build its namespaces, and a
missing `bwrap` fails the run. `--sandbox landlock` cannot confine a tool
inside an instance and fails such an agent's load. The developer toolbox
(read, write, patch, search, directory, the build command) and the Lua `fs`
module work on the instance's files through `podman exec`. MCP servers of
an agent with a sandbox run one per session inside the instance
(`"runs": "sandbox"`, the default): their tool list is read at load from a
short-lived probe container of the same image, the server starts at the
session's first call to it, stops with the instance and starts again after.
`"runs": "host"` on an MCP server or a bash tools entry keeps it on the
host (an MCP server then shared by every session, as without a sandbox).
System, SQLite, OpenAPI and PostgREST tools run on the host.

**For the model.** The System Toolbox capability `sandbox` gives `status`
(the record, snapshots and limits) and `snapshot` with a `label`, a restore
point before a risky step; forking the session is the undo.

**Operator options.**

| option | what it sets | default |
|---|---|---|
| `--session-sandbox podman` | enables the backend; without it an agent with `sessionSandbox` fails to load | off |
| `--session-sandbox-images PATTERN` | glob an image must match (repeatable) | any |
| `--session-sandbox-allow-cap CAP` | a Linux capability an agent's `capAdd` may name (repeatable); an agent naming one not allowed fails to load, and an instance is never created with one | none |
| `--session-sandbox-no-host-mounts` | refuses every host directory in a container | any is allowed |
| `--session-sandbox-allow-mount DIR[:rw]` | refuses every host directory but `DIR` and those below, read-only; with `:rw`, `DIR` itself also read-write (repeatable) | any is allowed |
| `--session-sandbox-no-host-network` | refuses `net: host` | allowed |
| `--session-sandbox-disk-mb N` | what one session may write in its container; it is measured, and stopped beyond | no limit |
| `--session-sandbox-idle-seconds N` | `idle.afterSeconds` for agents that do not say | 300 |
| `--session-sandbox-keep N` | `snapshot.keep` for agents that do not say | 3 |
| `--session-sandbox-snapshot-max-age S` | `snapshot.maxAgeSeconds` for agents that do not say | no limit |
| `--session-sandbox-max-running N` | instances running at once on this host; a start beyond is refused | 8 |
| `--session-sandbox-disk-quota-mb N` | disk all snapshots add to the images their sessions started from; a snapshot beyond fails and leaves the instance | reported, not limited |
| `--session-sandbox-file-max-mb N` | the largest file `GET .../sandbox/file` (the web UI's file browser) reads from a sandbox; a larger one is `413` | 20 |
| `--session-sandbox-export` | lets a session's owner [download a snapshot](session-sandboxes.md#taking-a-snapshot-elsewhere), with every file in it (`agents-server` and `agents-exe serve`) | refused |
| `--session-sandbox-export-max-mb N` | the largest snapshot that may be downloaded; a larger one is `413` | 4096 |
| `--session-sandbox-exports N` | downloads at once; one more is `429` | 2 |
| `--session-sandbox-host-id ID` | this machine's sandbox host id, stable across restarts; [when to set it](session-sandboxes.md#several-servers-on-one-machine) | the hostname |

What the mount, network and disk options refuse, and what they cannot, is in
[session-sandboxes.md](session-sandboxes.md#operator-limits-host-directories-host-network-disk).

`--session-sandbox` and `--isolate-tools` are refused together. Retention:
a snapshot a session, an archive or a fork points at is never dropped;
beyond that, a session keeps its `keep` newest and drops those older than
the age limit. Each restore and snapshot adds a layer to the image chain;
a snapshot whose image would reach 100 layers is committed with `podman
commit --squash`, into one layer (a chain of 300 commits worked on
rootless overlay with podman 5.7, so this bounds the cost of a deep chain
rather than avoiding a hard limit). `GET /healthz` and the runner's stats
report, under `sandboxes`, the instances running on this host, the
snapshots and the bytes they use, and the limits in force (`max_running`,
`disk_mb`, `disk_quota_mb` with the `disk_quota_used_bytes` it counts, and the
defaults `keep`, `snapshot_max_age_seconds`,
`idle_seconds`).

**Processes.** A cancelled tool call (a timeout, a stop, a cancelled run)
stops the process inside the instance and its children: `podman exec`
does not forward a signal to the process it started, so each exec runs
under a small host shell that, when signalled, kills the exec's process
group inside. The image needs `/bin/sh`. `service` processes die when
their instance stops or is snapshotted: their handles become final with
`stopped: sandbox stopped` (or `sandbox snapshotted`), `processes list`
says so, and the next restore line names them (`2 service processes
stopped (bash_dev_server p_3f2a, ...)`).

**Restarts.** A container does not die with the server. At start the
server compares its records with the containers its database made:
a running one is adopted, a stopped one marked `stopped`, a missing one
`lost` (the next run restores from the newest snapshot, or the image, and
tells the model). A container its database made and has no record of is
removed, 10 minutes after it was made at the earliest. What another server's
database made is never touched, on the same machine and host id included; what
an earlier version made and this database does not know is kept, and named in
a `sandbox.kept` line with the command that removes it ([several servers on
one machine](session-sandboxes.md#several-servers-on-one-machine)). A run taken over by a server with
another host id fails with `409 sandbox_elsewhere`. At shutdown, running
instances are treated as idle, within 30 seconds.

**API.** `GET /v1/sessions/:id/sandbox` answers the record (without host
paths), its snapshots, the disk they use and the limits in force (404
`no_sandbox` when the session has none). `POST
/v1/sessions/:id/sandbox/stop` applies the idle step now; `POST
/v1/sessions/:id/sandbox/snapshot {"label"?}` takes a snapshot
(`reason: manual`). `GET /v1/sessions/:id/sandbox/recover` says what
recovering a stuck sandbox would do (its state, last error, last good
snapshot, and what `keep` and `discard` each keep and lose), and `POST
/v1/sessions/:id/sandbox/recover {"choice": "keep" | "discard", "resume"?}`
does it, never deleting a snapshot (`session-sandboxes.md`, "Recovering a
stuck sandbox"). `GET /v1/sessions/:id/sandbox/files?path=` lists a
directory of the running container and `GET
/v1/sessions/:id/sandbox/file?path=[&download=1]` serves one file (`nosniff`,
a sandbox CSP, `Content-Disposition`; `413` past
`--session-sandbox-file-max-mb`), both read with an exec inside and `409
sandbox_not_running` when it is not running. `GET
/v1/sessions/:id/sandbox/export` downloads a snapshot, on a server that allows
it ([Taking a snapshot elsewhere](session-sandboxes.md#taking-a-snapshot-elsewhere)). A delete's plan counts `sandbox_instances` and
`sandbox_snapshots`. Events on the session's feed: `sandbox.started`
(`from`: `image`, `stopped` or a snapshot id), `sandbox.snapshotted`
(`snapshot`, `kind`, `reason`, `size_bytes`, `seconds`), `sandbox.stopped`,
`sandbox.removed`, `sandbox.failed` (`step`, `detail`), `sandbox.recovered`
(`choice`, `started_from`, ...), each with `host`.
The TUI shows them in its status bar and as a `[sandbox running]` (stopped,
snapshotted, failed) badge on the conversation; the serve web UI shows the
state as a badge in the header and, in the history view, the snapshot each
archive holds. The badge opens the recovery panel (TUI: `Meta+R`); the
`files` button next to it browses the running sandbox's files, shows
images (SVG as an `<img>`), CSV and TSV as a table, text, and HTML in an
`<iframe sandbox>` without same-origin, and downloads any file. `agents-exe tui --session-sandbox podman` (and the same
options) gives the TUI's embedded runner the backend. `agents-exe check
--probe` reports whether podman is usable and each declared image is in the
local store (exit 2 when not).

**`agents-exe run`.** `agents-exe run --session-sandbox podman` (and the
same options) gives the root session of a run its own instance; without
the flag, an agent with a `sessionSandbox` fails to load, as under the
server. Helpers run in-tool under `run` and share the root's instance
(their reference's `sandbox` mode applies under the server only). With
`--session-file`, the records of the session and of its archives, and
their snapshot rows, are kept in the file under a `sandbox` key; at the
end of the run, `idle.then` applies at once (a snapshot and the instance
removed, by default; `stop` and `keep` stop it), and the next `run
--session-file` on that file restores the instance, the restore line
going with the run's prompt. Without `--session-file` nothing can resume the
session, so its instance and snapshots are removed at the end of the run.
The containers of a run carry a store id kept in the session file, so no
server and no run of another file takes them for its own. `agents-exe session-print`
prints a file's sandbox state and snapshot chain, and those of its
archives with `--with-archives`.

---

## MCP over HTTP

`POST /mcp` serves the agents to MCP clients over the
[Streamable HTTP transport](https://modelcontextprotocol.io/specification/2025-06-18/basic/transports#streamable-http).
Point a client at `http://127.0.0.1:8080/mcp`; with `--auth-tokens`, it must
send the same bearer token as REST clients.

* Each root agent is one tool, `ask_<slug>`, with a single string argument
  `prompt`. Parameters for the session that call creates can be set with
  `Agents-Param-<name>` headers or `_meta` — see
  [Setting parameters over MCP](#setting-parameters-over-mcp).
* A call creates a session, owned by the caller, and waits for its run (up to
  120 seconds). The result is the agent's final answer. `_meta.session_id`
  names the session, which is also visible through the REST API.
* If the run stops on deferred tool calls, the result (not an error) says
  so and lists the pending calls with their continuation tokens: complete
  them through `POST /v1/continuations/:token`. If the run is still going when
  the wait ends, the result gives the session id to follow.
* A failed run returns a result with `isError: true`.
* A body that is not a JSON-RPC message, or an empty batch, answers `400`
  with a JSON-RPC error (`-32700`, `-32600`). An unknown method answers
  `-32601`, and an unknown tool or bad arguments `-32602`, both inside a
  `200`.
* Every request gets a plain JSON response. Notifications answer `202`.
  The server sends no requests or notifications of its own, so `GET /mcp`
  answers `405`. MCP sessions (`Mcp-Session-Id`) are not used.
* Supported protocol versions: `2025-06-18`, `2025-03-26`, `2024-11-05`.

For the stdio MCP server that runs agents without storing sessions, see
[mcp.md](mcp.md).

---

## Restarts and shutdown

On `SIGTERM` or `SIGINT`, the server:

1. stops accepting connections;
2. ends event streams and answers waiting requests with the current state;
3. gives other open requests the grace period (`--shutdown-grace`);
4. cancels active runs, storing their sessions;
5. closes the database.

On start, sessions left `running` by a crash are stored with the status their
turns imply. Their interrupted step is lost, and background tool calls they
were running are reported to the LLM as orphaned on the next run, unless the
call had ended and only its result was not stored yet: the LLM then gets that
result. A result it already had is not sent again. Nothing is
resumed automatically: `resume` them. A message that was unread is then read
with the rest. When the crash came after the last answer was stored, the session
is `idle`, and an unread message that [starts the next
run](#a-message-posted-during-a-run) does so at the start of the server.

A session whose running calls belong to tools marked `rerunOnRestart` is the
exception: the server starts a run on it at startup, which starts those calls
again, and logs `sessions.resumed_for_reruns`. So that this also holds for an
ordinary restart, a graceful shutdown does not cancel the run of such a
session: it stops it and leaves the session stored as `running`, as a crash
would. See [async-tool-calls.md](async-tool-calls.md) (Across a restart).

Another case is decided at startup rather than on the next run, and comes
before the one above (no call is run again then): when a recovered
session's agent has a required parameter with no value left (a secret
`session`-scope value is memory-only, so the restart lost it), its running
calls are failed right away with a message naming the parameters, the
session's `status_detail` reads `params_required: <names>`, and the log
carries a `sessions.params_required` line. A `resume` or message without
those `params` is refused with `422 params_required`; one that carries them
goes on, and the LLM sees why the calls failed. Non-secret session values
are stored with the session and need no resupply.

Background tool calls (`runAsync`) live in the server process. They survive
between runs of a session, but not a restart: a call in flight is then lost,
or run again from the start when its tool is marked `rerunOnRestart`. A
session is not dropped at
the TTL while one of its background calls is still running: it is kept until
they finish. A lost call keeps neither the session in memory nor its
[sandbox](session-sandboxes.md) running. Deferred calls are the durable kind:
their tokens stay valid across restarts.

---

## Reading the agent files again

`SIGHUP` makes the server read its agent files again, without a restart and
with no run stopped:

```bash
sudo systemctl reload agents-server     # or: kill -HUP <pid>
```

What it reads are the `--agent-file`s it was started with. `agents-exe serve`
without `--agent-file` and `--agent` reads `agentsFiles` and
`agentsDirectories` of its configuration again, so it finds files that were
added. Nothing in the API does this: who can only call the API can't make the
server load a file.

| The file is | New sessions | Open sessions |
|---|---|---|
| new | can use the agent | |
| changed, or a file it uses is (a helper, a tool, a skill) | get the new version | keep the version they have |
| broken | get the last version that loaded | keep the version they have |
| deleted, or not listed any more | `404 unknown_agent` | keep the version they have |

* An open session is one that ran or was created since the server started. It
  keeps its version as long as the server runs, also when it is idle beyond
  `--live-session-ttl`. A session from before the start takes the version there
  is when it next runs.
* **After a restart** every session gets the file as it is then, as
  always. If it was deleted, the session can be read, not resumed.
* A version is the agent's settings and its list of tools. The script of a bash
  tool runs from its file, so an edit of a script that is there already counts at
  once, for open sessions too, as it did before.
* A fork, and `continue` with an `agent`, take the current version.
* A file that doesn't load is logged with the reason (`agents.file_not_loaded`),
  and doesn't keep the others from loading. So is a file with the slug of
  another: the file that has it keeps it.
* When the configuration itself can't be read, nothing changes
  (`agents.not_reloaded`).
* A `.tramaj` template that takes its values from the session is read again in the
  same way. Its text counts as it was at the last reload: an edit without a
  signal changes nothing.
* The limits the server was started with (images, mounts, network, capabilities)
  apply to a file that is read again as they did at the start.
* Read at the start only, and not again: API keys, `--set` and `--pin`, template
  libraries, tokens, every other setting. An agent stored in the database that
  a file's slug hid at the start is not loaded until a restart.
* The MCP servers of a replaced version stop once no session has it, idle ones
  counted: they can run until these sessions are deleted or the server restarts.
* Several signals in a row make one reload; one that comes during a reload makes
  one more after it. `agents.reloaded` in the log says what changed.
* Each server of a shared database reads its own files: signal all of them.

A terminal that closes sends the same signal. A server started in one still
stops then, unless it runs under `nohup`.

---

## Running as a service

Both `agents-server` and `agents-exe serve` are already service-ready: every
path either needs is a flag, they log JSON lines on stderr (see
[Logs](#logs) below), `SIGTERM`/`SIGINT` trigger the graceful shutdown
described above (`--shutdown-grace` bounds it), and `recoverOnStartup` runs
before the first request is accepted. A `systemd` unit only needs to point
one at the right files and restart it on crash.

Ready-made units live in `bundling/systemd/`:

* `agents-server.service`: the system-wide unit below, for `agents-server`.
  `sudo install -Dm644 bundling/systemd/agents-server.service /etc/systemd/system/agents-server.service`,
  edit the paths, then `systemctl daemon-reload` and `enable --now`.
* `agents-server.user.service`: a per-user unit that also listens on
  `$XDG_RUNTIME_DIR/agents-server.sock` (`--socket`). `install -Dm644
  bundling/systemd/agents-server.user.service ~/.config/systemd/user/agents-server.service`,
  put `agent.json` and `keys.json` in `~/.config/agents-server/`, and the
  binary at `~/.local/bin/agents-server`, then `systemctl --user daemon-reload`
  and `systemctl --user enable --now agents-server`. The server creates and
  owns its socket (it does not use systemd socket activation), so this is a
  plain service, not a `.socket` unit. To listen on the socket only, replace
  its `--bind` and `--port` with `--no-tcp`.

Create a user and directories for its state, put the agent files, API keys
and token file somewhere readable, and write a unit. This one uses
`agents-exe serve`, so agents-exe.cfg.json in `WorkingDirectory` can carry
the agent files instead of repeating `--agent-file`; `agents-server` works
the same way with `ExecStart=/usr/local/bin/agents-server` and the agent
files always on the command line:

```ini
# /etc/systemd/system/agents-server.service
[Unit]
Description=agents-server
After=network.target

[Service]
Type=simple
User=agents-server
Group=agents-server
ExecStart=/usr/local/bin/agents-exe serve \
    --agent-file /etc/agents-server/weather.json \
    --api-keys /etc/agents-server/keys.json \
    --db /var/lib/agents-server/agents.db \
    --bind 127.0.0.1 \
    --port 8080 \
    --auth-tokens /etc/agents-server/tokens.json \
    --shutdown-grace 10
# systemctl reload: read the agent files again.
ExecReload=/bin/kill -HUP $MAINPID
Restart=on-failure
RestartSec=2
# The database directory must exist and be writable before the first start.
StateDirectory=agents-server
WorkingDirectory=/var/lib/agents-server

[Install]
WantedBy=multi-user.target
```

```bash
sudo systemctl daemon-reload
sudo systemctl enable --now agents-server
```

* `--bind 127.0.0.1` keeps the service off the network; put a reverse proxy
  (for TLS, or to publish it beyond this machine) in front of it, let the
  server [get its own certificate](#https-with-its-own-certificate), or add
  `--cors-origin` if a browser page on another origin on this machine needs
  to reach it directly (see [Authentication](#authentication)). Any program
  on this machine still reaches a loopback port; `--socket PATH --no-tcp`
  opens none (see [On a Unix socket only](#on-a-unix-socket-only)).
* `--auth-tokens` is strongly recommended for anything not strictly
  loopback-only: see the warning at the top of this document.
* The server writes one JSON object per line to stderr, with no other output
  on stdout; under `systemd` that means `journalctl -u agents-server -f`
  shows the log stream directly, one JSON line per entry, without extra
  timestamps or framing getting in the way of `jq`. `journalctl -u
  agents-server -o cat | jq .` is a convenient way to filter it.
* On `sudo systemctl stop agents-server` (or a redeploy), `systemd` sends
  `SIGTERM`: the server stops accepting new connections, ends event streams,
  answers waiting requests with their current state, and gives other open
  requests up to `--shutdown-grace` seconds before it cancels active runs
  (storing their sessions) and exits. Set `TimeoutStopSec` in the unit at
  least a few seconds above `--shutdown-grace`, or `systemd` may `SIGKILL`
  the process before the grace period elapses.
* `Restart=on-failure` restarts the service if it exits non-zero (for
  example, a database it cannot open); it does not restart on a clean
  `systemctl stop`. `recoverOnStartup` then picks up sessions a crash left
  `running`, as described above.

### On a Unix socket only

Without `--auth-tokens`, any local program that reaches the loopback port can
run the agents. `--no-tcp` leaves the Unix socket as the only way in, so file
permissions decide who gets there:

```bash
agents-exe serve --socket /run/agents/agents.sock --no-tcp
curl --unix-socket /run/agents/agents.sock http://localhost/healthz
```

* The server refuses to start with `--no-tcp` and no `--socket`. `--bind` and
  `--port` are not used, and `server.started` logs both as `null`.
* The socket is created `0600`: only the server's own user (and root) can
  connect. A reverse proxy running as another user needs a relay in between,
  such as `systemd-socket-proxyd`.
* A proxy forwards the browser's `Origin`. Without `--auth-tokens`, name the
  public origin with `--cors-origin https://agents.example`, or its requests
  get `403 forbidden_origin`.
* `/openapi.json` names no server address. A client reads that as the address
  it fetched the document from.

### HTTPS with its own certificate

With the `--acme-*` options the server gets a TLS certificate from an ACME
server such as Let's Encrypt, renews it, and serves HTTPS without a proxy in
front. Without them nothing changes.

```bash
agents-exe serve \
    --bind 0.0.0.0 --port 443 \
    --auth-tokens /etc/agents-server/tokens.json \
    --acme-domain agents.example.com \
    --acme-contact admin@example.com \
    --acme-directory letsencrypt-staging \
    --acme-state-dir /var/lib/agents-server/acme
```

What you need first:

* **DNS.** An `A` (and/or `AAAA`) record of each `--acme-domain` leads to this
  machine. If there is an `AAAA` record, the server must answer over IPv6 too.
  Wildcards are not supported.
* **A port the ACME server can reach from the Internet.** It always connects
  to port 443 (`tls-alpn-01`) or port 80 (`http-01`) of the domain. Listen on
  that port, or forward it to `--port` or `--acme-http-port`, without anything
  ending TLS on the way for `tls-alpn-01`. `--bind` is `127.0.0.1` unless you
  change it, which only suits a forward on the same machine.
* **The right to listen there.** Ports below 1024 need a privilege. In a
  systemd unit, `AmbientCapabilities=CAP_NET_BIND_SERVICE` gives it without
  running as root (the programs the agents run inherit it too); forwarding the
  port gives none.
* **A private state directory.** `--acme-state-dir` belongs to the server's
  user, mode `0700`: created so when missing, refused at startup when other
  users can access it. With systemd, `StateDirectory=agents-server` is
  `0755`, so name a directory below it, as above. It holds `account.jwk` (the
  account key) and, per domain, `key.pem` and `certificate.pem`; the keys are
  `0600`. Keep it across restarts: without it each start orders new
  certificates, and Let's Encrypt limits how many you get.
* **`--auth-tokens`.** The server is on the Internet: without tokens anyone
  can run the agents. The chat page is then not served, even on a loopback
  `--bind`.

Start with `--acme-directory letsencrypt-staging`: it tries the whole setup
without using up the limits of the real one, but **browsers and clients do not
trust its certificates**. Once `certificate.obtained` is in the log, change to
`letsencrypt` **and to another state directory**: a stored certificate is
served until it is due for renewal, whichever server it came from. There is no
default, so that neither happens by accident. Using an ACME server means
agreeing to its terms of service. Servers that ask for an external account
binding are not supported.

How it behaves:

* `--port` speaks HTTPS only. Before the first certificate (a few seconds,
  when all goes well) TLS handshakes fail, and plain HTTP gets an error: the
  server never falls back to it.
* An order that fails or hangs does not stop the server. The log says why
  (`certificate.failed`) and when it is tried again: after 2 minutes, then
  twice as long each time, up to 6 hours. Until then the certificate it has
  stays in use.
* A certificate is renewed after two thirds of its lifetime, without a
  restart. Each domain has its own; a client that asks for another name gets
  the first domain's.
* The plain HTTP listener (`--acme-http-port`) answers the challenges of the
  current order, redirects requests for the `--acme-domain`s to HTTPS
  (`308`), and answers `404` to everything else. No route of the server is
  reachable there, with or without a token. If the port cannot be opened, the
  server does not start. With `tls-alpn-01` it is optional.
* `--socket` stays plain HTTP, next to HTTPS. `--no-tcp` cannot be used with
  these options.
* `tls-alpn-01` needs TLS 1.3, which Let's Encrypt uses.

---

## Logs

The server writes one JSON object per line on stderr, with `ts`, `kind`,
and, when known, `session_id`:

| `kind` | Fields |
|---|---|
| `server.started` | `bind` and `port` (`null` with `--no-tcp`), `socket`, `agents`, `admin_owners`, `database`, `authentication` (`bearer` or `none`), `ui`, `warning` when authentication is off, and `acme` (`domains`, `directory`, `challenge`, `http_port`) with `--acme-domain` |
| `certificate.requested`, `certificate.obtained`, `certificate.loaded`, `certificate.unusable`, `certificate.failed` | `domain`, and `valid_until` (obtained, loaded), `reason` (unusable, failed), `next_attempt` (failed). See [HTTPS with its own certificate](#https-with-its-own-certificate) |
| `connection.failed` | `reason`: with `--acme-domain`, a TLS handshake that failed or plain HTTP sent to the HTTPS port (common on a public address) |
| `http.request` | `method`, `path`, `status`, `ms` (when the response starts) |
| `session.failed` | `session_id`, `reason`, `category`, and `limit_seconds` for a time limit (see below) |
| `run.started`, `session.updated`, `calls.deferred`, `run.stopped`, `tool.started`, `tool.completed`, `tool.progressed`, `subcall.started`, `subcall.completed`, `subcall.failed`, `session.created`, `session.deleted`, `hook.failed` | `session_id` |
| `llm.request` / `llm.response` | `bytes`, token counts |
| `llm.http` | `method`, `host`, `path`, `status` |
| `sessions.recovered` | `session_ids` |
| `sessions.params_required` | `session_id`, `params`: a recovered session whose running calls were failed because these required parameters are no longer bound |
| `agents.reloaded` | `added`, `changed`, `removed`, `unchanged` (slugs), `failed` (how many files): the agent files were [read again](#reading-the-agent-files-again) |
| `agents.file_not_loaded` | `file`, `reason`, `kept` (the slug whose last good version stays, if any): a file that did not load then, or that was left out at the start for [what a session may type](#what-a-session-may-type) (without `kept`) |
| `agents.not_reloaded` | `reason`: nothing was read again |
| `agents.stored_skipped` | `slug`, `reason`: a stored agent hidden by an agent file |
| `agent_tree.warning` | `message`: an agent loaded, but not as its file asks, such as skills from a git repository that is out of reach |
| `agent_tree`, `tool`, `tool.portal` | `event`: what the agent loader and the tools reported |
| `llm.images_refused` | `images`, `files`, `error`: the provider refused a request with that many images and files (PDFs); it is made again without them |
| `llm.backoff` | `attempt`, `delay_seconds` |
| `tool_call.queued`, `tool_call.started`, `tool_call.progressed`, `tool_call.completed`, `tool_call.failed`, `tool_call.timed_out`, `tool_call.cancelled` | `session_id`, `conversation_id`, `tool_call_id`, `tool`, `provider_call_id`, and per step `queued_ms`, `elapsed_ms`, `error`, `timeout_seconds`, `payload_bytes`; `sub_agent` for a sub-agent's call. The lifecycle of a background tool call, see [async-tool-calls.md](async-tool-calls.md) (Logs) |
| `server.hangup` | `SIGHUP` came |
| `server.signal`, `server.stopping`, `server.stopped`, `server.failed` | |

Prompts, LLM payloads, HTTP headers, and API keys are never logged.

`session.failed` says why the run failed. `reason` is the text the
session's `status_detail` holds. A request without an answer is a sentence
with the host and the cause, never the request itself. In any other text the
log blanks credential headers (`Authorization`, `Proxy-Authorization`,
`X-Api-Key`, `Api-Key`, `Cookie`, `Set-Cookie`) and any `Bearer` token. It keeps at most 4096 characters, then says how
many more were cut. `category` is
the session's [`cause`](#why-a-run-failed-cause), and `limit_seconds` its
`cause_limit_seconds`, when there is one.

```json
{"ts":"…","kind":"session.failed","session_id":"4ed4…","category":"llm_connection",
 "reason":"could not reach llm.example.com:8000: connection refused"}
```

---

## Embedding the runner in your own program

The server is a thin layer over two library modules, which a Haskell
program can use directly:

* `System.Agents.Host.withHost` loads agent files and opens the database.
* `System.Agents.Host.Runner` provides `createSession`, `postMessage`,
  `resume`, `completeCall`, `cancelRun`, `awaitRun`, `deleteSession`, and
  `subscribe` / `subscribeSTM` for events.

```haskell
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

import Prod.Tracer (silent)
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.SessionStore (SessionMeta (..))

main :: IO ()
main = do
    let cfg = defaultHostConfig ["weather.json"] (Just "keys.json") "agents.db"
    withHost cfg silent $ \host ->
        withSessionRunner host $ \runner -> do
            Right meta <- createSession runner "weather" (NewMessage "Weather in Paris?" [] False) (Just UntilBlocked)
            Right (stopped, _) <- awaitRun runner meta.smSessionId 120
            print stopped.smStatus
```

The HTTP layer itself is in `examples/agents-server/src/AgentsServer/Api.hs`.

### Clients

`System.Agents.Host.Client` (`todos/os-as-standalone-server.md` Phase 3a)
gives the same operations as a `RunnerClient`: one `Command` in, one
`Reply` (or a `RunnerError`) out, plus a live event feed, instead of a
bag of separate `SessionRunner` functions. `System.Agents.Protocol` owns
the `Command`/`Reply` sum types and their JSON, so a future HTTP or Unix
socket client can speak the same wire shape `inProcessClient` already
dispatches in-process:

```haskell
data RunnerClient = RunnerClient
    { rcCommand   :: Command -> IO (Either RunnerError Reply)
    , rcSubscribe :: SubscribeScope -> Maybe EventSeq -> IO (Either ReplayUnavailable Subscription)
    }

inProcessClient :: Maybe Text -> SessionRunner -> RunnerClient
```

The `Maybe Text` is the client's own identity (an owner, or `Nothing`),
used for `CreateSession`, `SpawnSession`, `SendMail` and `ForkSession` --
a `Command` never carries a caller-asserted owner of its own to trust.
`System.Agents.Host.Client` also has a typed helper per operation
(`createSession`, `postMessage`, `resumeSession`, `completeCall`,
`cancelRun`, `cancelAttachedCalls`, `pauseSession`, `sendMail`, `listMail`,
`forkSession`, `listSessions`, `getSession`, `listAgents`, `getAgent`,
`deleteSession`, `awaitRun`, `stats`, `subscribeAll`) that builds the
`Command` and unwraps the expected `Reply`, failing with `UnexpectedReply`
(code `unexpected_reply`) on a mismatch -- which only a bug in a
`RunnerClient` implementation can provoke, `inProcessClient`'s dispatch
being total over every `Command` constructor:

```haskell
import System.Agents.Host.Client

main :: IO ()
main = withHost cfg silent $ \host -> withSessionRunner host $ \runner -> do
    let client = inProcessClient Nothing runner
    Right meta <- createSession client "weather" (Just (NewMessage "Weather in Paris?" [] False)) (Just UntilBlocked) mempty
    Right (stopped, _) <- awaitRun client meta.smSessionId 120
    print stopped.smStatus
```

`System.Agents.Host.Client.Http.httpClient` is the second implementation:
the same `RunnerClient` over this server's HTTP API, so the program above
runs unchanged against a server started elsewhere:

```haskell
import System.Agents.Host.Client.Http

main :: IO ()
main = do
    endpoint <- either fail pure (parseEndpoint "http://127.0.0.1:8080")  -- or "unix:///run/agents.sock"
    client <- httpClient (defaultHttpClientConfig endpoint){hccToken = Just "alice-token"}
    Right meta <- createSession client "weather" (Just (NewMessage "Weather in Paris?" [] False)) (Just UntilBlocked) mempty
    Right (stopped, _) <- awaitRun client meta.smSessionId 120
    print stopped.smStatus
```

Each `Command` maps onto one route of the table above (`SpawnSession` and
`createSessionAsChild` onto `POST /v1/sessions` with `parent`, `AwaitRun`
onto `GET /v1/sessions/:id?wait=true`, `Stats` onto `/healthz`,
`ListSessions` onto as many `GET /v1/sessions` pages as its `limit` needs).
An error answer decodes into the `RunnerError` its code names, with the
session, token, agent or turn the command named put back; one that is not
a runner error (`unauthorized`, `bad_request`, ...), a connection failure,
or an undecodable answer is `TransportError` (code `transport_error`).
`rcSubscribe` follows `GET /v1/events` (or one session's stream), answers
`ReplayUnavailable` from the `Agents-Replay` header exactly when the
in-process runner would, and reconnects a dropped or stalled stream on its
own with `Last-Event-ID`, never delivering an event twice. `AllSessions`
falls back to `scope=owner` when the server refuses `scope=all` (a
non-admin token). The token goes in `Authorization` on commands and in
`?access_token=` on streams.

## Not yet supported

* Tool isolation by default, and for every tool kind: it is opt-in
  (`--isolate-tools`), covers bash and MCP tools only, and needs a worker
  you provide. See [Isolating tool calls](#isolating-tool-calls).
* Issuing or rotating per-owner API keys over the API: the files are read
  at startup.

See `todos/web-server-embedding.md` for the design and the planned work.
