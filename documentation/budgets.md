# Budgets (buckette)

A fleet of agents can spend from one budget held by
[buckette](https://buckette.co): every LLM completion is reported to a
bucket, and a run can be made to **reserve** what it may spend before it
starts, so a fleet is paced by its allowance instead of finding out at the
end of the month.

To cap what one run of an agent may spend, no buckette is needed: see
[Limits of one run](#limits-of-one-run-without-buckette-runlimits).

Everything here is **optional and off by default**. Without a `buckette`
configuration no budget code runs, and nothing changes for agents without a
`budget` field. The design is `todos/buckette-integration.md`; this page is
how to use it.

## Limits of one run, without buckette: `runLimits`

An agent file can say what one run may do at most:

```json
{
  "runLimits": {
    "completions": 30,
    "tokens": 1000000,
    "toolCalls": {"bash_read_page": 25},
    "maxOutputTokens": 4000,
    "onLimit": "degrade"
  }
}
```

| Field | Meaning |
|---|---|
| `completions` | Requests to the model. |
| `tokens` | Tokens of those requests and their answers: the total the provider reports, cached ones included, or an estimate (four bytes to a token) when it reports none. |
| `toolCalls` | Calls per tool, by the name the model calls it by. Tools that are not named have no limit. `0` allows none. |
| `maxOutputTokens` | What one answer may hold. Sent with every request, as `max_tokens` (`max_completion_tokens` to `api.openai.com`); the provider applies it, and cuts a longer answer off. With the `claude-v1` flavor it must be over 10000, the thinking that flavor asks for. |
| `onLimit` | What a run past one of the first three does: `stop` (the default), or `degrade`: one last completion, without tools, to answer from what it has. |

Every field is optional; an agent without the block runs as before. The
process counts by itself, whatever the buckette flags say (`--no-budget`
included). An agent may have a `budget` too: both apply, `runLimits` first.

**At a limit** the run ends as one that buckette refuses does (see
[When the budget says no](#when-the-budget-says-no)): the session is `paused` with
the reason as its status detail, such as `budget_run_limit: the run reached a
limit of its agent file (runLimits.completions: 30)`, with a `budget.refused`
event; `run` and the `session` commands print it on stderr and exit 75; a
helper's caller gets what the helper produced, and the reason.

* **`completions` and `tokens` are checked before each request.** So a run
  can pass `tokens` by about one request, and `degrade` adds one more to both.
* **A tool call over its limit does not run**: the model gets a refusal as its
  result, and the run ends at its next request. The calls a Lua script makes
  (`tools.call`) count, and so do calls that a client answers.
* **A run** goes from a message to the final answer. It goes on, with its
  count, while it waits for a deferred call, after a pause or a cancel, over a
  tail call (whose agent's own limits then hold as well) and over a
  compaction. After a restart of the process, the count is rebuilt from the
  session's turns since its last final answer; what a compaction or a tail
  call archived is not in it.
* **Resuming a session that a limit paused starts a new run**, with a new
  count. The `session` commands keep no such state: there, the count goes on
  until the limit is raised.
* **A helper is not counted in its caller.** Its runs have the limits of its
  own file. To bound how often it is called, limit the tool that calls it
  (`"io_prompt_agent_<slug>": 3`).

`agents-exe check` warns about a name in `toolCalls` that the agent has no
tool for. This is a limit per run, not per day: a schedule that fires every
minute spends a run's worth every minute.

## Setting up (once per fleet)

1. **A tenant.** On buckette's console, with a person approving: create a
   tenant on a plan. Keep its URL (`https://<...>.api.buckette.co`): it is
   `buckette.url` below. The admin key it gives is for setup only.
2. **The fleet bucket**, with the admin key: `POST /buckets` with its
   dimensions (`tokens`, `usd`, ...). Start them in `Reporting` mode, which
   never refuses, to watch a fleet before pacing it; switch the dimensions
   you want to pace to `Locking` later. Give the bucket a reservation policy
   (`PATCH /buckets/:id` `{"pbrReservationPolicy": {"default_ttl_seconds":
   900, "max_ttl_seconds": 3600}}`) so a crashed run's hold frees itself,
   and, when runs of different importance share it, its classes
   (`PUT /buckets/:id/class-config`, see "Classes" below).
3. **The run-time key**: `POST /api-keys` with `ScopeConsume` and
   `ScopeRead` only, confined to the bucket (`cakreBucketId`), and limited
   to the classes this machine may spend as (`cakreClasses`). Put it in the
   `--api-keys` file under an id of your choice; never give agents-exe the
   admin key.
4. Point agents-exe at it (next section) and run `agents-exe check --probe`.

## The process: `buckette`

In `agents-exe.cfg.json`:

```json
{
  "buckette": {
    "url": "https://euw1-xxxx.api.buckette.co",
    "key": {"tag": "ApiKey", "contents": "buckette"},
    "bucket": "5f0c...",
    "class": "batch",
    "agentClasses": {"re-index": "backfill"},
    "labels": {"fleet": "nightly"},
    "onUnreachable": "closed",
    "timeoutMs": 5000,
    "retries": 2
  }
}
```

| Field | Meaning |
|---|---|
| `url` | The tenant's URL. With `key`, it turns budgets on. |
| `key` | Where the key is: `{"tag": "ApiKey", "contents": "<id in the --api-keys file>"}` (the usual way), `FileSystem`, `EnvVar` or `Command`. An inline value (`Given`) is refused. |
| `bucket` | The bucket of agents whose `budget` names none. |
| `class` | The class this process's runs spend as. |
| `agentClasses` | A class per agent slug, for the agents that differ. |
| `labels` | Added to the metadata of every request (who spent it). |
| `onUnreachable` | `closed` (default): a run that must reserve does not start while buckette cannot be reached. `open`: it runs unreserved, and its usage is reported when buckette is back. |
| `timeoutMs`, `retries` | Per request (5000 and 2 by default). Only unreachable answers are retried. |

The same as flags, which win over the file, global to the process (before
the command) and accepted by `agents-server` too: `--buckette-url URL`,
`--buckette-key ID`, `--budget-bucket BUCKET`, `--budget-class CLASS`,
`--agent-class SLUG=CLASS` (repeatable), `--budget-on-unreachable
open|closed`, `--budget-dry-run`, `--no-budget`.

* `--no-budget` runs agents that have a `budget` without it: nothing is
  reported or reserved (traced as `budget.disabled`). Without it, an agent
  with a `budget` on a process with no buckette configuration **does not
  load**, except on a server that lets [a session bring one](#a-session-with-its-own-budget).
* `--budget-dry-run` reports as usual but reserves nothing and refuses
  nothing: each run asks `/check` for its hold and traces
  `budget.would_refuse` when it would have been refused. Use it before
  switching a fleet to `reserve`.

The key never appears in logs, traces, session files or tool environments.

## The agent: `budget`

```json
{
  "slug": "nightly-digest",
  "budget": {
    "mode": "reserve",
    "bucket": {"id": "5f0c..."},
    "report": {
      "turns": "turns",
      "tokens": {"total": "tokens"},
      "cost": {"dimension": "usd", "perMillion": {"prompt": 3, "completion": 15}},
      "metadata": {"team": "search"}
    },
    "run": {
      "hold": {"tokens": 200000},
      "grow": {"tokens": 100000},
      "max": {"tokens": 1000000},
      "ttlSeconds": 900,
      "wrapUp": {"tokens": 20000},
      "onRefused": {"atStart": "stop", "midRun": "degrade", "waitSeconds": 600}
    }
  }
}
```

An agent file carries **no class**: a `class` key is a load error. The
class is the process's choice (`class`, `agentClasses`, `--agent-class`).

### `mode: "report"` (the default)

After each completion, what the provider says it used is reported to the
bucket (`consume`, `Partial`), in the background: a run never waits for it
and is never refused. `report` maps usage to the bucket's dimensions:

* `turns`: a dimension counting one per completion.
* `tokens`: provider usage fields (`prompt`, `completion`, `total`,
  `cached`, `thinking`) to dimensions.
* `cost`: money, per million tokens of each field, into one dimension.
* `metadata`: added to each report, with `agent`, `session`, `model` and
  the process's `labels`.

* `container`: the time and the disk of a session's container, see
  [below](#the-sessions-container-reportcontainer). Not counted unless named.

A provider that returns no usage is counted from the bytes (four to a
token) and the report is flagged `estimated`. What a `Locking` dimension
cannot take is traced `budget.overrun`.

### The session's container: `report.container`

For a session with a [container](session-sandboxes.md), its time and its disk can
be reported too. Each is counted only when the agent's file names a dimension for it:

```json
"report": {
  "tokens": {"total": "tokens"},
  "container": {"seconds": "container_seconds", "diskGbHours": "disk_gb_hours"}
}
```

* `seconds`: how long the container ran, from its start to its end as podman says
  them, the idle time after the answer included.
* `diskGbHours`: what the session's snapshots take on the disk, times how long:
  gigabytes (10^9 bytes) times hours. 2 GB kept for a day are 48, every day, until
  the snapshots are gone. So the sum of a day is the disk of that day: divided by
  24, it is the average number of gigabytes.

The size is that of the layers that the session's own snapshots add to its image.
Snapshots share layers, and each layer counts once per session; the image itself
isn't counted. A layer that two sessions hold (a fork that took a snapshot of its
own) counts for both. What a container has written is counted from its first
snapshot on. A snapshot that outlives its deleted session, because a fork started
from it, is not counted any more.

Each report is a `consume` of its own, with `kind: "container"`, the `image`, and
the `agent`, `session`, `model` and labels that the tokens have. When the bucket
doesn't have a dimension, its part is not counted, with one `budget.unmapped` trace,
and the tokens are reported as ever. Nothing of it is ever held or refused: also with
`mode: "reserve"`, it is only reported, and `run.hold` can't name these dimensions.

**When**: at the end of each run, when the container stops, when the session is
deleted, when the server stops, and about once an hour in between, for the disk of a
session that does nothing too. A report is booked at the moment it is made.

**Who pays**: the session that holds the container. A helper that shares it isn't
counted for it, whatever the helper's own file says; one with a container of its own
(`fork`, `fresh`) is a session of its own here, as is a fork or a session started with
`sandbox_from`.

**Restarts**: what was counted and isn't reported yet is in the database, next to the
sandbox's record. A container that runs on while no server does is counted for that
time when a server finds it again; one that ended meanwhile, until its end. Servers that
share a Postgres don't count a second twice. A report whose answer got lost is sent
again with the same idempotency key.

**What can be lost**:

* the time since the last look (ten minutes at most while a server runs) of a container
  that somebody else removed;
* what buckette refuses for another reason than the key, and a report that had no answer
  for six days, each with a `budget.report_lost` trace;
* for [a session's own budget](#a-session-with-its-own-budget), what has no key when the
  session is deleted (see there).

An agent whose file gets `container` while its container runs is counted from
the next run on, not for the time before. When it is taken out, counting ends with
the next run. `agents-exe run` reports at its end; with a session file, the disk of the
time between two commands is reported by the next one.

### `mode: "reserve"`

A run (from a message to the model's final answer) **holds** `run.hold`
before its first completion. Completions are counted against the hold
locally; when the next one would not fit (the last one plus a quarter), the
hold **grows** by at least `grow`, never beyond `max`. The hold is
refreshed at half its `ttlSeconds`. When the run ends, however it ends, the
hold is **settled**: what was used is committed, the rest goes back.
Dimensions the report maps but the hold does not are reported per
completion as in `report` mode.

After a restart, a session's run finds its hold again (by the hold's
`session` metadata) instead of taking another.

`run.settleEvery: N` settles a long run on the way: after N completions
the hold is committed (what was used) and a new one is taken before the
next completion, so a crash loses at most N completions' usage. A refusal
of that new hold is a mid-run refusal (`midRun`).

### When the budget says no

A refusal is either **`budget_exhausted`** (the allowance does not have it)
or **`budget_protected`** (it has it, but a class floor keeps it for more
important work: the system working as meant). First, `waitSeconds`: the
run retries until then, sleeping until buckette's ETA when it gives one.
Then:

| `onRefused` | At the start (`atStart`) | During the run (`midRun`) |
|---|---|---|
| `stop` (default) | The run does not start. | The run stops before its next completion. |
| `ask` | As `stop`, and the client is asked to decide (below). | Same. |
| `degrade` | Not allowed. | One last completion with no tools and a note asking for a final answer, paid by `wrapUp`; then the run stops. Needs `wrapUp`. |

A stopped run leaves its session **paused** with the reason as its status
detail (`budget_exhausted: ... (tokens short by 1200); retry possible in
3600s`); resuming it asks again. `agents-exe run` prints the reason and
exits **75** (`EX_TEMPFAIL`): a cron job can reschedule on it.

When buckette cannot be reached, `onUnreachable` decides (per agent with
`run.onUnreachable`, else the process's): `closed` waits up to
`waitSeconds` then stops with `budget_unreachable`; `open` runs unreserved.
A bad key, a missing bucket or a class the key may not use is a
configuration error (`budget_config_error`), never a shortfall.

### Deciding (`ask`)

The server emits `budget.refused` with `needs_decision: true` (and
`reason`, `message`, `shortfall`, `eta_seconds`). Answer with:

```
POST /v1/sessions/:id/budget-decision
{"decision": "retry"}                     # ask the budget again (a run starts)
{"decision": "unreserved", "turns": 5}    # the next 5 completions run unreserved, reported only
{"decision": "stop"}                      # stay paused
```

The decision and its author are traced (`budget.decision`) and emitted as
an event. In the TUI the status bar shows the refusal; `M-g` retries and
`M-u` runs unreserved for the number of completions written in the editor
(1 by default). A one-shot run has nobody to ask: `ask` is `stop` there.

## Tools

An agent with a `budget` also pays for what its **tool calls** use: page
loads, money spent by an API, a licence seat, a slot. Nothing changes for an
agent without `budget`, nor on a process without buckette.

### What a call declares

A call's resources come from three places, merged per name (the last one
wins; `"kind": "none"` silences one):

1. A bash tool's `describe` (protocol 2): `resources` (see
   `documentation/binary-tool.md`, Protocol v2: resources).
2. An MCP tool's `_meta["buckette/resources"]` in `tools/list`: the same
   list. One that does not parse is ignored for that tool, with a
   `budget.meta_ignored` trace when the agent is built.
3. The agent's own `budget` decorators, for any tool (builtin toolboxes,
   OpenAPI, PostgREST, Lua, helper agents...), in
   `toolCallPolicyConfig.wrappers`:

```json
"toolCallPolicyConfig": {
  "default": {"tag": "runSync"},
  "rules": [],
  "wrappers": [
    { "match": {"tool": "http_*"},
      "decorators": [ {"tag": "budget", "resources": [
          {"name": "api_calls", "kind": "consume", "amount": 1} ],
        "onRefused": "defer"} ] }
  ]
}
```

| `kind` | Before the call | After the call |
|---|---|---|
| `report` | nothing | the actual amount is reported (`Partial`); never refuses |
| `reserve` | the declared amount (an upper bound) is held | the actual amount is committed, at most the bound; the rest goes back. `on_failure`: `release` (default) or `commit` |
| `consume` | the declared amount is held | all of it is committed, whatever the outcome |
| `hold` | the declared amount is held | all of it goes back (a slot, a seat) |

`amount` is a number or `{"arg": "max_pages", "scale": 2, "default": 1}`,
read from the call's arguments; a missing argument without `default`, or a
negative value, fails the call before anything is asked. `actual` is
`declared` (the amount), `measured` (`calls`, `wall_seconds`, and for bash
tools `stdout_bytes`, `stdin_bytes`) or `reported` by the tool (a bash
tool's `AGENT_RESOURCE_REPORT` file or `"resources"` in its `stream` or
`service` events; an MCP result's `_meta["buckette/resources"]`). A
`reported` resource the tool did not report costs its bound (`reserve`) or
nothing (`report`), traced `budget.report_missing`.

### The agent's rules: `budget.tools`

```json
"budget": {
  "mode": "reserve",
  "tools": {
    "map": {"page_loads": "api_calls", "wall_seconds": null},
    "unmapped": "ignore",
    "onRefused": "tell",
    "waitSeconds": 60,
    "holdTtlSeconds": 600,
    "onUnreachable": "closed"
  }
}
```

* `map` sends a tool's resource name to a dimension of the bucket (absent:
  the same name; `null`: dropped).
* `unmapped`: a resource whose dimension the bucket lacks is ignored
  (`budget.unmapped`, once per agent and dimension), or under `"error"` the
  call is refused. Dimensions are read from the bucket at the first call;
  `check --probe` reports both cases ahead of time.
* Under `mode: "report"` every kind is reported after the call: nothing is
  held or refused.

### One call

All the held amounts of a call go in **one** reservation, after before
hooks (a denied call costs nothing) and the cache (a hit costs nothing),
outside retries. It expires after `holdTtlSeconds` or the call's timeout,
whichever is longer, and is refreshed at half that while the call runs.
After the call: one commit, then one `Partial` report of the `report`
resources. A cancelled call, an exception or a timeout settles as a
failure.

A resource on a dimension the **run** holds (a tool that spends `tokens`)
is taken from the run's hold instead, growing it if needed.

When buckette says no, the call does not run. `tools.onRefused`, or the
decorator's `onRefused`:

| Value | Effect |
|---|---|
| `tell` (default) | The model gets `budget refused: api_calls short by 1 (0 available); retry possible after ...`. Amounts only: never a bucket, a class or the key. |
| `wait` | Sleeps until buckette's ETA and asks again, for up to `waitSeconds`, then `tell`. |
| `defer` | The call is deferred, with the refusal as its reason. |
| `stop` | The model is told, and the run stops at its next completion as with `midRun: "stop"`. |

A tool hold carries the metadata `session`, `toolCall`
(`<session>:<call id>`), `tool` and `kind: "tool"`. A call that is run
again after a restart adopts its own hold; holds of calls a previous
process left are given back at the session's next completion.

**Where a tool runs.** The report file works on the host, under a
`runtime.sandbox` (bubblewrap or Landlock: its directory is writable) and
inside a session sandbox (the file is made and read inside the instance).
A call run by an isolation worker (`--isolate-tools`) reports through the
worker: the envelope it is handed has `"reportResources": true` when the
call is budgeted, and the worker puts what the call used in its result
envelope, as `"resources"` (what the tool reported: its
`AGENT_RESOURCE_REPORT`, an MCP result's `_meta["buckette/resources"]`)
and `"measured"` (e.g. `stdout_bytes`):

```json
{"token": "<the same uuid>", "status": "success", "result": {"type": "text", "content": "sunny"},
 "resources": {"usd": 0.12}, "measured": {"stdout_bytes": 5}}
```

A call run as another user (`runtime.run_as`) writes the same file as on
the host: its directory is then mode 711 (entered, not listed) and holds the
file, made beforehand under a random name with mode 622, so the tool's user
can write it and only agents-exe read it. The tool writes into that file;
it cannot create another one next to it. The temporary directory
(`TMPDIR`, else `/tmp`) must be one that user can enter.

The declared amount stays the cap and the fallback, whatever crossed the
boundary:

* A `reserve` resource reported above its declared amount commits the
  amount, traced `budget.report_clamped` (with what was reported).
* Nothing reported costs the bound, traced `budget.report_missing`: a
  worker that crashed, was killed or timed out, exited with an error,
  answered something that is not a result envelope for this call (another
  token), or gave no `resources`; amounts that are not non-negative
  numbers are dropped, and `"resources"` that is not an object is no
  report.
* A result envelope with `"status": "error"` that carries a report is a
  failed call (`on_failure` applies), as a tool exiting with an error on
  the host. Without a report, an error leaves the bound committed.

## Helpers: `delegation`

A helper an agent calls (`prompt_agent_<slug>`, a call/return, detached or
tail call, or `spawn-session`) spends a **share of its caller's budget**,
whatever its own file says. The caller's `budget.delegation` says how much:

```json
"delegation": {
  "default": {"allocation": {"tokens": 60000}},
  "agents": {
    "summarizer": {"allocation": {"tokens": 20000}},
    "web-search": {"fraction": 0.25, "max": {"tokens": 100000}},
    "linter": "inherit",
    "scratch": "none",
    "sandboxed": {"allocation": {"tokens": 30000}, "carve": "split", "scopedKey": true}
  },
  "onRefused": "tell"
}
```

* `allocation` or `fraction` of what the caller's run may still use
  (capped by `max`): **carved** from the caller's hold. No request to
  buckette: the helper stops (`sub-agent stopped: ...`, with what it
  produced) when its share is used; what it leaves goes back to the caller
  (`budget.carved`, `budget.returned`).
* `"inherit"`, and **no entry at all**: the helper spends from the
  caller's run. A budgeted caller is never escaped through a helper.
* `"none"`: the helper runs on its own budget only.
* A helper the process gives a **lower class** (`agentClasses`) takes a
  reservation of its own under that class (`budget.delegated_reserved`,
  implied, or `"carve": "reserve"`). Lower means: its floors are at least
  the caller's class's on every dimension the share names, and higher on
  one. It is checked against the bucket at the first such call and by
  `check --probe`; `carve: "hold"` or `"split"` with another class is a
  load error.
* `"carve": "split"`: a child bucket split from the caller's for the call
  (`budget.split`), held from, and reclaimed when the call ends
  (`budget.reclaimed`); with `"scopedKey": true` the helper's holds are
  made with a key confined to that child bucket.
* A **detached** helper outlives its caller's run: its share is a
  reservation of its own, taken for each of its runs, the size of its
  entry or else of the caller's `run.hold`.
* A **tail call** continues the session: an agent without `budget` that
  takes over spends from the run it continues.

A share that cannot be taken refuses the call (`sub-agent not started:
...`) as `delegation.onRefused` says: `tell` (default), `wait` (up to
`tools.waitSeconds`), `stop` (also stops the caller's run), `defer` (as
`tell`). A report-mode caller gives its helpers report-only shares.

## Telling the model and the operator

* `"run": {"announce": {"below": 0.2}}` adds one system note to the
  prompt once the run may use less than that fraction of what it may hold
  (`[budget] about 1500 tokens left for this run.`).
* A `budget` capability of the system toolbox
  (`"Capabilities": ["date", "budget"]`) gives the model the session's budget:
  held, used, its share, the last refusal. Amounts only.
* `agents-server`: every budget trace of a live session is also its
  `budget.*` event (`GET /v1/events`, the session's stream), and
  `GET /v1/sessions/:id` has a `budget` object when buckette is on.
  `--owner-budget OWNER=BUCKET[:CLASS]` (repeatable, needs
  `--auth-tokens`) makes an owner's sessions spend from that bucket, as
  that class: an agent's own bucket still wins, the owner's class wins
  over `agentClasses` and `class`.
* `agents-exe budget status [--json]` shows the configured bucket: each
  dimension's balance, held amount and mode, the class floors, open
  reservations with their agent and session, use this period by agent and
  by class, and pacing. Read only.

## A session with its own budget

On a server, a client can give a session a budget: a bucket, a key for it, and
labels. Two sessions of one agent are then charged to two buckets. The owner of
the server allows it, and decides the address:

```bash
agents-server --agent-file writer.json --session-budget-url https://budget.example.com
```

The process needs no buckette of its own (`--buckette-url`) for this. With both,
a session that brings no budget spends from the process's, as before.
`--session-budget-url` can't be combined with `--no-budget`.

```json
POST /v1/sessions
{
  "agent": "writer",
  "prompt": "hello",
  "budget": {
    "bucket": "5f0c...",
    "key": "bk_...",
    "labels": {"project": "atlas", "robot": "r-7", "card": "c-31", "connection": "main"}
  }
}
```

| Field | Meaning |
|---|---|
| `bucket` | The bucket's id. Needed the first time. It wins over the `bucket` of the agent's file, of the owner and of the process, and no class is sent. |
| `key` | A key with `ScopeConsume` and `ScopeRead`, confined to the bucket. Needed the first time. |
| `labels` | Texts for the metadata of every report and every hold, at most 400 bytes of JSON. They win over the labels of an agent's file. The names `agent`, `session`, `model`, `kind`, `parent`, `tool`, `toolCall` and `end` are refused: the server sets them. The process's own `labels` are not added. |
| `url` | May be left out. Another one than the server's is refused with `403 budget_address_refused`, and nothing is sent there. Redirects are not followed. |

**What is counted** is still up to the agent's file: its `budget` says what is
reported or reserved. An agent without one has nothing to count: the session
runs, and its `budget` says `"counted": false, "reason": "agent_without_budget"`.

**Helpers** at every depth, detached ones included, report to the same bucket with
the same labels, and `agent`, `session` and `parent` say who it was. A session
that a client creates under a `parent` does too, unless it brings its own.
`delegation: "none"` keeps its meaning: such a helper counts only what its own file
says, but to the same bucket.

**An agent with a `budget` loads** on a server with this option even without a
buckette of its own. A session of it that brings no budget, where the process has
none either, runs without limits and is counted nowhere. It says so:

```json
"budget": {"counted": false, "reason": "no_budget"}
```

### The key

The key is in the server's memory only. It is in no log, trace, event, answer,
stored session or tool environment, and nobody can read it back. The bucket, the
address and the labels are stored with the session.

A new key can be given at any time, and is used from the next call on:

* with `"budget": {"key": "..."}` in a request that goes on with the session:
  `messages`, `resume`, `continue`, `budget-decision`, `POST /v1/continuations/:token`;
* with `PUT /v1/sessions/:id/budget` and `{"key": "..."}`, also during a run.

Whether the key works is not checked when it is given: buckette says so at the
first report. Sending the same key again changes nothing. A key that came with a
request is kept even if the request is then refused for another reason.

**When buckette refuses the key**, the session's `budget` has `"key": "refused"` and
buckette's code in `key_error`, and there is a `budget.key_refused` event.

* With counting only, the run goes on. Its reports wait (`waiting`) and are sent
  with the next key, or when buckette takes the old one again (tried each minute).
  Each has the same idempotency key every time, so it is counted once, also when
  only buckette's answer was lost.
* With limits (`mode: "reserve"`), a run can't get a hold without a key. It waits
  for one for up to `waitSeconds`, then the session is paused with
  `budget_key_refused` as its status detail. Give a new key and resume.
  With `onUnreachable: "open"` it runs unreserved and reports later.
* A hold taken with the old key is settled with the new one. If it ended
  meanwhile (buckette ends a hold by itself at its `ttlSeconds`), what was used
  is reported instead.

**After a restart**, a long idle time (`--live-session-ttl`) or a fork, the server
doesn't have the key. The request that starts the next run has to bring it, else it
gets `409 budget_key_required` and nothing of it is kept. A run that nobody asks for
(a script that goes on after a restart, mail from a helper) goes on without
it, and its use waits. With several servers on one Postgres, each needs the key.

**What can be lost**: the use that waits is in memory too. When the server stops, it
has up to 5 seconds to send what it can; what is left then is lost, with a
`budget.report_lost` trace for each report. After a crash there is no trace. What a run
used of a hold since its last settling is lost in a crash too; `run.settleEvery`
bounds that. A report is also given up after waiting for 6 days, when buckette refuses
it for another reason than the key, and, oldest first, beyond 10,000 waiting in
one session with its helpers. `lost` in the session's `budget` counts them.

**The container's time and disk** ([`report.container`](#the-sessions-container-reportcontainer))
don't wait in memory: they are in the database until buckette took them, also over a
restart or a crash, and for as long as it takes. `container_waiting` in the session's
`budget` says how much that is.

* While the container runs, the server keeps the key, also when the session has left the
  memory. So the last part, up to the stop, is reported. Then the key goes.
* After a restart the server has no key. What the container uses from then on waits, and
  is reported when the session gets a key again: the next request with one, or
  `PUT /v1/sessions/:id/budget`.
* The snapshots stay after the stop, and nobody has the key then. Their disk is reported
  the next time there is one, all at once, on that day.
* **Lost**: what waits when the session is deleted and the server has no key, with a
  `budget.report_lost` trace. Give the session its key right before you delete it, and
  nothing is.

### What a client sees

`GET /v1/sessions/:id`, and the answer of `PUT /v1/sessions/:id/budget`:

```json
"budget": {
  "source": "session",
  "url": "https://budget.example.com",
  "bucket": "5f0c...",
  "labels": {"project": "atlas"},
  "counted": true,
  "key": "held",
  "waiting": 0,
  "lost": 0,
  "mode": "report"
}
```

`key` is `held`, `refused` or `missing`. `waiting` and `lost` are for the session
that brought the budget with all its helpers. `counted` is about the session's own
runs. With limits, the fields that a budget of the process has are there too. The
holder of a session token sees this, and can't set it (`403 forbidden_budget`).

Where the container is counted, with a budget of the server too, there is also
`"container_waiting": {"seconds": 12.5, "disk_gb_hours": 0.25}`: counted, and not
reported yet. `container_budget` in the server's `features` says that an agent's file
may have `report.container`; an older server refuses to load such a file.

The label name `image` is not refused. A session's own label `image` is on every report,
and then the container's image is on none: use another name to see it.

`GET /v1/server` has `session_budget` in `features` and `{"url": ...}` as
`session_budget`. Look for it first: a server without the option refuses the
field (`422 budget_not_accepted`), and an older one ignores it.

| Code | When |
|---|---|
| `422 budget_not_accepted` | The server was started without `--session-budget-url`. |
| `403 budget_address_refused` | `url` is another address, or the session's stored one isn't this server's any more. |
| `422 invalid_budget` | A field can't be read or is missing. The message doesn't repeat what was given. |
| `409 budget_fixed` | Another bucket or other labels for a session that has a budget. |
| `409 budget_key_required` | A run would start, and the server doesn't have the key. |
| `409 run_in_progress` | A first budget for a session that is running. |
| `403 forbidden_budget` | A session token's holder gave one. |

A fork has the bucket and the labels of its source, and needs the key. Give it a
`budget` of its own in the `fork` request instead: with another bucket, nothing of
the source's budget is left.

`scopedKey` in `delegation` is ignored for such a session: no key is made from the
one it brought, and its helpers use that one. `carve: "split"` needs a key that may split the bucket.

## Setting up with `budget init`

The runbook's steps 2 and 3 in one command, from an admin key that is read
from the environment and never stored:

```bash
BUCKETTE_ADMIN=bk_... agents-exe --buckette-url https://<tenant> \
  budget init --spec fleet.json --admin-key-env BUCKETTE_ADMIN --key-id buckette
```

```json
{
  "title": "agents fleet",
  "idempotencyKey": "agents-fleet-1",
  "labels": ["agents-exe"],
  "dimensions": {"tokens": {"amount": 5000000}, "turns": {"amount": 0}},
  "reservationPolicy": {"defaultTtlSeconds": 900, "maxTtlSeconds": 3600},
  "classes": {"interactive": {}, "batch": {"tokens": {"floor": 400000, "release": "none"}}},
  "defaultClass": "interactive",
  "key": {"name": "agents-exe fleet", "classes": ["interactive", "batch"]}
}
```

Dimensions are `Reporting` unless `"mode"` says otherwise (start
monitored). It creates the bucket (again: the same one, by
`idempotencyKey`), puts its classes, mints the run-time key (`ScopeConsume`
and `ScopeRead`, confined to the bucket, limited to `key.classes`) and
writes it to the `--api-keys` file under `--key-id` (mode 600). It prints
the bucket id and the `buckette` block to add; the key is never printed.
`--no-key` sets up the bucket only.

## Classes

Runs of different importance share a bucket through **classes** declared
on it: a class with a floor may only spend what leaves the bucket above
that floor, so interactive work keeps a reserve that batch work cannot
take.

```
PUT /buckets/:id/class-config
{"classes": {"interactive": {}, "batch": {"tokens": {"floor": 400000, "release": "none"}}},
 "default_class": "interactive"}
```

The process names its class (`class`, `agentClasses`, `--agent-class`) on
every request. A key limited to classes (`cakreClasses`) is the one source
of truth: buckette refuses a class the key does not allow. A refusal a
floor caused is `budget_protected`, not `budget_exhausted`.

## Checking

`agents-exe check` validates every `budget` (a reserve budget needs a
hold; held dimensions must be reported; `wrapUp` is less than the hold;
`max` is at least the hold; ...) and fails when budgeted agents load on a
process without buckette configuration.

`agents-exe check --probe` asks the tenant, spending nothing: reachable,
the key's scopes (a warning for an admin key, for a key not confined to a
bucket, for a key with no class limit), each configured class, and each
agent's bucket: its dimensions, `reserve` on a `Reporting` dimension or
`report` on a `Locking` one, the classes it declares, floors without a
schedule, a missing reservation policy, and tool resources (`describe`,
MCP `_meta`, `budget` decorators) whose dimension the bucket lacks (an
error under `tools.unmapped: "error"`), and whether each helper the
process gives another class than its caller's gets a lower one. An error
exits 2. With `--json`
the output is `{"tools": [...], "budgets": [...]}`.

## Traces

With `--log-json-file`, each budget action is a JSON line with an `event`:
`budget.reported`, `budget.overrun`, `budget.reserved`, `budget.grown`,
`budget.refreshed`, `budget.refused`, `budget.waiting`, `budget.settled`,
`budget.unreserved`, `budget.unreachable`, `budget.config_error`,
`budget.report_dropped`, `budget.would_refuse`, `budget.decision`,
`budget.disabled`; for [a session's own budget](#a-session-with-its-own-budget)
`budget.key_refused`, `budget.key_set` and `budget.report_lost`; for helpers `budget.carved`, `budget.returned`,
`budget.delegated_reserved`, `budget.split`, `budget.reclaimed`; for tool calls `budget.reserved` and `budget.settled`
(with `tool` and `tool_call`), `budget.refused`, `budget.released` (a hold
a previous process left), `budget.report_missing`, `budget.report_clamped`, `budget.meta_ignored`
and `budget.unmapped`. `agents-server` logs them as log lines of that
kind.

## A public monitor

buckette can show a bucket on a public page without any key in it: store a
**dashboard** on the tenant (`PUT /dashboards/:slug`), then **publish** it
over one or more buckets (`POST /embed-publications`). The publication key
(`bp_...`) is public by design: anyone who has it reads those buckets'
amounts, names and metadata and the dashboard's definition, until it is
unpublished (`DELETE /embed-publications/:id`). So publish only buckets whose
titles and metadata hold nothing private. The page frames buckette's embed
page, which exchanges the key for short-lived read-only tokens:

```html
<div id="usage"></div>
<script src="https://embed.buckette.co/embed/v1/loader.js"></script>
<script>
  Buckette.embed(document.getElementById("usage"), {
    core: "https://<your tenant>.api.buckette.co",
    publication: "bp_...",
    theme: "auto"
  });
</script>
```

The development fleet of agents-exe has one, live on the website:
[the dev fleet's budget](https://lucasdicioccio.github.io/agents-exe/budget-monitor.html).
It shows balances and running reservations, tokens and usd per day, turns
and tokens per day by class, today's pacing per class against the `batch`
floor, and what was credited, consumed and refused over 30 days.
Everything it is made of is in `examples/buckette-public-monitor/`:

| File | What it is |
|---|---|
| `dashboard.json` | The dashboard, in buckette's monitor export format (`name`, `comment`, `widgets` on a 12-column grid). It names no bucket id: its widgets read whatever the publication opens, narrowed by label. |
| `now.tramaj` | The template of the "Balances now" table. |
| `setup.py` | Idempotent setup: the fleet bucket (`turns` and `usd` counted, `tokens` a daily Locking allowance, a reservation policy, classes `interactive` and `batch`), the dashboard and the publication. Run again after changing a file. |
| `publication.json` | What was published: the core address, the publication key, its id and its buckets. All public. |

```sh
python3 examples/buckette-public-monitor/setup.py \
    --env ~/.config/agents-exe/buckette-dev.env \
    --extra-root <another bucket to show> --update-page
```

It reads `BUCKETTE_ENDPOINT` and `BUCKETTE_API_KEY` (an admin key, which it
never prints) from the env file or the environment, skips cleanly when they
are missing or `BUCKETTE_EXPIRES_AT` has passed, and with `--update-page`
writes the embed snippet into `website/src/budget-monitor.cmark`. Agents then
report into the bucket like any other (`buckette.bucket` or
`--budget-bucket`, with a run-time key as in "Setting up" above).

What the embed cannot show yet: a breakdown by a key sent with each consume
(`agent`, `model`) is drawn by buckette's hosted Console only, and a refused
**reservation** is not a refused consume, so it is not among the refusals
(agents-exe traces it as `budget.refused`).
