# Session sandboxes

A session can carry a whole execution environment: a podman container that
starts with the session, is snapshotted when the session goes idle, comes
back when it resumes, and follows it through compactions, forks and helper
calls. The agent's bash tools, file tools and MCP servers run inside it, not
on the host. This page is the guide and the reference for agent authors and
operators; the operator side is also in
[agents-server.md](agents-server.md#session-sandboxes), and the design, with
its decisions and what was measured, in
[`todos/session-sandbox.md`](../todos/session-sandbox.md).

- [A first sandboxed agent](#a-first-sandboxed-agent)
- [Running it](#running-it)
- [What the session does to its sandbox](#what-the-session-does-to-its-sandbox)
- [Snapshots and lineage](#snapshots-and-lineage)
- [Starting from an earlier session's sandbox](#starting-from-an-earlier-sessions-sandbox)
- [Helpers: share, fork, fresh, none](#helpers-share-fork-fresh-none)
- [What runs inside, what stays on the host](#what-runs-inside-what-stays-on-the-host)
- [Operator limits: host directories, host network, disk](#operator-limits-host-directories-host-network-disk)
- [Reference: the `sessionSandbox` key](#reference-the-sessionsandbox-key)
- [Reference: operator options](#reference-operator-options)
- [Several servers on one machine](#several-servers-on-one-machine)
- [Reference: API, events and clients](#reference-api-events-and-clients)
- [Limits](#limits)

## A first sandboxed agent

Two things are needed: the agent file says **what** environment each session
gets (`sessionSandbox`), and the operator says **how** it is provided
(`--session-sandbox podman`). An agent that declares a sandbox on a host
where no backend is enabled fails to load: its tools never fall back to the
host.

This agent has its own Ubuntu 24.04 machine per conversation, with a root
shell and outgoing network:

```json
{
  "tag": "OpenAIAgentDescription",
  "contents": {
    "slug": "workbench-ubuntu",
    "flavor": "OpenAIv1",
    "modelUrl": "http://localhost:8000/v1",
    "apiKeyId": "workbench-key",
    "modelName": "my-model",
    "announce": "An assistant with its own Ubuntu machine: root bash, network, apt-get.",
    "systemPrompt": [
      "You have your own Ubuntu 24.04 container. bash_bash runs scripts in it as root, in /work.",
      "It has outgoing network access: install what you need with apt-get, pip or curl.",
      "Files and installed packages persist for the whole conversation, idle periods included: the container is snapshotted when idle and restored when the conversation resumes, and you are told when that happens.",
      "Running processes do not survive an idle period; restart any service you need after a restore.",
      "Before a risky step, take a restore point with the system tool's sandbox snapshot."
    ],
    "builtinToolboxes": [
      { "tag": "SystemToolbox",
        "contents": { "Name": "system", "Description": "Date, compaction, and your container's status and snapshots",
                      "Capabilities": ["date", "compact", "sandbox"] } }
    ],
    "bashToolboxes": [
      { "tag": "SingleTool", "contents": { "Path": "./ubuntu-tools/bash" } }
    ],
    "sessionSandbox": {
      "image": "docker.io/library/ubuntu:24.04",
      "workdir": "/work",
      "net": "private",
      "resources": { "cpus": 4, "memoryMb": 8192 },
      "start": "first-call",
      "idle": { "afterSeconds": 600, "then": "snapshot" },
      "snapshot": { "kind": "filesystem", "keep": 3 }
    }
  }
}
```

The tool is an ordinary [executable tool](binary-tool.md). It has no
`runtime.sandbox` block: the container is the boundary, and inside it the
script is root. `describe` and `check` run on the host when the agent loads;
`run` runs inside the session's container, through `podman exec`:

```bash
#!/bin/bash
# ubuntu-tools/bash: runs a bash script inside the session's container.
case "$1" in
describe)
  cat <<'JSON'
{ "protocol": 2, "slug": "bash",
  "description": "Runs a bash script as root in your own Ubuntu container and returns its output and exit code. Files and installed packages persist across calls and idle periods.",
  "args": [ { "name": "script", "description": "The bash script, passed on stdin.",
              "type": "string", "backing_type": "string", "arity": "single", "mode": "stdin" } ],
  "check": true,
  "process": { "mode": "oneshot", "output": { "framing": "chunks" } },
  "runtime": {
    "environment": { "HOME": "/root", "LC_ALL": "C.UTF-8", "DEBIAN_FRONTEND": "noninteractive" },
    "timeout": { "start": 1800, "stop": 5 } } }
JSON
  ;;
check) echo '{"ok": true}' ;;
run)
  script=$(mktemp); cat > "$script"
  cd "${AGENT_SANDBOX_WORKDIR:-/work}"
  bash "$script" < /dev/null 2>&1 | head -c 131072
  printf '\n[exit code: %d]\n' "${PIPESTATUS[0]}"
  ;;
esac
```

`AGENT_SANDBOX=1` and `AGENT_SANDBOX_WORKDIR` are set for every tool that
runs in a session sandbox, so one script can behave differently inside and
on the host.

## Running it

Pull the image once, check the agent, and serve it:

```bash
podman pull docker.io/library/ubuntu:24.04
agents-exe --agent-file ./workbench-ubuntu.json check --probe   # is podman usable, is the image present
agents-server --agent-file ./workbench-ubuntu.json --session-sandbox podman \
  --session-sandbox-images 'docker.io/library/*'
```

A conversation then goes like this:

1. The first message starts a run. With `start: first-call`, the container
   is created from the image at the first tool call; the model runs
   `apt-get update && apt-get install -y jq`.
2. The run ends, the session goes idle. Ten minutes later
   (`idle.afterSeconds: 600`) nothing holds the sandbox up, so it is
   snapshotted (`podman commit`) and the container removed. The session's
   feed shows `sandbox.snapshotted`.
3. The next message, an hour or a server restart later, starts a run. The
   container is created from the snapshot before the first step, and the
   message that starts the run is led by a generated line:

   ```
   [sandbox restored from a filesystem snapshot taken after turn 4. Files are as they were. Processes were not kept.]
   ```

4. `jq` is there; nothing is installed twice.

The same agent works with the other front ends, given the same options:
`agents-exe tui --session-sandbox podman` gives the TUI's embedded runner the
backend, and `agents-exe run --session-sandbox podman` gives the root
session of a one-shot run its own container (see [below](#agents-exe-run)).

## What the session does to its sandbox

Each step of a session has one sandbox step, taken under the session's lock:

| session step | sandbox step |
|---|---|
| a session is created | the record is written (state `none`); with `start: create`, the container is created and started now |
| a run starts | the container is made to run before the first step: created from the image, started if stopped, restored from the newest snapshot if snapshotted. With `start: first-call`, at the first tool call instead |
| a run stops | the idle timer starts; the container stays up, so a quick follow-up costs nothing |
| the idle timer fires | `idle.then`: `snapshot` (commit, then remove), `stop` (stop, disk kept) or `keep` |
| compaction, tail call, client `continue` | the container is carried over untouched; a snapshot taken at the swap is recorded on the archive |
| fork | the fork starts from a snapshot of its source (see below) |
| helper call | by the reference's `sandbox` mode, `share` by default |
| delete | the container and every snapshot of each deleted session are removed, but for snapshots that another session still needs: these go with the last one that does |
| server restart | records are reconciled with the containers and snapshots that this server's database made |

**Idle** means: no run on the session or on a session sharing its sandbox,
no background tool call running in it, and no live `service` process
started in it (unless `idle.ignoreServices` is true), on this server or on
another that [shares the database](#servers-that-share-a-database-and-a-machine). A live dev server
therefore holds the sandbox up until its own idle timeout stops it. A call
that was [lost in a restart](#reference-operator-options) does not count.

**What the model is told.** Whenever a run starts on another instance than
the one the last run ended on (a restore, a lost container, a fork), one
generated line says so, at the head of the message that starts the run or
as mail from `sandbox` when the run has no new message. It says which turn
the files are from, and names the `service` processes that did not survive:

```
[sandbox restored from a filesystem snapshot taken after turn 41.
 Files are as they were. Processes were not kept: 2 service processes
 stopped (dev-server p_3f2a, log-watch p_91c0). Start them again if needed.]
```

A model that set something up and finds it gone otherwise loops on it.

## Snapshots and lineage

A snapshot is a `podman commit` of the container to a local image. Only the
`filesystem` kind exists: files come back, processes do not. Snapshots are
rows of the store, each with the turn count of its session, its reason
(`idle`, `continue`, `fork`, `helper-fork`, `shutdown`, `manual`,
`recover`), its
parent snapshot and its size. That is what lets the lineage of a session
cover its files and not only its turns:

| link | the files it gets |
|---|---|
| a fork at the head | a snapshot of the source taken at the fork |
| a fork of a prefix | the newest snapshot taken at or before that turn; the fork's first turn says which turn the files are from |
| an archive (left behind by a compaction, a tail call or a `continue`) | the snapshot taken at the swap; forking the archive, the undo of a compaction, brings back the files of that moment too |
| a `share` helper | none of its own: it uses its owner's |
| a `fork` helper | a snapshot of the caller taken at the call |
| a session created with [`sandbox_from`](#starting-from-an-earlier-sessions-sandbox) | a snapshot of the named session taken at the creation; not its conversation |

`idle.afterSeconds: 0` takes a snapshot at every run end: it costs one
commit per run and makes every fork of a prefix exact.

The model can take a restore point itself: the System Toolbox capability
`sandbox` gives `status` (the record, the snapshots, the limits) and
`snapshot` with a `label`. Forking the session at that point is the undo.

**Retention.** A snapshot that a session, an archive or a fork points at is
never dropped, nor a session's newest while it is the only copy of the
files. Beyond that a session keeps its `snapshot.keep` newest and drops
those older than `snapshot.maxAgeSeconds`. A recovery's snapshot, and the
last good snapshot it was taken after, are kept until the session is
deleted (see below). A snapshot can outlive the session that took it, for a
fork or a session started from it. It is dropped when no session points at it
and none counts it among the newest it keeps: at a deletion, after an idle
step, at the start of the server and every 10 minutes. (Before 0.2.0.0 such a
snapshot was never dropped; the first start removes those left behind.) Each restore and snapshot adds a
layer to the image; a snapshot whose image would reach 100 layers is
committed with `--squash` into one.

## Recovering a stuck sandbox

A session can get stuck on its sandbox: its status says `failed` (a run
failed) or `ready` (a message waits and every run is refused with
`sandbox_failed`), and the sandbox's state says `failed` or `lost`, with
the backend's message as its last error. Recovering it is an operator's
action, with an explicit choice about the files of the current container:

| choice | what it does | keeps | loses |
|---|---|---|---|
| `keep` | commits the container as a snapshot (`reason: recover`), removes it, and starts a new container from that snapshot | every file, including the changes since the last snapshot | processes (service processes, MCP servers) and what they held in memory |
| `discard` | removes the container and starts from the last good snapshot: the newest of the session's chain that the backend still has, or the image when there is none | the files as they were in that snapshot | every file change made since, and processes |

`keep` needs a container: when podman no longer has it (the state is
`lost`, or someone removed it), there is nothing left to keep and the
choice is refused (`409 sandbox_recover_refused`); `discard` is always
possible. When `keep`'s commit fails, the container is left as it was.

**The snapshot is gone.** When the image a sandbox would be restored from no
longer exists (`podman image prune -a` or `podman rmi` to free disk), the run
fails with `sandbox_failed: restore: snapshot snap_… is gone from this host`.
Nothing is pulled: snapshots exist only on the host that took them. Nothing is
started from the image or from an older snapshot either, since the session's
files would then change without anyone having chosen it. The message says where
`discard` would restart from; choosing it is the way on. Under `agents-exe run`,
which has no recovery command, remove the `sandbox` key from the session file:
the next run starts from the image. An instance that still exists is not removed
by such a failed restore.

Before acting, `GET /v1/sessions/:id/sandbox/recover` (or the panel of the
serve web UI and the TUI) shows the session's status, the sandbox's state,
the container and whether podman still has it, the last error, the last
good snapshot, the snapshots the record names that podman no longer has,
and for each choice where it restarts from and what it keeps and loses.
Nothing changes until `POST .../sandbox/recover {"choice": "keep" |
"discard", "resume"?: true}`; with `resume`, the session's run starts
again after, as a `resume` would.

What a recovery never does:

- **delete a snapshot.** `keep` adds one; `discard` removes the container
  only. A recovery's snapshot and the one it was taken after are exempt
  from retention until the session is deleted. A snapshot row whose image
  is gone stays in the store; `discard` skips it and says so.
- **run during a reconciliation.** Recoveries and the startup
  reconciliation (`sandbox.reconciled`) take one lock, so a snapshot a
  recovery has committed and not yet recorded is never seen as a stray.
- **run while a run uses the sandbox** (the session's or a `share`
  helper's): `409 run_in_progress`; cancel or pause it first.

Each recovery is a `sandbox.recovered` event on the session's feed
(`choice`, `previous_state`, `previous_error`, `snapshot_taken`,
`started_from`, `started`, `detail`) and a `sandbox.recovered` line in the
server log; the model is told at its next run, in one generated line,
whether its recent file changes were kept or discarded.

**Reconciliation keeps what someone may want.** A podman image with no row
is dropped only when this server's database made it and its session has no
record there; an image of a session that still has a record is kept and
reported as `rrKeptSnapshots` in `sandbox.reconciled`. What another server
made is never touched: see [Several servers on one
machine](#several-servers-on-one-machine).

## Starting from an earlier session's sandbox

```
POST /v1/sessions
{"agent": "builder", "prompt": "Run the tests.", "sandbox_from": "<session id>"}
```

The new session's sandbox starts with a copy of the other one's files: what was
installed, cloned or written there is there. Nothing else comes along, neither
the conversation, nor the parameters, keys and tools of that session. It is not
a fork and has no parent (with `parent`, it still gets this copy, not its parent's
sandbox). A server without `sandbox_from` in the `features` of
`GET /v1/server` ignores the field, and starts from the image.

Any number of sessions can start from the same one, also at once. Each has its
own copy: nothing is shared and nothing is merged back. So one session can be
the prepared machine of many. Set `idle.then` to `stop` or `snapshot` for it
(the default is `snapshot`): while it has not run since, all of them use one
snapshot. From a session that is running, each start takes a new one.

**Which moment.** The files are those of when the request is handled. A source
that is running goes on: its container is paused while it is copied, so a
program that was writing finds its files in the copy as after a power cut. If
the source has no container, its newest snapshot is taken, which is how it was
left. If its container was removed by something else, the newest snapshot is
taken too, and `changes_lost` is true. The answer says what was copied:

```json
"sandbox_from": {"session_id": "…", "snapshot": "snap_…", "taken_at": "…",
                 "turn_count": 12, "changes_lost": false}
```

`turn_count` is how many turns the source had, or null when that isn't known.
`GET /v1/sessions/:id/sandbox` has the same as `startedFrom` in its record.
The model is told once, at the head of the first message: that the sandbox was
used before, when the files are from, and that it doesn't have that
conversation.

**What has to fit.** Both agents name the same `image`, letter for letter, and
what the source added to it is within the disk limit of the new session, if it
has one. All the rest is the new agent's own: `net`, `resources`, `mounts`,
`capAdd`, `workdir` and the idle and snapshot settings. A source with
`net: host` gives no network access to a session with `net: none`. The agents
may differ. If the `workdir` does, the model is told where the earlier one
worked. The reverse holds too: files of a session with `net: none` can come to one
with network access, if that is the agent you start.

| answer | when |
|---|---|
| `404 unknown_session` | the session is unknown, deleted, or of another owner: always the same |
| `422 agent_without_sandbox` | the agent has no `sessionSandbox` |
| `409 source_without_sandbox` | the earlier session has none, or it never started |
| `409 source_sandbox_gone` | its container and its snapshot are gone |
| `422 sandbox_mismatch` | the image differs, or it holds more than the new session may write; the message says which |
| `409 sandbox_elsewhere` | it is on another host |
| `503 sandbox_failed` | podman failed or the disk quota is reached. Never an older snapshot without a word. With a `session_id`, see below |

Without a `session_id` in the answer, no session was created.

**Secrets.** Secrets reach tools as variables of one process, never through the
container's configuration, so the copy has none of them. `/dev/shm` and
mounted directories are not copied either. **Files are copied, whatever is in
them**: a token that a tool or the earlier agent wrote (`~/.netrc`,
`~/.git-credentials`, a shell history, `/tmp`) is in the copy, and nothing can
find all of these. The programs there are as the earlier agent left them too,
and the new session's tools run them with its own secrets. Start only from a
session that you would trust with those, and prepare a machine without secrets.

**Deleting.** The source can be deleted at any time, and the new session too:
neither breaks the other. The space of a snapshot is free once no session needs
it. In a chain, where each session starts from the one before, every link adds
a layer or two to the image; at 100 layers it is committed as one. The links
share the layers they have in common. `--session-sandbox-disk-quota-mb` counts
all snapshots, these included.

**Many at once.** At most 8 sandboxes run at a time on a server
(`--session-sandbox-max-running`), however they start. With `run` other than
`none`, a session beyond that is created, but its run does not start:
`503 sandbox_failed` with the `session_id`, and a message that says so. Don't
create it again. Its message waits: once another sandbox has stopped (by being
idle for `idle.afterSeconds`, by `POST .../sandbox/stop`, or by its deletion),
`POST /v1/sessions/:id/resume` starts it.

## Taking a snapshot elsewhere

`GET /v1/sessions/:id/sandbox/export` gives the session's owner a snapshot of
its sandbox as an image archive, for `podman load` on any machine. The server
has to allow it, with `--session-sandbox-export`:

```sh
curl --fail --http1.1 -H "Authorization: Bearer $TOKEN" -o sandbox.tar \
  $SERVER/v1/sessions/$SID/sandbox/export \
  && podman load -i sandbox.tar     # Loaded image: localhost/agents-exe/export-...
podman run --rm -it localhost/agents-exe/export-... sh
```

**What is in it.** Every file of the container, the image it started from
included, as it was at the snapshot. Secrets too, when the agent or one of its
tools wrote them down: in a configuration file, a shell history, a clone's
remote. The server can't tell, so treat the archive like the conversation, or
better. What isn't in it: host directories (`mounts`, and those of the bash
tools; empty directories may mark their places), running processes, and the
values that the server passes to a tool's environment for one call.

The image's own metadata tells its receiver:

| what | where |
|---|---|
| the session's id, the id of the server's database, the sandbox host id (the hostname unless `--session-sandbox-host-id` says otherwise) | the labels `agents-exe.session`, `agents-exe.store`, `agents-exe.host` |
| the size of the first image; whether an agent's tool used bwrap | the labels `agents-exe.base-bytes`, `agents-exe.bwrap` |
| the session and the snapshot | the image's name, `localhost/agents-exe/export-<session>:<snapshot>-<random>` |
| the image that the agent's file names, and the sandbox's `workdir` | the history, and the command |
| the variables that the first image sets | the environment; the server adds none |

**Which snapshot.** The newest one, or the one that `?snapshot=` names: an id
from `GET /v1/sessions/:id/sandbox`, of a snapshot that this session took or
that its sandbox started from. Any other name is `404 unknown_snapshot`.

The container is never stopped, paused or snapshotted for a download. While it
runs, the newest snapshot may lack its files, so the answer is `409
sandbox_running`, and `409 snapshot_outdated` for one that stopped without a
snapshot. Ask for one yourself, and name it:

```sh
SNAP=$(curl -s -X POST $SERVER/v1/sessions/$SID/sandbox/snapshot | jq -r .id)
curl --fail --http1.1 -o sandbox.tar "$SERVER/v1/sessions/$SID/sandbox/export?snapshot=$SNAP"
```

| answer | |
|---|---|
| `403 sandbox_export_disabled` | the server was started without the option |
| `404 unknown_session` | no such session, or another owner's |
| `404 no_sandbox`, `404 no_snapshot` | the agent has no sandbox; it was never snapshotted |
| `409 sandbox_shared` | a helper that uses its caller's container: the message names the session that has it |
| `409 sandbox_elsewhere` | with [several servers](#several-servers-on-one-machine): the snapshot is on the named host, whose server has to be asked |
| `410 snapshot_gone` | recorded, but somebody removed the image |
| `413 sandbox_export_too_large` | over `--session-sandbox-export-max-mb` |
| `429 sandbox_export_busy` | as many downloads as `--session-sandbox-exports` are going on |
| `503 sandbox_failed` | podman failed before it gave anything |
| `505 http_1_1_required` | asked with HTTP/1.0 or HTTP/2, see below |

The holder of a session token is always refused (`403 forbidden`).

**A download that breaks.** When podman fails, the limit is passed or the server
stops halfway, the connection ends without the last chunk, which HTTP clients
report (`curl` exits with 18). Don't keep what came until then. In HTTP/1.0, and
in HTTP/2 as this server speaks it, a cut would look like the end, so the
download needs HTTP/1.1. A reverse proxy has to speak HTTP/1.1 to the server
too (nginx: `proxy_http_version 1.1`), and should not buffer the answer.
`X-Sandbox-Snapshot-Bytes` is the size that podman states. The archive is
slightly larger, and with very many small files a lot, so it isn't a
`Content-Length`. A download is cut when it passes the limit by a quarter and
16 MB.

**What it costs the server.** Nothing is held in memory. podman puts one layer
after the other in a temporary file, in a directory that is removed at the end:
in `TMPDIR`, or `/var/tmp` when that isn't set. Count the largest layer for each
download at once. The session goes on meanwhile. Its snapshots may be dropped
and the session deleted: the download has a name of its own for the image, and
the disk is freed when it ends. A client that takes nothing for a minute is
disconnected (30 seconds, when the connection itself is stuck).

The conversation that goes with it is the
[trace](agents-server.md#the-whole-trace-of-a-session).

## Helpers: share, fork, fresh, none

A helper reference in `extraAgents` takes a `sandbox` key:

```json
{ "extraAgents": [
    { "slug": "tester", "path": "./tester.json", "call-modes": ["return", "detached"], "sandbox": "fork" } ] }
```

| value | the helper's session | its files and the caller's |
|---|---|---|
| `share` (default) | uses the caller's container | the same files, at the same time |
| `fork` | its own container, from a snapshot of the caller's taken at the call | a copy; nothing flows back by itself |
| `fresh` | its own container, from its own `sessionSandbox` (or the caller's spec) | unrelated |
| `none` | no sandbox; refused at load for a helper with bash tools or a `sessionSandbox` of its own, when the tree has any | n/a |

`share` is the default because it is what a helper does on the host: "fix the
failing test" is useless if the fix lands in a copy. A `detached` helper
that shares runs alongside its caller in the same tree; one that should not
step on its caller's files says `fork`, and reports a patch or a path back.

A tail call or a `continue` into another agent keeps the session's sandbox;
when that agent declares a different one, the server logs
`sandbox.declaration_ignored`.

## What runs inside, what stays on the host

The rule: what runs a process or touches files for the model goes inside;
what is the runtime itself, or a network call from it, stays on the host.

| tool | where |
|---|---|
| bash tools, v1 and v2 (`oneshot`, `stream`, `service`) | inside, through `podman exec`, in `workdir`; the tools' directories are mounted read-only at the same paths |
| Developer Toolbox (read, write, patch, search, directory, the build command), the Lua `fs` module | on the container's files, one `podman exec` per operation |
| MCP servers | inside, one per session, started at its first call (`"runs": "sandbox"`, the default); their tool list is read at load from a short-lived probe container of the same image |
| skills' scripts | inside, like bash tools; the directory of each skill that has scripts is mounted read-only (see below) |
| System, SQLite, OpenAPI and PostgREST tools, helper calls | on the host |

`"runs": "host"` on a bash toolbox entry or an MCP server entry keeps it on
the host (an MCP server then shared by every session, as without a
sandbox), for a tool that has to talk to a host service.

**The scripts of skills run inside**, like bash tools: through `podman exec`,
in `workdir`, with none of the server's variables, so a script finds the
image's programs and the container's files, and a path in its arguments is a
path in the container. The whole directory of a skill that has scripts is
mounted read-only at its own path (symbolic links resolved), so a script can
read the files next to it; a script that is itself a link to a file elsewhere is
not found. Skills have no `"runs": "host"`: make a script that needs the host a
bash tool. The directories are mounted when the session is created. In a session
created before the skill was added, or that reached the skill's agent by a tail
call, calling the script answers that it was not run. When the
sandbox cannot start, the call fails; it never runs on the host instead. As for
bash tools, `describe` runs on the host when the agent loads.

**Secrets stay out of snapshots.** A commit records the container's
configuration, its environment included. So nothing secret is given at
`podman create`: only the variables a tool's call sets on top of the
server's environment (its envdir, `environment`, arguments, the session
variables) are passed, through `podman exec --env`, for that exec only.

**`runtime.sandbox` inside.** A tool that declares `runtime.sandbox` keeps
its confinement: bwrap runs inside the container, around the tool, so what
the host runs is `podman exec … bwrap … tool`. The image has to provide
`bwrap`; the container then gets `CAP_SYS_ADMIN` and `CAP_NET_ADMIN` in its
own user namespace (nothing on the host) so that bwrap can build its
namespaces, and a missing `bwrap` fails the run. Paths in the tool's
`sandbox.fs` are paths inside the container. `--sandbox landlock` cannot
confine a tool inside a container and fails such an agent's load.

**Processes.** A cancelled tool call stops its process and children inside
the container: `podman exec` does not forward signals, so each exec runs
under a small host shell that kills the exec's process group inside. The
image needs `/bin/sh`. `service` processes die with a stop or a snapshot;
their handles end with `stopped: sandbox stopped` (or `sandbox
snapshotted`), and the next restore line names them.

## Reference: the `sessionSandbox` key

| key | values | default |
|---|---|---|
| `image` | the OCI image a new instance starts from | required |
| `workdir` | where tools run (created if missing) | `/work` |
| `net` | `host`, `none`, `private` (podman's own network, outgoing only) | `private` |
| `resources` | `cpus`, `memoryMb`; `diskMb`, enforced only when the operator sets `--session-sandbox-disk-mb`, and at most that | none |
| `mounts` | host directories (relative to the agent file) as `{"host", "at", "mode"}`, read-only unless `"mode": "rw"`; a `rw` mount is outside every snapshot | none |
| `start` | `create` (with the session), `first-run`, `first-call` | `first-run` |
| `idle.afterSeconds` | seconds after a run stops before `idle.then` | the operator's default, 300 |
| `idle.then` | `snapshot`, `stop`, `keep` | `snapshot` |
| `idle.ignoreServices` | whether live `service` processes stop holding the sandbox up | `false` |
| `snapshot.kind` | `filesystem`; `memory` is not supported and fails to load | `filesystem` |
| `snapshot.keep` | snapshots kept per session, on top of those something points at | the operator's default, 3 |
| `snapshot.maxAgeSeconds` | age after which a snapshot nothing points at is dropped | the operator's default, none |
| `capAdd` | Linux capabilities added to the container (`podman create --cap-add`), such as `["NET_RAW"]` for `ping`; case and a `CAP_` prefix do not matter, `ALL` is refused. Each must be allowed by the operator's `--session-sandbox-allow-cap` | none |

The spec is copied into the session's record when it is created: a changed
`image` applies to new sessions only, while `idle` and the retention keys
are read from the current agent file.

### Capabilities: `capAdd`

A container gets podman's default capabilities, which leave out
`CAP_NET_RAW` since podman 4. Tools that need one fail in a way that does not
name it: Ubuntu's `ping` has the file capability `cap_net_raw=ep`, and the
kernel refuses to run it (`/usr/bin/ping: Operation not permitted`, exit 126)
in a container that cannot grant it. An agent asks for the capability, and the
operator allows it:

```json
"sessionSandbox": { "image": "docker.io/library/ubuntu:24.04", "capAdd": ["NET_RAW"] }
```

```bash
agents-exe --agent-file ./workbench-ubuntu.json \
  serve --session-sandbox podman --session-sandbox-allow-cap NET_RAW
```

Without `--session-sandbox-allow-cap NET_RAW` the agent fails to load:
`sessionSandbox.capAdd: NET_RAW is not allowed by --session-sandbox-allow-cap`.
The operator allows nothing by default, unlike images: a capability loosens
the container. The list is checked again each time an instance is created or
restored, so a capability the operator stops allowing is not given back to a
session recorded with it; that session's sandbox fails to start, naming the
capability. `capAdd` is copied into the session's record with the rest of the
spec, so a changed `capAdd` applies to new sessions.

## Reference: operator options

`agents-server`, `agents-exe run` and `agents-exe tui` take the same options:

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
| `--session-sandbox-export` | lets a session's owner [download a snapshot](#taking-a-snapshot-elsewhere), with every file in it (`agents-server` and `agents-exe serve`) | refused |
| `--session-sandbox-export-max-mb N` | the largest snapshot that may be downloaded; a larger one is `413` | 4096 |
| `--session-sandbox-exports N` | downloads at once; one more is `429` | 2 |
| `--session-sandbox-host-id ID` | this machine's sandbox host id, stable across restarts; needed only for [servers that share a Postgres database](#several-servers-on-one-machine), or a copied database | the hostname |

`idle-seconds`, `keep` and `snapshot-max-age` are defaults that an agent file
overrides; the others are limits of the host, which it cannot raise. `--session-sandbox` and `--isolate-tools` are
refused together: both claim bash tool calls.

**Failures fail closed.** A run that cannot get its container fails with
`503 sandbox_failed`, and its tools never run on the host instead; the next
run tries again. A snapshot that fails at idle leaves the container as it is
and is retried.

**Restarts.** A container does not die with the server. At start, a running
container is adopted, a stopped one marked `stopped`, a missing one `lost`
(the next run restores from the newest snapshot and tells the model). A
container that does not start is not given up: the run fails, and the next one
tries again. A background call that ran when the server was killed is lost
with it. The session shows it as running until its next run, which tells the
model or [starts it again](async-tool-calls.md#across-a-restart), but it does
not hold the container up: `idle.then` applies `idle.afterSeconds` after the
last run, or after the restart, and the files are kept. A container that this server's database made and has no record
of, as a crash leaves one, is removed at the first clean-up at least 10 minutes
after it was made (at start, then every 10 minutes); snapshots likewise. A run
taken over by a server with another host id fails with `409
sandbox_elsewhere`.

### Several servers on one machine

Any number of servers, with a database each, may use one machine's podman: no
option is needed. Each database has an **id of its own**, made the first time a
server opens it and kept in it. The id is written on every container and
snapshot (the label `agents-exe.store`), and the database notes the name of
each one it makes. A server removes, stops or commits only what has its
database's id, or what its database has a record of. The rest is another
server's, and stays.

- **From an earlier version.** Containers and snapshots made before databases
  had ids all carry the label `default` (or none). The server whose database
  has a record of them goes on using them, and removes them as before; the next
  snapshot of such a session has the new label. Those its database does not
  know are kept, whoever made them. An earlier version still removes the
  `default` ones it does not know when it starts, so upgrade every server of
  the machine before starting any of them.
- **A copied database** gets an id of its own when a server opens it, if the
  original is still where it was: for SQLite, a file with the same id at the old path;
  for Postgres, another database of the same cluster. The containers of the
  original are left alone, those of sessions both databases know included: in
  the copy such a session starts again from its newest snapshot, or its image,
  in a container of its own. A dump restored in another Postgres cluster is
  taken for a copy too, since the original may still be in use. To make it the
  original's successor, first stop the old server for good, then set the id
  back before the first run: `UPDATE sandbox_store SET id = '<the old id>'`.
- **A database that moved** (renamed, or gone from the old path) keeps its id.
  So does a backup restored in place; what was made after the backup is kept,
  since the restored database does not know it.
- **What cannot be told**: a copy opened where the original's path does not
  exist or is itself (another container or mount namespace, a file swapped by
  hand), a file-level copy of a whole Postgres cluster, and a copy taken before the
  upgrade. Give the server on such a copy a `--session-sandbox-host-id` of its
  own: sessions recorded under another host id are then refused with `409
  sandbox_elsewhere`, and nothing of theirs is touched.
- **Servers that share one Postgres database** share its id. On one machine
  with the same host id, they share the sandboxes too: see
  [below](#servers-that-share-a-database-and-a-machine). On different machines
  the host names keep them apart. Two servers on one SQLite file (or a server
  and a TUI) are not supported: each takes itself for the only one, and may stop a
  container in which the other runs something.
- **`agents-exe run`** keeps an id in the session file, next to the records.
  A copy of the file gets another one.

What may be nobody's is said once at each start, in a `sandbox.kept` line of
the log: `containers`, `snapshots`, `reason`, and `remove_with`, the commands
that remove them. They may be another server's: check first. The line also comes
when a copied database names the original's containers; `remove_with` is then
empty. By hand:

```bash
# every container and snapshot of session sandboxes, with the id of the database that made it
podman ps -a --filter label=agents-exe.host \
  --format '{{.Names}} {{.Status}} {{index .Labels "agents-exe.store"}}'
podman images --filter label=agents-exe.host \
  --format '{{.Repository}}:{{.Tag}} {{.Size}} {{index .Labels "agents-exe.store"}}'

# the id of a database (also rrStoreId in the sandbox.reconciled line)
sqlite3 agents-server.db 'SELECT id FROM sandbox_store'

# save a container's files, then remove it; remove a snapshot
podman cp agents-<session>:/work ./saved
podman rm -f agents-<session>
podman rmi localhost/agents-exe/<session>:snap_<id>
```

Do not use `podman rmi -f` or `podman system prune` for this: they also remove
the containers that use an image, or every stopped one.

#### Servers that share a database and a machine

Any of them may run a session in its sandbox, and any of them may stop a sandbox
that is idle, whichever started it. Before its idle check or its shutdown
stops one, a server asks the database whether another server uses it:

- a run holds the session's run lease, as in [several servers on one
  database](agents-server.md#several-servers-on-one-database);
- a `service` process or a background call that goes on after its run is known
  only to the server that started it. That server notes the use in the table
  `sandbox_uses` when the run ends, and renews the note every 10 seconds until
  the process or the call is over. With `idle.ignoreServices`, a service is not
  noted.

A session shows a background call as running until its next run, also when the
call ended meanwhile. A server that ran the call itself knows that it ended, and
the call holds nothing up there any more. Before it stops the sandbox, it asks the
database whether another server runs the session or started the call again. It
forgets its calls when it is restarted.

Any other call that a session shows as running, and that no note tells of, may be
running on a server of an earlier version. It holds the sandbox up on the servers
that have the session in memory, unless the session was taken over from a server
that died: its calls are lost.

A note that is not renewed expires after 30 seconds, so the sandboxes of a
server that died are stopped by the others, `idle.afterSeconds` after the last
run or after the session was taken over. A server cut off from the
database for that long counts as dead too: another one may then stop the
container under its services. As at any idle stop, the files are kept.

A server that shuts down stops the sandboxes that no other server uses, its own
services in them included. Stopping a sandbox by request (`POST
.../sandbox/stop`), deleting its session and the limit on disk space do not ask
who uses it.

**One server at a time changes a sandbox.** To start, stop, snapshot, recover or
remove one, a server claims it in the table `sandbox_claims`, and gives the claim
back when it is done:

- of several servers that find a sandbox idle, one applies `idle.then` and the
  others leave it alone. Once it has the claim, it asks again whether the
  sandbox is used;
- a run that needs the sandbox meanwhile waits, then goes on from the stopped
  container or the new snapshot. So does a request to stop or snapshot it, or
  to list or read its files;
- the claim lasts 30 seconds by the database's clock and is renewed while the
  step takes longer, such as a big snapshot. When a server dies in the middle,
  the next one waits up to 30 seconds, looks at what podman has, and goes on
  from there;
- a server that was only cut off or stalled, and finds that another one took
  over, stops there. It removes a container only once its snapshot is
  recorded, and never one that runs.

So with a shared database, `idle.then: snapshot` stops the container before it
takes the snapshot. If the snapshot then fails, the container stays stopped with
its files, and the next run starts it. It is not tried again before that. A
snapshot refused for the disk quota leaves the container running, as with one
server.

**Servers of an earlier version** neither write the notes and claims nor read
them. While one shares the database and the machine, it may still stop a sandbox
under another's service, its own services are not protected from the others,
and it may stop or snapshot a sandbox while another server does, or while a
session resumes there. Upgrade all of them. The tables are made by the first new
server that starts, and an earlier version ignores them, so they need not stop
together, unless they are from before databases had ids (see above). Until then, a
`--session-sandbox-host-id` for each server keeps their sandboxes apart (a
session then runs only on the server that has its sandbox).

### `agents-exe run`

`agents-exe run --session-sandbox podman` gives the root session of a run
its own container. Helpers run in-tool under `run` and share it. With
`--session-file`, the sandbox records and snapshot rows are kept in the
session file under a `sandbox` key; at the end of the run `idle.then`
applies at once, and the next `run --session-file` on that file restores
the container, the restore line going with the prompt:

```bash
agents-exe --agent-file ./workbench-ubuntu.json run --session-sandbox podman \
  --session-file ./ubuntu.session.json -p "Install jq and print its version."
agents-exe --agent-file ./workbench-ubuntu.json run --session-sandbox podman \
  --session-file ./ubuntu.session.json -p "Is jq still there?"
agents-exe session-print ./ubuntu.session.json --with-archives   # the sandbox state and snapshot chain
```

Without `--session-file` nothing can resume the session, so its container
and snapshots are removed at the end of the run.

## Operator limits: host directories, host network, disk

Whoever writes an agent file decides what its containers ask for: `mounts`
can name any directory the server's account can read, and `net: host` gives
the machine's network, services listening on `127.0.0.1` included. When agent
authors are not trusted with that account, the operator bounds it:

```bash
agents-exe --agent-file ./agent.json serve --session-sandbox podman \
  --session-sandbox-allow-mount /srv/datasets \
  --session-sandbox-allow-mount /srv/exchange:rw \
  --session-sandbox-no-host-network \
  --session-sandbox-disk-mb 4000
```

Without these options nothing is refused and nothing is limited, as before.

An agent that asks for more fails to load, and the message names the key and
the option: `sessionSandbox.net: the host's network is refused by
--session-sandbox-no-host-network (use "private" or "none")`. The same check
runs in the server each time a container is created or started, whatever asked
for it: a new session, a resumed, restored, recovered or forked one, a
helper, and the container that lists an MCP server's tools. A session recorded
before the options were set is refused too (`sandbox_failed`), and one whose
container still runs is stopped at the server's start. Nothing is dropped
silently: the session keeps its spec, and starts again if the operator allows
it.

**Host directories.** `--session-sandbox-no-host-mounts` refuses them all;
`--session-sandbox-allow-mount DIR` refuses all but `DIR` and what is below.

- `..` and symlinks are resolved first, and the resolved path is what podman
  gets. A symlink that leaves the allowed directory is refused.
- `DIR` allows read-only mounts. `DIR:rw` also allows `"mode": "rw"`, for that
  directory itself and not for those below it: a session writing in `DIR` could
  replace a directory below by a symlink to anywhere, just as another
  session's mount of it is checked. List each read-write directory; one below
  another is refused at start.
- The directories of an agent's **bash tools** are host directories as well:
  they are mounted read-only for the tools to run inside, so they need to be
  allowed too, or their toolbox entry marked `"runs": "host"`. The tool files
  stored with an agent (`PUT /v1/agents/:slug`) are the exception: the server
  writes them itself, in a directory of its own, and mounts that read-only.
- The socket of a container engine (podman, docker, containerd, cri-o, at the
  usual places or named by `DOCKER_HOST` / `CONTAINER_HOST`) gives the server's
  account to whoever reaches it. It is refused with every directory above it
  (`/run`, `/`), even in an allowed directory. A socket elsewhere, in a
  directory you allow, is yours to keep out, as are the server's own files (its
  database, its API keys).
- An image read from a host path (`oci-archive:/…`, `dir:/…`) is refused while
  mounts are restricted.
- Allow only directories that the agents' authors cannot change by other
  means: between the check and podman's use of the path, a process on the host
  that can rename things there could still swap one.

**Network.** `--session-sandbox-no-host-network` refuses `net: host`.
`private`, the default, still reaches the internet, the local network and what
the host serves on its own addresses: it is not a firewall. Use `none`, or the
host's firewall, for that.

**Disk.** `--session-sandbox-disk-mb N` limits what one session writes in its
container: the container's own files, plus those its earlier snapshots hold,
so an idle snapshot and a restore do not start the count again. The server
measures each running container every 5 seconds. Past the limit it stops the
container; the sandbox is `failed`, with the reason on the record, in the
`sandbox.failed` event (`step`: `disk`) and in the answer of each tool call
after. The files stay. The container starts again if the operator raises the
limit, or recover it with `discard` to go back to the last snapshot. An agent
may ask for less with `resources.diskMb`; asking for more fails its load.

This is a measure, **not a hard limit**:

- A fast writer gets past `N` by what it writes in the 5 seconds between two
  measures, plus the time to measure and stop. Leave room on the disk.
- It counts blocks, not inodes: many empty files are nearly free. A file that
  was deleted and is still held open is not seen.
- `rw` mounts are outside it, and the snapshots have their own limit, the
  quota below. It is per session, so the total is bounded by the number of
  sessions kept, not by `--session-sandbox-max-running`.
- Nothing is measured while the server is down. A normal stop leaves no
  container running when there is a limit; a crash does, until the next start.
- With the limit, a container has no `podman logs`, and an image's `VOLUME`
  is an ordinary directory of the container: neither would be counted
  otherwise. A container created before the limit was set keeps its own until
  it is next restored.

podman's hard limit (`podman create --storage-opt size=`) works only where the
storage driver supports it (overlay on XFS with project quotas), and fails to
create a container elsewhere, so agents-exe does not pass it. Where it works,
set `size` under `[storage.options.overlay]` in `storage.conf`; otherwise, put
podman's storage on a filesystem of its own.

**Snapshot quota.** `--session-sandbox-disk-quota-mb` counts what snapshots
add to the disk: a layer that several snapshots share counts once, and the
images sessions started from do not count. Two exceptions count for what they
take: a snapshot flattened into one layer (past 100) holds its own copy of the
image, and an image that was removed or replaced since is kept by its snapshots
alone. The sizes shown per snapshot (`size_bytes`) are still those of the whole
image.

**What these options do not cover.** They bound the container. A tool marked
`"runs": "host"`, an MCP server on the host, and the system, SQLite and OpenAPI
tools run as the server's account, outside it: restrict who may store agents
(`--admin-owners`).

## Reference: API, events and clients

| route | what it does |
|---|---|
| `POST /v1/sessions` `{"sandbox_from"}` | starts the new session from a copy of this session's files: see [above](#starting-from-an-earlier-sessions-sandbox) |
| `GET /v1/sessions/:id/sandbox` | the record (without host paths), its snapshots, the disk they use and the limits; `404 no_sandbox` when the session has none |
| `POST /v1/sessions/:id/sandbox/stop` | applies the idle step now |
| `POST /v1/sessions/:id/sandbox/snapshot` `{"label"?}` | takes a snapshot (`reason: manual`) |
| `GET /v1/sessions/:id/sandbox/recover` | what recovering the sandbox would do: the session's status, the sandbox's state, last error, last good snapshot, `busy`, `stuck`, and per choice `available`, `starts_from`, `keeps`, `loses` |
| `POST /v1/sessions/:id/sandbox/recover` `{"choice", "resume"?, "mode"?}` | recovers it (`keep` or `discard`) and starts it; `resume` resumes the session after. Answers `started`, `started_from`, `snapshot_taken`, `start_error`, `resumed` or `resume_error`. `409 run_in_progress`, `409 sandbox_recover_refused`, `503 sandbox_failed` |
| `GET /v1/sessions/:id/sandbox/files?path=` | a directory's entries inside the running container (the workdir by default; a relative path is from it): `{path, entries: [{name, type, link, size, mtime}], truncated}`, directories first, `path` resolved inside. Read with an exec in the container, never from the host, and never starting it: `409 sandbox_not_running` otherwise. `404 sandbox_file_not_found`, `400 sandbox_file_wrong_kind` |
| `GET /v1/sessions/:id/sandbox/file?path=[&download=1]` | one file's bytes, typed by extension (`text/plain` for other UTF-8), with `X-Content-Type-Options: nosniff`, `Content-Security-Policy: sandbox` and `Content-Disposition` (`attachment` with `download`). `413 sandbox_file_too_large` past `--session-sandbox-file-max-mb`; otherwise as `/files` |
| `GET /v1/sessions/:id/sandbox/export[?snapshot=]` | a snapshot as an archive for `podman load`, with `--session-sandbox-export`: see [above](#taking-a-snapshot-elsewhere) |

Events on the session's feed, each with `host`: `sandbox.started` (`from`:
`image`, `stopped` or a snapshot id), `sandbox.snapshotted` (`snapshot`,
`kind`, `reason`, `size_bytes`, `seconds`), `sandbox.stopped`,
`sandbox.removed`, `sandbox.failed` (`step`, `detail`), `sandbox.recovered`
(see above). `GET /healthz`
reports under `sandboxes` the instances running, the snapshots, their bytes
and the limits in force. A delete's plan counts `sandbox_instances` and
`sandbox_snapshots`.

The TUI shows the events in its status bar and a `[sandbox running]`
(stopped, snapshotted, failed) badge on the conversation; the serve web UI
shows the state in the header and, in the history view, the snapshot each
archive holds. Clicking the header's sandbox badge (marked `recover` when
the sandbox or the session is stuck) opens the recovery panel, one card per
choice, stacked on a phone; in the TUI, Meta+R opens the same view (K keeps,
D discards, each pressed twice; A toggles resuming after).

## Cost

The time a container runs and the disk its snapshots take can be reported to the
session's budget: see [budgets](budgets.md#the-sessions-container-reportcontainer).

## Limits

- One backend, podman (rootless works). A VM backend fits the same
  interface and is not built.
- `filesystem` snapshots only: processes are not kept across an idle
  snapshot. `memory` snapshots (CRIU) are not built.
- One host: a session's sandbox and its snapshots live on the machine that
  made them. The host id is recorded everywhere so that several hosts can
  be added later, but a server never runs or restores another host's
  sandbox.
- Snapshots hold whatever the tools wrote, so treat them like the
  conversation: they stay on the host and are deleted with the session, or with
  the last one that started from them. With `--session-sandbox-export` the
  session's owner can take a copy elsewhere, which no deletion here reaches.
