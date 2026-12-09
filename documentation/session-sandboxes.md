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
- [Helpers: share, fork, fresh, none](#helpers-share-fork-fresh-none)
- [What runs inside, what stays on the host](#what-runs-inside-what-stays-on-the-host)
- [Reference: the `sessionSandbox` key](#reference-the-sessionsandbox-key)
- [Reference: operator options](#reference-operator-options)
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
| delete | the container and every snapshot of each deleted session are removed |
| server restart | records are reconciled with the containers labelled with this host's id |

**Idle** means: no run on the session or on a session sharing its sandbox,
no background tool call running in it, and no live `service` process
started in it (unless `idle.ignoreServices` is true). A live dev server
therefore holds the sandbox up until its own idle timeout stops it.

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
(`idle`, `continue`, `fork`, `helper-fork`, `shutdown`, `manual`), its
parent snapshot and its size. That is what lets the lineage of a session
cover its files and not only its turns:

| link | the files it gets |
|---|---|
| a fork at the head | a snapshot of the source taken at the fork |
| a fork of a prefix | the newest snapshot taken at or before that turn; the fork's first turn says which turn the files are from |
| an archive (left behind by a compaction, a tail call or a `continue`) | the snapshot taken at the swap; forking the archive, the undo of a compaction, brings back the files of that moment too |
| a `share` helper | none of its own: it uses its owner's |
| a `fork` helper | a snapshot of the caller taken at the call |

`idle.afterSeconds: 0` takes a snapshot at every run end: it costs one
commit per run and makes every fork of a prefix exact.

The model can take a restore point itself: the System Toolbox capability
`sandbox` gives `status` (the record, the snapshots, the limits) and
`snapshot` with a `label`. Forking the session at that point is the undo.

**Retention.** A snapshot that a session, an archive or a fork points at is
never dropped, nor a session's newest while it is the only copy of the
files. Beyond that a session keeps its `snapshot.keep` newest and drops
those older than `snapshot.maxAgeSeconds`. Each restore and snapshot adds a
layer to the image; a snapshot whose image would reach 100 layers is
committed with `--squash` into one.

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
| bash tools, v1 and v2 (`oneshot`, `stream`, `service`), skill scripts | inside, through `podman exec`, in `workdir`; the tools' directories are mounted read-only at the same paths |
| Developer Toolbox (read, write, patch, search, directory, the build command), the Lua `fs` module | on the container's files, one `podman exec` per operation |
| MCP servers | inside, one per session, started at its first call (`"runs": "sandbox"`, the default); their tool list is read at load from a short-lived probe container of the same image |
| System, SQLite, OpenAPI and PostgREST tools, helper calls | on the host |

`"runs": "host"` on a bash toolbox entry or an MCP server entry keeps it on
the host (an MCP server then shared by every session, as without a
sandbox), for a tool that has to talk to a host service.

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
| `resources` | `cpus`, `memoryMb` | none |
| `mounts` | host directories (relative to the agent file) as `{"host", "at", "mode"}`, read-only unless `"mode": "rw"`; a `rw` mount is outside every snapshot | none |
| `start` | `create` (with the session), `first-run`, `first-call` | `first-run` |
| `idle.afterSeconds` | seconds after a run stops before `idle.then` | the operator's default, 300 |
| `idle.then` | `snapshot`, `stop`, `keep` | `snapshot` |
| `idle.ignoreServices` | whether live `service` processes stop holding the sandbox up | `false` |
| `snapshot.kind` | `filesystem`; `memory` is not supported and fails to load | `filesystem` |
| `snapshot.keep` | snapshots kept per session, on top of those something points at | the operator's default, 3 |
| `snapshot.maxAgeSeconds` | age after which a snapshot nothing points at is dropped | the operator's default, none |

The spec is copied into the session's record when it is created: a changed
`image` applies to new sessions only, while `idle` and the retention keys
are read from the current agent file.

## Reference: operator options

`agents-server`, `agents-exe run` and `agents-exe tui` take the same options:

| option | what it sets | default |
|---|---|---|
| `--session-sandbox podman` | enables the backend; without it an agent with `sessionSandbox` fails to load | off |
| `--session-sandbox-images PATTERN` | glob an image must match (repeatable) | any |
| `--session-sandbox-idle-seconds N` | `idle.afterSeconds` for agents that do not say | 300 |
| `--session-sandbox-keep N` | `snapshot.keep` for agents that do not say | 3 |
| `--session-sandbox-snapshot-max-age S` | `snapshot.maxAgeSeconds` for agents that do not say | no limit |
| `--session-sandbox-max-running N` | instances running at once on this host; a start beyond is refused | 8 |
| `--session-sandbox-disk-quota-mb N` | disk used by all snapshots; a snapshot beyond fails and leaves the instance | reported, not limited |
| `--session-sandbox-host-id ID` | this machine's sandbox host id, stable across restarts | the hostname |

The first four are defaults that an agent file overrides; the last three
are limits of the host. `--session-sandbox` and `--isolate-tools` are
refused together: both claim bash tool calls.

**Failures fail closed.** A run that cannot get its container fails with
`503 sandbox_failed`, and its tools never run on the host instead; the next
run tries again. A snapshot that fails at idle leaves the container as it is
and is retried.

**Restarts.** A container does not die with the server. At start, a running
container is adopted, a stopped one marked `stopped`, a missing one `lost`
(the next run restores from the newest snapshot and tells the model), and a
container no record knows is removed. Only containers labelled with this
server's host id are touched; a run taken over by a server with another
host id fails with `409 sandbox_elsewhere`.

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

## Reference: API, events and clients

| route | what it does |
|---|---|
| `GET /v1/sessions/:id/sandbox` | the record (without host paths), its snapshots, the disk they use and the limits; `404 no_sandbox` when the session has none |
| `POST /v1/sessions/:id/sandbox/stop` | applies the idle step now |
| `POST /v1/sessions/:id/sandbox/snapshot` `{"label"?}` | takes a snapshot (`reason: manual`) |

Events on the session's feed, each with `host`: `sandbox.started` (`from`:
`image`, `stopped` or a snapshot id), `sandbox.snapshotted` (`snapshot`,
`kind`, `reason`, `size_bytes`, `seconds`), `sandbox.stopped`,
`sandbox.removed`, `sandbox.failed` (`step`, `detail`). `GET /healthz`
reports under `sandboxes` the instances running, the snapshots, their bytes
and the limits in force. A delete's plan counts `sandbox_instances` and
`sandbox_snapshots`.

The TUI shows the events in its status bar and a `[sandbox running]`
(stopped, snapshotted, failed) badge on the conversation; the serve web UI
shows the state in the header and, in the history view, the snapshot each
archive holds.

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
  conversation: they stay on the host and are deleted with the session.
