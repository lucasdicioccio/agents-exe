# Spec: sessions that carry a sandbox (podman, later a VM) in lockstep

Status: proposal, 2026-12-09, from an owner request in the project chat
(projectz feature fbea7ad2). Nothing here is built. The code references were
checked against `main` at `06e9656`; functions are named rather than line
numbers.

Not reviewed by the owner yet. Every choice below is a recommendation; §11
lists the ones the owner has to settle, the three asked in the chat first.

What was not checked: no podman command was run for this spec. The
development machine has podman 5.7.0 (rootless, overlay, `crun`) and a
`criu` binary, but what podman does there (commit time, a rootless
checkpoint, layer depth) is stated from its documentation and marked "to
verify" where the design depends on it. Delivery 1 starts by verifying
them.

## Goal

A session today is a conversation: turns, mail, parameters, a lineage. What
its tools do happens on the host, in the directories the agent file allows.
The owner asked for an agent execution to carry **a whole execution
environment** with it, a podman container or a virtual machine, whose life
follows the session's:

* starting a session starts the sandbox;
* an idle session's sandbox is snapshotted and stopped;
* resuming the session restores it;
* a compaction or a tail call keeps it, a fork branches it, a delete drops
  it;
* the session's tools (bash scripts, file tools, build commands) run inside
  it, not on the host;
* the snapshot is recorded with the session, so the lineage (archives,
  forks, helpers) covers the environment and not only the conversation.

The session side is ready for this: `todos/helper-call-modes.md` gave
sessions a relation, archives, an in-place continue and detached helpers.
The environment side is new.

## 1. Today's behaviour

### 1.1 Where tools run

Every tool runs in the agents-exe process or as its child, on the host:

* **Bash tools** (`Tools.Bash`, `Tools.ScriptProcess`, `Tools.ScriptService`)
  are child processes. A v2 tool with a `runtime` is started through
  `ScriptRuntime.prepareLaunch`, which builds a `Launch` (command,
  arguments, environment, working directory) and can wrap it in `bwrap` or
  Landlock (`--sandbox bwrap|landlock|auto`) and a run-as mechanism.
  `service` processes are kept in `globalProcessRegistry`, owned by the
  session that started them, and stopped on delete
  (`stopSessionProcesses`). They are lost with the process.
* **Developer Toolbox** file capabilities (`read-file-range`,
  `write-file-range`, `patch-file`, search, directory, the build command)
  are Haskell code calling `System.Directory` on host paths, filtered by a
  `FileSandbox` predicate (`developerToolboxFileSandbox`).
* **Lua tools** run in-process; their `fs` module follows a
  `FileSandboxConfig`.
* **MCP servers** are started by the host when it loads an agent, to list
  their tools.
* **System, SQLite, OpenAPI, PostgREST, declared tools, helper calls** are
  the runtime itself or network calls from it.

### 1.2 What "sandbox" already means here

Three things carry the name, none of which is an environment:

| | what it is | state |
|---|---|---|
| `FileSandbox` (`fileSandboxes`, `developerToolboxFileSandbox`) | a path predicate and size limits for in-process file tools | none |
| `runtime.sandbox` with `--sandbox bwrap\|landlock\|auto` (`todos/bash-tools-v2.md` §1.4) | confinement of one tool process: paths, network, `/tmp` | none; `bash-tools-v2.md` lists images and containers as a non-goal |
| `--isolate-tools docker:IMAGE\|process:PATH` (`Tools.Isolated`, `Session.Isolation.dockerRunner`) | each bash or MCP call is handed as a JSON envelope to `docker run --rm -i IMAGE` or to a worker | none: a new container per call, removed after |

So the robot's answer in the chat ("no container layer") needs one
correction: there is a per-call container runner. It keeps nothing between
two calls, which is the whole point of this spec.

### 1.3 The session lifecycle the sandbox has to follow

All in `Host.Runner`:

| step | function | what happens today |
|---|---|---|
| create | `createSessionForNodeAt` | a stored session; a run when a message came with it |
| run starts | `startRun`, from `postMessage`, `resume`, `completeCall`, `wakeOnMail`, `recoverSession` | `runLoop` steps the session |
| run stops | `afterRunStopped` | status `idle`, `paused`, `waiting_external` or `failed`; detached helpers report |
| idle for long | `evictIdle` | the live state is dropped after `--live-session-ttl`, rebuilt on demand |
| tail call, compaction, client continue | `continueLocked` | same session id, turns moved to an archive session (`relation: archive`, `continuedFrom`) |
| fork | `forkSessionWithParams` | a copy of the turns, or of a prefix, under a new id (`forkedFromSessionId`) |
| helper call | `serverRunSubagent` | a child session, `relation: call` or `detached` |
| delete | `deleteSession` | the whole subtree, archives included; service processes stopped |
| restart | `recoverOnStartup` | runs are taken up again; processes are gone |

There is no hook at any of these for anything outside the store.

### 1.4 Gaps this design closes

| | Gap |
|---|---|
| S1 | Nothing owns an environment for a session: no container, no VM, no handle to one. |
| S2 | Tools that run processes or touch files have one place to do it, the host. |
| S3 | The lifecycle steps of §1.3 cannot start, stop or copy anything outside the store. |
| S4 | A fork, an archive and a helper session copy or share a conversation, never the files it produced. Forking an archive "undoes" a compaction but not what the tools did since. |
| S5 | What survives a restart is the conversation; a service process, a build directory in `/tmp`, an installed package do not, and nothing tells the model. |

## 2. The model

Four words, used the same way everywhere below.

* A **sandbox spec** says what environment a session gets: a backend, a
  base image, limits, mounts. It comes from the agent file (§3).
* An **instance** is one live environment of one backend: a podman
  container, later a VM. It has a state and is owned by exactly one
  session.
* A **snapshot** is an immutable copy of an instance at one moment, from
  which any number of instances can be started. It has a kind:
  `filesystem` (the disk) or `memory` (the disk and the running
  processes).
* A session's **sandbox record** ties them together: the spec it was
  created with, its instance if it has one, its newest snapshot, and
  whether it owns the sandbox or uses another session's.

The sandbox has its own state, next to the session's status and not inside
it. As for archives in `helper-call-modes.md`, `SessionStatus` gets no new
value.

| sandbox state | meaning |
|---|---|
| `none` | the session has a spec and nothing was started yet |
| `running` | the instance is up; tool calls can go in |
| `stopped` | the instance exists and is not running (its disk is kept by the backend) |
| `snapshotted` | no instance; the newest snapshot is what a restore starts from |
| `lost` | the record says `running` or `stopped` and the backend does not know the instance |
| `failed` | a start, a restore or a snapshot failed; the detail says which |

A session without a spec has no record and behaves exactly as today.

## 3. Declaring it

Two places, as for `runtime.sandbox`: the **agent file says what it needs**,
the **operator says how it is provided**.

**The agent file** gains `sessionSandbox`:

```json
{ "sessionSandbox": {
    "image": "docker.io/library/debian:13",
    "workdir": "/work",
    "net": "host",
    "resources": { "cpus": 2, "memoryMb": 4096, "diskMb": 20000 },
    "mounts": [ { "host": "./seed", "at": "/seed", "mode": "ro" } ],
    "start": "first-run",
    "idle": { "afterSeconds": 300, "then": "snapshot" },
    "snapshot": { "kind": "filesystem", "keep": 3 } } }
```

| key | values | default |
|---|---|---|
| `image` | what a new instance starts from. An OCI image reference for podman; a VM backend reads the same key its own way (§4) | required |
| `workdir` | where tools run, and the root of relative paths | `/work`, created if missing |
| `net` | `host`, `none`, `private` (its own network namespace, outgoing only) | `private` |
| `resources` | limits the backend enforces | none |
| `mounts` | host directories, relative to the agent file, read-only unless `rw`. A `rw` mount is outside every snapshot, and the spec says so in `check` | none |
| `start` | `create` (with the session), `first-run`, `first-call` (the first tool call that needs it) | `first-run` |
| `idle.afterSeconds`, `idle.then` | how long after a run stops, and what then: `snapshot` (snapshot, remove the instance), `stop` (stop, keep the instance), `keep` | 300, `snapshot` |
| `snapshot.kind` | `filesystem`, `memory` | `filesystem` |
| `snapshot.keep` | snapshots kept per session, on top of those an archive or a fork points at | 3 |

**The operator** enables a backend on the host: `--session-sandbox podman`
on `agents-server` and the TUI (`HostConfig`, next to
`hcToolIsolation`), with `--session-sandbox-images PATTERN` (repeatable) to
bound which images an agent file may name. An agent that declares
`sessionSandbox` on a host with no backend **fails to load** with a
`LoadingError` naming the key: it never runs on the host by silence. This
is the rule `runtime.sandbox` and `run_as` already follow.
`agents-exe check --probe` reports the backend, what it can do here
(snapshot kinds, rootless or not), and for each agent the image and whether
it is present.

The name: the key is `sessionSandbox` and not `sandbox` because of §1.2.
The owner may prefer `environment` (§11, question 9).

`--session-sandbox` and `--isolate-tools` on the same host are refused at
start in the first delivery: both claim bash tool calls.

## 4. The backend: an interface, podman first

Recommendation for the owner's first question: **write the interface now,
ship podman only**. The interface is small, and writing the lifecycle
against podman directly would put container words (image, commit, exec)
into `Host.Runner`, where a VM backend would later have to be threaded
through every step of §5.

```haskell
data SandboxBackend = SandboxBackend
    { sbName :: Text
    , sbProbe :: IO BackendSupport
    -- ^ Snapshot kinds, limits, and why not when something is missing.
    , sbCreate :: InstanceName -> SandboxSpec -> Maybe SnapshotRef -> IO (Either SandboxError InstanceRef)
    -- ^ From the spec's image, or from a snapshot. Does not start it.
    , sbStart :: InstanceRef -> IO (Either SandboxError ())
    , sbStop :: InstanceRef -> IO (Either SandboxError ())
    , sbRemove :: InstanceRef -> IO (Either SandboxError ())
    , sbStatus :: InstanceRef -> IO InstanceStatus
    , sbList :: IO [(InstanceRef, InstanceLabels)]
    -- ^ Every instance this host created, for reconciliation (§8).
    , sbSnapshot :: InstanceRef -> SnapshotKind -> SnapshotName -> IO (Either SandboxError SnapshotRef)
    , sbDropSnapshot :: SnapshotRef -> IO (Either SandboxError ())
    , sbExec :: InstanceRef -> ExecRequest -> Launch
    -- ^ The host command that runs this argv inside, with the given
    -- environment, working directory and stdin.
    }
```

`sbExec` returns a `ScriptRuntime.Launch`, the value `prepareLaunch`
already produces: every code path that starts a tool process today takes a
`Launch` or a `CreateProcess`, so the sandbox is one more wrapper around
the command, like `bwrap` and run-as. Nothing above the interface knows
what an image is; `SnapshotRef` and `InstanceRef` are opaque text with the
backend's name.

**Podman** (rootless, the operator's user), to verify in Delivery 1:

| interface | podman |
|---|---|
| `sbCreate` | `podman create --name agents-<session> --label agents-exe.session=<id> --label agents-exe.store=<store id> ... IMAGE sleep infinity`, with `--init`, the mounts, the limits and the network |
| `sbStart`, `sbStop`, `sbRemove` | `podman start`, `podman stop`, `podman rm -f` |
| `sbExec` | `podman exec -i --workdir W --env K=V ... agents-<session> ARGV` |
| `sbSnapshot`, `filesystem` | `podman commit --pause` to a local image `localhost/agents-exe/<session>:<n>` |
| `sbSnapshot`, `memory` | `podman container checkpoint --create-image` (§6.2) |
| `sbCreate` from a snapshot | `podman create` from the committed image; `podman container restore` for a memory snapshot |
| `sbDropSnapshot` | `podman rmi` |

Secrets never go into `podman create`: a commit records the container's
configuration, its environment included. Values reach a tool through
`podman exec --env` only, which belongs to one exec.

**A VM backend** (Delivery 4, §10) fills the same record: create from a
base disk image, start, a guest agent or SSH for `sbExec`, a disk snapshot
(qcow2 overlay) for `filesystem`, the hypervisor's save for `memory`. Which
hypervisor is the owner's choice (question 2). One route keeps almost all
of the podman backend: `podman --runtime krun` runs each container in a
micro-VM, which gives VM isolation with the same commands, but no memory
snapshot.

## 5. Each session step and its sandbox step

This is the lockstep. Every row is one call into the interface from one
existing function, under the session lock that function already holds.

| session step | sandbox step | where |
|---|---|---|
| create a session whose agent has a spec | write the record (`none`). With `start: create`, create and start now | `createSessionForNodeAt` |
| a run starts | `ensureRunning` before the first step: `none` creates and starts from the image; `stopped` starts; `snapshotted` creates from the newest snapshot and starts; `lost` and `failed` as §8. With `start: first-call` this happens at the first tool call instead | `startRun`, or the tool layer |
| a run stops (`idle`, `paused`, `waiting_external`, `failed`) | arm the idle timer; nothing else. The instance stays up, so a quick follow-up message costs nothing | `afterRunStopped` |
| the idle timer fires (no run started since, §5.1) | `idle.then`: `snapshot` takes a snapshot, records it, removes the instance (`snapshotted`); `stop` stops it (`stopped`); `keep` does nothing | a reaper next to `evictIdle` |
| the live state is evicted (`--live-session-ttl`) | nothing: the record is in the store, not in the live state. The two timers are independent | `evictIdle` |
| compaction (`ContinueAs self`) | the instance is **carried over** untouched: same session id, same sandbox. A snapshot is taken at the swap and recorded on the archive (§7) | `continueLocked` |
| tail call to another agent, client continue | the same: carried over, snapshot on the archive. The session owns the sandbox, as it owns its service processes (`helper-call-modes.md` §5.3). The called agent's own `sessionSandbox` is not applied (§11, question 6) | `continueLocked` |
| fork at the head | snapshot the source now (if it has an instance; else use its newest snapshot); the fork's record starts `snapshotted` from it, with its own future instance | `forkSessionWithParams` |
| fork of a prefix, fork of an archive | the fork starts from the snapshot recorded at or before that turn (§7); a note in its first turn says which, and that later file changes are not in it | the same |
| helper call, `return` | the child **shares** the caller's sandbox (§5.2) | `serverRunSubagent` |
| helper call, `detached` | by the reference's `sandbox` key: `share` (default), `fork`, `fresh`, `none` (§5.2) | the same |
| pause, `waiting_external` | as any run stop: the timer decides | |
| cancel a run | exec'd processes of that run are killed as today (the process group of the host-side `podman exec`); the instance stays | `cancelRunWith` |
| delete | remove the instance and every snapshot of each deleted session; `DeletionPlan` gains their counts, so a dry run shows them | `deleteSession` |
| server shutdown | each running instance is treated as idle with `afterSeconds: 0`, within a bound; what is left is found again at start | `shutdownSessionRunner` |
| server start | reconcile records with `sbList` (§8) | `recoverOnStartup` |

### 5.1 What "idle" means for a sandbox

A sandbox is idle when, for `idle.afterSeconds`:

* no run is active on its owner session, nor on any session sharing it
  (§5.2);
* no background tool call of those sessions is running inside it;
* no `service` process started in it is alive, **or** the agent file says
  they do not count (`idle.ignoreServices`, default false).

The third line matters with `filesystem` snapshots, which do not keep
processes: a session that started a dev server and went quiet would
otherwise lose it after five minutes. With the default, a live service
holds the sandbox up until the service's own `timeout.idle` stops it.

`afterSeconds: 0` snapshots at every run end. It costs a commit per run and
gives every turn boundary its own snapshot, which makes forks of a prefix
exact (§7).

### 5.2 Helpers: share, fork or fresh

The owner's third question. A reference in `extraAgents` gains `sandbox`,
next to `call-modes`:

| value | the child's sandbox | its files and the parent's |
|---|---|---|
| `share` | the parent's instance. The child's record says `sharedFrom: <owner session>` and holds no instance of its own | the same files, at the same time |
| `fork` | a new instance from a snapshot of the parent taken at the call | a copy; nothing flows back by itself |
| `fresh` | a new instance from the child agent's own `sessionSandbox` | unrelated |
| `none` | no sandbox; allowed only when the child's agent has no tool that needs one | n/a |

Recommendation: **`share` is the default in every mode**, and `fork` and
`fresh` are opt-in.

* It is what happens today: a helper works in the same directories as its
  caller, and callers rely on it ("fix the failing test" is useless if the
  fix lands in a copy).
* A `return` child runs while its caller waits, so sharing has no
  concurrency of its own.
* A `detached` child does run in parallel with its parent, and two agents
  editing one tree can collide. That is already true on the host. An agent
  that wants isolation says `fork`, and gets the files back the way two
  people would: the child reports a patch or a path, and `mounts` or a
  copy brings it over. A merge of two snapshots is not something a backend
  can do and this spec does not try.
* Tail calls have no choice to make: the session is the same, so is the
  sandbox (§5).

Rules for `share`: the owner is the nearest ancestor that holds an
instance; a shared sandbox is idle only when every session using it is
(§5.1); snapshots belong to the owner and are recorded for the child by
reference; deleting a sharing child drops nothing; deleting the owner
deletes the subtree anyway. A `fork` child of a parent that itself shares
forks the owner's instance.

For `fork`, the snapshot at the call is a `filesystem` one even when the
agent asks for `memory`: two copies of the same running processes, with
the same listening ports and open connections, are not a useful start.

## 6. Snapshots

### 6.1 Kinds

The owner's second question. Recommendation: **`filesystem` first, as the
default; `memory` later, as an opt-in that falls back.**

| | `filesystem` (`podman commit`) | `memory` (CRIU, `podman container checkpoint`) |
|---|---|---|
| keeps | every file in the instance outside `rw` mounts and tmpfs | the same, plus every process, its memory and open files |
| loses | running processes: service processes, shells, anything in a tmpfs | TCP connections to the outside unless asked (`--tcp-established`), and the host-side ends of `podman exec` |
| needs | nothing beyond podman | `criu`, a runtime that supports it, and root or `CAP_CHECKPOINT_RESTORE`; podman documents checkpointing as unavailable rootless (to verify on 5.7) |
| cost | the changed files since the last layer | the above plus the memory of every process |
| start N from one | yes, an image | restoring one checkpoint twice is possible (`--import --name`) but the copies clash on addresses and ports |
| a VM's equivalent | a disk snapshot | the hypervisor's state save |

`filesystem` is enough for the cases that motivated the request: installed
packages, a checkout, build outputs and caches come back. It works
rootless, which is how the server runs. Its one visible loss is processes,
and the design makes that explicit instead of hiding it (§6.3).

### 6.2 `memory`, when asked for

`snapshot.kind: memory` is honoured when `sbProbe` says the backend can do
it here; otherwise the agent **fails to load** naming the key, unless it
writes `"kind": ["memory", "filesystem"]`, an ordered list as for
capability backends in `bash-tools-v2.md` §1.5. The open problem is the
host side of `podman exec`: a tool process started through exec has its
pipes held by agents-exe, and a checkpoint either refuses or cuts them. So
with `memory`, `service` processes are started detached inside the
instance by a small supervisor (their output read from files in the
instance), which is the main work of Delivery 3. A `memory` snapshot is
never used for a fork (§5.2) or after a `lost` instance on another
machine.

### 6.3 What the model is told

A model that set something up and finds it gone will loop. Whenever a run
starts on an instance that is not the one the previous run ended on, the
runtime adds one generated line to the turn, as mail from `sandbox`, the
way `[continued from session ...]` is added:

```
[sandbox restored from a filesystem snapshot taken after turn 41.
 Files are as they were. Processes were not kept: 2 service processes
 stopped (dev-server p_3f2a, log-watch p_91c0). Start them again if needed.]
```

Service handles that died with a snapshot become final with
`stopped: sandbox snapshotted`, so `processes list` agrees with the line.
For a `lost` instance (§8) the line says what was lost: every file change
since that snapshot.

### 6.4 Retention

Each session keeps its `snapshot.keep` newest snapshots, plus every
snapshot an archive, a fork or a `fork` child still points at. A snapshot
is dropped when nothing points at it. Committed images share layers, so a
chain costs its differences only; a long chain is squashed when it reaches
a backend limit (overlay has one, to verify). The server reports disk used
by snapshots per session (`GET /v1/sessions/:id/sandbox`) and in total
(`runnerStats`).

Snapshots are as sensitive as the session's conversation, and more: they
hold whatever the tools wrote, credentials included. They are local to the
host, deleted with the session, and never pushed anywhere by default (§11,
question 8).

## 7. Where the refs live: lineage covers the environment

Two stored things, on SQLite and Postgres, in one migration per database.

**A column `sandbox` on the session row** (JSON, next to `relation` and
`helper_call` in `SessionMeta`):

```json
{ "backend": "podman", "state": "snapshotted",
  "spec": { "image": "docker.io/library/debian:13", "...": "..." },
  "instance": null, "host": "thinkpad",
  "snapshot": "snap_7d1e", "sharedFrom": null }
```

The spec is copied into the record at creation, so a session keeps the
environment it was created with when the agent file changes (a changed
`image` applies to new sessions; `idle` and `keep` are read from the
current agent file).

**A table `sandbox_snapshots`**: `id`, `session_id` (the owner at the time),
`backend`, `kind`, `ref` (the backend's opaque name), `parent` (the
snapshot the instance had been started from), `turn_count` (how many turns
the session had), `reason` (`idle`, `continue`, `fork`, `helper-fork`,
`shutdown`, `manual`), `created_at`, `size_bytes`.

How each lineage link gets its environment:

| link | what points at a snapshot |
|---|---|
| a live session | `sandbox.snapshot`, its newest |
| an archive (`continuedFrom`) | its own `sandbox` column: state `snapshotted`, the snapshot taken at the swap, no instance ever. Forking the archive, the undo of a compaction, restores the files of that moment too (closes S4) |
| a fork (`forkedFromSessionId`) | starts `snapshotted` from the snapshot chosen in §5; that snapshot's `parent` chain goes back into the source's history |
| a `share` child | `sharedFrom`, no snapshot of its own |
| a `fork` child | starts from the `helper-fork` snapshot |

`turn_count` is what lets a fork of a prefix pick its snapshot: the newest
one with `turn_count` at most the prefix length. It is exact only when a
snapshot was taken at that boundary, and the fork's first turn says which
turn the files are from.

The session JSON served to clients shows `sandbox` without the spec's
mounts (host paths). `session-print` prints the state and the snapshot
chain with `--with-archives`.

## 8. Failures and restarts

**Fail closed.** A tool that should run in the sandbox never runs on the
host. A start or a restore that fails makes the run fail with
`sandbox_failed` and the backend's message; the next run tries again.

**A snapshot that fails** at idle leaves the instance as it is (never
remove what was not saved), emits `sandbox.failed`, and is retried with a
backoff. An operator cap (`--session-sandbox-max-running N`) refuses new
starts with a clear error when reached; it does not stop someone else's
instance.

**Restart.** A podman container does not die with agents-server.
`recoverOnStartup` lists the backend's instances by label and compares:

| the record says | the backend says | then |
|---|---|---|
| `running` | running | adopted; the idle timer is armed |
| `running` or `stopped` | stopped | state `stopped` (the disk is intact; processes are not) |
| `running` or `stopped` | unknown | `lost`: the next run restores from the newest snapshot and tells the model (§6.3); with no snapshot, it starts from the image and says so |
| nothing (no session) | an instance with this store's label | removed, and traced. Snapshots with no row are dropped the same way |

**Several servers on one Postgres.** A sandbox lives on one machine. The
record carries `host`; a server that takes over a run whose sandbox is on
another host (`takeOverExpired`) cannot use it, and cannot restore it
either, since snapshots are local images. Recommendation: that run fails
with `sandbox_elsewhere` and the session waits for its host. Sharing
snapshots through a registry is question 8.

**Narrowing and secrets.** Unchanged. Secret parameter values reach a tool
as today, in its environment or arguments, now through `sbExec`; they are
never written into the record or into `podman create`.

## 9. Tools inside the sandbox

The rule: **what runs a process or touches files for the model goes into
the sandbox; what is the runtime itself, or a network call from it, stays
on the host.**

| tool kind | in a session with a sandbox | how |
|---|---|---|
| Bash tools, v1 and v2 `oneshot` and `stream` | inside | the tool's directory is mounted read-only at the same path; `prepareLaunch`'s result is wrapped by `sbExec`. `describe` and `check` still run on the host, at load, as today |
| Bash `service` tools | inside | the same; the handle stays in `globalProcessRegistry` on the host, which holds the exec's pipes. `stopSessionProcesses` is unchanged |
| skill scripts | inside | as bash tools |
| Developer Toolbox files, search, directory | inside | a small file interface, below |
| Developer Toolbox build command | inside | `sbExec` |
| Lua tools | the interpreter on the host; its `fs` module through the same file interface | Delivery 2; until then an agent with both `sessionSandbox` and a Lua toolbox that has `fs` fails to load |
| MCP servers | on the host, as today | they are started per agent at load, not per session. An agent file can mark a server `"runs": "sandbox"` later (not planned here) |
| System Toolbox, SQLite, OpenAPI, PostgREST, declared tools, helper calls | on the host | unchanged |

A bash toolbox entry may say `"runs": "host"` for a tool that must stay
outside (one that talks to a host service, or reads an `envdir`-provisioned
credential the sandbox should not see as a file). The default for a
session with a sandbox is `sandbox`. The tool list a model sees does not
change either way.

**Tool `runtime` fields inside.** `envdir` and `environment` are read on
the host and passed through `podman exec --env`. `rundir` is created
inside. `timeout` and `cancel` apply to the host-side exec, which forwards
signals. `run_as` becomes `podman exec --user`. `runtime.sandbox` (bwrap,
Landlock) inside a container is not attempted in the first delivery: a
tool that declares it and runs in a session sandbox fails to load naming
the field, rather than being weakened without a word (§11, question 7).

**Files.** The Developer Toolbox calls `System.Directory` and `readFile`
directly in about seventy places. They are moved behind one record:

```haskell
data ToolFs = ToolFs
    { fsRead :: FilePath -> IO (Either FsError ByteString)
    , fsWriteAtomic :: FilePath -> ByteString -> IO (Either FsError ())
    , fsStat :: FilePath -> IO (Either FsError FileStat)
    , fsList :: FilePath -> IO (Either FsError [DirEntry])
    , fsCanonical :: FilePath -> IO (Either FsError FilePath)
    , fsRemove :: FilePath -> IO (Either FsError ())
    , fsSearch :: SearchRequest -> IO (Either FsError [SearchHit])
    }
```

`hostFs` is today's code. `sandboxFs` does each operation with one
`sbExec` of a plain command (`cat`, `stat`, `find`, `grep`, a write to a
temporary file then `mv`), so an image needs a POSIX shell and coreutils
and nothing of ours. `FileSandbox` predicates keep working and now read
as paths inside the instance, checked after `fsCanonical`. Each operation
costs one exec (tens of milliseconds with podman, to measure); a
`read-file-range` is one, a `patch-file` is a read and a write.

The alternative is a worker inside the instance: the agents-exe binary
mounted read-only and driven over the envelope protocol of
`Session.Isolation`, which would run the Developer Toolbox code unchanged
and faster. It ties every image to the binary's libc. Recommended as a
later optimisation if exec cost shows (question 10).

**Context.** `AGENT_SESSION_ID` and the other session variables are passed
as today. Two are added: `AGENT_SANDBOX=1` and `AGENT_SANDBOX_WORKDIR`.

## 10. Events, API, clients, and the build plan

**Events**, on the session's feed and the owner-wide one:
`sandbox.started {session_id, backend, from}` (`image`, a snapshot id, or
`stopped`), `sandbox.snapshotted {snapshot, kind, reason, size_bytes,
seconds}`, `sandbox.stopped`, `sandbox.removed`, `sandbox.failed {step,
detail}`. `session.created` and `session.updated` carry the record with
the meta.

**API**: `GET /v1/sessions/:id/sandbox` (the record, its snapshots, disk
use), `POST /v1/sessions/:id/sandbox/snapshot` (`reason: manual`),
`POST /v1/sessions/:id/sandbox/stop` (idle now). `POST /v1/sessions` and
fork accept nothing new: the spec comes from the agent.

**For the model**: a System Toolbox capability `sandbox` with `status` and
`snapshot {"label"}`, for an agent that wants a restore point before a
risky step. Rolling back in place is not offered: forking is the undo, as
for compaction.

**Clients**: the TUI and the serve web UI show the state as a badge on the
session (`running`, `stopped`, `snapshotted`, `lost`), the restore line of
§6.3 in the conversation, and snapshots in the archive view ("history
(N)") next to each archive.

**Unchanged**: agents without `sessionSandbox`, on any host, behave and
look exactly as today. `runtime.sandbox`, `FileSandbox`, `--isolate-tools`,
the mailbox, helper modes, archives and fork keep their meaning.

### Build plan: four deliveries

As for helper call modes, each delivery is one PR, usable when it merges,
with its documentation (`documentation/agents-server.md`,
`documentation/binary-tool.md`, CHANGELOG) and tests. Deliveries 1 and 2
are the feature as asked. 3 and 4 depend on the owner's answers and can be
left unfiled.

**Delivery 1: a podman sandbox that follows the session.** Closes S1, S2,
S3. No snapshots yet: idle is `stop`, and a stopped container keeps its
disk, so the lockstep is already real.

Ships:

* the verification this spec owes: commit and exec timings, what a
  rootless podman can and cannot do here, layer limits; §6 and §11 updated
  with the findings;
* `SandboxBackend` and the podman backend (create, start, stop, remove,
  status, list, exec); `--session-sandbox`, `--session-sandbox-images`,
  `--session-sandbox-max-running`;
* `sessionSandbox` in the agent file, the load-time refusals, `check
  --probe`;
* the `sandbox` column and record; the lifecycle rows of §5 that need no
  snapshot: create, `ensureRunning`, the idle timer with `stop` and
  `keep`, cancel, delete with the `DeletionPlan` counts, shutdown,
  reconciliation at start with `lost` restarting from the image;
* helpers `share` (the only value yet), tail calls and compaction carrying
  the instance over;
* tools inside: bash `oneshot`, `stream`, `service`, skill scripts, the
  build command, `ToolFs` with `hostFs` and `sandboxFs`, `"runs": "host"`;
* events, `GET .../sandbox`, `POST .../sandbox/stop`, the state badge in
  the TUI and the web UI, the line telling the model about a stopped or
  lost instance.

Tested by:

* unit tests: the spec parser, the state machine over every row of §5 and
  §8 with a fake backend, `ToolFs` laws run against `hostFs` and a fake;
* runner tests with a scripted LLM and the fake backend, on SQLite and
  Postgres: create, run, idle stop, restart, message again; a `return` and
  a `detached` child sharing; a compaction and a tail call keeping the
  instance; delete; reconciliation of each row; fail closed when the
  backend refuses;
* tests against real podman, skipped with a message where podman is
  missing: a bash tool and each file capability inside a container, a
  service process surviving two runs, a file written in one run read in
  the next after a stop;
* one end-to-end run against the local test agent (`localdev-agents/`).

**Delivery 2: snapshots and lineage.** Closes S4, S5.

Ships:

* `sbSnapshot` and `sbDropSnapshot` for `filesystem`, the
  `sandbox_snapshots` table, `idle.then: snapshot` as the default,
  restore, retention and squashing, disk accounting;
* the snapshot at a continue recorded on the archive; fork at the head, of
  a prefix and of an archive; `fork` and `fresh` helpers;
* the restore line (§6.3) and final service handles; `lost` restoring from
  a snapshot;
* `POST .../sandbox/snapshot`, the `sandbox` capability, snapshots in the
  archive views, `session-print`;
* the Lua `fs` module on `ToolFs`;
* `agents-exe run`: a sandbox for the root session, stopped or
  snapshotted at exit, its record in the session file.

Tested by: the state machine with snapshots; runner tests for each lineage
row of §7 (a fork of an archive gets the files of the swap; a prefix fork
picks by `turn_count`; a `fork` child's writes do not reach the parent);
retention never dropping a snapshot something points at; real podman:
snapshot, remove, restore, and three forks from one snapshot; both
migrations on a database from before; an end-to-end run where a session
installs a package, idles past the timer, and uses it after the restore.

**Delivery 3: memory snapshots (optional).** `snapshot.kind: memory` on
podman with CRIU: the probe, the ordered fallback, the in-instance
supervisor for service processes, the restore line saying processes were
kept. Only if the owner wants running processes to survive idle (question
3) and accepts what it needs (root or the capability).

**Delivery 4: a VM backend (optional).** A second `SandboxBackend`, chosen
by `--session-sandbox`, with the hypervisor the owner picks (question 2).
The lifecycle, the records and the tools do not change; the delivery is
the backend, its exec channel and its two snapshot kinds.

Delivery 2 needs Delivery 1. Deliveries 3 and 4 each need Delivery 2 and
not each other.

**The owner's reminder.** The owner asked to be reminded, once this is
implemented, to ping the Discord thread
<https://discord.com/channels/274539255248977920/1405951198548332676/1580251550843150347>.
Every delivery feature filed from this plan carries that sentence in its
brief. The implementer of the **last delivery the owner asked for**
(Delivery 2 if 3 and 4 are not filed) opens a developer escalation to the
owner when its PR merges (`projectz escalate`), with the reason "session
sandboxes are implemented: ping the Discord thread" and the link above. It
is a reminder, so it blocks no other feature: its target is the delivery
feature itself, which is already done.

## 11. Questions for the owner

None of these is decided. Each has this spec's recommendation.

1. **Podman only, or an interface for podman and VMs?** (Asked in the
   chat.) Recommended: the interface now (§4), podman as its only backend
   until Delivery 4.
2. **Which VM, if any?** Not recommended yet: it depends on what the VM is
   for. Stronger isolation with the same workflow points at `podman
   --runtime krun`; full machine state (a kernel, systemd, memory
   snapshots) points at QEMU or Firecracker with a guest agent.
3. **Idle snapshot: memory or filesystem?** (Asked in the chat.)
   Recommended: `filesystem` by default, `memory` as an opt-in in Delivery
   3 (§6.1), because the server runs rootless and a memory checkpoint
   cannot be forked.
4. **A helper's sandbox: shared, forked or fresh?** (Asked in the chat.)
   Recommended: `share` by default for `return` and `detached`, `fork` and
   `fresh` on the reference; a tail call has the session's sandbox by
   construction (§5.2).
5. **When does it start, and when is it idle?** Recommended: at the first
   run (`start: first-run`), idle 300 seconds after the last run stops,
   then snapshot and remove. `start: create` matches the owner's wording
   ("instantiate a session == start") more literally and costs a container
   for sessions that never run.
6. **A tail call into an agent with a different `sessionSandbox`.**
   Recommended: the session's sandbox is kept and the called agent's
   declaration is ignored, with a trace. The alternative, switching image
   on a tail call, would throw the files away at the moment the caller
   hands work over.
7. **A tool with `runtime.sandbox` in a session sandbox.** Recommended:
   refuse at load in Delivery 1. Alternatives: run bwrap inside the
   container (the image must have it), or map `net: none` and the paths
   onto the exec.
8. **Sessions on several hosts.** Recommended: out of scope. A sandbox and
   its snapshots are local to one host and the run stays there (§8).
   Pushing snapshots to a registry would lift this and raises who may read
   them.
9. **The name.** Recommended: `sessionSandbox` and `--session-sandbox`,
   since `sandbox` already names three other things (§1.2). `environment`
   is the alternative.
10. **File tools: exec per operation, or a worker in the instance?**
    Recommended: exec per operation behind `ToolFs` (§9), the worker later
    if it is too slow.
11. **Do service processes hold a sandbox up?** Recommended: yes (§5.1),
    with `idle.ignoreServices` to turn it off.
12. **Retention and limits.** Recommended: 3 snapshots per session plus
    those pointed at, no time limit, an operator cap on running instances,
    no disk quota beyond the report. Budgets stay with
    `todos/buckette-integration.md`.
13. **MCP servers.** Recommended: on the host, as today. Per-session
    servers inside the sandbox are a change to how agents load and are
    left out.
14. **Build order.** Recommended: the four deliveries of §10, the last two
    optional.

## Related docs

`todos/helper-call-modes.md` (relations, archives, continue, detached
helpers), `todos/bash-tools-v2.md` (`runtime`, `runtime.sandbox`, service
processes owned by a session, ordered backends), `todos/session-mailbox.md`
(mail, which the restore line uses), `todos/durable-workflows.md`
(`Session.Isolation`, the per-call runners), `todos/os-as-standalone-server.md`
(the runner protocol), `documentation/agents-server.md`,
`documentation/binary-tool.md`.
