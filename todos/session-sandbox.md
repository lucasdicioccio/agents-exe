# Spec: sessions that carry a sandbox (podman, later a VM) in lockstep

Status: built by the core delivery (projectz feature 6a5feef2,
https://github.com/lucasdicioccio/agents-exe/pull/670), with four
additions since: recovering a stuck sandbox (#684, §8), browsing a sandbox's
files from the web UI (#697, §10), `capAdd` (#700, §3) and the operator's
limits on mounts, network and disk (#717, §3). The scripts of skills ran on
the host until #743 (§9). Proposal of
2026-12-09, from an owner request in the project chat (projectz feature
fbea7ad2). The code references were
checked against `main` at `06e9656`; functions are named rather than line
numbers.

The owner answered the 14 open questions of the first version on
2026-12-09. §11 records the decisions. In those answers, ten
recommendations were accepted as written and four were changed (bwrap inside the container, interfaces
ready for several hosts, configurable retention and limits, MCP servers
switchable between the host and the session), and the body below is
written to the decisions, not to the first recommendations.

The owner then decided three more points the same day (§11): the build
plan is **one core delivery**; memory snapshots and a VM backend are
future work, not planned; the cap on running instances defaults to 8; and
Landlock inside the instance stays unsupported.

What was not checked: no podman command was run for this spec. The
development machine has podman 5.7.0 (rootless, overlay, `crun`) and a
`criu` binary, but what podman does there (commit time, a rootless
checkpoint, layer depth) is stated from its documentation and marked "to
verify" where the design depends on it. The core delivery (§10) starts
by verifying them.

### Verified in the core delivery (2026-12-09)

Measured on the development machine (podman 5.7.0, rootless, overlay,
`crun`), with `debian:bookworm-slim`:

* `podman create` 0.07 s, `podman start` 0.1 s, one `podman exec` 0.11 to
  0.14 s, `podman commit --pause` of a small container 0.16 s; a
  snapshot, a remove, a restore and three forks from one snapshot take
  about 4 s in all. `sandboxFs` (§9) will cost one exec, about 0.12 s, per
  file operation.
* `podman create --workdir W` refuses to start when `W` is missing from
  the image, so the backend creates the workdir from the container's
  command and names it on each exec instead.
* A container whose command is `sleep` ignores `SIGTERM` and takes the
  10 s stop timeout; `--init` (catatonit) makes the stop immediate.
* **bwrap inside a rootless container (§9.1):** with the default
  options, bwrap fails ("Creating new namespace failed: Operation not
  permitted"); `--security-opt seccomp=unconfined` and
  `apparmor=unconfined` do not help. `--cap-add SYS_ADMIN,NET_ADMIN`
  (capabilities in the container's own user namespace, nothing on the
  host) is enough, with the default seccomp profile and the default masked
  paths: bwrap then builds its mount, pid and network namespaces, a write
  outside `fs.write` stays in bwrap's tmpfs and the network is cut. The
  backend adds these two capabilities only for sessions whose agent has a
  tool with `runtime.sandbox`. Decision 7 holds as decided.
* **The MCP probe instance (§9.2):** create and start 0.2 s, remove 0.26 s
  (measured again on 2026-12-09, a busier machine where one exec took
  0.2 s), plus the server's `initialize` and `tools/list` inside: under a
  second per `runs: sandbox` server at load, once per process thanks to a
  cache keyed by image, command, arguments and variable names. The
  runner test of a per-session server, two sessions and a restart, takes
  about 6 s against real podman.
* **ToolFs:** each file operation of the developer toolbox and the Lua
  `fs` module is one exec (0.12 to 0.2 s); the search tool reads files in
  batches of 200 per exec.
* **End to end** (agents-server with a Qwen model on the LAN): a session
  ran `apt-get install -y jq` in `debian:bookworm-slim` with `net: host`,
  went idle, was snapshotted (100 MB image) and its container removed; the
  next message restored it, the model was told so in the message, and
  `jq` worked without being installed again.
* **Layer chains:** each commit of an instance started from a snapshot
  adds one layer. A chain of 300 commits (301 layers) of
  `debian:bookworm-slim` was created, committed and started without error
  on rootless overlay, so no hard limit was reached; `podman commit
  --squash` flattens the whole image into one layer. The backend squashes
  a snapshot whose image would reach 100 layers (§6.4).
* **Cancel:** `podman exec` does **not** forward a signal to the process
  inside: a `SIGTERM` or `SIGKILL` to the client ends the client, and the
  process goes on running in the container (with `-i`, its stdin gets
  EOF). The process an exec starts leads its own session and process group
  inside. The backend therefore runs each exec under a host shell that
  records that process group's leader in `/dev/shm` inside and, when
  signalled, kills the group from a second exec started in a session of
  its own (so the tool runner's `SIGKILL` after its grace does not stop
  it). Verified with a cancelled `sleep 300 & sleep 301`: both gone within
  a second.
* **`agents-exe run`** keeps the records of its root session and archives,
  and their snapshot rows, in the session file under a `sandbox` key, and
  its containers carry a store label of their own (`agents-exe-run`), so a
  server's reconciliation leaves them alone. One limit of this front-end,
  for the owner to know: helpers run in-tool under `run` and share the
  root's instance (a reference's `sandbox` mode applies under the server
  only). `run --session-file` on a finished session printed its last answer
  without a new run until projectz feature 32d19a09; its prompt is now the
  next turn, and the restore line goes with it.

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
* the session's tools (bash scripts, file tools, build commands, MCP
  servers) run inside it, not on the host;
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
* **MCP servers** are started by the host when it loads an agent, once
  per agent tree (`McpSimpleBinaryConfiguration`), to list their tools.
  Every session of that agent talks to the same server process.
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
| S6 | An MCP server is one host process for all the sessions of an agent: it cannot see a session's files, and what one session makes it do is visible to the others. |

## 2. The model

Five words, used the same way everywhere below.

* A **sandbox spec** says what environment a session gets: a backend, a
  base image, limits, mounts. It comes from the agent file (§3).
* A **sandbox host** is one machine on which a backend runs, with a
  stable id. Only one exists in what this spec builds: the machine the
  server runs on. It is a word of the model all the same, because the
  owner asked for the interfaces to be ready for several (§4.1).
* An **instance** is one live environment of one backend on one host: a
  podman container, later a VM. It has a state and is owned by exactly
  one session.
* A **snapshot** is an immutable copy of an instance at one moment, from
  which any number of instances can be started. It has a kind,
  `filesystem` (the disk) or `memory` (the disk and the running
  processes), and a location: the host that holds it.
* A session's **sandbox record** ties them together: the spec it was
  created with, the host, its instance if it has one, its newest
  snapshot, and whether it owns the sandbox or uses another session's.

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
| `idle.afterSeconds`, `idle.then` | how long after a run stops, and what then: `snapshot` (snapshot, remove the instance), `stop` (stop, keep the instance), `keep` | the operator's default (300), `snapshot` |
| `idle.ignoreServices` | whether live `service` processes stop counting for idleness (§5.1) | false |
| `snapshot.kind` | `filesystem`. `memory` is future work (§6.2): until it is built, the value fails to load naming the key | `filesystem` |
| `snapshot.keep` | snapshots kept per session, on top of those an archive or a fork points at | the operator's default (3) |
| `snapshot.maxAgeSeconds` | age after which a snapshot nothing points at is dropped, the newest one excepted | the operator's default (none) |
| `capAdd` | Linux capabilities added to the container (`podman create --cap-add`), each allowed by the operator with `--session-sandbox-allow-cap`; `ALL` is refused. *Built after the core delivery* (#700) | none |

**The operator** enables a backend on the host: `--session-sandbox podman`
on `agents-server` and the TUI (`HostConfig`, next to
`hcToolIsolation`), with `--session-sandbox-images PATTERN` (repeatable) to
bound which images an agent file may name. An agent that declares
`sessionSandbox` on a host with no backend **fails to load** with a
`LoadingError` naming the key: it never runs on the host by silence. This
is the rule `runtime.sandbox` and `run_as` already follow.
`agents-exe check --probe` reports the backend, what it can do here
(snapshot kinds, rootless or not), and for each agent the image, whether
it is present, and whether it has what the agent's tools need inside
(`bwrap`, the executables of per-session MCP servers, §9).

**Retention and limits are configuration** (decision 12). The defaults
are the ones first recommended, and each can be changed:

| operator flag | what it sets | default |
|---|---|---|
| `--session-sandbox-idle-seconds N` | `idle.afterSeconds` for agents that do not say | 300 |
| `--session-sandbox-keep N` | `snapshot.keep` for agents that do not say | 3 |
| `--session-sandbox-snapshot-max-age SECONDS` | `snapshot.maxAgeSeconds` for agents that do not say | none: no time limit |
| `--session-sandbox-max-running N` | instances running at once on this host; a start beyond it is refused (§8) | 8 |
| `--session-sandbox-disk-quota-mb N` | disk all snapshots on this host add to their images; a snapshot beyond it fails as in §8 | none: disk use is reported, not limited |
| `--session-sandbox-no-host-mounts`, `--session-sandbox-allow-mount DIR[:rw]`, `--session-sandbox-no-host-network`, `--session-sandbox-disk-mb N` | what a container may have of the host, and write. *Built after the core delivery* | none: nothing refused or limited |
| `--session-sandbox-host-id ID` | this machine's sandbox host id (§4.1) | the hostname |

The first three are defaults: a value in the agent file wins, as
`snapshot.keep` does in the example above. The next two are limits of the
host, which an agent file cannot raise. The same values can be given in
the server's configuration file where it has one; the flags are the
reference. Budgets (who may spend how much) stay with
`todos/buckette-integration.md`.

The name: the key is `sessionSandbox` and the flag `--session-sandbox`,
not `sandbox`, because of §1.2 (decision 9).

`--session-sandbox` and `--isolate-tools` on the same host are refused at
start: both claim bash tool calls.

## 4. The backend: an interface, podman first

Decision 1: **write the interface now, ship podman only**. A VM backend
is future work, not planned (§10). The interface is small, and writing the lifecycle
against podman directly would put container words (image, commit, exec)
into `Host.Runner`, where a VM backend would later have to be threaded
through every step of §5.

```haskell
data SandboxBackend = SandboxBackend
    { sbName :: Text
    , sbHost :: SandboxHostId
    -- ^ The host this value drives (§4.1). Always the local one for now.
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
    , sbInstanceLabels :: InstanceRef -> IO LabelsFound
    -- ^ Whose it is (§8, "Whose a container is"); also for snapshots.
    , sbSnapshot :: InstanceRef -> SnapshotKind -> SnapshotName -> [(Text, Text)] -> IO (Either SandboxError SnapshotRef)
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
what an image is; `SnapshotRef` and `InstanceRef` carry the backend's
name, the host's id and a text only the backend reads.

**Podman** (rootless, the operator's user), to verify in the core delivery:

| interface | podman |
|---|---|
| `sbCreate` | `podman create --name agents-<session> --label agents-exe.session=<id> --label agents-exe.store=<store id> --label agents-exe.host=<host id> ... IMAGE sleep infinity`, with `--init`, the mounts, the limits and the network, and what `bwrap` needs inside when a tool asks for it (§9.1) |
| `sbStart`, `sbStop`, `sbRemove` | `podman start`, `podman stop`, `podman rm -f` |
| `sbExec` | `podman exec -i --workdir W --env K=V ... agents-<session> ARGV` |
| `sbSnapshot`, `filesystem` | `podman commit --pause` to a local image `localhost/agents-exe/<session>:<n>` |
| `sbSnapshot`, `memory` (future work, §6.2) | `podman container checkpoint --create-image` |
| `sbCreate` from a snapshot | `podman create` from the committed image; `podman container restore` for a memory snapshot (future work) |
| `sbDropSnapshot` | `podman rmi` |

Secrets never go into `podman create`: a commit records the container's
configuration, its environment included. Values reach a tool through
`podman exec --env` only, which belongs to one exec.

**A VM backend** (future work, §10) would fill the same record: create from a
base disk image, start, a guest agent or SSH for `sbExec`, a disk snapshot
(qcow2 overlay) for `filesystem`, the hypervisor's save for `memory`. No
hypervisor is chosen yet (decision 2); it depends on what the VM is for.
One route keeps almost all of the podman backend: `podman --runtime krun`
runs each container in a micro-VM, which gives VM isolation with the same
commands, but no memory snapshot.

### 4.1 Ready for several hosts

Decision 8: sessions whose sandboxes live on several machines stay **out
of scope**, and the interfaces are shaped for them now, so that adding
them later changes implementations and not types, stored rows or the
lifecycle. Four things are prepared. Each has exactly one implementation
in the core delivery of §10.

* **A host id everywhere a sandbox is named.** `SandboxHostId` is set by
  `--session-sandbox-host-id` (default: the hostname) and must stay the
  same across restarts. It is in the backend value (`sbHost`), in
  `InstanceRef` and `SnapshotRef`, in the instance's labels, in the
  session's record and in each `sandbox_snapshots` row (§7), and in the
  `sandbox.*` events (§10). Nothing reads "the local machine" implicitly.
* **Backends are looked up by host.** The runner holds
  `SandboxHosts { shLocal :: SandboxHostId, shBackend :: SandboxHostId ->
  Maybe SandboxBackend }` and not one backend. Today the map has one
  entry. A backend that drives another machine (podman over its remote
  socket, a hypervisor API) would be a second entry, and `sbExec` already
  returns a host command, which is what such a backend needs to return.
* **Where a run may happen is one function.** `sandboxPlacement ::
  SandboxHosts -> SandboxRecord -> Placement`, with `Placement = Here |
  Elsewhere SandboxHostId | Movable SnapshotRef`. `startRun` and
  `takeOverExpired` ask it and nothing else compares host names. The
  first implementation answers `Here` or `Elsewhere` only (§8).
* **Snapshots have a location, and moving one has a signature.**

  ```haskell
  data SnapshotStore = SnapshotStore
      { ssName :: Text
      , ssPut :: SnapshotRef -> IO (Either SandboxError SnapshotLocation)
      -- ^ Make a host's snapshot reachable from other hosts.
      , ssFetch :: SnapshotLocation -> SandboxHostId -> IO (Either SandboxError SnapshotRef)
      -- ^ Bring it to a host, as a snapshot that host can start from.
      , ssDrop :: SnapshotLocation -> IO (Either SandboxError ())
      }
  ```

  Only `localSnapshots` is built: its location is the host that took the
  snapshot, `ssPut` does nothing, `ssFetch` succeeds on that host and
  fails with `sandbox_elsewhere` on any other. A registry store (`podman
  push` and `pull` of the committed images) would be a second value.

What stays undecided, and is not prepared: who may read a snapshot once it
leaves its host, which host a new session's sandbox goes to, and moving a
running instance. A `memory` snapshot is tied to its host's kernel and
processor and is never `Movable`.

## 5. Each session step and its sandbox step

This is the lockstep. Every row is one call into the interface from one
existing function, under the session lock that function already holds.

| session step | sandbox step | where |
|---|---|---|
| create a session whose agent has a spec | write the record (`none`). With `start: create`, create and start now | `createSessionForNodeAt` |
| a run starts | ask `sandboxPlacement` (§4.1); when `Here`, `ensureRunning` before the first step: `none` creates and starts from the image; `stopped` starts; `snapshotted` creates from the newest snapshot and starts; `lost` and `failed` as §8. With `start: first-call` this happens at the first tool call instead | `startRun`, or the tool layer |
| a run stops (`idle`, `paused`, `waiting_external`, `failed`) | arm the idle timer; nothing else. The instance stays up, so a quick follow-up message costs nothing | `afterRunStopped` |
| the idle timer fires (no run started since, §5.1) | `idle.then`: `snapshot` takes a snapshot, records it, removes the instance (`snapshotted`); `stop` stops it (`stopped`); `keep` does nothing. Per-session MCP servers are stopped with the instance (§9.2) | a reaper next to `evictIdle` |
| the live state is evicted (`--live-session-ttl`) | nothing: the record is in the store, not in the live state. The two timers are independent | `evictIdle` |
| compaction (`ContinueAs self`) | the instance is **carried over** untouched: same session id, same sandbox. A snapshot is taken at the swap and recorded on the archive (§7) | `continueLocked` |
| tail call to another agent, client continue | the same: carried over, snapshot on the archive. The session owns the sandbox, as it owns its service processes (`helper-call-modes.md` §5.3). The called agent's own `sessionSandbox` is not applied, and a trace says so (decision 6). Its per-session MCP servers are started in the session's instance (§9.2) | `continueLocked` |
| fork at the head | snapshot the source now (if it has an instance; else use its newest snapshot); the fork's record starts `snapshotted` from it, with its own future instance | `forkSessionWithParams` |
| fork of a prefix, fork of an archive | the fork starts from the snapshot recorded at or before that turn (§7); a note in its first turn says which, and that later file changes are not in it | the same |
| helper call, `return` | the child **shares** the caller's sandbox (§5.2) | `serverRunSubagent` |
| helper call, `detached` | by the reference's `sandbox` key: `share` (default), `fork`, `fresh`, `none` (§5.2) | the same |
| pause, `waiting_external` | as any run stop: the timer decides | |
| cancel a run | exec'd processes of that run are killed as today (the process group of the host-side `podman exec`); the instance stays | `cancelRunWith` |
| delete | stop the session's MCP servers, remove the instance and every snapshot of each deleted session; `DeletionPlan` gains their counts, so a dry run shows them | `deleteSession` |
| server shutdown | each running instance is treated as idle with `afterSeconds: 0`, within a bound; what is left is found again at start | `shutdownSessionRunner` |
| server start | reconcile records with `sbList` (§8) | `recoverOnStartup` |

### 5.1 What "idle" means for a sandbox

A sandbox is idle when, for `idle.afterSeconds`:

* no run is active on its owner session, nor on any session sharing it
  (§5.2);
* no background tool call of those sessions is running inside it;
* no `service` process started in it is alive, **or** the agent file says
  they do not count (`idle.ignoreServices`, default false).

A per-session MCP server (§9.2) never counts: it is started by the
runtime, not by the model, and comes back by itself at its next call.

The third line matters with `filesystem` snapshots, which do not keep
processes: a session that started a dev server and went quiet would
otherwise lose it after five minutes. With the default, a live service
holds the sandbox up until the service's own `timeout.idle` stops it.

The delay is `idle.afterSeconds`, or the operator's
`--session-sandbox-idle-seconds` when the agent file does not say (300
when neither does). `afterSeconds: 0` snapshots at every run end. It costs a commit per run and
gives every turn boundary its own snapshot, which makes forks of a prefix
exact (§7).

### 5.2 Helpers: share, fork or fresh

Decision 4. A reference in `extraAgents` gains `sandbox`, next to
`call-modes`:

| value | the child's sandbox | its files and the parent's |
|---|---|---|
| `share` | the parent's instance. The child's record says `sharedFrom: <owner session>` and holds no instance of its own | the same files, at the same time |
| `fork` | a new instance from a snapshot of the parent taken at the call | a copy; nothing flows back by itself |
| `fresh` | a new instance from the child agent's own `sessionSandbox` | unrelated |
| `none` | no sandbox; allowed only when the child's agent has no tool that needs one | n/a |

**`share` is the default in every mode**, and `fork` and `fresh` are
opt-in.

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

Decision 3: **`filesystem` first, as the default; `memory` later, as an
opt-in that falls back**. The core delivery builds `filesystem` only;
`memory` is future work, not planned (§10). The `memory` column below and
§6.2 are kept as the design it would follow.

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

### 6.2 `memory`, future work

Not planned. The core delivery keeps the room for it: `SnapshotKind` has
both values, `sbSnapshot` takes the kind, `sbProbe` reports the kinds a
backend can take, and snapshot rows record their kind. Until it is built,
`snapshot.kind: memory` fails to load naming the key (§3).

Once built, `snapshot.kind: memory` would be honoured when `sbProbe` says
the backend can do it here; otherwise the agent **fails to load** naming
the key, unless it
writes `"kind": ["memory", "filesystem"]`, an ordered list as for
capability backends in `bash-tools-v2.md` §1.5. The open problem is the
host side of `podman exec`: a tool process started through exec has its
pipes held by agents-exe, and a checkpoint either refuses or cuts them. So
with `memory`, `service` processes are started detached inside the
instance by a small supervisor (their output read from files in the
instance), which would be the main work of building it. A `memory`
snapshot is never used for a fork (§5.2) and never moved to another host
(§4.1).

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
Per-session MCP servers are restarted by the runtime at their next call,
so the model has nothing to do; when one was running at the snapshot the
line adds "MCP servers were restarted: what they held in memory is gone".
For a `lost` instance (§8) the line says what was lost: every file change
since that snapshot.

### 6.4 Retention

Decision 12: the defaults below are kept, and every one of them is
configuration (§3 has the keys and flags).

| | default | changed by |
|---|---|---|
| snapshots kept per session | the 3 newest, plus every one an archive, a fork or a `fork` child still points at | `snapshot.keep`, `--session-sandbox-keep` |
| age limit | none | `snapshot.maxAgeSeconds`, `--session-sandbox-snapshot-max-age` |
| running instances on the host | 8 | `--session-sandbox-max-running` |
| disk used by snapshots | reported, not limited | `--session-sandbox-disk-quota-mb` |

Whatever the settings, three rules hold: a snapshot something points at
is never dropped; a session's newest snapshot is never dropped while its
state is `snapshotted` (it is the only copy of the files); a snapshot is
dropped as soon as nothing points at it and it is beyond `keep` or the
age limit. `keep: 0` is therefore valid and means "the newest only while
it is needed". With a disk quota set, a snapshot that would pass it first
drops what the rules allow, then fails as a snapshot failure (§8): the
instance is left as it is.

Committed images share layers, so a chain costs its differences only; a
long chain is squashed when it reaches a backend limit (overlay has one,
to verify). The server reports disk used by snapshots per session
(`GET /v1/sessions/:id/sandbox`) and in total (`runnerStats`), next to
the limits in force.

Snapshots are as sensitive as the session's conversation, and more: they
hold whatever the tools wrote, credentials included. They stay on the
host that took them, are deleted with the session, and are never pushed
anywhere: the only snapshot store built is the local one (§4.1).

## 7. Where the refs live: lineage covers the environment

Two stored things, on SQLite and Postgres, in one migration per database.

**A table `session_sandboxes`**: one row per session that has a record,
`session_id` (the primary key), `record` (the JSON below) and
`updated_at`. The record is kept apart from the session row and its
`SessionMeta` (owner decision, 2026-12-09): the sandbox manager reads and
writes it on its own, with no compare-and-store against the session's
version, and a session without a sandbox has no row at all. Deleting a
session deletes its row; an archive gets a row of its own.


```json
{ "backend": "podman", "state": "snapshotted",
  "spec": { "image": "docker.io/library/debian:13", "...": "..." },
  "instance": null, "host": "thinkpad",
  "snapshot": "snap_7d1e", "sharedFrom": null }
```

`host` is the sandbox host id of §4.1, never a name looked up at read
time.

The spec is copied into the record at creation, so a session keeps the
environment it was created with when the agent file changes (a changed
`image` applies to new sessions; `idle`, `keep` and `maxAgeSeconds` are
read from the current agent file and the operator's current defaults).

**A table `sandbox_snapshots`**: `id`, `session_id` (the owner at the time),
`backend`, `host` (the host that took it), `store` and `location` (which
`SnapshotStore` holds it and where; `local` and the host id for every row
the core delivery writes, §4.1), `kind`, `ref` (the backend's opaque name), `parent` (the
snapshot the instance had been started from), `turn_count` (how many turns
the session had), `reason` (`idle`, `continue`, `fork`, `helper-fork`,
`shutdown`, `manual`), `created_at`, `size_bytes`.

How each lineage link gets its environment:

| link | what points at a snapshot |
|---|---|
| a live session | the `snapshot` of its record, its newest |
| an archive (`continuedFrom`) | its own `session_sandboxes` row: state `snapshotted`, the snapshot taken at the swap, no instance ever. Forking the archive, the undo of a compaction, restores the files of that moment too (closes S4) |
| a fork (`forkedFromSessionId`) | starts `snapshotted` from the snapshot chosen in §5; that snapshot's `parent` chain goes back into the source's history |
| a `share` child | `sharedFrom`, no snapshot of its own |
| a `fork` child | starts from the `helper-fork` snapshot |

`turn_count` is what lets a fork of a prefix pick its snapshot: the newest
one with `turn_count` at most the prefix length. It is exact only when a
snapshot was taken at that boundary, and the fork's first turn says which
turn the files are from.

Clients read the record from `GET /v1/sessions/:id/sandbox` (§10), without
the spec's mounts (host paths); the session JSON does not carry it. `session-print` prints the state and the snapshot
chain with `--with-archives`.

## 8. Failures and restarts

**Fail closed.** A tool that should run in the sandbox never runs on the
host. A start or a restore that fails makes the run fail with
`sandbox_failed` and the backend's message; the next run tries again.

**A snapshot that fails** at idle leaves the instance as it is (never
remove what was not saved), emits `sandbox.failed`, and is retried with a
backoff. The same path serves a snapshot refused by the disk quota, when
one is set. The cap on running instances (`--session-sandbox-max-running
N`, 8 by default) refuses new starts with a clear error when reached;
it does not stop someone else's instance.

**Restart.** A podman container does not die with agents-server.
`recoverOnStartup` lists the backend's instances by label and compares:

| the record says | the backend says | then |
|---|---|---|
| `running` | running | adopted; the idle timer is armed |
| `running` or `stopped` | stopped | state `stopped` (the disk is intact; processes are not) |
| `running` or `stopped` | unknown | `lost`: the next run restores from the newest snapshot and tells the model (§6.3); with no snapshot, it starts from the image and says so. A snapshot the record names and the backend no longer has fails the run (nothing is pulled, nothing else is started): `discard` is the way on |
| nothing (no session) | an instance this store made at least 10 minutes ago | removed, and traced, at start and every 10 minutes. Snapshots with no row are dropped the same way, but only when this store made them and their session has no record here: an image of a session that still has a record is kept (`kept` in the report) |

**Whose a container is.** Host and session ids do not say which server made a
container: until the store id was the database's own, a second server with
another database removed the first one's sandboxes at start as strays. Each
store now has an id (`StoreIdentity`: a row of the database, or of the session
file under `run`, whose `agents-exe-run` label is gone), written as the label
`agents-exe.store`, and notes each name before making it (`sandbox_made`). `SessionSandbox.Ownership.guarded`
wraps every backend the manager uses, and refuses to start, stop, commit or
remove what is not provably the store's: its label is another's, or is the
`default` of earlier versions and no record names it. A sweep removes only what
has the store's label **and** is noted **and** has no record: the note is what
keeps the containers a restored backup does not know. A copy of a database is
told by where it is (path and inode, or cluster and database oid) and gets a
new id. Snapshots are dropped with `podman rmi`, never `-f`, which removes the
containers that use the image. `documentation/session-sandboxes.md`, "Several
servers on one machine", is the user's view.

**Who uses a container.** Servers that share a database and a host id share the
instances, so an idle check or a shutdown asks about the other servers. A run
is known by its lease. A service process or a background call that outlives
its run is known to its own process alone, which notes it in `sandbox_uses`
(owner session, server, until when): in `releaseRun`, before the lease goes, and
at each heartbeat, for the lease's duration on the database's clock. The
servers that died are those whose note expired. No note is written without
coordination (SQLite, `run`).

**Who changes it.** The manager's lock is of one process. Servers on one Postgres
also claim the sandbox (`sandbox_claims`: owner session, a token new each time,
until when), for as long as a step takes; `withSandboxLock` does both. No
transaction stays open meanwhile. SQLite has no claims (`sstClaims`).

- *Idle against a starting run.* The run writes its lease, then looks for a
  claim (`startRun`, `ensureRunning`); the idle step writes its claim, then looks for
  leases and notes. One of the two sees the other. A tool call in a running
  instance only looks, and takes no claim.
- *A holder that dies.* The claim expires and its row stays, which tells the next
  one to compare the record with the backend first (`settle`).
- *A holder that stalls and goes on.* It checks its claim before each step of the
  backend, but may stall between the check and the step. So it stops the
  instance, commits, records the snapshot, and removes with `podman rm` without
  `-f`, which refuses an instance that was started again. The record is written in one
  transaction with the check of the claim and of the record as last read, which
  an earlier version may have changed without a claim.

The turns of a session show a call as running until its next run, also when a
restart cut it off or it ended after its run. `callsMayRun` tells: one that this process
runs does; another one can't without coordination, where this process is the only
one; with coordination it may, unless this process started it, or the session was
taken over from a server that died (`srKnownCalls`). What is known is one start of
the call: its id and its entity, which is new when the call is run again after a
restart. So the process reads the session again before it takes a call for ended,
and finds there whether another server has started it since. `evictIdle` asks the
same.

**Recovering a stuck sandbox** (built after the core delivery). A session
stuck in `failed` or `ready` on its sandbox is recovered by an operator
(`GET`/`POST /v1/sessions/:id/sandbox/recover`, the chat page's panel,
the TUI's `Meta+R`), with an explicit choice: `keep` commits the instance
as a snapshot (`reason: recover`) then starts a new instance from it;
`discard` removes the instance and starts from the newest snapshot of the
record's chain the backend still has (`sbSnapshotExists`), else the image.
The plan, read first, says what each keeps and loses. A recovery holds the
manager's reconcile lock and the sandbox's lock, refuses while a run uses
the sandbox, never drops a snapshot, and keeps its own snapshot and its
parent out of retention; it emits `sandbox.recovered` and tells the model
at its next run (§6.3). `documentation/session-sandboxes.md`, "Recovering a
stuck sandbox", is the user's view.

**Several servers on one Postgres.** A sandbox lives on one host, and
that does not change here (decision 8). The record carries the host id; a
server that takes over a run (`takeOverExpired`) asks `sandboxPlacement`
(§4.1). `Here` runs. `Elsewhere` fails the run with `sandbox_elsewhere`,
naming the host, and the session waits for it: this server cannot use the
instance, and cannot restore it either, since the only snapshot store is
local. Reconciliation at start touches only instances and snapshots whose
host label is this server's, so two servers sharing a store on two hosts never
remove each other's; on one host they share them, and what one is making is
too young to be an orphan for the other. `Movable`, the answer that would let another host restore
from a fetched snapshot, exists in the type and is never returned yet.

**Narrowing and secrets.** Unchanged. Secret parameter values reach a tool
as today, in its environment or arguments, now through `sbExec`; they are
never written into the record or into `podman create`.

## 9. Tools inside the sandbox

The rule: **what runs a process or touches files for the model goes into
the sandbox; what is the runtime itself, or a network call from it, stays
on the host.** The agent file can send a bash tool or an MCP server back
to the host, one entry at a time.

| tool kind | in a session with a sandbox | how |
|---|---|---|
| Bash tools, v1 and v2 `oneshot` and `stream` | inside | the tool's directory is mounted read-only at the same path; `prepareLaunch`'s result is wrapped by `sbExec`. `describe` and `check` still run on the host, at load, as today |
| Bash `service` tools | inside | the same; the handle stays in `globalProcessRegistry` on the host, which holds the exec's pipes. `stopSessionProcesses` is unchanged |
| skill scripts | inside | as bash tools |
| Developer Toolbox files, search, directory | inside | a small file interface, below |
| Developer Toolbox build command | inside | `sbExec` |
| Lua tools | the interpreter on the host; its `fs` module through the same file interface | the Lua `fs` module is moved onto `ToolFs` in the core delivery (§10) |
| MCP servers | inside, one server per session; or on the host, one per agent tree as today, when the entry says `"runs": "host"` | §9.2 |
| System Toolbox, SQLite, OpenAPI, PostgREST, declared tools, helper calls | on the host | unchanged |

A bash toolbox entry may say `"runs": "host"` for a tool that must stay
outside (one that talks to a host service, or reads an `envdir`-provisioned
credential the sandbox should not see as a file). An MCP server entry has
the same key with the same two values (§9.2). The default for a session
with a sandbox is `sandbox`. The tool list a model sees does not change
either way. Skills have no such key: their scripts run inside (built in
projectz feature 305de2a0; they ran on the host before). What is mounted for
them is the whole skill directory, read-only.

**Tool `runtime` fields inside.** `envdir` and `environment` are read on
the host and passed through `podman exec --env`. `rundir` is created
inside. `timeout` and `cancel` apply to the host-side exec, which forwards
signals. `run_as` becomes `podman exec --user`. `runtime.sandbox` is
enforced inside the instance, by bwrap (§9.1).

### 9.1 `runtime.sandbox` inside a session sandbox: bwrap in the container

Decision 7. A tool that declares `runtime.sandbox` and runs in a session
sandbox keeps its confinement: **bwrap runs inside the instance**, around
the tool, and the image has to provide it. The tool is not refused at
load, and it is never run unconfined.

* **Order of the wrappers.** `prepareLaunch` already builds the `Launch`
  with bwrap around the tool. `sbExec` goes around that, so what the host
  runs is `podman exec ... bwrap ... tool`. The session sandbox bounds
  what the whole session can reach; `runtime.sandbox` narrows one tool
  inside it, as it does on the host today.
* **Paths** in `sandbox.fs.read` and `sandbox.fs.write` are paths inside
  the instance. `net: none` and `tmp: private` are bwrap's
  `--unshare-net` and a private `/tmp`, inside.
* **The mechanism is bwrap only.** Landlock is applied by agents-exe
  acting as its own helper (`System.Agents.Tools.Landlock`), and the
  binary is not in the image. The owner accepted this limit (§11).
  Bind-mounting the static agents-exe binary into the instance is a
  possible later way to lift it; it is not decided. So for a tool that
  runs in an instance,
  `--sandbox auto` means bwrap, and `--sandbox landlock` makes an agent
  with such a tool fail to load, naming the tool and the flag. A tool
  marked `"runs": "host"` follows the operator's flag as today.
* **The image must have `bwrap`.** `check --probe` says whether each
  agent's image does. At run time `ensureRunning` checks once per
  instance, when an agent of the session has such a tool: a missing or
  unusable `bwrap` fails the run with `sandbox_failed` and a message
  naming `bwrap` and the image (§8, fail closed).
* **To verify in the core delivery:** that bwrap can create its namespaces
  inside a rootless podman container on the development machine (nested
  user namespaces, the default seccomp profile, the masked paths under
  `/proc`), and which `podman create` options it takes when it cannot by
  default. Those options are added only for sessions that have such a
  tool, and `check --probe` prints them, since they loosen the container
  for the sake of the inner confinement. If no rootless setting works,
  the tool fails to load as first recommended and the owner is told: the
  decision is not replaced by a silent weakening.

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
later optimisation if exec cost shows (decision 10).

**Context.** `AGENT_SESSION_ID` and the other session variables are passed
as today. Two are added: `AGENT_SANDBOX=1` and `AGENT_SANDBOX_WORKDIR`.

### 9.2 MCP servers: on the host or per session

Decision 13: an MCP server can run **on the host** (one process per agent
tree, today's behaviour) or **per session, inside the sandbox**, and the
agent file switches between the two. Both ship in the core delivery
(§10), which builds per-session servers first and the switch back to the
host after them. This closes S6.

**The switch** is `runs` on the server's entry, the key bash toolbox
entries have:

```json
{ "tag": "McpSimpleBinary",
  "contents": { "name": "filesystem",
                "executable": "/usr/bin/mcp-filesystem",
                "args": ["/work"],
                "runs": "sandbox" } }
```

| `runs` | the server | default when |
|---|---|---|
| `sandbox` | one process per session, started inside the session's instance | the agent has a `sessionSandbox` |
| `host` | one process per agent tree, started at load on the host | the agent has none (and then `sandbox` is a `LoadingError`) |

**A per-session server:**

* **`executable` is a path inside the instance.** The image provides it,
  or a read-only mount brings it. `check --probe` reports a missing one.
* **It is started through `sbExec`**, with stdin and stdout as the
  JSON-RPC channel, so the MCP client code is the one used today and only
  the command changes. `env` values go through `podman exec --env`, as
  for tools; they are resolved at load as today.
* **It starts at the first call to one of its tools** in that session,
  after `ensureRunning`, not with the instance: a session that never
  calls it never pays for it. With `start: first-call`, such a call is
  one that needs the sandbox.
* **It is owned by the session**, in `globalProcessRegistry` like a
  `service` process: stopped at delete, at the idle step and at
  shutdown, and never counted for idleness (§5.1). After a stop, a
  restore or a server restart, the next call starts it again and the
  restore line says its memory is gone (§6.3). With `memory` snapshots
  (future work, §6.2) it would run under the in-instance supervisor and
  survive.
* **Sharing follows the sandbox.** Each session has its own server
  processes, also when it shares an instance (§5.2): a `share` child's
  servers run in the owner's instance, owned by the child. A session that
  reaches another agent by a tail call starts that agent's servers in the
  instance it already has.
* **A failure is a tool error, then a restart.** A server that exits or
  does not answer `initialize` fails the call with the server's name and
  its stderr tail; the next call starts it again.

**The tool list** is the one part that does not fit "per session": the
runtime registers an agent's tools at load, before any session exists.
For a `sandbox` server the list is taken at load from a **probe
instance**: an instance of the agent's image with the agent's mounts and
no session, in which the server is started, asked `tools/list`, and
which is then removed. The result is cached by image digest and server
entry. So loading such an agent needs the backend and the image, which
`--session-sandbox` and the refusals of §3 already require. A session's
own server is trusted for calls only: a call to a tool it does not know
is a tool error, and its list is not read again. To verify in the core
delivery:
that the probe costs little enough at load (one create, one exec, one
remove per distinct image and server); if not, the list is taken at the
first session and cached, and load reads the cache.

`--isolate-tools`, which also claims MCP calls, is already refused
together with `--session-sandbox` (§3).

## 10. Events, API, clients, and the build plan

**Events**, on the session's feed and the owner-wide one, each with the
sandbox host id (§4.1):
`sandbox.started {session_id, backend, host, from}` (`image`, a snapshot id, or
`stopped`), `sandbox.snapshotted {snapshot, kind, reason, size_bytes,
seconds}`, `sandbox.stopped`, `sandbox.removed`, `sandbox.failed {step,
detail}`. `session.created` and `session.updated` carry the record with
the meta.

**API**: `GET /v1/sessions/:id/sandbox` (the record with its host, its
snapshots, disk use, the retention and limits in force, its per-session
MCP servers and whether each is running), `POST /v1/sessions/:id/sandbox/snapshot` (`reason: manual`),
`POST /v1/sessions/:id/sandbox/stop` (idle now). `POST /v1/sessions` and
fork accept nothing new: the spec comes from the agent.

*Built after the core delivery* (#697): `GET
/v1/sessions/:id/sandbox/files?path=` lists a directory of the running
instance and `GET /v1/sessions/:id/sandbox/file?path=[&download=1]` serves
one file, both read with an exec inside (never from the host, never starting
it: `409 sandbox_not_running`), a file past `--session-sandbox-file-max-mb`
refused with `413`. The chat page's `files` button uses them.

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

### Build plan: one core delivery

The owner decided on 2026-12-09 to merge the first two deliveries of the
earlier plan (a podman sandbox that follows the session; snapshots and
lineage) into **one core delivery**, and to drop the other two (memory
snapshots, a VM backend) to future work (decision 14). As for helper call
modes, the delivery comes with its documentation
(`documentation/agents-server.md`, `documentation/binary-tool.md`,
CHANGELOG) and tests.

**Core delivery: a podman sandbox that follows the session, with
snapshots and lineage.** Closes S1 to S6.

The items below are in build order. The first group works without
snapshots (idle is `stop`, and a stopped container keeps its disk); the
second group adds them and makes `idle.then: snapshot` the default. The
feature is delivered when both are in.

Ships, first:

* the verification this spec owes: commit and exec timings, what a
  rootless podman can and cannot do here, layer limits, bwrap inside a
  rootless container (§9.1), the cost of the MCP probe instance (§9.2);
  §6 and §9 updated with the findings;
* `SandboxBackend` and the podman backend (create, start, stop, remove,
  status, list, exec); `--session-sandbox`, `--session-sandbox-images`;
* the several-hosts shapes of §4.1 with their single implementation:
  `SandboxHostId` and `--session-sandbox-host-id`, `SandboxHosts`,
  `sandboxPlacement` (`Here`, `Elsewhere`), host ids in refs, labels,
  the record and events, `sandbox_elsewhere`;
* the limits that need no snapshot: `--session-sandbox-idle-seconds`,
  `--session-sandbox-max-running` (default 8);
* `sessionSandbox` in the agent file, the load-time refusals (among them
  `snapshot.kind: memory`, §6.2), `check --probe`;
* `runtime.sandbox` by bwrap inside the instance (§9.1): the wrapper
  order, the `bwrap` check at `ensureRunning`, the refusal of `--sandbox
  landlock` for tools that run inside;
* per-session MCP servers (§9.2): `"runs": "sandbox"` as the default for
  an agent with a sandbox, the probe instance for the tool list, start at
  first call through `sbExec`, ownership and stop;
* the `session_sandboxes` table and record; the lifecycle rows of §5 that need no
  snapshot: create, `ensureRunning`, the idle timer with `stop` and
  `keep`, cancel, delete with the `DeletionPlan` counts, shutdown,
  reconciliation at start;
* helpers `share`, tail calls and compaction carrying the instance over;
* tools inside: bash `oneshot`, `stream`, `service`, skill scripts, the
  build command, `ToolFs` with `hostFs` and `sandboxFs`, `"runs": "host"`;
* events, `GET .../sandbox`, `POST .../sandbox/stop`, the state badge in
  the TUI and the web UI, the line telling the model about a stopped or
  lost instance.

Ships, then:

* `sbSnapshot` and `sbDropSnapshot` for `filesystem`, the
  `sandbox_snapshots` table with its `host`, `store`, `location` and
  `kind` columns, `SnapshotStore` with `localSnapshots` (§4.1),
  `idle.then: snapshot` as the default, restore, squashing, disk
  accounting;
* configurable retention (§6.4): `snapshot.keep` and
  `snapshot.maxAgeSeconds`, `--session-sandbox-keep`,
  `--session-sandbox-snapshot-max-age`, `--session-sandbox-disk-quota-mb`,
  the limits in force in `GET .../sandbox` and `runnerStats`;
* the MCP switch (§9.2): `"runs": "host"` for an agent with a sandbox,
  next to its per-session servers;
* the snapshot at a continue recorded on the archive; fork at the head, of
  a prefix and of an archive; `fork` and `fresh` helpers;
* the restore line (§6.3) and final service handles; `lost` restoring from
  a snapshot, or from the image when there is none;
* `POST .../sandbox/snapshot`, the `sandbox` capability, snapshots in the
  archive views, `session-print`;
* the Lua `fs` module on `ToolFs`;
* `agents-exe run`: a sandbox for the root session, stopped or
  snapshotted at exit, its record in the session file.

Tested by:

* unit tests: the spec parser, the state machine over every row of §5 and
  §8 with a fake backend, with and without snapshots, `ToolFs` laws run
  against `hostFs` and a fake, `sandboxPlacement` with two host ids, the
  operator defaults against agent-file values, the cap of 8 refusing a
  ninth start;
* runner tests with a scripted LLM and the fake backend, on SQLite and
  Postgres: create, run, idle stop, restart, message again; a `return` and
  a `detached` child sharing; a compaction and a tail call keeping the
  instance; delete; reconciliation of each row, leaving another host's
  instances alone; a run taken over by a server with another host id
  failing with `sandbox_elsewhere`; fail closed when the backend refuses,
  and when `bwrap` is missing for a tool that needs it; two sessions of
  one agent each getting their own MCP server, restarted after an idle
  stop; one agent with a `host` and a `sandbox` MCP server, the first
  shared by two sessions and the second not;
* runner tests for each lineage row of §7: a fork of an archive gets the
  files of the swap; a prefix fork picks by `turn_count`; a `fork`
  child's writes do not reach the parent;
* retention never dropping a snapshot something points at, under each
  setting of `keep`, the age limit and the quota;
* both migrations on a database from before;
* tests against real podman, skipped with a message where podman is
  missing: a bash tool and each file capability inside a container, a
  service process surviving two runs, a file written in one run read in
  the next after a stop, a tool with `runtime.sandbox` denied a path and
  the network by bwrap inside the container, an MCP server started in
  the container and called over `podman exec`; snapshot, remove, restore,
  and three forks from one snapshot;
* end-to-end runs against the local test agent (`localdev-agents/`), one
  of them where a session installs a package, idles past the timer, and
  uses it after the restore.

The core delivery lands as a single PR; stacked commits inside it are
allowed. The owner decided this to avoid past mistakes with too granular
work. It is one delivery: one feature, one brief, and the reminder below
fires once, at the end.

**Future work, not planned.** Nothing below is filed or scheduled. Each
would be specified when the owner asks for it. The core delivery keeps
the interfaces that leave room for them.

* **Memory snapshots.** `snapshot.kind: memory` on podman with CRIU: the
  probe, the ordered fallback, the in-instance supervisor for service
  processes, the restore line saying processes were kept, per-session MCP
  servers under the supervisor (§6.2). Only if the owner wants running
  processes to survive idle (decision 3) and accepts what it needs (root
  or the capability). Room kept: `SnapshotKind`, the kind argument of
  `sbSnapshot`, `sbProbe`, the `kind` column of `sandbox_snapshots`.
* **A VM backend.** A second `SandboxBackend`, chosen by
  `--session-sandbox`, with the hypervisor the owner picks (decision 2:
  none yet). The lifecycle, the records and the tools would not change;
  the work is the backend, its exec channel and its snapshot kinds. bwrap
  inside (§9.1) and per-session MCP servers (§9.2) go through `sbExec`
  and need nothing new. Room kept: the `SandboxBackend` interface (§4),
  with nothing above it knowing what an image is.
* **Sandboxes on several hosts** (decision 8). Room kept: the shapes of
  §4.1.
* **Landlock inside the instance.** Unsupported, which the owner accepted
  (§9.1, §11). Bind-mounting the static agents-exe binary into the
  instance is a possible way to lift it; it is not decided.

**The owner's reminder.** The owner asked to be reminded, once this is
implemented, to follow up in the conversation thread where it was
requested. The core delivery's feature carries that sentence, with the
thread's link, in its brief. Its implementer opens a developer escalation
to the owner when the delivery's PR merges, with `projectz escalate`,
saying that session sandboxes are implemented and giving the link. It is
the last step of the core delivery. It is a reminder, so it blocks no
other feature: its target is the delivery feature itself, which is
already done.

## 11. Decisions

The first version of this spec asked the owner 14 questions, each with a
recommendation. The owner answered all of them on 2026-12-09 (recorded on
projectz feature fbea7ad2), and decided three follow-up points later the
same day. Nothing is left open. Nine recommendations were accepted as
written and five were changed; the changed ones are 7, 8, 12, 13 and 14.

| | question | decision | |
|---|---|---|---|
| 1 | Podman only, or an interface for podman and VMs? | The interface now, podman as its only backend (§4). A VM backend is future work, not planned (§10). | as recommended |
| 2 | Which VM, if any? | None chosen yet. It depends on what the VM is for: `podman --runtime krun` for stronger isolation with the same workflow, QEMU or Firecracker with a guest agent for full machine state. | as recommended |
| 3 | Idle snapshot: memory or filesystem? | `filesystem` by default; `memory` as an opt-in later (§6.1). It is future work, not planned (§10). | as recommended |
| 4 | A helper's sandbox: shared, forked or fresh? | `share` by default for `return` and `detached`; `fork` and `fresh` opt-in on the reference; a tail call keeps the session's sandbox (§5.2). | as recommended |
| 5 | When does it start, and when is it idle? | At the first run (`start: first-run`); idle 300 seconds after the last run stops, then snapshot and remove (§5). | as recommended |
| 6 | A tail call into an agent with a different `sessionSandbox`. | The session's sandbox is kept, the called agent's declaration is ignored, and a trace says so (§5). | as recommended |
| 7 | A tool with `runtime.sandbox` in a session sandbox. | **bwrap runs inside the container; the image must provide it** (§9.1). | **changed**: the recommendation was to refuse such a tool at load |
| 8 | Sessions on several hosts. | Still out of scope, and **the interfaces needed for it are prepared now** (§4.1): host ids, backends by host, one placement function, a snapshot store. | **changed**: the recommendation was out of scope with nothing prepared |
| 9 | The name. | `sessionSandbox` and `--session-sandbox` (§3). | as recommended |
| 10 | File tools: exec per operation, or a worker in the instance? | Exec per operation behind `ToolFs`; the worker later if it is too slow (§9). | as recommended |
| 11 | Do service processes hold a sandbox up? | Yes; `idle.ignoreServices` turns it off (§5.1). | as recommended |
| 12 | Retention and limits. | The recommended defaults (3 snapshots per session plus those pointed at, no time limit, a cap on running instances that **defaults to 8**, no disk quota beyond the report), **each of them configurable** (§3, §6.4). | **changed**: the defaults were recommended as fixed |
| 13 | MCP servers. | **Switchable between the host and per-session, inside the sandbox; per-session servers are built first**, and both ship in the core delivery (§9.2). | **changed**: the recommendation was the host only |
| 14 | Build order. | **One core delivery** (§10) that merges the first two deliveries of the recommended plan. Memory snapshots and a VM backend are dropped to future work, not planned; their interfaces stay. | **changed**: the recommendation, first accepted, was four deliveries, the last two optional |

Three points where this spec had read a decision more precisely than it
was stated were put to the owner, who decided them on 2026-12-09:

* **Decision 7, Landlock: decided, unsupported.** Landlock inside the
  instance is not provided, because it needs the agents-exe binary there;
  an operator who set `--sandbox landlock` gets a load error for the
  tools concerned (§9.1). The owner accepted this. Bind-mounting the
  static agents-exe binary into the instance was mentioned as a possible
  later way to lift it; it is not decided. If the core delivery finds
  that bwrap cannot run in a rootless container here under any setting,
  the fallback is the refusal first recommended, and the owner is asked
  again.
* **Decision 12, the cap on running instances: decided, 8 by default.**
  `--session-sandbox-max-running` changes it (§3, §6.4, §8).
* **Decision 13, per-session first: decided with decision 14.** It was
  read as a build order across two deliveries. With one core delivery,
  both values of `runs` ship together, per-session servers being built
  first inside it (§9.2, §10). Agents without a `sessionSandbox` keep
  their host servers throughout.

## Related docs

`todos/helper-call-modes.md` (relations, archives, continue, detached
helpers), `todos/bash-tools-v2.md` (`runtime`, `runtime.sandbox`, service
processes owned by a session, ordered backends), `todos/session-mailbox.md`
(mail, which the restore line uses), `todos/durable-workflows.md`
(`Session.Isolation`, the per-call runners), `todos/os-as-standalone-server.md`
(the runner protocol), `documentation/agents-server.md`,
`documentation/binary-tool.md`.
