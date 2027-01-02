# Adding New Executable-Program Tools

Executable-program tools (also called "bash tools") are external programs that `agents-exe` can invoke as part of agent execution. These tools extend agent capabilities by performing side effects like reading files, installing packages, probing the network, or interacting with external APIs.

## Tool Protocol Overview

Bash tools must adhere to a simple protocol with two commands:

### 1. The `describe` Command

When called with a single `describe` argument (no other parameters), the tool must return a JSON description of its interface:

```bash
$ ./my-tool describe
{
  "slug": "my_tool",
  "description": "What this tool does",
  "args": [
    {
      "name": "arg_name",
      "description": "Argument description",
      "type": "string",
      "backing_type": "string",
      "arity": "single",
      "mode": "dashdashspace"
    }
  ],
  "empty-result": { "tag": "AddMessage", "contents": "No results found" }
}
```

### 2. The `run` Command

When called with `run` followed by arguments, the tool executes its function and **must** write output to stdout:

```bash
$ ./my-tool run --arg-name value
Tool output here
```

## JSON Description Format

### Top-Level Fields

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `slug` | String | Yes | Unique identifier for the tool (no spaces) |
| `description` | String | Yes | Human-readable description for the LLM |
| `args` | Array | Yes | List of argument definitions |
| `empty-result` | Object | No | Behavior when tool returns empty output |
| `commands` | Array | No | Subcommands, each its own tool (see [Subcommands](#subcommands)) |
| `protocol` | Number | No | `1` (default) or `2` (see [Protocol v2](#protocol-v2-framed-output)) |
| `process` | Object | No | Protocol 2 only: how output is cut into events (see [Protocol v2](#protocol-v2-framed-output)) |
| `runtime` | Object | No | Protocol 2 only: how the tool is run: user, sandbox, envdir, rundir, timeouts (see [Runtime](#protocol-v2-runtime)) |

### Argument Definition

Each argument in the `args` array has the following fields:

| Field | Type | Required | Description |
|-------|------|----------|-------------|
| `name` | String | Yes | Argument name (used in JSON input) |
| `description` | String | Yes | Description for the LLM |
| `type` | String | Yes | Semantic type (e.g., "string", "number"); in the schema the model gets for a skill's script |
| `backing_type` | String | Yes | Implementation type (e.g., "string"); in the schema the model gets for a bash tool |
| `arity` | String | Yes | "single" or "optional" |
| `mode` | String | Yes | How to pass the argument (see below) |

### Argument Modes

The `mode` field determines how arguments are passed to the script:

| Mode | Behavior | Example |
|------|----------|---------|
| `positional` | Added as consecutive arguments | `script run value` |
| `dashdashspace` | Added as `--name value` (two args) | `script run --name value` |
| `dashdashequal` | Added as `--name=value` (one arg) | `script run --name=value` |
| `env` | Set as an environment variable: the name in upper case, `-` turned into `_` | `NAME=value script run` |
| `stdin` | Concatenated to stdin with blank separators | `echo "value" \| script run` |

### When Names Collide

An `env`-mode argument **replaces** a variable of the same name that
`agents-exe` was started with, in every kind of tool: bash tools (with or
without `runtime`, `oneshot`, `stream` and `service`, on the host and in a
session sandbox) and skills' scripts. The script gets one entry per name, so
what it reads does not depend on the language it is written in. An optional
argument that the call leaves out leaves the inherited variable as it is. Of
two arguments that make the same name (`my-arg` and `my_arg`), the last one
declared wins.

So don't name an `env` argument `path`, `home` or `lang` unless you mean to
replace that variable: with `path`, the value takes the place of `PATH`, and a
script that starts with `#!/usr/bin/env bash` no longer finds `bash`. Name it
`file-path`, or use another mode.

### Argument Values

A script receives text. In every mode, for bash tools and for the scripts of
skills, and whatever `type` and `backing_type` say:

| JSON value in the call | The script gets |
|------------------------|-----------------|
| `"a b"`, `"3.0"` | the string as it is: `a b`, `3.0` |
| `3`, `3.0`, `1e3` | `3`, `3`, `1000` |
| `1.5`, `0.00001` | `1.5`, `0.00001` |
| `true`, `false` | `true`, `false` |
| `null` | nothing, as when the argument is absent |
| an array or an object | the call is refused, the script does not run |

So an argument may be declared `number`, `integer` or `boolean`; the value is
not checked against that type, which is the script's job. A number beyond the
range of a double (exponent past 400) keeps its exponent, such as `1.0e500`. The
refusal names the argument:

```
invalid arguments: argument 'weight_kg': expected a string, a number or a boolean (declared type: number), but got an array
```

To take a list or an object, declare a `string` and say in its description
that it holds JSON text.

## Subcommands

A program that does several things through subcommands, each with its own
arguments, lists them in `commands`. It is then exposed as one tool per
subcommand, named `bash_<slug>_<name>`, whose arguments are the top-level
`args` (shared by every subcommand) followed by the subcommand's own:

```json
{
  "slug": "kv",
  "description": "a key-value store",
  "args": [ { "name": "store", "description": "store name", "type": "string",
              "backing_type": "string", "arity": "single", "mode": "dashdashspace" } ],
  "commands": [
    { "name": "get", "description": "reads a key",
      "args": [ { "name": "key", "description": "the key", "type": "string",
                  "backing_type": "string", "arity": "single", "mode": "dashdashspace" } ] },
    { "name": "set", "description": "writes a key",
      "args": [ { "name": "key", "description": "the key", "type": "string",
                  "backing_type": "string", "arity": "single", "mode": "dashdashspace" },
                { "name": "value", "description": "the value", "type": "string",
                  "backing_type": "string", "arity": "single", "mode": "positional" } ],
      "empty-result": { "tag": "AddMessage", "contents": "done" } }
  ]
}
```

`run` receives the subcommand name first, then the arguments:

```bash
$ ./kv run set --store s1 --key k v
```

Each command has `name` (ASCII letters, digits, `_`, `-`; unique),
`description`, and optionally `args`, `empty-result` and `output-media-type`
(overriding the top-level ones). A subcommand may not redeclare a shared
argument. A description that breaks these rules fails to load. Use
`agents-exe check-tool-call --tool ./kv --command set` to validate a payload
against one subcommand. The design notes are in
`todos/bash-tools-subcommands.md`.

## Protocol v2: framed output

A tool that adds `"protocol": 2` to its `describe` output is a v2 tool. The
full design is `todos/bash-tools-v2.md`; what is implemented today is its
first slice: `oneshot` tools (run to completion, as v1) whose standard
output is cut into **events** that the runtime validates and renders.

```json
{
  "protocol": 2,
  "slug": "scan",
  "description": "Scans files and reports findings",
  "args": [],
  "process": {
    "mode": "oneshot",
    "output": {
      "framing": "jsonl",
      "event": { "type": "object",
                 "properties": { "file": {"type": "string"}, "level": {"enum": ["info", "error"]} },
                 "required": ["file"] }
    }
  }
}
```

| `process` field | Values | Meaning |
|---|---|---|
| `mode` | `oneshot` (default), `stream`, `service` | `stream`: see [Protocol v2: stream](#protocol-v2-stream); `service`: see [Protocol v2: service](#protocol-v2-service) |
| `output.framing` | `jsonl` (default), `lines`, `chunks` | One JSON value per line, one text line per event, or the raw output |
| `output.event` | a JSON Schema | The shape of one event under `jsonl` |
| `ready` | `{"kind": "exit"}`; for a `stream` also `{"kind": "line", "match": REGEX}` and `{"kind": "immediate"}` | When the tool counts as started; only `exit` applies to a `oneshot` |

What the model receives as the tool result:

* `jsonl`: a JSON array of the events, one per non-empty line. A line that
  is not JSON, or does not match `output.event`, is kept as
  `{"invalid": {"raw": "<the line>", "error": "<why>"}}`, never dropped.
* `lines`: the non-empty lines, joined by newlines.
* `chunks`: the output unchanged (the only framing allowed with
  `output-media-type`).

An empty output still gets the `empty-result` message. While the tool runs,
each event is also reported as progress, as it arrives:
`{"stream": "stdout", "event": <event>, "events": <count>}`.

The event schema supports a practical subset of JSON Schema: `type`
(including `integer` and lists of types), `enum`, `const`, `properties`,
`required`, `additionalProperties`, `items`, `minItems`/`maxItems`,
`minLength`/`maxLength`, `minimum`/`maximum`, `allOf`, `anyOf`, `oneOf`,
`not`, and boolean schemas. Other keywords are ignored.

A v1 tool ignores every v2 field, so `process` without `"protocol": 2`
changes nothing. Declarations that only apply to a `service`
(`process.input`, `process.digest`) make any other tool fail to load rather
than be ignored. `commands` works in v2 too: every subcommand shares the
`process` and `runtime` declarations.

### Protocol v2: stream

A `stream` tool runs for as long as it has something to report: a log
follower, a long build, a watcher that exits when its condition is met. Its
standard output is cut into events with the same framing and validation as
a `oneshot`, but the whole output is never kept:

* each event is reported as progress as it arrives
  (`{"stream": "stdout", "event": <event>, "events": <count>}`), which is
  what `get-tool-call-status` shows while the call runs;
* the call completes when the tool exits, and the result is its **latest
  events**: under `jsonl`, `{"events": [...], "elided": <n>}`; under `lines`
  the lines, and under `chunks` the chunks, preceded by
  `[<n> earlier lines elided]` when some were dropped. The agent's
  `streamResultEvents` (default 200) says how many are kept;
* under `chunks` each read of standard output is an event;
* a tool that exits with a failure fails the call, and the error carries the
  tail of its standard error and the result so far;
* no events and an `empty-result` message: the message is the result.

```json
{
  "protocol": 2,
  "slug": "follow_build",
  "description": "Follows a build until it ends, reporting each step",
  "args": [],
  "process": {
    "mode": "stream",
    "output": { "framing": "jsonl", "event": { "type": "object", "required": ["step"] } },
    "ready": { "kind": "line", "match": "\"step\": *\"started\"" }
  },
  "runtime": { "timeout": { "start": 30, "stop": 5 } }
}
```

`runtime.timeout.start` bounds reaching `ready`, not the whole run: under
`{"kind": "line"}`, the first line of standard output matching the POSIX
extended regular expression `match` (that line is still an event); under
`{"kind": "exit"}`, the whole run. A `stream` tool declaring
`timeout.start` without one of those fails to load, as does a `line` ready
under `chunks` framing and `output-media-type`. Once ready, the tool runs
until it exits or the call is cancelled (`cancel-tool-call`, or the agent's
`asyncCallTimeoutSeconds`), then gets its `cancel` signal and, after
`timeout.stop`, `SIGKILL`.

A stream is best run as an asynchronous call, so the model gets the
`running` placeholder, can follow the events with `get-tool-call-status`,
and gets the result when the tool exits. The tool can ask for that itself
with `process.background`:

```json
"process": { "mode": "stream", "background": true }
```

`true` runs each call as `RunAsync`, detached per the agent's
`asyncYieldStrategy`; `{"attachSeconds": n}` runs it as `RunAsync` with
that many seconds to finish before it is detached (`0` detaches at once);
`false`, or no field, declares nothing. A `oneshot` tool may declare it
too (a long build, say). It only takes effect under an asynchronous
`executionMode`, like any `RunAsync`.

The agent still decides. A call's disposition is, first match wins:

1. the agent's `toolCallPolicyConfig.rules` entry naming the tool;
2. the tool's `process.background`;
3. the agent's `toolCallPolicyConfig.default` (without a
   `toolCallPolicyConfig`, the agent's built-in default, `runSync`).

So an agent overrides a tool's declaration by naming the tool in a rule
(e.g. `{"tool": "bash_follow_build", "disposition": {"tag": "runSync"}}`),
while its `default` only covers tools that declare nothing. The
`wrappers` decorate whichever disposition was picked. The declaration is
read when the agent is built, with the tool list. Under a synchronous
disposition the call simply waits for the exit, as any call does. Standard input gets the `stdin`-mode arguments and is
closed, as for a `oneshot`: talking to a running tool is the `service` mode.

### Protocol v2: service

A `service` tool starts a process that outlives the call: a log watcher, a
REPL, a small server. Starting it is an ordinary call with the declared
`args`; it completes when the process is **ready**, and its result is a
**process handle**:

```json
{"process": "p-1a2b3c4d", "tool": "bash_log_watcher", "status": "running", "since": "...",
 "ready_event": {"line": "watching /var/log/syslog"}}
```

`ready_event` is the output event that made the process ready, such as the
address a server listens on. Only a service whose `ready` is a `line` has it
(see `ready` below).

Each start is a new process with its own handle; starting the same tool on
two files gives two handles. A process belongs to the session that started
it: other sessions neither see nor reach it.

```json
{
  "protocol": 2,
  "slug": "log_watcher",
  "description": "Follows a log file and reports matching lines. A service: send it {op: pattern|pause|resume}.",
  "args": [ { "name": "path", "type": "string", "backing_type": "string",
              "arity": "single", "mode": "dashdashspace", "description": "the file to follow" } ],
  "process": {
    "mode": "service",
    "output": { "framing": "jsonl", "event": { "type": "object", "required": ["line"] } },
    "input":  { "framing": "jsonl", "event": { "type": "object",
                "properties": { "op": {"enum": ["pattern", "pause", "resume"]}, "value": {"type": "string"} },
                "required": ["op"] } },
    "ready": { "kind": "line", "match": "watching" },
    "digest": { "per": "round" }
  },
  "runtime": { "timeout": { "start": 10, "stop": 5, "idle": 3600 }, "on_exit": "report",
               "cancel": { "send": { "op": "quit" } } }
}
```

* `ready`: `{"kind": "line", "match": REGEX}` or `{"kind": "immediate"}`
  (the default); `exit` does not apply. The line that matched is an event,
  and the start's result has it as `ready_event`, as `processes tail` shows
  it: the text, the JSON value under `jsonl`, or
  `{"invalid": {"raw", "error"}}`. So it is **not mailed**; every event
  before and after it is. A script that starts the service gets it in the
  result too, and has to pass it on if the model is to know. After a restart
  (`on_exit`) no call is waiting, so that ready line is mailed. An
  `immediate` ready has no `ready_event`, nor has a blank line that matches.
  A very long one is cut in the middle in the model's request, like any tool
  result (`toolResultMaxBytes`); the handle stays readable.
  `runtime.timeout.start` bounds reaching a `line` ready (a service with
  `timeout.start` and no `line` ready fails to load). A process that exits,
  or times out, before it is ready fails the call, with the tail of its
  standard error, and leaves no handle.
* **Output** is cut into events as for a `stream`, and kept in a bounded
  ring (the agent's `streamResultEvents`, default 200) with the tail of
  standard error. Events reach the session as **mail** from
  `process:<handle>`, a JSON digest
  `{"process", "tool", "events": [...], "elided": n}`, folded as
  `process.digest` declares: `{"per": "events", "n": N}` every N events,
  `{"per": "seconds", "n": N}` every N seconds, `{"per": "round"}` (the
  default) once the output has been quiet for a second. Without a
  mail router (no mailbox in this front-end) the events are only in the
  ring. When the model reads the mail is said
  [below](#when-the-model-reads-a-services-mail).
* **Input**: with `process.input`, standard input stays open (after the
  `stdin`-mode arguments) and the tool gets a typed companion,
  `<tool>_send` (`bash_log_watcher_send`), present from load. Its arguments
  are `process` (the handle) and `event`, whose schema is `input.event`
  verbatim. The event is checked against the schema and written as one JSON
  line (`jsonl`) or as the string (`lines`). The answer is the events the
  process produced within about two seconds (returned once it is quiet for
  0.3s; those events are not mailed again), or `{"status": "accepted"}`.
  Without `process.input`, standard input is closed and there is no
  companion.
* **`processes`**: an agent with at least one service tool also gets one
  shared tool, `processes`, whatever the number of families:

  | `command` | Arguments | Answer |
  |---|---|---|
  | `list` | | every process of this session: handle, tool, status, `since`, `age_seconds` |
  | `status` | `process` | the handle, `events`, `sent`, `restarts`, `last_events`, `last_stderr`, the accepted `input` schema, the declared `runtime` |
  | `tail` | `process`, `n` (default 20) | the latest `n` events, oldest first, and how many earlier ones are `elided` |
  | `stop` | `process`, `force` | the declared `cancel` (a signal, or the `send` event written to stdin), `SIGKILL` after `timeout.stop` (default 2s); `force` kills at once. Answers the final handle |

* **Status**: `starting`, `running`, `stopping`, `exited` (with `code`,
  negative for a signal), `failed` (with `reason`), `restarting` (with
  `restarts`). A finished process stays listed until its session is deleted.
* **`runtime.on_exit`**: `report` (default) and `fail`: the exit is final
  and mailed (`{"process", "exit", "status": "exited", "code"}`); `restart`:
  the process is started again with the same arguments after 1, 2, 4...
  seconds (at most 30), each restart mailed, at most 5 times, then
  `failed`. A process that exits before it was first ready is never
  restarted: its start fails.
* **`runtime.timeout.idle`**: a process with no output event and no input
  event for that many seconds is stopped (its declared `cancel`), and the
  exit mail says `"stopped": "idle for ...s"`.
* Deleting a session stops its processes with their declared `cancel`.
  Processes are not durable (D3): they are lost with agents-exe, and a
  handle from before a restart is answered as unknown. Their mail is durable
  on a server: what was sent before the restart is read after it.

#### When the model reads a service's mail

* **During a run**, the mail is in the next request to the model that carries
  a new user turn or tool results.
* **On an idle session, it starts no run**, whatever the agent's `wakeOn`
  says, nor does mail that came while the model wrote its last answer: a
  service that prints a lot would start paid runs without end. The mail waits,
  and the first request of the next run has all of it, once and in order, after
  the text of the message that started the run. `GET
  /v1/sessions/:id/mail?unread=true` and the TUI's mailbox (`Meta+M`) show it
  meanwhile.
* This is the same in the TUI and on `agents-server`, which run sessions alike.
  In `agents-exe run` the services end with the command. Until then a detached
  helper there that gave its answer goes on with any mail, its services' too.

An agent that has to act on an event by itself stays in its run until the event
comes:

* the model calls the `wait` capability of a `SystemToolbox`
  (`{"capability": "wait", "for": "mail", "timeout_seconds": 300}`, at most 300
  seconds a call). It answers `{"woken_by": "mail"}`, and the same request has
  the mail. Say so in the system prompt: a model that gives its final answer
  instead ends the run;
* or the tool is a `stream` that runs in the background: a run doesn't end
  while such a call is going (see `documentation/async-tool-calls.md`).

A program outside can also post a message to the session (`POST
/v1/sessions/:id/messages`), which starts a run.

### Protocol v2: runtime

A v2 tool may say how it wants to be run, in the spirit of a systemd unit or
a daemontools service directory. The tool names **what** it needs; the
operator names **how** it is enforced, with options of `agents-exe` (given
before the subcommand). A tool that declares something the operator did not
configure **fails to load**, naming the field: it never runs unconfined, or
as the wrong user, by silence.

```json
{
  "protocol": 2,
  "slug": "report",
  "description": "Builds the daily report",
  "args": [],
  "runtime": {
    "run_as": { "user": "reports", "group": "reports" },
    "sandbox": { "fs": { "read": ["/var/log"], "write": ["state"] }, "net": "none", "tmp": "private" },
    "envdir": "report",
    "environment": { "LC_ALL": "C" },
    "rundir": "state",
    "timeout": { "start": 60, "stop": 5 },
    "cancel": "SIGTERM"
  }
}
```

| `runtime` field | Meaning | Operator option |
|---|---|---|
| `envdir` | A directory name under the envdir root, read the daemontools way at every call: one file per variable, the file name is the name, the first line (trailing spaces and tabs removed) is the value; an empty file unsets the variable | `--envdir-root DIR` (there is no implicit location) |
| `environment` | Literal variables; they win over the envdir | |
| `rundir` | A directory relative to the tool's directory (no `..`), created if missing, made the working directory | |
| `timeout.start` | Seconds the call has to complete (for a `stream`: to reach `ready`); past it the tool is stopped and the call fails | |
| `timeout.stop` | Seconds between the cancel signal and `SIGKILL` (default 0.1) | |
| `cancel` | The signal sent first when the call is cancelled or times out: `"SIGTERM"` (default) or `"SIGINT"` | |
| `run_as` | `{"user", "group"}`: run the tool as this user (and group; by default the user's primary group) | `--run-as-mechanism setpriv\|sudo\|runuser` |
| `sandbox` | `{"fs": {"read": [...], "write": [...]}, "net": "host"\|"none", "tmp": "shared"\|"private"}`: what the tool may touch | `--sandbox bwrap\|landlock\|auto` |

The environment a tool sees, from lowest to highest precedence: the
`agents-exe` environment, the session context variables, the envdir,
`environment`, then the tool's own `env`-mode arguments. See
[When Names Collide](#when-names-collide).

**run_as.** `setpriv` and `runuser` need `agents-exe` to run as root (or
with `CAP_SETUID`/`CAP_SETGID`); `sudo` runs `sudo -n --preserve-env -u
USER [-g GROUP]`, so the sudoers rule must allow it without a password and
with `SETENV` (the envdir travels in the environment, never on the command
line). The rundir is created by the `agents-exe` user: give the tool's user
access to it.

**sandbox.** Under `bwrap` (bubblewrap) the tool runs in a mount namespace
where only the system's executables and libraries (`/usr`, `/bin`, `/lib*`,
`/etc`, read-only), `/proc`, `/dev`, `/tmp` (the host's under `shared`, a
fresh tmpfs under `private`), the tool's own directory (read-only) and the
declared paths exist. `fs.read` paths are mounted read-only and `fs.write`
paths read-write; relative paths are relative to the tool's directory, and a
declared path that does not exist fails the call. `net: none` is a network
namespace with no interface. The tool dies with `agents-exe`. bubblewrap
needs unprivileged user namespaces, which some distributions restrict.

**DNS under `net: host`.** Name resolution works without declaring
anything. On a machine running systemd-resolved (Ubuntu's default),
`/etc/resolv.conf` is a symlink to `/run/systemd/resolve/stub-resolv.conf`,
which would dangle in a sandbox that only has `/etc`: every lookup would
fail while raw IP addresses still worked. So for a `net: host` tool,
`agents-exe` follows `/etc/resolv.conf` at each call and, when it points
outside the system paths, makes its target readable: under `bwrap` it is
bound read-only (`--ro-bind-try`), under `landlock` it gets a read rule. It
is the target's directory when that is at least three levels deep
(`/run/systemd/resolve`: it holds the stub and no secrets, and binding the
directory keeps the file current when systemd-resolved replaces it), else
only the file itself, so that a shallow directory such as `/run` is never
exposed. A plain or missing `/etc/resolv.conf` adds nothing, and a
`net: none` tool gets no resolver path at all.

Under `landlock` nothing is hidden: the tool sees the whole file system, but
the kernel denies every access outside its rules. It may read and execute
the same system paths, `/proc` and its own directory, read `fs.read`, and do
anything under `fs.write` and (`tmp: shared`) `/tmp`; `/dev/null`,
`/dev/zero` and `/dev/full` are writable and `/dev/random`, `/dev/urandom`
readable. On kernels with Landlock ABI 6 or later it can only signal
processes inside its own sandbox. Landlock needs no privilege and no
namespaces, only a kernel that has it enabled (`landlock` in
`/sys/kernel/security/lsm`); the rules are applied by `agents-exe` itself,
which the tool is started through (`agents-exe __agents-exe-landlock-exec
... -- tool run ...`) and which execs the tool once the rules are in place.
The rules hold for the tool's children too, and set `no_new_privs`, so
set-user-ID programs (such as `sudo`) do not gain privileges inside. It
cannot honour everything bubblewrap does, and a tool asking for it fails to
load under `--sandbox landlock`, naming the reason: `net: none` (Landlock
only denies TCP bind and connect, UDP and unix sockets stay open),
`tmp: private`, and a tool whose directory is under `/tmp` with
`tmp: shared` (a path cannot be made read-only beneath one that is
writable). A kernel without Landlock fails every sandboxed tool to load,
saying why.

`--sandbox auto` picks, per tool, the strongest mechanism that honours every
declared field: bubblewrap when it can build a sandbox on this host (probed
once per process), else Landlock when the kernel has it and the tool asks
for nothing Landlock cannot enforce; a tool that neither can honour fails to
load, giving both reasons. `run_as` and `sandbox` compose: the sandbox is
set up for the process that runs as the user (under `landlock`, that user
must be able to execute the `agents-exe` binary).

`timeout.idle` and `on_exit` only apply to a `service`, and
`cancel: {"send": ...}` needs an open stdin (a `service` with
`process.input`): on any other tool they fail to load (see
[Protocol v2: service](#protocol-v2-service)). An unknown field in
`runtime` (a typo such as `run-as`) also fails to load.

### Protocol v2: check

A v2 tool may say `"check": true` in `describe` and then answers
`./tool check` with a cheap, **read-only** self-test: no writes, no login,
no remote mutation, no long-lived process (a `service` is not started). It
prints one JSON document and exits 0 when the tool is usable:

```json
{ "ok": false, "detail": "jina reader answered 429", "fix": "set JINA_API_KEY in the envdir" }
```

`detail` and `fix` are for the operator; `fix` is a prescription. A
subcommand tool is checked once (`./tool check`, no subcommand).

`agents-exe check --probe [--json]` loads the agent files as plain `check`
does, then runs the `check` of every bash tool any agent of the tree loads,
exactly as a call would run it (same `runtime`: envdir, `environment`,
rundir, `run_as`, `sandbox`; bounded by `timeout.start`, else 30 seconds).
Each tool is reported as:

| Status | Meaning |
|--------|---------|
| `ok` | `check` exited 0 and printed `"ok": true` |
| `failed` | anything else: a non-zero exit, `"ok": false`, no JSON document, a timeout or a launch error, with `detail` (and `fix` when the tool gave one) |
| `unverified` | the tool declares no `check` (a v1 tool, or one that cannot be checked without side effects); never reported `ok` |
| `skipped` | the operator's `--sandbox` cannot enforce what the tool's `sandbox` declares; `check` was not run |

A tool with a `sandbox` also reports the configured `--sandbox` and the
mechanism it resolved to (with `--sandbox auto`: `bwrap` or `landlock`).
`--json` prints the report in the shape of `todos/bash-tools-v2.md` §1.5:
a tool binary that is not a backend of a capability (next section) is a
capability of its own, with one backend:

```json
[ { "capability": "web_read", "active": "web_read",
    "backends": [ { "name": "web_read", "path": "tools/web_read", "tools": ["web_read"],
                    "status": "ok", "ms": 310,
                    "sandbox": { "configured": "auto", "mechanism": "landlock" } } ] } ]
```

A capability's active backend is its first `ok` one, else its first
`unverified` one. Exit codes with `--probe`: 1 when an agent file does not
load, 2 when every file loads but a tool, or a required capability, has no
active backend (`failed` or `skipped`), 0 otherwise. Only bash tools are
probed.

### Protocol v2: resources

A v2 tool may say what a call uses, in its own names: `resources` in
`describe`. agents-exe acts on it only for an agent with a `budget` on a
process connected to buckette (`documentation/budgets.md`, Tools);
everywhere else it is ignored. The tool knows nothing of buckets, classes
or keys.

```json
{ "protocol": 2, "slug": "browse",
  "resources": [
    { "name": "wall_seconds",  "kind": "report",  "actual": "measured" },
    { "name": "page_loads",    "kind": "consume", "amount": {"arg": "max_pages", "default": 1} },
    { "name": "usd",           "kind": "reserve", "amount": 0.50, "actual": "reported",
      "on_failure": "commit" },
    { "name": "browser_slots", "kind": "hold",    "amount": 1 }
  ] }
```

* `kind`: `report` (reported after the call), `reserve` (an upper bound
  held before, the actual committed after), `consume` (held, committed in
  full), `hold` (held, given back: a slot).
* `amount`: a number, or `{"arg": NAME, "scale": K, "default": D}` from
  the call's arguments.
* `actual`: `declared` (the amount, the default), `measured` by the
  runtime (`calls`, `wall_seconds`, `stdout_bytes`, `stdin_bytes` only) or
  `reported` by the tool.
* `on_failure` (`reserve` only): `release` (default: a failed call costs
  nothing) or `commit`.

A problem in `resources` (a negative amount, `measured` for another name,
`on_failure` on another kind) makes the tool fail to load.
`agents-exe describe-tool` shows the parsed list.

**Reporting.** When a call has a `reported` resource, a `oneshot` tool is
given `AGENT_RESOURCE_REPORT`, the path of a fresh file in a private
directory. It writes one JSON object of amounts there before it exits:

```bash
echo '{"usd": 0.12, "page_loads": 3}' > "$AGENT_RESOURCE_REPORT"
```

Non-numeric and negative values are ignored. The file is read and removed
once the call is over, whatever its outcome. It works under `runtime.sandbox`
(its directory is writable) and inside a session sandbox (it is in the
instance's `/tmp`). A `stream` or `service` tool adds `"resources": {...}`
to its output events instead; amounts add up across events, and those of a
`service` event after its call settled are reported as they come.

### Protocol v2: capabilities with ordered backends

The same capability can be served by several tool binaries. An agent
declares it in `bashToolboxes`, preferred backend first:

```json
{ "tag": "Capability",
  "contents": { "capability": "web_read",
                "backends": ["tools/web/read-jina", "tools/web/read-curl"],
                "required": true } }
```

The model sees one tool, `bash_web_read`, with the description of the
active backend. `activation` and `bindings` work as for a `SingleTool`
(bindings name the tool `bash_web_read`). A backend is named by its file
name (`read-jina`); relative paths start from the agent file's directory
([Paths of Tools](advanced-configuration.md#paths-of-tools)).

* **Same arguments.** Every backend is a single-command tool (no
  `commands`), not a `service`, and declares the same `args`: names, types
  and arity. Argument descriptions and calling modes may differ. Anything
  else is a loading error.
* **The active backend** is chosen when the agent loads: backends are
  probed in order (their `check`, as in `check --probe`) and probing stops
  at the first `ok` one, which is active; otherwise the first `unverified`
  one is. A backend that does not load here (missing binary, failing
  `describe`) is `failed`. The choice holds until the agent is loaded
  again. Plain tools are still never probed at load.
* **No active backend.** A required capability (the default) fails the
  agent's loading, with every probe in the error; one with
  `"required": false` is left out of the agent's tools.
* **The operator's override.** `agents-exe --backend web_read=read-curl`
  (repeatable) moves the named backend first. A name no backend has is
  ignored, so a stale override never hides a working backend.
* **Results name their backend.** A text result starts with a
  `[backend read-curl]` line; an error names the capability and the
  backend. A failed call is not retried on the next
  backend: the model sees the failure. A binary (media) result is left as
  it is.

`agents-exe check --probe` reports a capability with every backend probed,
in the order they are tried, and the active one:

```
- capability web_read: active read-curl
  - failed      read-jina  (4ms)  jina answered 429  fix: set JINA_API_KEY
  - unverified  read-curl  the tool declares no check
```

and with `--json` the §1.5 shape, `{"capability", "active", "backends"}`.

## Empty Result Behavior

The optional `empty-result` field controls what happens when the tool produces no output:

```json
// Do nothing (default behavior)
{ "tag": "DoNothing" }

// Add a message when output is empty
{ "tag": "AddMessage", "contents": "No results found" }
```

## Session Context via Environment Variables

When a tool is executed within a session, `agents-exe` passes session context via environment variables. This allows tools to access session metadata without requiring the LLM to provide it as explicit arguments.

### Available Environment Variables

| Variable | Description | Example Value |
|----------|-------------|---------------|
| `AGENT_SESSION_ID` | UUID of the current session | `550e8400-e29b-41d4-a716-446655440000` |
| `AGENT_CONVERSATION_ID` | UUID of the conversation | `6ba7b810-9dad-11d1-80b4-00c04fd430c8` |
| `AGENT_TURN_ID` | UUID of the current turn | `7c8b9d20-beef-22e2-91c5-11d15fe541d9` |
| `AGENT_AGENT_ID` | UUID of the executing agent (if available) | `a1b2c3d4-e5f6-7890-abcd-ef1234567890` |
| `AGENT_SESSION_JSON` | Full session serialized as JSON. **Not set by `agents-exe`**, see [below](#note-on-session-json) | `{...}` |
| `AGENT_SANDBOX` | `1` when the tool runs inside its session's sandbox (a podman container, see `documentation/agents-server.md`, Session sandboxes) | `1` |
| `AGENT_SANDBOX_WORKDIR` | The sandbox's working directory, where the tool runs | `/work` |

These variables replace those `agents-exe` was itself started with. When a
tool of one session starts another `agents-exe`, the inner session's tools
get the inner session's identifiers; a variable the inner session has no value
for (`AGENT_AGENT_ID`, `AGENT_SESSION_JSON`) is unset, not inherited.

The scripts of skills get `AGENT_SESSION_ID`, `AGENT_CONVERSATION_ID`,
`AGENT_TURN_ID` and `AGENT_AGENT_ID` too, next to the environment of
`agents-exe` and their `env`-mode arguments. They do not get
`AGENT_SESSION_JSON`. When the session has a sandbox they run inside it, as
described next.

Inside a session sandbox the tool runs through `podman exec` in the
session's container, at the same path (its directory is mounted
read-only), and receives only the variables its call sets (the context
variables above, its envdir, `environment` and `env`-mode arguments), not
the server's own environment. `runtime.sandbox` is enforced by bwrap inside
the container, which the image has to provide. A cancel (a timeout, a
stop, a cancelled run) reaches the process inside and its children, as on
the host. A tool that must stay on the
host (one that talks to the host's services, say) is loaded from a bash
tools entry with `"runs": "host"`:

```json
{"tag": "FileSystemDirectory", "contents": {"Path": "tools/host", "runs": "host"}}
```

### Use Cases for Context

Tools can use session context for:

- **Audit logging**: Include session IDs in external API calls for traceability
- **Context-aware processing**: Access conversation history to make smarter decisions
- **Correlation**: Tag external telemetry with session identifiers
- **Agent-specific behavior**: Adjust behavior based on which agent is executing the tool

### Example: Tool with Session Context

```bash
#!/bin/bash

if [ "$1" == "describe" ]; then
    cat <<'EOF'
{
  "slug": "session-aware-logger",
  "description": "Logs operations with session context for audit trails",
  "args": [
    {
      "name": "operation",
      "description": "The operation being logged",
      "type": "string",
      "backing_type": "string",
      "arity": "single",
      "mode": "dashdashspace"
    }
  ]
}
EOF
    exit 0
fi

# Access session context from environment (with defaults)
SESSION_ID="${AGENT_SESSION_ID:-unknown}"
CONVERSATION_ID="${AGENT_CONVERSATION_ID:-unknown}"
TURN_ID="${AGENT_TURN_ID:-unknown}"
AGENT_ID="${AGENT_AGENT_ID:-unknown}"

# Parse the operation argument (skipping 'run')
OPERATION=""
while [[ $# -gt 0 ]]; do
    case $1 in
        --operation)
            OPERATION="$2"
            shift 2
            ;;
        *)
            shift
            ;;
    esac
done

# Log with context
echo "[session=$SESSION_ID turn=$TURN_ID] Executing: $OPERATION"

# Optionally access full session JSON for complex operations
if [ -n "$AGENT_SESSION_JSON" ]; then
    # Parse session JSON for additional context
    TURN_COUNT=$(echo "$AGENT_SESSION_JSON" | jq '.turns | length')
    echo "[session=$SESSION_ID] Turn $TURN_COUNT"
fi
```

### Note on Session JSON

No `agents-exe` command sets `AGENT_SESSION_JSON`, and no setting of an agent file turns it on. Only a Haskell program that builds its agent with the library and sets `includeFullSession = True` in the agent's `contextConfig` passes it. Even then a long session does not fit: Linux refuses to start a program with an environment variable over 128 KB. So a tool should:

1. Work without the variable, and check if it is set before using it
2. Handle potentially large JSON payloads efficiently
3. Consider using `jq` or similar for parsing

A tool that wants the session in order to know whether the address it is asked to open came from the user or was made up by the model does not need it: `agents-exe` can check that before it starts the tool. See [Only addresses the session was given](async-tool-calls.md#only-addresses-the-session-was-given).

## Complete Example Tool

Here's a complete example of a file-reading tool:

```bash
#!/bin/bash
# File: tools/read-file.sh

if [ "$1" == "describe" ]; then
    cat <<'EOF'
{
  "slug": "read_file",
  "description": "Reads the contents of a file at the specified path",
  "args": [
    {
      "name": "path",
      "description": "Absolute or relative path to the file to read",
      "type": "string",
      "backing_type": "string",
      "arity": "single",
      "mode": "dashdashspace"
    }
  ],
  "empty-result": { "tag": "AddMessage", "contents": "File is empty or could not be read" }
}
EOF
    exit 0
fi

# Extract the path argument
FILE_PATH=""
while [[ $# -gt 0 ]]; do
    case $1 in
        --path)
            FILE_PATH="$2"
            shift 2
            ;;
        *)
            shift
            ;;
    esac
done

if [ -z "$FILE_PATH" ]; then
    echo "Error: No path specified" >&2
    exit 1
fi

if [ ! -f "$FILE_PATH" ]; then
    echo "Error: File not found: $FILE_PATH" >&2
    exit 1
fi

cat "$FILE_PATH"
```

## Tool Discovery

Tools are discovered from the `tools` directory relative to your `agent.json` file:

```
project/
├── agent.json          # Agent definition
└── tools/              # Tool directory
    ├── read-file.sh    # Executable tool script
    ├── git-helper      # Another tool
    └── ...
```

`agents-exe`:
1. Lists all executable files in the tools directory
2. Calls each with `describe` to load its interface
3. Makes successfully loaded tools available to the agent

## Using `agents-exe` as a Tool

`agents-exe` itself adheres to the same protocol, allowing you to nest agents:

```bash
# This allows agents-exe to be used as a tool by another agents-exe instance
agents-exe describe
agents-exe run --prompt "Hello"
```

This is useful for:
- Creating hierarchies of agents with different access rights
- Running agents across container boundaries
- Delegating to specialized sub-agents

## Best Practices

1. **Always validate arguments** - Check for missing or invalid arguments before processing
2. **Write to stdout** - The LLM receives stdout; use stderr for errors
3. **Return non-zero on errors** - Use appropriate exit codes
4. **Keep descriptions concise** - LLMs work better with clear, brief descriptions
5. **Use appropriate modes** - Choose argument modes that make sense for your tool's interface
6. **Handle empty results gracefully** - Consider using `empty-result` to provide helpful messages
7. **Document context usage** - If your tool uses environment variables, document it for users
8. **Provide sensible defaults** - Use bash parameter expansion for optional context variables: `${AGENT_SESSION_ID:-unknown}`

## Debugging Tools

Test your tool independently before using it with `agents-exe`:

```bash
# Test the describe command
./my-tool describe | jq .

# Test the run command
./my-tool run --arg-name value

# Verify exit codes
echo $?  # Should be 0 on success, non-zero on error
```

Use `agents-exe check` to validate all tools in your agent configuration.

## Inspecting Tool Schemas

The `check` command supports an optional `--tools` flag that allows you to inspect how tools are serialized for LLM calls. This is useful for debugging tool definition issues:

```bash
# Default behavior - just validate and show tool counts
agents-exe check

# List tools with their names and descriptions
agents-exe check --tools=list

# Show the internal agents-exe tool representation as JSON (wrapped in markdown details tags)
agents-exe check --tools=agents-exe

# Show the OpenAI LLM tool representation as JSON (wrapped in markdown details tags)
agents-exe check --tools=openai
```

The `--tools` option accepts the following modes:

| Mode | Description |
|------|-------------|
| `none` | Default. Only show agent names and tool counts. |
| `list` | Print a markdown list of tool names and descriptions. |
| `agents-exe` | Output the internal tool representation as JSON within `<details>` tags. |
| `openai` | Output the OpenAI LLM tool schema (as sent to the API) within `<details>` tags. |

This feature is particularly useful when:
- Debugging why a tool isn't being called by the LLM
- Verifying that tool schemas are correctly formed
- Documenting available tools for users
- Comparing internal vs. LLM-facing representations

