# Agent templates

An agent file can be a [tramaj](https://github.com/lucasdicioccio/tramaj)
program instead of JSON. The program is evaluated once, when the agent is
loaded, and must produce the JSON an agent file holds. From there on nothing
changes: the value goes through the same parser as a `.json` file, and
`check`, `run`, `tui`, `serve` and the rest see an ordinary agent.

Use a template when several agents should share a sandbox or a toolbox, or
when one agent definition should vary with a value the operator picks.

- [A first template](#a-first-template)
- [Where templates are found](#where-templates-are-found)
- [Parameters: `$ctx`](#parameters-ctx)
- [Libraries](#libraries)
- [The `agents` library](#the-agents-library)
- [Seeing the result](#seeing-the-result)
- [Limits](#limits)

## A first template

`agents/coder.tramaj`:

```
@a=import("agents", {}).vals

@code=$a.sandbox({
  name: "code",
  allow: $a.under($ctx.workspace, ["src", "test"]),
  deny: [$a.pattern("*.key")]
})

$a.agent({
  slug: "coder",
  apiKeyId: "main-key",
  flavor: "OpenAIv1",
  modelUrl: "https://api.openai.com/v1",
  modelName: "gpt-4o",
  announce: "edits code under the workspace",
  systemPrompt: ["You edit code under `$ctx.workspace`."],
  parameters: [{name: "workspace", description: "root of the checkout"}],
  builtinToolboxes: [
    $a.developer-toolbox({
      name: "dev",
      capabilities: ["read-file-range", "write-file-range", "patch-file"],
      sandbox: $code
    }),
    $a.lua-toolbox({name: "lua", sandbox: $code})
  ]
})
```

```bash
agents-exe --set workspace=/srv/app check --agent-file agents/coder.tramaj
```

`@name=expr` binds a name, `$name` reads it, and the last expression is the
result. `$code` is written once and used by two toolboxes. The language
itself (objects, arrays, lambdas, `map`, `branch`, string interpolation with
backticks) is described in tramaj's
[reference](https://github.com/lucasdicioccio/tramaj/blob/main/specs/reference.md).

One program is one agent. The result is the whole agent file, envelope
included (`{"tag": "OpenAIAgentDescription", "contents": {...}}`), which is
what `$a.agent({...})` builds.

## Where templates are found

Wherever a `.json` agent file is, under the extension `.tramaj`:

- `--agent-file path/to/agent.tramaj`;
- `agentsFiles` and `agentsDirectories` in `agents-exe.cfg.json`;
- the default directory, `~/.config/agents-exe/default`;
- an agent's tool directories, where sub-agents are discovered;
- the `path` of an `extraAgents` entry.

`--agent SLUG` evaluates templates to learn their slugs. A template that does
not evaluate (a parameter it needs has no value, say) is set aside there, so
that it does not prevent selecting another agent.

## Parameters: `$ctx`

A template's `$ctx` holds the process parameters: the values given with
`--set`, `--set-json`, `--pin`, `--pin-json` and `--params-file` (see
[Parameters, bindings, and narrowing sub-agents](parameters-and-bindings.md)).
`$ctx.workspace` is the value of `--set workspace=...`.

A template declares what it reads, in the `parameters` of the agent it
produces, as an agent declares the parameters its bindings use. Loading
fails when the template:

| reads | error |
|---|---|
| a parameter with no value | names the parameter and the `--set` flag to give |
| a parameter absent from `parameters` | undeclared parameter |
| a parameter declared with scope `session` or `message` | a template is evaluated once, at load, and those have no value then |
| a parameter declared `secret` | the value would be written into the configuration; bind it to a tool argument instead |
| (server only) a session-supplied parameter without `one-of`, in the `modelUrl` of an agent with an `apiKeyParam` | whoever starts the session would choose where typed keys go; allowed with [`--session-typed-model-urls`](agents-server.md#what-a-session-may-type) |
| `$ctx` as a whole (`lookup($ctx, ...)`, `has($ctx, ...)`) | each parameter is read by name, so that the reads can be checked |

Evaluation happens at load and only then. A value that changes per session
or per message stays a parameter binding; it is not something a template
can read.

A declared `default` is not seen by the template: only values the operator
supplied are in `$ctx`.

### Parameters a session supplies (`serve`, `agents-server`)

The server is different: a root agent file that is a template reading
parameters the operator did not supply does not fail to load. Each new
session supplies them instead, and gets the agent its values evaluate to:

- `GET /v1/agents` lists the agent with `template_parameters`, one
  `{name, required, description, default, proposed, closed, input, used_for}` per value to supply,
  in the order `parameters` declares them. The description comes from the
  declaration, `default` only from a literal one (`{"tag": "Given", ...}`),
  to pre-fill a form; `proposed` and `closed` come from the template's
  annotations (below). The parameters are found
  as the binary finds them, so one read only in a `branch` arm that never
  runs is still asked for.
- `POST /v1/sessions` takes them in `template_params`, an object of name to
  value. A JSON string is what `--set NAME=VALUE` passes; any other JSON
  value is what `--set-json` passes. The operator's own values are still
  there, and cannot be overridden.
- `model_address` says which of them decide where the agent calls its model, and
  `POST /v1/agents/:slug/model-address` gives that address for given values
  ([which address an agent calls](agents-server.md#which-address-an-agent-calls)).
- The values are pinned: kept with the session (`template_params` on the
  session), and used again when it resumes, is recovered after a restart or
  is forked. One agent tree is loaded per distinct set of values, and kept
  until the server stops.

The web UI asks for them in a form after **New chat**, before the first
message, and shows a session's values read-only behind its `config` badge.
To learn the agent's slug and declarations, the server evaluates the
template with a placeholder for each missing value (its declared literal
default, else its first proposed value, else an empty string, else `0`,
`false`, `[]`, `{}`, `null`, else `placeholder`; a default that does not evaluate is dropped
for the proposed value or placeholder); a template none of them evaluates fails to load, and so does one whose slug depends on its parameters when a
session gives the values. Continuing a session into such an agent
(`continue` with `agent`) is refused: start a new session with it.

The server's owner can rule that values which decide an address, an image, a
directory, the network or a command are only chosen from a `one-of` list:
[What a session may type](agents-server.md#what-a-session-may-type).

#### Proposed values: `one-of` and `proposed`

A template can propose values for a parameter a session supplies, such as
the models to choose from. It writes a tramaj constraint with `!`, over the
parameter and a list:

```
!constraint("one-of", $ctx.model, ["gpt-4o-mini", "gpt-4o"])  -- only these
!constraint("proposed", $ctx.tone, ["terse", "friendly"])     -- these, or any other value
```

`GET /v1/agents` lists the values as the parameter's `proposed`, in order.
For `one-of`, `closed` is `true`, and `POST /v1/sessions` refuses any other
value (`422 template_failed`). The check happens when a session is created,
so a session keeps its value if the list changes later. The web UI draws a
select for such a parameter. For `proposed`, the select has an "Other…"
entry that opens a text field.

The list is an ordinary expression: it can be computed from a table the
agent is built from, or from the operator's values. Write `?ctx.model` or
`$ctx.model`, either works:

```
@a=import("agents", {}).vals
@models=[
  {name: "gpt-4o-mini", url: "https://api.openai.com/v1", key: "openai"},
  {name: "qwen3:8b", url: "http://localhost:11434/v1", key: ""}]
!constraint("one-of", $ctx.model, map($models, (m) => $m.name))
@model=fold(filter($models, (m) => eq($m.name, $ctx.model)), null, (acc, m) => $m)
$a.agent({
  slug: "picker",
  apiKeyId: $model.key,
  modelUrl: $model.url,
  modelName: $model.name,
  ...
})
```

The server reads the annotations with tramaj's symbolic mode. Each `!`
statement is cut out with the bindings it reads, and without the agent it
annotates. The slice is evaluated with every missing parameter seeded as
the symbol `#ctx.NAME`. A `one-of` or `proposed` constraint whose first
argument is that symbol and whose second is a list proposes those values.
Other constraint names are left alone. An annotation that needs a missing
value to be concrete proposes nothing, and neither does an empty list.

Several annotations on one parameter add up. One `one-of` makes the
parameter closed, and then only the `one-of` lists count. `agents-exe`
itself evaluates templates in concrete mode, which discards every `!`
statement: annotations change nothing for `--set model=...`.
`examples/agent-templates/model-picker.tramaj` is a complete example.

## Libraries

A library is a tramaj file whose top-level bindings other programs read:

`libs/team.tramaj`:

```
@a=import("agents", {}).vals
@code=$a.sandbox({name: "code", allow: $a.under($ctx.workspace, ["src", "test"])})
@dev=$a.developer-toolbox({name: "dev", capabilities: ["read-file-range"], sandbox: $code})
null
```

An agent template imports it by file name, passing what the library reads
from its own `$ctx`:

```
@a=import("agents", {}).vals
@team=import("team", {workspace: ctx(workspace)}).vals

$a.agent({
  slug: "reviewer",
  ...
  parameters: [{name: "workspace"}],
  builtinToolboxes: [$team.dev]
})
```

`ctx(workspace)` hands the template's own `$ctx.workspace` to the library,
and counts as a read of `workspace`.

Library directories are listed in `agents-exe.cfg.json`:

```json
{
  "agentsDirectories": ["./agents"],
  "tramajLibraries": ["./libs"]
}
```

Every `.tramaj` file of a listed directory is a library named after the file
(`libs/team.tramaj` is `team`). When two directories hold the same name, the
earlier one wins, and a directory wins over the built-in `agents` library. A
library that does not parse stops startup, with its file name.

Keep library directories apart from agent directories: in an agent
directory, every `.tramaj` file is loaded as an agent.

## The `agents` library

Always available, as `import("agents", {})`. Every function takes one object;
fields marked optional may be left out.

**Path predicates**

| function | result |
|---|---|
| `dir(path)` | the directory and everything below it |
| `dir-shallow(path)` | the directory's own files |
| `dir-exactly(path)` | the directory itself |
| `file(path)` | one file |
| `pattern(glob)` | file names matching a glob |
| `extensions([ext])` | file extensions, without the dot |
| `any-of([p])`, `all-of([p])`, `none-of([p])` | combinations |
| `allow-all`, `deny-all` | constants |
| `under(root, [path])` | a list: `dir` of each path below `root` |

**Sandboxes**

`sandbox({allow, deny, name, maxFileSize})`: `allow` is a list of predicates
and is required; `deny`, `name` and `maxFileSize` are optional. A path is
allowed when an `allow` entry matches and no `deny` entry does.

`sandbox-ref(name)`: a reference to a sandbox the agent declares in its
`fileSandboxes` map (see [Named Sandboxes](tools.md#named-sandboxes)), usable
wherever a toolbox takes `sandbox`:

```
$a.agent({
  ...,
  fileSandboxes: {code: $a.sandbox({allow: [$a.dir("./src")]})},
  builtinToolboxes: [
    $a.developer-toolbox({name: "dev", capabilities: ["read-file-range"], sandbox: $a.sandbox-ref("code")}),
    $a.lua-toolbox({name: "lua", sandbox: $a.sandbox-ref("code")})
  ]
})
```

**Toolboxes**

| function | fields |
|---|---|
| `developer-toolbox` | `name`, `capabilities`; optional `description`, `sandbox`, `activation`, `buildCommand` |
| `system-toolbox` | `name`, `capabilities`; optional `description`, `sandbox`, `activation`, `envVarFilter`, `commandFilter`, `commandTimeoutSeconds`, `maxCommandTimeoutSeconds`, `showFileToModel` |
| `lua-toolbox` | `name`; optional `description`, `maxMemoryMB`, `maxExecutionTimeSeconds`, `maxClientWaitSeconds`, `allowedTools`, `allowedHosts`, `httpMode`, `deniedHosts`, `sandbox`, `activation` |
| `sqlite-toolbox` | `name`, `versioning`; optional `description`, `activation` |
| `tools-dir` | `path`; optional `filter`, `activation`, `bindings` (a `bashToolboxes` entry) |
| `tool` | `path`; optional `activation`, `bindings` (a `bashToolboxes` entry) |
| `mcp` | `name`, `executable`; optional `args`, `activation`, `env` (an `mcpServers` entry) |
| `helper` | `slug`, `path`; optional `with`, `narrowable` (an `extraAgents` entry; narrowing is off by default) |

`sqlite-toolbox`'s `versioning` is one of:

| function | access |
|---|---|
| `sqlite-read-only(path)` | the database at `path`, `SELECT` only |
| `sqlite-read-write(path)` | the database at `path`, every query |
| `sqlite-versioned({basePath, shared, storageRoot, retention})` | writes go to snapshots copied from `basePath`; `shared` (`global`, `conversation`, `turn` or `tool-call`) is required; `storageRoot` and `retention` (`{maxSnapshots, maxAgeDays}`) are optional |

```
$a.sqlite-toolbox({
  name: "memory",
  description: "a set of memories",
  versioning: $a.sqlite-versioned({
    basePath: "./memories.sqlite",
    shared: "conversation",
    retention: {maxSnapshots: 100}
  })
})
```

See [SQLite Tools](tools.md#sqlite-tools) for what each mode does.

**Agent**

`agent({...})` wraps an agent's fields in the file's envelope.

Anything the library has no function for is written as the plain JSON object
it is: a template's objects are JSON objects.

## Seeing the result

```bash
agents-exe --set workspace=/srv/app check --show-config --agent-file agents/coder.tramaj
```

prints the JSON the template evaluated to, then the usual `check` line.
`--show-config` prints a `.json` agent file as it is.

## Limits

- `mcp-server`, `tool-call` and `session` take no process parameters, so a
  template that reads `$ctx` does not load there. `session` also sees the
  built-in library only.
- The developer toolbox's `validate-agent` and `create-agent` tools read
  JSON agent files only.
- Agents stored through `agents-server`'s API are JSON; a stored agent
  cannot be a template yet, and there are no stored libraries.
- Plain `agents-server` has the built-in library only. `agents-exe serve`
  adds the `tramajLibraries` of `agents-exe.cfg.json`.
