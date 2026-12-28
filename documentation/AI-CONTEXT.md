# AI Context - Working on the Agents Framework

What a coding agent needs before changing this repository: where the code is,
how to build and test it, and what goes with a change. The source and
`agents.cabal` win over any document, this one included.

`agents-exe` runs LLM agents described in JSON (or `.tramaj`) files. Agents
call tools (scripts, MCP servers, OpenAPI and PostgREST APIs, SQLite, Lua,
skills) and each other. The same agents run one-shot, in a terminal UI, over
HTTP and as an MCP server. It is written in Haskell.

## Layout

| Path | Contents |
|------|----------|
| `agents.cabal` | Every library, executable and test suite |
| `src/` | `agents-lib`: agents, tools, sessions, the runner, most CLI commands |
| `tui/` | `agents-tui`: the terminal UI and `spectate`, on brick and vty |
| `postgres/` | `agents-postgres`: session stores in Postgres |
| `examples/agents-server/` | The HTTP server and its web page; `agents-exe serve` runs the same code |
| `app/Main.hs` | `agents-exe`: every command and option is parsed here |
| `agq/` | `agq`, a separate tool that turns issues into agent runs ([README](../agq/README.md)) |
| `cbits/` | The C parts: limits on Lua scripts, the Landlock launcher |
| `test/` | `agents-tests`, and the terminal UI's end-to-end suite in `test/tui-e2e/` |
| `checks/` | Python end-to-end checks against a built binary ([README](../checks/lib/README.md)) |
| `documentation/` | The guides and references |
| `todos/` | Design specs; the `Status:` line at the top says what was built |
| `website/`, `docs/` | The site's source, and the published site, which is generated: don't edit `docs/` |

## Where to start reading

All under `src/System/Agents/`.

| File | What it does |
|------|--------------|
| `Base.hs` | The agent file as Haskell types (`Agent`, `ExtraAgentRef`, the toolbox descriptions) and its JSON |
| `FileLoader.hs`, `AgentTree.hs` | Read the agent files; load an agent with its helpers and tools |
| `AgentFactory.hs` | `buildAgent`: the one place where a loaded agent becomes a runnable one |
| `Session/Types.hs`, `Session/Step.hs` | A session's turns and statuses; what one step does |
| `Session/OpenAI.hs`, `LLMs/OpenAI.hs` | The model calls |
| `Host.hs` | `withHost`: loaded agents, the SQLite database and its stores, for a long-lived process |
| `Host/Runner.hs` | The session runner: creates, runs, resumes and forks sessions, and publishes their events |
| `Host/Client.hs`, `Protocol.hs` | `RunnerClient`, in-process or over HTTP, and the types and JSON it speaks |
| `SessionStore.hs` | Where sessions are kept: files, SQLite, or several places at once |
| `SessionSandbox/Manager.hs` | A session's own container: start, snapshot, restore |
| `ToolRegistration.hs`, `Tools/` | How a tool is offered to the model, and each kind of tool |
| `OneShot.hs` | `run`, and helper agents called as tools |
| `OS/` | Ids, components and the `World` that agent trees and tool calls are recorded in; events |

The terminal UI and the HTTP server both go through `withHost` and the
session runner. `run`, the `session` commands and `mcp-server` don't use the
runner: they build their agents with `buildAgent` and step the session
themselves. A change to how sessions run may have to work on both paths.

`System.Agents.Runtime` is an empty, deprecated placeholder.

## Build and test

```sh
cabal build all
cabal build all --enable-benchmarks -ftui-e2e          # also what the line above skips
cabal run agents-exe -- --help
cabal test                                             # every suite but agents-tui-e2e
cabal test agents-tests --test-options='-p "Skills"'   # the groups and cases whose name matches
```

| Suite | Covers |
|-------|--------|
| `agents-tests` | `src/` and `tui/` |
| `agents-server-tests` | The HTTP server |
| `agents-postgres-tests` | The Postgres stores. Starts its own server, or uses `AGENTS_TEST_POSTGRES_URL`; skipped without either |
| `agq-tests` | `agq` |
| `agents-tui-e2e` | The terminal UI in a pseudo-terminal; only with `-ftui-e2e`, see [tui.md](tui.md#screenshots-and-end-to-end-tests) |

Tests use scripted models: none needs an API key.

`cabal build all` and `cabal test` skip two components, `os-benchmarks` and
`agents-tui-e2e`, so neither shows that a change broke them. Before a pull
request that removes, renames or changes something the library exports, run the
second command above.

### Benchmarks

`os-benchmarks` (`bench/OSBenchmarks.hs`) measures the OS model with
[criterion](https://hackage.haskell.org/package/criterion): entities and
components, queries, locks and the resource registry.

```sh
cabal bench os-benchmarks                                         # every benchmark, about 5 seconds each
cabal bench os-benchmarks --benchmark-options='--time-limit 1'    # a short pass
cabal bench os-benchmarks --benchmark-options='-m prefix "Query"' # those whose name starts so
```

## Conventions

- Most components build with `-Wall -Werror`: a warning breaks the build.
- A new library module goes into `exposed-modules` in `agents.cabal`; a new
  test module into the suite's `other-modules`, and its tests into the tree in
  `test/Main.hs`.
- Plain `IO`, no monad transformer stack. Qualified imports rather than
  prefixed names. Record fields are read with a dot (`meta.smStatus`).
- Log with `Prod.Tracer`: a function takes a `Tracer IO SomeTrace` and callers
  adapt it with `contramap`. Don't print: under `mcp-server`, stdout is the
  protocol's stream.
- Session files and databases written by older versions must stay readable.

## What goes with a change

- `CHANGELOG.md`: an entry under the unreleased version for what users or
  library users notice, with the document and section that describe it.
- The document of the part you changed:

| Changed | Document |
|---------|----------|
| `app/Main.hs`, `src/System/Agents/CLI/` | [cli-commands.md](cli-commands.md), and the command reference in the [README](../README.md) |
| `examples/agents-server/`, `Host.hs`, `Host/` | [agents-server.md](agents-server.md) |
| `Session/`, `SessionStore.hs` | [sessions.md](sessions.md), [async-tool-calls.md](async-tool-calls.md) |
| `SessionSandbox/` | [session-sandboxes.md](session-sandboxes.md) |
| `Tools/`, `ToolRegistration.hs` | [tools.md](tools.md); script tools: [binary-tool.md](binary-tool.md) |
| `Tools/Bindings.hs`, `Tools/Params.hs` | [parameters-and-bindings.md](parameters-and-bindings.md) |
| `Budget/` | [budgets.md](budgets.md) |
| `MCP/` | [mcp.md](mcp.md) |
| `FileLoader/` | [file-loader.md](file-loader.md); templates: [agent-templates.md](agent-templates.md) |
| `tui/` | [tui.md](tui.md) |
| `AgentTree.hs`, `Base.hs` | [architecture.md](architecture.md) |
| `OS/` | [OS-API.md](OS-API.md) |

- The spec in `todos/`, when the work follows one: update its `Status:` line.
- A new file in `documentation/` appears on the site by itself; give it a place
  in the sidebar in `doc_place` in `website/scripts/sync-repo-docs.sh`.
