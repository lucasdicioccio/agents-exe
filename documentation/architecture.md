# Architecture

This document describes the runtime architecture and core components of the Agents framework.

## Core Architecture

The framework is built around a layered architecture that separates concerns between agent definition, runtime execution, and user interfaces.

### Layer Overview

```
┌────────────────────────────────────────────────────────────────┐
│                    Interface Layer                              │
│  (CLI commands, TUI, MCP server, HTTP endpoints)                │
│  The TUI and the HTTP server (agents-server) are both clients   │
│  of an in-process SessionRunner (Host.Runner), driven through   │
│  the same RunnerClient interface -- see tui.md#architecture.    │
├────────────────────────────────────────────────────────────────┤
│                    OS Model Layer                               │
│  (ids, Entity-Component-System, tool-call tracking, events;     │
│   resource and concurrent-access types)                         │
├────────────────────────────────────────────────────────────────┤
│                    Agent Tree Layer                             │
│  (multi-agent hierarchy, reference validation, cycle detection) │
├────────────────────────────────────────────────────────────────┤
│                    Foundation Layer                             │
│  (sessions, tools, LLM integration, file loading)               │
└────────────────────────────────────────────────────────────────┘
```

## OS Model Architecture

The OS Model is an ECS-based model of agents, toolboxes, conversations and resources, under `System.Agents.OS`. [OS-API.md](OS-API.md) is its reference.

Running agents use a part of it: the agent tree registers each loaded agent as an entity with its `AgentConfig`, a tool call that runs in the background is an entity with a `ToolCallConfig` and a `ToolCallState`, and `OS.Events` has the events a session publishes. The rest (toolbox components, `OS.Resources`, `OS.Concurrent`) is there for programs built on the library: a running agent keeps its tools in its tree node (`OSAgentNode`), and its sessions in the session store.

### Entity-Component-System (ECS) Pattern

```
┌─────────────────────────────────────────────────────────────────┐
│                         World                                    │
│  ┌─────────────┐  ┌─────────────┐  ┌─────────────┐             │
│  │  Component  │  │  Component  │  │  Component  │             │
│  │   Store 1   │  │   Store 2   │  │   Store N   │             │
│  │ (TVar Any)  │  │ (TVar Any)  │  │ (TVar Any)  │             │
│  └──────┬──────┘  └──────┬──────┘  └──────┬──────┘             │
│         │                │                │                     │
│         └────────────────┼────────────────┘                     │
│                          │                                      │
│                   HashMap ComponentTypeId                        │
└──────────────────────────┬──────────────────────────────────────┘
                           │
         ┌─────────────────┼─────────────────┐
         │                 │                 │
         ▼                 ▼                 ▼
    ┌─────────┐      ┌─────────┐      ┌─────────┐
    │ Entity  │      │ Entity  │      │ Entity  │
    │   1     │      │   2     │      │   N     │
    └────┬────┘      └────┬────┘      └────┬────┘
         │                │                │
    ┌────┴────┐      ┌────┴────┐      ┌────┴────┐
    │ Agent   │      │Toolbox  │      │ Conv    │
    │ Config  │      │ Config  │      │ Config  │
    │ Agent   │      │Toolbox  │      │ Conv    │
    │ State   │      │ State   │      │ State   │
    └─────────┘      └─────────┘      └─────────┘
```

**Key Design Principles:**

1. **Entities are just IDs**: UUIDs, with a newtype for each kind of entity
2. **Components are pure data**: Serializable, immutable data structures
3. **Systems are functions**: Operate on entities with specific component combinations
4. **Storage is heterogeneous**: Uses `TVar Any` for type erasure with safe casting

### Component Types

#### Agent Components

| Component | ID | Purpose |
|-----------|-----|---------|
| `AgentConfig` | 1 | Static agent configuration (name, model, system prompt) |
| `AgentState` | 2 | Runtime state (status, current conversation) |

#### Toolbox Components

| Component | ID | Purpose |
|-----------|-----|---------|
| `ToolboxConfig` | 3 | Toolbox type and settings |
| `ToolboxState` | 4 | Runtime state and resource reference |
| `ToolboxBinding` | 5 | Agent-to-toolbox relationship |

#### Conversation Components

| Component | ID | Purpose |
|-----------|-----|---------|
| `ConversationConfig` | 30 | Conversation metadata |
| `ConversationState` | 31 | Runtime status and timestamps |
| `AgentConversation` | 32 | Agent-conversation relationship |
| `TurnConfig` | 33 | Turn structure (parent, conversation) |
| `TurnState` | 34 | Turn execution state |
| `ToolCallConfig` | 35 | Tool call specification |
| `ToolCallState` | 36 | Tool call execution state |
| `Lineage` | 37 | The call chain an entity belongs to |
| `Message` | 38 | Chat messages |

The programs store only `ToolCallConfig` and `ToolCallState` of these. A helper's run is reported as events and, under `serve` and `tui`, kept as a session with a parent; it writes no conversation components. A component type needs a store in the `World` (`registerComponentStore`): `setComponent` without one throws `ComponentStoreMissing`.

### Resource Scopes

`OS.Resources` gives a resource a scope, and cleans it up with that scope:

1. **Program Scope**: Global resources (HTTP connection pools, shared caches)
2. **Agent Scope**: Per-agent resources (sandbox directories, agent-specific state)
3. **Toolbox Scope**: Per-toolbox resources (SQLite connections, MCP clients)
4. **Conversation Scope**: Per-conversation resources (isolated Lua states, temp files)
5. **Turn Scope**: Temporary resources (single turn execution context)
6. **ToolCall Scope**: Single-use resources (tool call arguments, results)

### Concurrent Access Patterns

```
┌──────────────────────────────────────────────────────────────┐
│                    Access Patterns                            │
├──────────────────────────────────────────────────────────────┤
│                                                               │
│  Exclusive Access (TMVar)                                     │
│  ┌─────────┐     ┌─────────┐     ┌─────────┐                 │
│  │  Lock   │────>│ Execute │────>│ Release │                 │
│  └─────────┘     └─────────┘     └─────────┘                 │
│  Use: Lua interpreters, process handles                      │
│                                                               │
├──────────────────────────────────────────────────────────────┤
│                                                               │
│  Read-Write Access (RWLock)                                   │
│  ┌─────┐ ┌─────┐       ┌─────────┐      ┌─────┐ ┌─────┐      │
│  │Read │ │Read │──────>│  Data   │<─────│Write│     │      │
│  │  1  │ │  2  │       │         │      │     │     │      │
│  └─────┘ └─────┘       └─────────┘      └─────┘     │      │
│  Use: SQLite databases (especially WAL mode)                 │
│                                                               │
├──────────────────────────────────────────────────────────────┤
│                                                               │
│  Pool Access (TBQueue)                                        │
│  ┌─────────────────────────────────────────────────────┐     │
│  │  Pool: [Token] [Token] [Token] ... [Token]          │     │
│  └─────────────────────────────────────────────────────┘     │
│       ▲    │         ▲    │                                  │
│       │    └─────────┘    │                                  │
│    Acquire             Release                               │
│  Use: HTTP connection pools, DB connection pools             │
│                                                               │
├──────────────────────────────────────────────────────────────┤
│                                                               │
│  Stateless Access (No Lock)                                   │
│  ┌─────────┐ ┌─────────┐ ┌─────────┐                        │
│  │ Access  │ │ Access  │ │ Access  │  (Concurrent, no sync) │
│  └─────────┘ └─────────┘ └─────────┘                        │
│  Use: Immutable data, thread-safe resources                  │
│                                                               │
└──────────────────────────────────────────────────────────────┘
```

### Conversation and Lineage Tracking

```
Conversation Tree Structure

┌─────────────────┐
│ Conversation 1  │
│   (Entity)      │
└────────┬────────┘
         │
    ┌────┴────┐
    ▼         ▼
┌───────┐ ┌───────┐
│ Turn 1│ │ Turn 2│
│(Entity)│ │(Fork) │
└───┬───┘ └───┬───┘
    │         │
    ▼         ▼
┌───────┐ ┌───────┐
│ Call 1│ │ Call 1│
│       │ │       │
└───┬───┘ └───┬───┘
    │         │
    ▼         ▼
┌───────┐ ┌───────┐
│ Call 2│ │ Call 2│
│(Nested)│ │(Nested)│
└───────┘ └───────┘

Lineage Stack
┌─────────────────────────────────────┐
│ LineageFrame                        │
│ ├─ frameType: ToolCallFrame         │
│ ├─ frameId: <tool-call-id>          │
│ └─ frameTimestamp: <time>           │
├─────────────────────────────────────┤
│ LineageFrame                        │
│ ├─ frameType: TurnFrame             │
│ ├─ frameId: <turn-id>               │
│ └─ frameTimestamp: <time>           │
├─────────────────────────────────────┤
│ LineageFrame                        │
│ ├─ frameType: ConversationFrame     │
│ ├─ frameId: <conversation-id>       │
│ └─ frameTimestamp: <time>           │
└─────────────────────────────────────┘
```

**Lineage provides:**
- Complete call chain for debugging
- Recursion depth tracking
- Audit trail for accounting
- Context for subagent calls

### Persistence

Components live in memory only. What outlasts a process is a session, stored
through a `SessionBackend` (`System.Agents.SessionStore`): files, SQLite, or
several places at once; `agents-postgres` adds Postgres. The database that
`withHost` opens also keeps what goes with sessions: deferred tool calls, mail,
watches, stored agents and sandboxes. See [sessions.md](sessions.md) and
[agents-server.md](agents-server.md).

## Core Types

### Base Types (`System.Agents.Base`)

```haskell
-- Unique identifiers
newtype AgentId = AgentId UUID
newtype ConversationId = ConversationId UUID
newtype StepId = StepId UUID

-- Agent configuration
data Agent = Agent
    { slug :: Text                    -- Unique identifier
    , apiKeyId :: Text                -- Reference to API key
    , apiKeyParam :: Maybe Text       -- Or the session parameter a person types the key in
    , flavor :: Text                  -- LLM provider (openai, etc.)
    , modelUrl :: Text                -- API endpoint
    , modelName :: Text               -- Model identifier
    , announce :: Text                -- User-facing description
    , systemPrompt :: [Text]          -- System instructions
    , toolDirectory :: Maybe FilePath -- Path to tools
    , mcpServers :: Maybe [McpServerDescription]
    , extraAgents :: Maybe [ExtraAgentRef]
    , builtinToolboxes :: Maybe [BuiltinToolboxDescription]
    -- and more: runLimits, budget, compaction, sessionSandbox, parameters...
    }
```

### OS Types (`System.Agents.OS.Core`)

```haskell
-- Entity IDs, a newtype for each kind
newtype AgentId = AgentId EntityId
newtype ToolboxId = ToolboxId EntityId
newtype ConversationId = ConversationId EntityId

-- Agent components
data AgentConfig = AgentConfig
    { agentName :: Text
    , agentModel :: ModelConfig
    , agentSystemPrompt :: Text
    , agentToolboxBindings :: [ToolboxBindingSpec]
    }

data AgentState = AgentState
    { agentStatus :: AgentStatus
    , agentCurrentConversation :: Maybe ConversationId
    , agentCreatedAt :: UTCTime
    }
```

## Agent Tree System

The `AgentTree` module manages multi-agent hierarchies and handles agent discovery, reference validation, and cycle detection.

### Tree Structure

Agents form a directed graph where:
- **Parent-child edges**: Agent files found in the tool directories (`toolDirectory`, and the directories of `bashToolboxes`)
- **Extra reference edges**: Explicit references via `extraAgents`

An agent gets one tool for each helper, over either kind of edge. Where both lead to the same file, the reference holds. A file is one agent, however its path is written (`..`, a symbolic link).

```
┌─────────────┐
│  root-agent │
└──────┬──────┘
       │
   ┌───┴───┐
   ▼       ▼
┌──────┐ ┌──────┐
│tool-a│ │tool-b│
└──┬───┘ └──────┘
   │
   ▼
┌──────┐
│sub-1 │
└──────┘
```

### Subagent Wiring

Each loaded agent holds its tools in a `TVar`. Once every agent is created, `wireAgentTools` adds to each one a tool per helper agent:

```haskell
wireAgentTools ::
    Props ->
    AgentConfigGraph ->
    Map AgentSlug OSAgentNode ->
    (AgentSlug, AgentConfigNode) ->
    IO [LoadingError]
```

## Conversation Flow

```
┌─────────────┐     ┌─────────────┐     ┌─────────────┐
│   User      │────>│   Session   │────>│    LLM      │
│   Input     │     │   (turns)   │     │   (tools)   │
└─────────────┘     └──────┬──────┘     └──────┬──────┘
                           │                     │
                           │    ┌─────────────┐  │
                           └───>│ Tool Call   │<─┘
                                │ Execution   │
                                └──────┬──────┘
                                       │
                           ┌───────────┴───────────┐
                           ▼                       ▼
                    ┌─────────────┐        ┌─────────────┐
                    │  Bash Tool  │        │  MCP Tool   │
                    └─────────────┘        └─────────────┘
```

## Tool Registration

Tools are registered with the LLM via the `ToolRegistration` type:

```haskell
data ToolRegistration = ToolRegistration
    { innerTool :: Tool ()                        -- What the tool is, and how to run it
    , declareTool :: ToolDescription              -- Name, text and parameters the model sees
    , findTool :: ToolCall -> Maybe (Tool ToolCall) -- The tool, if the call is for this one
    , toolActivation :: Maybe Activation          -- When the tool is offered to the model
    }
```

### Tool Sources

1. **Script tools**: Executables in the tool directories
2. **MCP servers**: Tools listed by each server
3. **OpenAPI and PostgREST toolboxes**: REST API operations, from the API's spec
4. **Builtin toolboxes**: `SqliteToolbox`, `SystemToolbox`, `DeveloperToolbox`, `LuaToolbox`, and `DeclaredToolbox` for tools whose calls something else answers
5. **Skills**: Instructions and scripts from skill sources
6. **Helper agents**: Other agents exposed as callable tools
7. **IO tools**: Haskell functions, the framework's own or those of a program that embeds agents

See [tools.md](tools.md).

## Libraries and executables

`agents.cabal` builds several components:

| Component | Source | Contents |
|---|---|---|
| `agents-lib` (public library) | `src/` | The core: agents, tools, sessions, storage, the OS layer, the MCP stdio server, CLI commands other than the TUI. No terminal-UI dependencies. |
| `agents-postgres` (public library) | `postgres/` | Session and continuation stores in Postgres, for `withHostStores`. Kept apart so that `agents-lib` does not need libpq. |
| `agents-tui` (public library) | `tui/` | The terminal UI (`System.Agents.TUI.*`, `CLI.TUI`, `CLI.Config`, `CLI`), on brick and vty. |
| `agents-exe` | `app/` | The command-line tool, on both libraries. |
| `agents-server-internal`, `agents-server` | `examples/agents-server/` | The HTTP server (wai, warp). See [agents-server.md](agents-server.md). |
| `agq`, `durable-workflow-demo` | `agq/`, `examples/durable-workflow-demo/` | Other executables. |

Programs that embed agents depend on `agents-lib` only.

## Module Dependencies

The main ones; names are under `System.Agents`.

```
Main (app/)
  ├── CLI.OneShot            run
  │     └── OneShot
  │           ├── AgentFactory
  │           └── Session.Loop
  ├── CLI.McpServer          mcp-server
  │     └── MCP.Server
  │           ├── AgentFactory
  │           └── Session.Loop
  ├── CLI.TUI                tui
  │     ├── Host, Host.Runner, Host.Client (RunnerClient)
  │     └── TUI.Core
  └── AgentsServer.*         serve (examples/agents-server/)
        └── Host, Host.Runner, Host.Client (RunnerClient)

Host.Runner
  ├── Host                   loaded agents, the database and its stores
  ├── AgentFactory
  ├── Session.Step, Session.Async.Engine
  └── OS.Events

AgentFactory                 buildAgent: a loaded agent becomes a runnable one
  ├── AgentTree
  │     ├── Base, FileLoader
  │     ├── AgentTree.ToolLoader
  │     ├── ToolRegistration
  │     └── OS.Core
  ├── Session.OpenAI, LLMs.OpenAI
  └── ToolPortal

Session.Loop
  └── Session.Step
        └── OS.Conversation.ToolCalls

OS Layer
  ├── OS.Core
  │     ├── OS.Core.Types
  │     └── OS.Core.World
  ├── OS.Agents, OS.AgentTree, OS.AgentHandle
  ├── OS.Events
  ├── OS.Conversation
  │     ├── OS.Conversation.Types
  │     ├── OS.Conversation.Lineage
  │     └── OS.Conversation.ToolCalls
  ├── OS.Resources
  │     ├── OS.Resources.Types
  │     ├── OS.Resources.Sqlite
  │     ├── OS.Resources.Lua
  │     └── OS.Resources.Http
  ├── OS.Concurrent
  │     ├── OS.Concurrent.Types
  │     └── OS.Concurrent.Locks
  └── OS.Security.FileScope
```

## Key Design Decisions

1. **STM for Concurrency**: Tool reloading and subagent wiring use STM for thread-safe updates
2. **ECS Pattern**: Enables flexible composition and powerful queries
3. **Explicit Resource Management**: Predictable cleanup with explicit scopes
4. **Newtyped IDs**: Type safety for entity IDs without runtime overhead
5. **Type Erasure**: `Any` for heterogeneous storage with safe casting via Component typeclass
6. **Tracer Pattern**: All side effects are traced for observability
7. **Two-Phase Initialization**: Agent shells created first, then wired together to support cycles

## Tradeoffs

1. **ECS Complexity**: Adds indirection but enables powerful queries and flexible composition
2. **STM Overhead**: Slight performance cost for composability
3. **Storage Overhead**: Component storage uses more memory than direct fields but enables dynamic extension
4. **Type Erasure**: Using `Any` requires careful casting but enables heterogeneous storage

