# Agents - AI Agent Framework

A Haskell-based framework for building and orchestrating AI agents with support for multi-agent hierarchies, tool systems, and LLM integrations.

## Overview

The Agents framework provides a complete infrastructure for:

- **Agent Definition**: JSON-based agent configurations with system prompts, tool directories, and LLM settings
- **Multi-Agent Orchestration**: Hierarchical agent trees with parent-child relationships and cross-agent references
- **Tool System**: Extensible tool registration with support for bash scripts, MCP servers, and OpenAPI integrations
- **Session Management**: Persistent conversation sessions with turn-based interactions
- **Durable Workflows**: Asynchronous, resumable execution with deferred tool calls and isolated deployments
- **Multiple Interfaces**: CLI, TUI (Terminal UI), MCP server, and an HTTP server

## Quick Start

### Installation

```bash
# Build the project
cabal build

# Run the durable-workflow demonstrator (no API key needed)
cabal run durable-workflow-demo

# Run tests
cabal test
```

### Creating an Agent

Create an `agent.json` file:

```json
{
  "tag": "OpenAIAgentDescription",
  "contents": {
    "slug": "my-agent",
    "apiKeyId": "openai",
    "flavor": "OpenAIv1",
    "modelUrl": "https://api.openai.com/v1",
    "modelName": "gpt-4",
    "announce": "A helpful assistant",
    "systemPrompt": ["You are a helpful assistant."],
    "toolDirectory": "tools",
    "mcpServers": [],
    "extraAgents": []
  }
}
```

### Running the Agent

```bash
# Check agent configuration
agents-exe check --agent-file agent.json

# Run in one-shot mode
agents-exe run --agent-file agent.json --prompt "Hello!"

# Start interactive TUI
agents-exe tui --agent-file agent.json

# Start MCP server
agents-exe mcp-server --agent-file agent.json
```

## Configuration

### API Keys

Store API keys in `~/.config/agents-exe/secret-keys`:

```json
{
  "keys": [
    {"id": "openai", "value": "sk-..."},
    {"id": "openrouter", "value": "sk-..."}
  ]
}
```

An agent whose `apiKeyId` is not in the file does not load. For an endpoint
that needs no key, set `"apiKeyId": ""`.

### Project Configuration

Create `agents-exe.cfg.json` in your project root:

```json
{
  "agentsDirectories": ["./agents"],
  "agentsFiles": ["./main-agent.json"],
  "agentsLogs": {
    "logJsonHttpEndpoint": "http://localhost:8080/log",
    "logJsonPath": "./logs/agents.json",
    "logRawPath": "./logs/agents.log"
  }
}
```

## Project Structure

```
agents/
├── app/                      # Application entry point
│   └── Main.hs              # CLI argument parsing and command routing
├── examples/                # Runnable example programs
│   └── durable-workflow-demo/
│       └── Main.hs          # Self-contained durable workflow demonstrator
├── src/
│   └── System/Agents/
│       ├── Base.hs          # Core types (Agent, AgentId, ConversationId)
│       ├── AgentFactory.hs  # Turns a loaded agent into a runnable one
│       ├── Host.hs, Host/   # The session runner, for the TUI and the HTTP server
│       ├── AgentTree.hs     # Multi-agent hierarchy management
│       ├── Session/         # Session management
│       ├── Tools/           # Tool system
│       ├── MCP/             # Model Context Protocol
│       ├── CLI/             # Command implementations
│       └── FileLoader/      # File loading utilities
├── tui/                     # Terminal UI
├── documentation/           # Documentation
└── test/                    # Test suite
```

## Key Features

### Multi-Agent Hierarchies

Agents can reference other agents via:
- **Tool Directory**: Child agents in a subdirectory
- **Extra Agents**: Explicit references via `extraAgents` field

### Tool Types

1. **Bash Tools**: Executable scripts in the tool directory
2. **MCP Tools**: Model Context Protocol servers
3. **OpenAPI Tools**: REST API endpoints via OpenAPI specs
4. **IO Tools**: Haskell-based tool implementations

### Session Persistence

Sessions are automatically saved and can be resumed:

```bash
# Go on with a session
agents-exe run --agent-file agent.json --session-file session.json -p "And then?"

# Print session history
agents-exe session-print session.json
```

### Durable Workflows

Turns can pause mid-execution, persist, and resume when external results
arrive:

```bash
# Pause after one async step
agents session pause <session-id> --agent-file agent.json

# List deferred calls
agents session pending <session-id>

# Inject an external result
agents session complete <token> result.json

# Resume until completion or next yield
agents session resume <session-id> --agent-file agent.json
```

See [Durable Workflows How-To](durable-workflows-howto.md) for a full walkthrough,
including a runnable mock-LLM demonstrator.

## Documentation

- [Architecture](architecture.md) - Layers, agent tree, OS model
- [OS Model API](OS-API.md) - The entity and component types under `System.Agents.OS`
- [Tool System](tools.md) - Tool registration and execution
- [MCP Protocol](mcp.md) - Model Context Protocol integration
- [Session Management](sessions.md) - Session lifecycle and persistence
- [Session Sandboxes](session-sandboxes.md) - A podman container per session, snapshotted when idle, restored on resume
- [Budgets](budgets.md) - Limits of one run in the agent file (`runLimits`), and optional buckette budgets for a fleet of agents
- [Agent Templates](agent-templates.md) - Write an agent file as a tramaj program: shared sandboxes and toolboxes, values picked by the operator
- [Parameters, Bindings & Narrowing Sub-Agents](parameters-and-bindings.md) - Bind tool arguments to declared parameters, keep secrets out of the model, and narrow sub-agents at call time
- [Durable Workflows How-To](durable-workflows-howto.md) - Resumable async execution
- [agents-server](agents-server.md) - Agents over HTTP: sessions, events, OpenAPI, and a chat page
- [Example: Summarize Web Pages](web-summarizer.md) - An agent that reads a list of links, run on a schedule by projectz
- [Asynchronous Tool Calls](async-tool-calls.md) - Background tool calls, progress and cancellation
- [Terminal UI](tui.md) - TUI interface
- [CLI Reference](cli-commands.md) - Command reference
- [Export/Import](export-import.md) - Removed; what to use instead
- [File Loader](file-loader.md) - File loading utilities

## Architecture Overview

```
┌─────────────────────────────────────────────────────────────┐
│                        CLI / TUI / MCP                       │
└──────────────────────┬──────────────────────────────────────┘
                       │
┌──────────────────────▼──────────────────────────────────────┐
│                      AgentTree                               │
│         (multi-agent hierarchy management)                   │
└──────────────────────┬──────────────────────────────────────┘
                       │
┌──────────────────────▼──────────────────────────────────────┐
│                    AgentFactory                              │
│         (a loaded agent becomes a runnable one)              │
└──────────────────────┬──────────────────────────────────────┘
                       │
        ┌──────────────┼──────────────┐
        ▼              ▼              ▼
┌──────────────┐ ┌──────────┐ ┌──────────────┐
│   Session    │ │  Tools   │ │     LLM      │
│  Management  │ │  System  │ │  Integration │
└──────────────┘ └──────────┘ └──────────────┘
```

## Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes
4. Run tests: `cabal test`, and build what it skips: `cabal build all --enable-benchmarks -ftui-e2e`
5. Submit a pull request

## License

See the project LICENSE file for details.

