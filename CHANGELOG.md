# Revision history for agents

## 0.2.0.0 -- Unreleased

### Breaking Changes

#### Session introspection: the default scope finds the sessions around the one that asks
- **Agents get access that they are configured for but never had.** With any `SessionIntrospectionScope` but `all`, `subtree` (the default) included, `search-sessions`, `read-session` and `get-session-stats` found nothing, as the toolbox didn't know which session was asking. They now give the session itself, those it comes from and those that come from it, as the scope says
- **What to check:** agent files with these capabilities and no scope, or a scope other than `all`:
  - a helper can read the conversation of the session that called it, and theirs in turn. It counts like the session a fork was made from. `children-only` leaves it out
  - who may write to a session, a session token's holder included, can have its agent read that session's parents and children
- `parents-only` and `children-only` follow parents of parents and children of children, as documented. On a server, these three scopes stay within one owner
- **Breaking:** with these scopes, `list-sessions` lists the same sessions and no others. On a server it listed the ids and the status of every session, of every owner. An agent that needs that says `"SessionIntrospectionScope": "all"`
- **What to check:** `read-session` with `include_tool_responses` gives what the tools answered, the first 500 characters of each, with every scope. It only named the tools. This is what `SessionIntrospectionIncludeToolOutputs` is documented for, with `true` as its default, but nothing read it. Write `false` to get the names only
- Not changed: the scope `all` reaches the sessions of every owner of a server. The documentation now says so. The tools' answers of another owner's session are not given out
- **Fixed:** the turns that `read-session` returns have their number in the session: with an `offset` or `take_n` they were numbered from 1. After "Turn 20", `offset` 20 goes on
- **Changed:** an id that isn't one, is unknown or is out of scope is an error of the tool, which says what can be read; a store that can't be read is one too. They were results with an `error` field: a Lua script that looked at it gets the error as for any other tool
- `list-sessions` has `isCurrent` and `scope`, lists at most `SessionIntrospectionMaxResults` sessions with live ones included, and counts each once. In `agents-exe run`, a detached helper is listed under the id that its parent was told
- Reading the stored sessions may take 30 seconds (it was 5): to find what comes from a session, each stored one is looked at
- In `agents-exe run`, the session file of a helper has a new field, `parentSessionId`. Files from before don't have it, so these helpers are not found
- See documentation/tools.md (Session Introspection Capabilities)
- Library: `SessionCatalog.catFamily`, `SessionFamily`, `SessionNode`, `emptyCatalog`, `storeSessionBelow`; `SystemToolbox.Lineage`, new; `SessionIntrospectionConfig` has `introspectionAsking` and `introspectionLive` instead of `introspectionCurrentSessionId`, `introspectionCurrentForkedFrom` and `introspectionAskedFrom`; `getListSessionsInfo` and the like return a `QueryError`; `isParentSession`, `canAccessSession` and the like, and `Mail.mergeLiveSessions`, are gone; `AgentDeps.adParentSession`

#### SQLite versioned toolbox: a promote is safe for the other programs that use the file
- **Fixed:** `sqlite_{name}_promote` copied a file over `basePath`. When another program had it open in WAL mode, or had left a `-wal` file, every read after that was "database disk image is malformed", or gave the old content, and promote answered with success. A program that had it open in another journal mode went on in the deleted file, and its writes were lost. The content is now replaced in one SQLite transaction: other programs go on with the new content, and a crash leaves the old or the new one
- **Breaking:** a promote is an error, and changes nothing, when `basePath` has changes that the version doesn't have: written by another program since the version was taken, or promoted by another session. They used to be lost without a word. **What to change:** prompts that let several sessions promote from the same start. The error tells the agent to make its changes again with `restore_from: {"original": true}`, and promote that. A session can still promote several times, and go back to an earlier version of its own
- **Breaking:** a version made by an earlier release can still be read and continued, but not promoted, as it isn't known whether `basePath` changed since. **What to change:** promote what you want to keep before the update, or make the changes again from the original
- **Breaking:** a promote is an error when `basePath` was deleted; it was created again. It is also one when `PRAGMA integrity_check` finds a problem in the version or can't check it (a collation or an SQL function that only another program defines), or another program keeps the file locked for 5 seconds
- **Fixed:** a version was copied file by file without a lock, so a write of another program in between could give a mixed copy. It is now of one moment, with what is in the `-wal` file
- `basePath` stays the same file, with its owner, permissions and links; a promote used to replace it. A promote no longer switches it to WAL mode
- See documentation/tools.md (Promoting a snapshot)
- Library: `SqliteToolbox.Versions`, new; `SqliteToolbox.copyDatabaseWithWAL` and `copyFileIfExists` are gone

#### `serve`: a message posted while the last answer is written gets its answer
- **Fixed:** a message that came while the model was writing its last answer was accepted with `202` and never answered: the session went `idle` and the message stayed unread, often also after the next message. It now starts the next run when the one that is going ends on its answer. Several such messages are read by one run
- **What to check:** clients that post with `run: "until_blocked"` (the default) during a run, for information only: each such message can now cost a run of its own. Post it with `run: "none"`, which starts nothing. An interrupt (`interrupt: true`) is a message too
- **What to check:** clients that take `run.stopped` with `idle` for the end: a `run.started` can follow. With `wait=true` the answer comes when no run is going any more; the last turn is then the answer to the last message
- **What to check:** a message posted with `run: "none"` or `"step"` during a run starts nothing when that run ends. The run may still read it, as before, and the next one does
- Nothing starts after a run that failed, was paused (also by a budget or a limit), cancelled or stopped, that waits for a tool's answer, or in `step` mode. When a required parameter or the LLM key is missing, the session stays `idle` and its `status_detail` says so
- `params` given with such a message are used for the run it starts. They were ignored
- After a crash between the last answer and the end of its run, such a message starts its run when the server is back
- A helper called for its answer (`return`) gives its caller the answer to the call; a message somebody wrote to the helper meanwhile is answered after that
- **Fixed:** mail that was unread when a run started was read only after a tool call, and not at all when the model called none. A run now reads it at its start, with the message or the turn it starts on
- **Fixed:** a session paused or stopped while a message was unread could not go on: each `resume` paused or stopped it again, since the request was still in its mailbox beside the message. It is now taken out once it is carried out, and the next run reads the message
- The web UI shows messages that aren't read yet under the conversation. They disappeared at the next redraw. Its **Interrupt** button no longer causes an answer to "(interrupted by user)" when it comes too late to interrupt anything
- The terminal UI's interrupt is such a message, and gets its answer in the same way
- See documentation/agents-server.md (A message posted during a run)
- Library: `Envelope.envStartsRun` and `Outgoing.outStartsRun`, new; `startsRun` in an envelope's JSON

#### A service's mail is in the next run's first request also after `cancel-attached`
- **Fixed:** control mail on a session without a run (`POST .../cancel-attached`, `cancelCalls`, `cancelAllAttached`) kept the other unread mail, such as the events of a service tool, out of the first request of the next run: the model read it one request later, or not in that run at all when it answered at once
- **Documentation corrected:** a service's mail on an idle session starts no run. documentation/binary-tool.md said that it wakes the session with `tool` in `wakeOn`; it never did, and `tool` has no effect there. The behaviour hasn't changed. The guide now says when the model reads this mail, and how an agent can wait for it
- See documentation/binary-tool.md (When the model reads a service's mail) and documentation/agents-server.md (Waking)

#### `serve`: one `resume` is enough after any number of pause requests, and a pause is not lost
- **Fixed:** a pause asked for while the session had no run (it was paused already, for example) stayed in its mailbox, and the next `resume` was paused again before it did anything. A `resume` is now over with every pause request that came before it, also after a restart, or when the server died before the run acted on the request. A session that an earlier version left so goes on at the first `resume`
- **Fixed:** a pause or a `stopRun` that came while the run waited for a background call was lost: the run read past it when the call ended, and went on. The run now stops there, with the call's result in the session, and the model is asked at the next `resume`
- **What to check:** clients that pause a session with no run and then call `resume`, for the session to be `paused`. That `resume` now runs it
- Not changed: a pause asked for with no run going still pauses the run that a message or a tool's answer starts. A `resume` drops pause requests only: messages, results, `stopRun` and cancel requests stay. One that is refused drops nothing
- See documentation/agents-server.md (API reference, `pause`)

#### System toolbox: a command that takes too long is stopped
- **Breaking:** `execute-command` stops a command after 30 seconds, or after what the call asks for (next entry), with the processes it started. It used to answer "Command execution timed out" but let the command run to its end, and answered only then, without its output. A model that saw this ran the command again, and its effects came twice
- **What to change:** commands that need longer than a call can ask for. They can run in the background with their output in a file, `./build.sh > build.log 2>&1 &`, and go on after the call. A background command without the redirection is waited for, as before, and now stopped at the limit
- The error says that the command was stopped, that what it did is not undone, how to run a longer one, and what it had printed. The model reads about the limit before its first call
- See documentation/tools.md (Execute-Command Capability)
- Library: `SystemToolbox.executeCommandWithin`, `commandTimeoutSeconds`; `Bash.stopProcessGroup`, `killGraceMicros`

#### System toolbox: the model can give a command more than 30 seconds
- `execute-command` takes an optional `timeout_seconds`. Without it the limit is 30 seconds, as before
- **What to check:** in an agent file that says nothing, a call can now ask for up to 300 seconds, as it can for `wait`. To keep every command to 30 seconds, write `"MaxCommandTimeoutSeconds": 30` in the system toolbox's `contents`
- **New settings** of the system toolbox: `CommandTimeoutSeconds`, the limit of a call that doesn't say (default 30), and `MaxCommandTimeoutSeconds`, the most a call can ask for (default 300). In templates, `commandTimeoutSeconds` and `maxCommandTimeoutSeconds`. What the model reads has the agent's own numbers
- **What to check:** `timeout_seconds` was ignored in a call of `execute-command`; it now counts. 0, a negative number, a string and more than the maximum are errors that say what is accepted, and nothing is run
- The error at the limit says how to ask for more, up to the maximum
- At the limit, and when the call is cancelled, what the command runs under `timeout` or `setsid` is stopped too. It went on
- From a Lua script, a command is stopped half a second before the script's `MaxExecutionTimeSeconds` and the script gets an error that says so; it ended with the script. A `timeout_seconds` the script has no time for is refused
- The messages of `asyncCallTimeoutSeconds` and of a `timeout` decorator name the setting
- `timeout_seconds` is described only for the capabilities that are enabled
- See documentation/tools.md (Execute-Command Capability)
- Library: `SystemToolbox.executeToolboxCommand` takes the script's deadline and the seconds asked for; `waitExample` takes the limits; `CommandLimits`, `toolboxCommandLimits`, `maxCommandTimeoutSeconds`, new; `SystemToolboxDescription` has two more fields

#### Bash tools are looked for beside the agent file
- **Breaking:** a relative path in `toolDirectory` and `bashToolboxes` (directories, single tools, a capability's backends) starts from the directory of the agent file that has it. It started from the working directory for the bash tools, and from the agent file's directory for the agent files in the same directory. So an agent now has its tools wherever the command is started, and a helper in another directory has the tools beside its own file
- **What is found from the working directory is still used, with a warning** that shows the path to write. Paths such as `"qa-agent/tools"`, written for a start from a project's root, go on working. With a directory in both places, the agent has the tools of its own, and those of the other are added
- **What to check:** agents with bash tools at the same relative path in both places. When two tools have the same name, the agent now uses its own; so it does for a `SingleTool` or a backend that is in both places. Loading warns about each. Such an agent is also offered the tools beside its file, which it wasn't when started elsewhere: they must load (an executable there that isn't a tool keeps the agent from loading), and their directory is mounted in its session sandbox
- **The repository's own agents** (`agents/`, `demo-agents/`, `qa-agent/`) have their paths written this way: no more warnings when started from the repository's root, and their tools are found from elsewhere too. The databases in `./resources` that some of them use still start from the working directory. **What to check:** a copy of one of these files needs the tools at the same place from the copy, for example `tools/bash` beside `demo-agents/workbench-ubuntu/agent.json`; and a program from before this change no longer finds the tools from the repository's root
- **Fixed:** a tool directory that doesn't exist ended the command with `getDirectoryContents:openDirStream: does not exist`. The message now names the agent, the field and the two places tried. When tools of a directory don't load, it names them and says why; it was "Failed to load some bash tools", and a backtrace for a file that can't be started
- **Fixed:** `init --agent-file somewhere/agent.json` also created an empty tool directory in the working directory
- `tui` prints the warnings about the agents it loads, before it opens the screen
- Not changed: where a tool runs, `skillSources` (from the working directory), and agents stored on a server
- See documentation/advanced-configuration.md (Paths of Tools)
- Library: `AgentTree.ToolPaths`, new; `BashToolbox.isRelative` is gone; `BashToolbox` sources take absolute paths

#### SQLite toolbox: what a call sets on its connection ends with the call
- **Breaking:** on a `SqliteReadWrite` toolbox, a temporary table (view, trigger) or an `ATTACH` is there only for the statements of the same call, and `last_insert_rowid()` and `changes()` are 0 at the start of a call. **What to change:** prompts that tell the agent to use one of these in a later call. Send the statements in one call, use an ordinary table and drop it, or end an `INSERT` with `RETURNING id`. The tool's description says so to the model. A `SqliteVersioned` toolbox always worked this way
- **Fixed:** all calls of all sessions shared one connection, so `PRAGMA query_only = ON` in one call made every later write fail, in every session, until the program ended. An `ATTACH`, a temporary table and any other `PRAGMA` stayed on in the same way. Each call now has a connection of its own
- **Breaking:** `PRAGMA hard_heap_limit`, `soft_heap_limit`, `temp_store_directory` and `data_store_directory` with a value are refused, on a versioned toolbox too: they hold for the whole program, its own databases included
- **Breaking:** when the database file is deleted while the agent is loaded, calls are errors that say so. They went on in the deleted file, and what they wrote was lost. A file put in its place (a restored backup) is now used from the next call on
- The journal mode is set to WAL when the agent is loaded, and a call that changes it is not overruled. A `:memory:` database still keeps its content from call to call, now up to 1 GiB
- See documentation/tools.md (What ends with a call)
- Library: `SqliteToolbox.Toolbox.toolboxDirectDb` is gone, `toolboxInMemory` is new; `ReadOnly.withGuard` takes an `Allowed`

#### Helper agents: one found in a tool directory is offered, and each is offered once
- **Breaking:** an agent gets a `prompt_agent_<slug>` tool for every agent file in its `toolDirectory`, or in a directory of its `bashToolboxes`, as the documentation says. It got none, unless another agent (or a second directory) led to the same file
- **What to check:** agents with agent files (`.json`, `.tramaj`) in these directories. Their model is now offered these helpers and may call them, with the helpers' own tools; each one is also a tool more in every request. `agents-exe check --agent-file agent.json --tools list` lists an agent's tools. To keep an agent file from being offered, move it out of the directory. These files were loaded before too, so one with a mistake already kept the agent from loading
- **What to check:** such a helper now counts as a helper everywhere: its tools' directories are mounted in the agent's session sandbox (and are subject to `--session-sandbox-allow-mount` and `--session-sandbox-no-host-mounts`), and the server lists it among the agent's helpers
- **Fixed:** a helper that two agents reference in `extraAgents` was offered twice to one of them, as two tools of one name, which many providers refuse. The same for two agents that reference each other. It's offered once, and the reference's `with` always applies; one of the two tools was without it
- A helper that is both in a tool directory and in `extraAgents` is offered once, as the reference says (`with`, `narrowable`, `call-modes`, `sandbox`)
- **What to check:** an agent that references itself is offered itself once, as before, but the reference's `with` now applies to these calls too, and is checked when the agent loads. It was ignored
- No tool changes its name. The helpers of an agent stored on a server are those of its `extraAgents`, as before; one listed twice there is offered once
- See documentation/advanced-configuration.md (Helpers in a tool directory)
- Library: `AgentTree.AgentConfigNode.nodeChildren` holds no agent that `nodeExtraRefs` names

#### Helper agents: narrowing is off unless the agent file asks for it
- **Breaking:** an agent's model is no longer offered `bindings`, `with` and `as` on its helpers' tools (`prompt_agent_...`), nor `describe_agent` and `derive_agent`. They were in every request of every agent with a helper; without them the tool list of an agent with three helpers is 1,189 bytes instead of 5,028, about 1,030 tokens less with a Qwen3.6-35B
- **What to write to keep them:** one line in the file of the agent that calls the helpers, `"narrowableHelpers": true`. For a single helper, `"narrowable": true` in its `extraAgents` reference. The same holds for an agent stored on a server. The helpers' own files need nothing
- **Who needs it:** agents whose prompt tells the model to fix a helper's tool arguments, to fill a helper's parameters in the call, or to use `describe_agent` or `derive_agent`. `agents-exe check` warns about an agent that names these two tools, or whose helper has a required parameter that nothing fills. A call that still passes one of the arguments, or calls one of the two tools, is refused with a sentence that names the setting
- An agent that sets `narrowableHelpers` or `narrowable` behaves as before, both ways. The arguments that the files bind (a reference's `with`, `bindings`) are not concerned
- A binding that an agent further up addressed at a helper's helper still applies when the agent between them says nothing. With `false` it stops there, as before
- A session that began with narrowing on goes on, with the shorter tool list from its next turn
- See documentation/parameters-and-bindings.md (Switching narrowing on)
- Library: `Base.HelperNarrowing`, which `Base.resolveNarrowable` returns and `HelperRef.hrNarrowable` holds (both were `Bool`); `Check.narrowingNeeds`

#### Lua toolbox: values in the order the script returns them, and what it prints in the result
- **Breaking:** `return 1, 2, 3` gives `[1, 2, 3]`; it gave `[3, 2, 1]`. So `return http.get(url)` on a refused host gives `[null, "Host not in allowed list: ..."]`, as Lua has it. Same for `tools.call` on a Lua tool. A script that returns one value, or a caller of such a script, has nothing to change
- **Breaking:** when a script prints, the result is `{"values": [...], "printed": "..."}` instead of the array alone. A script that prints nothing gives the array, as before. After an error, the message is followed by what the script had printed. At most 16 KiB are kept, from the start and the end
- **Fixed:** `print`, `io.write`, `io.stdout`, `io.stderr` and `warn` wrote to the process's own output, which under `mcp-server` is the protocol's stream, and `io.close()` closed it for the whole process. They no longer reach it
- **Fixed:** returning a function gave the text of another value, and garbled the values and table fields next to it
- See documentation/tools.md (Lua toolbox, Tool Naming)
- Library: `LuaToolbox.executeScriptWithin` also returns what the script printed; `LuaToolbox.maxPrintedBytes`

#### Lua toolbox: `text.gsub` and `text.find` refuse a pattern instead of finding nothing
- **Breaking:** these two take exact text but are named like Lua's functions, so a script that gave them a pattern got its text back unchanged, without a word: `text.gsub('search-1.log', '-.*$', '')` gave `search-1.log`. They now compare the two readings. When exact text and Lua pattern give the same result, that is the result; when they differ, the call is an error that shows both calls: `string.gsub(s, '-.*$', '')` for the pattern, `text.gsub(s, '-.*$', '', nil, true)` for the exact text
- **What to change:** calls whose search text has one of `^$*+?.([%-` (or whose replacement has a `%`), if they mean exact text: add `true` as the last argument, `text.gsub(s, old, new, nil, true)` and `text.find(s, sub, 1, true)`. `text.gsub('a.b', '.', ',')` is now an error; `text.gsub('a.log', '.log', '')` and `text.gsub('a-b', '-', '+')` work as before. Every other text works as before. Nothing is ever replaced differently without an error
- **Breaking:** `text.gsub` takes `plain` as its fifth argument, for exact text. `text.find` starts at its third argument, and `text.gsub` stops after as many replacements as its fourth, as Lua's do; both were ignored. A function or a table as the replacement works as in `string.gsub`; it was turned into a text such as `function: 0x...`. A missing argument, or a table as the text, is an error; it was read as the text `nil` or `table: 0x...`
- **Fixed:** `text.sub` with a start of 0, or before the beginning, gave an empty text. It starts at the beginning, as `string.sub` does
- The tool description no longer lists `text.gsub`, and sends the model to `string.gsub` for replacing
- See documentation/tools.md (Exact text and patterns)

#### Lua toolbox: http options that would be ignored are refused, and extra arguments are ignored
- **Breaking:** `http.get`, `http.post` and `http.request` refuse an option they do not know, options or headers that are not a table with names, and a table as the body. They answer `nil` and a message that shows the right call, and send nothing. Such options were dropped without a word: `http.post(url, body, {["Content-Type"] = "application/json"})` sent the request without the header. A script that passes an option such as `timeout`, which never did anything, must drop it
- **Fixed:** the module functions of one argument read the last one they were given: `json.encode(value, 2)` gave `2`, and `json.encode(value, {indent = true})` gave `{"indent":true}`. They now ignore the others, as Lua's own functions do; so do `time.format` and `time.diff`
- The tool description's example reads a SQLite query's rows and a script tool's JSON when those tools are allowed. It also says where headers go, that the `text` functions take exact text and what to use for patterns, and that Lua has no `continue`. From upkeep sweep #3, with a 35B model
- See documentation/tools.md (Lua Standard Library Modules)
- Library: `LuaToolbox.Modules.Http.parseOptions` takes the usage and the other option names, and returns the reason for a refusal

#### `init` without an agent file to write refuses, and asks for `--agent-file`
- **Breaking:** `agents-exe init` without `--agent-file` exits 1 when no `agents-exe.cfg.json` applies, or when it names no agent. The message shows the command to run, `agents-exe init --agent-file agent.json`, and nothing is written: no config directory, keys file or example agents. It used to pick one of the example agents in `~/.config/agents-exe/default`, print `Note: AgentFilePreExists` and exit 0 without writing an agent
- With an `agents-exe.cfg.json` that names agents, `init` still takes the first one, and leaves a file that exists as it is
- `--help` says what `--agent-file` defaults to (it said `agent.json`) and what `init` does
- Library: `ConfigLoader.projectAgentFiles`, `Initialize.missingAgentFileMessage`

#### SQLite toolbox: a read-only one can't write, and can be asked with `PRAGMA table_info`
- **Fixed, data loss:** `SqliteReadOnly` went by the first word of a statement, on a connection that could write. `WITH x AS (SELECT 1) DELETE FROM t` was run and deleted rows; so did `WITH ... UPDATE`, `WITH ... INSERT` and `WITH ... REPLACE`. The file is now opened read-only, and SQLite says of each statement whether it only reads. Also refused: temporary tables, `ATTACH`, `VACUUM INTO`, `load_extension`, and pragmas that set something
- **Fixed, data loss:** the same `WITH ... DELETE` on a `SqliteVersioned` toolbox changed the `basePath` file, or an earlier version, in place. It now makes a new version, as any write
- **Breaking:** a missing file of a `SqliteReadOnly` toolbox is an error, and the agent doesn't load. The toolbox created an empty database there, so a wrong path looked like a database without tables. **What to do:** correct the path, or create the database first
- Reads that were refused now run: `PRAGMA table_info(t)`, `index_list`, `foreign_key_list` and others, `EXPLAIN`, `VALUES`, and a `SELECT` after a comment. A refusal says what was refused and what works. The tool's description names `PRAGMA table_info(t)`
- Opening a read-only toolbox no longer switches the database to WAL mode, which wrote to it, nor does a read of a versioned one. A file without write permission works in every journal mode; it loaded only in WAL mode
- A versioned toolbox no longer copies the database for a call that only reads, such as `PRAGMA table_info(t)`. `PRAGMA user_version` still makes a version and answers with its handle, as the tool's description says
- A database that a program left in the middle of a transaction (a `-journal` file beside it) can't be read until something that may write opens it
- See documentation/tools.md (Read-only toolboxes)
- Library: `SqliteToolbox.SqlOperation`, `classifyQuery` and `isWriteOperation` are gone, `runCall` takes an `Access`; new module `SqliteToolbox.ReadOnly`

#### Skills' scripts run in the session's sandbox
- **Security, breaking:** in a session with a `sessionSandbox`, the scripts of skills ran on the host, with the server's account, files and environment. They now run inside the container, as bash tools do: in `workdir`, with the container's files and programs, and with only the variables the call sets. `run`, `tui`, `serve` and `agents-server` are all concerned. Without a sandbox nothing changes
- **What to check:** a script that used the host's files, programs, services or environment variables (an API key, say) no longer finds them. Put the programs in the image and the files in `sessionSandbox.mounts`. For one that has to run on the host, make it a bash tool of an entry with `"runs": "host"`; skills have no such setting
- **What to check:** the directory of each skill that has scripts is mounted read-only in the container. With `--session-sandbox-no-host-mounts` or `--session-sandbox-allow-mount`, an agent whose skills are outside the allowed directories does not load, and the message names the directory. So does one that calls a helper with such skills with `"sandbox": "none"`
- A session created before this version does not have its skills' directories in its sandbox. Calling a script there answers that it was not run and that a new session is needed
- `describe` still runs on the host, when the agent loads, as for bash tools
- See documentation/session-sandboxes.md (What runs inside, what stays on the host)
- Library: `ToolDef.SkillScriptTool` holds the `ScriptDescription`; `Skills.Toolbox.skillDirectoryOfScript`

#### An agent naming a missing API key does not load; `check` exits 1 when an agent does not load
- **Breaking:** an `apiKeyId` that the API keys file does not hold is now an error. The agent (or the agent whose helper it is) does not load, and the message names the agent and the key id: `check` exits 1, `run`, `tui`, `serve` / `agents-server`, `mcp-server`, `session` and `tool-call` refuse to start on it. Such an agent used to call its model without authentication, silently
- **What to write instead:** for an endpoint that needs no key, `"apiKeyId": ""`, also next to a keys file holding other keys. If the agents wrote a made-up name (`"none"`, `"ollama"`), replace it with `""` or add that id to the file. Without any keys file, nothing changes: every agent calls its model without authentication
- **Breaking:** `agents-exe check` exits 1 when an agent does not load, also without `--probe` (it exited 0). It still checks and reports every other file. An error line now reads `FILE: error: MESSAGE`
- `run` also exits 1, with the message on stderr, when its agent does not load (it printed the error and exited 0); so does `mcp-server`
- An API keys file that does not parse is an error that names the file; it was read as holding no keys. An empty file holds no keys. The message does not quote the file
- The default `secret-keys` file may be absent for every command, as for `serve`; a file named with `--api-keys` must exist
- With `--owner-api-keys`, an owner whose file lacks the key id gets a failed session naming the agent and the key, without a request to the model; it used to call without a key
- The developer toolbox's agent validation accepts `"apiKeyId": ""`. The `ollama` preset of `new agent`, the example Ollama agent and the examples use it
- See documentation/cli-commands.md (check) and documentation/agents-server.md (Unauthenticated LLM endpoints)
- Library: `ApiKeys.LoadedApiKeys` is a type (`NoApiKeysFile`, `ApiKeysFile`), was a list; `lookupApiKey`, `addApiKeys`, `missingApiKeyMessage`; `readOpenApiKeysFile` throws on a file that does not parse and returns `NoApiKeysFile` for an absent one; `AgentTree.MissingApiKey`, `validateApiKeys`, `formatLoadingErrors`; `Host.ApiKeysFailed`; `ConfigLoader.hostConfigFromResolved` takes a `Maybe FilePath` keys file

#### `run --session-file` on a finished session sends the new prompt
- **Fixed:** on a session whose last prompt was answered, `agents-exe run --session-file s.json -p "..."` printed that answer again and exited 0, without a word: the prompt went neither to the model nor into the file. It was so since `--session-file` exists. The prompt is now the next message of the conversation, and its answer is printed and stored
- **Fixed:** so was the prompt lost on a session the last run left unfinished (the model answered with an error, or the run was stopped). It is now added to the message that has no answer, or sent with the results of the tool calls that were cut short; a line on stderr says which. The same prompt again, as in a script that retries, is not added twice
- **Breaking:** without a prompt (empty standard input), a finished session is an error: exit 1, nothing is sent and the file stays as it is. An unfinished one goes on by itself, as before. A script that ran the command again to read the last answer can use `agents-exe session-print s.json`
- **Breaking:** a file that holds something else than a session, or half of one, is refused with exit 1. It was taken for a new session and overwritten. An empty file still starts one
- **Fixed:** a run that stopped to wait for deferred calls did not put the waiting turn into the session file. The next run on it deferred the calls again under new tokens, and the results given for the old ones were lost
- **Fixed:** session files are replaced in one go, so a run killed while it writes no longer leaves half a file
- **What to check:** `agq` and scripts that use the same session file for several prompts now make the requests they asked for, and pay for them
- See documentation/sessions.md (Resuming a Session)
- Library: `OneShot.runOneShotWithConfig` is exported, throws `NothingToSend`, and says on stderr where a prompt goes; `Session.NewPrompt`; `SessionStore.loadSessionFile`, `replaceFile`; `Mailbox.newInMemoryMailboxFrom`

### New Features

#### Bash tools: starting a service gives the line that made it ready
- A service with `"ready": {"kind": "line", ...}` answers its start with the process handle and a new field, `ready_event`: the event of the line that matched, e.g. `{"process": "p-1a2b3c4d", ..., "ready_event": "listening on http://127.0.0.1:4321/"}`. It is JSON under `jsonl`, as in `processes tail`. A model that answers right after the start now knows the address. The handle's other fields are as before, and an `immediate` ready has no such field
- **What to check:** that event is no longer mailed after the start, so the model doesn't read it twice. Clients and prompts that wait for it as mail from `process:<handle>` read the start's result instead. A service that prints nothing else brings no mail: an agent told to wait for mail after the start waits for its time limit. A Lua script that starts a service gets the event in the result, and has to return it if the model is to know
- Every other event is mailed as before, and so is the ready line after a restart (`on_exit`). `processes` shows them all
- See documentation/binary-tool.md (Protocol v2: service)

#### `serve`: take a session elsewhere, its whole trace and a snapshot of its sandbox
- **New:** `GET /v1/sessions/:id/trace` gives a session with its archives and its helpers, at any depth, in one JSON document. It says what it holds (`format`, `format_version`), what is missing and why, and whether a session ran meanwhile. It shows an owner nothing that the other routes don't, so it needs no option. More than 2000 sessions, or 256 MiB, is `413 trace_too_large`
- **New:** `GET /v1/sessions/:id/sandbox/export[?snapshot=]` gives the newest snapshot of a session's sandbox, or the one named, as an archive that `podman load` takes. Off unless the server is started with `--session-sandbox-export`: **a snapshot has every file that the agent had, also secrets it wrote down.** Host directories aren't in it
- Only the session's owner gets them, never the holder of a session token
- A container that runs isn't touched: the answer is `409 sandbox_running` until the client takes a snapshot and names it. The session goes on during a download, and may be deleted
- **What to check:** clients of the snapshot, for a download that breaks: it ends without the last chunk, and what came must not be kept. It needs HTTP/1.1, through a reverse proxy too (nginx: `proxy_http_version 1.1`)
- **What to check:** the labels of the image name the session, the server's database id and its sandbox host id, which is the hostname unless `--session-sandbox-host-id` says otherwise
- New options `--session-sandbox-export`, `--session-sandbox-export-max-mb` (4096) and `--session-sandbox-exports` (2 at once). podman needs room for the largest layer in `TMPDIR`, or `/var/tmp`, for each
- `GET /v1/server` says `session_trace`, and `sandbox_export` where it is allowed
- See documentation/agents-server.md (The whole trace of a session) and documentation/session-sandboxes.md (Taking a snapshot elsewhere)
- Library: `SessionSandbox.Export`, new; `SandboxConfig.scExport`; `SandboxBackend` has `sbPinSnapshot` and `sbSaveSnapshot`; `SessionBackend.sbSize`

#### Budgets: the time and the disk of a session's container are reported
- **New:** `budget.report.container` in an agent's file: `{"seconds": "<dimension>", "diskGbHours": "<dimension>"}`. How long the session's container ran, and its snapshots' gigabytes times hours, are reported to the budget that the session brought, or to the server's own. Nothing is counted without it: existing agents and budgets are charged for nothing new
- Each report is one of its own, with `kind: "container"`, the `image` and the session's labels. A bucket without these dimensions takes the tokens as before
- It is reported at the end of a run, when the container stops, at a deletion, when the server stops and about hourly. What isn't reported yet is in the database, in a new table (`sandbox_meters`, SQLite and Postgres), so restarts and several servers neither lose nor double it
- A container that helpers share is counted once, for the session that holds it
- **What to check:** for an agent with `container` and a session's own budget, the server keeps the key until the container has stopped, also when the session has left the memory
- **What to check:** with `container`, a running container is stopped, with up to 5 seconds for its processes to end, before it is removed (it was 2): podman can't say afterwards when it ended
- **What to check:** an earlier release refuses to load an agent's file with `container`. The server says `container_budget` in `features`
- A session's `budget` has `container_waiting`, where the container is counted
- See documentation/budgets.md (The session's container)
- Library: `SessionSandbox.Meter`, `SessionSandbox.Metering`, `Budget.Container`, new; `ReportConfig.reportContainer`, `SandboxStore.sstMeter` and `sstMeters`, `SandboxBackend.sbRanAt`, `SandboxSection.ssMeters`

#### `serve`: a session can bring its own budget
- **New:** with `--session-budget-url URL`, a client gives a session a bucket of buckette, a key for it and labels: `budget` in `POST /v1/sessions`. What the session and its helpers use, at every depth, is charged to that bucket, with these labels on every report. Before, a server had one key for everything
- **New:** `PUT /v1/sessions/:id/budget` gives a new key, also during a run, and so does `budget` in the requests that go on with a session. What could not be reported waits for it, and is counted once
- The key is in memory only, and nobody can read it back. After a restart or a long idle time the next request brings it, else it gets `409 budget_key_required`. Another address than the owner's is refused (`403 budget_address_refused`), and redirects are not followed. The holder of a session token can't set a budget
- An agent with a `budget` loads on such a server without `--buckette-url` or `--no-budget`. A session of it without a budget runs and is not counted, and says so: `"budget": {"counted": false, "reason": "no_budget"}`. On such a server the `budget` of each session has `counted`
- `GET /v1/server` has `session_budget` in `features`. A server without the option refuses the field; an older one ignores it
- **Without the option nothing changes**, but for two things: a request with a `budget` field is refused with `422 budget_not_accepted` (it was ignored), and when a hold could not be settled, the report that is sent instead leaves out the amounts that are zero
- **What can be lost:** use that waits for a key is in memory. What can't be sent within 5 seconds when the server stops is lost, as is all of it in a crash. Holds end by themselves
- **What to check:** the database gets a new column. Servers that share a Postgres must all be of this version, with the same `--session-budget-url`, and each needs the key
- See documentation/budgets.md (A session with its own budget)
- Library: `System.Agents.SessionBudget` and `Budget.Session`, new; `Runner.createSessionBringing`, `bringBudget`, `forkSessionBringing`; `sessionBudgetJSON` takes the runner and the session's metadata; `HostConfig.hcSessionBudgetUrl`, `Host.hostSessionBudgets`; `SessionMeta.smBudget`; `LedgerError.LedgerKeyRefused`, `Ledger.lgHoldStatus`; `BudgetTools.declaredResourcesPolicy` takes the warning first; `RunnerError.SessionBudgetRefused`

#### `serve`: a client can know, and insist on, the address an agent calls its model at
- **New:** each agent of `GET /v1/agents` has `model_address`: the address when it is certain, the template values it depends on (`depends_on`), whether that could be worked out (`determined`), and the same for its helpers, with whether they use the same key. A free text that plays no part is not named
- **New:** `POST /v1/agents/:slug/model-address` with `template_params` gives the address for these values, without creating a session. It reads the agent's files the way a session does and has the same errors. No address has credentials in it
- **New:** `expected_model_address` in `POST /v1/sessions` and `POST /v1/sessions/:id/resume`. When the agent would call another address the run is refused with `409 model_address_mismatch`, which has `expected` and `actual`, and nothing is sent. It is kept with the session and holds for every later run, also after a restart, with a changed agent file, and on another server with the same Postgres. Helpers with the same key are held to it, and redirects are not followed in such a session
- `GET /v1/server` has `model_address` and `expected_model_address` in `features`; an older server ignores the field. `cause` can be `model_address_mismatch`
- **Without the field nothing changes**
- **What to check:** the database gets a new column. Servers that share a Postgres must all be of this version before a client relies on it: an older one keeps the expectation and doesn't follow it
- See documentation/agents-server.md (Which address an agent calls; Only at the address you expect)
- Library: `System.Agents.ModelAddress`, `AgentAddresses`, `ExpectedAddress` and `FileLoader.TemplateDepends`, new; `Runner.modelAddressesFor`, `createSessionExpecting`, `resumeExpecting`; `SessionMeta.smExpected`; `AgentDeps.adExpected`; `Agent.ctxHeldKeys`, `ToolExecutionContext.ctxHeldKeys`; `SubagentNarrowing.snHeld`; `AgentDescriptor.adModelAddress`; `RunnerError.ModelAddressMismatch`

#### `serve`: the owner says what a session may type and what it may only choose
- An agent's template can use a value that a session gives (`template_params`) for anything, such as a directory of the server. Three new options of `serve` and `agents-server` restrict that. **Without them nothing changes**
- `--session-values-listed`: a value that decides the model's address, the container image, a host directory, the network, a command or which stored key is used has to come from a `one-of` list in the agent's file
- `--session-typed-model-urls PATTERN` (repeatable, or `any`): the same, but a session may type a model's address that matches. `--session-typed-images`: the same, but it may type an image, within `--session-sandbox-images`, which is then needed
- **Keys:** a typed address is called with the key that came with the session (`apiKeyParam`, which was refused with a typed address and still is without the option), or with none. It never gets a stored one: an agent that names one is refused. Redirects are not followed from a typed address
- It counts where a value ends up: directly, through a function, joined with text, or in a helper's file. A file that breaks the rules is left out with a line in the log, and the server starts with the others
- `GET /v1/agents`: each of `template_parameters` has `input` (`choice` or `text`) and `used_for` (such as `model_url` or `image`), with or without the options. The web UI's form says what a value decides
- `GET /v1/server` has `session_value_rules` in `features`, and `session_values` when there are rules
- **What to check** before turning them on: a file whose typed value only chooses between things written in the file, or that does not evaluate with any other value, needs a `one-of` list too. Sessions that were started with values the rules refuse can't go on after the restart
- Also without the options: a template whose container image is a value of the session (`image: $ctx.image`, no default or list) loads now. It stopped the server at the start, as the server tried it with an empty text
- See documentation/agents-server.md (What a session may type)
- Library: `System.Agents.SessionValues`, new; `HostConfig.hcSessionValues`; `AgentTree.Props.sessionValues`; `OSAgentNode.osNodeTypedUrl`; `TemplateParam.tpUsedFor`

#### Session sandboxes: start a session on the machine of an earlier one
- **New:** `sandbox_from` in `POST /v1/sessions` names an earlier session of the same owner. The new session's sandbox starts with a copy of its files, as they are at that moment: what was installed or written there is there. Its conversation, parameters and secrets don't come along. Any number of sessions can start from the same one, each with its own copy, and either can be deleted without the other. The web UI has it in the panel of the sandbox badge. `sandbox_from` is in the `features` of `GET /v1/server`; an older server ignores the field
- The answer has `sandbox_from: {session_id, snapshot, taken_at, turn_count, changes_lost}`, and the model is told that the sandbox was used before. Refusals: `404 unknown_session` (also for another owner's), `422 agent_without_sandbox`, `409 source_without_sandbox`, `409 source_sandbox_gone`, `422 sandbox_mismatch` (another image, or more files than the new session may write), `409 sandbox_elsewhere`, `503 sandbox_failed`
- **What to check:** files are copied whatever is in them, a token that an earlier tool wrote to a file too, and the new session's tools run the programs that the earlier agent left. Start only from sessions you trust with that
- **Fixed:** a snapshot kept for a fork, when its source was deleted, stayed on the disk for good, also after the fork was deleted. It now goes with the last session that needs it. **What to check:** the first start of this version removes those left behind by earlier ones: snapshots of deleted sessions that no session's sandbox uses or goes back to
- **Fixed:** sessions started at the same moment could run more sandboxes than `--session-sandbox-max-running` (8 by default)
- **Fixed:** a `POST /v1/sessions` whose run was refused (`503 sandbox_failed`) created the session without saying so. The answer now has its `session_id`, a `Location` header and the `session_token` when one was asked for, and the session gets the `name` it was given. It can be resumed once there is room
- **Fixed:** a creation that failed (a missing parameter) left the record of a sandbox, and with `start: create` a container, without a session
- See documentation/session-sandboxes.md (Starting from an earlier session's sandbox)
- Library: `Runner.createSessionOnSandboxOf` and `sessionSandboxOrigin`; `Protocol.CreatedNotRunning`; `Manager.startRecordFrom`, `dropOrphanSnapshots`, `takeOriginNotice`; `SandboxBackend` has `sbSnapshotAdds`, `SandboxRecord` has `recOrigin` and `recStoppedAs`

#### A time limit for the model in the agent file, and why a run failed as a code
- **New setting** in an agent file: `"modelTimeoutSeconds"`, from 1 to 86400, how long the agent's model may leave a request without an answer. Not streamed: the whole answer has to be there. Streamed: the first piece, and then each next one, so a stream that stops halfway is cut and one that is slow but alive is not. Without it nothing changes: 10 minutes for the answer to begin, and no limit after that
- It is for one request, not for a run. Each helper has its own, from its own file. Requests of tools are not concerned
- **A failed run has a cause as a code:** `cause`, and `cause_limit_seconds` when a time limit was reached, in the session's view, in lists and on `session.failed`. The codes are those of the log's `category`. `status_detail` stays as it is. Both are stored, and cleared by the next run
- A session that a budget or a limit paused has the cause `budget_refused`. It is still `paused`, not `failed`
- `GET /v1/server`: `features` has `failure_cause` and `model_timeout`. An older server ignores the setting
- The web UI says what the cause means before the text. The terminal UI adds the time limit that was reached. `agents-exe check` names an agent's own limit
- **For information:** the log's `category` is now the cause itself and no longer read off the text. Another HTTP error of the provider is `llm_http_status` even when its message speaks of a timeout or a connection, and a request that could not be sent is `llm_error`, not `other`. The line has `limit_seconds` for a time limit
- The sessions table gets a column, `cause`, when the server starts (SQLite and Postgres). An older server still works on that database; a session that it writes has no cause
- See documentation/agents-server.md (How long a model may take; Why a run failed)
- Library: `FailureCause`, new; `Base.modelTimeoutSeconds`; `HttpClient.newRuntimeWithin`, `Runtime.waitSeconds`; `newRuntimeForTokens` takes the limit; `HttpFailed` has how far the request came; a failed completion throws `LlmCallFailed`, with the text of the `userError` or `HttpFailed` it was; `SessionFailed` of `Protocol` and `HostSessionFailed` have the cause; `SessionMeta.smCause`; `AgentsServer.Log.failureCategory` is `FailureCause.causeOfText`

#### `serve`: narrow one session, read agent files again, and ask a server what it can do
- Nothing that works today changes, with one exception: **what to check:** `SIGHUP` used to stop a server and now makes it read its agent files again. Scripts that stop a server with it must send `SIGTERM`. A terminal that closes still stops the server
- **Narrowing a session:** `POST /v1/sessions` takes `narrow: {instructions?, without_tools?}` for an agent whose file says `"sessionNarrowing": true`. The session goes without these tools, wherever a call comes from (the model, a script, a helper, the next agent after a tail call), and its agent reads the instructions after its own. It is stored with the session, kept by forks and restarts, shown as `narrow` in the session's view and in the web UI, and can't be changed afterwards. Errors: `403 narrowing_not_allowed`, `422 unknown_tools`, `422 invalid_narrow`
- The instructions are not secret: who reads the session reads them. An older server ignores `narrow`: check `features` first (below)
- A server from before this, on the same database, refuses to run a narrowed session (`409 narrowing_lost`)
- **Reading agent files again:** `SIGHUP` reads the agent files again, also those new in `agentsFiles` and `agentsDirectories`. Sessions that are open keep the version they have until the server restarts. A file that does not load keeps its last good version, and the log says why. The systemd units in `bundling/` have an `ExecReload`: run `systemctl reload` only with a server that has this
- **`GET /v1/agents`:** parameters have a `type`, and a `default` when it is a literal and not secret; tools have a `source`, as in `/v1/agents/:slug/tools`
- **`GET /healthz`** adds `service: "agents-server"` and a `version` that differs between two builds. `GET /v1/server`, new and behind the key, adds `features`: `session_narrowing`, `script_client_calls`, `agent_reload`
- `agents-exe check` says when an agent's sessions may be narrowed
- See documentation/agents-server.md (Narrowing a session; Reading the agent files again; Who answers, and what it can do)
- Library: `Session.Narrow`, `Host.Fingerprint`, `Host.ToolSource`, `AgentsServer.Build`, new; `Base.sessionNarrowing`; `Runner.createSessionWithNarrow`, `rereadAgentFiles`; `Host.reloadAgentFiles`, and `hostFileAgents` and `hostFileTemplates` (in `IO`) instead of the fields `hostAgents` and `hostTemplateAgents`; `lookupTemplateAgent` is in `IO`; `HelperCallInfo.hciNarrow`, `SubagentNarrowing.snSession`, `AgentDeps.adRemovedTools` and `adInstructions`, `Agent.ctxRemovedTools`, `ToolExecutionContext.ctxRemovedTools`; `AgentParameter.apType` and `apDefault`, `ToolDescriptor.tdSource`

#### Lua scripts can call the tools that the client runs
- On agents-server and in the TUI, `tools.call` in a Lua script now works for declared tools: those of a `DeclaredToolbox`, and the `tools` a session was created with. The script waits, its call shows up in `pending` and in `calls.deferred` like a deferred call of the model, and the script goes on with the posted result. So one script can go through hundreds of items without a completion for each. It was an error before
- **What to do:** name the tools in the toolbox's `AllowedTools`. Nothing changes for an agent that doesn't
- Clients need no change. An entry of `pending` has a new field `script` (`tool_call_id`, `tool`, `index`) when a script made the call
- New optional field `MaxClientWaitSeconds` of a Lua toolbox, default 3600: how long a script waits for one answer. This time does not count towards `MaxExecutionTimeSeconds`. Agent templates: `maxClientWaitSeconds`
- A script does not survive a restart of the server and is never run again. The client can still answer the call it has, with the same token, and the model gets a report of the calls made and of those whose outcome is unknown. The same report follows a cancelled, stopped or failed script that had asked the client for something
- `POST /v1/sessions/:id/cancel` works without an active run when a script waits for the client
- `givenAddresses` and `runLimits` hold for a script's calls as for the model's. At most 1000 calls for one script, one at a time
- Not on a server with its sessions in Postgres, nor for a Lua call that runs in the background: the script gets an error that says so
- The message of `token_already_completed` now also covers a call that nobody waits for any more
- See documentation/tools.md (Calling the client's tools) and documentation/agents-server.md (Calls of a script)
- Library: `Session.ClientCalls`; `TrackedToolCall.tcScriptCalls`, `DeferredCallView.dcvScript`, `Agent.ctxClientCalls`, `ToolExecutionContext.ctxClientCalls` and `ctxClientPortal`, `LuaToolboxDescription.luaToolboxMaxClientWaitSeconds`; `ToolPortal.clientToolsPortal`

#### System toolbox: the model reads what a capability does before it calls it
- The description of `system_{name}_system_info` starts with the agent file's `Description` and says, for the enabled capabilities only, what their results don't show: which files `attach-file` takes, the limit of `execute-command`, how `search-sessions` searches. It said "Provides system information, file attachment, and directory listing" for every toolbox. `capability` is declared with the names it takes. The names are the same, so Lua scripts and agent files have nothing to change
- `date` also has the `weekday` of the local time, and the result of `env-vars` with an `EnvVarFilter` a `note` that variables may be left out: a model took one that was filtered for one that isn't set
- **Changed:** `search-sessions` lists the sessions with the most words of the query first (it was the most recent), and `preview` is the passage that has them; it only looked at the last three turns. It leaves out the session that asks, which always found its own question, and no longer finds words of the system prompt
- **Changed:** `get-session-stats` has no `note` any more. It named a Haskell function
- With a 35B model, five of the six tasks the texts were written for came out right and without a wasted call in 7 or 8 of 8 sessions. Two of them did not before: whether a hidden variable is set (1 of 8), and an attachment of a kind that isn't taken (2 of 6). The sixth is an import longer than the limit. It now runs once (8 of 8, it was 1 of 8), but waiting for it takes extra calls. Six other tasks did about as well as before (37 of 48 without a wasted call, it was 34)
- See documentation/tools.md (System Toolbox)
- Library: `SessionIntrospectionConfig` has `introspectionAskedFrom`, `QueryResult` has `resultNote`; `Session.searchTermsOf` and `sessionTermCount` replace `sessionMatchesSearch` and `findTermPositions`

#### SQLite toolbox with versions: an agent can undo its writes without preparing for it
- A `SqliteVersioned` toolbox has a new tool, `sqlite_{name}_undo_all`. Without arguments, it makes the original the current version again: the database file, which no write changes. There was no way back to the state before the first write, unless the agent had run `PRAGMA user_version` before it
- `restore_from` also takes `{"original": true}`, to start another try from the original in one call, or to look at it
- **What to check:** the tool is one more in every request of such an agent, about 15 prompt tokens more with a Qwen3.6-35B, as the text of the query tool is shorter. An agent whose Lua toolbox lists `AllowedTools` gets it in scripts only when it is listed there. With `shared: "tool-call"` there is no such tool, as every call starts from the original
- With a 35B model that had to raise prices and undo it, the original prices were back in 15 of 16 sessions, and in 2 of 16 before. It mostly undid the rise with `price / 1.1`, which leaves 119.99999999999999 for 120
- After a promote, the original is what was promoted. `sqlite_{name}_promote` refuses `{"original": true}`, as that is the database file already
- Handles of versions stored before go on working, and so does `PRAGMA user_version`, which the tool's description no longer asks for
- See documentation/tools.md (Undoing all writes)
- Library: `SqliteToolbox.RestoreFrom` is what `SqliteQueryInput.inputRestoreFrom` and `PromoteInput.promoteRestoreFrom` hold (both were a `SqliteVersionHandle`); `SqliteToolbox.undoAll`

#### SQLite toolbox: a BLOB that is not text no longer breaks the call
- **Fixed:** a query that returned a BLOB which is not valid UTF-8 (an image, a hash) had no result: `agents-exe run` and `tool-call` ended with `Cannot decode byte`. The other columns and rows are now there, and the BLOB is described: `{"blobBytes": 2, "hex": "FF00"}` up to 32 bytes, `{"blobBytes": 52311, "startsWithHex": "89504E47..."}` with the first 16 bytes for a longer one. `hex(b)` and `hex(substr(b, 1, 100))` read more, and the tool's description says so to the model
- **Fixed:** a TEXT (or a column's name) with bytes that are not UTF-8 made the call an error. The invalid bytes are now read as `\ufffd`
- A BLOB that is valid UTF-8 is still written as its text
- See documentation/tools.md (SQLite Tools)

#### A failed HTTP request no longer shows its keys
- **Security, fixed:** when the server of an OpenAPI or PostgREST toolbox could not be reached (connection refused, unknown host, TLS, timeout), the model got the whole request as text, with the headers and the query string. A key sent in a header other than `Authorization`, such as `X-API-Key`, or in the query was in it in clear. It went to the model's provider, into the stored session and into the server's log. The tool now answers `could not reach api.example.com: connection refused` or `api.example.com did not answer in time`
- **Security, fixed:** when an agent loaded such a description from a URL, the request with its key was printed on stderr or in the `--log-file`, even when that worked. The traces now show the method, the address without its query, the status and the size
- **What to do:** sessions stored by an earlier version keep the old text. Look for `HttpExceptionRequest` in session files and databases, and replace the keys found next to it
- The same sentences are used for the calls to the model, so for a session's `status_detail` and the `reason` of `session.failed` (its categories are the same), and for Lua's `http` functions. A script or an alert that looks for `ConnectionFailure` or `ResponseTimeout` in these texts must look for the new ones
- See documentation/tools.md (Requests Without an Answer)
- Library: `HttpClient.Failure`; the functions of `HttpClient.Runtime` throw its `HttpFailed` instead of http-client's `HttpException`

#### A refused PDF no longer ends the conversation
- **Fixed:** in `serve`, `agents-server` and `tui`, a session whose attached PDF the provider refused could only be left: `resume` sent the PDF again, and a new message got `409`. `resume` now goes on without it when it is refused again, as for an image: the model reads `[a file you can't see: report.pdf, application/pdf, 34 KB; this model did not take it]`, the answer says what was left out, and the session keeps the file. This works for sessions that are stuck already, with `session resume`, and with the next `run --session-file` that attaches no file
- **Changed:** a request refused over a PDF of a tool result, of an earlier message, or in a session where a tool was called, is asked again without the PDF and answered. It was an error each time. The answer says so
- **Changed:** when a request with images and a PDF is refused, only the kind that the model doesn't take is left out
- **Changed:** the failure's way on (`status_detail`) names files too. API: `agents_exe_images_left_out` of an answer gains `files`, and its `images` can be empty. The log's `llm.images_refused` gains `files`
- Not changed: what counts as a refusal. An error about the key, the rate limit or a server that is down never costs the file
- See documentation/agents-server.md (A refused image or PDF)
- Library: `ImagesLeftOut` gains `iloFiles`; `RefusedWithImages` and the trace `ImagesRefused` have the number of files after that of images; `Session.OpenAI.withoutAttachments`, `payloadAttachments`, `latestAttachments`, `attachmentText` replace `withoutImages`, `payloadImages`, `latestImages`, `imageText`; `mayBeOverAttachments`

#### A refused image no longer ends the conversation
- **Fixed:** in `serve`, `agents-server` and `tui`, a session whose attached image the provider refused (a model without vision, a damaged file) could only be left: `resume` sent the image again, and a new message got `409`. `resume` now goes on without the image when it is refused again. The model reads a line in its place, the answer says what was left out, and the session keeps the image. This works for sessions that are stuck already, and with `session resume`
- **Changed:** after a `run --session-file` that failed over an image, the next command goes on without that image when it attaches no file itself. It failed again, unless its prompt was the same
- The failure says how to go on, in `status_detail`. The web UI shows why a run failed, whatever the reason, with a Resume button; it only showed the word `failed`. The terminal UI's pause key (`Ctrl-b`) resumes a failed session
- **Changed:** whenever a model answered without an image it was sent, a tool's image included, the answer says so in the web UI, the terminal UI and `session-print`, and `run` says it on stderr. Only the server's log did. API: `rawResponse.agents_exe_images_left_out` of the answer
- **Changed:** `409 not_accepting_messages` for a failed session says `the session is failed, not idle; resume it first` (it said `ready`). In the web UI, the refused message and its files go back into the message box
- **Fixed:** one image that is refused no longer costs the model the images of earlier messages. After a restart, a message without an image no longer fails over a refused one of an earlier message
- **Fixed:** an error 502, 503, 504 or 529 that has the word image in it, or a 500 with a word such as "provision", was taken for a refusal of images
- See documentation/agents-server.md (A refused image or PDF)
- Library: `LlmCompletion` gains `completeAfterFailure`, `Agent` gains `ctxAfterFailure` (`False` keeps the behaviour); `Session.Types.ImagesLeftOut`, `imagesLeftOut`; `Session.OpenAI.RefusedWithImages`; `OneShot.tellingImagesLeftOut`

#### Attached files: sent once, and kept in the session by `run`
- **Fixed:** a file attached to a message (`serve`, `agents-server`, `tui`, `session start`) was in every request two times, in the one that asked and in all later ones. It is there once, so a conversation with images costs less. Text files and PDFs were concerned too. Sessions stored by an earlier version hold the file once, and gain from it with their next message
- **Fixed:** `agents-exe run -m FILE` did not put its files into the session, and stopped sending them after the first tool call of the run. They are now stored with their prompt: `run --session-file` can ask about them again without `-m`, and the model has them during the whole run
- The same command again after a failed run does not store the files twice. With other files, or without `-m`, the files of the message that has no answer are replaced, which is the way out when the provider refuses one; a line on stderr says so
- **Fixed:** with `--session-sandbox`, a command given a third time after two failed runs added its prompt again
- **What to check:** a session file written by `run -m` now holds the content of the attached files, in base64, and so does the copy in the sessions directory. The files are part of each later request, and of its price
- A session file that an earlier version wrote after a `run -m` does not hold the files, and cannot be repaired: attach them again with the next question
- See documentation/sessions.md (Resuming a Session)
- Library: `OneShot.FrameEnv` has `feMedia`; `Session.NewPrompt.withPromptMedia`; `LlmCompletion.completeMedia` is for one request only, and its media are added to those of `completeQuery`

#### Turning toolgroups on and off answers with its own result, and turning off works
- **Fixed:** `meta_activate_tool` answered `Tool not found: meta_activate_tool. Did you mean meta_deactivate_tool?` when it turned on the last group that was off (so always with one skill or toolgroup), although it had worked. With more groups it answered `Error: Unknown toolgroup '...'`. `meta_deactivate_tool` had the same two wrong answers. They now answer `Toolgroup '...' activated` and `Toolgroup '...' deactivated`
- **Fixed:** a toolgroup turned on in an earlier reply of the model could not be turned off: the session's first call about a group decided, not its last. `meta_deactivate_tool` now hides the group's tools, until the group is turned on again. The tool list of `serve` (`active`) follows
- **What to check:** a stored session in which the model turned a group off continues without that group's tools; it kept them before
- A group's tool called in the same reply as the `meta_deactivate_tool` for its group still runs. Turning on a group that is on, or off one that is off, succeeds
- Applies to `run`, server sessions and helpers. See documentation/tools.md (Turning Toolgroups On and Off)
- Library: `ProgressiveDisclosure.callableTools`

#### Scripts get one entry per environment variable
- **Fixed:** an `env`-mode argument named like a variable `agents-exe` was started with (`home`, `path`, `lang`...) was added next to it, so the script got both: a shell read the inherited one and lost the argument, Python read the argument. The argument now replaces the inherited variable, for every script, as it already did for tools with a `runtime`. An argument the call leaves out leaves the inherited variable as it is
- **What to check:** a shell tool with an `env` argument named `path` or `home` now really runs with that value as its `PATH` or `HOME`. Rename the argument if that is not meant
- **Fixed:** the session's variables (`AGENT_SESSION_ID`...) replace those of an outer session when a tool starts `agents-exe`; Python scripts read the outer session's. `AGENT_AGENT_ID` and `AGENT_SESSION_JSON` are unset when the session has none, not inherited
- **Fixed:** in a session sandbox, a variable the call set to the value it has on the host did not reach the tool. An argument, envdir or `environment` that sets `AGENT_SANDBOX` or `AGENT_SANDBOX_WORKDIR` now wins there too
- Applies to bash tools in every mode, on the host and in sandboxes, and to skills' scripts. See documentation/binary-tool.md (When Names Collide, Session Context)
- Library: `Bash.prepareToolLaunch` replaces `prepareSandboxedLaunch` and `inSessionSandbox`; `ScriptRuntime.setVariables`; `SessionSandbox.Manager.insideLaunch` takes no host environment, and `sshWrap` passes all the variables of its launch

#### Skills' scripts get their `env` arguments
- **Fixed:** a skill's script that declared an argument with `"mode": "env"` never received it: the model gave a value, and the script ran without the variable and without an error. It now gets it, named as for bash tools (the name in upper case, `-` turned into `_`)
- Skills' scripts also get `AGENT_SESSION_ID`, `AGENT_CONVERSATION_ID`, `AGENT_TURN_ID` and `AGENT_AGENT_ID`, as bash tools do; not `AGENT_SESSION_JSON`. They still inherit the environment of `agents-exe`
- See documentation/binary-tool.md (Argument Modes, Session Context)
- Library: `ScriptTypes.flattenArguments`, `flattenInput`, `flattenEnv`

#### A Lua module called as a tool: the answer shows the script to write
- **Fixed:** a model that calls a module of its Lua toolbox as if it were a tool (`fs`, `fs.read`, `fs_read`) got `Tool not found: fs. Registered tools: lua_lua_execute.`, which does not say where `fs` is. It now gets `Tool not found: fs. fs is a module of the Lua toolbox. Call lua_lua_execute with a script: return fs.read('path')`, with an example of the function it named. When the function does not exist (`fs_edit`), the message also lists the module's functions
- Only for a module that is enabled, of a Lua tool the agent has at that moment. Every other `Tool not found` message is unchanged
- The Lua tool's description calls `fs` disabled for every sandbox whose predicate is `AlwaysDeny`; it did so only without a sandbox or with the default one
- See documentation/tools.md (Tool Naming, under LuaToolbox)
- Library: `LuaToolbox.Catalog`; `Tools.Base.LuaTool` also holds the enabled modules; `toolNotFoundMessage` takes the agent's Lua tools first

#### Wrong arguments to a built-in tool are answered with a sentence that names the argument
- **Fixed:** a model that left out an argument of `prompt_agent_<slug>` read `IO tool error: SerializeArgumentErrors "Error in $: key \"what\" not found"`. It now reads `IO tool error: invalid arguments: missing argument 'what' (a string)`. Same style in the helper, SQLite, Lua, system, developer, `show_file`, `processes`, toolgroup, OpenAPI and PostgREST tools, to the model and to a script (`tools.call`): which argument (`with.topic`, `restore_from.turn_id`, `contentBlocks[1]`), what was expected and what kind of value came. A number, boolean, list or object sent as a string gets the right form: `argument 'limit': expected a whole number, but got a string: send the number without quotes`. The values of the call are never repeated
- **Fixed:** arguments that are not JSON were answered `Failed to parse tool call`. The answer says so, and whether they stop before the end
- **Fixed:** the other errors of the SQLite, system, developer and IO tools are sentences too, instead of Haskell values such as `CapabilityNotEnabledError "date"` or `FileAccessDeniedError "x" "PathNotAllowed \"x\""`
- **What to check:** some calls that ran before, with an argument dropped without a word, are refused now:
  - an argument of the wrong type in the system, developer and `show_file` tools (`"include_thinking": "true"`). Those that were read as strings still are: `recursive`, `include_hidden`, `include_ignored`, `details`, `regex`, `ignore_case`, `max_entries`, `max_results`, `name_patterns`; but `"max_entries": "lots"` no longer means the default
  - a misspelled argument (`max_result` for `max_results`, `sessionId` for `session_id`), when the right one is not in the call. Any other unknown argument is still ignored, except by PostgREST tools
  - a negative `take_n`, `drop_n`, `offset`, `limit` (`read-session`) or `timeout_seconds`
  - OpenAPI tools: a missing argument of the path, which left `{petId}` in the address; a missing body (`b`) or query parameter where the API requires one; and a list or an object as a parameter, which was sent empty. A number in the path now works
  - PostgREST tools: any unknown argument, and a filter that is `null`, a list or an object. A dropped filter widens the request, for `DELETE` to the whole table. A number as `limit` or `offset`, dropped before, now works
- **Fixed (security):** the system tool ran a capability that the agent file does not list, `execute-command` included, when a model named it anyway. It answers `the capability 'execute-command' is not enabled in this toolbox`. **What to check:** agents whose prompt names a capability that is missing from `Capabilities`
- Tools of your own (bash scripts, MCP servers) check their arguments themselves, as before. Null counts as leaving an optional argument out
- See documentation/tools.md (Error Handling)
- Library: `System.Agents.Tools.Arguments`; `IO.SerializeArgumentErrors` is `InvalidArguments` and `IO.runValue` takes the declared arguments; `runErrorText`, `queryErrorText`, `developerErrorText`, `pathErrorText`, `scopeErrorText`

#### Script tools: numbers and booleans are accepted as arguments
- **Fixed:** a script tool that declares an argument as `number`, `integer` or `boolean` refused every call that followed its schema (`parsing Text failed, expected String, but encountered Number`). A JSON number or boolean is now passed to the script as plain text (`1.5`, `3`, `true`; `3.0` is `3`), in every `mode` and whatever `type` and `backing_type` say. Strings are passed as they are. The same goes for the scripts of skills, and for `tools.call` from a Lua script
- Arrays and objects are still refused. The message names the argument and what it takes, instead of showing a Haskell value: `invalid arguments: argument 'weight_kg': expected a string, a number or a boolean (declared type: number), but got an array`
- See documentation/binary-tool.md (Argument Values)
- Library: `ScriptTypes.collectArguments`, `scriptArgumentText`; `Bash.runScriptErrorText`

#### Helper agents: the caller knows what each is for, gets their mail in time, and survives their failures
- `prompt_agent_<slug>` tells the model what the helper is for: its `announce`, which until now only `describe_agent` showed. Without it, a 35B model asked every helper to describe itself, or asked the wrong ones first. **What to check:** the `announce` of an agent that others call is now read by their models, once per call of the model. A long one costs that many tokens each time
- **Fixed:** the mail that ends a `wait` (`io_helpers {"op": "wait"}`, or the `wait` capability) now comes with the wait's result. It came one completion later, so the model was told `{"woken_by":"mail"}` and nothing else, and asked again or made the answer up. The same goes for any mail that arrives while a round of tool calls runs: it is delivered with their results, not after the next completion
- **Fixed:** an interrupt that detaches running calls was shown to the model twice
- **Fixed:** in synchronous mode (the default of `agents-exe run`) a tool that throws ended the whole run; a helper whose own run fails does so. The call now fails, as it did in asynchronous mode, and the model reads why: `tool call failed: the agent registrar failed: ...`. A budget's refusal still stops the run
- A detached helper is told that it replies to its parent's mail by answering, without `io_message_parent`: a message sent with `expects_reply` had the 35B model weigh the two ways for more than 5000 tokens in some runs. The result of a detached call says that the helper is already at work on the request
- `describe_agent` and `derive_agent` say that they are only needed to narrow a helper, and the texts of `bindings`, `with` and `as` are shorter
- The message of a failed tool call, of a failed helper and of a failed session no longer carries Haskell call stacks
- From upkeep sweep #4, with a 35B model
- See documentation/agents-server.md (Detached helpers) and documentation/parameters-and-bindings.md
- Library: `Step.receiveMailAfterCalls`, `Engine.exceptionText`

#### Helper agents: narrowing is not offered where it is switched off, and `narrowableHelpers` switches it off for a whole agent
- **Changed:** the tool of a helper whose reference says `"narrowable": false` no longer has the arguments `bindings`, `with` and `as`. They were offered, and refused when used. An agent none of whose helpers may be narrowed no longer gets `describe_agent` and `derive_agent`. A call that passes one of the arguments all the same is refused, as before
- New agent field `narrowableHelpers`: `"narrowableHelpers": false` says it for every helper whose reference has no `narrowable`, those found through `toolDirectory` included. A reference with `"narrowable": true` still wins. For an agent that says nothing, see "narrowing is off unless the agent file asks for it" under Breaking Changes
- See documentation/parameters-and-bindings.md (Switching narrowing on)
- Library: `Base.Agent` gains `narrowableHelpers`; `Base.resolveNarrowable`

#### A tool may be held to the addresses its session was given
- New decorator for `toolCallPolicyConfig.wrappers`: `{"tag": "givenAddresses", "argument": "url", "from": ["notes_list"]}`. The tool opens only an address that stands, as it is, in a user message or in a result of a tool named in `from`. Any other is refused before the tool starts, with a sentence for the model. It keeps a page that misleads the model from having text of the session sent out in an address
- Not given: addresses the model wrote itself (also when a tool shows them back), the checked tool's own results, mail from other sessions, a tail call's or a compaction's prompt, and, for an agent called by another, its user messages
- Calls through a Lua script's `tools.call` and calls to tools a client declares are checked too. `agents-exe check` warns about a rule that matches no tool
- The web-summarizer example uses it
- documentation/binary-tool.md says that `agents-exe` never sets `AGENT_SESSION_JSON`
- See documentation/async-tool-calls.md (Only addresses the session was given)
- Library: `Session.GivenAddresses`, `Decorator.WithGivenAddresses`, `ToolExecutionContext.ctxSessionSoFar`, `AgentDeps.adHelperSession`

#### SQLite toolbox: every statement of a call runs, or none does and the call says so
- **Fixed:** `sqlite_{name}_query` ran only the first statement of its `sql` and dropped the others without an error. After `BEGIN; ...; COMMIT` the transaction stayed open: all later writes of the toolbox were lost when the process ended, and other processes got "database is locked"
- The statements of a call now run in order, as one transaction. When one fails, the call is an error that names it, and nothing of the call is kept. `BEGIN` and `COMMIT` work and aren't needed; a call that leaves a transaction open is an error, and nothing of it is kept
- `columns`, `rows` and `rowCount` are those of the last statement that returns rows. The rows of earlier ones are in the new `earlierResults`, and `statementsRun` counts the statements. The answer to a single statement is as before
- Versioned toolbox: one version per call. A call that failed makes no version any more, and leaves the current one where it was
- `PRAGMA foreign_keys = OFF` is refused: it switched the check off for every session until the process ended. `PRAGMA defer_foreign_keys = ON` at the start of a call moves the check to its end
- A read-only toolbox checks every statement of a call. `VACUUM` needs a call of its own
- SQL with a zero character is refused: what followed it was dropped
- The tool's description says so in about 230 more characters on a writable toolbox, 90 on a read-only one
- See documentation/tools.md (SQLite Tools)
- Library: `SqliteToolbox.QueryResult` has `resultStatementsRun` and `resultEarlier`; `executeWithDb` is replaced by `runCall`

#### SQLite toolbox: the model is told how the query tool answers
- The description of `sqlite_{name}_query` was the agent file's `Description` alone. It now goes on with what a 35B model got wrong: `SELECT sql FROM sqlite_master` for all tables with their columns, `rowCount` is 0 after a write that worked, `RETURNING` gives the new ids, foreign keys are enforced. On a versioned toolbox it also says what `restore_from` does for a read and for a write, and how to go back to the state before the first write. On a read-only one it says that `PRAGMA` is refused
- A statement refused on a read-only database is answered with the statement that shows the tables. It said `Write operation not allowed in read-only mode`, also for `PRAGMA table_info`
- The longer description is in every request: about 75 more prompt tokens for a read-only database, 340 for a writable one and 570 for a versioned one, counted by the server of that model
- From upkeep sweep #5, with a 35B model
- See documentation/tools.md (SQLite Tools)

#### SQLite toolbox: a REAL is written with its shortest digits
- `SELECT 2.35` answers `2.35`; it answered `2.350000000000000088817841970012523233890533447265625`. The value is the same double, to the model and through `tools.call`
- An infinite value is written as `1.0e9999` or `-1.0e9999` (it was the 309 digits of 2^1024); a reader of doubles takes them as infinity

#### A tool called from a script or by `tool-call` no longer prints itself to stdout
- **Fixed:** each such call wrote a `ToolCall {...}` line, arguments included, to stdout. Under `mcp-server` that put a line that is not JSON-RPC in the protocol stream; under `tool-call` it came before the JSON result, which is now all that is printed
- **Fixed:** the messages about the config directory created at first start, and `mcp-server` without any agent, go to stderr

#### Lua toolbox: a script is stopped at its time limit, whatever it does
- **Fixed:** `while true do end` never ended: in `agents-server` it held its session and a core for good. `time.sleep`, `http`, `fs` and `tools.call` gave the timeout error only once they returned. A script is now stopped at `MaxExecutionTimeSeconds`, in `pcall`, `xpcall`, coroutines and long pattern searches too, and a tool it called is cancelled. The error comes at most 2 seconds after the limit
- Cancelling a Lua tool call stops the script; it used to run on to its end
- Stopping a script tool called from a Lua script, or by `agents-exe tool-call`, also ends the processes it started, as for a tool the model calls: it runs in its own process group
- `timeout`, the tool's optional parameter, lowers the limit for one call; it did nothing. It cannot raise the limit
- **Fixed:** an exception in a module function is an error in the script, which `pcall` can catch. One the function did not expect ended the whole process. Returning or encoding a table that contains itself is an error too
- **Breaking:** scripts no longer have `io.read`, `io.lines`, `io.input`, `io.output`, `io.stdin`, `package.loadlib`, `package.searchpath`, `package.searchers`' loaders, `debug` but for `traceback` and `getinfo`, and `__gc` metamethods. They could block or run past the limit, and several reached files outside the `FileSandbox`; use the `fs` module
- The error reads `Lua script exceeded the time limit of N s` (was `TimeoutError N`)
- A loop of plain Lua instructions runs about twice slower
- See documentation/tools.md (Time limit)
- Library: `LuaToolbox.executeScriptWithin` takes a limit for the call; `LuaToolbox.Stop`; `registerStandardModules` and the `register*Module` functions that wait take a `Stop`; `applyTimeout` is gone

#### Skills from a git repository load, and `autoEnableSkills` turns skills on
- **Fixed:** an agent with a `SkillGitRepo` source did not load (`removeDirectoryRecursive:getSymbolicLinkStatus: does not exist`). It now does, and the skills' scripts run. The files are kept in `$XDG_CACHE_HOME/agents-exe/skills` (`~/.cache/...`), a directory per commit. Each load of the agent asks the repository for the latest commit of its default branch, for up to 30 seconds; a repository out of reach gives the files of the last load, with a warning
- `git` never asks for a password there, runs no hooks and fetches no submodules. Addresses are `https://`, `ssh://`, `user@host:path`, `file://` or a local path; `http://`, `git://` and `ext::` are refused, and so is a repository with a symbolic link that leads out of it
- **Loading an agent runs the repository's scripts** (`describe`), as for a skill directory: name only repositories you trust
- **Fixed:** `autoEnableSkills` had no effect. Its skills are now on from the first request, and the model can turn them off (`meta_deactivate_tool`)
- **Breaking:** a name in `autoEnableSkills` that none of the agent's `skillSources` has is an error, and the agent does not load. The message lists the skills there are
- **What to check:** an agent file that has `autoEnableSkills` already now gives the model those skills' tools, also in the sessions it continues, unless the model turned them off
- **Fixed:** a file in a skill's `scripts` that is not executable stopped the agent from loading. It is left out, as a script whose `describe` fails is. A symbolic link to a directory above itself no longer makes the search for skills go round in circles
- See documentation/tools.md (Skill Sources)
- Library: `Skills.Git`; `Skills.Source.loadSkillsFromSourceWith`, `traceWarning`, without `cloneGitRepo`; `Activation.OnDemandEnabled`; `Activation.Session.isActivationActive`; `AgentTree.treeWarning`, `tellingWarnings`

#### An agent file can limit what one run does, without buckette: `runLimits`
- An agent's new `runLimits` caps one run: `completions` (requests to the model), `tokens` (the total the provider reports), `toolCalls` (calls per tool name), and `maxOutputTokens` (one answer, sent to the provider as `max_tokens`, or `max_completion_tokens` to `api.openai.com`). An agent without it is unchanged. It needs no buckette, and works next to a `budget`
- Past a limit the run ends as one that buckette refuses does: `onLimit: "stop"` (the default) pauses the session with the reason (`budget_run_limit: ...`) as its status detail, `"degrade"` first asks for one last answer without tools. `run` and the `session` commands exit 75. A tool call over its limit does not run
- The count goes on while a run waits for a deferred call, over a pause, a tail call, a compaction and a restart. Resuming a session that a limit paused starts a new run. A helper's runs have their own file's limits
- `check` warns about a tool name in `toolCalls` that the agent does not have
- A run that buckette refuses under the `session` commands prints the reason and exits 75, as with `run` (it ended with the exception's text)
- The `web-summarizer` example sets it
- See documentation/budgets.md (Limits of one run)
- Library: `Base.Agent` gains `runLimits`; `Budget.Types.RunLimits`; `System.Agents.Budget.RunLimits`; `Session.Base.Agent` gains `ctxRefuseCall`; `OpenAICompletionConfig` gains `cfgMaxOutputTokens`; `Budget.Run.ReasonRunLimit`; `OneShot.budgetExit`

#### Lua toolbox: a tool that takes no arguments can be called
- **Fixed:** `tools.call(name, {})` sent `[]` as the arguments, which a script tool refused (`expected Object, but encountered Array`). It now sends `{}`, and so does `tools.call(name)`, which answered with the usage message
- An empty table inside the arguments, in `json.encode` and in a script's result is still `[]`; `tools.call(name, nil)` still sends `null`. See documentation/tools.md (Lua toolbox)

#### Lua toolbox: functions with several arguments read the right ones, and a tool description that matches
- **Fixed:** the Lua module functions that take several arguments read the wrong ones. `fs.write(path, content)` wrote a file named after the content, `fs.patch` searched for the wrong text, `text.split`, `text.find`, `text.gsub`, `text.startswith`, `text.endswith` and `text.sub` gave wrong results, `http.post(url, body)` sent the URL as the body, `http.request` always answered `Invalid URL`
- **Fixed:** `http.get(url, {headers = ...})` ended the whole process, `agents-server` included. So did a `text` function given bytes that are not UTF-8. Headers now reach the server, and such bytes become U+FFFD
- `text.split`, `text.find`, `text.gsub` and `fs.patch` refuse an empty separator or search text with `nil` (`false`) and a message; `fs.patch` refuses a file that is not UTF-8
- **Changed:** the header names of an `http` response are plain lowercase, `r.headers["content-type"]`; they had quotes inside the name
- Floats in a script's result and in the arguments of `tools.call` have their shortest digits (`0.1`, was some 55 digits)
- The description the model reads gives each function's arguments and results, the real shape of a script's result (a JSON array of what it returns), what is in `result_txt`, and an example that calls a tool of `AllowedTools`. It used to describe a `{"values", "executionTime"}` object and call a tool that does not exist. A `not-allowed` answer lists the tools that can be called
- See documentation/tools.md (Lua Tools)

#### Lua toolbox: `tools.call` gives the tool's output ready to use
- The result of `tools.call` has two more fields. `output`, when the status is `ok`, is what the tool gave: `{columns, rows, rowCount}` for a SQLite query, and for a script tool or any other that gives text, a table when that text is a JSON object or array, else the exact text. `error`, for any other status, is the message. So `tools.call("bash_shipping-cost", {...}).output.cost_eur` replaces `json.decode(json.decode(r.result_txt).data).cost_eur`, which a 35B model got wrong in its first script every time (28 of 28 sessions, upkeep sweep #3)
- **Existing scripts keep working:** `status`, `result_txt`, `duration` and `trace_id` are as before, and `json.decode(r.result_txt).data` still is the exact text of a script tool. Two things to know: a script that returns the whole result (`return tools.call(...)`) now returns the new fields too, and a large output takes more of the script's `MaxMemoryMB`, since the script holds it both ways
- The tool's description and its example show only `output` and `error`
- **Fixed:** a script tool that printed bytes that are not UTF-8 made `tools.call` fail with a decoding error. They are now U+FFFD, as when the model calls the tool
- See documentation/tools.md (Lua toolbox, `tools.call`)
- Library: `LuaToolbox.Modules.Json` exports `decodeJson` and `aesonToLuaValue`

#### An image from an MCP tool reaches the model and the web UI as an image
- A PNG, JPEG, GIF or WebP in an MCP tool's result (a screenshot, a chart) is sent to the model as an image, in its place between the texts, and drawn in the agent's turn of the web UI. The model used to read `(N base64 characters left out)`. The terminal UI and `session-print` name its type and size
- The type is that of the bytes, not the one the server declares. An SVG or anything else called an image is not drawn, and the model reads why. Up to 5 MB an image and 20 MB a result. Audio and files (`resource.blob`) are given by type and size, as before
- **What to check:** an agent whose MCP tools answer with images now sends them, in every later request too: they cost tokens. `"sendImages": false` in the agent file sends a line instead. A result with an image is no longer JSON for the model: its texts come as they are, after `{"isError":true}` when the tool failed
- **Changed:** when a provider refuses a request that holds images, it is made once more with a line in place of each, for any tool's image. A model that takes none answered every later request of such a session with an error. An image the user attaches before any tool call is still an error there
- **Changed:** an image a tool answered with counts for at most 6000 bytes towards `compaction.trigger.contextBytes`, and a file shown with `show_file` for the line the model gets. With their base64 counted, a session was compacted before the model saw the image
- **Changed:** the web UI also draws the images of bash tools (`output-media-type`). The search index and the summary of a compaction hold the texts of a result that has images; they had `[text and media]`
- Lua scripts get what they did: the whole MCP result, with the base64
- See documentation/tools.md (Images in an MCP result)
- Library: `MCP.ResultImages`; `Base.Agent` gains `sendImages`; `OpenAICompletionConfig` gains `cfgSendImages` and `cfgRefusedImages`; `LLMs.OpenAI.Trace` gains `ImagesRefused`; `Media.Types.contentPartText`, `rasterImageMime`, `isRasterImage`

#### Lua toolbox: an MCP tool that fails is an `error` for the script, and `output` is what it gave
- **Fixed:** a result an MCP server marks as an error (`isError`) reached a script as `status = "ok"`. The status is now `error`, and `error` is the text of the result. A script that stops when the status is not `ok` now stops there. The whole MCP result is still in `json.decode(r.result_txt).data`, so a script that read `isError` from it still works
- `output` of an MCP tool is its `structuredContent` when the server sends one, else its text (a table when that text is a JSON object or array), else, when it holds an image or a resource, the whole MCP result. So `r.output.found` replaces `json.decode(json.decode(r.result_txt).data.content[1].text).found`
- **Fixed, for the model's own calls too:** one image, embedded resource, resource link or audio item made the whole result unreadable (`calling error: Nothing`), and so did a missing `content`. They now arrive. The model reads such a result without the base64 data, and reads `structuredContent` when there is no text
- **Fixed:** when an MCP server exits, a call to it waited for ever, or ended `agents-exe run` with `thread blocked indefinitely`. The call now fails, for a script and for the model
- **Changed:** the errors of a call that never became a result read as text, `MCP tool error: the MCP server refused the call: Unknown tool: x (code -32602)`, not as a quoted Haskell value
- **Changed:** `agents-exe mcp-server` marks the answer of an agent that failed with `isError`
- See documentation/tools.md (Lua toolbox, `tools.call`; MCP Tools)
- Library: `Mcp.CallToolResult` gains `structuredContent`, `Mcp.Content` gains `OtherContent`, `annotations` of a content item are a JSON value; `Mcp.resultText`, `resultErrorText`, `resultForModel`; `Tools.Base.mcpCallResult`

#### Lua toolbox: large numbers and infinities are no longer wrong values
- **Fixed:** `json.decode` wrapped a whole number outside the 64-bit integers (`10000000000000000000000` gave `1864712049423024128`, `1.0e9999` gave `0`), and a huge exponent such as `1e1000000000` took all the memory. Such a number is now a float, `math.huge` or `-math.huge` when too large for a double. An exponent of 19 digits or more, which wrapped too, is refused
- **Fixed:** `json.encode`, `tools.call` arguments and a script's result wrote a 64-bit integer through a double (`math.maxinteger` as `9223372036854775808`), an infinity as 309 digits and a NaN as a number of as many. Integers are now exact, an infinity is `1.0e9999` or `-1.0e9999`, and a NaN is an error
- See documentation/tools.md (Lua toolbox, Numbers)

#### Serve: an agent can ask each person for their own LLM key
- An agent file's new `apiKeyParam` names a `secret`, `session`-scope parameter whose value is the key the agent calls its model with (with `"apiKeyId": ""`). The web UI shows a password box naming the endpoint; the API and MCP take the key among `params`. Agents without it are unchanged
- The key is kept in the server's memory only: never in the database, a file, a log, a trace, an event or an answer, and tools, bindings and helpers' `with` cannot read it. It is blanked when the model's server quotes it back
- It is forgotten at a restart, after `--live-session-ttl` of idle time, on a `401`, and a fork does not have it. The session then asks again (`409 params_required`) instead of calling without a key. `GET /v1/agents/:slug` and `GET /v1/sessions/:id` gain `llm_key` (`param`, `endpoint`, and `set` for a session)
- It is sent to one endpoint only: helpers use it when they have the same `apiKeyParam` and `modelUrl`, redirects are not followed, a stored agent cannot have an `apiKeyParam`, and in a template a session fills in `modelUrl` may depend on closed (`one-of`) parameters only
- **Changed:** the error for a request body that is not JSON (`400`, and `-32700` over MCP) no longer quotes the parser's message, which held a piece of the body
- See documentation/agents-server.md (A key each person types)
- Library: `System.Agents.TypedKey`; `Base.Agent` gains `apiKeyParam`; `AgentDeps` gains `adTypedKey`; `AgentDescriptor` gains `adLlmKey` (`LlmKeyRequest`); `Runner.sessionLlmKey`; `HttpClient.newRuntimeForTokens`; `AgentTree.InvalidKeyParam`

#### `serve` gets and renews its own TLS certificate (`--acme-domain`)
- `agents-exe serve` and `agents-server` can serve HTTPS without a proxy, with certificates from an ACME server such as Let's Encrypt: `--acme-domain`, `--acme-contact`, `--acme-directory` (`letsencrypt`, `letsencrypt-staging` or a URL; no default) and `--acme-state-dir`, all four needed. `--acme-challenge` picks `tls-alpn-01` (default, port 443) or `http-01` (port 80). Without these options nothing changes
- `--port` then speaks HTTPS only: before the first certificate, or when an order fails, it refuses plain HTTP rather than fall back to it. A failed order is logged (`certificate.failed`) and tried again; the server stays up. `--socket` stays as it is; `--no-tcp` is refused together with these options
- `--acme-http-port` (80 with `http-01`) is a plain HTTP listener that only answers challenges and redirects to HTTPS. `--acme-public-port` is for a public HTTPS port other than 443
- The keys are created `0600`, in a state directory that is `0700` and refused when other users can access it
- See documentation/agents-server.md (HTTPS with its own certificate) for the DNS, ports and permissions it needs. Tried against Pebble only, not yet against Let's Encrypt: `checks/acme-e2e/run_e2e.py`
- New dependencies: `acme-not-a-joke`, `acme-not-a-joke-wai`, `acme-not-a-joke-warp`, `warp-tls`; the freeze file's `index-state` moves to 2026-12-26 for them
- Library: `ServerOptions` gains `soAcme`, `ServerFlags` gains `sfAcme`

#### `serve --no-tcp`: listen on the Unix socket only
- `agents-exe serve` and `agents-server` take `--no-tcp`: with `--socket PATH`, the server listens on that socket and opens no TCP port, so another local program cannot reach an unauthenticated server through loopback. It refuses to start without `--socket`. Without the option nothing changes: `--socket` is still in addition to `--bind`/`--port`
- With it, `server.started` logs `bind` and `port` as `null`, `/openapi.json` names no server address, and the chat page is served whatever `--bind` says. The origin check applies as over TCP: behind a reverse proxy, name the public origin with `--cors-origin`. See documentation/agents-server.md (On a Unix socket only)
- Library: `ServerOptions` gains `soNoTcp`, `ServerFlags` gains `sfNoTcp`

#### Lua scripts can use the helper tools: detached `prompt_agent`, `io_helpers`, `io_message_parent`
- A tool a Lua script calls with `tools.call` now runs as a call of the calling session: it gets the session's mailbox and mail router, spawn-session and the runner's sub-agent hook, watch/unwatch, cancel, sandbox, parameters and bindings. From a script, `io_prompt_agent_<slug>` with `"mode": "detached"` starts a helper of the calling session (its reports are that session's mail, `maxDetachedHelpers` counts it), `io_helpers` (`list`, `send`, `status`, `stop`, `wait`) works on that session's helpers, and a detached helper's script can call `io_message_parent`. They used to answer "detached helper sessions are not available in this context", "helper sessions are not available in this context" and `PortalToolNotFound "io_message_parent"`. A tail call from a script is still refused
- The portal sees the tools the model's calls see: the agent's tools and its session's tools (declared tools of an `agents-server` session, `io_message_parent` of a detached helper), still filtered by the toolbox's `AllowedTools` and by tool isolation
- A script's tools also now run in the session's sandbox and with its parameters and bindings, as the model's calls do; they used to run on the host, without them
- `io_helpers {"op": "wait"}` and `wait` from a script block the script, which is stopped at its toolbox's `MaxExecutionTimeSeconds`: a wait that would not end at least a second before is refused with an error saying how long the script may still wait. See documentation/tools.md (Tool Portal: Which tools a script sees, and as whom) and documentation/agents-server.md (Detached helpers)
- Library: `ToolPortal.makeToolPortal` and `callToolViaPortal` take `IO [ToolRegistration]` (was a `TVar`); `ToolPortal.portalCallContext`; `ToolExecutionContext` gains `ctxDeadline`

#### Lua toolbox: `fs.search` finds lines, `fs.read` reads a range of them
- `fs.search(path, text)` gives the lines that contain a text, as an array of `{line, text}`. The text is exact, never a pattern. The path is a file, or a directory: then each match also has its `path`, and hidden, binary and git-ignored files are left out, as in search-files. `fs.search(path, text, n)` adds `around`, the text with `n` more lines (at most 100) before and after
- `fs.read(path, first, last)` gives only those lines, without the line break after the last one. `last` can be left out. A `first` past the end gives `nil` and the number of lines. A second argument that is not a line number is refused; it was ignored
- Both keep to the `FileSandbox`, like the other `fs` functions. A file over its `fsbMaxFileSize` now gives `nil` and a message with both sizes, also in a plain `fs.read`; it said `PathNotAllowed`
- The tool description shows `fs.search` first, with an example, also next to the example of a tool call. Before, a 35B model returned a whole 400-line file to change one line, in 28 of 28 sessions (upkeep sweep #3)
- **Fixed:** a file `fs.read` could not read gave `user error (no such file or directory: x)`; it is now `no such file or directory: x`
- See documentation/tools.md (Lua Standard Library Modules, fs Module and Sandbox)
- Library: `Tools.FileSearch`, the directory search shared with search-files

#### search-files and recursive listings skip build and vendor trees (`.gitignore`)
- **Behaviour change:** `search-files` on a directory, a recursive developer-toolbox `list-directory` and `traverse-directory` leave out what `.gitignore` ignores when the directory is in a git work tree (`git ls-files --others --ignored --exclude-standard --directory`), and outside one the directories `dist-newstyle`, `.stack-work`, `node_modules`, `target`, `_build` and `__pycache__`. They are pruned, not walked. Before, `dist-newstyle/` (thousands of files in a Haskell checkout) was read like source, and since `search-files` reads at most 5000 files in path order it could crowd `src/` out of a search of `.`
- The result says what was left out: `ignored` (`count`, `by`, the first ten `paths`, a `note`), present only when something was; a search that matched nothing also says so in `hint`. `include_ignored: true` (also `"true"`) restores the old behaviour, and naming an ignored directory as `path` lists or searches it. One-level listings and the system toolbox's `list-directory` are unchanged. The commands run where the files are (host or session instance); without `git` or `find` nothing is skipped. See documentation/tools.md (Ignored paths)
- Library: `ListDirectoryOp` gains `skipPaths`; `ListingArgs` gains `listingArgIncludeIgnored`; `DirectoryListingResult` gains `listingIgnored`; `SearchOptions` gains `searchIncludeIgnored`, `SearchResult` gains `searchIgnored`; `DirectoryListing.IgnoredPaths`, `IgnoreSource`, `defaultSkippedDirNames`, `parseGitIgnoredOutput`, `normalizeIgnored`, `isSkippedPath`, `dropSkipped`; `ToolFs.fsIgnoredPaths`

#### Example agent: summaries of public web pages, driven by projectz
- `demo-agents/web-summarizer`: an agent that reads a list of links, about 20 a run, and posts a short preview and summary of each, started by a projectz schedule in pull mode. The how-to (setup, stopping, limits, what a hostile page could still do) is documentation/web-summarizer.md
- Its only tool of its own, `read-page` (Python 3.9+, standard library only), opens public `http`/`https` pages: every address a name resolves to must be public, the connection goes to the checked address, redirects are checked again, and size, time and redirects are bounded
- Checks with made-up pages and stand-ins for the model and projectz: `checks/web-summarizer/`. Not yet run with a real model or a real projectz binding

#### Bash tool sandbox: DNS works under `net: host`
- A sandboxed bash tool with `"net": "host"` can now resolve hostnames on a systemd-resolved machine. `/etc/resolv.conf` there is a symlink into `/run/systemd/resolve`, which the sandbox did not have, so every lookup failed (curl: "could not resolve host") while raw IP addresses worked. At each call `agents-exe` follows `/etc/resolv.conf` and, when it points outside the system paths, makes its target readable: `--ro-bind-try` under bwrap, a read rule under Landlock. That is the target's directory when it is at least three levels deep (`/run/systemd/resolve`), else only the file. `net: none` is unchanged. A tool that listed `/run/systemd/resolve` in `sandbox.fs.read` as a workaround can drop it. See documentation/binary-tool.md (DNS under `net: host`)
- Library: `ScriptRuntime.resolverPaths`, `resolverPathsFor`; `bwrapArgs` and `landlockRules` take the resolver paths (used for `net: host` only)

#### Session sandboxes: operator limits on host directories, host network and disk
- New options of `serve`, `agents-server`, `run` and `tui`, for a server whose agent authors are not trusted with its account. Without them nothing is refused or limited, as before
- `--session-sandbox-no-host-mounts` refuses every host directory in a session's container; `--session-sandbox-allow-mount DIR[:rw]` (repeatable) refuses all but the listed ones. Paths are resolved first (`..`, symlinks), a container engine's socket and the directories above it are always refused, and the directories of an agent's bash tools count. `--session-sandbox-no-host-network` refuses `net: host`
- An agent that asks for more fails to load, naming the key and the option. The check runs again each time a container is created or started (resume, restore, recover, fork, helpers, MCP probes), so sessions recorded before are covered; a container found running at the server's start is stopped
- `--session-sandbox-disk-mb N` limits what one session writes in its container, its earlier snapshots included. It is measured every 5 seconds and the container is stopped beyond, with the reason in `sandbox.failed`, the record and the next tool calls. It is not a hard limit: see documentation/session-sandboxes.md (Operator limits) for what it misses. `resources.diskMb`, which was accepted and ignored, now lowers that limit for its agent
- **Behaviour change:** `--session-sandbox-disk-quota-mb` counts what snapshots add: shared layers once, and not the images sessions started from. It used to count the whole image in each snapshot, so it was reached too early
- **Fix:** an image name starting with a dash is refused; it was read by `podman create` as an option (`--network=host`)
- `GET /healthz`: `sandboxes` gains `disk_mb` and `disk_quota_used_bytes`; `GET /v1/sessions/:id/sandbox`: `limits` gains `disk_mb`
- Library: `SessionSandbox.Limits`; `SandboxConfig` gains `scHostMounts`, `scHostNetwork`, `scDiskMb`; `Manager.operatorRefusals`, `diskTick`, `watchDisk`, `totalQuotaBytes`; `SandboxBackend` gains `sbDiskUsed`, `sbImageLayers`; `SandboxError` gains `SandboxDiskExceeded`; `PodmanConfig` gains `pcDiskMeasured`

#### Session sandboxes: Linux capabilities for the container (`capAdd`)
- A new `sessionSandbox` key, `capAdd` (for example `["NET_RAW"]`, which `ping` needs), adds Linux capabilities to the session's container (`podman create --cap-add`). Names are normalized (case, an optional `CAP_` prefix); `ALL` and anything that is not a capability name are refused, naming the key. Without it, nothing changes, and records stored before it read back the same
- The operator allows each capability with `--session-sandbox-allow-cap CAP` (repeatable; `serve`, `agents-server`, `run`, `tui`). None is allowed by default. An agent naming one that is not allowed fails to load, and the check runs again whenever an instance is created or restored, so withdrawing a capability also covers sessions recorded with it. See documentation/session-sandboxes.md (Capabilities: `capAdd`)
- Library: `SandboxSpec.specCapAdd`, `Spec.normalizeCapability`; `SandboxConfig.scAllowedCaps`, `Manager.capsNotAllowed`; `SessionSandboxFlags.ssfAllowedCaps`

#### Directory listings: no file access without a sandbox, symlinks resolved right
- **Behaviour change (security default):** a developer toolbox whose only file capabilities are `list-directory` / `traverse-directory` and that has no `FileSandbox` now refuses every path, like `read-file-range`, `search-files` and the other file capabilities (the default developer sandbox denies all). It used to list any directory on the host. The refusal says the toolbox has no file access configured; add a `FileSandbox` (e.g. `DirectoryRecursive "."`) to keep listing. A toolbox with a `FileSandbox`, or with another file capability, is unchanged
- A listing resolved a relative symlink against the link's file name instead of its directory, so it followed the link to the wrong place (relative to the working directory) or failed; it now resolves it as the system does. An entry reached through a link keeps the link's path (it used to show the target's path, outside the listed directory), with the target's type and size
- A recursive listing no longer follows a link to a directory it is already inside of (`.`, `..`, the listed root): the link is listed as `symlink`, so it cannot recurse forever. A broken link is listed as `symlink` instead of failing the listing
- System toolbox `list-directory` uses the same listing as the developer toolbox, so it gets the same symlink handling (and reports `symlink` / `other` entries)
- See documentation/tools.md (List-Directory Capability: Symlinks; File Sandbox for Developer Tools)
- Library: `DeveloperToolbox.Init.fileCapabilities` includes `DevToolListDirectory` and `DevToolTraverseDirectory`; `SystemToolbox.Directory` drops its own `collectEntries` for `DirectoryListing.listDirectory`

#### Directory listings are capped and compact (list-directory, traverse-directory)
- `list-directory` (developer and system toolboxes) and `traverse-directory` return at most `max_entries` entries (default 200, at most 1000), and at most 24 KB of them, sorted by path. Before, a recursive listing at a repository root returned every entry of `dist-newstyle/` or `node_modules/`, far past the 32 KB `toolResultMaxBytes` cut, which then dropped the middle of the listing. The result says `entryCount` (all matches), `shown` and `truncated`; a truncated one has a `hint` naming the subdirectories with the most entries and how to narrow (`path`, `name_patterns`, `recursive=false`, `max_entries`)
- **Output change:** the default result carries `listing`, one line per entry (`dir/`, `file<TAB>size`), instead of `entries`, a ~170-byte object per entry. `details: true` returns the `entries` objects as before. A client reading `entries` from these tools' results passes `details: true`
- System toolbox `list-directory` now reports file sizes (it always sent `size: null`)
- See documentation/tools.md (List-Directory Capability)
- Library: `DirectoryListingResult` moves to `DirectoryListing` (re-exported by `DeveloperToolbox.Types`), holds `FileEntry` values and gains `listingDetails` and `listingHint`; `ListingArgs` gains `listingArgMaxEntries` and `listingArgDetails`; `defaultListingArgs`, `mkListingResult`, `compactEntryLine`, `defaultListingMaxEntries`, `maxListingMaxEntries`, `listingMaxBytes`. `executeListDirectory` (both toolboxes) and `executeTraverseDirectory` take a `ListingArgs`

#### File discovery a ~25B model gets right the first time (list-directory, search-files)
- `list-directory` (developer and system toolboxes) and `search-files`: `path` is optional and defaults to `.`, so "search the repository for X" works without a guess at the root. `name_patterns` given as one string (`"*.hs"`) counts as a one-pattern list, and `recursive` / `include_hidden` accept `"true"` / `"false"`: both used to be dropped silently, listing every file or one level only. Entries are sorted by path
- System toolbox `list-directory`: the schema declared `order_by`, which was ignored, and not `name_patterns`, which works; it now declares `name_patterns` and no `order_by`
- A developer toolbox with only `list-directory` / `traverse-directory` ignored its configured `FileSandbox` and listed any directory. A configured sandbox now always applies (and one with no `FileSandbox` now refuses every path: see "Directory listings: no file access without a sandbox" above)
- A refused path now says why: a toolbox with no file access configured says so (a model used to try path after path), otherwise the refused path and the reason
- `search-files` on a directory with more than 5000 files (read in path order, so `dist-newstyle/` can crowd out `src/`) now sets `truncated` and says how many files were not read, instead of missing matches without a word
- Schema and `help`: `name_patterns` matches file names, not paths; `traverse-directory` points to `list-directory` (recursive + `name_patterns`) or `search-files`. See documentation/tools.md (List-Directory Capability, search-files)
- Library: `DirectoryListing.ListingArgs`, `parseListingArgs`; `DeveloperToolbox.Directory.checkSandboxPath`

#### Serve web UI: browse, view and download a session sandbox's files
- `agents-server`/`serve`: `GET /v1/sessions/:id/sandbox/files?path=` lists a directory of the session's running container and `GET /v1/sessions/:id/sandbox/file?path=[&download=1]` serves one file (`nosniff`, `Content-Security-Policy: sandbox`, `Content-Disposition`). Both read with an exec inside the container, never from the host and never starting it (`409 sandbox_not_running`); a file past `--session-sandbox-file-max-mb` (20 by default) is `413`
- Chat page: a **files** button next to the sandbox badge: a listing with breadcrumbs, a viewer (images and SVG as `<img>`, CSV/TSV as a table, text, HTML in an `<iframe sandbox>` without same-origin, or as source) and a download button per file. See documentation/session-sandboxes.md and documentation/agents-server.md

#### LLM HTTP errors keep the provider's error message
- A non-2xx answer from the LLM endpoint used to fail the session with only the status. The error now carries the provider's message (`error.message`, else `error`/`message` as a string, else the body), on one line, `Bearer` tokens blanked, cut to 1 KiB. A non-JSON error body on the non-streamed path is kept as text instead of failing with "json decode body error"
- `agents-server`: `session.failed` gets the category `llm_context_overflow` when that message says the request is too long for the model's context. See documentation/agents-server.md (Logs)

#### Lua toolbox: HTTP denylist mode, `DeniedHosts`, re-checked redirects
- A Lua toolbox's `HttpMode` is `"allowlist"` (the default: only `AllowedHosts`, existing configs unchanged) or `"denylist"` (every host except `DeniedHosts`; a non-empty `AllowedHosts` is then a parse error). `DeniedHosts` applies in both modes and wins over `AllowedHosts`; an IP-literal entry also refuses hosts that resolve to it. `AllowedHosts` may be left out
- **Behaviour change:** redirects are followed by hand (at most 10 hops) and each hop is checked again; before, a redirect from an allowed host could reach any host. See documentation/tools.md (HTTP access: allowlist or denylist)

#### An agent can show a file to the user: `show_file` (`show-file` capability)
- A new system toolbox capability, `show-file` (JSON and tramaj agent files; off unless listed), gives the agent a tool of its own, `system_<Name>_show_file(path, caption?)`. The file is read inside the session's sandbox when the session has one (capped by `--session-sandbox-file-max-mb`), else on the host within the toolbox's `FileSandbox` (deny-all when none; 20 MiB cap). A missing, refused or oversized file is an error result
- The web UI renders a presented file in the agent's turn, with the sandbox file browser's viewer (image, SVG, CSV/TSV table, text and code including `.tramaj`, HTML in a sandboxed iframe), its caption and a Download button
- The model is not sent the bytes: it gets one line, `[shown to the user: plot.png (34 KB, image/png), caption: ...]`. `ShowFileToModel: true` (tramaj `showFileToModel`) also sends a raster image; an SVG, text or other file never. See documentation/tools.md (Show-File Capability)
- Library: `Media.Types.PresentedFile`, `ContentPart` gains `PresentedPart` (JSON part type `presented`), `presentedModelText`, `presentedImageForModel`; `CallResult` gains `PresentedFileResult`; `SystemToolCapability` gains `SystemToolShowFile`, `SystemToolboxDescription` gains `systemToolboxShowFileToModel`; `SystemToolbox.executeShowFile`; `SessionSandboxHook` gains `sshReadFile`; `Session.Step.partsMedia`. A tool response made of one text part is now sent to the LLM as a plain string

#### A cap on one tool result's size in an LLM request (`toolResultMaxBytes`)
- A new agent field, `toolResultMaxBytes` (JSON and tramaj agent files), caps the text of each tool result a request to the LLM carries. A longer one is sent as its head and tail, cut on character boundaries, around a line saying how many bytes were left out. **On by default at 32768 bytes**; `0` turns it off, a negative value is refused. One oversized result (a session on a 65,536-token model went from about 52k to 72k tokens after one) used to make every resume fail with a 400 until the compaction threshold was lowered
- The cut is made when the request is built: the session, the UI and `session print` keep the whole result, and sessions that stored an oversized result before resume. It covers every tool message of the request (earlier turns too) and text only: text and JSON responses, media sent as text; images and PDFs are unchanged. See documentation/agents-server.md (One tool result's size)
- Library: `Base.toolResultMaxBytes`, `defaultToolResultMaxBytes`, `effectiveToolResultMaxBytes`; `Session.OpenAI.buildOpenAIPayloadWith`, `capToolResultText`, `OpenAICompletionConfig.cfgToolResultMaxBytes` (`buildOpenAIPayload` is `buildOpenAIPayloadWith Nothing`)

#### agents-server: `session.failed` logs why
- The `session.failed` log line now carries `reason`, the session's `status_detail` with credential headers and `Bearer` tokens blanked and cut to 4096 characters, and `category`, a short cause read off it (`llm_connection`, `llm_timeout`, `llm_http_status`, `llm_bad_response`, `llm_error`, `narrowing_lost`, `conflict`, `tool_error`, `budget_refused`, `cancelled`, `other`). Other log lines are unchanged. See documentation/agents-server.md (Logs)
- Library: `HostTrace` gains `HostSessionFailed`, traced in place of `HostRunnerTrace "session.failed"`

#### Serve: an agent's and a session's tool list, live
- `agents-server`/`serve`: `GET /v1/agents/:slug/tools` and `GET /v1/sessions/:id/tools` list the tools as they stand at the time of the call: each tool's name, description, source (`{kind, name}`: bash, mcp, openapi, postgrest, helper, builtin, lua, skill, declared, session, meta), argument schema as the model gets it, activation and whether it is `active` (on-demand toolgroups the session activated, its own declared tools, `whenUnbound: "expose"` arguments its parameters bind hidden again), and flags `isolated`, `run_as`, `budgeted`, `resources`, `background`, `deferred`. Each MCP server comes with its tool list as the server last gave it (it follows `tools/list_changed`), and what differs from the tools the agent registered at load (`not_registered`, `no_longer_listed`). A `fingerprint` changes when the list does. Same auth as the other agent and session routes (owner only for a session)
- Chat page: a **tools** header button shows the list in place of the conversation, for the open session or, on New chat, for the agent chosen in the sidebar: one card per tool with its flags, the schema collapsed, a filter, and the MCP servers with any change they announced. It reads the list again every 5 seconds while open and redraws only on a change; works at phone widths
- Library: `System.Agents.Host.ToolList` (`agentToolList`, `sessionToolList`, `ToolList`, `ToolEntry`, `McpServerTools`); `ProgressiveDisclosure.discloseTools`, `Disclosure`, `visibleTools`; `OSAgentNode.osNodeMcpServers`, and `ToolLoader.loadAgentTools` takes the TVar it fills; `Runner.sessionToolSetup`, `SessionToolSetup`

#### Serve mode: proposed values for agent template parameters (a model picker)
- An agent template can annotate a parameter a session supplies with values to choose from, using a tramaj constraint: `!constraint("one-of", $ctx.model, [...])` accepts only those values, and `!constraint("proposed", $ctx.tone, [...])` accepts others too. The list can be computed, for example `map($models, (m) => $m.name)`. `agents-exe` evaluates templates in concrete mode, which ignores these annotations
- The server reads them with tramaj's symbolic evaluation. Each `!` statement is sliced out with the bindings it reads, and evaluated with the missing parameters seeded as symbols. `GET /v1/agents` lists the values in `template_parameters[].proposed`, plus a new `closed` flag. `POST /v1/sessions` refuses a value outside a `one-of` list (`422 template_failed`); the check runs only when a session is created
- The probe fills a missing parameter with its declared literal default, else its first proposed value, else a generic placeholder (the default came second until a later fix). A template that looks a row up by the parameter (a table of models) now loads in `serve` mode instead of failing
- Chat page: the New-chat form draws a select for a parameter with proposed values. "Other…" and a text field appear only when the list is open. When every field is a closed select, the form's hint says each value is one of the listed choices instead of advising JSON
- Example: `examples/agent-templates/model-picker.tramaj`. Library: `Template.templateProposals`, `annotationSlices`, `Proposal`; `TemplateParam.tpClosed`

#### Serve mode: agent template parameters as a form on New chat, pinned per session
- `agents-server`/`serve`: a root agent file that is a `.tramaj` template reading parameters the operator did not supply (`--set`, `--params-file`, ...) no longer fails the start. `GET /v1/agents` lists it with `template_parameters` (`{name, required, description, default, proposed}`, from the agent's `parameters`; `proposed` is empty for now), and `POST /v1/sessions` takes the values in `template_params`, passed to the template as `--set-json` would (a JSON string as `--set`). `422 template_params_required`, `unknown_template_params`, `template_failed`
- The values are pinned: stored with the session (`template_params` on its metadata; SQLite migration 9, Postgres migration 8) and used again on resume, recovery after a restart and fork. One agent tree is loaded per distinct set of values. Continuing a session into such an agent is refused (`continue_refused`)
- Chat page: after **New chat** with such an agent, a form asks for the values (pre-filled from a literal default; a JSON switch per field) before the first message; an open session shows its values read-only behind a `config` badge. Works at phone widths
- Library: `Template.probeTemplate`, `TemplateProbe`; `Params.Types.TemplateParam`; `Host.TemplateAgent`, `hostTemplateAgents`, `lookupTemplateAgent`, `instantiateTemplateAgent`; `Runner.createSessionWithTemplate`; `SessionMeta.smTemplateParams`; `AgentDescriptor.adTemplateParams`; `RunnerError.TemplateParamsRequired`, `UnknownTemplateParams`, `TemplateFailed`

#### Budgets: isolated and run_as tool calls report what they used
- A budgeted call under `--isolate-tools` is charged what its worker reports instead of its declared amount: the envelope has `"reportResources": true`, and the result envelope may carry `"resources"` (the tool's report) and `"measured"` (the worker's measures). A bash tool with `runtime.run_as` can write its `AGENT_RESOURCE_REPORT` (directory mode 711, file pre-made under a random name, mode 622)
- The declared amount stays the cap and the fallback: a `reserve` reported above it commits it (new trace `budget.report_clamped`); a worker that crashes, is killed, exits with an error, answers for another token or sends a malformed report costs it (`budget.report_missing`). An error envelope that carries a report is a failed call (`on_failure`)
- Library: `Isolation.IsolationUsage`, `executeReporting`, `DeploymentRunner.drExecuteWithUsage`, `IsolationEnvelope.ieReportResources`, `IsolationResultEnvelope.ireResources`/`ireMeasured`; `Bash.withResourceReportFile` takes whether the tool runs as another user; `Trace.BudgetReportClamped`

#### Session sandboxes: recover a session stuck in failed or ready
- `agents-server`/`serve`: `GET /v1/sessions/:id/sandbox/recover` says what recovering a stuck sandbox would do (the session's status, the sandbox's state, container, last error, last good snapshot, snapshots podman no longer has, and for `keep` and `discard` what each keeps and loses); `POST /v1/sessions/:id/sandbox/recover {"choice": "keep" | "discard", "resume"?}` does it (owner only, like the other session routes). `keep` commits the container as a snapshot (`reason: recover`) and restarts from it; `discard` restarts from the last good snapshot the backend still has, or the image. `409 run_in_progress` while a run uses the sandbox, `409 sandbox_recover_refused` for `keep` with no container left
- A recovery never deletes a snapshot: its own and the last good one before it are exempt from retention until the session is deleted; it waits for the startup reconciliation (one lock). Event `sandbox.recovered`, log line `sandbox.recovered`, and a generated line tells the model at its next run
- Reconciliation no longer drops a podman image of a session that still has a record (`kept` in `sandbox.reconciled`), nor lists another store's images on the same host (podman lists snapshots by host and store label)
- Chat page: the sandbox badge opens a recovery panel (one card per choice, stacked at phone widths), marked `recover` when stuck. TUI: `Meta+R` (`recover-sandbox`)
- Library: `Manager.recoveryPlan`, `recoverSandbox`, `RecoverChoice`, `RecoveryPlan`, `RecoveryOutcome`, `ReconcileReport.rrKeptSnapshots`; `SandboxBackend.sbSnapshotExists`; `SnapshotReason.ReasonRecover`; `Runner.sandboxRecoveryPlan`, `recoverSessionSandbox`; `Client.sandboxRecoveryPlan`, `recoverSandbox`; `Command.SandboxRecoveryPlan`, `RecoverSandbox`; `Reply.RJson`; `HostTrace.HostSandboxRecovered`
#### Serve web UI: more markdown in agent replies
- The chat page (`agents-exe serve`, `agents-server`) now draws headings, bullet and numbered lists (nested, and keeping their first number), blockquotes, horizontal rules, `*italics*`, and links (`[text](url)`, `<url>`, bare `http(s)://` addresses), besides the pipe tables, code blocks, `**bold**` and `` `code` `` it already drew. A link opens in a new tab with `rel="noopener noreferrer"`, and only for `http`, `https` and `mailto` targets; any other target (`javascript:`, `data:`, relative) is drawn as its text
- The reply is still built from DOM nodes and never parsed as HTML, so HTML in a reply shows as text. Nesting past a dozen levels of quotes or lists is drawn as text. Lists indent less at phone widths
- Library: `AgentsServer.UI.markdownSource` (the renderer, which the server's tests run under node when it is on the PATH)

#### Session mailbox: see pending mail, cancel or purge it
- `agents-server`/`serve`: `GET /v1/sessions/:id/mail` also answers `unread` and `lanes` (`{normal, interrupt}`, each `{unread, limit}`); `DELETE /v1/sessions/:id/mail` purges a session's pending mail and `DELETE /v1/sessions/:id/mail/:mail` cancels one envelope (owner only, like the other session routes; `404 unknown_mail`). Each dropped envelope is a `mail.dropped` event, on the recipient's stream and on the sending session's
- The mailbox bound counts unread mail only (it used to count every envelope a session ever received, so a long session ended up refusing all mail), and `interrupt` mail has its own lane of 16, so a session whose normal lane (256) is full can still be interrupted; control mail and finished calls stay unbounded and are never dropped
- Chat page: a **mail N** header button opens the session's mailbox (per-envelope Cancel, Purge all), and a `mailbox_full` refusal offers to open or purge it; works at phone widths. TUI: `Meta+M` (`open-mailbox`) opens the same view
- Library: `Mailbox.mbMarkRead`, `mbDrop`; `MailStore.msDelete`; `MailLane`, `mailLane`, `laneCounts`, `mailboxMaxInterrupts`; `Runner.dropMail`, `Client.dropMail`, `Command.DropMail`, `EventBody.MailDropped`, `RunnerError.UnknownMail`

#### Budgets with buckette (delivery 3: helpers and the fleet)
- Optional and off by default. A helper (`prompt_agent_*` call/return or detached, `spawn-session`) spends a share of its caller's budget, taken before it starts: `budget.delegation` per helper or `default`: `allocation` or `fraction` (with `max`) carved from the caller's hold and given back when the call ends, `"inherit"` (also no entry: a budgeted caller is never escaped through a helper), `"none"`. A helper past its share is stopped and the call answers `sub-agent stopped: ...` with what it produced; a share that cannot be taken answers `sub-agent not started: ...` per `delegation.onRefused` (`tell`, `wait`, `stop`, `defer` as `tell`)
- A helper the process gives a lower class (`agentClasses`, checked against the bucket's class floors) takes a reservation of its own under that class (`carve: "reserve"`); `carve: "split"` splits a child bucket for the call, held from with an optional scoped key (`scopedKey`), reclaimed at the end. A detached helper holds a reservation of its own per run, sized by its entry or its caller's `run.hold`. A tail call's new agent without `budget` spends from the run it continues
- `run.announce.below`: one system note when the run nears its limit. A `budget` capability of the system toolbox (amounts only)
- `agents-server`: budget traces of live sessions are `budget.*` events; a session's JSON has `budget`; `--owner-budget OWNER=BUCKET[:CLASS]` (needs `--auth-tokens`)
- `agents-exe budget status [--json]` (read only) and `agents-exe budget init --spec FILE --admin-key-env VAR [--key-id ID] [--no-key]` (bucket, classes and the run-time key, stored in the `--api-keys` file, never printed)
- `check` refuses `carve: "hold"`/`"split"` for a helper given another class; `check --probe` checks each such class is lower
- Traces `budget.carved`, `budget.returned`, `budget.delegated_reserved`, `budget.split`, `budget.reclaimed`
- Library: `System.Agents.Budget.Delegation`, `System.Agents.Budget.Fleet`; `Ledger.lgScoped`, `lgRequest`; `SubagentNarrowing.snBudget`; `AgentDeps.adBudgetOwner`; `SystemToolBudget`; `RunConfig.runAnnounce`; `BucketteConfig.bkOwnerBudgets`; `Runner.sessionBudgetJSON`
- See `documentation/budgets.md` (Helpers, Telling the model and the operator, Setting up with `budget init`) and `todos/buckette-integration.md` ("Delivery 3 as built")

#### Budgets with buckette (delivery 2: tool budgets)
- Optional and off by default: acted on only for an agent with a `budget` on a process connected to buckette. A tool call's resources come from a v2 bash tool's `describe` (`resources`: `report`, `reserve`, `consume`, `hold`; `amount` fixed or from an argument; `actual` `declared`, `measured` or `reported`; `on_failure`), an MCP tool's `_meta["buckette/resources"]` in `tools/list`, and the agent's `budget` decorators in `toolCallPolicyConfig.wrappers` (merged per name, the last wins, `kind: "none"` silences)
- One reservation per call (after before hooks and the cache, outside retries; metadata `session`, `toolCall`, `tool`, `kind: "tool"`), refreshed while the call runs; one commit after it, then one `Partial` report. Resources on a dimension the run holds come from the run's hold. `budget.tools`: `map`, `unmapped`, `onRefused` (`tell`, `wait` with the new `waitSeconds`, `defer`, `stop`), `holdTtlSeconds`, `onUnreachable`
- Reports: `AGENT_RESOURCE_REPORT` for a `oneshot` bash tool (on the host, under `runtime.sandbox`, inside a session sandbox), `"resources"` in `stream` and `service` events, `_meta["buckette/resources"]` on MCP call results. The MCP client keeps `_meta` (`Tool.meta`, `CallToolResult.meta`)
- Long calls: a call run again after a restart adopts its own hold; holds a previous process left are given back at the session's next completion. `run.settleEvery` settles a long run every N completions
- `describe-tool` shows `resources`; a bad one fails the tool's load; a budget decorator on an agent without `budget` fails `check`; `check --probe` reports tool resources whose dimension the bucket lacks
- Traces `budget.reserved`/`budget.settled` with `tool` and `tool_call`, `budget.refused`, `budget.released`, `budget.report_missing`, `budget.meta_ignored`, `budget.unmapped`
- Library: `System.Agents.Budget.Tools` (`toolBudgetMiddleware`, `declaredResourcesPolicy`), `System.Agents.Tools.ResourceReport`; `Session.Durable.BudgetedCall`, `budgetedCallOf`, `WrapperEnv.weBudget`; `Session.Base.Agent.ctxToolBudget`; `ToolExecutionContext.ctxResourceReporter`; `ScriptInfo.scriptResources`; `ToolRegistration.toolDeclaredResources`; `ProbeAgent.paToolResources`
- See `documentation/budgets.md` (Tools), `documentation/binary-tool.md` (Protocol v2: resources) and `todos/buckette-integration.md` ("Delivery 2 as built")

#### Budgets with buckette (delivery 1: configuration, reporting, run reservations)
- Optional and off by default. A `buckette` block in `agents-exe.cfg.json` (`url`, `key` as a `SecretSource` (`Given` refused), `bucket`, `class`, `agentClasses`, `labels`, `onUnreachable`, `timeoutMs`, `retries`) or the global flags `--buckette-url`, `--buckette-key`, `--budget-bucket`, `--budget-class`, `--agent-class SLUG=CLASS`, `--budget-on-unreachable`, `--budget-dry-run`, `--no-budget` (also on `agents-server`) connect a process to a buckette tenant
- A new `budget` field on agents: `mode: "report"` reports each completion's usage (`turns`, provider `tokens` fields, `cost` per million tokens, metadata) in the background, estimating from bytes when the provider gives no usage; `mode: "reserve"` holds `run.hold` before a run, debits completions locally, grows the hold (`grow`, capped by `max`), refreshes it at half its `ttlSeconds` and settles what was used however the run ends. An agent file carries no class; a `class` key is refused at load
- Refusals keep `budget_exhausted` apart from `budget_protected` (a class floor). `onRefused`: `waitSeconds` (sleeping until buckette's ETA), then `stop`, `ask` or (mid-run) `degrade` (one wrap-up completion without tools, paid by `wrapUp`). A refused session is paused with the reason; `agents-exe run` exits 75. `onUnreachable: closed|open`
- `ask`: event `budget.refused` with `needs_decision`, `POST /v1/sessions/:id/budget-decision` (`retry`, `unreserved` with `turns`, `stop`), the `DecideBudget` protocol command, TUI keys `M-g` and `M-u`
- An agent with a `budget` fails to load on a process without buckette unless `--no-budget`. `check` validates budgets; `check --probe` asks the tenant (reachability, the key's scopes and class limit, every configured class, each agent's bucket, dimensions, modes, classes, reservation policy) and prints a **Budgets** section, or `{"tools", "budgets"}` with `--json`
- Traces `budget.*` in the JSON log (`BudgetTrace`). A restarted process finds a session's hold again by its `session` metadata
- Library: `System.Agents.Budget.{Types,Ledger,Http,Memory,Run,Probe,Agents,Options,Trace}` (an in-memory ledger with class floors for tests); `Base.Agent.budget`; `Session.Types.WithBudget` decorator (parsed, acted on in a later delivery); `EventBody.BudgetEvent`; `Command.DecideBudget`; `RunnerError.BudgetNotConfigured`; `Runner.decideBudget`, `settleBudget`; `Client.decideBudget`; `ConfigLoader.rcBuckette`
- See `documentation/budgets.md` and `todos/buckette-integration.md` ("Delivery 1 as built")

#### Budgets: a public monitor of the dev fleet
- `examples/buckette-public-monitor/`: a buckette dashboard (`dashboard.json`, `now.tramaj`) and an idempotent `setup.py` that creates the dev fleet's bucket (`turns` and `usd` counted, `tokens` a daily allowance, classes `interactive` and `batch`), stores the dashboard and publishes it with an embed publication, whose key is public by design. `publication.json` records what was published
- The website's [dev fleet's budget](https://lucasdicioccio.github.io/agents-exe/budget-monitor.html) page embeds it live, with no API key in the page; linked from the docs index and the home page
- See `documentation/budgets.md` (A public monitor)

#### Serve web UI: tool calls in `<details>`
- The chat page (`agents-exe serve`, `agents-server`) shows each tool call as a collapsed `<details>` naming the tool and how it went (result size, `running`, `deferred`, `failed`, `error`); opened, it shows the arguments and the whole result, JSON indented, in a scrolling box. Errors (a `Failed` call, an `{"error": ...}` result, an MCP `isError`) are marked in red
- Live, after a reload and in archives alike: results come from the session's turns (`userToolResponses`, or `trackedToolCalls` while calls are out), with no API change. Opened calls stay open, and a reader who scrolled up keeps their place, across the redraw each turn causes
- See `documentation/agents-server.md` (Finding your way around)

#### Named sessions
- A session can carry a name a person gives it: `POST /v1/sessions` takes `name`, `PUT /v1/sessions/:id/name` `{"name": "..."}` sets or changes it, and `null` or a blank string clears it. Session metadata (reads, listings, `session.updated` events) carries `name` when there is one
- Rules: trimmed; at most 120 characters; no control characters (`422 invalid_name`); not unique. A rename works during a run and changes neither `version` nor `updated_at`; a fork and an archive start unnamed; an archive cannot be renamed (`409 archived`); a session token holder cannot rename (`403`)
- The serve web UI shows the name instead of the agent in the sidebar, the header and the history; clicking the title (or *Rename*) renames in place. The TUI's session list shows it, and `session-print` prints it when the file store's `meta.<uuid>.json` or the `agents-server.db` next to the file records one
- Storage: a `name` column on `sessions` (SQLite migration 8, Postgres migration 7). Library: `SessionMeta.smName`, `SessionBackend.sbRename`, `normalizeSessionName`, `Runner.renameSession`, `SessionPrint.formatNamedSessionAsMarkdown`
- See `documentation/agents-server.md` (Finding your way around, API reference)

#### Session sandboxes (core delivery)
- An agent file's `sessionSandbox` gives each session its own podman container whose life follows the session's: started at the first run (or at creation, or at the first tool call), stopped or snapshotted (`podman commit`) when idle, restored on the next run, kept across a compaction or a tail call with a snapshot recorded on the archive, branched by a fork (at the head, of a prefix, of an archive), shared by helper sessions, removed on delete. `snapshot.kind: memory` is refused at load
- Bash tools (v1, v2 `oneshot`, `stream`, `service`) run inside through `podman exec`, in the sandbox's workdir, with only the variables their call sets; `AGENT_SANDBOX` and `AGENT_SANDBOX_WORKDIR` are added. `runtime.sandbox` is enforced by bwrap inside the container (the image provides it; a missing bwrap fails the run); `--sandbox landlock` fails such an agent's load
- Operator: `--session-sandbox podman`, `--session-sandbox-images`, `--session-sandbox-idle-seconds` (300), `--session-sandbox-keep` (3), `--session-sandbox-snapshot-max-age`, `--session-sandbox-max-running` (8), `--session-sandbox-disk-quota-mb`, `--session-sandbox-host-id` on `agents-server` and `agents-exe serve`. An agent with `sessionSandbox` fails to load without a backend; `--isolate-tools` is refused with it
- Fail closed: a sandbox that cannot start fails the run with `503 sandbox_failed`; a session whose sandbox lives on another host id fails with `409 sandbox_elsewhere`. At start the server reconciles its records with the containers labelled with its host id (adopted, stopped, lost, orphans removed); at shutdown running instances are treated as idle
- API: `GET /v1/sessions/:id/sandbox`, `POST .../sandbox/stop`, `POST .../sandbox/snapshot`; events `sandbox.started`, `sandbox.snapshotted`, `sandbox.stopped`, `sandbox.removed`, `sandbox.failed`; a delete's plan counts `sandbox_instances` and `sandbox_snapshots`. New tables `session_sandboxes` and `sandbox_snapshots` (SQLite and Postgres)
- Library: `System.Agents.SessionSandbox.{Spec,Backend,Podman,Store,Manager,Hook}`; `Base.Agent.sessionSandbox`, `ExtraAgentRef.extraAgentSandbox`; `Host.hcSessionSandbox`, `hostSandbox`, `HostStores.hsSandboxes`; `ToolExecutionContext.ctxSessionSandbox`, `Session.Base.Agent.ctxSessionSandbox`; `EventBody.SandboxChanged`; `RunnerError.SandboxUnavailable`; `DeletionPlan.dpSandboxInstances`/`dpSandboxSnapshots`
- The developer toolbox and the Lua `fs` module work on the instance's files (`ToolFs`: `hostFs`, `sandboxFs`); MCP servers run one per session inside the instance, their tool list probed at load; `"runs": "host"` on an MCP server or a bash tools entry keeps it on the host
- Helper references take `"sandbox": share | fork | fresh | none`; a tail call or continue keeps the session's sandbox and logs `sandbox.declaration_ignored` when the new agent declares another
- System Toolbox capability `sandbox` (`status`, `snapshot` with a `label`); `check --probe` checks podman and the declared images; `tui --session-sandbox`; sandbox badges in the TUI and the serve web UI, archive snapshots in its history view
- `agents-exe run --session-sandbox podman`: the root session of a run gets its own instance, recorded with its archives' snapshots under the session file's `sandbox` key; `idle.then` applies at the end of the run and the next `run --session-file` restores it; without a session file the instance and snapshots are removed. An agent with `sessionSandbox` now fails to load under `run` without the flag. `session-print` prints the sandbox state and snapshot chain (the archives' with `--with-archives`)
- A cancelled tool call stops the process inside the container and its children (`podman exec` does not forward signals; each exec runs under a host supervisor). Service processes stopped by an idle stop or snapshot become final with `stopped: sandbox ...` and are named by the restore line
- A snapshot whose image would reach 100 layers is committed with `--squash`. `GET /healthz` and `RunnerStats.rsSandboxes` (`SandboxTotals`) report the running instances, snapshot use and the limits in force
- Library: `System.Agents.SessionSandbox.Fake` (an in-memory backend with files, for tests), `System.Agents.SessionSandbox.RunFile`; `ScriptService.finalizeSessionProcesses`; `Host.openSandboxBackend`, `checkSandboxNeeds`; `OneShot.runSandboxBefore`/`runSandboxAfter`, `FrameEnv.feOnArchive`; `OneShotOptions.sessionSandbox`; `mainOneShotTextWithThinking` takes the run's `Maybe SandboxManager`
- See `documentation/agents-server.md` (Session sandboxes) and `todos/session-sandbox.md`

#### Helper call modes: the serve web UI
- The chat page (`agents-exe serve`, `agents-server`) shows a session's **lineage**: its children are listed under it in the sidebar, indented, and a detached helper carries a `detached` badge. Children are asked for through their parent (`GET /v1/sessions?parent=`, three levels down), so they also show for an authenticated caller, whose plain listing has only the sessions it owns
- **History**: a session that continued in a new context shows a line at the top of its conversation with a link to the earlier turns, and a `history (N)` link in the header listing its archives, oldest first. An archive opens read-only (no message box) with a *Fork from here* button, the undo of a tail call and of a compaction
- **Compact** and **Continue with agent** buttons in the header: `POST /v1/sessions/:id/continue` with `{"compact": true}`, or with the agent chosen in the sidebar and the message box's text as the prompt (after a confirmation)
- Live: `session.continued` on the session's feed redraws the conversation, names the reason and the two agents, and updates the history count; `compaction.skipped` shows why nothing was done; the sidebar re-lists on `session.continued`, and a status change keeps an entry's badge and indent
- See `documentation/agents-server.md` (Finding your way around) and `todos/helper-call-modes.md` (§10, Delivery 3)

#### Helper call modes: tail calls and compaction
- `"mode": "tail"` on `prompt_agent_<slug>` (for a helper whose reference lists `tail` in `"call-modes"`) is a **tail call**: the session continues with the helper in a fresh context and keeps its id. The turns so far go to an archive, the session's turns become one user message (a generated header, the call's `what`, the mail not answered yet), the session is rebound to the called agent with the call's narrowing, and the same run goes on. Waiters, mail, detached helpers, the owner, the seal and the session token are untouched; a helper called for its answer that tail-calls still returns to its caller. Session parameters are kept by name when the called agent declares them
- Restrictions: the tail call must be the only tool call of its turn, and no background tool call may be running unless the call passes `"abandon_calls": true`, which cancels them. A tail call from a helper that runs inside its caller's tool call (`agents-exe run`) is refused with an error saying so
- **Archives**: a stored session with relation `archive` and the live session as parent; the session JSON gains `continuedFrom`, and archives chain the same way. An archive is read-only (`409 archived` on a message, mail, resume or continue), left out of `GET /v1/sessions` unless `include_archived=true` (or `relation=archive`), deleted with its session, and can be forked, which is the undo
- `POST /v1/sessions/:id/continue {"agent"?, "prompt", "params"?}` does the same on a client's request ("continue with another agent" in place); `{"compact": true}` compacts. An idle session starts a run, a running one applies the request between two steps
- **Compaction** is a tail call of an agent into itself with a summary as the prompt. Three triggers: the System Toolbox capability `compact {"summary"}` (the model), the agent option `"compaction": {"trigger": {"contextBytes": N}, "summarizer": "self" | "<helper slug>", "instructions": "..."}` (the runner, before a completion, when nothing runs in the background), and the user (`{"compact": true}`, the TUI's key). The last unanswered user message is kept verbatim; a summary that fails or comes back empty leaves the run untouched, and the threshold waits for the session to grow by a tenth
- Events: `session.continued` (`archive`, `from_agent`, `to_agent`, `reason`: `tail-call`, `compaction` or `api`) and `compaction.skipped` (`message`)
- TUI: the turns are reloaded on `session.continued` and the status line names the two agents; the list shows `[continued xN]` and `[archive]`; keys `compact-session` (`Alt+k`), `continue-with-agent` (`Alt+a`) and `open-archive` (`Alt+h`, read-only). `session-print` shows `Continued from (archive)`, and `--with-archives` prints the chain, oldest first
- `agents-exe run`: the root session can be tail-called and compacted (by the model and by the threshold); its archives are stored next to it
- No migration: `relation` already exists, and `continuedFrom` is a field of the session JSON
- Library: `ControlMsg.ContinueAs`, `ContinueRequest`, `ContinueReason`, `Session.continuedFrom` in `System.Agents.Session.Types`; `System.Agents.Session.Continue` (the archive's id, the header, the restrictions, the threshold); `ContinueCall`, `ContinueAs`, `Agent.ctxContinueAs`, `withContinueAs`; `ToolExecutionContext.ctxContinueAs`/`ctxTurnToolCalls`; `System.Agents.Tools.TailCall`; `Host.Runner.continueSession`, `Host.Client.continueSession`, the `ContinueSession` command and `ContinueParams`; `EventBody.SessionContinued`/`CompactionSkipped`; `RunnerError.SessionArchived`/`ContinueRefused`; `SessionQuery.sqHideArchives`; `Base.CompactionConfig`, `SystemToolCompact`; `Session.Loop.runUntilBlockedWith` and `FrameSwitch`; `OneShot.runRootSession`
- See `documentation/agents-server.md` (Tail calls and compaction) and `todos/helper-call-modes.md` (§10 for what the build decided)

#### Helper call modes: detached helpers
- A call to a helper agent now has a **call mode**. An `extraAgents` reference lists the modes it allows with `"call-modes"` (among `return`, `detached`, `tail`; the first is the default), and an agent's `helperCallModes` covers the helpers that do not say (those found through `toolDirectory`). With more than one mode, `prompt_agent_<slug>` takes an optional `mode` argument. With nothing set every helper is `["return"]` and its tool schema is unchanged. `tail` is the tail call described above
- `"mode": "detached"` starts the helper as a session of its own next to the caller's and returns its session id at once. The helper's first message carries a header saying whose helper it is. Each time one of its runs stops, its answer is mailed to its parent as a `HelperReport` (`"report": "none"` on the reference turns this off), so any agent works detached without knowing about mail
- Two tools come with the mode, added by the runtime: the helper gets `message_parent` (write to its direct parent, `interrupt` allowed, whatever its mail scopes say), and the parent gets `helpers` (`list`, `send`, `status`, `stop`, `wait`). Interrupts go both ways between a parent and its detached helper
- Mail between sessions now starts a run on an idle recipient on the server and in the TUI: `senderWakeKindIn` classifies a sender as `parent`, `child` or `peer` from the lineage, and the default `wakeOn` has `parent` and `child`. Before, agent mail to a session whose run had ended stayed unread until something else started a run
- Sessions record their `relation` to their parent (`call`, `detached`, `archive`): a new column on SQLite and Postgres, shown in the session JSON, and a `relation=` filter on `GET /v1/sessions`. A `helper_call` column keeps the non-secret part of a call's narrowing, so a narrowed child is rebuilt the same way after a restart or an eviction; one whose narrowing had a secret part fails with `narrowing_lost` instead of running wider (`409 narrowing_lost`), which now holds for call/return children too
- `DELETE /v1/sessions/:id?cancel_running=true` cancels the runs below a session first instead of refusing; a detached helper can be deleted while its parent runs; cancelling a parent's run leaves its detached helpers running. `maxDetachedHelpers` (default 8) bounds a session's live detached helpers
- `spawn-session` takes the same path: it resolves the caller's own helpers at any depth, applies inherited bindings, and its child gets the header and reports. `agents-exe run` supports the mode in memory (the helpers die with the process)
- The TUI tags a detached helper `[detached]`; `session-print` lists the mail folded into a turn
- Hops: `message_parent`, `helpers send` and reports carry one more than the highest hop count among the agent mail folded since the sender's last user message, so a parent and a helper answering each other meet the mailbox's hop limit
- Library: `CallMode`, `SessionRelation`, `HelperReportMode`, `MailLineage`, `senderWakeKindIn`, `runMailHops`, `MailBody.HelperReport` in `System.Agents.Session.Types`; `SessionMeta.smRelation`/`smHelperCall`, `HelperCallInfo`, `SessionQuery.sqRelation`; `Base.HelperRef` (now the last argument of `turnAgentRuntimeIntoIOTool` and of `Props.agentToTool`); `SpawnSession` takes a `SubagentNarrowing`; `MailRouter` gains `mrSummary`/`mrStop`, `MailboxInfo` gains `miRelation`; `DeleteMode` gains `DeleteCancellingRuns`; `RunnerError` gains `NarrowingLost`; `System.Agents.Tools.Helpers`
- See `documentation/agents-server.md` (Detached helpers) and `todos/helper-call-modes.md`

#### agq: projectz task source
- `agq projectz-process [--loop]` takes its work from a projectz project instead of the SQLite queue, and keeps no state of its own. It takes the first card of the pinned plan that is unblocked, untaken, not in review, not withheld from agq, and tagged `agq:<label>` (and the configured `repo:<x>` tag); a tagged feature outside the plan is never taken. `agq projectz-next` prints the pick and why the other open cards are skipped
- Per take: a child key minted from agq's root key (revoked at the end), `take` and a `doing` note, a prompt assembled from the feature's filing note, its newest `spec` note, the briefing and, after a failed take, the failure note and people's notes since; then the usual worktree, hooks, agents-exe and PR. The PR body carries ``projectz feature `<id>` ``; success ends with `projectz finish --pr`, a failure with `projectz release --failed` and the stderr tail. A `429` on `take` stops the loop (exit 75)
- Hooks and agents-exe run under `projectz run --feature <id>` with every `PROJECTZ_*` variable removed, so the agent never sees a key
- Configured by a new optional `projectz` block in `agq.json` (`baseUrl`, `project`, `keyFile`, `repoTag`, `labels`, `runtimeDir`, `cli`); a feature's metadata `agq/base-branch` sets its base branch. Needs the `projectz` CLI (with `release --failed`) and `curl`
- The pipeline that runs one task is now `runTaskPipeline`, which returns an `ExecOutcome` instead of writing to the SQLite queue; `agq exec` and `agq process` behave as before. A new `agq-tests` suite covers the pick and the prompt
- See `agq/README.md` (projectz task source)

#### agents-server: bash-tool runtime options
- `agents-server` accepts `--sandbox bwrap|landlock|auto`, `--envdir-root DIR`, `--run-as-mechanism setpriv|sudo|runuser` and `--backend CAPABILITY=BACKEND`, as `agents-exe` does. Before, it could not load a bash tool declaring `runtime.sandbox`, `envdir` or `run_as` at all; `agents-exe … serve` already could
- The parser is shared: `System.Agents.Tools.ScriptRuntime.Options.parseToolRuntimeOptions`, and `AgentsServer.Server.agentsServerOptions` for the server's whole command line
- Under `--sandbox landlock`, `agents-server` re-executes itself as the Landlock launcher, as `agents-exe` does
- See `documentation/agents-server.md` (Sandboxing bash tools)

#### Developer toolbox: `search-files`
- A new capability, `search-files`, finds the lines matching a pattern (a literal substring, or a POSIX extended regex with `regex: true`; `ignore_case` optional) in a file or in every file under a directory, and returns them with their line numbers: `N<TAB>text` for a file, `path:N<TAB>text` for a directory (`name_patterns` filters file names). Since whole-file reads are capped, the file tools had no way to locate a symbol and models paged through files blind (12 to 21 calls on a rename in Files sweep #1, https://github.com/lucasdicioccio/agents-exe/pull/649)
- Results are capped like reads: `max_results` (default 50, at most 200) and 16 KB, with `truncated` and a `hint`. The path and every file read go through the toolbox's file sandbox; hidden entries, binary files and files over 16 MB are skipped
- Opt-in like the other capabilities; `agents-exe new` and the agent templates enable it. A capped `read-file-range` hint mentions it when enabled
- Library: `DevToolSearchFiles`; `executeSearchFiles`, `parseSearchParams`, `SearchOptions`, `SearchResult` in `System.Agents.Tools.DeveloperToolbox`; `CallResult` gains `DeveloperToolSearchResult`

#### agents-server: tools declared for one session
- `POST /v1/sessions` takes an optional `tools`: declared tools (`{name, description, inputSchema}`, the shape of a `DeclaredToolbox` tool) added to that one session on top of its agent's tools. Every call to one is deferred like a declared tool's (`{"tag": "defer", "reason": "declared"}`)
- They are stored with the session (a new `tools` column, SQLite and Postgres migrations), so a restarted server rebuilds the session's agent with them, and a fork inherits them. The session view lists them as `tools` when there are some
- A name the agent's tools already have, or one given twice, answers `422 tool_name_clash` (also on a fork with an `agent` whose tools clash); a message with `tools` answers `422 tools_fixed`
- Library: `createSessionWithTools` in `System.Agents.Host.Runner`; `SessionMeta` gains `smTools`; `RunnerError` gains `ToolNameClash`; `AgentDeps` gains `adSessionTools`; `agentEvaluateActiveTools` takes an `IO [ToolRegistration]` instead of a `TVar`
- See `documentation/agents-server.md` (Tools for one session)

#### Declared tools: schema-only tools, always deferred
- A `builtinToolboxes` entry `{"tag": "DeclaredToolbox", "contents": {"Name": "client", "Description": "...", "Tools": [{"name", "description", "inputSchema"}]}}` declares tools by schema only; each tool entry has the shape of an MCP `tools/list` entry. The model calls a tool by its `name` as given (no prefix)
- Every call to a declared tool is deferred, whatever the agent's `toolCallPolicyConfig` (rules and wrappers) says, with disposition `{"tag": "defer", "reason": "declared"}`. In agents-server it surfaces like any deferred call (`waiting_external`, `calls.deferred`, `GET /v1/sessions/:id/pending`) and is completed with `POST /v1/continuations/:token`. Elsewhere (one-shot `run`, the Lua portal) the call answers an error saying it cannot be run there
- `inputSchema` must be an object schema; each property is passed to the model verbatim and `required` must name properties. Tool names are 1 to 64 of `[A-Za-z0-9_-]`, distinct within a toolbox
- Tramaj library: `$a.declared-toolbox({name, tools, description})`
- Library: `DeclaredToolboxDescription`, `DeclaredToolSpec`, `declaredToolDeferReason` in `System.Agents.Base`; `ToolDef` gains `DeclaredTool`; `registerDeclaredTool(s)`, `declaredToolParams`, `toolIsDeclared` in `System.Agents.ToolRegistration`; `withForcedDeferrals` in `System.Agents.Session.AgentConfig`; `forcedDeferrals` in `System.Agents.AgentFactory`
- See `documentation/agents-server.md` (Declared tools)

#### Developer toolbox: shorter tool name, `fs` as the example Name (breaking)
- A developer toolbox's tool is now `developer_{Name}` instead of `developer_{Name}_developer_tools`; a Name that is `developer` or starts with `developer_` is used as is. With the old example Name `developer` the tool was `developer_developer_developer_tools`, which a mid-size model often mistyped (Files sweep #1, https://github.com/lucasdicioccio/agents-exe/pull/649)
- `agents-exe new` and the agent templates now name the toolbox `fs` (tool `developer_fs`), and the docs use `fs` as the example
- **Compatibility:** existing agent files keep loading unchanged, but their tool is renamed (e.g. Name `dev`: `developer_dev_developer_tools` becomes `developer_dev`). There is no alias for the old name: a system prompt that spells out the old name needs updating, and in a resumed session a new call to the old name gets a "Tool not found" result. Past calls in session history are left as they were
- Library: `developer2LLMName` takes only the toolbox (`DeveloperTools.Toolbox -> OpenAI.ToolName`)

#### Bash tools v2: capabilities with ordered backends
- A `bashToolboxes` entry `{"tag": "Capability", "contents": {"capability": "web_read", "backends": [...], "required": true}}` gives the model one tool, `bash_web_read`, served by the first working backend: probes run in order when the agent loads and stop at the first `ok` backend, else the first `unverified` one is active. A backend that does not load is `failed`
- Backends must be single-command, non-service tools with the same `args` (names, types, arity); otherwise the agent does not load. A required capability (the default) with no active backend fails the load with every probe in the error; an optional one is left out
- `--backend CAPABILITY=BACKEND` (repeatable) moves the named backend (its file name) first; an unknown name is ignored
- A capability's text results start with `[backend NAME]`; its errors are `ScriptBackendError capability backend err`. A failed call is not retried on another backend
- `check --probe` reports each capability with every backend, in order, and the active one; it exits 2 when a required capability has no active backend
- Library: `System.Agents.Tools.Capability`; `Capability`/`CapabilityDescription` in `System.Agents.Base`; `backendOverrides` in `ToolRuntimeConfig`; `registerCapabilityToolInLLMWith` and `tagBackendResult` in `System.Agents.ToolRegistration`; `BashToolbox.descriptionToSource` returns a `Maybe`
- See `documentation/binary-tool.md` (Protocol v2: capabilities with ordered backends) and `todos/bash-tools-v2.md`

#### Bash tools v2: the check verb and `check --probe`
- A v2 tool declaring `"check": true` answers `./tool check` with a read-only self-test, one JSON document `{"ok", "detail", "fix"}`, exit 0 when usable
- `agents-exe check --probe` runs every loaded bash tool's `check` under its real `runtime` (envdir, environment, rundir, run_as, sandbox, `timeout.start` else 30s) and reports `ok`, `failed` (with detail and fix), `unverified` (no `check`) or `skipped` (the `--sandbox` mechanism cannot enforce the tool's `sandbox`), with the time taken and what `--sandbox auto` resolved to; `--json` prints the §1.5 shape (one capability per tool binary for now)
- With `--probe`, `check` exits 1 when an agent file does not load and 2 when a tool has no active backend (its probe failed or was skipped)
- Library: `System.Agents.Tools.ScriptCheck`; `CheckOptions` has `probe` and `probeJson`; `runProcessReportingEventsStopping` is exported from `System.Agents.Tools.Bash`
- See `documentation/binary-tool.md` (Protocol v2: check) and `todos/bash-tools-v2.md`

#### Developer toolbox: whole-file reads are capped
- `read-file-range` with `ranges` omitted, empty or `whole` returns at most 400 lines and 32768 bytes; past that it sets `truncated: true` and a `hint` (e.g. "file has 2134 lines; showing lines 1-400 ... Pass ranges='401-800' to read more"). Explicit line ranges are never capped
- Configure per toolbox with `WholeReadMaxLines` and `WholeReadMaxBytes`; `0` turns a limit off. The `ranges` schema text names the cap in effect
- Library: `DeveloperToolboxDescription` has two more fields (`developerToolboxWholeReadMaxLines`, `developerToolboxWholeReadMaxBytes`); `ReadFileRangeResult` has `readFileTruncated` and `readFileHint`
- See `documentation/tools.md` (read-file-range)

#### agents-server: favicon
- `agents-server` and `agents-exe serve` serve the project's icon (the website's `favicon.png`, embedded in the binary) at `GET /favicon.ico` and `GET /favicon.png`, without a token; the chat page links it with `<link rel="icon">`
- The icon (website and server) is now a 64x64 reduction of the agents-exe logo (`logo-01.png`, the head on a transparent background) instead of the salmon icon

#### Bash tools v2: service mode
- A v2 bash tool may declare `"process": {"mode": "service"}`: starting it returns a process handle (`{"process": "p-...", "tool", "status", "since"}`) once the process is `ready` (`line` or `immediate`, bounded by `runtime.timeout.start`); the process outlives the call and belongs to the session that started it. Each start is its own process
- Output events go to a bounded ring and to the session as mail from `process:<id>`, folded per `process.digest` (`events`/`seconds`/`round`)
- `process.input` keeps stdin open and adds a typed companion tool `<tool>_send` (`process` + `event`, the event's schema being `input.event` verbatim); it answers with the events produced in reply, or `accepted`
- One shared `processes` tool (`list`, `status`, `tail`, `stop`) for every service family of the agent
- Service-only runtime fields now load on a service: `timeout.idle`, `on_exit` (`report`, `fail`, `restart` with backoff, at most 5 times) and `cancel: {"send": ...}`. Deleting a session stops its processes; processes do not survive an agents-exe restart
- Library: `System.Agents.Tools.ScriptService`; `registerBashToolsInLLMWith`, `registerProcessesTool` in `System.Agents.ToolRegistration`; `SchemaParamType` in `System.Agents.ToolSchema`; `ScriptServiceError` in `RunScriptError`; `validateScriptRuntimeFor` in `System.Agents.Tools.ScriptRuntime`
- See `documentation/binary-tool.md` (Protocol v2: service) and `todos/bash-tools-v2.md`

#### Bash tools v2: a tool may declare that its calls run in the background
- A v2 bash tool may declare `"process": {"background": true}` (or `{"attachSeconds": n}`) so that its calls run as `RunAsync` without the agent naming it in `toolCallPolicyConfig`; meant for `stream` tools, accepted on `oneshot` ones too. A negative `attachSeconds` fails to load; v1 tools ignore it
- Which wins: the agent's `toolCallPolicyConfig.rules` entry naming the tool, then the tool's declaration, then the agent's `default`; `wrappers` decorate the result. Documented in `documentation/binary-tool.md` (Protocol v2: stream)
- Library: `ProcessBackground` and `processBackground` in `System.Agents.Tools.ScriptProcess`; `scriptBackgroundOf` in `System.Agents.Tools.ScriptTypes`; `toolDeclaredBackground` in `System.Agents.ToolRegistration`; `DeclaredDispositions`, `buildToolCallPolicyWith`, `applyAgentDurableConfigWith`, `withDeclaredDispositions` in `System.Agents.Session.AgentConfig`; `declaredDispositions` in `System.Agents.AgentFactory`

#### Bash tools v2: stream mode
- A v2 bash tool may declare `"process": {"mode": "stream"}`: a long-running tool whose events are reported as progress as they arrive and whose result, when it exits, is its latest events with the count of the earlier ones (`{"events": [...], "elided": n}` under `jsonl`). Its output is never held whole: a bounded ring keeps the latest events, sized by the agent's new `streamResultEvents` (default 200), and only the tail of standard error is kept
- `process.ready` (`line` with a regular expression, `exit`, `immediate`) applies to a stream; `runtime.timeout.start` bounds reaching it rather than the whole run. A stream with `timeout.start` but no `line`/`exit` ready, a `line` ready under `chunks` framing, or `output-media-type` fails to load
- A failed stream is a `ScriptStreamExitError` carrying its stderr tail and its result so far. Whether a stream detaches (`running` placeholder, `get-tool-call-status`) is the agent's `toolCallPolicyConfig`, as for any call
- Still refused at load: the `service` mode and `process.input`
- Library: `RunOptions`, `defaultRunOptions`, `runValueWithOptions` in `System.Agents.Tools.Bash`; `registerBashToolInLLMWith` in `System.Agents.ToolRegistration`; `Agent` has a `streamResultEvents` field; `EventRing` and `renderStreamResult` in `System.Agents.Tools.ScriptProcess`
- See `documentation/binary-tool.md` (Protocol v2: stream) and `todos/bash-tools-v2.md`

#### Server: API keys file is optional (unauthenticated LLM endpoints)
- `agents-server --api-keys` is no longer required: without it the server starts with no keys and agents call their models without an `Authorization` header, for endpoints that need none (a llama.cpp or ollama server on the LAN)
- `agents-exe serve` starts without keys when `--api-keys` is not given and the default `secret-keys` file does not exist (logged as `server.no-api-keys`); a file named with `--api-keys` must still exist
- With a keys file, nothing changes
- Library: `HostConfig.hcApiKeysFile` and `ServerOptions.soApiKeysFile` are now `Maybe FilePath`; `defaultHostConfig` and `serverOptionsFromFlags` take a `Maybe FilePath`
- See `documentation/agents-server.md` (Unauthenticated LLM endpoints)

#### Developer toolbox: file tools a mid-size model gets right the first time
- `write-file-range` refuses a `contentBlocks` that is a bare string, holds a non-string element, or is missing (outside a session continuation), with an error showing the expected shape. Before, any of these fell back to one empty block, so the call blanked the range, or with no `ranges` emptied the whole file
- `patch-file`: the tool schema and `help` now say context lines start with a single space and that the `@@ -START` line must be the exact line of the hunk's first context or removed line; the `help` example is a hunk with context. The old text said context lines have no prefix, which breaks on indented code
- `ranges` describes the read and write meanings separately; `session_id` is declared once (it was declared twice and the read-side description was lost); the tool description names `read-file-range`, `write-file-range` and `patch-file` when they are enabled

#### patch-file: fuzz for an outer context line that was not read
- A hunk that matches nowhere, even with the offset search, is searched for again ignoring its first context line, then its last, then both (fuzz of at most one line per side). Ignored lines stay in the file as they are; removed lines and context between changes must still match exactly; fuzz is not used when it would leave a hunk with no more checked lines than ignored ones. In Files sweep #2 (https://github.com/lucasdicioccio/agents-exe/pull/656) the model read lines 1330-1340 and wrote a hunk whose first context line, 1329, it had guessed; that cost 2 to 4 extra calls per run
- The tool schema, `help` and `documentation/tools.md` now say context lines must be copied from lines actually read, never guessed from just outside the range read
- `PatchResult` has `patchHunkFuzz` (JSON `hunkFuzz`): per hunk, the number of context lines ignored
- Library: `locateHunk` and `locateAllHunks` return a `HunkLocation` (offset and fuzz) instead of an `Int` offset

#### patch-file: offset search for off-by-N hunk headers
- A hunk that does not match at its `@@` line is applied at the nearest place where its context and removed lines match exactly (no fuzz); later hunks start their search from the previous hunk's offset. A hunk found nowhere fails as before, with the mismatch reported at its header line
- `PatchResult` has `patchHunkOffsets` (JSON `hunkOffsets`): per hunk, found line minus header line
- Library: `locateHunk` and `locateAllHunks` in `System.Agents.Tools.DeveloperToolbox`

#### Bash tools v2: runtime for oneshot tools
- A v2 bash tool may declare a `runtime` object: `envdir` (read the daemontools way under the operator's `--envdir-root`), `environment`, `rundir`, `timeout.start` (the call's deadline) and `timeout.stop`, `cancel` (`SIGTERM` or `SIGINT`), `run_as` (enforced with `--run-as-mechanism setpriv|sudo|runuser`) and `sandbox` (`fs.read`/`fs.write`, `net`, `tmp`; enforced with `--sandbox bwrap|auto`)
- A tool that declares what the operator did not configure fails to load, naming the field; so does an unknown `runtime` field. Still refused at load: `timeout.idle`, `on_exit`, `cancel` by `send` (service only)
- Library: `ScriptInfo.scriptRuntime` is now a parsed `ScriptRuntime`; new module `System.Agents.Tools.ScriptRuntime`; `loadScriptWith` and `runValueWith` in `System.Agents.Tools.Bash` take the operator configuration explicitly; `RunScriptError` has `ScriptRuntimeError` and `ScriptTimeoutError`
- See `documentation/binary-tool.md` (Protocol v2: runtime) and `todos/bash-tools-v2.md`

#### Bash tools v2: Landlock sandbox mechanism
- `--sandbox landlock` confines a tool declaring `sandbox` with Landlock: no privilege and no namespaces; `agents-exe` runs the tool through itself, which applies the rules and execs it. The tool may read and execute the system paths, `/proc`, its own directory and `fs.read`, and has full access to `fs.write` and (`tmp: shared`) `/tmp`; everything else is denied. On kernels with Landlock ABI 6, it can only signal processes inside its own sandbox
- Landlock cannot honour `net: none` (it only denies TCP), `tmp: private`, or a read-only tool directory under a shared `/tmp`: such a tool fails to load under `--sandbox landlock`, naming the reason, and so does any sandboxed tool on a kernel without Landlock
- `--sandbox auto` now probes bubblewrap once per process and falls back to Landlock where bubblewrap cannot build a sandbox (e.g. restricted unprivileged user namespaces); a tool neither can honour fails to load with both reasons
- Library: new module `System.Agents.Tools.Landlock` (and `cbits/landlock_exec.c`); a program that runs Landlock tools calls `landlockLauncherHook` first in `main` (`agents-exe` does); `resolveSandbox`, `resolveSandboxMechanism`, `getSandboxSupport` and `landlockRules` in `System.Agents.Tools.ScriptRuntime`

#### Bash tools v2: protocol 2 and framed oneshot output
- A bash tool whose `describe` says `"protocol": 2` may declare a `process` object; its output is cut into events (`output.framing`: `jsonl` by default, `lines`, `chunks`) and, under `jsonl`, validated against the declared `output.event` JSON Schema. The model receives a JSON array of events; a line that does not parse or match is kept as `{"invalid": {"raw", "error"}}`
- Each event is reported as progress as it arrives (`{"stream": "stdout", "event": …, "events": n}`)
- Not implemented yet, and refused at load rather than ignored: the `stream` and `service` modes, `process.input`, `runtime`. v1 tools are unchanged
- Library: `ScriptInfo` has four more fields (`scriptProtocol`, `scriptProcess`, `scriptRuntime`, `scriptCheck`); new module `System.Agents.Tools.ScriptProcess`; `runProcessReportingEvents` in `System.Agents.Tools.Bash`
- See `documentation/binary-tool.md` (Protocol v2) and `todos/bash-tools-v2.md`

#### Agent templates: `sqlite-toolbox`
- The `agents` template library builds a SQLite toolbox entry: `sqlite-toolbox({name, versioning, description, activation})`, with `sqlite-read-only(path)`, `sqlite-read-write(path)` or `sqlite-versioned({basePath, shared, storageRoot, retention})` as its `versioning`
- `name`, `versioning`, `basePath` and `shared` are required; `description` defaults to "SQLite database"
- See `documentation/agent-templates.md`

#### Versioned SQLite: documentation and behavioural tests
- `documentation/tools.md` (SQLite Tools) now describes `SqliteVersioned` in full: the access modes, the sharing scopes, where snapshots are stored, version handles and `restore_from`, and promotion
- Tests cover write, handle, restore and branch, promotion, and what each sharing scope sees (`test/SqliteVersionedBehaviourTests.hs`)

#### Versioned SQLite: snapshot retention policy
- A `SqliteVersioned` config takes an optional `retention`: `{"maxSnapshots": N, "maxAgeDays": D}`. After each write the toolbox deletes the snapshots beyond the newest N, or older than D days, across all sessions; the snapshot just written and the live heads are kept
- Default (no `retention`): every snapshot is kept, as before
- Library: `SqliteVersioned` has a fourth field `vRetention :: SqliteRetention` (`keepAllSnapshots` for the old behavior); `pruneSnapshots`, `scanSnapshotsTimed` and two `Trace` constructors in `System.Agents.Tools.SqliteToolbox`
- See `documentation/tools.md` (SQLite Tools)

#### Versioned SQLite: list the stored versions
- A `SqliteVersioned` toolbox exposes `sqlite_{name}_versions`: the stored snapshots, most recent first, each with a `versionHandle` to pass as `restore_from` and `is_head` for the current head of the caller's sharing scope. Options: `all_sessions` (default: the calling session only), `limit` (default 20)
- Read from the snapshot directory, so snapshots written before a restart are listed too
- Library: `listVersions`, `scanSnapshots`, `ListVersionsInput`, `ListVersionsResult` in `System.Agents.Tools.SqliteToolbox`
- See `documentation/tools.md` (SQLite Tools)

#### Mailbox extensions
- `send-to-tool-call`, a System Toolbox capability: the model writes to the sub-agent that one of its running `prompt_agent_<slug>` calls started, naming the call (`tool_call_id`) instead of a session. Under the runner (TUI, `agents-server`) a sub-agent call now records its child session, so its placeholder shows `childSessionId` there too; in `run`, an in-tool sub-agent is addressable by mail while it runs
- Notify progress level: a tool that reports `{"level": "notify", "message": "…"}` (a bash tool: a `::notify:: …` line on standard error) is also delivered to the session as mail, at most 16 times per call. It wakes a session that idles on its background calls, or `wait`, while the call goes on running
- A session that idles on background calls now reads its mail when it arrives (a message from the user or another session), instead of when a call ends
- Wrappers match on arguments: `"match": {"tool": "bash_*", "args": {"path": "command", "glob": "rm *"}}`, with `equals`, `glob`, `exists`, `all`, `any`, `not`. A predicate that cannot be read is a loading error
- Library: `WrapperMatch` is a record with a second field `wmArgs`; `MailBody` has a `ToolCallNotice` constructor (JSON tag `toolCallNotice`); `SystemToolCapability` has `SystemToolSendToToolCall`
- See `documentation/async-tool-calls.md` (Wrappers, Tool-call capabilities, Progress)

#### Tunable `spectate` display
- `agents-exe spectate --panels SPEC` chooses the panels shown, their places and sizes (`tree:60+tools:40/45,text/55` is the default screen; `tree,tools,text` is three columns); `--refresh SECONDS` sets the time between two refreshes
- Keys change the same things while running, as in `top`: `1` `2` `3` show or hide a panel, `Tab` picks one, `<` `>` move it, `[` `]` and `-` `+` resize it, `s` restacks it, `d` `D` change the refresh interval, `0` goes back to the layout at start, `?` lists the keys and the flags that reproduce the screen
- `W` saves the layout to `~/.config/agents-exe/spectate-layout` (`--layout-file` for another file), read at the next start; the flags go over it
- The screen is now redrawn once per refresh interval rather than on every event
- See `documentation/cli-commands.md` (spectate)

#### Background tool calls run again after a restart (opt-in)
- A new decorator, `{"tag": "rerunOnRestart", "times": 1}`, set in a `wrappers` rule of `toolCallPolicyConfig`, marks a tool as safe to run twice
- A background call of such a tool that was running when its process went away is started again by the next process, from the beginning, with the same arguments and `tool_call_id`, at most `times` times; its late result says it ran again
- Every other call is reported as orphaned, as before: nothing runs twice unless asked
- `agents-server` and the TUI resume the sessions concerned at startup (log line `sessions.resumed_for_reruns`), and a graceful shutdown leaves them stored as `running` instead of cancelling their calls
- A call is run again, never resumed where it stopped; a cancelled call is not started again
- Library: `Decorator` has a `WithRerunOnRestart` constructor; `HostTrace` has `HostResumedForReruns`
- See `documentation/async-tool-calls.md` (Across a restart)

#### Terminal UI screenshots and end-to-end tests
- `agents-tui-e2e`, an opt-in test-suite (`cabal test agents-tui-e2e -ftui-e2e`), drives the real `agents-exe tui` in a pseudo-terminal with [tuispec](https://github.com/Tritlo/tuispec) against a scripted OpenAI-compatible endpoint: launch, send a message and read the reply, answer a deferred call from the Pending panel
- Each step is compared with a baseline under `test/tui-snapshots/`; `AGENTS_TUI_E2E_PNG=1` renders the screenshots `documentation/tui.md` now shows
- See `documentation/tui.md` (Screenshots and end-to-end tests)

#### `agents-exe new agent` bootstrap defaults
- A new agent can read, edit and list files under `./` (a `workspace` file sandbox shared by its developer and system toolboxes) and has a read-write SQLite memory (`./{slug}-memory.sqlite`); before, its file sandbox denied everything
- After creating the agent, reports whether `agents-exe.cfg.json` loads it and offers to add it to `agentsFiles` (`--add-to-config`, `--no-add-to-config`)
- A `DirectoryRecursive` predicate written with a trailing slash (`./`, `./src/`) now allows the directory itself, not only its contents
- The system toolbox's `list-directory` now honours a configured `FileSandbox` even when `attach-file` is not enabled; without a sandbox it stays unrestricted
- `documentation/cli-commands.md` documents the `config` command

#### `agents-exe spectate`
- A read-only live dashboard of a running `agents-exe serve`/`agents-server` (`--attach URL|PATH`): the session and sub-agent tree, the tool calls running and recently finished, and the text of one session
- Library: the model is `System.Agents.Spectate`, a fold over the runner's events
- See `documentation/cli-commands.md` (spectate) and `documentation/agents-server.md` (Watching with spectate)

#### `agents-server`: several servers on one Postgres database
- A session's run holds a lease (`run_owner`, `run_lease_until`, Postgres migration 4), renewed while the run lasts; another server takes the session over once its owner stops renewing
- While another server holds the lease the session is busy: messages and completed calls go to its mail, resume and delete are refused, cancel posts `StopRun`
- Library: `System.Agents.Host.Coordination` (`noCoordination` for a single process)
- See `documentation/agents-server.md` (Several servers on one database)

#### `agents-server`: stored agents with bash tool files and helpers
- `PUT /v1/agents/:slug` stores the files of an agent's bash tools (a `files` object; `files` column, migration 2), written to a directory of their own at each load
- `extraAgents` of a stored agent name other stored agents by slug; an unknown helper, a cycle, or a path that leaves the agent's directory is refused, and a helper in use cannot be deleted
- See `documentation/agents-server.md` (Storing agents)

#### `agents-server`: API keys per owner, isolated tool calls
- `--owner-api-keys OWNER=FILE` (repeatable, with `--auth-tokens`): an owner's sessions, sub-sessions included, use that owner's keys file
- `--isolate-tools docker:IMAGE|process:PATH`: bash and MCP tool calls run in a worker, with no in-process fallback; off by default
- A helper that is not also a root agent runs as a session of its own
- See `documentation/agents-server.md` (API keys per owner, Isolating tool calls)

#### Named file sandboxes
- An agent may declare file sandboxes once, by name, in `fileSandboxes`; a builtin toolbox (System, Developer, Lua) refers to one with `"FileSandbox": {"ref": "<name>"}`
- The inline `FileSandbox` form is unchanged; an undeclared name is a loading error, also reported by `validate-agent`
- `sandbox-ref(name)` in the `agents` template library
- See `documentation/tools.md` (Named Sandboxes)

#### Agent templates
- An agent file may be a tramaj program (`.tramaj`), evaluated once at load to the JSON an agent file holds
- `$ctx` is the process parameters (`--set`, `--pin`, `--params-file`); a template may only read process-scope, non-secret parameters the agent declares
- `tramajLibraries` in `agents-exe.cfg.json` lists directories of shared libraries; a built-in `agents` library builds sandboxes and toolboxes
- `agents-exe check --show-config` prints the evaluated JSON
- See `documentation/agent-templates.md`

#### `agents-exe paths` Command
- Added new diagnostic command `agents-exe paths` to show all important configuration paths
- Displays config file location, agent files, API keys file, and session storage directory
- Supports `--json` flag for machine-readable output
- Helps users debug configuration issues when running outside a project

#### Session Storage Fix
- Fixed bug where conversation JSON files were empty when running outside a project
- Sessions are now properly stored in `~/.config/agents-exe/sessions/` when no project config is found
- The sessions directory is created automatically on first use

#### `--agent <slug>` Selection
- Added `--agent <agent-slug>` (or `-a <slug>`) command line argument
- Allows selecting agents by their slug instead of full file paths
- Example: `agents-exe run --agent openai-assistant -p "Hello"`
- Provides helpful error messages listing available agents when slug is not found

#### `--alias <name>` Prompts
- Added `--alias <name>` command line argument for well-known prompts
- Predefined aliases available:
  - `translate`: Translate text to English
  - `summarize`: Summarize text content
  - `code-review`: Review code for issues
  - `explain`: Explain code in plain English
- Aliases can be configured in `agents-exe.cfg.json`
- Supports template variables: `{{content}}`, `{{language}}`, `{{filename}}`
- Auto-detects programming language from file extension

### Bug Fixes

#### `watch-session`: an event is no longer missed while its watcher is being loaded
- **Fixed:** an event that `watch-session` forwarded at the moment when the watching session was loaded into memory (its first run after a server restart or after a long idle time) was stored, but the session's next run and `GET /v1/sessions/:id/mail` didn't show it until the session got other mail or was unloaded. The same held for mail from another session and for a helper's report
- **Fixed:** after one event that could not be stored, e.g. because the database was locked, a watch stopped without a word. It now goes on with the next event, and the server logs the failure (`coordination.failed`)
- See documentation/agents-server.md (`GET /v1/sessions/:id/mail`)

#### Helper agents: one file named by several paths is one agent
- **Fixed:** an agent didn't load when two paths of different spelling led to the same helper file, such as `bob.json` in one agent's `extraAgents` and `../bob.json` in that of `helpers/amy.json`: "Duplicate agent slug 'bob'". The same for a helper in another directory that references its caller back, for an absolute path next to a relative one, for a file both in a `toolDirectory` and referenced, and for symbolic links. It's now one agent, offered once to each agent that names it
- Two different files with one slug are refused as before, with both paths. So is a copy
- The path that led to the file first is the one shown, and relative paths in the file start from its directory. If a symbolic link in another directory leads there too, a warning at load names both paths
- See documentation/advanced-configuration.md (`extraAgents`)
- Library: `AgentTree.Trace.ReferenceValidationTrace` has a new constructor, `LinkedFromOtherDirectory`

#### The `agents-tui-e2e` suite passes again
- **Fixed:** the byte counts of the Session panel are compared as `N B`, so a change in how a session's bytes are counted no longer fails the suite
- **Fixed:** about one run in fifteen failed with "launched app exited": a scenario's tool file was "busy" when scenarios started together
- See `documentation/tui.md` (Screenshots and end-to-end tests)

#### The `os-benchmarks` component compiles again
- **Fixed:** `cabal bench os-benchmarks` failed to compile. The benchmarks of `System.Agents.OS.Persistence` are gone with that module; those of entities, components, queries, locks and resources run
- `cabal build all --enable-benchmarks -ftui-e2e` builds every component, the two that a plain `cabal build all` skips included
- See `documentation/AI-CONTEXT.md` (Build and test)

#### Session sandboxes on Postgres: a background call that ended after its run no longer keeps the container running
- **Fixed:** with sessions in Postgres, a background tool call that went on after its session's run (after a pause or a cancelled run, for example) and then ended still counted as running on the server that ran it, until the session ran again. That server kept the session's container up and the session in memory. It now applies `idle.then` after the idle time and drops the session at `--live-session-ttl`, as on SQLite. A session in Postgres without a sandbox is dropped likewise
- A call still counts while it runs, on this server or another one, and when a server can't tell: a call it neither ran nor found lost may run on a server of an earlier version, and one that it ran may have been started again elsewhere (`rerunOnRestart`). So it looks at the session's lease and its stored turns first, and leaves everything alone when the database doesn't answer
- A server knows this of its own calls until it is restarted. After that, such a call holds as before, in the sessions that somebody opens, until their next run
- Nothing changes on SQLite, nor in what a session shows. There is no new option
- See documentation/session-sandboxes.md (Servers that share a database and a machine)

#### Session sandboxes: of several servers on one Postgres database, one at a time stops or snapshots a sandbox
- **Fixed:** servers that share a Postgres database and a machine could apply `idle.then` to the same idle sandbox in the same seconds: two snapshots, or a `sandbox.failed` event from the late one. The late one could also remove the container that a session had just been resumed in. A server now claims the sandbox in the database first, and the others leave it alone
- **Fixed:** a session resumed on one server while another one stops or snapshots its sandbox waits, and goes on from the stopped container or the new snapshot. A run takes its session's lease before it looks at the sandbox, no longer after
- When a server dies in the middle of a step, the next one waits up to 30 seconds, looks at what podman has, and goes on from there. No file is lost: a container is removed only once its snapshot is recorded, and never while it runs
- **Changed with Postgres:** `idle.then: snapshot` stops the container before it takes the snapshot. If the snapshot fails, the container stays stopped with its files and the next run starts it; it kept running, and the snapshot was tried again
- **When upgrading:** a new table, `sandbox_claims`, is made at the first start, on Postgres. A server of an earlier version goes on working next to new ones but doesn't claim anything: until all are upgraded, it may still stop or snapshot a sandbox while another server does, or while a session resumes there
- **Fixed, on SQLite too:** the idle check could stop a sandbox in the moment in which a run of its session started. And after a crash right between a snapshot and its record, the session went on from an older snapshot
- On SQLite nothing else changes. There is no new option
- See documentation/session-sandboxes.md (Servers that share a database and a machine)
- Library: `SandboxStore.sstClaims`, with `SandboxClaims`, `Claimed` and `ClaimState`; `SandboxBackend.sbRemoveStopped`; `SandboxManager.smClaimTtl`

#### Session sandboxes: a background call lost in a restart no longer keeps the container running
- **Fixed:** when a server on SQLite was killed while a background tool call ran, the restarted server took the call for one that still runs: the session's container stayed up, and the session stayed in memory, until somebody resumed it or wrote to it. The container is now stopped (or snapshotted) after its idle time, like any other. Its files are kept, and the next run starts it again
- **Fixed:** the same after a background call that ended once its run was over (after a pause, for example), and after the calls of a cancelled run
- A call that runs in the server holds the container and the session as before. On Postgres, so does a call that another server may be running; only the calls of a session taken over from a server that died are known to be lost, and such a session is now also dropped from memory at `--live-session-ttl`
- Nothing changes in what the session shows: a lost call is still listed as running until the next run, which tells the model that its result is lost, or starts it again (`rerunOnRestart`)
- **What to check:** two programs on one SQLite file (two servers, or a server and a TUI) were never supported. One of them may now stop a container in which the other's background call runs, also when it has that session in memory
- See documentation/session-sandboxes.md (What the session does to its sandbox; Restarts)

#### Session sandboxes: servers on one Postgres database no longer stop a sandbox that another one's service uses
- **Fixed:** of several servers that share a Postgres database and a machine, the idle check or the shutdown of one stopped the container in which a `service` process or a background call of another was still running, once the run that started it was over. The server that has such a process or call now notes it in the database, and the others leave the sandbox running
- **Fixed:** the sandbox of a session whose server died in a run could stay up until a server was restarted. The server that takes the session over now starts its idle timer. A note expires 30 seconds after its server stopped renewing it, so a dead server holds nothing up
- **When upgrading:** a new table, `sandbox_uses`, is made at the first start, on Postgres and SQLite. Servers of an earlier version go on working next to new ones, but neither write nor read the notes: until all are upgraded, they may still stop a sandbox under another's service, and theirs are not protected
- One server, a database for each server, and `agents-exe run` behave as before. There is no new option
- See documentation/session-sandboxes.md (Servers that share a database and a machine)
- Library: `SandboxStore` has `sstUse`, `sstUnuse` and `sstUses`, with `SandboxUse`; `SandboxManager` has `smProcesses` and `smUseLock`; `Manager.noteUses`, `addUse`, `endUses`, `usedElsewhere`, `deadServerSince`

#### Session sandboxes: a second server on the machine no longer deletes the first one's containers and snapshots
- **Data loss, fixed:** at start, a server with `--session-sandbox podman` removed every session container and snapshot on the machine that its own database did not know. A second server with another `--db`, a test server or a new database was enough to delete the sandboxes of all the others, running ones included. Each database now has an id of its own, written on what it makes, and a server only removes what its own database made
- **When upgrading:** containers and snapshots from before keep working under the server whose database knows them. The others are kept, and named in a `sandbox.kept` log line with the command that removes them. A server of an earlier version still deletes them at its start: stop and upgrade every server on the machine before starting any
- **Fixed:** dropping an old snapshot (retention, or deleting a session) used `podman rmi -f`, which removes the containers that use the image: a session, or a fork of it, could lose its running container and the files in it. The snapshot is now kept until no container uses it
- **Fixed:** a stopped container that failed to start once was removed and replaced from the last snapshot. The run now fails with the reason, and the container is kept
- **Fixed:** a server that shuts down no longer stops the sandbox of a session that another server on the same Postgres database is running
- A leftover container of one's own (after a crash) is removed 10 minutes after it was made at the earliest, at start or while the server runs, and no longer at once
- A copy of a database, or of a `run --session-file` file, gets another id: sessions in the copy start in containers of their own. `--session-sandbox-host-id` is no longer needed to run servers with a database each
- See documentation/session-sandboxes.md (Several servers on one machine)
- Library: `SessionSandbox.Ownership`; `sbSnapshot` takes labels, `sbListSnapshots` returns them, `sbInstanceLabels` and `sbSnapshotLabels` are new; `SandboxStore` has `sstIdentity`, `sstMade`, `sstMadeNames` and `sstForget`; `PodmanConfig` has no store id; `shutdownSandboxes` takes which sandboxes are in use elsewhere; `HostTrace` has `HostSandboxKept`

- Session sandboxes: resuming a session whose snapshot image is gone (removed to free disk, for example) no longer tries to pull it from `https://localhost`. The run fails with `sandbox_failed: restore: snapshot … is gone from this host`, which says that nothing was pulled and where the recovery choice `discard` would restart from (an older snapshot, or the image). A snapshot whose row is missing from the store fails the same way; the session used to start from the image without a word. The check comes before the old instance is removed, so an instance that still exists is kept. See documentation/session-sandboxes.md (Recovering a stuck sandbox). Library: `podmanCreateArgs` adds `--pull=never` for a snapshot; `sbSnapshotExists` is `False` only when podman says there is no such image, not when podman itself fails
- After a restart, the last tool result no longer reaches the model twice, as the tool's result and again as `[mail …]` with the next round of tool calls: the mail that announces a finished call is read past when the session already has its result. A call that ended just before the process died, before the session was stored with its result, now gets that result as its tool message, where it was reported as orphaned and its result followed as mail. Sessions stored by an earlier version are covered. See documentation/async-tool-calls.md. Library: `Session.Types.lostCallMark`; `failRunningCalls` takes the response as a function of the call's id; `Step.deliveredByStepper` takes the session
- Tool output with an invalid UTF-8 byte (say a multibyte character cut by `head -c`) is kept as text, each bad byte read as U+FFFD, as long as it has no NUL byte and at most one byte in twenty is bad. It used to be stored as an `application/octet-stream` attachment and sent to the model as an `image_url` part; text-only OpenAI-compatible servers answer 500 to that, so the session failed on every resume. Sending is guarded too, so sessions stored that way resume: an `application/octet-stream` attachment is never sent as an image, and in a tool response only PDFs, images and text go as themselves, anything else as its text when it is mostly text or as `[binary output, N bytes, not shown]`. Library: `Media.Types.decodeMostlyText`; `Session.OpenAI.toolMediaContentPart`, `unshowableMediaPart`, `buildOpenAIPayload`
- Compaction: `compaction.trigger.contextBytes` counts the messages users post. A message posted over HTTP or typed in the TUI, the first of the session included, added nothing to the session's byte count, nor did mail that arrived while a run was going, so a conversation of long messages and short answers was compacted late or never; without a tool call, the system prompt and tool catalogue were missing too. The count now comes from what the user turns hold instead of from their records, so it covers stored sessions. A message counts as its UTF-8 bytes (it was four bytes per character where it was counted at all), attachments not included. **An agent with a trigger may now compact earlier than before.** Library: `Session.Types.sessionTotalBytes`; `userQueryBytes`, `userToolResponseBytes` moved there from `Session.Step`
- Compaction: the session's byte count (`sessionTotalBytes`, which `compaction.trigger.contextBytes` is compared to) counts the system prompt and tool catalogue once, from the newest user turn. Every tool-response turn records them, and the count added them again on every tool round: with a 65 KB tool catalogue a 400 KB trigger fired after five tool rounds, on a request of about 85 KB, and again every few rounds after each compaction. Stored sessions are counted the new way too; the per-turn records are unchanged. Library: `Session.Types.promptAndToolsBytes`, `systemPromptBytes` and `toolsBytes` moved there from `Session.Step`
- Session runner: shutting down waits for runs that had already stopped but were still in their last steps (the report to a detached helper's parent). Before, the database could close under them (`SQLite3 returned ErrorBusy while attempting to perform close`)
- `agents-server`: `runServer` puts back the process's SIGTERM and SIGINT handlers when it returns, so a process that goes on after it still stops on a signal
- Stored agents: their tool files are written through a close-on-exec descriptor. A process spawned at the same moment by another thread inherited the descriptor, and running the tool failed with `Text file busy` for as long as that process lived
- `agents-server-tests` runs one test at a time by default (`-j` or `TASTY_NUM_THREADS` override). With tests run in parallel, the GHC 9.10 runtime could leave threads blocked forever on a black hole (GHC issue #26324). The suite also stops on SIGTERM now, and exits after 300 seconds if it is still running
- The Lua toolbox's `MaxMemoryMB` is now enforced: a script that allocates past the limit fails with "Lua script exceeded the memory limit of N MB" instead of growing until the host runs out of memory
- Background tool calls: a result is sent to the model once. In a session with a mailbox (TUI, one-shot, server) each finished call was also rendered as mail, so its result appeared a second time; and a result the model had read with `get-tool-call-status` was repeated by the delivery notice, which now says `result already read with get-tool-call-status`
- `cancel-tool-call` (and `CancelCalls` mail) stops a call's thread even when the session was resumed with a newly built agent; before, it only marked the call cancelled and the thread kept running
- `Session.Loop.run` and `runWithProgress` no longer loop forever on a turn that only waits on deferred calls: they throw `BlockedOnDeferredCalls`, which carries the session
- `runAsyncKeepingAgent` / `runAsyncWithProgressKeepingAgent` return the agent holding the engine that owns the calls still running at a pause
- See `documentation/async-tool-calls.md`
- TUI: text sent twice within a second while a session is busy is all kept in the draft; before, each send appended to the copy of the draft the conversation list had last drawn, so the earlier paragraph could be lost, `Ctrl+D` could answer "No draft to clear" for a draft just made, and a message sent right after a run stopped could stay in a draft that nothing posted
- TUI: token counts of 10 and more are shown with their digits in order (`12 tokens`, `1,234`), not reversed within each group of three (`21`, `1,432`)
- TUI: the Help tab says how a run paused with `Ctrl+B` is resumed (`Ctrl+B` again); it named `Ctrl+C`, which does not resume
- Versioned SQLite toolboxes: a `restore_from` handle that names no snapshot (missing, malformed, or for another toolbox) is an error for both the query and the promote tool; before, the call quietly ran on, or promoted, the base database

### Improvements

#### SQLite toolbox: a write says how many rows it changed
- An `INSERT`, `UPDATE`, `DELETE` or `REPLACE` through `sqlite_{name}_query` answers with `changedRows`, and 0 means that it matched nothing. A write answered `rowCount: 0` whatever it did, so a model ran a correct `UPDATE` a second time to learn whether it had worked
- When a call holds several such statements, `changedRowsByStatement` has the number for each: `[{"statement": 2, "changedRows": 166}, {"statement": 3, "changedRows": 0}]`
- `alsoChangedRows` counts the rows that triggers and foreign key actions (`ON DELETE CASCADE`) changed as a consequence. It's there only when there are some
- `rowCount` is still the number of rows returned. Calls without such a statement (reads, `CREATE TABLE`, `PRAGMA`) answer as before. Same on read-write and versioned toolboxes, and through Lua's `tools.call`
- The description of a writable toolbox says so to the model, in 109 more characters. Its example of `UPDATE ... RETURNING` is gone
- See documentation/tools.md (SQLite Tools)
- Library: `SqliteToolbox.QueryResult` has `resultChanged`

- Serve web UI on phones: a collapsible left sidebar, a session list that scrolls instead of squashing its entries, the composer on its own row with a compact action menu, message bubbles that fit and tables that render. A **Check** button next to the token field verifies the bearer token (one `GET /v1/agents`) and reloads the page when it is accepted
- Developer toolbox: the tool's schema names only the enabled capabilities. Before, the shared parameter descriptions were fixed strings that listed every capability (`path` named `search-files` even with it disabled), and `spec_name` and `snapshot_ref` were always declared; with `search-files` disabled the model still called it in 8 of 12 runs of Files sweep #2 (https://github.com/lucasdicioccio/agents-exe/pull/656). `recursive`, `include_hidden` and `name_patterns` are declared for `list-directory` only, since `traverse-directory` takes only a path. A call to a capability that is not enabled now answers `CapabilityNotEnabledError` at once, before its arguments are checked (it used to say "Missing 'pattern'" first), and an unknown capability's error lists the enabled ones. Library: `disabledCapability` in `System.Agents.Tools.DeveloperToolbox`
- Better experience when running `agents-exe` outside of a project directory
- Default configuration structure is automatically created in `~/.config/agents-exe/`
- Example agents (openai-assistant, mistral-assistant, ollama-assistant, orchestrator) created automatically
- Background tool calls are traced: `tool_call.queued`, `.started`, `.progressed`, `.completed`, `.failed`, `.timed_out` and `.cancelled` lines, each with the session id and the call id, in the server's JSON log and in the `--log-json-file` / `--log-file` of `tui`, `run` and `mcp-server`. See `documentation/async-tool-calls.md` (Logs)
- A call to an unregistered tool name gets a "Tool not found" result that names the closest registered tool (edit distance, ignoring case), or lists the registered tools when none is close. An old developer toolbox name `developer_{Name}_developer_tools` points to its new `developer_{Name}`. Library: `ToolNotFound` carries the message (`ToolNotFound call Text`); see `toolNotFoundMessage` and `closestToolName` in `System.Agents.Tools.Base`
- Library: `Agent` has a `ctxAsyncTracer` field, and `mkAsyncEngine` / `mkAsyncEngineSharing` take a `Tracer IO AsyncTrace` as first argument (`Prod.Tracer.silent` for none); `AgentFactory.Trace` and `MCP.Server.Trace` have a new `AsyncToolCallTrace` constructor
- Library: `OS.Core.World.setComponent` throws `ComponentStoreMissing` for a component type that has no store in the `World`; the write was lost without a word. Register the store, and use the `World` that `registerComponentStore` returns. Helper calls no longer build `ConversationConfig`, `ConversationState` and `Lineage` components, which had no store: a helper's run is reported as events, as before

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.

