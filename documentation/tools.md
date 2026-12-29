# Tool System

The tool system provides agents with the ability to execute external commands, call APIs, and interact with other agents. Tools are dynamically registered and exposed to the LLM via the OpenAI function calling API.

## Overview

```
┌────────────────────────────────────────────────────────────────┐
│                       Tool System                               │
├────────────────────────────────────────────────────────────────┤
│  ┌─────────────┐  ┌─────────────┐  ┌─────────────┐            │
│  │ Bash Tools  │  │  MCP Tools  │  │ OpenAPI     │            │
│  │ (scripts)   │  │ (servers)   │  │ (REST APIs) │            │
│  └──────┬──────┘  └──────┬──────┘  └──────┬──────┘            │
│         │                │                │                    │
│         └────────────────┴────────────────┘                    │
│                          │                                      │
│                   ┌──────▼──────┐                              │
│                   │  Toolbox    │                              │
│                   │  (merging)  │                              │
│                   └──────┬──────┘                              │
│                          │                                      │
│                   ┌──────▼──────┐                              │
│                   │ ToolRegistration│                           │
│                   │ (LLM schema) │                              │
│                   └─────────────┘                              │
└────────────────────────────────────────────────────────────────┘
```

## Tool Types

The framework supports multiple tool types:

| Tool Type | Description | Use Case |
|-----------|-------------|----------|
| **Bash Tools** | Executable scripts | External commands, system integration |
| **MCP Tools** | MCP servers | Standardized tool protocols |
| **OpenAPI Tools** | REST APIs | API integrations |
| **PostgREST Tools** | Database endpoints | Database queries |
| **SQLite Tools** | SQLite databases | Local SQL queries |
| **System Tools** | System information | Runtime context, session introspection, command execution |
| **Developer Tools** | Development utilities | File editing with multi-turn sessions, agent validation/creation |
| **IO Tools** | Haskell functions | In-process operations |
| **Lua Tools** | Lua scripts | Embedded scripting |
| **Skills** | Progressive disclosure | Procedural knowledge |
| **Declared Tools** | Schema only, no implementation | Tools a client of agents-server runs (calls are always deferred, see `agents-server.md`) |

## Media Types and Multi-Modal Support

The framework supports media attachments and multi-modal responses for LLM interactions.

### Media Type Classification

```haskell
-- System.Agents.Media.Types
data MediaType
    = MediaImage ImageType
    | MediaAudio AudioType
    | MediaVideo VideoType
    | MediaApplication ApplicationType
    | MediaText TextSubtype

data ImageType = ImagePNG | ImageJPEG | ImageGIF | ImageWebP | ImageSVG
data AudioType = AudioMPEG | AudioWAV | AudioOGG | AudioMP3 | AudioAAC | AudioFLAC
data VideoType = VideoMP4 | VideoWebM | VideoOGG | VideoAVI | VideoMOV
data ApplicationType = AppPDF | AppJSON | AppXML | AppOctetStream | AppZip
data TextSubtype = TextPlain | TextHTML | TextCSS | TextCSV | TextMarkdown
```

### Media Attachments

```haskell
data MediaAttachment = MediaAttachment
    { mediaMimeType :: Text        -- e.g., "image/png"
    , mediaBase64Data :: Text      -- Base64-encoded content
    , mediaFilename :: Maybe Text  -- Optional filename
    }
```

### Content Parts for Mixed Responses

```haskell
data ContentPart
    = TextPart Text
    | MediaPart MediaAttachment
```

### Declaring Media Output in Scripts

Tools can declare their output media type in the describe output:

```bash
#!/bin/bash

if [ "$1" == "describe" ]; then
    echo '{
        "slug": "generate_chart",
        "description": "Generates a chart image",
        "args": [...],
        "output-media-type": "image/png"
    }'
    exit 0
fi

# Generate and output PNG image to stdout
./generate-chart "$@"
```

Supported media types:
- **Images**: `image/png`, `image/jpeg`, `image/gif`, `image/webp`, `image/svg+xml`
- **Audio**: `audio/mpeg`, `audio/wav`, `audio/ogg`, `audio/mp3`, `audio/aac`, `audio/flac`
- **Video**: `video/mp4`, `video/webm`, `video/ogg`, `video/avi`, `video/quicktime`
- **Documents**: `application/pdf`, `application/json`, `application/xml`, `application/zip`
- **Generic**: `application/octet-stream`

### Tool Result Types with Media

```haskell
data CallResult call
    = -- | Successful execution with optional media type hint
      BlobToolSuccess call ByteString (Maybe MediaType)
    | -- ... other constructors

data UserToolResponse
    = TextResponse Text                    -- Plain UTF-8 text
    | JsonResponse Aeson.Value             -- Structured JSON data
    | MediaResponse MediaAttachment        -- Single binary media
    | MixedResponse [ContentPart]          -- Multi-modal content
```

## Tool Registration

All tools are registered using the `ToolRegistration` type:

```haskell
data ToolRegistration = ToolRegistration
    { innerTool :: Tool ()
    , declareTool :: OpenAI.Tool
    , findTool :: OpenAI.ToolCall -> Maybe (Tool OpenAI.ToolCall)
    }
```

### Registration Flow

1. Tool sources (bash, MCP, OpenAPI, System, Developer) generate `ToolRegistration` values
2. Registrations are combined into a single list
3. The list is passed to the LLM API as available functions
4. When the LLM calls a function, the executor is invoked

## Bash Tools

Bash tools are executable scripts stored in the agent's tool directory.

### Script Requirements

Scripts must support a `describe` subcommand that outputs JSON:

```bash
#!/bin/bash

if [ "$1" == "describe" ]; then
    echo '{
        "slug": "my-tool",
        "description": "What this tool does",
        "args": [
            {
                "name": "input",
                "description": "Input parameter",
                "type": "string",
                "backing_type": "string",
                "arity": "single",
                "mode": "dashdashspace"
            }
        ],
        "empty-result": {"tag": "AddMessage", "contents": "No results"}
    }'
    exit 0
fi

# Main execution
input="$1"
echo "Result for: $input"
```

### ScriptInfo Schema

```haskell
data ScriptInfo = ScriptInfo
    { scriptArgs :: [ScriptArg]
    , scriptSlug :: Text
    , scriptDescription :: Text
    , scriptEmptyResultBehavior :: Maybe ScriptEmptyResultBehavior
    , scriptOutputMediaType :: Maybe Text  -- Media type for binary output
    -- and the fields for subcommands and protocol 2, see binary-tool.md
    }

data ScriptArg = ScriptArg
    { argName :: Text
    , argDescription :: Text
    , argTypeString :: Text
    , argBackingTypeString :: Text
    , argTypeArity :: ScriptArgArity          -- "single" or "optional"
    , argCallingMode :: ScriptArgCallingMode  -- "dashdashspace", "dashdashequal", "positional", "stdin" or "env"
    }
```

### Environment Variables

When a bash tool runs, it receives context via environment variables:

| Variable | Description |
|----------|-------------|
| `AGENT_SESSION_ID` | Current session UUID |
| `AGENT_CONVERSATION_ID` | Conversation UUID |
| `AGENT_TURN_ID` | Current turn UUID |
| `AGENT_AGENT_ID` | Agent UUID (if available) |
| `AGENT_SESSION_JSON` | Full session as JSON; not set by `agents-exe` ([when it is](binary-tool.md#note-on-session-json)) |

A `FileSystemDirectory`/`SingleTool` toolbox description can also carry a
`Bindings` list, tying an argument to a fixed value or to an agent
parameter — the argument disappears from the tool's schema entirely, and
the model never sees or chooses the value. A parameter's value can also be
passed as an environment variable only (`"mode": "env"`), the one way to
bind a `secret` parameter safely. See
[Parameters, Bindings & Narrowing Sub-Agents](parameters-and-bindings.md).

### Bash Toolbox

The `BashToolbox` module manages script discovery and execution:

```haskell
data Toolbox = Toolbox
    { tools :: BackgroundVal [ToolRegistration]
    , triggerReload :: STM Bool
    }

initializeBackroundToolbox :: 
    Tracer IO Trace -> 
    FilePath -> 
    IO (Either ToolboxError Toolbox)
```

Features:
- **Hot reloading**: File changes trigger automatic reload
- **Background thread**: Non-blocking tool discovery
- **Error isolation**: Failed scripts don't break other tools

## MCP Tools

Model Context Protocol (MCP) tools connect to external servers that provide dynamic tool listings.

### MCP Server Types

```haskell
data McpServerDescription
    = McpSimpleBinary McpSimpleBinaryConfiguration
    
data McpSimpleBinaryConfiguration = McpSimpleBinaryConfiguration
    { name :: Text
    , executable :: FilePath
    , args :: [Text]
    }
```

### MCP Client Runtime

```haskell
data Runtime = Runtime
    { procHandle :: ProcessHandle
    , stdinHandle :: Handle
    , stdoutHandle :: Handle
    , toolsList :: TVar [ToolDescription]
    , callResults :: TVar (Map CallId Value)
    }
```

### MCP Tool Flow

```
1. Start MCP server process
2. Initialize connection
3. Query available tools
4. Register tools with LLM
5. On LLM call:
   a. Send tool_call message to MCP server
   b. Wait for response
   c. Return result to LLM
```

The model reads the result as JSON, with `isError` when the tool failed. The
base64 data of audio and files is left out, and `structuredContent` is there
only when the result has no text.

#### Images in an MCP result

A screenshot or a chart an MCP tool answers with (`{"type": "image", "data",
"mimeType"}`) is kept as an image, as a bash tool's image output is:

- **The model** gets the image, between the texts of the result, in the order
  the server sent them. A text stays as it is; a link or another item is JSON.
  `isError` (when true), `_meta` and `structuredContent` (when there is no text)
  come first, as one JSON object. A result without an image is JSON, as above.
- **The person** sees it in the agent's turn of the web UI, with a Download
  button. The terminal UI and `session-print` can't draw it: they name its type
  and size, `[attached image/png, 34 KB]`.
- **A Lua script** gets the whole MCP result, with the base64 `data`, in
  `output.content`. What the script returns is text: a script can't hand an
  image on to the model.

What is kept as an image is decided by its bytes: PNG, JPEG, GIF or WebP, with
the type they show, whatever `mimeType` says. Anything else called an image (an
SVG, a page) is never drawn; the model reads why, as it does for an image over
5 MB, or past 20 MB of images in one result: `[image left out: declared
image/png, over 5 MB]`. Audio, and files (`resource.blob`) even when they hold
an image, are given by their type and size only.

The session keeps the image, and every later request carries it, until a
compaction. It counts for at most 6000 bytes in the session's size
(`compaction.trigger.contextBytes`), not for its base64.

##### A model that takes no images

Nothing has to be set. When the provider refuses a request that holds an image
(400, 413, 415 or 422, or another error that speaks of images), the request is
made once more with a line in place of each image, `[an image you can't see:
image/png, 34 KB; this model did not take it]`, and these images are not sent
again while the session stays loaded. The images of earlier messages stay in the
request if the model takes it with only the new ones left out. When every try
fails, the first error is the one reported. An error about the key, the rate
limit or a server that is down (401, 403, 408, 429, 502, 503, 504, 529) is never
taken for one about images. `agents-server` logs `llm.images_refused`.

A PDF, which is sent as a `file` part, goes the same way, with its name in the
line: `[a file you can't see: report.pdf, application/pdf, 34 KB; this model did
not take it]`. For a request that holds one, an error with another status also
counts when it speaks of PDFs or of file input. When a request holds images and
PDFs, it is tried without the PDFs, then without the images, then without both,
so that a model with vision keeps the images.

The person is told as well: the answer that was given without an image carries
`Answered without 1 image (image/png, 34 KB): the model did not take it: ...` in
the web UI, the terminal UI and `session-print`; `run` and `session resume` say
it on stderr. The session keeps the image or the PDF.

To never send an image, which saves the refused request, set it in the agent
file (PDFs are still sent):

```json
{ "sendImages": false }
```

Both apply to every image of a request, those of bash tools, `attach-file` and
the user included. One case differs: an image or a PDF the user attaches, in a
session where no tool was called yet, is an error when the model refuses it, so
that they can attach another. The session is not lost: `resume` goes on without
it, and so does the next `run --session-file` that attaches no file. See
[A refused image or PDF](agents-server.md#a-refused-image-or-pdf).

### MCP Protocol Messages

```json
// Tool list request
{"jsonrpc": "2.0", "method": "tools/list", "id": 1}

// Tool list response
{"jsonrpc": "2.0", "result": 
  {"tools": [
    {"name": "read_file", 
     "description": "Read a file", 
     "inputSchema": {...}}
  ]}, 
  "id": 1}

// Tool call
{"jsonrpc": "2.0", 
 "method": "tools/call", 
 "params": {"name": "read_file", "arguments": {"path": "/tmp/foo"}},
 "id": 2}
```

## OpenAPI Tools

OpenAPI tools convert REST API specifications into LLM-callable tools.

### OpenAPI Server Configuration

```json
{
  "mcpServers": [...],
  "openApiToolboxes": [
    {
      "tag": "OpenAPIServer",
      "contents": {
        "SpecUrl": "https://api.example.com/openapi.json",
        "BaseUrl": "https://api.example.com",
        "Headers": {"X-API-Version": "v1"},
        "Token": "${API_TOKEN}"
      }
    }
  ]
}
```

This description can also carry a `Bindings` list, same as a bash toolbox —
see [Parameters, Bindings & Narrowing Sub-Agents](parameters-and-bindings.md).

### Requests Without an Answer

When the API cannot be reached, or the connection fails before there is an
answer, the call fails with a sentence that names the host and the cause:

```
tool call failed: could not reach api.example.com: connection refused
tool call failed: api.example.com did not answer in time
```

The headers, the query string and the body of the request are never in it, nor
in the session, the traces or the logs: they can hold the keys of the toolbox.
The same goes for PostgREST tools, for Lua's `http` functions and for the calls
to the model.

### Conversion Process

```haskell
-- Load and parse OpenAPI spec
convertOpenAPIToTools :: OpenAPISpec -> [OpenAPITool]

-- Convert operation to tool
convertOperation :: Path -> Method -> Operation -> OpenAPITool

-- Build tool parameters from OpenAPI parameters
buildToolParameters :: Operation -> ToolParameters

-- Convert to OpenAI tool format
toOpenAITool :: OpenAPITool -> OpenAI.Tool
```

### Schema Resolution

The OpenAPI module handles `$ref` references:

```haskell
resolveSchema :: Schema -> Components -> Schema
dereferenceSpec :: OpenAPISpec -> OpenAPISpec
```

Supports:
- Internal references (`#/components/schemas/Foo`)
- Nested references
- Array item references
- anyOf/allOf compositions
- Circular reference detection

### Name Normalization

OpenAPI operation IDs are normalized for LLM compatibility:

```haskell
-- Original: "pets.getById"
-- Normalized: "pets_getById"

-- Original: "/users/{id}/posts"
-- Normalized: "_users__id__posts"
```

The `NameMapping` type tracks bidirectional mapping:

```haskell
data NameMapping = NameMapping
    { nmOriginal :: Text
    , nmNormalized :: Text
    }
```

## PostgREST Tools

PostgREST tools generate database query tools from PostgREST APIs.

### Configuration

```json
{
  "postgrestToolboxes": [
    {
      "tag": "PostgRESTServer",
      "contents": {
        "SpecUrl": "http://localhost:3000/",
        "BaseUrl": "http://localhost:3000"
      }
    }
  ]
}
```

This description can also carry a `Bindings` list, same as a bash toolbox —
see [Parameters, Bindings & Narrowing Sub-Agents](parameters-and-bindings.md).

### Generated Tools

For each table endpoint, the following tools are generated:

| HTTP Method | Tool Name Pattern | Purpose |
|-------------|-------------------|---------|
| GET | `postgrest_{name}_get_{table}` | Query with filters |
| POST | `postgrest_{name}_post_{table}` | Insert rows |
| PUT | `postgrest_{name}_put_{table}` | Update rows |
| PATCH | `postgrest_{name}_patch_{table}` | Partial update |
| DELETE | `postgrest_{name}_delete_{table}` | Delete rows |

### Tool Parameters

PostgREST tools use structured parameter groups:

```json
{
  "filters": {
    "column_name": "filter_value"
  },
  "subset": {
    "limit": 10,
    "offset": 0,
    "columns": "id,name,email"
  },
  "ranking": {
    "order": "created_at.desc"
  },
  "body": {
    "name": "New Item",
    "value": 42
  }
}
```

## SQLite Tools

SQLite tools provide SQL query capabilities against SQLite databases.

### Configuration

```json
{
  "builtinToolboxes": [
    {
      "tag": "SqliteToolbox",
      "contents": {
        "Name": "analytics",
        "Description": "Analytics database",
        "Versioning": {"tag": "SqliteReadOnly", "path": "./analytics.db"}
      }
    }
  ]
}
```

`Versioning` chooses how the database is accessed:

| Tag | Fields | Behaviour |
|-----|--------|-----------|
| `SqliteReadOnly` | `path` | Reads `path` and never changes it; only what reads runs, see [Read-only toolboxes](#read-only-toolboxes) |
| `SqliteReadWrite` | `path` | Every statement is allowed and writes go straight to the file. Each call has a connection of its own, see [What ends with a call](#what-ends-with-a-call) |
| `SqliteVersioned` | `shared`, `basePath`, `storageRoot`, `retention` | Every write goes to a new snapshot, never to `basePath`; see below |

### Tool Interface

Each SQLite toolbox exposes a `sqlite_{name}_query` tool:

```json
{
  "sql": "SELECT * FROM users WHERE active = 1 LIMIT 10"
}
```

**Parameters:**
- `sql` (string, required): one or more SQL statements, separated by semicolons
- `restore_from` (object, versioned toolboxes only): a `versionHandle`, or
  `{"original": true}` for the database file; the call runs on that version
  instead of the current one, see
  [Going back](#version-handles-and-restore_from)

It answers `{"columns": [...], "rows": [[...]], "rowCount": N,
"executionTime": ...}`; on a versioned toolbox a write also returns the
`versionHandle` of the snapshot it made. `rowCount` is the number of rows
returned, so it is 0 after a write that worked. End a write with `RETURNING` to
get the rows it wrote: `INSERT INTO t (a) VALUES (1) RETURNING id`.

**How many rows a write changed.** An `INSERT`, `UPDATE`, `DELETE` or `REPLACE`
also answers with one of the first two keys, and `alsoChangedRows` beside `changedRows`
when it applies:

| Key | When | Value |
|-----|------|-------|
| `changedRows` | the call holds one such statement | the rows it inserted, updated or deleted: `3`, or `0` when it matched none |
| `changedRowsByStatement` | the call holds several | the same for each: `[{"statement": 2, "changedRows": 166}, {"statement": 3, "changedRows": 0}]`. There is no total, which would read as 332 rows moved after an `INSERT ... SELECT` and a `DELETE` of 166 |
| `alsoChangedRows` | more rows changed as a consequence | those that triggers and foreign key actions (`ON DELETE CASCADE`) changed. On a database with full-text tables it includes rows of the tables SQLite keeps for them |

- The count is SQLite's `changes()`. An `UPDATE` counts each row it matched, also
  one that already had the value. An upsert counts the rows it updated. Rows that
  `INSERT OR IGNORE` left out aren't counted, nor are those a `REPLACE` removed to
  make room
- A write to a view changes no rows of its own: `changedRows` is 0, and
  `alsoChangedRows` has what the view's triggers wrote
- A `ROLLBACK` in the call doesn't take back the counts of the statements it undoes
- Any other call has none of these keys: a read, a `CREATE TABLE` (also one with
  `AS SELECT`, whose rows SQLite doesn't count), a `PRAGMA`

**Several statements.** All statements of a call run, in order, or none does
and the call is an error:

- They are one transaction. When a statement fails, those before it are undone,
  those after it don't run, and the error names the one that failed
- `columns`, `rows` and `rowCount` are those of the last statement that returns
  rows. `statementsRun` counts the statements, and `earlierResults` has the rows
  of the others that return some:
  `[{"statement": 1, "columns": [...], "rows": [[...]], "rowCount": N}]`. Both
  keys are there only when they have something to say
- `BEGIN`, `COMMIT` and `ROLLBACK` work within a call and aren't needed. A call
  that would leave a transaction open is an error, and nothing of it is kept: a
  transaction can't go on into the next call. A `SAVEPOINT` that is not released
  is saved with its call
- `VACUUM`, and other statements that SQLite refuses in a transaction, need a
  call of their own

Foreign keys are enforced, and `PRAGMA foreign_keys = OFF` is refused. To write rows in any order, start the call
with `PRAGMA defer_foreign_keys = ON`: the check then comes at its end.

After the `Description` of the agent file, the tool's description tells the
model this, how to see all tables and columns in one call
(`SELECT sql FROM sqlite_master`), that foreign keys are enforced, and on a
versioned toolbox how to go back to an earlier version. The agent file doesn't
have to repeat it: use `Description` for what the data is.

A `REAL` value is written with the shortest digits that read back as the same
double: `2.35`, `0.1`, `1.0e-7`, and `2` for `2.0`. A very large one is written
out with zeros (`1e22` as `10000000000000000000000`), negative zero as `0`, and
an infinity as `1.0e9999` or `-1.0e9999`, which a reader of doubles, Lua's
`json.decode` included, takes as infinity.

A `BLOB` that is valid UTF-8 is written as its text. Any other is described by an
object, which no other value gives, so that an image isn't sent to the model:

| Value | In `rows` |
|-------|-----------|
| `BLOB`, valid UTF-8 (an empty one included) | its text |
| `BLOB`, up to 32 bytes | `{"blobBytes": 2, "hex": "FF00"}`: its size and all of it |
| `BLOB`, longer | `{"blobBytes": 52311, "startsWithHex": "89504E470D0A1A0A0000000D49484452"}`: its size and its first 16 bytes |
| `TEXT` with bytes that are not UTF-8 | its text, with `\ufffd` (the character `�`) for what is invalid |

For more of a `BLOB`, or for the exact bytes of a `TEXT`, use `hex(b)`, or
`hex(substr(b, 1, 100))` for a part. `x'FF00'` writes one or compares with it. A
value read with a `\ufffd` in it is not the one in the database: `WHERE name = ...`
doesn't find it, and writing it back changes it. A zero character in a `TEXT` is
kept (`\u0000`), and so is what follows it.

### What ends with a call

Each call opens the database and closes it again, on every kind of toolbox. So
nothing that a call sets on its connection is there for a later call, of the
same session or of another one. These work within one call and end with it:

- temporary tables, views and triggers
- an `ATTACH`: write it and the statements that use it in one call
- `PRAGMA` settings such as `query_only`, `case_sensitive_like`, `cache_size` or
  `synchronous`
- `last_insert_rowid()`, `changes()` and `total_changes()`, which are 0 at the
  start of a call. For the id of a new row, end the `INSERT` with `RETURNING id`

What is in the database file stays: tables, `user_version`, and the journal mode
if it is WAL or a change from it. A `SqliteReadWrite` toolbox switches the file
to WAL mode when the agent is loaded, and leaves it as it is after that.

`hard_heap_limit`, `soft_heap_limit`, `temp_store_directory` and
`data_store_directory` hold for the whole program, so a `PRAGMA` that sets one is
refused.

A `SqliteReadWrite` toolbox creates a missing file when the agent is loaded. When
the file is deleted after that, calls are errors that say so, until the agent is
loaded again. A file put in its place is used from the next call on. With
`":memory:"` as its `path`, the database is kept in memory (at most 1 GiB) and
shared by all calls until the program ends.

### Read-only toolboxes

A `SqliteReadOnly` toolbox can't change its database, however the SQL is
written. SQLite decides that, not the first word of a statement:

- each call opens the file read-only, so SQLite itself can't write it, and
  nothing that a call sets on its connection is there for the next call
- before a statement runs, SQLite reports what it would do, and all but reading
  is refused: writes (`WITH ... DELETE` too), temporary tables, `ATTACH`,
  `VACUUM INTO`, `load_extension`, and each `PRAGMA` that sets something or may

What reads runs, also after a comment or with other statements in one call:
`SELECT`, `WITH ... SELECT`, `VALUES`, `EXPLAIN` of a query, and these pragmas:

- `table_info`, `table_xinfo`, `table_list`, `index_list`, `index_info`,
  `index_xinfo`, `foreign_key_list`, `foreign_key_check`, `integrity_check`,
  `quick_check`
- without a value: `user_version`, `application_id`, `schema_version`,
  `data_version`, `encoding`, `page_size`, `page_count`, `max_page_count`,
  `freelist_count`, `auto_vacuum`, `foreign_keys`, `query_only`,
  `database_list`, `collation_list`, `function_list`, `module_list`,
  `pragma_list`, `compile_options`

A refusal says what was refused and what works instead.

The file has to exist: the toolbox doesn't create it, and an agent whose file is
missing doesn't load. A file without write permission works, and so does a
database in WAL mode, for which SQLite keeps a `-shm` and a `-wal` file beside
it, also for a reader. Where these can't be made (a read-only directory), the
database is read without them, unless a `-wal` file there still holds changes:
then it can't be read. Nor can a database with the `-journal` file of a program
that stopped in the middle of a transaction: open it once with something that
may write it. The toolbox doesn't change the journal mode.

### Versioned toolboxes

A `SqliteVersioned` toolbox never modifies its database in place. Each write
(a call with any statement other than `SELECT` or `WITH`) copies the database it
starts from into a new snapshot file, runs on that copy, and returns a handle
naming it: one snapshot per call, however many statements it holds. A call that
fails leaves no snapshot, and the head stays where it was. Reads run on the
current database and make no snapshot. The original database, `basePath`, changes
only when a snapshot is promoted.

Other programs can use `basePath` meanwhile. A snapshot has what they committed
before, also when that is still in the `-wal` file, and is of one moment. It keeps
the journal mode and the permissions of the file.

```json
{
  "tag": "SqliteToolbox",
  "contents": {
    "Name": "memory",
    "Description": "a set of memories",
    "Versioning": {
      "tag": "SqliteVersioned",
      "shared": "conversation",
      "basePath": "/path/to/memories.sqlite",
      "storageRoot": "/path/to/snapshots"
    }
  }
}
```

- `shared` (required): the sharing scope, below
- `basePath` (required): the original database; created empty if missing
- `storageRoot` (optional): where snapshots are stored, below
- `retention` (optional): which snapshots to keep, below

The toolbox exposes four tools: `sqlite_{name}_query`,
`sqlite_{name}_undo_all`, `sqlite_{name}_promote` and `sqlite_{name}_versions`.

#### Sharing scopes

The toolbox keeps a *head*, the latest snapshot written, per sharing scope.
A query without `restore_from` runs on the head of the caller's scope, or on
`basePath` when that scope has written nothing yet; a write moves the head to
its new snapshot.

| `shared` | One head per | A write is seen by |
|----------|--------------|--------------------|
| `global` | toolbox | every later call, in any conversation |
| `conversation` | session | later calls of the same session; a new session starts from `basePath` |
| `turn` | turn | later calls of the same turn; a new turn starts from `basePath` |
| `tool-call` | (none) | no later call: every call starts from `basePath`, so writes are chained with `restore_from` |

Heads are kept in memory: after a restart every scope starts again from
`basePath`, and earlier snapshots are reached through their handles (the
versions tool lists them).

#### Storage location

Snapshots are stored under the storage root as
`{session}/{turn}/snap-{N}/{name}.sqlite`, where `N` counts the toolbox's
writes since it started. The `.lineage` file beside a snapshot is what a promote
compares `basePath` with; without it, the snapshot can't be promoted. The storage root is `storageRoot` when set, else
`$XDG_DATA_HOME/agents/sqlite-versions`, else
`~/.local/share/agents/sqlite-versions`, else
`/tmp/agents-sqlite-versions`. Two toolboxes with the same name and storage
root share their snapshots.

#### Version handles and `restore_from`

A write answers with a `versionHandle`:

```json
{
  "session_id": "550e8400_e29b_41d4_a716_446655440001",
  "turn_id": "550e8400_e29b_41d4_a716_446655440003",
  "tool_call_index": 0,
  "toolbox_name": "memory",
  "timestamp": "2026-10-15T09:00:00Z"
}
```

Passing it back as `restore_from` runs the query on that snapshot:

- a read sees the snapshot as it was written; later writes never change it,
  and the head stays where it was
- a write copies the snapshot into a new one and makes that the head of the
  caller's scope, so the scope continues from the restored state (a branch);
  the restored snapshot itself is unchanged
- `PRAGMA user_version` goes back without a change: it makes a copy of that
  version the head, and answers with the copy's handle. The other pragmas that a
  [read-only toolbox](#read-only-toolboxes) runs are reads and leave the head
- a handle that does not resolve (another toolbox's, malformed, or a
  snapshot that was deleted) is an error, never a fallback to another
  database

**The original.** `{"original": true}` in place of a handle names the database
file, `basePath`. Nothing has to be prepared for it, and no call changes that
file, however often the agent goes back to it. An `UPDATE` with it starts
another try from the original, a `SELECT` with it only reads the original:

```json
{"sql": "UPDATE products SET price = price + 5", "restore_from": {"original": true}}
```

#### Undoing all writes

`sqlite_{name}_undo_all`, without arguments, goes back to the original without
writing anything: the caller's scope has no head any more, as before its first
write. It answers `{"current_version": "original", "changed": true}`, where
`changed` is `false` when there was nothing to undo. It makes no snapshot and
deletes none, so the agent can go forward again to a version whose handle it has.

- The original is the file as it is now. Until something is promoted that is the
  state before the first write, in every scope, also after a restart and for
  sessions that began with an earlier version of agents-exe
- After a promote it is what was promoted, whichever session did that. The state
  before the promote is gone, unless a snapshot of it was made: run
  `PRAGMA user_version` before the first write to have one
- In a `global` scope, `undo_all` undoes the writes of every session. In a
  `tool-call` scope the tool isn't there, as every call starts from the original

#### Promoting a snapshot

`sqlite_{name}_promote` gives `basePath` the content of a snapshot, making it the
baseline that new scopes start from:

```json
{"restore_from": {"session_id": "...", "turn_id": "...", "tool_call_index": 0, "toolbox_name": "memory"}}
```

Without `restore_from` it promotes the head of the caller's scope (or
`basePath` itself, when the scope has not written yet). It answers
`{"promoted_from": "...", "promoted_to": "..."}`. Heads already set are not
moved: the promoting scope goes on from its own head, and sessions or turns
that start afterwards read the promoted database. A promoted base outlives a
restart. Read-only and read-write toolboxes have no promote.

**Other programs may have the file open**, in WAL mode or not. The content is
replaced in one SQLite transaction: they see all of it from their next read on, and
a crash in the middle leaves the old or the new content. The file stays the same one,
with its owner, permissions and links.

**Changes that the snapshot doesn't have are never lost.** When something was
written to `basePath` since the snapshot was taken from it, by another program or by
another session's promote, the promote is an error and changes nothing. To have
both, the agent makes its changes again, starting with
`restore_from: {"original": true}`, and promotes that; the error says so. A session
can promote again after its own promote, and also go back to an earlier version of
its own. In a `global` scope that holds for the versions of all sessions.

These are errors too, and leave `basePath` as it was:

- another program is in the middle of a write (or, outside WAL mode, of a read) for
  more than 5 seconds
- the disk is full, the file can't be written, or it was deleted
- `PRAGMA integrity_check` finds a problem in the snapshot. It also runs on
  `basePath` after the promote, and only then is the answer a success. It can't
  check a database that needs a collation or an SQL function which another program
  defines, so such a database can't be promoted
- the snapshot was made by a release that didn't note what `basePath` held
- the page sizes differ and `basePath` is in WAL mode

A `VACUUM` of `basePath` by another program counts as a change; a checkpoint doesn't.
The other program can't write while the promote compares and copies, which takes
longer for a large database.

Promoting `{"original": true}` is an error: that is the database file already.
To undo the writes, use `undo_all`.

#### Listing versions

`sqlite_{name}_versions` lists the stored snapshots, most recent first, so a
handle can be found without having kept the result of the write that made it:

```json
{"all_sessions": false, "limit": 20}
```

- `all_sessions` (boolean, default `false`): list the snapshots of every
  session, not only the calling one
- `limit` (number, default 20): how many to return

It answers `{"versions": [{"versionHandle": {...}, "is_head": true}, ...],
"total": N}`. Pass a `versionHandle` as `restore_from` to the query or promote
tool. The list is read from the snapshot directory, so snapshots written
before a restart are listed too; `is_head` marks the current head of the
caller's sharing scope, which is kept in memory and so is never set right
after a restart. The `timestamp` of a listed handle is the snapshot file's
modification time.

#### Snapshot retention

Every write to a `SqliteVersioned` toolbox copies the whole database into a
new snapshot, and by default none is ever deleted. An optional `retention`
object in the versioning config bounds them:

```json
"Versioning": {
  "tag": "SqliteVersioned",
  "shared": "conversation",
  "basePath": "/path/to/memories.sqlite",
  "retention": {"maxSnapshots": 100, "maxAgeDays": 30}
}
```

- `maxSnapshots` (integer, at least 1): keep at most this many snapshots of
  the toolbox, the most recent ones, counted across all sessions under the
  storage root
- `maxAgeDays` (number, positive): delete snapshots whose file is older than
  this

Both are optional; without `retention` (or with an empty object) every
snapshot is kept. The policy is applied after each write. The snapshot just
written and the current head of every sharing scope are never deleted, so
the count can exceed `maxSnapshots` by the number of live heads. A deleted
snapshot's `versionHandle` no longer resolves, and the base database is never
touched.

**Security:**
- A `SqliteReadOnly` toolbox can't write its database or any other file (see
  [Read-only toolboxes](#read-only-toolboxes)). The model can read everything
  in the database, its path included
- A `SqliteVersioned` toolbox only writes to snapshots; the content of `basePath` changes
  only through the promote tool. A call runs on `basePath` or an earlier
  snapshot as in a read-only toolbox, and on a new snapshot as soon as one of
  its statements does more than read
- An agent that can write can run any SQL, `ATTACH` of another file included

## File Sandbox System

The file sandbox system provides secure, configurable file access control for tools that need to read from or write to the filesystem. It is used by the System Toolbox (for `attach-file`), Developer Toolbox (for `read-file-range`, `write-file-range`, `patch-file`), and Lua Toolbox (for the `fs` module).

### Overview

```
┌─────────────────────────────────────────────────────────────────┐
│                    File Sandbox System                           │
├─────────────────────────────────────────────────────────────────┤
│  ┌─────────────┐  ┌─────────────┐  ┌─────────────┐             │
│  │ SystemToolbox│  │DeveloperToolbox│  │ LuaToolbox │             │
│  │ (attach-file)│  │(read/write/   │  │ (fs.*)     │             │
│  │              │  │ patch-file)   │  │            │             │
│  └──────┬───────┘  └──────┬───────┘  └──────┬───────┘             │
│         │                 │                  │                    │
│         └─────────────────┼──────────────────┘                    │
│                           │                                       │
│                    ┌──────▼──────┐                                │
│                    │ FileSandbox │                                │
│                    │  (validate) │                                │
│                    └──────┬──────┘                                │
│                           │                                       │
│                    ┌──────▼──────┐                                │
│                    │PathPredicate│                                │
│                    │  (access)   │                                │
│                    └─────────────┘                                │
└─────────────────────────────────────────────────────────────────┘
```

### FileSandboxConfig

Each sandboxed toolbox accepts an optional `FileSandbox` configuration, either
inline (below) or as a reference to a [named sandbox](#named-sandboxes):

```haskell
data FileSandboxConfig = FileSandboxConfig
    { fsbPredicate :: PathPredicate     -- Defines allowed file paths
    , fsbMaxFileSize :: Maybe Integer   -- Max file size in bytes (Nothing = no limit)
    , fsbName :: Maybe Text             -- Human-readable name for the sandbox
    }
```

**Default Configuration (Secure by Default):**

```haskell
defaultFileSandboxConfig :: FileSandboxConfig
defaultFileSandboxConfig = FileSandboxConfig
    { fsbPredicate = AlwaysDeny          -- Deny all access by default
    , fsbMaxFileSize = Just (50 * 1024 * 1024)  -- 50MB default limit
    , fsbName = Nothing
    }
```

### Named Sandboxes

A sandbox can be written once, under a name, in the agent's `fileSandboxes`
map, and referenced from any builtin toolbox of that agent with
`{"ref": "<name>"}` in place of the inline definition:

```json
{
  "tag": "OpenAIAgentDescription",
  "contents": {
    "slug": "coder",
    "fileSandboxes": {
      "project": {
        "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./src"},
        "fsbMaxFileSize": 10485760
      },
      "scratch": {
        "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "/tmp/scratch"}
      }
    },
    "builtinToolboxes": [
      {"tag": "DeveloperToolbox", "contents": {
        "Name": "dev", "Description": "Development tools",
        "Capabilities": ["read-file-range", "patch-file"],
        "FileSandbox": {"ref": "project"}}},
      {"tag": "LuaToolbox", "contents": {
        "Name": "lua", "Description": "Lua orchestration",
        "MaxMemoryMB": 256, "MaxExecutionTimeSeconds": 300,
        "AllowedTools": [], "AllowedHosts": [],
        "FileSandbox": {"ref": "project"}}},
      {"tag": "SystemToolbox", "contents": {
        "Name": "system", "Description": "System context",
        "Capabilities": ["attach-file"],
        "FileSandbox": {"ref": "scratch"}}}
    ]
  }
}
```

The value of `FileSandbox` is therefore one of two things:

| Form | JSON | Meaning |
|------|------|---------|
| Inline | `{"fsbPredicate": ..., "fsbMaxFileSize": ..., "fsbName": ...}` | The sandbox itself, as before. Existing agent files need no change. |
| Reference | `{"ref": "project"}` | The sandbox declared as `project` in this agent's `fileSandboxes`. |

Rules:

- **Resolution happens when the agent's toolboxes are loaded.** Each reference
  is replaced by the named definition, and the toolbox then behaves exactly as
  if the definition had been written inline.
- **An undeclared name is an error**, not an empty sandbox: the agent fails to
  load with a message naming the toolbox and the missing sandbox, and
  `validate-agent` reports it too.
- **`ref` stands alone.** An object carrying both `ref` and inline fields is
  refused, so that a sandbox is never silently widened or narrowed at the
  place it is used.
- **The name is the default `fsbName`.** A referenced sandbox that sets no
  `fsbName` is named after its key in `fileSandboxes`.
- **Each toolbox gets its own sandbox instance** built from the shared
  definition: the rules are shared, nothing else is.
- `fileSandboxes` is optional; an agent without it loads as before.

**What this does and does not do.** Naming a sandbox changes where the rules
are written, not what is enforced. The enforcement is the one described in
this section: a path predicate and a size limit checked by the builtin tools
that take a `FileSandbox` (`attach-file` and `list-directory` in the System
Toolbox, the file capabilities of the Developer Toolbox, the Lua `fs` module).
It is not an operating-system sandbox: bash tools, MCP servers,
`execute-command` and `build-command` run as ordinary processes and are not
confined by it.

**Scope.** `fileSandboxes` belongs to one agent file; a name declared in one
agent is not visible from another, including its sub-agents. To share one
definition across several agent files, use an [agent template](agent-templates.md)
library: define the sandbox once there and either pass it inline to each
toolbox or put it in the `fileSandboxes` of each agent.

### PathPredicate DSL

The `PathPredicate` DSL provides a rich, composable language for defining file access permissions:

```haskell
data PathPredicate
    = FileExactly FilePath              -- Exact file match
    | DirectoryExactly FilePath         -- Exact directory match (contents not included)
    | DirectoryRecursive FilePath       -- Directory and all subdirectories
    | DirectoryShallow FilePath         -- Directory contents only (not subdirectories)
    | FilePattern String                -- Glob pattern on filename (*, ? wildcards)
    | FileExtension [String]            -- File extension whitelist (no leading dot)
    | FileSizeLessThan Integer          -- Maximum file size in bytes
    | ChildOf FilePath                  -- Path within a parent directory
    | And PathPredicate PathPredicate   -- Logical AND
    | Or PathPredicate PathPredicate    -- Logical OR
    | Not PathPredicate                 -- Logical NOT
    | Any [PathPredicate]               -- OR of all predicates
    | All [PathPredicate]               -- AND of all predicates
    | AlwaysAllow                       -- Allow all (use sparingly)
    | AlwaysDeny                        -- Deny all (secure default)
```

### Predicate Examples

**Allow specific files and directories:**

```json
{
  "fsbPredicate": {
    "tag": "Any",
    "contents": [
      {"tag": "DirectoryRecursive", "contents": "./src"},
      {"tag": "FileExactly", "contents": "./package.yaml"},
      {"tag": "FileExactly", "contents": "./README.md"}
    ]
  }
}
```

**Allow only Haskell source files under 1MB:**

```json
{
  "fsbPredicate": {
    "tag": "And",
    "contents": [
      {"tag": "DirectoryRecursive", "contents": "./src"},
      {"tag": "FileExtension", "contents": ["hs", "lhs"]},
      {"tag": "FileSizeLessThan", "contents": 1048576}
    ]
  }
}
```

**Allow any file in project except build artifacts:**

```json
{
  "fsbPredicate": {
    "tag": "And",
    "contents": [
      {"tag": "DirectoryRecursive", "contents": "./my-project"},
      {"tag": "Not", "contents": {"tag": "DirectoryRecursive", "contents": "./my-project/dist"}}
    ]
  }
}
```

**Glob pattern matching:**

```json
{
  "fsbPredicate": {
    "tag": "Any",
    "contents": [
      {"tag": "FilePattern", "contents": "*.md"},
      {"tag": "FilePattern", "contents": "test-*.json"}
    ]
  }
}
```

### Path Handling

All paths are canonicalized before validation:

1. **Symlinks are resolved** - The predicate is applied to the canonical path
2. **Relative paths are resolved** - Relative paths in predicates are resolved relative to the current working directory
3. **Path normalization** - `..` and `.` components are resolved, duplicate slashes removed

**Important:** The predicate applies to the canonical path, not the symlink path. This prevents symlink traversal attacks where a symlink inside an allowed directory points outside the sandbox.

### Security Features

| Feature | Description |
|---------|-------------|
| **Default Deny** | All access is denied unless explicitly allowed (`AlwaysDeny` is default) |
| **Immutable** | Sandboxes cannot be modified after creation |
| **Canonicalization** | All paths are canonicalized before validation (resolves symlinks, `..`, etc.) |
| **Size Limits** | Optional file size limits prevent resource exhaustion |
| **Composable** | Predicates can be combined with logical operators for complex rules |

## System Toolbox (Builtin)

The System Toolbox provides agents with contextual information about the running system through a configurable set of capabilities.

The `get-tool-call-status`, `list-running-tool-calls`, `cancel-tool-call` and
`send-to-tool-call` capabilities only do something for agents that run tool calls in the
background; see [async-tool-calls.md](async-tool-calls.md).

### Capabilities

| Capability | Description |
|------------|-------------|
| `date` | Current UTC and local time, the weekday and the time zone |
| `operating-system` | OS name, version, kernel, architecture |
| `env-vars` | Environment variables, all or those `EnvVarFilter` lets through (the result then has a `note` that others may be set) |
| `running-user` | Username, UID, GID, home, shell |
| `hostname` | Machine hostname |
| `working-directory` | Current working directory |
| `process-info` | Process ID, parent PID, process name |
| `uptime` | System uptime |
| `attach-file` | Attach a file to the conversation |
| `show-file` | Present a file to the user (its own tool, `show_file`); see [Show-File](#show-file-capability) |
| `list-directory` | List directory contents with metadata |
| `execute-command` | Execute shell commands with optional filter approval |
| `get-tool-call-status` | Status, progress and result of one of the agent's own tool calls |
| `list-running-tool-calls` | Tool calls still running in the background |
| `cancel-tool-call` | Stop a running background tool call |
| `send-to-tool-call` | Send a message to the sub-agent a running `prompt_agent_<slug>` call started |
| `list-sessions` | List accessible sessions (requires session introspection config) |
| `search-sessions` | Full-text search across sessions (requires session introspection config) |
| `read-session` | Read session content (requires session introspection config) |
| `get-session-stats` | Get session statistics (requires session introspection config) |

### Configuration

```json
{
  "builtinToolboxes": [
    {
      "tag": "SystemToolbox",
      "contents": {
        "Name": "system",
        "Description": "System context and information",
        "Capabilities": ["date", "operating-system", "running-user", "hostname", "attach-file", "list-directory", "execute-command"],
        "EnvVarFilter": null,
        "FileSandbox": {
          "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./project"},
          "fsbMaxFileSize": 52428800,
          "fsbName": "system-sandbox"
        },
        "CommandFilter": "/path/to/approval-script.sh"
      }
    }
  ]
}
```

### Attach-File Capability

The `attach-file` capability allows the agent to attach files to the conversation for multi-modal LLM interactions:

```haskell
-- Tool accepts:
{
  "capability": "attach-file",
  "filepath": "/path/to/image.png"
}

-- Returns:
-- MediaAttachment with base64-encoded content
```

**Supported file types:**
- **Images**: PNG, JPEG, GIF, WEBP, SVG
- **Audio**: MP3, WAV, OGG, AAC, FLAC
- **Video**: MP4, WEBM, MOV, AVI
- **Documents**: PDF, JSON, XML, ZIP
- **Text**: `.txt`, `.md`, `.csv`

The type is that of the file's extension. Any other file is refused (`files of
this type cannot be attached`), and the tool's description says so to the model.
A path may be relative to the working directory.

**Limits:**
- Maximum file size: 50MB

**Sandbox Behavior:**
When `attach-file` is enabled, a file sandbox must be configured to specify which files can be attached. If no sandbox is configured, the capability will deny all file access.

### Show-File Capability

The `show-file` capability gives the agent a tool of its own,
`system_<Name>_show_file(path, caption?)`, to present a file to the user in
its turn: a plot, a CSV, a page it wrote, a generated config. The web UI of
`agents-server` renders it in the agent's turn with the viewer of the sandbox
file browser (images and SVG as images, CSV and TSV as a table, text and code
as text, HTML in a sandboxed iframe) and a Download button. It is off unless
listed. A toolbox with only `show-file` has no `system_info` tool.

```json
{
  "tag": "SystemToolbox",
  "contents": {
    "Name": "ui",
    "Description": "Show files to the user",
    "Capabilities": ["show-file"],
    "FileSandbox": {"fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./out"}}
  }
}
```

In an agent template (tramaj):

```
$a.system-toolbox({name: "ui", capabilities: ["show-file"], sandbox: $a.sandbox({allow: [$a.dir("./out")]})})
```

**Where the file is read.** In a session with a session sandbox, inside the
sandbox (a relative path from its `workdir`), as the bash tool sees it, capped
by `agents-server --session-sandbox-file-max-mb` (20 MiB by default). Otherwise
on the host, within the toolbox's `FileSandbox` (read permission; deny-all when
none is configured), up to 20 MiB. A missing file, a refused path or a file
over the cap is an error result.

**What the model gets.** Not the bytes: the file is stored in the session for
the user, and the model is told one line, e.g. `[shown to the user: plot.png
(34 KB, image/png), caption: Weekly totals]`. With `"ShowFileToModel": true`
(tramaj: `showFileToModel: true`) a raster image (PNG, JPEG, GIF, WebP) is also
sent to the model as an image; an SVG, text or anything else never is.

**In the session.** The tool result is a `mixed` response with one part of type
`presented`: `{"type": "presented", "mimeType", "base64Data", "filename",
"path", "size", "caption"?, "toModel"?}`.

### List-Directory Capability

The `list-directory` capability lists directory contents, one compact line per
entry, capped:

```json
// Input:
{
  "capability": "list-directory",
  "path": "./src",
  "recursive": true,
  "include_hidden": false,
  "name_patterns": ["*.hs"]
}

// Output:
{
  "path": "./src",
  "recursive": true,
  "entryCount": 2,
  "shown": 2,
  "truncated": false,
  "listing": "./src/Main.hs\t2310\n./src/Utils/Text.hs\t845"
}
```

All parameters are optional. `path` defaults to `.` (the working directory).
`name_patterns` is a list of glob patterns matched against each entry's file
name, not its path (`["*.md"]`, `["*Test*"]`); a single string is taken as a
one-pattern list. With `recursive: true` the listing still descends into
directories whose names do not match, so `name_patterns` finds files by name
in a whole tree. `recursive`, `include_hidden` and `details` also accept
`"true"` and `"false"`. Entries are sorted by path.

**Output.** `listing` has one line per entry: a directory is its path with a
trailing `/`, a file its path, a tab and its size in bytes (a symlink or a
special file: a tab and `symlink` / `other`). With `details: true` the result
carries `entries` instead, one object per entry
(`{"path", "type", "size", "modifiedTime", "permissions"}`), about four times
larger.

**Cap.** A listing returns at most `max_entries` entries (default 200, at most
1000; a numeric string is accepted), and at most 24 KB of rendered entries
whatever `max_entries` says, so it stays under the 32 KB a tool result is cut
to in an LLM request (`toolResultMaxBytes`). `entryCount` is the number of
entries that matched, `shown` the number returned. When some were left out,
`truncated` is `true` and `hint` says how to narrow the call, naming the
subdirectories that hold the most entries, e.g.
`Most entries are under: dist-newstyle/ (52341), src/ (812).` A recursive
listing of a checkout used to return every entry of `dist-newstyle/` or
`node_modules/` as a 170-byte object each.

The developer toolbox's `list-directory` and `traverse-directory` take the same
`max_entries` and `details` and return the same shape; `traverse-directory` is
`list-directory` with `recursive: true` (it takes no `name_patterns`).

**Symlinks.** A listing follows a symbolic link the way the system does (a
relative target is relative to the link's own directory) and shows the entry,
and with `recursive: true` what is under a linked directory, at the link's
path, with the target's type and size. A link is listed as `symlink` and not
followed when it is broken, or when it points to a directory the listing is
already inside of (a link to `.`, `..` or the listed root), so a recursive
listing never loops. Both toolboxes' `list-directory` behave the same way.
**Ignored paths (developer toolbox).** A recursive developer-toolbox
`list-directory`, a `traverse-directory` and a `search-files` on a directory
leave out build and vendor trees by default, without walking them:

- in a git work tree, what `.gitignore` ignores (with `.git/info/exclude` and
  the global excludes file), as `git ls-files --others --ignored
  --exclude-standard --directory` reports it, so an ignored directory is one
  path;
- outside one, or where `git` is missing or refuses the directory, the
  directories named `dist-newstyle`, `.stack-work`, `node_modules`, `target`,
  `_build` and `__pycache__`.

The commands run where the files are: on the host, or inside the session's
instance. When something was left out, the result carries `ignored`:

```json
"ignored": {
  "count": 2,
  "by": ".gitignore",
  "paths": ["dist-newstyle/", "agents-logfile"],
  "note": "Not listed or searched, with everything under them: .gitignore ignores them. include_ignored=true includes them, or give one of them as 'path'."
}
```

`paths` holds the first ten. `include_ignored: true` lists or searches them as
before. Naming an ignored directory as `path` lists or searches it: the rules
apply beneath the given path, never to it. A one-level listing, which shows
`dist-newstyle/` as one line, and the system toolbox's `list-directory` are
unchanged.

### Execute-Command Capability

The `execute-command` capability allows the agent to execute arbitrary shell commands with an optional approval filter:

```json
// Input:
{
  "capability": "execute-command",
  "command": "ls -la"
}
```

The result is a text:

```
Command: ls -la
Exit code: 0

--- stdout ---
...

--- stderr ---

```

The command runs in the working directory with `sh -c`, and has nothing to read
on its standard input.

**Time limit.** A command may run for 30 seconds, or for as long as the call asks
for with `timeout_seconds`, up to 300:

```json
{"capability": "execute-command", "command": "make test", "timeout_seconds": 240}
```

Two settings of the toolbox change these numbers, and the texts the model reads
follow them:

```json
"CommandTimeoutSeconds": 60,
"MaxCommandTimeoutSeconds": 900
```

| Set | Without `timeout_seconds` | The most a call can ask for |
|---|---|---|
| nothing | 30 | 300 |
| `CommandTimeoutSeconds` only | that | 300, or that when it is more |
| `MaxCommandTimeoutSeconds` only | 30, or that when it is less | that |
| both | `CommandTimeoutSeconds` | `MaxCommandTimeoutSeconds` |

`"MaxCommandTimeoutSeconds": 30` keeps every command to 30 seconds. Both go from 1
to 86400 (a day), and an agent whose default is more than its maximum does not
load.

- **Asking for too much** (or for 0, or with a string) is an error that names the
  most there is. The command and the filter are not run.
- **At the limit** the command is stopped, together with the processes it started,
  and the call is an error that names the limit, says how to ask for more, and has
  what the command had printed by then. What it did until then is not undone. A
  cancelled call stops them the same way. A process that left the command's process
  group and whose parent has ended (a daemon) is not found and goes on.
- **A longer command** can run in the background with its output in a file,
  `./build.sh > build.log 2>&1 &`, which later calls wait for with
  `sleep 25; tail build.log`; it goes on after the call that started it. Without the
  redirection the call waits for the background command too, up to the limit.
- **From a Lua script** a command never outlasts the script: a `timeout_seconds` for
  which the script has no time left is refused, and a command without one is
  stopped just before the script's `MaxExecutionTimeSeconds`. Both answers say so.
- An agent's `asyncCallTimeoutSeconds` and a `timeout` decorator hold for these calls
  as for any other, whatever the call asks for. Their message says which one it was.

**Command Filter:**
When `CommandFilter` is configured, every command is first passed to the filter on stdin. The filter must output a JSON acceptance object:

```json
// Allowed:
{"acceptance": "allowed", "note": "Safe command"}

// Refused:
{"acceptance": "refused", "note": "Command contains dangerous operations"}
```

Any non-JSON output, missing fields, or non-zero exit code rejects the command.

The filter gets the command alone, not its `timeout_seconds`. Its own time does not
count towards the limit.

### Session Introspection Capabilities

The System Toolbox supports session introspection capabilities that allow agents to query, search, and read other sessions from the session store. This enables cross-session analysis and context sharing.

#### Session Introspection Scope

Access control is managed through `SessionIntrospectionScope`:

| Scope | Description |
|-------|-------------|
| `parents-only` | The sessions this one comes from (its ancestors) |
| `children-only` | The sessions that come from this one (its descendants) |
| `subtree` | Parents + current + children (default) |
| `all` | Every session in the store (requires explicit opt-in) |

"This one" is the session whose call it is. It is never an argument: a model
can't ask on behalf of another session.

**What a session comes from.** Both of these count:

- the session it was **forked** from
- the session that **called it as a helper** (`prompt_agent_...`, in any mode,
  `spawn-session`), or that was given as its `parent` over HTTP. So with
  `subtree`, a helper that has `read-session` can read the conversation of its
  caller, and the caller that of its helpers. Give a helper `children-only`, or
  none of these capabilities, when it shouldn't.

Parents and children are followed at any distance: the parents of the parents,
and the helpers of a fork of a helper, up to 1000 steps. Two forks of the same
session are not related. The archives that a tail call or a compaction leaves
behind are children of their session. Sub-sessions of `agents-exe run` from
before this was recorded have no caller in their files, and are not found.

**Where no session is known**, for instance in `agents-exe tool-call`, the
scopes other than `all` are an error, as there is nothing to be a parent or a
child of.

**Owners.** On a server with `--auth-tokens`, `parents-only`, `children-only`
and `subtree` only give sessions of the same owner, whatever the links say. A
sub-session belongs to the owner of the session at the top, as over HTTP.

> **`all` is not limited to an owner.** An agent with this scope lists,
> searches and reads the sessions of every owner of the server, for whoever
> may write to one of its sessions. Of another owner's session, it doesn't
> get the tools' answers. Don't give this scope to an agent of a server whose
> owners shouldn't see each other's sessions.

Who may write to a session can have its agent use these capabilities. That
includes the holder of a [session token](agents-server.md): with an agent that
has the default scope, they can reach the parents and children of that session.

#### Configuration with Session Introspection

```json
{
  "tag": "SystemToolbox",
  "contents": {
    "Name": "system",
    "Description": "System information and session memory",
    "Capabilities": [
      "date",
      "hostname",
      "list-sessions",
      "search-sessions",
      "read-session",
      "get-session-stats"
    ],
    "SessionIntrospectionScope": "subtree",
    "SessionIntrospectionMaxResults": 50,
    "SessionIntrospectionIncludeToolOutputs": false
  }
}
```

#### list-sessions

Lists accessible sessions based on the configured scope.

**Input:**
```json
{
  "capability": "list-sessions"
}
```

**Output:**
```json
{
  "sessions": [
    {
      "sessionId": "uuid",
      "conversationId": "uuid",
      "modificationTime": "2024-01-15T10:30:00Z",
      "turnCount": 15,
      "isCurrent": false,
      "isParent": false,
      "isChild": true,
      "isLocked": false,
      "status": "idle"
    }
  ],
  "totalAccessible": 42,
  "scope": "subtree"
}
```

`isCurrent`, `isParent` and `isChild` say what the session is to the one that
asks, at any distance. At most `SessionIntrospectionMaxResults` sessions are
listed; `totalAccessible` counts all of them.

#### search-sessions

Finds the accessible sessions that have at least one of the words of the query in
what the user or the model wrote, in upper or lower case. The sessions with the
most of the words come first, and of those with equally many the most recently
used. `preview` is the passage that has the most of them, at most 300 characters.
System prompts and tool results are not searched, and the session that asks is
left out.

**Input:**
```json
{
  "capability": "search-sessions",
  "query": "error handling pattern"
}
```

**Output:**
```json
{
  "query": "error handling pattern",
  "results": [
    {
      "sessionId": "uuid",
      "conversationId": "uuid",
      "turnCount": 15,
      "preview": "...the passage with the most of the words...",
      "matchType": "content"
    }
  ],
  "totalMatches": 5,
  "scope": "subtree"
}
```

#### read-session

Reads session content with optional slicing and filtering.

**Input:**
```json
{
  "capability": "read-session",
  "session_id": "target-session-uuid",
  "take_n": 10,
  "include_thinking": false,
  "include_tool_responses": true
}
```

**Parameters:**
- `session_id` (string, required): Session UUID to read
- `take_n` (number, optional): Take last N turns (alternative to offset/limit)
- `drop_n` (number, optional): Drop first N turns
- `offset` (number, optional): How many turns to skip from the start
- `limit` (number, optional): Max turns to return
- `include_thinking` (boolean, optional): Include LLM thinking/reasoning (default: false)
- `include_tool_responses` (boolean, optional): Show what the tools answered in each turn, the first 500 characters of each answer (default: false). With `"SessionIntrospectionIncludeToolOutputs": false` in the agent file, it only names the tools

**Output:**
```json
{
  "sessionId": "target-session-uuid",
  "conversationId": "uuid",
  "totalTurns": 25,
  "returnedTurns": 10,
  "content": "Turn 16: [User] ...\n\nTurn 17: [LLM] ...",
  "format": "condensed-text",
  "scope": "subtree",
  "access": "granted"
}
```

A turn keeps its number in the session, whatever part of it is read: after
"Turn 20", `"offset": 20` goes on with the next one.

An id that isn't one, that no session has, or whose session is out of scope is
an error of the tool. Out of scope and unknown give the same answer.

#### get-session-stats

Returns aggregate statistics about accessible sessions.

**Input:**
```json
{
  "capability": "get-session-stats"
}
```

**Output:**
```json
{
  "totalSessions": 42,
  "totalTurnsAcrossAllSessions": 850,
  "scope": "subtree"
}
```

### Configuration Fields

| Field | Type | Description |
|-------|------|-------------|
| `Name` | string | Unique name for this toolbox instance |
| `Description` | string | Human-readable description |
| `Capabilities` | [string] | List of enabled capabilities |
| `EnvVarFilter` | string? | Optional substring filter for env vars |
| `SessionIntrospectionScope` | string? | Scope of accessible sessions (default: "subtree") |
| `SessionIntrospectionMaxResults` | number? | Max sessions to return (default: 50) |
| `SessionIntrospectionIncludeToolOutputs` | boolean? | Whether `read-session` gives what the tools answered when the model asks for it with `include_tool_responses` (default: true); with `false`, only the tools' names |
| `FileSandbox` | object? | File sandbox for attach-file/show-file/list-directory capabilities (default: deny all); inline or `{"ref": name}` |
| `CommandFilter` | string? | Optional command approval filter for execute-command |
| `CommandTimeoutSeconds` | number? | For execute-command: how long a command may run when the call does not say (default: 30) |
| `MaxCommandTimeoutSeconds` | number? | For execute-command: the most a call can ask for with `timeout_seconds` (default: 300) |
| `ShowFileToModel` | boolean? | For show-file: also send a presented raster image to the model (default: false, the model gets one line) |

### Security Considerations

- **Capability-based access**: Only enabled capabilities are exposed
- **Session scope enforcement**: `SessionIntrospectionScope`, relative to the session that asks; scopes other than `all` stay within one owner
- **ScopeAll requires explicit opt-in**: Must be explicitly configured, never default. It crosses owners on a server
- **Env var filtering**: Use `EnvVarFilter` to limit variable exposure
- **Read-only**: System tools gather information but cannot modify the system
- **Command filtering**: Use `CommandFilter` to control command execution
- **Linux-focused**: Initial implementation targets Linux systems

### LLM Tool Interface

The system toolbox exposes a single tool named `system_{name}_system_info` with:

- **Description**: the toolbox's `Description`, then what a model needs to know about the enabled capabilities and can't see in their results
- **Parameter**: `capability` (one of the enabled ones) - What to get or do
- **Additional parameters**: Vary by capability (see individual capability documentation)
- **Returns**: JSON object with the requested information

Example tool call:
```json
{
  "capability": "date"
}
```

Example response:
```json
{
  "capability": "date",
  "data": {
    "utc": "2024-01-15T10:30:00.123456Z",
    "local": "2024-01-15T11:30:00.123456",
    "weekday": "Monday",
    "timezone": "CET",
    "timezoneOffset": "+0100"
  },
  "executionTime": 0.001
}
```

## Developer Toolbox

The Developer Toolbox provides utilities for writing and validating agents and tools, with advanced file editing capabilities including multi-turn edit sessions.

### Capabilities

| Capability | Description |
|------------|-------------|
| `show-spec` | Displays specification documentation |
| `validate-agent` | Validates an agent JSON configuration file |
| `create-agent` | Creates a new agent configuration |
| `create-tool` | Creates a new tool script |
| `show-spec` | Displays specification documentation |
| `read-file-range` | Reads specific line ranges from a file (supports session reads and metadata-only) |
| `write-file-range` | Replaces line ranges with multi-turn session support |
| `patch-file` | Applies a unified diff patch to a file with rich error context |
| `search-files` | Finds the lines matching a pattern in a file or directory tree, with their line numbers (capped) |
| `list-directory` | Lists a directory (optionally recursive, filtered by file-name globs), one compact line per entry sorted by path, capped at `max_entries` (default 200); `details: true` for full metadata. See List-Directory Capability |
| `traverse-directory` | Lists a directory tree, capped like `list-directory`; prefer `list-directory` with `recursive` and `name_patterns`, or `search-files` |

### Configuration

```json
{
  "builtinToolboxes": [
    {
      "tag": "DeveloperToolbox",
      "contents": {
        "Name": "dev",
        "Description": "Development utilities",
        "Capabilities": ["show-spec", "validate-agent", "create-agent", "create-tool", "read-file-range", "write-file-range", "patch-file"],
        "WholeReadMaxLines": 400,
        "WholeReadMaxBytes": 32768,
        "FileSandbox": {
          "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./src"},
          "fsbMaxFileSize": null,
          "fsbName": "developer-sandbox"
        }
      }
    }
  ]
}
```

`WholeReadMaxLines` and `WholeReadMaxBytes` are optional: they cap a whole-file `read-file-range` (see below). They default to 400 lines and 32768 bytes; `0` turns a limit off.

### File Sandbox for Developer Tools

The `read-file-range`, `write-file-range`, `patch-file`, `search-files`, `list-directory` and `traverse-directory` capabilities require a file sandbox to be configured. These capabilities read or change the filesystem and need explicit permission to access it: without a `FileSandbox`, they refuse every path (the default sandbox denies all), and the refusal says the toolbox has no file access configured. Before 0.2.0.0 a toolbox whose only file capabilities were `list-directory` / `traverse-directory` listed any directory on the host without one; such a toolbox now needs a `FileSandbox` (e.g. `{"fsbPredicate": {"tag": "DirectoryRecursive", "contents": "."}}`) to keep listing.

**Example: Allow editing source files only:**

```json
{
  "FileSandbox": {
    "fsbPredicate": {
      "tag": "Any",
      "contents": [
        {"tag": "DirectoryRecursive", "contents": "./src"},
        {"tag": "DirectoryRecursive", "contents": "./test"},
        {"tag": "FileExactly", "contents": "./package.yaml"}
      ]
    },
    "fsbMaxFileSize": 10485760
  }
}
```

**Security Note:** The write capabilities (`write-file-range`, `patch-file`) validate write access against the sandbox. For new files, the parent directory must be within the sandbox. For existing files, the file itself must be within the sandbox.

### Tool Interface

The developer toolbox exposes a single tool named `developer_{name}` (e.g. `developer_fs` for `"Name": "fs"`). A name that is already `developer` or starts with `developer_` is used as is, so the tool name never repeats `developer`. Before 0.2.0.0 the tool was named `developer_{name}_developer_tools`. Pick a short name that says what the toolbox is for, such as `fs`, rather than `developer`. The tool takes:

- **Parameter**: `capability` (string) - Which operation to perform
- **Additional parameters** vary by capability

The schema is built from the enabled capabilities only: a parameter is declared only when an enabled capability uses it, and no description (of a parameter or of the tool) names a capability that is not enabled, so a model is never invited to call one. A call to a known capability that is not enabled answers `CapabilityNotEnabledError` before its arguments are looked at; an unknown capability name answers a `ValidationError` listing the enabled ones.


#### show-spec

```json
{
  "capability": "show-spec",
  "spec_name": "bash-tools"
}
```

**Specs:** `bash-tools`

**Response:** Returns the embedded specification documentation as text.

#### read-file-range

Reads specific line ranges from a file and returns them with line numbers. Supports reading from staged sessions and metadata-only queries.

**Parameters:**
```json
{
  "capability": "read-file-range",
  "path": "/path/to/file",
  "ranges": "1-10,20-30",
  "session_id": "sess-abc",
  "metadata_only": false
}
```

| Parameter | Type | Required | Description |
|-----------|------|----------|-------------|
| `path` | string | Yes | Path to the file to read |
| `ranges` | string | No | Line ranges (e.g., `"1-10"`, `"5"`, `"head"`, `"tail"`, `"1-5,20-30"`). Omit (or `"whole"`) to read the entire file, up to the whole-file cap. |
| `session_id` | string | No | Read from an in-progress write-file-range session's staged buffer |
| `metadata_only` | boolean | No | Return only metadata (path, line counts, snapshot ref) without content |

**Range Formats:**
- Single line: `"5"` - Reads line 5
- Line range: `"1-10"` - Reads lines 1 through 10
- Multiple ranges: `"1-5,20-30"` - Reads lines 1-5 and 20-30
- Head: `"head"` - Reads from beginning (no-op for read)
- Tail: `"tail"` - Reads to end (no-op for read)

**Returns (full content):**
```json
{
  "path": "/path/to/file",
  "content": "1\tdef hello():\n2\t    print('Hello, World!')\n3\t    return True\n",
  "linesRead": 3,
  "totalLineCount": 50,
  "totalFileSize": 1234,
  "rangesParsed": ["1-3"],
  "snapshotRef": "a1b2c3d4..."
}
```

**Returns (metadata_only: true):**
```json
{
  "path": "/path/to/file",
  "content": "",
  "linesRead": 0,
  "totalLineCount": 50,
  "totalFileSize": 1234,
  "rangesParsed": [],
  "snapshotRef": "a1b2c3d4...",
  "metadataOnly": true
}
```

The content includes line numbers prepended with a tab separator in the format `{line_num}\t{line_content}`.

**Whole-file cap:**
When `ranges` is omitted, empty or `"whole"`, the read returns at most the toolbox's `WholeReadMaxLines` (default 400) lines and `WholeReadMaxBytes` (default 32768) bytes of content, counting each line's UTF-8 bytes plus its newline. A file past the cap comes back with its first lines, `"truncated": true` and a `hint` naming the range to read next:

```json
{
  "path": "./src/Big.hs",
  "linesRead": 400,
  "totalLineCount": 2134,
  "rangesParsed": ["whole"],
  "truncated": true,
  "hint": "file has 2134 lines; showing lines 1-400 (whole-file reads are capped at 400 lines / 32768 bytes). Pass ranges='401-800' to read more, or a narrower range around what you need; explicit ranges are not capped."
}
```

Explicit ranges (`"401-800"`, `"1-2134"`) are never capped, so a model pages through a large file with them. `metadata_only` reads are not affected. The `ranges` parameter's schema text states the cap in effect for the toolbox. `truncated` is `false` and `hint` is `null` on every other read.

**Reading from Staged Sessions:**
When `session_id` is provided, the read is served from the session's in-memory buffer rather than disk. This allows inspecting pending edits before committing:

```json
{
  "capability": "read-file-range",
  "path": "./src/File.hs",
  "session_id": "sess-abc"
}
```

#### search-files

Finds the lines that match a pattern in one file, or in every file under a directory, so the model can locate a symbol and then read or edit a range around it instead of paging through a capped whole-file read.

**Parameters:**
```json
{
  "capability": "search-files",
  "path": "/path/to/file-or-directory",
  "pattern": "hasCapability",
  "regex": false,
  "ignore_case": false,
  "max_results": 50,
  "name_patterns": ["*.hs"],
  "include_ignored": false
}
```

| Parameter | Type | Required | Description |
|-----------|------|----------|-------------|
| `path` | string | No | File or directory to search (default: `.`, every file under the working directory) |
| `pattern` | string | Yes | Text to look for, as a literal substring |
| `regex` | bool | No | Treat `pattern` as a POSIX extended regex (default: false) |
| `ignore_case` | bool | No | Match regardless of case (default: false) |
| `max_results` | number | No | Matches returned at most (default: 50, clamped to 1..200) |
| `name_patterns` | array | No | For a directory: glob patterns matched against file names, not paths (`["*.hs"]`); a single string counts as one pattern |
| `include_ignored` | bool | No | For a directory: also search what `.gitignore` ignores (outside a git work tree: `dist-newstyle`, `node_modules`, `target`, ...); default false |

**Response:**
```json
{
  "path": "/path/to/src",
  "pattern": "hasCapability",
  "matches": "/path/to/src/A.hs:2\tfoo = hasCapability x\n",
  "matchCount": 1,
  "totalMatches": 1,
  "filesSearched": 12,
  "filesWithMatches": 1,
  "filesSkipped": 0,
  "truncated": false,
  "hint": null
}
```

Each match is one line: `N<TAB>text` for a file search (the same format as `read-file-range`), `path:N<TAB>text` for a directory search. Lines longer than 240 characters are cut. The matches are capped at `max_results` and 16 KB; past the cap `truncated` is true and `hint` says how to narrow the search. When nothing matches, `hint` says what was searched.

The path and every file read are checked against the toolbox's file sandbox. A directory search skips hidden entries, binary files (a NUL byte in the first 8 KB), files over 16 MB and files the sandbox refuses (counted in `filesSkipped`), and reads at most 5000 files, in path order: past that, `truncated` is true and `hint` says how many files were not read and how to narrow the search. Unless `include_ignored` is true, it also leaves out what `.gitignore` ignores (outside a git work tree, the default build/vendor directories) and reports it in `ignored`: see "Ignored paths" under the List-Directory Capability.

When `search-files` is enabled, the hint of a capped whole-file `read-file-range` also points to it.

#### write-file-range

Replaces specific lines in a file with new content. Supports **multi-turn edit sessions** for complex multi-step edits.

**Parameters:**
```json
{
  "capability": "write-file-range",
  "path": "/path/to/file",
  "ranges": "1-2,5-6",
  "contentBlocks": ["new content for lines 1-2", "new content for lines 5-6"],
  "session_id": "sess-abc",
  "expected_snapshot_ref": "a1b2c3d4...",
  "commit": true
}
```

| Parameter | Type | Required | Description |
|-----------|------|----------|-------------|
| `path` | string | Yes | Path to the file to modify |
| `ranges` | string | Yes | Range specs: `N` replace line N, `N-M` replace lines N-M, `N+` insert after line N, `head` prepend, `tail` append, `whole` overwrite file |
| `contentBlocks` | array[string] | Yes | Array of content blocks, one per range. Use empty strings to delete lines. A bare string, a non-string element, or a missing `contentBlocks` (outside a session continuation) is refused rather than blanking the range. |
| `session_id` | string | No | Continue an existing edit session |
| `expected_snapshot_ref` | string | No | Optimistic locking: only proceed if file matches this snapshot |
| `commit` | boolean | No | If true, write to disk and close session. If false, stage changes. |

**Range Formats:**
- `N` - **Replace** line N (e.g., `5` replaces line 5)
- `N-M` - **Replace** lines N through M (e.g., `1-10` replaces lines 1-10)
- `N+` - **Insert after** line N (e.g., `54+` inserts after line 54)
- `head` - Prepend content before line 1 (use this to create new files)
- `tail` - Append content after the last line
- `whole` - Replace the entire file

> **Warning:** `N` and `N+` are not interchangeable. Use `54+` to insert after line 54; using `54` will replace line 54.

**Multi-Turn Edit Sessions:**

For complex edits, use sessions to stage changes across multiple turns before committing:

```
Turn 1 (start session):
  {
    "capability": "write-file-range",
    "path": "./src/File.hs",
    "ranges": "10-20",
    "contentBlocks": ["new code..."],
    "commit": false
  }
  -> returns sessionId: "sess-abc", sessionStatus: "staged"

Turn 2 (continue, still using ORIGINAL line numbers):
  {
    "capability": "write-file-range",
    "path": "./src/File.hs",
    "session_id": "sess-abc",
    "ranges": "100-110",
    "contentBlocks": ["more code..."],
    "commit": false
  }
  -> sessionStatus: "staged"

Turn N (commit to disk):
  {
    "capability": "write-file-range",
    "path": "./src/File.hs",
    "session_id": "sess-abc",
    "ranges": "200-210",
    "contentBlocks": ["final code..."],
    "commit": true
  }
  -> writes to disk, sessionStatus: "committed"
```

**Session Rules:**
- Sessions expire after 1 hour of inactivity
- Edits within a session must not overlap (in original coordinates)
- `whole` range not supported while session is open
- Commit fails if file changed on disk since session started
- Reusing a `session_id` after commit returns an "already committed" error

**Optimistic Locking:**
Use `expected_snapshot_ref` to prevent conflicts:

```json
{
  "capability": "write-file-range",
  "path": "./src/File.hs",
  "ranges": "1-10",
  "contentBlocks": ["new content"],
  "expected_snapshot_ref": "a1b2c3d4...",
  "commit": true
}
```

The operation fails if the file's current snapshot doesn't match, allowing retry with fresh content.

**Returns:**
```json
{
  "path": "/path/to/file",
  "rangesModified": 2,
  "linesWritten": 6,
  "beforeSnapshotRef": "a1b2c3d4...",
  "afterSnapshotRef": "e5f6g7h8...",
  "sessionId": "sess-abc",
  "sessionNetDelta": 2,
  "sessionCommitted": true,
  "sessionStatus": "committed"
}
```

#### patch-file

Applies a unified diff patch to a file atomically with context validation and rich error reporting.

**Parameters:**
```json
{
  "capability": "patch-file",
  "path": "/path/to/file",
  "patch": "--- a/src/File.hs\n+++ b/src/File.hs\n@@ -10,5 +10,6 @@ import Foo\n+import Data.Text (Text)\n@@ -100,5 +101,5 @@ func1 x =\n-  oldBody\n+  newBody",
  "expected_snapshot_ref": "a1b2c3d4..."
}
```

| Parameter | Type | Required | Description |
|-----------|------|----------|-------------|
| `path` | string | Yes | Path to the file to patch |
| `patch` | string | Yes | Unified diff patch content |
| `expected_snapshot_ref` | string | No | Optimistic locking: only proceed if file matches |

**Patch Format:**
Follows standard unified diff format:
- File headers (`---` and `+++` lines) are ignored
- Hunk headers start with `@@` (e.g., `@@ -10,5 +11,6 @@`); the old start is the 1-based line of the hunk's first context or removed line; a hunk that does not match there is applied at the nearest place where its context and removed lines match exactly
- Context lines start with a single space, then the file's text unchanged. Copy them from lines you actually read: a context line guessed from just outside the range read is the usual cause of a mismatch
- Removed lines start with `-`
- Added lines start with `+`

**Features:**
- **Atomic application:** All hunks are validated before any changes are applied
- **Context validation:** Each hunk's context lines must match exactly, with one exception (fuzz, below)
- **Fuzz:** a hunk that matches nowhere, even with the offset search, is searched for again ignoring its first context line, then its last, then both. Ignored lines are left in the file as they are; removed lines and the context between changes must still match, and fuzz is not used when it would leave a hunk with no more checked lines than ignored ones. The result's `hunkFuzz` gives the number of ignored lines per hunk, next to `hunkOffsets`
- **Overlap detection:** Hunks that would overlap are rejected
- **Bottom-to-top application:** Hunks are applied in descending line order to avoid line number shifts
- **Rich errors:** Context-mismatch errors include expected/actual lines for debugging

**Rich Error Context:**
When a context mismatch occurs, the error includes both expected and actual lines:

```json
{
  "error": "Context mismatch at line 100",
  "expected": ["import Foo", "import Bar"],
  "actual": ["import Foo", "import Baz"],
  "message": "Context doesn't match"
}
```

**Returns:**
```json
{
  "path": "/path/to/file",
  "hunksApplied": 2,
  "hunksRejected": 0,
  "linesChanged": 3,
  "beforeSnapshotRef": "a1b2c3d4...",
  "afterSnapshotRef": "e5f6g7h8..."
}
```

**Error Responses:**
```json
{
  "error": "Context mismatch at line 100: Context doesn't match",
  "expected": ["context line 1", "context line 2"],
  "actual": ["different line 1", "different line 2"]
}
```

### Range Specification Types

```haskell
-- | Range specification for file operations.
data RangeSpec
    = Lines (Int, Int)  -- ^ 1-based, inclusive line range (start, end)
    | Head              -- ^ Before line 1 (prepend)
    | Tail              -- ^ After last line (append)
    deriving (Show, Eq)

-- | Result of a read file range operation.
data ReadFileRangeResult = ReadFileRangeResult
    { readFilePath :: FilePath
    , readFileContent :: Text
    , readFileLinesRead :: Int
    , readFileTotalLines :: Int
    , readFileTotalSize :: Int
    , readFileRangesParsed :: [Text]
    , readFileSnapshotRef :: Maybe SnapshotRef
    , readFileSessionId :: Maybe Text
    , readFileMetadataOnly :: Bool
    }

-- | Result of a write file range operation.
data WriteFileRangeResult = WriteFileRangeResult
    { writeFilePath :: FilePath
    , writeFileRangesModified :: Int
    , writeFileLinesWritten :: Int
    , writeFileBeforeSnapshotRef :: Maybe SnapshotRef
    , writeFileAfterSnapshotRef :: Maybe SnapshotRef
    , writeFileSessionId :: Maybe Text
    , writeFileSessionNetDelta :: Maybe Int
    , writeFileSessionCommitted :: Bool
    , writeFileSessionStatus :: Text  -- "staged" or "committed"
    }

-- | Result of a patch file operation.
data PatchResult = PatchResult
    { patchFilePath :: FilePath
    , patchHunksApplied :: Int
    , patchHunksRejected :: Int
    , patchLinesChanged :: Int
    , patchBeforeSnapshotRef :: Maybe SnapshotRef
    , patchAfterSnapshotRef :: Maybe SnapshotRef
    }

-- | Patch error with rich context.
data PatchError
    = PatchParseError Text
    | PatchContextMismatch
        { patchMismatchLine :: Int
        , patchMismatchMessage :: Text
        , patchMismatchExpected :: [Text]
        , patchMismatchActual :: [Text]
        }
    | PatchHunkOverlap Int Int
    | PatchFileNotFound FilePath
    | PatchInvalidLineNumber Int
```

### Snapshot System

The Developer Toolbox uses a snapshot system for optimistic locking and file restoration:

```haskell
-- | Snapshot reference (MD5 hash of content).
newtype SnapshotRef = SnapshotRef { unSnapshotRef :: Text }
    deriving (Show, Eq, Ord)

-- | Snapshot with metadata.
data Snapshot = Snapshot
    { snapshotContent :: ByteString
    , snapshotCreatedAt :: UTCTime
    }

-- | Create snapshot from content.
makeSnapshot :: ByteString -> Snapshot

-- | Get reference for a snapshot.
snapshotRef :: Snapshot -> SnapshotRef
```

Snapshots are automatically taken during read operations and returned in results. Use `expected_snapshot_ref` for optimistic locking in write operations.

### Generated Templates

#### Bash Tool Template

```bash
#!/bin/bash
# my-tool - A bash tool for agents-exe

set -euo pipefail

case "${1:-}" in
  describe)
    cat <<'DESCRIBE_EOF'
{
  "slug": "my-tool",
  "description": "Tool my-tool - describe what this tool does",
  "args": [],
  "empty-result": {
    "tag": "AddMessage",
    "contents": "--no output--"
  }
}
DESCRIBE_EOF
    ;;
  run)
    # TODO: Implement tool logic
    echo "Tool my-tool executed"
    ;;
  *)
    echo "Usage: my-tool <describe|run>" >&2
    exit 1
    ;;
esac
```

#### Python Tool Template

```python
#!/usr/bin/env python3
import json
import sys
import os

def describe():
    return {
        "slug": "my-tool",
        "description": "Tool my-tool - describe what this tool does",
        "args": [],
        "empty-result": {
            "tag": "AddMessage",
            "contents": "--no output--"
        }
    }

def run():
    # TODO: Implement tool logic
    print("Tool my-tool executed")

def main():
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <describe|run>", file=sys.stderr)
        return 1
    
    command = sys.argv[1]
    if command == "describe":
        print(json.dumps(describe()))
        return 0
    elif command == "run":
        run()
        return 0
    else:
        print(f"Unknown command: {command}", file=sys.stderr)
        return 1

if __name__ == "__main__":
    sys.exit(main())
```

## Lua Tools

Lua tools provide embedded scripting capabilities through a sandboxed Lua interpreter. This enables agents to orchestrate complex workflows by combining multiple tools through Lua scripts.

### Recursive Language Models (LRM) with Lua

The Lua toolbox enables a powerful pattern called **Recursive Language Models (LRM)**. By configuring an agent to reference itself in `extraAgents` and granting the Lua toolbox permission to call the resulting `io_prompt_agent_{slug}` tool, you create an agent that can recursively invoke itself for complex reasoning tasks.

### Configuration

```json
{
  "tag": "OpenAIAgentDescription",
  "contents": {
    "slug": "local_lrmlua",
    "flavor": "KimiV1",
    "modelUrl": "https://api.moonshot.ai/v1",
    "apiKeyId": "kimi",
    "modelName": "kimi-k2.5",
    "announce": "The main agent, capable of reasoning.",
    "systemPrompt": [
      "You are a helpful software agent trying to solve user requests"
    ],
    "extraAgents": [
      {
        "slug": "local_lrmlua",
        "path": "kimi-10.lrmlua.json"
      }
    ],
    "bashToolboxes": [
      {
        "tag": "SingleTool",
        "contents": {"Path": "./tools/askuser/ask-user.bash"}
      }
    ],
    "builtinToolboxes": [
      {
        "tag": "LuaToolbox",
        "contents": {
          "Name": "lua",
          "Description": "Sandboxed Lua interpreter",
          "MaxMemoryMB": 256,
          "MaxExecutionTimeSeconds": 300,
          "AllowedTools": [
            "bash_ask_user",
            "io_prompt_agent_local_lrmlua",
            "sqlite_shared_working_memory_query"
          ],
          "AllowedHosts": [
            "localhost",
            "127.0.0.1"
          ],
          "FileSandbox": {
            "fsbPredicate": {
              "tag": "Any",
              "contents": [
                {"tag": "DirectoryRecursive", "contents": "./repro-cases"},
                {"tag": "FileExactly", "contents": "./README.md"}
              ]
            },
            "fsbMaxFileSize": 10485760,
            "fsbName": "lua-fs-sandbox"
          }
        }
      },
      {
        "tag": "SqliteToolbox",
        "contents": {
          "Name": "shared_working_memory",
          "Description": "A base to help you coordinate large works.",
          "Versioning": {"tag": "SqliteReadWrite", "path": "./dev-memory.db"}
        }
      }
    ]
  }
}
```

### LuaToolbox Configuration Fields

| Field | Type | Description |
|-------|------|-------------|
| `Name` | string | Unique name for this toolbox instance (used as tool prefix) |
| `Description` | string | Human-readable description |
| `MaxMemoryMB` | integer | Maximum Lua heap memory in megabytes |
| `MaxExecutionTimeSeconds` | integer | Maximum script execution time in seconds; see [Time limit](#time-limit) |
| `MaxClientWaitSeconds` | integer? | How long a script waits for the client's answer to one call of a [declared tool](#calling-the-clients-tools); default 3600 |
| `AllowedTools` | [string] | Whitelist of tool names Lua scripts can call via the portal |
| `AllowedHosts` | [string] | Whitelist of network hosts accessible to Lua HTTP module (allowlist mode); must be empty or absent in denylist mode; defaults to `[]` |
| `HttpMode` | string? | `"allowlist"` (default) or `"denylist"`; see [HTTP access](#http-access-allowlist-or-denylist) |
| `DeniedHosts` | [string]? | Hosts the HTTP module never reaches, in either mode; wins over `AllowedHosts` |
| `FileSandbox` | object? | File sandbox configuration for Lua `fs` module; inline or `{"ref": name}` |

### HTTP access: allowlist or denylist

`HttpMode` chooses how the Lua `http` module filters hosts. It is optional,
so existing configs keep their behaviour:

- `"allowlist"` (default): only `AllowedHosts` are reachable; an empty list
  means no network access.
- `"denylist"`: every host is reachable except `DeniedHosts`. `AllowedHosts`
  must be empty or left out; a non-empty one fails to parse instead of being
  silently ignored.

`DeniedHosts` applies in both modes and always wins over `AllowedHosts`.

Matching rules, the same for both lists: an entry is an exact host (no
scheme, port, path, prefix or wildcard), compared ignoring case and a
trailing dot, so `169.254.169.254` refuses every port of that address and
`metadata.google.internal` does not refuse `x.metadata.google.internal`.
An IPv6 entry is written with or without brackets.

An IP-literal entry in `DeniedHosts` also refuses any host that resolves to
that address (a DNS name pointing at it, or another spelling such as
`2852039166` for `169.254.169.254`, or an IPv4-mapped IPv6 address): when the
list has IP literals the host is resolved before the request, and a host that
cannot be resolved is refused.

Redirects are followed up to 10 hops, and each hop's target goes through the
same check, in both modes. A redirect to a refused host ends the call with
`nil, "Redirect to <url> refused: ..."`.

A denylist is a convenience, not a network sandbox: it cannot see a host whose
DNS answer changes between the check and the connection. Use a firewall rule
when the address must be unreachable.

```json
{
  "tag": "LuaToolbox",
  "contents": {
    "Name": "lua",
    "Description": "Lua with open web access, minus instance metadata",
    "MaxMemoryMB": 256,
    "MaxExecutionTimeSeconds": 300,
    "AllowedTools": [],
    "HttpMode": "denylist",
    "DeniedHosts": ["169.254.169.254", "fd00:ec2::254", "metadata.google.internal"]
  }
}
```

### File Sandbox for Lua

The Lua `fs` module uses the unified file sandbox system. When `FileSandbox` is configured, all filesystem operations (`fs.read`, `fs.write`, `fs.list`, etc.) are validated against the sandbox.

**Migration from `allowedPaths`:**

The legacy `allowedPaths` field no longer exists and is ignored if present.
Use `FileSandbox` instead:

```json
// Old (removed, ignored)
{
  "allowedPaths": ["./data", "./scripts"]
}

// New
{
  "FileSandbox": {
    "fsbPredicate": {
      "tag": "Any",
      "contents": [
        {"tag": "DirectoryRecursive", "contents": "./data"},
        {"tag": "DirectoryRecursive", "contents": "./scripts"}
      ]
    }
  }
}
```

### Security Features

The Lua toolbox provides a sandboxed execution environment:

- **Memory limits**: a script whose Lua heap grows past `MaxMemoryMB` fails with a memory-limit error (`0` disables the limit)
- **Time limit**: a script is stopped at `MaxExecutionTimeSeconds` (see [Time limit](#time-limit)), or earlier when the call has a `timeout`
- **Path sandboxing**: Filesystem access restricted to `FileSandbox` configuration
- **Host filtering**: HTTP requests limited to `AllowedHosts`, or with `"HttpMode": "denylist"` to every host except `DeniedHosts`; redirects are re-checked
- **Tool whitelist**: Only tools in `allowedTools` can be called through the portal
- **Dangerous functions removed**: `os.execute`, `io.popen`, `loadfile`, `dofile`, etc. are removed. So is what reaches files or the process's input outside the `fs` module (`io.open`, `io.lines`, `io.input`, `io.output`, `io.read`, `io.stdin`), what loads libraries (`package.loadlib`, `package.searchers`), and `debug` but for `debug.traceback` and `debug.getinfo`
- **Empty whitelist = no access**: Secure defaults - empty lists mean no access

### Time limit

A script that reaches its limit is stopped, whatever it is doing, and the call
fails with `Lua script exceeded the time limit of N s`:

- **Lua code** is interrupted, also inside `pcall`, `xpcall` or a coroutine: a
  script can catch the error, but gets it again at its next instruction.
- **Waiting functions** (`http`, `time.sleep`, `tools.call`, `fs`) end at the
  limit. A tool started by `tools.call` is cancelled, as `cancel-tool-call`
  would do: a script tool's processes are terminated.
- The time the **client** takes to answer a call of a
  [declared tool](#calling-the-clients-tools) does not count.
- **Long searches**: `string.find`, `match`, `gmatch` and `gsub` are
  interrupted too, when a pattern backtracks for long.

What the script did before stays: files written, tools called. Cancelling the
call stops the script the same way.

The error comes at most 2 seconds after the limit: that is how long a tool has
to end. If a single C call the runtime cannot interrupt takes longer (sorting
millions of values, a DNS lookup), the error comes anyway and that call is left
to end by itself; the script does not go on after it.

To make this hold, a `__gc` metamethod is refused by `setmetatable`, and the
handler of `xpcall` runs one level deeper than in stock Lua (`debug.getinfo(3)`
in it is the function that failed). A loop of plain Lua instructions runs about
twice slower than without a limit.

An exception in a module function is an error in the script, which `pcall` can
catch. A table that contains itself, or is nested deeper than 200 levels, has
no JSON form: `json.encode`, `tools.call` and returning it fail.

### Lua Standard Library Modules

All modules are pre-registered as **global variables** - no `require()` needed.
Simply use the module name directly (e.g., `json.encode()`, `text.split()`).

| Module | Functions | Description |
|--------|-----------|-------------|
| `json` | `json.encode`, `json.decode` | JSON manipulation |
| `http` | `http.get(url, {headers = {...}})`, `http.post(url, body, {headers = {...}})`, `http.request({method = ..., url = ..., headers = {...}, body = ...})` | HTTP requests (host-restricted). They return `{status, headers, body}`, with the header names in lowercase. The body is a string. Headers go inside `headers`; any other option, or a table as the body, is refused before anything is sent |
| `time` | `time.now`, `time.sleep`, `time.format`, `time.diff` | Time utilities |
| `fs` | `fs.search(path, text, around)`, `fs.read(path)`, `fs.read(path, first, last)`, `fs.write(path, content)`, `fs.patch(path, old, new)`, `fs.list(dir)`, `fs.exists`, `fs.isdir`, `fs.isfile`, `fs.mkdir` | File system (sandboxed) |
| `text` | `text.split`, `text.trim`, `text.upper`, `text.lower`, `text.find`, `text.gsub`, `text.startswith`, `text.endswith`, `text.len`, `text.sub` | String utilities, on exact text. For a pattern use Lua's own `string.gsub`, `string.match` |
| `tools` | `tools.call(name, arguments)`, `tools.list()` | Tool portal integration |

A function that fails returns `nil` (`false` for `fs.write`, `fs.mkdir` and
`fs.patch`), then an error message: `local content, err = fs.read(path)`.
`text.split`, `text.find` and `text.gsub` refuse an empty separator or search
text that way. Bytes that are not UTF-8 are replaced by U+FFFD in the `text`
module and in a script's result; `fs.read`, `fs.write` and the `http` bodies
keep them, and `fs.patch` refuses a file that is not UTF-8.

The arguments of `tools.call` are the tool's, as a table with their names. For a
tool that takes none, pass an empty table or nothing: `tools.call(name, {})` and
`tools.call(name)` both send `{}`. An explicit `nil`, as in
`tools.call(name, nil)` or with a variable that was never set, sends `null`,
which a script tool refuses.

An empty table is `{}` only as the whole arguments. Lua does not tell an empty
list from an empty object, and everywhere else it is a list: `json.encode({})`
is `[]`, `return {}` gives `[[]]`, and `tools.call(name, {tags = {}})` sends
`{"tags": []}`.

`tools.call` returns a table:

| Field | When | Value |
|-------|------|-------|
| `status` | always | `ok`, `error`, `not-found` or `not-allowed` |
| `output` | `ok` only | What the tool gave, ready to use (below) |
| `error` | any other status | The error message, a string |
| `result_txt` | always | The whole result as a JSON string, with the output in `data` or the message in `error`; the plain message when the tool was not called |
| `duration`, `trace_id` | the tool was called | Seconds, and an identifier |

```lua
local found = tools.call("sqlite_db_query", {sql = "SELECT zone, weight FROM parcels"})
if found.status ~= "ok" then return {error = found.error} end
local total = 0
for _, row in ipairs(found.output.rows) do
    local cost = tools.call("bash_shipping-cost", {zone = row[1], weight_kg = tostring(row[2])})
    if cost.status ~= "ok" then return {error = cost.error} end
    total = total + cost.output.cost_eur  -- the script tool prints {"cost_eur": 6.5}
end
return total
```

What `output` is depends on the tool:

| Tool | `output` |
|------|----------|
| SQLite query | `{columns, rows, rowCount}`, each row an array in the order of `columns`; a `BLOB` that is not text is a table with `blobBytes`; after a write also `changedRows`, after several such statements `changedRowsByStatement`; after several statements also `statementsRun` and `earlierResults` (see [SQLite Tools](#sqlite-tools)) |
| Script tool, helper agent (any tool that gives text) | A table when the text is a JSON object or array, else the text |
| Lua tool | The array of the values its script returned, or `{values, printed}` when it printed |
| MCP tool | Its structured content when the server sends some; else its text, read as above, several texts being joined by line breaks; else, with an image or a resource in it, the whole MCP result: `output.content` is the list of items |

An MCP tool that says it failed (`isError`) has the status `error`, with its text
in `error`. So has a call the server refused or did not answer. The whole MCP
result, of a success or a failure, is in `json.decode(result.result_txt).data`.
Some servers wrap a structured value that is not an object: the output is then
`{result = ...}`.

A text that is not one JSON object or array is left alone, last newline
included: `1.10`, `007`, `true`, `null` and several JSON objects one after the
other (JSON Lines) all stay text. For the exact text of a tool that prints an
object or array, such as to copy it to a file unchanged, use
`json.decode(result.result_txt).data`. A tool that prints JSON on some calls
and text on others gives a table or a string: check `type(result.output)`.

#### Calling the client's tools

On agents-server and in the TUI, a script can call the tools that the client
(in the TUI: you) runs: those of a
[`DeclaredToolbox`](agents-server.md#declared-tools) and those a session was
created with. Name them in `AllowedTools`, as any other tool. So one script can
go through a list of 300 items that the model would otherwise handle one call,
and one completion, at a time:

```lua
local made, failed = 0, {}
for _, row in ipairs(rows) do
    local r = tools.call("file_card", {title = row.title, tags = row.tags})
    if r.status == "ok" then made = made + 1 else failed[#failed + 1] = row.title .. ": " .. r.error end
end
return {made = made, failed = failed}
```

`tools.call` waits for the client and gives its answer as `output`: a table when
the client posted a JSON object or array (or a text that is one), else the text.
An image is left out, and a line of text says so. The client has no way to mark
an answer as failed: `status` is `ok` for every answer, so look at what it says.

- **The client needs no change.** Each call is a pending call of the session,
  one at a time for each script, and is answered like a deferred call of the
  model; its `script` field tells the two apart. See
  [agents-server](agents-server.md#calls-of-a-script).
- **Time.** `MaxExecutionTimeSeconds` and the call's `timeout` stand still while
  the client has the call. The client has `MaxClientWaitSeconds` (an hour by
  default) for each call; then the script is stopped. The agent's
  `asyncCallTimeoutSeconds` and a `timeout` decorator on the Lua tool count all
  the time.
- **A script that waits lives in the server's memory.** It gives its
  `maxConcurrency` place to other calls meanwhile. When the server restarts, the
  script is lost and is not run again, `rerunOnRestart` or not. The client can
  still answer the call it has, under the same token. Then the model gets a
  report instead of the script's result: how many calls were made, of which
  tools, the last 20, and which one's outcome is not known.
- The same report follows the error of a script that failed, was cancelled or ran
  out of time after it had asked the client for something.
- **Rules that hold as for the model's own calls:** `AllowedTools` first, then
  [`givenAddresses`](async-tool-calls.md#only-addresses-the-session-was-given)
  and `runLimits.toolCalls`. A script can make 1000 such calls at most.
- **Refused, with an error for the script:** in a Lua call that runs in the
  background (`runAsync`, or after an interrupting message); in a script that
  another tool started; on a server that keeps its sessions in Postgres; in
  `agents-exe run`.

#### Numbers

`json.decode` gives a whole number as a Lua integer when it fits in 64 bits
(-9223372036854775808 to 9223372036854775807), however it is written (`2.0`
and `1.5e3` too). Any other number is a float, the nearest double:
`9223372036854775808` becomes `9.2233720368548e+18`, and a number too large
for a double becomes `math.huge` or `-math.huge`; a text with an exponent of 19
digits or more is refused (`nil` and a message). An integer outside 64 bits
therefore loses its last digits; ask the tool for it as a string when they
matter.

In `json.encode`, `tools.call` and a script's result, a Lua integer is written
exactly, and so is a whole float (`2.0` is `2`). JSON has no infinity:
`math.huge` is written `1.0e9999` and `-math.huge` `-1.0e9999`, which
`json.decode` and most readers of doubles take as infinity (some refuse them).
A NaN, such as `0/0`, has no JSON form: the same three fail.

#### Exact text and patterns

The `text` functions take exact text and count characters; Lua's `string`
functions take patterns and count bytes. Both are there in every script.

| To | Exact text | Lua pattern |
|----|------------|-------------|
| replace all, or the first `n` | `text.gsub(s, old, new, n, true)` | `string.gsub(s, pattern, new, n)` |
| find | `text.find(s, sub, init, true)` | `string.find(s, pattern, init)`, `string.match` |

With `true` as the last argument (`plain`), the text is exact whatever it holds.
Without it, `text.gsub` and `text.find` answer only when both readings give the
same result. When they differ, the script gets an error with the two calls to
choose from:

```lua
text.gsub("a-b", "-", "+")             -- "a+b", 1
text.gsub("search-1.log", "-.*$", "")
-- text.gsub takes exact text, and as a Lua pattern '-.*$' gives another result.
-- Use string.gsub(s, '-.*$', '') for the pattern, or text.gsub(s, '-.*$', '', nil, true) for the exact text
```

So whether a text such as `a.b` is accepted depends on the text it is looked
for in: `text.find("a.b", "a.b")` is, `text.find("axb a.b", "a.b")` is not. Use
the calls of the table when the text can hold any of `^$*+?.([%-`. A function or
a table as the replacement goes to `string.gsub`, and takes a pattern as there.

### fs Module and Sandbox

The `fs` module respects the file sandbox configuration:

```lua
-- These operations are validated against the fileSandbox
local content = fs.read("./data/file.txt")      -- Must be in sandbox
fs.write("./output/result.txt", "data")          -- Must be in sandbox
local files = fs.list("./scripts")               -- Must be in sandbox
local exists = fs.exists("./README.md")          -- Must be in sandbox
```

**Find lines, and read a part of a file:**

What a script returns goes into the conversation, so return the lines that are
needed rather than a whole file:

```lua
local found, err = fs.search("app.conf", "ttl", 2)  -- 2 more lines on each side
if not found then return {error = err} end
return found
-- [{line = 203, text = "ttl = 300", around = "[cache]\n# seconds\nttl = 300\nmax_entries = 1000\n"}]
```

| Call | Result |
|------|--------|
| `fs.search(file, text)` | Array of `{line, text}`, one for each line that contains `text`, in order; `{}` when none does |
| `fs.search(directory, text)` | The same for every file under the directory, each match with its `path` too |
| `fs.search(path, text, n)` | Each match also has `around`: its line with up to `n` lines (0 to 100) before and after it |
| `fs.read(path, first, last)` | Lines `first` to `last`, counted from 1, both included. Without `last`, up to the end; a `last` past the end stops there |

- `text` is exact text, case included, and never a pattern. It must be part of
  one line. When nothing was found and `text` looks like a pattern, a message
  that says so follows the empty array. For a pattern, search for a word of the
  line, then use `string.match` on each `text`.
- `text`, `around` and the lines `fs.read` gives are the file's own bytes, so
  they can be the `old` of `fs.patch`. The line break after the last line is
  not included.
- A search in a directory leaves out hidden files, binary files, files the
  sandbox refuses, and what `.gitignore` ignores (outside a git work tree:
  build and vendor directories), as search-files of the developer toolbox does.
  When nothing was found and files were left out as ignored, refused or too
  large, a message after the empty array says so. To search an ignored file or
  directory, give its path.
- These give `nil` and a message: a file that is missing, binary (search) or
  too large (256 MiB without an `fsbMaxFileSize`), a directory given to
  `fs.read`, a `first` past the end of the file, a `last` before `first`, and a
  search whose result would take more than 64 MiB.

**Sandbox Validation:**
- `fs.read`, `fs.search`: Validates read permission via `validateFileRead`, and the size against `fsbMaxFileSize`. A search in a directory checks each file
- `fs.write`: Validates write permission via `validateFileWrite`
- `fs.list`, `fs.exists`, `fs.isdir`, `fs.isfile`: Validates access permission
- `fs.mkdir`: Validates write permission on parent directory
- `fs.patch`: Validates write permission on the file

### Example Lua Script

```lua
-- Modules are pre-loaded as globals and available via require()

-- Read a file (validated against fileSandbox)
local content = fs.read("./repro-cases/input.json")
if not content then
    return {error = "Failed to read file"}
end

-- Call the recursive agent for complex reasoning
local reasoning_result = tools.call("io_prompt_agent_local_lrmlua", {
    what = "Analyze this codebase structure and identify potential refactoring opportunities"
})

-- Process the result
if reasoning_result.status == "ok" then
    local analysis = reasoning_result.output
    -- a table when the agent answered with a JSON object or array
    if type(analysis) == "table" then analysis = json.encode(analysis) end
    
    -- Query the shared working memory
    local db_result = tools.call("sqlite_shared_working_memory_query", {
        sql = "INSERT INTO analysis_results (content) VALUES ('" .. analysis:gsub("'", "''") .. "')"
    })
    
    -- Write results (validated against fileSandbox)
    fs.write("./repro-cases/output.json", json.encode(analysis))
    
    return {
        success = true,
        analysis = analysis,
        stored = db_result.status == "ok"
    }
else
    return {
        success = false,
        error = reasoning_result.error
    }
end
```

### Tool Naming

The Lua toolbox exposes a single tool named `lua_{name}_execute`:

```json
{
  "script": "return json.encode({status='ok'})",
  "timeout": 60
}
```

Note: Modules (`json`, `text`, `time`, `fs`, `http`, `tools`) are available as pre-loaded global variables.

The modules are not tools of their own. A model that calls one as a tool, alone
or with a function (`fs`, `fs.read`, `fs_read`), is told what to do instead:

```
Tool not found: fs_read. fs is a module of the Lua toolbox. Call lua_lua_execute with a script: return fs.read('path')
```

This is said only for modules the toolbox has enabled: `fs` needs a
`FileSandbox`, `http` an allowed host or the denylist mode, `tools` an allowed
tool.

The result is a JSON array of the values the script returns, in its order:
`return {status='ok'}` gives `[{"status": "ok"}]`, and `return http.get(url)` on
a refused host gives `[null, "Host not in allowed list: ..."]`.

A script that prints gets an object instead, with that array and the text:
`print('n is', 3) return 3` gives `{"values": [3], "printed": "n is\t3\n"}`. This
covers `print`, `io.write`, `io.stdout`, `io.stderr` and `warn`; none of them
writes to the output of the `agents-exe` process. When the script fails, what it
printed follows the error message. Past 16 KiB, only the first and the last
8 KiB are kept, with the number of bytes left out in between.

A script that calls another Lua tool finds the same in `data`: the array, or the
object when that tool's script printed.

`timeout` is optional: the time limit of this call, in seconds (a fraction is
rounded up). It can only lower the toolbox's `MaxExecutionTimeSeconds`; a larger
value has no effect, and one that is not a number above 0 is an error.

### Error Handling

Lua script errors are captured and returned to the LLM:

```haskell
data ScriptError
    = LuaRuntimeError [Aeson.Value]      -- Syntax or runtime error
    | TimeoutError Int                   -- Script exceeded time limit
    | MemoryError Int                    -- Script exceeded memory limit
    | SandboxError Text                  -- Attempted sandbox violation
    | ToolInvocationError Text           -- Error calling another tool
    | InitializationError Text           -- Failed to initialize Lua state
```

## Skills System

The Skills system provides procedural knowledge and executable capabilities via progressive disclosure, following the [agentskills.io](https://agentskills.io) specification.

### Overview

A skill is a directory with instructions and scripts. Unless `autoEnableSkills`
names it, it gives the model nothing until the model turns it on:

1. **At first** the model sees only the meta tools `meta_activate_tool`, whose
   description lists the names of the skills that are off, and
   `meta_discover_tools`.
2. **After** `meta_activate_tool` with `{"toolgroup": "skill:pdf-processing"}`,
   its next request also has the skill's describe tool and its script tools.

Each skill is a toolgroup, `skill:{name}`, like the one a tool with an on-demand
`activation` belongs to. See
[Turning Toolgroups On and Off](#turning-toolgroups-on-and-off).

### Skill Structure

A skill directory contains:

```
skill-directory/
├── SKILL.md          # Frontmatter + instructions
├── scripts/          # Executable scripts
│   ├── extract-text.sh
│   └── convert.sh
└── references/       # Documentation (optional)
    └── api-docs.md
```

In a session with a [sandbox](session-sandboxes.md#what-runs-inside-what-stays-on-the-host)
the scripts run inside it, with this directory mounted read-only; without one
they run on the host.

### SKILL.md Format

```markdown
---
name: pdf-processing
description: Extract and manipulate PDF files
license: MIT
compatibility: Linux, macOS
metadata:
  author: team-pdf
  version: "1.0"
---

# PDF Processing

This skill provides tools for working with PDF documents.

## Usage

Extract the text first, then...
```

### Skill Types (`System.Agents.Tools.Skills.Types`)

```haskell
-- | Validated skill name (1-64 chars, lowercase, digits, hyphens)
newtype SkillName = SkillName { unSkillName :: Text }

-- | Complete skill with metadata, instructions, scripts, and references
data Skill = Skill
    { skillMetadata :: SkillMetadata
    , skillInstructions :: Text
    , skillPath :: FilePath
    , skillScripts :: [ScriptDescription]  -- path, and what `describe` answered
    , skillReferences :: [ReferenceInfo]
    }

-- | Metadata from SKILL.md frontmatter
data SkillMetadata = SkillMetadata
    { smName :: SkillName
    , smDescription :: Text
    , smLicense :: Maybe Text
    , smCompatibility :: Maybe Text
    , smMetadata :: Map Text Text
    }
```

### Generated Tools

For each skill, these tools exist while `skill:{name}` is on:

| Tool | Purpose |
|------|---------|
| `skill_describe_{name}` | The skill's metadata, its instructions (the text of `SKILL.md`), and the names of its scripts and references. No arguments |
| `skill_{name}_{script}` | Runs a script; `{script}` is its file name without the extension |

* A script answers `describe` and `run` as a [bash tool](binary-tool.md) does. It
  is a v1 tool: subcommands and protocol 2 do not apply. A script whose
  `describe` fails is left out.
* References are listed by name; no tool reads them.

`System.Agents.Tools.Skills.Toolbox` makes these tools
(`skillToToolRegistrations`). Which groups are on is read from the session's own
calls (`System.Agents.Tools.Activation.Session`). Sessions stored before skills
became toolgroups still work: their `skill_enable_{name}` and
`skill_disable_{name}` calls count as turning the group on and off.

### Skill Sources

Skills can be loaded from:

```haskell
data SkillSource
    = SkillDirectory FilePath           -- Local directory
    | SkillGitRepo GitUrl (Maybe Subdirectory)  -- Git repository
```

A directory is searched for `SKILL.md` files, at any depth. A relative one starts
from the directory `agents-exe` runs in, not from the agent file's. When two
sources have a skill of the same name, the later source wins.

**Skills that are on from the start.** The skills named in `autoEnableSkills`
are on from a session's first request, without a call of `meta_activate_tool`.
The model can turn one off, and on again. A name that no source has is an error,
and the agent does not load.

**Git repositories.** `url` is an `https://`, `ssh://` or `file://` address,
`user@host:path`, or the path of a local repository; `subdir`, a directory inside
the repository, limits the search to it. The skills are those of the latest
commit of the default branch.

* **Trust.** Loading the agent runs every script of these skills once
  (`describe`), with the account and environment of `agents-exe`, and a new commit
  is used without a question. Name only repositories whose authors you trust. To
  stay at one commit, clone the repository yourself and name its directory in a
  `SkillDirectory`.
* **When it is read.** Each time an agent loads: at the start of a command or a
  server, and for a template agent also when a session is created. So a server
  gets a new commit when it restarts.
* **Where it is kept.** In `$XDG_CACHE_HOME/agents-exe/skills`
  (`~/.cache/agents-exe/skills`), a directory per repository and commit. Old
  commits are not deleted, because a running agent or a session's sandbox can
  still use them. Delete the directory when no agent runs, and the next load
  clones again.
* **Offline.** When the repository cannot be reached within 30 seconds (or cloned
  within 5 minutes), the files of the last load are used, with a warning. If there
  are none, the agent does not load, and the message has what `git` said.
* **Private repositories.** `git` runs with your configuration, credential helpers
  and ssh agent, but cannot ask for a password or to confirm a host key: it fails
  instead. An address with a password in it works; messages show it as `***`.
* **Refused:** `http://` and `git://`, where anybody on the way could replace the
  scripts, transports that run a command (`ext::`), an address that starts with a
  dash, a `subdir` that leaves the repository, and a repository with a symbolic
  link that leads out of it.
* **Not fetched:** submodules. The user's git hooks do not run.
* **With a session sandbox** whose host mounts are limited
  (`--session-sandbox-allow-mount`), allow the cache directory too: an agent
  whose skills have scripts outside the allowed directories does not load.

Configuration:

```json
{
  "skillSources": [
    { "tag": "SkillDirectory", "contents": "./skills" }
  ]
}
```

### Turning Toolgroups On and Off

A tool with an on-demand `activation` belongs to a toolgroup, and each skill
is one (`skill:{name}`). The model gets a toolgroup's tools only while the
group is on. An agent that has toolgroups gets these meta tools:

| Tool | Result | Offered |
|------|--------|---------|
| `meta_activate_tool` | `Toolgroup '...' activated` | while a group is off |
| `meta_deactivate_tool` | `Toolgroup '...' deactivated` | while a group is on |
| `meta_discover_tools` | the names of all toolgroups | always |

- The state comes from the session's own calls: the last call about a group
  decides. A new session starts with every group off
  but those of `autoEnableSkills`
- The tools the model is offered change with its next request
- A call is answered also when the tool is no longer offered after it, as
  when it turns on the only group. Turning on a group that is on, or off one
  that is off, succeeds and changes nothing
- In one reply the model can call a group's tools next to the call that turns
  the group on or off; the order of the calls does not matter

### Progressive Disclosure Benefits

1. **Reduced context window**: Only relevant tools visible
2. **Discoverability**: Users learn about skills organically
3. **Modularity**: Skills are self-contained packages
4. **Safety**: Scripts only accessible after explicit enable
5. **Auditability**: State changes tracked in session

## Tool Validation (`System.Agents.Tools.Validation`)

Tool input validation helps LLMs self-correct when they make incorrect tool calls.

### Validation Types

```haskell
-- | Single validation error with context
data ValidationError = ValidationError
    { errorPath :: Text       -- JSON path (e.g., "user.name")
    , errorMessage :: Text    -- Human-readable description
    }

-- | Validation configuration
data ValidationConfig = ValidationConfig
    { allowExtraProperties :: Bool
    , strictMode :: Bool
    }
```

### Validation Function

```haskell
-- | Validate tool input against its schema
validateToolInput :: 
    [ParamProperty] ->  -- Tool schema
    Aeson.Value ->      -- Input value
    [ValidationError]   -- Empty if valid

-- Example usage:
let errors = validateToolInput toolSchema inputValue
case errors of
    [] -> proceedWithToolCall
    errs -> returnValidationErrors errs
```

### Supported Validations

| Check | Description |
|-------|-------------|
| Required fields | Ensures required properties are present |
| Type checking | Validates string, number, boolean, enum, object |
| Enum values | Checks string is in allowed values list |
| Nested objects | Recursively validates nested structures |
| Extra properties | Optionally rejects unknown properties |

### CLI: check-tool-call

```bash
# Validate a tool call payload
echo '{"filepath": "/path/to/file"}' | \
    agents-exe check-tool-call --tool ./tools/read-file.sh

# Example output (invalid):
# Tool call validation failed for 'read-file' with 2 errors:
# 1. filepath: Required property missing
# 2. content: Required property missing
#
# Please correct these issues and try again.
```

### Error Formatting

```haskell
formatValidationErrors :: Text -> [ValidationError] -> Text
-- Produces:
-- Tool call validation failed for 'tool-name' with 2 errors:
--
-- 1. filters.status: Invalid enum value: pending. Allowed: active, inactive
-- 2. user.age: Expected number but got string
--
-- Please correct these issues and try again.
```

## Tool Portal (`System.Agents.ToolPortal`)

The Tool Portal enables inter-toolbox communication, allowing tools to invoke other tools through a controlled callback mechanism.

### Use Cases

- **Lua scripts** calling other tools via `tools.call()`
- **Orchestration tools** that coordinate multiple operations
- **Composite tools** that build on existing tools

### Portal Types

```haskell
-- | Tool portal callback type
type ToolPortal = ToolCall -> IO ToolResult

-- | Portal execution errors
data PortalError
    = PortalToolNotFound Text
    | PortalToolNotAllowed Text [Text]
    | PortalInvalidArguments Text
    | PortalExecutionError Text
```

### Creating a Portal

```haskell
import System.Agents.ToolPortal

-- Create portal from the registered tools, read at each call
let portal = makeToolPortal tracer (readTVarIO registrations)

-- Create context with portal
let ctx = mkPortalContext
        sessId convId turnId mAgentId mSession
        callStack maxDepth (Just portal) allowedTools
```

### Lua Integration

Lua scripts can call tools through the portal:

```lua
local tools = require("tools")

-- Call another tool
local result = tools.call("read_file", {
    filepath = "/path/to/file"
})

-- result.duration is in seconds
if result.status ~= "ok" then return {error = result.error} end
return result.output
```

### Security

- **Tool whitelist**: Only allowed tools can be called
- **No nested portals**: Prevents infinite recursion
- **Execution tracking**: Each portal call is timed and logged

### Which tools a script sees, and as whom

A script's `tools.call` reaches the same tools as the model's own calls: the
agent's tools and its session's tools (an `agents-server` session's declared
tools, `io_message_parent` for a detached helper), still filtered by the
toolbox's `AllowedTools`, and by tool isolation when the host has one.

The called tool runs as a call of the calling session. It gets the session's
ids and its hooks: its mailbox and mail router, spawn-session and the
runner's sub-agent hook, watch/unwatch, cancel, its sandbox, its parameters
and bindings. So the helper tools work from a script as they do from the
model:

| Tool | From a Lua script |
|------|-------------------|
| `io_prompt_agent_<slug>` (`return`) | runs the helper and returns its answer |
| `io_prompt_agent_<slug>` with `"mode": "detached"` | starts the helper as a detached helper **of the calling session**: its reports are that session's mail, and `maxDetachedHelpers` counts it |
| `io_helpers` (`list`, `send`, `status`, `stop`, `wait`) | works on the calling session's detached helpers |
| `io_message_parent` | writes to the calling session's parent, when that session is a detached helper |
| `io_prompt_agent_<slug>` with `"mode": "tail"` | refused: a tail call is the model's own |

`io_helpers {"op": "wait"}` (and the `wait` capability) blocks the script
while it waits, and the script is stopped at its toolbox's
`MaxExecutionTimeSeconds`. A wait that would not end at least a second before
that is refused with an error that says how long the script may still wait,
instead of the script being killed mid-wait: pass a smaller
`timeout_seconds`, or leave long waits to the model.

### Portal Result

```haskell
data ToolResult = ToolResult
    { resultData :: Aeson.Value
    , resultDuration :: NominalDiffTime
    , resultTraceId :: Text
    }
```

## IO Tools

IO tools are Haskell functions that run within the agent process.

### Definition

```haskell
type IOToolBuilder = AgentSlug -> AgentId -> ToolRegistration

exampleTool :: IOToolBuilder
exampleTool slug agentId = ToolRegistration
    { innerTool = ...
    , declareTool = OpenAI.Tool
        { toolName = "example"
        , toolDescription = "An example tool"
        , toolParamProperties = [...]
        }
    , findTool = \call -> ...
    }
```

### Use Cases

- Agent-to-agent calls (via `turnAgentRuntimeIntoIOTool`)
- Direct system integration
- Performance-critical operations
- Stateful operations

### IO Tool with Context

```haskell
ioTool ::
    (Aeson.FromJSON llmArg) =>
    IOTools.IOScript llmArg ByteString ->
    Tool ()

data IOScript arg result = IOScript
    { description :: IOScriptDescription
    , ioRun :: ToolExecutionContext -> arg -> IO result
    }
```

## Tool Execution Context

Tools receive execution context for recursion tracking:

```haskell
data ToolExecutionContext = ToolExecutionContext
    { ctxSessionId :: SessionId
    , ctxConversationId :: ConversationId
    , ctxTurnId :: TurnId
    , ctxAgentId :: Maybe AgentId
    , ctxFullSession :: Maybe Session
    , ctxCallStack :: [CallStackEntry]
    , ctxMaxDepth :: Maybe Int
    , ctxToolPortal :: Maybe ToolPortal
    , ctxAllowedTools :: [Text]
    }

data CallStackEntry = CallStackEntry
    { callAgentSlug :: AgentSlug
    , callConversationId :: ConversationId
    , callDepth :: Int
    }
```

### Recursion Control

```haskell
pushAgentContext :: 
    AgentSlug -> 
    ConversationId -> 
    ToolExecutionContext -> 
    Either RecursionError ToolExecutionContext
```

Prevents infinite loops by tracking call depth and failing when `maxDepth` is exceeded.

### OS Integration (Subcall Visibility)

For TUI visibility of subcall conversations, the context includes OS integration fields:

```haskell
data ToolExecutionContext = ToolExecutionContext
    { -- ... existing fields ...
    , ctxWorld :: Maybe World
    -- ^ OS World for ECS operations. Enables subcall conversations
    -- to be tracked as first-class entities in the OS.
    , ctxEventQueue :: Maybe (TQueue OSEvent)
    -- ^ Event queue for OS event emission. Enables the TUI to receive
    -- notifications about subcall lifecycle (start, progress, completion).
    , ctxParentConversation :: Maybe ConversationId
    -- ^ Parent conversation ID for nested agent calls.
    }
```

**Helper Functions:**
```haskell
-- | Create a nested context for subcall execution.
mkSubcallContext ::
    ToolExecutionContext ->
    Maybe World ->
    Maybe (TQueue OSEvent) ->
    ConversationId ->
    ToolExecutionContext

-- | Get the subcall depth (0 for root conversations).
getSubcallDepth :: ToolExecutionContext -> Int

-- | Check if this context is for a subcall.
isSubcallContext :: ToolExecutionContext -> Bool
```

## Tool Result Types

```haskell
data CallResult call
    = BlobToolSuccess call ByteString (Maybe MediaType)
    | JsonToolSuccess call Aeson.Value
    | ToolSkipped call
    | BashToolError call BashError
    | IOToolError call IOToolError
    | McpToolError call Text
    | OpenAPIToolError call String
    | PostgRESToolError call String
    | SqliteToolError call SqliteError
    | SystemToolError call SystemInfoError
    | DeveloperToolError call ValidationError
    | McpToolResult call McpToolResult
    | OpenAPIToolResult call OpenAI.ToolResult
    | PostgRESToolResult call OpenAI.ToolResult
    | SqliteToolResult call SqliteQueryResult
    | SystemToolResult call SystemQueryResult
    | DeveloperToolResult call ValidationResult
    | DeveloperToolSpecResult call Text
    | DeveloperToolAgentValidationResult call AgentValidationResult
    | DeveloperToolCreateResult call CreateResult
    | DeveloperToolReadFileRangeResult call ReadFileRangeResult
    | DeveloperToolWriteFileRangeResult call WriteFileRangeResult
    | DeveloperToolPatchResult call PatchResult
    | LuaToolResult call Aeson.Value
    | LuaToolError call Text
```

## Tool Schema

Tools expose JSON Schema for LLM function calling:

```haskell
data ParamProperty = ParamProperty
    { propertyKey :: Text
    , propertyType :: ParamType
    , propertyDescription :: Text
    , propertyRequired :: Bool
    }

data ParamType
    = NullParamType
    | StringParamType
    | BoolParamType
    | NumberParamType
    | EnumParamType [Text]
    | OpaqueParamType Text
    | MultipleParamType Text
    | ObjectParamType [ParamProperty]
```

Example JSON Schema:

```json
{
  "type": "object",
  "properties": {
    "filename": {
      "type": "string",
      "description": "Name of the file to read"
    },
    "lines": {
      "type": "integer",
      "description": "Number of lines to read"
    }
  },
  "required": ["filename"]
}
```

## Naming Conventions

Tools are named according to their type and toolbox:

| Tool Type | Naming Pattern | Example |
|-----------|---------------|---------|
| Bash | `bash_{slug}` | `bash_read_file` |
| MCP | `mcp_{toolbox}_{name}` | `mcp_filesystem_read_file` |
| OpenAPI | `openapi_{toolbox}_{operation}` | `openapi_pets_getById` |
| PostgREST | `postgrest_{toolbox}_{method}_{table}` | `postgrest_mydb_get_users` |
| SQLite | `sqlite_{toolbox}_query` | `sqlite_analytics_query` |
| System | `system_{toolbox}_system_info` | `system_system_system_info` |
| Developer | `developer_{toolbox}` | `developer_fs` |
| Lua | `lua_{toolbox}_execute` | `lua_utils_execute` |
| IO | `io_{slug}` | `io_calculator` |
| IO (Agent) | `io_prompt_agent_{slug}` | `io_prompt_agent_helper` |
| Skill (describe) | `skill_describe_{name}` | `skill_describe_pdf-processing` |
| Skill (script) | `skill_{name}_{script}` | `skill_pdf-processing_extract-text` |

## Combining Tool Sources

The runtime merges tools from all sources:

```haskell
newRuntime :: ... -> IO (Either String Runtime)
newRuntime ... = do
    -- Bash tools from tool directory
    bashTools <- BashToolbox.initializeBackroundToolbox ...
    
    -- IO tools from code
    let ioTools = [mk slug uid | mk <- mkIoTools]
    
    -- MCP tools from configured servers
    mcpTools <- mapM initializeMcpToolbox mcpConfigs
    
    -- OpenAPI tools from specs
    openApiTools <- mapM loadOpenApiTools openApiConfigs
    
    -- PostgREST tools
    postgrestTools <- mapM loadPostgRESTools prConfigs
    
    -- SQLite tools from builtin toolboxes
    sqliteTools <- readSqliteToolsRegistrations tracer sqliteToolboxes
    
    -- System tools from builtin toolboxes
    systemTools <- readSystemToolsRegistrations tracer systemToolboxes
    
    -- Developer tools from builtin toolboxes
    devTools <- readDeveloperToolsRegistrations tracer devToolboxes
    
    -- Lua tools from builtin toolboxes
    luaTools <- readLuaToolsRegistrations tracer luaToolboxes
    
    -- Skills tools from skill sources
    skillsStore <- loadSkillsFromSources skillSources
    let skillsTools = concatMap skillToToolRegistrations (allSkills skillsStore)
    
    -- Combine all
    let allTools = ioTools ++ bashTools ++ mcpTools ++ openApiTools ++ 
                   postgrestTools ++ sqliteTools ++ systemTools ++ 
                   devTools ++ luaTools ++ skillsTools
```

## Error Handling

### Wrong Arguments

A built-in tool answers a call with wrong arguments with one sentence: which
argument, what the tool expects there, and what kind of value came. The model
and a Lua script (`tools.call`) read the same sentence:

```
invalid arguments: missing argument 'what' (a string)
invalid arguments: argument 'limit': expected a whole number, but got a string: send the number without quotes
invalid arguments: argument 'with.topic': expected an object, {"tag": "Literal", "contents": <the value>} or {"tag": "Param", "contents": "<parameter name>"}
invalid arguments: there is no argument 'max_result', did you mean 'max_results'?
invalid arguments: the arguments are not valid JSON: they stop before the end, after 812 characters. Send them again, whole; shorter if they were long
```

- The value itself is never repeated: it can be long, or a secret.
- An argument the tool does not have is refused when it is a misspelling of one
  that is missing from the call. Any other is ignored, except by PostgREST
  tools, where an ignored filter would widen the request.
- `null` counts as leaving an optional argument out.
- Scripts (bash tools, skills) and MCP servers check their own arguments. See
  binary-tool.md (Argument Values).

A tool added to the library declares its arguments with
`System.Agents.Tools.Arguments` (`required`, `optional`, `checkArguments`), or
gets the check from its `ParamProperty` list with `registerIOScriptInLLM`.

### Bash Tool Errors

```haskell
data ToolboxError
    = ToolboxDirectoryNotFound FilePath
    | ScriptParseError FilePath String
    | ScriptExecutionError FilePath Int String
```

### MCP Errors

```haskell
data McpError
    = ProcessStartError Text
    | ProtocolError Text
    | ToolCallError Text
```

### OpenAPI Errors

```haskell
data OpenAPIError
    = SpecParseError String
    | SchemaResolutionError Text
    | ReferenceError RefPath
```

### System Toolbox Errors

```haskell
data QueryError
    = CapabilityNotEnabledError Text
    | SystemInfoError Text
    | FileNotFoundError FilePath
    | FileTooLargeError FilePath Int
    | UnsupportedFileTypeError FilePath Text
    | SessionStoreNotConfiguredError
    | SessionStoreUnreadableError Text
    | NoCurrentSessionError SessionIntrospectionScope
    | SessionNotFoundError Text
    | InvalidSessionIdError Text
    | SessionAccessDeniedError Text SessionIntrospectionScope
    | MissingParameterError Text
    | CommandRefusedError Text
    | InvalidFilterOutputError Text
```

### Developer Toolbox Errors

```haskell
data DeveloperToolError
    = CapabilityNotEnabledError Text
    | ValidationError Text
    | FileExistsError FilePath
    | InvalidTemplateError Text
    | InvalidRangeError Text
    | RangeOutOfBoundsError Text
    | PermissionError Text
    | PatchValidationError PatchError
    | SessionNotFoundError Text
    | SessionExpiredError Text
    | SessionAlreadyCommittedError Text
    | RangeOverlapError Text
```

### Patch Errors

```haskell
data PatchError
    = PatchParseError Text
    | PatchContextMismatch
        { patchMismatchLine :: Int
        , patchMismatchMessage :: Text
        , patchMismatchExpected :: [Text]
        , patchMismatchActual :: [Text]
        }
    | PatchHunkOverlap Int Int
    | PatchFileNotFound FilePath
    | PatchInvalidLineNumber Int
```

### Validation Errors

```haskell
data ValidationError = ValidationError
    { errorPath :: Text
    , errorMessage :: Text
    }
```

### Portal Errors

```haskell
data PortalError
    = PortalToolNotFound Text
    | PortalToolNotAllowed Text [Text]
    | PortalInvalidArguments Text
    | PortalExecutionError Text
```

## Best Practices

1. **Idempotency**: Tools should be safe to call multiple times
2. **Clear descriptions**: Help the LLM understand when to use each tool
3. **Validation**: Validate inputs before execution
4. **Timeouts**: Set reasonable timeouts for external calls
5. **Logging**: Use the tracer for observability
6. **Error messages**: Return clear error messages for LLM consumption
7. **Parameter naming**: Use descriptive parameter names
8. **Required vs Optional**: Mark truly required parameters as required
9. **Progressive disclosure**: Use Skills for complex tool suites
10. **Portal safety**: Always whitelist tools for portal access
11. **Recursive agents**: When using LRM pattern, set appropriate maxDepth to prevent infinite recursion
12. **Lua security**: Always specify AllowedTools, FileSandbox, and AllowedHosts - empty means no access (a denylist `HttpMode` opens the network to everything but `DeniedHosts`)
13. **Media output**: Declare `output-media-type` for tools that produce binary content
14. **Mixed responses**: Use `MixedResponse` for rich multi-modal tool outputs
15. **File range operations**: Use `read-file-range` and `write-file-range` for precise file editing rather than reading/writing entire files
16. **Line numbers**: When using `read-file-range`, the output includes line numbers to help LLMs understand file structure
17. **Range formatting**: Always use 1-based line numbers for ranges (e.g., "1-10" for lines 1 through 10)
18. **Atomic file edits**: For complex multi-range edits, use `write-file-range` with contentBlocks array
19. **Patch for context validation**: Use `patch-file` when context validation is needed before applying changes
20. **Session introspection**: Enable session introspection capabilities in SystemToolbox for cross-session analysis
21. **File sandbox configuration**: Always configure `FileSandbox` for SystemToolbox (attach-file), DeveloperToolbox (read/write/patch), and LuaToolbox (fs module)
22. **Secure by default**: The default file sandbox denies all access (`AlwaysDeny`). Explicitly configure allowed paths.
23. **Path canonicalization**: The file sandbox canonicalizes all paths, so predicates apply to resolved paths (not symlink paths)
24. **Multi-turn edit sessions**: Use `commit: false` for staging multiple edits, then `commit: true` to finalize
25. **Optimistic locking**: Use `expected_snapshot_ref` to prevent conflicts when multiple agents edit the same file
26. **Rich patch errors**: Patch context mismatches now include expected/actual lines for easier debugging
27. **Command filtering**: Use `CommandFilter` in SystemToolbox to control arbitrary command execution

## Example: Complete Tool Configuration

```json
{
  "slug": "file-agent",
  "apiKeyId": "openai",
  "flavor": "openai",
  "modelUrl": "https://api.openai.com/v1",
  "modelName": "gpt-4o",
  "announce": "A file management assistant with vision",
  "systemPrompt": ["You help users manage and analyze files."],
  "toolDirectory": "tools",
  "bashToolboxes": [
    {"tag": "FileSystemDirectory", "contents": {"Path": "./extra-tools"}}
  ],
  "mcpServers": [
    {
      "tag": "McpSimpleBinary",
      "contents": {
        "name": "filesystem",
        "executable": "/usr/bin/mcp-filesystem",
        "args": ["--root", "/home/user"]
      }
    }
  ],
  "openApiToolboxes": [
    {
      "tag": "OpenAPIServer",
      "contents": {
        "SpecUrl": "https://api.github.com/openapi.json",
        "BaseUrl": "https://api.github.com",
        "Token": "${GITHUB_TOKEN}"
      }
    }
  ],
  "postgrestToolboxes": [
    {
      "tag": "PostgRESTServer",
      "contents": {
        "SpecUrl": "http://localhost:3000/",
        "BaseUrl": "http://localhost:3000"
      }
    }
  ],
  "builtinToolboxes": [
    {
      "tag": "SqliteToolbox",
      "contents": {
        "Name": "analytics",
        "Description": "Analytics database",
        "Versioning": {"tag": "SqliteReadOnly", "path": "./analytics.db"}
      }
    },
    {
      "tag": "SystemToolbox",
      "contents": {
        "Name": "system",
        "Description": "System context and session memory",
        "Capabilities": ["date", "hostname", "working-directory", "attach-file", "list-directory", "execute-command", "list-sessions", "search-sessions"],
        "EnvVarFilter": null,
        "SessionIntrospectionScope": "subtree",
        "SessionIntrospectionMaxResults": 50,
        "SessionIntrospectionIncludeToolOutputs": false,
        "FileSandbox": {
          "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./project"},
          "fsbMaxFileSize": 52428800,
          "fsbName": "system-sandbox"
        },
        "CommandFilter": "/path/to/approval-script.sh"
      }
    },
    {
      "tag": "DeveloperToolbox",
      "contents": {
        "Name": "dev",
        "Description": "Development utilities",
        "Capabilities": ["show-spec", "validate-agent", "create-agent", "create-tool", "read-file-range", "write-file-range", "patch-file"],
        "FileSandbox": {
          "fsbPredicate": {
            "tag": "Any",
            "contents": [
              {"tag": "DirectoryRecursive", "contents": "./src"},
              {"tag": "DirectoryRecursive", "contents": "./test"},
              {"tag": "FileExactly", "contents": "./package.yaml"}
            ]
          },
          "fsbMaxFileSize": 10485760,
          "fsbName": "developer-sandbox"
        }
      }
    },
    {
      "tag": "LuaToolbox",
      "contents": {
        "Name": "lua",
        "Description": "Lua scripting tools",
        "MaxMemoryMB": 256,
        "MaxExecutionTimeSeconds": 300,
        "AllowedTools": ["bash_read_file", "sqlite_analytics_query", "system_system_attach_file"],
        "AllowedHosts": ["localhost"],
        "FileSandbox": {
          "fsbPredicate": {"tag": "DirectoryRecursive", "contents": "./scripts"},
          "fsbMaxFileSize": 10485760,
          "fsbName": "lua-sandbox"
        }
      }
    }
  ],
  "skillSources": [
    { "tag": "SkillDirectory", "contents": "./skills" }
  ],
  "extraAgents": [
    {"slug": "helper", "path": "./helper.json"}
  ]
}
```

## Related Modules

| Module | Purpose |
|--------|---------|
| `System.Agents.Media.Types` | Media types for multi-modal support |
| `System.Agents.Tools.Base` | Core tool types |
| `System.Agents.Tools.Context` | Tool execution context |
| `System.Agents.Tools.Bash` | Bash script execution |
| `System.Agents.Tools.BashToolbox` | Bash tool management |
| `System.Agents.Tools.McpToolbox` | MCP server integration |
| `System.Agents.Tools.OpenAPIToolbox` | OpenAPI conversion |
| `System.Agents.Tools.SqliteToolbox` | SQLite tools |
| `System.Agents.Tools.SystemToolbox` | System information, session introspection, command execution |
| `System.Agents.Tools.SystemToolbox.Directory` | Directory listing |
| `System.Agents.Tools.SystemToolbox.Execute` | Command execution |
| `System.Agents.Tools.DeveloperToolbox` | Development utilities, file editing |
| `System.Agents.Tools.DeveloperToolbox.Read` | File reading with sessions |
| `System.Agents.Tools.DeveloperToolbox.Write` | File writing with sessions |
| `System.Agents.Tools.DeveloperToolbox.Patch` | Patch application |
| `System.Agents.Tools.LuaToolbox` | Lua scripting |
| `System.Agents.Tools.Skills.Toolbox` | Skills system |
| `System.Agents.Tools.Skills.Types` | Skill types |
| `System.Agents.Tools.Validation` | Input validation |
| `System.Agents.ToolPortal` | Inter-tool communication |
| `System.Agents.ToolRegistration` | Tool registration |
| `System.Agents.ToolSchema` | Schema definitions |
| `System.Agents.FileSandbox` | File sandbox resource management |
| `System.Agents.FileSandbox.Predicate` | Path predicate DSL |
| `System.Agents.OS.Events` | OS event types for subcall visibility |

