{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

{- | Provides a sandboxed Lua interpreter for agent-scriptable tool orchestration with security hardening.

This module implements the Lua toolbox functionality with per-tool-call isolation:

* Each tool call creates a fresh, isolated Lua state
* Lua state is destroyed immediately after execution completes
* No persistent state between calls (use SQLite for persistence)
* Memory limits via a counting Lua allocator (see 'applyMemoryLimit')
* Time limit: the calling thread waits for the script and stops it (see "System.Agents.Tools.LuaToolbox.Stop")
* Error handling and stack trace capture
* Integration with the Tool Portal for calling other tools
* Standard library modules: json, text, time, fs, http, tools
* Comprehensive tool invocation tracing

Security Features:
* Maximum isolation: Each call starts from identical initial state
* Memory bounded: No accumulation of Lua heap across calls
* Secure by default: No way for call N to influence call N+1
* No deadlocks: No shared lock between parent and recursive sub-agent
* Path sandboxing with canonicalization (prevents symlink traversal)
* Host whitelisting for HTTP requests
* Tool whitelist enforcement
* Dangerous Lua functions removed (os.execute, io.popen, etc.)
* Empty whitelist = no access (secure defaults)

The toolbox is designed to be safe for LLM-generated code by:
* Removing dangerous standard library functions (os.execute, io.popen, etc.)
* Enforcing memory limits
* Enforcing execution time limits
* Providing only whitelisted tool access through the portal
* Sandboxing filesystem and HTTP access
* Tracing all tool calls for debugging and auditing

Standard library modules available to Lua scripts:

All modules are pre-registered as global variables and are also loadable
through the standard Lua @require@ function. Both access styles work:

* Direct global access: @json.encode@, @text.split@, @tools.list()@
* Idiomatic @require@: @local tools = require('tools')@

The available modules are:

* @json@: JSON encoding/decoding with @json.encode@ and @json.decode@
* @text@: UTF-8 string utilities (@text.split@, @text.find@, @text.trim@, etc.)
* @time@: Time functions (@time.now@, @time.sleep@, @time.format@, @time.diff@)
* @fs@: Sandboxed filesystem operations (@fs.read@, @fs.write@, @fs.list@, @fs.patch@, etc.)
* @http@: HTTP requests with host whitelisting (@http.get@, @http.post@, @http.request@)
* @tools@: Tool portal integration for calling other tools (@tools.call@, @tools.list@)

Example Lua script using modules:

> -- Modules are available as globals and via require()
>
> -- Read and parse a JSON file
> local data = json.decode(fs.read("/allowed/path/config.json"))
>
> -- Process text
> local parts = text.split(data.name, " ")
>
> -- Get current time
> local now = time.now()
> local formatted = time.format(now, "%Y-%m-%d")
>
> -- Call another tool through the portal
> local result = tools.call("bash", {command = "echo hello"})
> if result.status == "ok" then
>     print(result.output)
> end
>
> return {parts = parts, date = formatted}

== Migration from Persistent State

Scripts that relied on persistence across calls must use SQLite:

-- BEFORE (won't work now):
-- Call 1: users = { "alice" }
-- Call 2: return users[1]  -- Returns "alice"

-- AFTER (explicit persistence):
-- AFTER (explicit persistence):
-- json and tools are pre-loaded globals (require() also works)

-- Save
tools.call("sqlite_memory_query", {
    sql = "INSERT INTO state VALUES ('users', '" .. json.encode(users) .. "')"
})

-- Load
local result = tools.call("sqlite_memory_query", {
    sql = "SELECT value FROM state WHERE key = 'users'"
})
users = json.decode(result.output.rows[1][1])
-}
module System.Agents.Tools.LuaToolbox (
    -- * Core types
    Trace (..),
    Toolbox (..),
    ScriptError (..),
    ExecutionResult (..),
    scriptErrorMessage,

    -- * Module traces (union)
    LuaModuleTrace (..),

    -- * Initialization
    initializeToolbox,
    initializeToolboxWithModuleTracer,
    closeToolbox, -- ^ Deprecated: LuaToolbox is now stateless

    -- * Script execution
    executeScriptWithPortal,
    executeScriptWithin,
    maxPrintedBytes,

    -- * Sandbox configuration
    configureSandbox,
    applyMemoryLimit,
    closeLimitedState,

    -- * Module registration
    registerStandardModules,

    -- * Re-exported module traces for convenience
    module System.Agents.Tools.LuaToolbox.Modules.Fs,
    module System.Agents.Tools.LuaToolbox.Modules.Http,
    module System.Agents.Tools.LuaToolbox.Modules.Json,
    module System.Agents.Tools.LuaToolbox.Modules.Text,
    module System.Agents.Tools.LuaToolbox.Modules.Time,
    module System.Agents.Tools.LuaToolbox.Modules.Tools,
) where

import Control.Concurrent (forkIOWithUnmask, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, bracket_, mask_, onException, try)
import Control.Monad (forever, replicateM, void, when)
import qualified Data.Aeson as Aeson
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Foreign.C.Types (CInt (..), CSize (..))
import qualified HsLua as Lua
import System.Timeout (timeout)

import Prod.Tracer (Tracer (..), contramap, runTracer)

import System.Agents.Base (LuaToolboxDescription (..), defaultFileSandboxConfig, defaultMaxClientWaitSeconds, effectiveFileSandbox, luaToolboxEffectiveDeniedHosts, luaToolboxEffectiveHttpMode)
import System.Agents.Tools.Context (ClientAsk (..), ClientPortal (..), ClientRefusal (..), ToolExecutionContext (..), ToolPortal)
import System.Agents.Tools.ToolFs (toolFsFor)

-- Import standard library modules
import qualified System.Agents.Tools.LuaToolbox.Modules.Fs as FsMod
import qualified System.Agents.Tools.LuaToolbox.Modules.Http as HttpMod
import qualified System.Agents.Tools.LuaToolbox.Modules.Json as JsonMod
import qualified System.Agents.Tools.LuaToolbox.Modules.Text as TextMod
import qualified System.Agents.Tools.LuaToolbox.Modules.Time as TimeMod
import qualified System.Agents.Tools.LuaToolbox.Modules.Tools as ToolsMod
import System.Agents.Tools.LuaToolbox.Output (Output, maxPrintedBytes, newOutput, readOutput, registerOutput)
import System.Agents.Tools.LuaToolbox.Stop (Stop, boundedFs, hardenState, newStop, requestStop, withStopInstalled)
import System.Agents.Tools.LuaToolbox.Utils (luaToJsonValue, toName)

-- Re-export module traces
import System.Agents.Tools.LuaToolbox.Modules.Fs (FsTrace (..))
import System.Agents.Tools.LuaToolbox.Modules.Http (
    HttpConfig (..),
    HttpTrace (..),
 )
import System.Agents.Tools.LuaToolbox.Modules.Json (JsonTrace (..))
import System.Agents.Tools.LuaToolbox.Modules.Text (TextTrace (..))
import System.Agents.Tools.LuaToolbox.Modules.Time (TimeTrace (..))
import System.Agents.Tools.LuaToolbox.Modules.Tools (
    ToolsConfig (..),
    ToolsTrace (..),
 )

-------------------------------------------------------------------------------
-- Union of all module traces
-------------------------------------------------------------------------------

{- | Union of all possible Lua module traces.

This type represents all possible trace events from the LuaToolbox modules.
Calling modules can use this type to handle traces from any of the primitive
functions across all modules.

Example:
@
handleTrace :: LuaModuleTrace -> IO ()
handleTrace (FsTrace (FsReadTrace path result)) = putStrLn $ "Read: " ++ path
handleTrace (HttpTrace (HttpGetTrace url status _ _)) = putStrLn $ "GET: " ++ show url
handleTrace (ToolsTrace (ToolsCallTrace name args)) = putStrLn $ "Tool: " ++ show name
handleTrace _ = pure ()

moduleTracer :: Tracer IO LuaModuleTrace
moduleTracer = Tracer handleTrace

-- Use contramap to create sub-tracers:
let fsTracer = contramap FsTrace moduleTracer
    httpTracer = contramap HttpTrace moduleTracer
    toolsTracer = contramap ToolsTrace moduleTracer
@
-}
data LuaModuleTrace
    = FsTrace !FsMod.FsTrace
    | HttpTrace !HttpMod.HttpTrace
    | TimeTrace !TimeMod.TimeTrace
    | TextTrace !TextMod.TextTrace
    | JsonTrace !JsonMod.JsonTrace
    | ToolsTrace !ToolsMod.ToolsTrace
    deriving (Show, Eq)

-------------------------------------------------------------------------------
-- Core Types
-------------------------------------------------------------------------------

{- | Trace events for monitoring Lua toolbox operations.

These events allow tracking of:
* Lua state initialization and cleanup
* Script execution progress
* Sandbox violations (memory, timeout)
* Errors during execution
-}
data Trace
    = -- | Lua state initialized
      StateInitializedTrace !Text.Text
    | -- | Lua state closed
      StateClosedTrace
    | -- | Lua module registration
      ModuleRegistrationTrace LuaModuleTrace
    | -- | Script execution started (legacy, script name only)
      ScriptStartedTrace !Text.Text
    | -- | Script execution started with full script content
      ScriptExecutionStartTrace !Text.Text
    | -- | Script execution completed successfully
      ScriptCompletedTrace !NominalDiffTime
    | -- | Script execution completed with full details (script, result values, execution time)
      ScriptExecutionEndTrace !Text.Text ![Aeson.Value] !NominalDiffTime
    | -- | Script execution timed out
      ScriptTimeoutTrace !Int
    | -- | Memory limit exceeded
      MemoryLimitExceededTrace !Int
    | -- | Lua error during execution
      LuaErrorTrace !Text.Text
    | -- | Sandbox violation detected
      SandboxViolationTrace !Text.Text
    deriving (Show)

{- | Runtime configuration for a Lua toolbox.

The toolbox maintains only configuration - no persistent Lua state.
Each tool call creates a fresh, isolated Lua state that is destroyed
immediately after execution completes.

This design provides:
* Maximum isolation between calls
* Bounded memory usage (no accumulation across calls)
* No deadlocks with recursive agent calls
* Deterministic behavior (same inputs always produce same outputs)
-}
data Toolbox = Toolbox
    { toolboxConfig :: LuaToolboxDescription
    -- ^ Configuration for this toolbox
    , toolboxName :: Text.Text
    -- ^ Name of this toolbox instance
    }

-- | Errors that can occur during Lua script execution.
data ScriptError
    = -- | Lua syntax error or runtime error
      LuaRuntimeError ![Aeson.Value]
    | -- | Script exceeded maximum execution time
      TimeoutError !Int
    | -- | Script stopped because the client did not answer one of its calls, with the reason
      ClientWaitError !Text.Text
    | -- | Script exceeded memory limit
      MemoryError !Int
    | -- | Sandbox violation (attempted to access forbidden function)
      SandboxError !Text.Text
    | -- | Tool invocation error (through portal)
      ToolInvocationError !Text.Text
    | -- | Initialization error
      InitializationError !Text.Text
    deriving (Show, Eq)

{- | Result of executing a Lua script.

Contains:
* The values the script returned as JSON, in its order
* Execution time
* Optional trace information
-}
data ExecutionResult = ExecutionResult
    { resultValues :: [Aeson.Value]
    , resultExecutionTime :: NominalDiffTime
    }
    deriving (Show)

instance Aeson.ToJSON ExecutionResult where
    toJSON r =
        Aeson.object
            [ "values" Aeson..= resultValues r
            , "executionTime" Aeson..= resultExecutionTime r
            ]

-------------------------------------------------------------------------------
-- Initialization
-------------------------------------------------------------------------------

{- | Initialize a Lua toolbox from a description.

This function creates a stateless toolbox configuration. The actual Lua state
is created fresh for each tool call and destroyed immediately after execution.

Security configuration:
* fsAllowedPaths: whitelist for filesystem access (empty = no access)
* httpAllowedHosts: whitelist for HTTP hosts (empty = no access), or with
  HttpMode "denylist" every host except httpDeniedHosts
* luaToolboxAllowedTools: whitelist for tools (empty = no access)

Example:
@
result <- initializeToolbox tracer desc
case result of
    Left err -> putStrLn $ "Failed to initialize: " ++ err
    Right toolbox -> do
        -- Use toolbox for script execution
        result <- executeScriptWithPortal tracer toolbox script parentCtx portal
        -- ...
@
-}
initializeToolbox ::
    Tracer IO Trace ->
    LuaToolboxDescription ->
    IO (Either String Toolbox)
initializeToolbox tracer desc =
    initializeToolboxWithModuleTracer
        tracer
        desc

{- | Initialize a Lua toolbox with module tracing support.

This variant allows passing a tracer for module-level traces (fs, http, time, text, json, tools).
The tracer will receive 'LuaModuleTrace' events from all primitive functions
registered in the modules.

Example:
@
moduleTracer :: Tracer IO LuaModuleTrace
moduleTracer = Tracer $ \trace -> case trace of
    FsTrace t -> putStrLn $ "FS: " ++ show t
    HttpTrace t -> putStrLn $ "HTTP: " ++ show t
    ToolsTrace t -> putStrLn $ "TOOLS: " ++ show t
    _ -> pure ()

result <- initializeToolboxWithModuleTracer tracer moduleTracer desc
@
-}
initializeToolboxWithModuleTracer ::
    Tracer IO Trace ->
    LuaToolboxDescription ->
    IO (Either String Toolbox)
initializeToolboxWithModuleTracer tracer desc = do
    runTracer tracer (StateInitializedTrace desc.luaToolboxName)

    -- The toolbox is now stateless - just configuration
    -- Lua state is created fresh per call
    pure $
        Right
            Toolbox
                { toolboxConfig = desc
                , toolboxName = desc.luaToolboxName
                }

{- | Deprecated: closeToolbox is no longer needed since LuaToolbox is stateless.
Kept for backward compatibility with existing tests.
-}
{-# DEPRECATED closeToolbox "LuaToolbox is now stateless, closeToolbox is no longer needed and does nothing" #-}
closeToolbox :: Tracer IO Trace -> Toolbox -> IO ()
closeToolbox _tracer _toolbox = pure ()

{- | Register all standard library modules with tracing support and portal.

This variant includes the tools module with portal support.

The portal enables Lua scripts to call other tools through tools.call().

The parent context is passed through to enable OS integration field
propagation (World, EventQueue) for TUI visibility of nested subcalls.
-}
registerStandardModules ::
    Tracer IO LuaModuleTrace ->
    -- | What stops the script: the functions that wait obey it
    Stop ->
    Lua.State ->
    LuaToolboxDescription ->
    -- | Parent execution context for OS integration field propagation
    ToolExecutionContext ->
    ToolPortal ->
    IO ()
registerStandardModules moduleTracer stop lstate desc parentCtx portal = do
    -- Create individual module tracers using contramap
    let fsTracer = contramap FsTrace moduleTracer
    let httpTracer = contramap HttpTrace moduleTracer
    let timeTracer = contramap TimeTrace moduleTracer
    let textTracer = contramap TextTrace moduleTracer
    let jsonTracer = contramap JsonTrace moduleTracer
    let toolsTracer = contramap ToolsTrace moduleTracer

    -- Register json module
    JsonMod.registerJsonModule jsonTracer lstate

    -- Register text module
    TextMod.registerTextModule textTracer lstate

    -- Register time module
    TimeMod.registerTimeModule timeTracer stop lstate

    -- Register fs module with unified sandbox
    -- Security: uses the unified FileSandbox with predicate-based access control
    let fsSandboxConfig = effectiveFileSandbox defaultFileSandboxConfig (luaToolboxFileSandbox desc)
    -- @todos/session-sandbox.md@ §9: the files of the session's sandbox
    -- when it has one
    fs <- boundedFs stop <$> toolFsFor parentCtx.ctxSessionSandbox
    FsMod.registerFsModule
        fsTracer
        fs
        lstate
        fsSandboxConfig

    -- Register http module with sandboxing
    -- Security: in allowlist mode (the default) empty allowedHosts means NO
    -- network access; deniedHosts are refused in both modes
    HttpMod.registerHttpModule
        httpTracer
        stop
        lstate
        HttpMod.HttpConfig
            { HttpMod.httpMode = luaToolboxEffectiveHttpMode desc
            , HttpMod.httpAllowedHosts = desc.luaToolboxAllowedHosts
            , HttpMod.httpDeniedHosts = luaToolboxEffectiveDeniedHosts desc
            }

    -- Register tools module with portal
    -- Security: empty allowedTools means NO tool access
    -- Pass parent context for OS field propagation
    ToolsMod.registerToolsModule
        toolsTracer
        stop
        lstate
        ToolsMod.ToolsConfig
            { ToolsMod.toolsAllowedTools = desc.luaToolboxAllowedTools
            }
        parentCtx
        portal

    -- Make built-in modules available through require() as well as globals.
    -- This allows LLM-generated scripts to use the idiomatic Lua pattern:
    --   local tools = require('tools')
    -- while still supporting direct global access:
    --   tools.list()
    registerModulesAsRequireable
        lstate
        ["json", "text", "time", "fs", "http", "tools"]
-- Sandbox Configuration
-------------------------------------------------------------------------------

-- | Convert StackIndex to Int
stackIndexToInt :: Lua.StackIndex -> Int
stackIndexToInt (Lua.StackIndex n) = fromIntegral n
{- | Seed @package.loaded@ for the built-in modules so that @require@ works.

Each module is already registered as a global table (e.g. @tools@, @json@).
This function additionally sets @package.loaded[name] = _G[name]@, which makes
Lua's @require@ return the module table instead of failing with
"module not found".

This supports both styles of module access:

* Direct global access (no @require@):
  > return tools.list()
* Idiomatic Lua @require@:
  > local tools = require('tools')
  > return tools.list()

External modules remain blocked because @package.path@ and @package.cpath@
are empty and @package.preload@ is cleared by 'configurePackagePath'.
-}
registerModulesAsRequireable :: Lua.State -> [Text.Text] -> IO ()
registerModulesAsRequireable lstate moduleNames =
    Lua.runWith lstate $ mapM_ registerRequireable moduleNames
  where
    registerRequireable :: Text.Text -> Lua.Lua ()
    registerRequireable name = do
        -- _G.package.loaded[name] = _G[name]
        _ <- Lua.getglobal (Lua.Name "package")
        Lua.pushName "loaded"
        _ <- Lua.gettable (Lua.nthTop 2)
        Lua.pushstring (Text.encodeUtf8 name)
        _ <- Lua.getglobal (toName name)
        Lua.settable (Lua.nthTop 3)
        Lua.pop 2

-------------------------------------------------------------------------------
-- Sandbox Configuration
-------------------------------------------------------------------------------

{- | Configure the Lua sandbox by removing dangerous functions.

This removes access to:
* os.execute - could execute arbitrary shell commands
* os.remove - could delete files
* os.rename - could move files
* io.popen - could execute shell commands
* io.open, io.lines, io.input, io.output - could reach files outside the
  sandbox, and block on a named pipe
* io.read, io.stdin - could wait for the process's input
* loadfile/dofile - could load arbitrary Lua files
* package.loadlib, package.searchpath, package.searchers - could load native
  libraries and files
* debug, but for traceback and getinfo - could remove the hook of the time
  limit ('debug.sethook')

The safe subset includes:
* Basic types and operators
* String manipulation (string library)
* Table manipulation (table library)
* Math functions (math library)
* Coroutine support (coroutine library)
* Error handling (pcall, xpcall)
* Basic io (print, io.write, tostring, tonumber, etc.); when a script runs,
  what these print is kept for the result ('registerOutput')

'hardenState' then replaces the functions that could outlast the time limit.

Note: The 'require' function is kept available but will not work for
loading external modules since package.path is empty. Our pre-registered
modules (json, text, time, fs, http, tools) are available as globals.
-}
configureSandbox :: Lua.State -> IO ()
configureSandbox lstate = Lua.runWith lstate $ do
    Lua.openlibs -- First load all standard libraries

    -- Then remove dangerous functions from global namespace
    removeGlobals
        [ "dofile"
        , "loadfile"
        ]

    -- Remove dangerous functions from 'os' table
    withTable "os" $
        removeFields
            [ "execute"
            , "remove"
            , "rename"
            , "exit"
            , "setlocale"
            , "getenv" -- could leak sensitive environment variables
            ]

    -- Remove dangerous functions from 'io' table
    withTable "io" $
        removeFields
            [ "popen"
            , "open"
            , "tmpfile"
            , "lines"
            , "input"
            , "output"
            , "read"
            , "stdin"
            ]

    withTable "debug" $
        removeFields
            [ "debug"
            , "gethook"
            , "getlocal"
            , "getmetatable"
            , "getregistry"
            , "getupvalue"
            , "getuservalue"
            , "setcstacklimit"
            , "sethook"
            , "setlocal"
            , "setmetatable"
            , "setupvalue"
            , "setuservalue"
            , "upvalueid"
            , "upvaluejoin"
            ]

    -- Configure package.path to prevent loading external Lua files
    -- Our built-in modules are registered as globals and in package.loaded
    configurePackagePath

    Lua.liftIO $ hardenState lstate
  where
    removeGlobals :: [Text.Text] -> Lua.Lua ()
    removeGlobals names = mapM_ removeGlobal names

    removeGlobal :: Text.Text -> Lua.Lua ()
    removeGlobal name = do
        Lua.pushglobaltable
        Lua.pushName (toName name)
        Lua.pushnil
        Lua.settable (Lua.nthTop 3)
        Lua.pop 1

    withTable :: Text.Text -> Lua.Lua () -> Lua.Lua ()
    withTable name action = do
        ty <- Lua.getglobal (toName name)
        if ty == Lua.TypeNil
            then Lua.pop 1 -- pop nil, nothing to do
            else do
                action
                Lua.pop 1

    removeFields :: [Text.Text] -> Lua.Lua ()
    removeFields names = mapM_ removeField names

    removeField :: Text.Text -> Lua.Lua ()
    removeField name = do
        Lua.pushName (toName name)
        Lua.pushnil
        Lua.settable (Lua.nthTop 3)

{- | Configure package.path to prevent loading external Lua files.

We keep the 'require' function for our built-in modules,
but set package.path and package.cpath to empty strings to
prevent loading external files.

The preload table is cleared to prevent loading of external C modules.
Our built-in modules are later registered in package.loaded by
'registerModulesAsRequireable', so @require('tools')@, @require('json')@,
etc. still return the module tables.
-}
configurePackagePath :: Lua.Lua ()
configurePackagePath = do
    -- Set package.path to empty to prevent loading external Lua files
    _ <- Lua.getglobal (Lua.Name "package")
    Lua.pushName "path"
    Lua.pushstring ""
    Lua.settable (Lua.nthTop 3)

    -- Set package.cpath to empty to prevent loading C modules
    Lua.pushName "cpath"
    Lua.pushstring ""
    Lua.settable (Lua.nthTop 3)

    -- Clear package.preload to prevent preloaded C modules
    Lua.pushName "preload"
    Lua.newtable
    Lua.settable (Lua.nthTop 3)

    -- A script can set path and cpath again: nothing must read them
    Lua.pushName "searchers"
    Lua.newtable
    Lua.settable (Lua.nthTop 3)
    mapM_
        (\name -> Lua.pushName name >> Lua.pushnil >> Lua.settable (Lua.nthTop 3))
        ["loadlib", "searchpath"]

    Lua.pop 1

{- | Apply a memory limit to the Lua state.

Installs an allocator that counts the bytes the state holds and refuses to
grow past the limit, given in megabytes. The state's own baseline (standard
libraries, modules) counts towards the limit.

The limit only bites while a script runs under 'executeScriptWithPortal':
a refused allocation is a Lua memory error, which is only safe to raise
inside the protected call that runs the script. A script that allocates
past the limit fails with 'MemoryError'.

Allocations made by Haskell functions on behalf of the script (@fs.read@,
@json.decode@, ...) cannot be refused where they happen; they are counted,
and the script fails as soon as such a function returns over the limit.

A state with a limit should be closed with 'closeLimitedState' so that the
allocator's bookkeeping is released.
-}
applyMemoryLimit :: Lua.State -> Int -> IO ()
applyMemoryLimit lstate maxMB = do
    let maxBytes = fromIntegral (max 0 maxMB) * 1024 * 1024 :: CSize
    ok <- c_memlimit_install lstate maxBytes
    when (ok == 0) $
        ioError (userError "LuaToolbox: could not install the memory limit")

-- | Close a Lua state, releasing the memory-limit bookkeeping if it has any.
closeLimitedState :: Lua.State -> IO ()
closeLimitedState = c_memlimit_close

-- | Run an action with the memory limit enforced (no-op without a limit).
withMemoryLimitEnforced :: Lua.State -> Lua.Lua a -> Lua.Lua a
withMemoryLimitEnforced lstate action = do
    Lua.liftIO $ c_memlimit_enforce lstate 1
    res <- action
    Lua.liftIO $ c_memlimit_enforce lstate 0
    pure res

-- | Whether an allocation was refused on this state because of the limit.
memoryLimitExceeded :: Lua.State -> IO Bool
memoryLimitExceeded lstate = (/= 0) <$> c_memlimit_exceeded lstate

foreign import ccall unsafe "agents_memlimit_install"
    c_memlimit_install :: Lua.State -> CSize -> IO CInt

foreign import ccall unsafe "agents_memlimit_enforce"
    c_memlimit_enforce :: Lua.State -> CInt -> IO ()

foreign import ccall unsafe "agents_memlimit_exceeded"
    c_memlimit_exceeded :: Lua.State -> IO CInt

-- Closing runs finalizers, which may call back into Haskell.
foreign import ccall safe "agents_memlimit_close"
    c_memlimit_close :: Lua.State -> IO ()

{- | A message for a script error, fit to show to the script's author.

The limits have a dedicated wording; the others keep their 'Show' form, which
callers already relied on.
-}
scriptErrorMessage :: ScriptError -> Text.Text
scriptErrorMessage (MemoryError maxMB) =
    "Lua script exceeded the memory limit of " <> Text.pack (show maxMB) <> " MB"
scriptErrorMessage (TimeoutError seconds) =
    "Lua script exceeded the time limit of " <> Text.pack (show seconds) <> " s"
scriptErrorMessage (ClientWaitError why) = why
scriptErrorMessage err = Text.pack (show err)

-------------------------------------------------------------------------------
-- Script Execution
-------------------------------------------------------------------------------

{- | Execute a Lua script with access to the tool portal.

This is the full execution function that:
1. Creates a fresh Lua state using bracket pattern
2. Configures the sandbox (removes dangerous functions)
3. Registers standard library modules (json, text, time, fs, http) with security settings
4. Sets up the tools module with the portal and tracer
5. Executes the script with the portal available
6. Handles timeouts and memory limits
7. Provides detailed error information
8. Traces all tool invocations
9. Cleans up the Lua state automatically after execution

The portal is exposed to Lua through the 'tools' module, which provides
functions like tools.call().

The parent context is passed through to enable OS integration field
propagation (World, EventQueue) for TUI visibility of nested subcalls.
This is essential for sub-agent calls initiated from Lua scripts to be
visible in the TUI.

This function provides maximum isolation:
* Each call starts from identical initial state
* No memory accumulation across calls
* No way for call N to influence call N+1
* No shared locks (safe for recursive agent calls)

Note: Modules (json, text, time, fs, http, tools) are available as
global variables and through @require@ (e.g., @require('tools')@).

What the script printed is dropped: 'executeScriptWithin' gives it.
-}
executeScriptWithPortal ::
    Tracer IO Trace ->
    Toolbox ->
    -- | Lua script source
    Text.Text ->
    -- | Parent execution context for OS integration field propagation
    ToolExecutionContext ->
    -- | Tool portal for calling other tools
    ToolPortal ->
    IO (Either ScriptError ExecutionResult)
executeScriptWithPortal tracer toolbox script parentCtx portal =
    fst <$> executeScriptWithin tracer toolbox Nothing script parentCtx portal

{- | 'executeScriptWithPortal' with a time limit for this call, in seconds. It
can only lower the toolbox's own. Also gives what the script printed, if
anything, whether it failed or not (see 'maxPrintedBytes').

The script runs in a thread of its own, which this one waits for. At the limit,
or when this thread is cancelled, the script is stopped: see
"System.Agents.Tools.LuaToolbox.Stop". A script in a long C call that does not
look at the stop (sorting millions of numbers) ends after that call; the
answer does not wait for it longer than 'stopGraceMicros'.
-}
executeScriptWithin ::
    Tracer IO Trace ->
    Toolbox ->
    -- | Time limit of this call, in seconds
    Maybe Int ->
    -- | Lua script source
    Text.Text ->
    ToolExecutionContext ->
    ToolPortal ->
    IO (Either ScriptError ExecutionResult, Maybe Text.Text)
executeScriptWithin tracer toolbox callLimit script parentCtx portal = do
    startTime <- getCurrentTime
    clock <- ScriptClock <$> newTVarIO False <*> newTVarIO 0 <*> newTVarIO Nothing
    let desc = toolboxConfig toolbox
    let toolboxLimit = max 0 desc.luaToolboxMaxExecutionTimeSeconds
    let maxTime = maybe toolboxLimit (max 0 . min toolboxLimit) callLimit
    let maxMemory = desc.luaToolboxMaxMemoryMB

    -- Trace script execution start with full script content
    runTracer tracer (ScriptExecutionStartTrace script)

    -- The tools the script calls learn when it will be stopped, so a
    -- blocking one (io_helpers wait) can refuse to outlast it.
    let scriptDeadline = addUTCTime (fromIntegral maxTime) startTime
        portalCtx =
            parentCtx
                { ctxDeadline = Just (maybe scriptDeadline (min scriptDeadline) (ctxDeadline parentCtx))
                , ctxClientPortal = fmap (waitingFor clock) (ctxClientPortal parentCtx)
                }
        -- The same moment, later by what the script waited for the client.
        shiftedPortal mCtx toolCall = do
            waited <- readTVarIO clock.clockWaited
            portal (fmap (\c -> c{ctxDeadline = addUTCTime waited <$> ctxDeadline c}) mCtx) toolCall
        waitingFor c inner =
            inner
                { cpAsk = \question -> do
                    answer <- pausing c (cpAsk inner question{caMaxWait = fromIntegral (max 1 (fromMaybe defaultMaxClientWaitSeconds desc.luaToolboxMaxClientWaitSeconds))})
                    case answer of
                        Left (ClientSilent why) -> do
                            atomically (writeTVar c.clockGivenUp (Just why))
                            -- Until this thread is ended with the script.
                            forever (threadDelay 60000000)
                        _ -> pure answer
                }

    -- Execute with a fresh Lua state, in a thread this one can give up on
    stop <- newStop
    output <- newOutput
    done <- newEmptyTMVarIO
    let runScript =
            withStopInstalled stop $ \newState ->
                bracket
                    (createFreshState tracer desc portalCtx shiftedPortal stop output newState)
                    (destroyState tracer)
                    (\lstate -> executeScriptInternal lstate script maxMemory)
        stopScript = do
            requestStop stop
            void $ timeout stopGraceMicros (atomically (readTMVar done))
    outcome <- mask_ $ do
        _ <- forkIOWithUnmask $ \unmask -> try (unmask runScript) >>= atomically . putTMVar done
        ended <- awaitScript clock startTime (fromIntegral maxTime) (readTMVar done) `onException` stopScript
        either (const stopScript) (const (pure ())) ended
        pure ended
    result <- case outcome of
        Right res -> pure res
        Left (Just why) -> pure $ Right $ Left $ ClientWaitError why
        Left Nothing -> do
            runTracer tracer (ScriptTimeoutTrace maxTime)
            pure $ Right $ Left $ TimeoutError maxTime

    printed <- readOutput output
    endTime <- getCurrentTime
    let execTime = diffUTCTime endTime startTime

    fmap (,printed) $ case result of
        Left (e :: SomeException) -> do
            let errMsg = "Execution failed: " <> Text.pack (show e)
            runTracer tracer (LuaErrorTrace errMsg)
            pure $ Left $ LuaRuntimeError [Aeson.String errMsg]
        Right execResult -> do
            case execResult of
                Left err -> do
                    case err of
                        MemoryError mb -> runTracer tracer (MemoryLimitExceededTrace mb)
                        _ -> pure ()
                    runTracer tracer (LuaErrorTrace (Text.pack $ show err))
                    pure $ Left err
                Right val -> do
                    runTracer tracer (ScriptExecutionEndTrace script val execTime)
                    pure $
                        Right
                            ExecutionResult
                                { resultValues = val
                                , resultExecutionTime = execTime
                                }

-- | The time a script has, which stands still while the client has a call of it.
data ScriptClock = ScriptClock
    { clockPaused :: TVar Bool
    , clockWaited :: TVar NominalDiffTime
    -- ^ How long it stood still so far.
    , clockGivenUp :: TVar (Maybe Text.Text)
    -- ^ Why the script is to be stopped, when the client did not answer.
    }

-- | Run an action with the clock standing still.
pausing :: ScriptClock -> IO a -> IO a
pausing clock action = do
    since <- getCurrentTime
    bracket_ (atomically (writeTVar clock.clockPaused True)) (resume since) action
  where
    resume since = do
        now <- getCurrentTime
        atomically $ do
            modifyTVar' clock.clockWaited (+ diffUTCTime now since)
            writeTVar clock.clockPaused False

{- | Wait for the script to end, for as long as its time lasts. 'Left' when it
is to be stopped: its time is up, or for the reason given.
-}
awaitScript :: ScriptClock -> UTCTime -> NominalDiffTime -> STM a -> IO (Either (Maybe Text.Text) a)
awaitScript clock start allowed ended = do
    waited <- readTVarIO clock.clockWaited
    now <- getCurrentTime
    timer <- registerDelay (max 0 (ceiling (min 1e12 (realToFrac (allowed + waited - diffUTCTime now start) * 1000000 :: Double))))
    next <-
        atomically $
            (Just . Right <$> ended)
                `orElse` (readTVar clock.clockGivenUp >>= maybe retry (pure . Just . Left . Just))
                `orElse` do
                    paused <- readTVar clock.clockPaused
                    up <- readTVar timer
                    check (up && not paused)
                    waited' <- readTVar clock.clockWaited
                    pure (if waited' == waited then Just (Left Nothing) else Nothing)
    maybe (awaitScript clock start allowed ended) pure next

{- | How long to wait for a script to be gone once it was stopped. It takes a
moment, but for a tool that is slow to end or a long C call.
-}
stopGraceMicros :: Int
stopGraceMicros = 2000000

{- | Create a fresh Lua state with sandbox and modules configured.

The parent context is passed through to registerStandardModules for
OS integration field propagation.
-}
createFreshState ::
    Tracer IO Trace ->
    LuaToolboxDescription ->
    -- | Parent execution context for OS integration field propagation
    ToolExecutionContext ->
    ToolPortal ->
    -- | What stops the script
    Stop ->
    -- | Where it prints
    Output ->
    -- | Makes a state that obeys it
    IO Lua.State ->
    IO Lua.State
createFreshState tracer desc parentCtx portal stop output newState = do
    -- Create fresh Lua state
    lstate <- newState

    -- Configure sandbox
    configureSandbox lstate
    registerOutput output lstate

    -- Set up memory limit if configured
    when (desc.luaToolboxMaxMemoryMB > 0) $
        applyMemoryLimit lstate desc.luaToolboxMaxMemoryMB

    -- Register standard modules with parent context for OS field propagation
    registerStandardModules
        (contramap ModuleRegistrationTrace tracer)
        stop
        lstate
        desc
        parentCtx
        portal

    pure lstate

-- | Destroy a Lua state and release its resources.
destroyState :: Tracer IO Trace -> Lua.State -> IO ()
destroyState tracer lstate = do
    closeLimitedState lstate
    runTracer tracer StateClosedTrace

-- | Internal execution function that runs in the context of a fresh Lua state.
executeScriptInternal ::
    Lua.State ->
    Text.Text ->
    -- | Memory limit in megabytes (reported when the limit is hit)
    Int ->
    IO (Either ScriptError [Aeson.Value])
executeScriptInternal lstate script maxMemory =
    Lua.runWith lstate $ do
        -- Load the script
        let scriptBS = Text.encodeUtf8 script
        status <- Lua.loadbuffer scriptBS (toName "=user")
        if status /= Lua.OK
            then Left . LuaRuntimeError <$> popValues
            else do
                -- Execute the loaded chunk with regular pcall (no traceback)
                -- The memory limit is only enforced inside this pcall
                execStatus <-
                    withMemoryLimitEnforced lstate $
                        Lua.pcall 0 Lua.multret Nothing
                values <- popValues
                if execStatus == Lua.OK
                    then pure $ Right values
                    else do
                        limitHit <- Lua.liftIO $ memoryLimitExceeded lstate
                        pure $
                            Left $
                                if execStatus == Lua.ErrMem || (limitHit && any isMemoryMessage values)
                                    then MemoryError maxMemory
                                    else LuaRuntimeError values
  where
    -- Everything on the stack, as JSON. The last value is on top
    popValues :: Lua.Lua [Aeson.Value]
    popValues = do
        nrets <- Lua.gettop
        reverse <$> replicateM (stackIndexToInt nrets) luaToJsonValue

    -- Lua's own memory error, possibly re-raised by the script with a position
    isMemoryMessage :: Aeson.Value -> Bool
    isMemoryMessage (Aeson.String msg) = "not enough memory" `Text.isInfixOf` msg
    isMemoryMessage _ = False
