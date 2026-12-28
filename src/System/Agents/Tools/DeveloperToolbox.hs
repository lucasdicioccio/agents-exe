{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-name-shadowing #-}

{- | Provides a runtime for developer tools.

This module implements the developer toolbox functionality, providing tools
for:

* Accessing specification documentation
* Validating agent configurations
* Creating agent configurations
* Creating tool scripts
* Reading specific line ranges from a file
* Writing to specific line ranges in files
* Applying unified diff patches to files
* Restoring files from snapshots
* Getting comprehensive help documentation
* Listing directory contents with metadata
* Traversing directory trees with scope enforcement
* Searching a file or directory tree for the lines matching a pattern

These tools help developers write and validate agents and tools.

The patch-file capability provides atomic, context-aware file modifications
using unified diff format, addressing the fragility issues of write-file-range
when making multiple edits.

Snapshot references are automatically recorded by write-file-range and
patch-file, enabling rollback via restore-file using the returned MD5 hash.

The help capability returns comprehensive documentation for all enabled
capabilities, providing detailed parameter descriptions and usage examples.
-}
module System.Agents.Tools.DeveloperToolbox (
    -- * Core types
    Trace (..),
    Toolbox (..),
    ToolDescription (..),
    DeveloperToolError (..),
    ValidationResult (..),
    AgentValidationResult (..),
    CreateResult (..),
    ReadFileRangeResult (..),
    WriteFileRangeResult (..),
    RangeEditResult (..),
    PatchResult (..),
    PatchError (..),
    Hunk (..),
    HunkSegment (..),
    DirectoryListingResult (..),
    SearchResult (..),
    RangeSpec (..),
    AgentOverrides (..),
    ToolConfig (..),
    ScriptArg (..),
    Snapshot (..),
    SnapshotRef (..),
    SnapshotStore,
    RestoreResult (..),
    defaultAgentOverrides,
    makeSnapshot,
    emptySnapshotStore,

    -- * Initialization
    initializeToolbox,

    -- * Tool execution
    executeShowSpec,
    executeValidateAgent,
    executeCreateAgent,
    executeCreateTool,
    executeReadFileRange,
    executeReadFileRangeWith,
    WholeReadCap (..),
    defaultWholeReadMaxLines,
    defaultWholeReadMaxBytes,
    toolboxWholeReadCap,
    executeWriteFileRange,
    executeWriteFileRangeWith,
    executePatchFile,
    executeRestoreFile,
    executeHelp,
    executeListDirectory,
    executeTraverseDirectory,
    executeBuildCommand,
    executeSearchFiles,
    parseSearchParams,
    SearchOptions (..),
    defaultSearchOptions,
    defaultSearchMaxResults,
    maxSearchMaxResults,

    -- * Checking a call's arguments
    checkDeveloperArguments,
    developerErrorText,

    -- * Capability info
    getCapabilityInfo,
    capabilityToName,
    capabilityFromName,
    disabledCapability,

    -- * Range parsing
    parseRanges,
    parseRangePart,
    parsePositiveInt,

    -- * Patch parsing and validation
    parseUnifiedDiff,
    validateHunk,
    validateAllHunks,
    locateHunk,
    locateAllHunks,
    HunkLocation (..),
    applyHunk,

    -- * Config-based template functions (exposed for testing)
    makeToolTemplateFromConfig,
    makeBashToolTemplateFromConfig,
    makePythonToolTemplateFromConfig,
    makeHaskellToolTemplateFromConfig,
    mergeAgentWithOverrides,
    mergeToolConfig,
    agentFromOverrides,

    -- * Read file range helpers (exposed for testing)
    extractLines,
    extractRange,
    formatLineWithNumber,

    -- * Help text generation
    buildHelpText,

    -- * Default configuration
    defaultDeveloperToolboxDescription,

    -- * Re-exports from Types (includes DeveloperToolCapability from Base)
    DeveloperToolCapability (..),
) where

-- Re-export all types
import System.Agents.Tools.DeveloperToolbox.Types

-- Re-export initialization
import System.Agents.Tools.DeveloperToolbox.Init

-- Re-export capability execution functions

import System.Agents.Tools.DeveloperToolbox.Arguments
import System.Agents.Tools.DeveloperToolbox.Create
import System.Agents.Tools.DeveloperToolbox.BuildCommand
import System.Agents.Tools.DeveloperToolbox.Directory
import System.Agents.Tools.DeveloperToolbox.Help
import System.Agents.Tools.DeveloperToolbox.Patch
import System.Agents.Tools.DeveloperToolbox.Read
import System.Agents.Tools.DeveloperToolbox.Restore
import System.Agents.Tools.DeveloperToolbox.Search
import System.Agents.Tools.DeveloperToolbox.Spec
import System.Agents.Tools.DeveloperToolbox.Validate
import System.Agents.Tools.DeveloperToolbox.Write

-- Re-export capabilities info
import System.Agents.Tools.DeveloperToolbox.Capabilities

-- Re-export range parsing
import System.Agents.Tools.DeveloperToolbox.Range

-- Re-export templates
import System.Agents.Tools.DeveloperToolbox.Templates

