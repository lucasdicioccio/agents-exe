{-# LANGUAGE OverloadedStrings #-}

{- |
Help capability for the DeveloperToolbox.

This module provides comprehensive documentation for all developer
toolbox capabilities, returned as a formatted text response.
-}
module System.Agents.Tools.DeveloperToolbox.Help (
    executeHelp,
    buildHelpText,
) where

import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Base (DeveloperToolCapability (..))
import System.Agents.Tools.DeveloperToolbox.Types (
    DeveloperToolError (..),
    Toolbox (..),
 )

{- | Execute the help capability.

Returns comprehensive documentation for all developer toolbox capabilities,
with detailed explanations and usage examples.
-}
executeHelp ::
    Toolbox ->
    IO (Either DeveloperToolError Text)
executeHelp toolbox = do
    if DevToolHelp `notElem` toolboxCapabilities toolbox
        then pure $ Left $ CapabilityNotEnabledError "help"
        else do
            let enabledCapabilities = toolboxCapabilities toolbox
            pure $ Right $ buildHelpTextForCapabilities enabledCapabilities

{- | Build comprehensive help text for the given capabilities.

This function generates formatted documentation covering all enabled
capabilities with detailed parameter descriptions and examples.
-}
buildHelpTextForCapabilities :: [DeveloperToolCapability] -> Text
buildHelpTextForCapabilities enabledCapabilities =
    let header =
            Text.unlines
                [ "Developer Toolbox Help"
                , "======================"
                , ""
                , "This toolbox provides utilities for writing and validating"
                , "agents and tools. Below are detailed descriptions of all available capabilities."
                , ""
                , "Enabled capabilities in this toolbox:"
                , "  " <> Text.intercalate ", " (map capabilityToShortName enabledCapabilities)
                , ""
                , "=============================================="
                , ""
                ]

        capabilitySections = map buildCapabilityHelp enabledCapabilities

        footer =
            Text.unlines
                [ ""
                , "=============================================="
                , ""
                , "TIPS AND BEST PRACTICES"
                , "======================="
                , ""
                , "1. File Range Operations"
                , "   - 'N'       -> REPLACE line N (not insert after it)"
                , "   - 'N-M'     -> REPLACE lines N through M"
                , "   - 'N+'      -> INSERT AFTER line N"
                , "   - 'head'    -> PREPEND before line 1 (use to CREATE new files)"
                , "   - 'tail'    -> APPEND after the last line"
                , "   - 'whole'   -> REPLACE the entire file"
                , "   - Line numbers are 1-based (first line is line 1)"
                , "   - When editing multiple ranges, they are processed top-to-bottom"
                , "   - Line numbers automatically adjust after each edit"
                , "   - WARNING: Use '54+' to insert after line 54; using '54' will replace line 54"
                , ""
                , "2. Content Blocks"
                , "   - For write-file-range, provide one content block per range"
                , "   - Use empty strings (\"\") to delete lines"
                , "   - Multi-line content is supported within each block"
                , ""
                , "3. File Sandbox"
                , "   - read-file-range, write-file-range, and patch-file require a file sandbox"
                , "   - The sandbox restricts which files can be accessed"
                , "   - Configure the sandbox in your agent's DeveloperToolbox settings"
                , ""
                , "4. Patch vs Write-File-Range"
                , "   - Use patch-file when you need context validation (safer)"
                , "   - Use write-file-range for simple line replacements (faster)"
                , "   - patch-file uses unified diff format"
                , ""
                , "5. Validation"
                , "   - Use validate-agent to check agent configurations"
                , ""
                , "6. Bash Tool Permissions"
                , "   - Bash tools MUST be executable (owner execute bit) to be loaded"
                , "   - The tool loader ignores non-executable files in tool directories"
                , "   - If you copy or move a bash tool manually, run: chmod +x <tool-path>"
                , ""
                , "7. Optimistic Locking with Snapshots"
                , "   - Enable 'snapshot' capability to get snapshot references"
                , "   - Use expectedSnapshotRef parameter to prevent concurrent edit conflicts"
                , "   - If the edit fails with a snapshot mismatch, re-read and retry your edit"
                , "   - Chain operations using afterSnapshotRef from previous operation"
                , ""
                ]
     in header <> Text.unlines capabilitySections <> footer

-- | Build comprehensive help text for a single capability.
buildCapabilityHelp :: DeveloperToolCapability -> Text
buildCapabilityHelp cap = case cap of
    DevToolShowSpec ->
        Text.unlines
            [ "show-spec"
            , "---------"
            , "Displays specification documentation for tool development."
            , ""
            , "Parameters:"
            , "  - spec_name (string, required): Name of the spec to show - 'bash-tools'"
            , ""
            , "Returns: Text containing the specification documentation"
            , ""
            , "Example:"
            , "  {\"capability\": \"show-spec\", \"spec_name\": \"bash-tools\"}"
            , ""
            ]
    DevToolValidateAgent ->
        Text.unlines
            [ "validate-agent"
            , "--------------"
            , "Validates an agent JSON configuration file."
            , ""
            , "The file must be valid JSON in the standard agent configuration format"
            , "(with an 'OpenAIAgentDescription' tag wrapper)."
            , ""
            , "Parameters:"
            , "  - agent_path (string, required): Path to the agent JSON file to validate"
            , ""
            , "Returns: AgentValidationResult with:"
            , "  - path: The file path validated"
            , "  - valid: Boolean indicating if validation passed"
            , "  - slug: The agent's slug (if valid)"
            , "  - errors: List of validation errors"
            , "  - warnings: List of validation warnings"
            , ""
            ]
    DevToolCreateAgent ->
        Text.unlines
            [ "create-agent"
            , "------------"
            , "Creates a new agent configuration from scratch or from a reference."
            , ""
            , "Parameters:"
            , "  - file_path (string, required): Path where to create the agent JSON file"
            , "  - reference_path (string, optional): Path to a reference agent to use as template"
            , "  - Various override parameters for agent fields"
            , ""
            , "Returns: CreateResult with:"
            , "  - success: Boolean indicating if creation succeeded"
            , "  - path: Path where the agent file was created"
            , "  - slug: The agent's slug"
            , "  - error: Error message (if failed)"
            , ""
            ]
    DevToolCreateTool ->
        Text.unlines
            [ "create-tool"
            , "-----------"
            , "Creates a new tool script from scratch or from a reference."
            , ""
            , "Parameters:"
            , "  - file_path (string, required): Path where to create the tool script"
            , "  - reference_path (string, optional): Path to a reference tool to use as template"
            , "  - Various configuration parameters for the tool"
            , ""
            , "Returns: CreateResult with:"
            , "  - success: Boolean indicating if creation succeeded"
            , "  - path: Path where the tool was created"
            , "  - slug: The tool's slug"
            , "  - error: Error message (if failed)"
            , ""
            ]
    DevToolReadFileRange ->
        Text.unlines
            [ "read-file-range"
            , "---------------"
            , "Reads specific line ranges from a file."
            , ""
            , "Parameters:"
            , "  - path (string, required): Path to the file to read"
            , "  - ranges (string, optional): Line ranges to read. Omit to read entire file."
            , ""
            , "Range Formats:"
            , "  - Omit or empty: Reads entire file (default, recommended for full file read)"
            , "  - \"whole\" - Reads entire file with line numbers"
            , "  - \"N\" - Reads single line N (1-based)"
            , "  - \"N-M\" - Reads inclusive range from line N to line M"
            , "  - \"1-50\" - Reads first 50 lines"
            , "  - \"head\" - Returns empty for read (use \"whole\" or omit ranges for full file)"
            , "  - \"tail\" - Returns empty for read (use \"whole\" or omit ranges for full file)"
            , "  - \"N+\" - Not applicable for read operations (write-only)"
            , "  - Multiple ranges: \"1-10,20-30\" - Reads lines 1-10 and 20-30"
            , ""
            , "Returns: ReadFileRangeResult with:"
            , "  - path: The file path"
            , "  - content: File content with line numbers (format: 'N\\tline content')"
            , "  - linesRead: Number of lines actually returned"
            , "  - totalFileSize: Total file size in bytes"
            , "  - totalLineCount: Total number of lines in the file"
            , "  - rangesParsed: Normalized range specifications that were applied"
            , ""
            , "Examples:"
            , "  -- Read entire file (recommended - omit ranges parameter):"
            , "  {\"capability\": \"read-file-range\", \"path\": \"./file.txt\"}"
            , ""
            , "  -- Read entire file (explicit):"
            , "  {\"capability\": \"read-file-range\", \"path\": \"./file.txt\", \"ranges\": \"whole\"}"
            , ""
            , "  -- Read specific lines:"
            , "  {\"capability\": \"read-file-range\", \"path\": \"./file.txt\", \"ranges\": \"10-20\"}"
            , ""
            , "  -- Read first 50 lines:"
            , "  {\"capability\": \"read-file-range\", \"path\": \"./file.txt\", \"ranges\": \"1-50\"}"
            , ""
            ]
    DevToolWriteFileRange ->
        Text.unlines
            [ "write-file-range"
            , "----------------"
            , "Replaces specific lines in a file with new content."
            , ""
            , "⚠️ IMPORTANT: To CREATE a new file, use ranges='head' ⚠️"
            , ""
            , "Parameters:"
            , "  - path (string, required): Path to the file to modify"
            , "  - ranges (string, required): Line ranges to replace (see formats below)"
            , "  - contentBlocks (array of strings, required): One content block per range"
            , "  - expectedSnapshotRef (string, optional): For optimistic locking - MD5 hash"
            , "    of expected file content. Operation fails if content doesn't match."
            , "    Use value from previous write's beforeSnapshotRef or afterSnapshotRef."
            , ""
            , "Range Formats:"
            , "  - 'N'       -> REPLACE line N (e.g., '5' replaces line 5)"
            , "  - 'N-M'     -> REPLACE lines N through M (e.g., '1-10' replaces lines 1-10)"
            , "  - 'N+'      -> INSERT AFTER line N (e.g., '5+' inserts after line 5)"
            , "  - 'head'    -> PREPEND before line 1 (use this to CREATE new files)"
            , "  - 'tail'    -> APPEND after the last line"
            , "  - 'whole'   -> REPLACE the entire file"
            , "  - Multiple ranges: '1-5,20-30' -> two ranges (need 2 content blocks)"
            , ""
            , "  WARNING: 'N' and 'N+' do different things. Use '54+' to insert after line 54;"
            , "  using '54' will replace line 54."
            , ""
            , "Content Blocks:"
            , "  - Provide one content block for each range specified"
            , "  - Use empty string (\"\") to DELETE lines"
            , "  - Multi-line strings are supported within each block"
            , ""
            , "Optimistic Locking:"
            , "  - Enable 'snapshot' capability to get snapshot references"
            , "  - Pass expectedSnapshotRef to prevent editing stale content"
            , "  - If the edit fails with a snapshot mismatch, re-read file and retry"
            , "  - Use afterSnapshotRef from one operation as expectedSnapshotRef for next"
            , ""
            , "Returns: WriteFileRangeResult with:"
            , "  - path: The file path"
            , "  - rangesModified: Number of ranges processed"
            , "  - linesWritten: Total lines written"
            , "  - finalLineCount: Total lines in file after edits"
            , "  - rangeResults: Detailed per-range edit information"
            , "  - beforeSnapshotRef: MD5 of content before edit (if snapshot enabled)"
            , "  - afterSnapshotRef: MD5 of content after edit (if snapshot enabled)"
            , ""
            , "Examples:"
            , "  -- Replace line 5:"
            , "  {\"capability\": \"write-file-range\", \"path\": \"file.txt\", \"ranges\": \"5\", \"contentBlocks\": [\"new line 5\"]}"
            , ""
            , "  -- Delete lines 3 and 7:"
            , "  {\"capability\": \"write-file-range\", \"path\": \"file.txt\", \"ranges\": \"3,7\", \"contentBlocks\": [\"\", \"\"]}"
            , ""
            , "  -- Create NEW file (⚠️ use ranges='head'):"
            , "  {\"capability\": \"write-file-range\", \"path\": \"newfile.txt\", \"ranges\": \"head\", \"contentBlocks\": [\"line 1\\nline 2\"]}"
            , ""
            , "  -- Replace ranges with multi-line content:"
            , "  {\"capability\": \"write-file-range\", \"path\": \"file.txt\", \"ranges\": \"1-2,5-6\", \"contentBlocks\": [\"new 1\\nnew 2\", \"new 5\\nnew 6\"]}"
            , ""
            , "  -- Safe edit with optimistic locking:"
            , "  {\"capability\": \"write-file-range\", \"path\": \"file.txt\", \"ranges\": \"5\", \"contentBlocks\": [\"new line\"], \"expectedSnapshotRef\": \"a1b2c3d4...\"}"
            , ""
            ]
    DevToolPatchFile ->
        Text.unlines
            [ "patch-file"
            , "----------"
            , "Applies a unified diff patch to a file atomically with context validation."
            , ""
            , "Parameters:"
            , "  - path (string, required): Path to the file to patch"
            , "  - patch (string, required): Unified diff patch content"
            , "  - expected_snapshot_ref (string, optional): For optimistic locking - MD5 hash"
            , "    of expected file content. Operation fails if content doesn't match."
            , "    Use the snapshotRef returned by read-file-range, or the beforeSnapshotRef/"
            , "    afterSnapshotRef returned by a previous write-file-range or patch-file."
            , ""
            , "Patch Format (Unified Diff):"
            , "  - File headers (--- and +++ lines) are ignored"
            , "  - Hunk headers start with @@ (e.g., @@ -10,5 +11,6 @@)"
            , "  - Context lines start with a single space, then the file's text unchanged"
            , "  - Removed lines start with -"
            , "  - Added lines start with +"
            , ""
            , "Recommendations to avoid PatchContextMismatch:"
            , "  1. Prefer write-file-range or write-file unless you have a verified diff."
            , "     patch-file is unforgiving: every context line, including blank lines,"
            , "     indentation and comments, must match the file exactly."
            , "  2. Read the target lines first with read-file-range, copy the surrounding"
            , "     context verbatim, then build the patch from that snapshot. Every"
            , "     context line must come from text you actually read: never guess the"
            , "     line just before or after the range you read. Read a wider range, or"
            , "     use less context, instead."
            , "  3. Pass expected_snapshot_ref from the read-file-range snapshotRef so the"
            , "     tool fails cleanly with a snapshot mismatch if the file changed."
            , "  4. Include enough context lines to make the location unambiguous, especially"
            , "     in files with repeated blocks (e.g. library vs test-suite sections in"
            , "     .cabal files)."
            , "  5. Do not omit blank lines from the hunk context, and make sure trailing"
            , "     context (closing parentheses, blank lines, etc.) matches exactly."
            , "  6. If a patch changes line counts, re-read the file before applying another"
            , "     patch to the same file."
            , ""
            , "Features:"
            , "  - Atomic application: All hunks validated before any changes"
            , "  - Context validation: Each hunk's context must match exactly"
            , "  - Offset search: if a hunk does not match at its @@ line, the nearest place"
            , "    in the file where its context and removed lines match exactly is used"
            , "    (an off-by-N header still applies); hunkOffsets reports the shift"
            , "  - Fuzz: if that finds nothing, the hunk's first context line, then its"
            , "    last, then both are ignored and the search is repeated. Ignored lines"
            , "    are left in the file as they are; removed lines and context between"
            , "    changes must still match exactly. hunkFuzz reports how many were"
            , "    ignored per hunk"
            , "  - Overlap detection: Overlapping hunks are rejected"
            , "  - Bottom-to-top: Applied in descending order to avoid line shifts"
            , "  - Rich mismatch errors: PatchContextMismatch reports expected/actual lines"
            , ""
            , "Optimistic Locking:"
            , "  - Snapshot references are always returned by write-file-range and patch-file"
            , "  - Pass expected_snapshot_ref to prevent editing stale content"
            , "  - If the edit fails with a snapshot mismatch, re-read the file and rebuild the patch"
            , "  - Use afterSnapshotRef from one operation as expected_snapshot_ref for the next"
            , "  - Use restore-file with beforeSnapshotRef to roll back a patch if needed"
            , ""
            , "Returns: PatchResult with:"
            , "  - path: The file path"
            , "  - hunksApplied: Number of hunks successfully applied"
            , "  - hunksRejected: Number of hunks rejected"
            , "  - linesChanged: Total lines changed"
            , "  - hunkOffsets: Per hunk, found line minus @@ line (0 = header was right)"
            , "  - hunkFuzz: Per hunk, outer context lines ignored because they did not match"
            , "  - beforeSnapshotRef: MD5 of content before patch"
            , "  - afterSnapshotRef: MD5 of content after patch"
            , ""
            , "Example:"
            , "  {\"capability\": \"patch-file\", \"path\": \"file.hs\", \"patch\": \"--- a/file.hs\\n+++ b/file.hs\\n@@ -10,5 +10,6 @@ import Foo\\n+import Data.Text (Text)\"}"
            , ""
            ]
    DevToolHelp ->
        Text.unlines
            [ "help"
            , "----"
            , "Returns this comprehensive help documentation for all enabled capabilities."
            , ""
            , "Parameters: None"
            , ""
            , "Returns: Text containing detailed documentation for all activated capabilities."
            , ""
            ]
    DevToolSnapshot ->
        Text.unlines
            [ "snapshot (deprecated, no-op)"
            , "----------------------------"
            , "Snapshotting is now always on for write-file-range and patch-file; listing"
            , "this capability is no longer required and has no effect. It is kept only so"
            , "existing configurations that still list it continue to load."
            , ""
            , "File content is always stored in memory (RAM) before and after every edit."
            , "This allows rollback via restore-file using the returned snapshot reference."
            , ""
            , "Snapshot references are MD5 hashes of the file content."
            , "Snapshots are stored per-conversation (not persisted)."
            , ""
            , "Optimistic Locking:"
            , "  - Use the expectedSnapshotRef parameter on write-file-range/patch-file"
            , "  - Before writing, current file MD5 is compared to expectedSnapshotRef"
            , "  - If they differ, a snapshot mismatch is returned"
            , "  - This prevents lost updates when multiple agents edit the same file"
            , ""
            , "Note: This capability doesn't take direct tool calls. write-file-range and"
            , "patch-file always save snapshots and support optimistic locking via the"
            , "expectedSnapshotRef parameter, with or without this capability listed."
            , ""
            ]
    DevToolRestoreFile ->
        Text.unlines
            [ "restore-file"
            , "------------"
            , "Restores a file to a previous version using a snapshot reference."
            , ""
            , "Parameters:"
            , "  - path (string, required): Path to the file to restore"
            , "  - snapshot_ref (string, required): Snapshot reference (MD5 hash from write/patch result)"
            , ""
            , "Returns: RestoreResult with:"
            , "  - path: The file path"
            , "  - snapshotRef: The snapshot reference used"
            , "  - success: Boolean indicating if restore succeeded"
            , "  - error: Error message (if failed)"
            , ""
            , "Example:"
            , "  {\"capability\": \"restore-file\", \"path\": \"file.txt\", \"snapshot_ref\": \"a1b2c3d4...\"}"
            , ""
            , "Note: Requires the 'snapshot' capability to be enabled to have stored snapshots."
            , ""
            ]
    DevToolListDirectory ->
        Text.unlines
            [ "list-directory"
            , "--------------"
            , "Lists directory contents, sorted by path, capped at max_entries."
            , ""
            , "Parameters:"
            , "  - path (string, optional): Directory to list (default: '.')"
            , "  - recursive (bool, optional): Recurse into subdirectories (default: false)"
            , "  - include_hidden (bool, optional): Include hidden files/dotfiles (default: false)"
            , "  - name_patterns (array of strings, optional): Glob patterns matched against file"
            , "    names, not paths, e.g. [\"*.md\"]; with recursive=true, finds files by name in a tree"
            , "  - max_entries (number, optional): Entries returned at most (default: 200, max: 1000)"
            , "  - details (bool, optional): Full metadata objects instead of compact lines (default: false)"
            , "  - include_ignored (bool, optional): With recursive=true, also list what .gitignore ignores"
            , "    (outside a git work tree: dist-newstyle, node_modules, target, _build, __pycache__)."
            , "    Default false: those are left out and counted in 'ignored'"
            , ""
            , "Returns: DirectoryListingResult with:"
            , "  - path: The directory path listed"
            , "  - listing: One line per entry: 'dir/' for a directory, 'file<TAB>size' for a file"
            , "  - entries (with details=true, instead of listing): file entry metadata objects"
            , "  - entryCount: Number of entries that matched; shown: number returned"
            , "  - truncated: Whether the cap left entries out (then hint says how to narrow)"
            , "  - recursive: Whether recursive listing was used"
            , "  - ignored (recursive, when any): count, by, paths and a note: what was left out as ignored"
            , ""
            ]
    DevToolTraverseDirectory ->
        Text.unlines
            [ "traverse-directory"
            , "------------------"
            , "Recursively traverses a directory tree and returns its entries within scope,"
            , "capped at max_entries: to find files by name, prefer list-directory"
            , "with recursive=true and name_patterns; to find text, prefer search-files."
            , ""
            , "Parameters:"
            , "  - path (string, required): Root directory path to traverse"
            , "  - max_entries (number, optional): Entries returned at most (default: 200, max: 1000)"
            , "  - details (bool, optional): Full metadata objects instead of compact lines (default: false)"
            , "  - include_ignored (bool, optional): Also traverse what .gitignore ignores (default: false)"
            , ""
            , "Returns: DirectoryListingResult, as for list-directory (recursive is always true)."
            , ""
            ]
    DevToolBuildCommand ->
        Text.unlines
            [ "build-command"
            , "-------------"
            , "Runs the build command configured in the toolbox's buildCommand field"
            , "(an argv list, executed without a shell) and returns its result."
            , ""
            , "Parameters: none"
            , ""
            , "Returns: text with the command, exit code, and combined stdout/stderr"
            , "(truncated to the last part if very long). Fails after a timeout."
            , ""
            ]
    DevToolSearchFiles ->
        Text.unlines
            [ "search-files"
            , "------------"
            , "Finds the lines matching a pattern in a file, or in every file under a"
            , "directory, so you can read or edit just those lines instead of paging."
            , ""
            , "Parameters:"
            , "  - path (string, optional): File or directory to search (default: '.')"
            , "  - pattern (string, required): Text to look for (a literal substring)"
            , "  - regex (bool, optional): Treat pattern as a POSIX extended regex (default: false)"
            , "  - ignore_case (bool, optional): Match regardless of case (default: false)"
            , "  - max_results (int, optional): Matches returned at most (default: 50, max: 200)"
            , "  - name_patterns (array of strings, optional): For a directory, glob patterns on file names (not paths)"
            , "  - include_ignored (bool, optional): For a directory, also search what .gitignore ignores"
            , "    (outside a git work tree: dist-newstyle, node_modules, target, _build, __pycache__; default: false)"
            , ""
            , "Returns: SearchResult with:"
            , "  - matches: one line per match, 'N<TAB>text' for a file, 'path:N<TAB>text' for a directory"
            , "  - matchCount / totalMatches: matches shown / found"
            , "  - filesSearched, filesWithMatches, filesSkipped"
            , "  - truncated, hint: set when matches were left out (16 KB cap) or nothing matched"
            , "  - ignored (directory, when any): count, by, paths and a note: what was not searched as ignored"
            , ""
            , "Example:"
            , "  {\"capability\": \"search-files\", \"path\": \"src/Main.hs\", \"pattern\": \"hasCapability\"}"
            , ""
            ]

-- | Get short name for a capability.
capabilityToShortName :: DeveloperToolCapability -> Text
capabilityToShortName DevToolShowSpec = "show-spec"
capabilityToShortName DevToolValidateAgent = "validate-agent"
capabilityToShortName DevToolCreateAgent = "create-agent"
capabilityToShortName DevToolCreateTool = "create-tool"
capabilityToShortName DevToolReadFileRange = "read-file-range"
capabilityToShortName DevToolWriteFileRange = "write-file-range"
capabilityToShortName DevToolPatchFile = "patch-file"
capabilityToShortName DevToolHelp = "help"
capabilityToShortName DevToolSnapshot = "snapshot"
capabilityToShortName DevToolRestoreFile = "restore-file"
capabilityToShortName DevToolListDirectory = "list-directory"
capabilityToShortName DevToolTraverseDirectory = "traverse-directory"
capabilityToShortName DevToolBuildCommand = "build-command"
capabilityToShortName DevToolSearchFiles = "search-files"

{- | Build comprehensive help text for all capabilities.

This generates documentation covering ALL possible capabilities,
useful for reference documentation or when all capabilities are enabled.
-}
buildHelpText :: Text
buildHelpText =
    let allCapabilities =
            [ DevToolShowSpec
            , DevToolValidateAgent
            , DevToolCreateAgent
            , DevToolCreateTool
            , DevToolReadFileRange
            , DevToolWriteFileRange
            , DevToolPatchFile
            , DevToolHelp
            , DevToolSnapshot
            , DevToolRestoreFile
            ]
     in buildHelpTextForCapabilities allCapabilities

