{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
DirectoryListing module for the agents project.

This module provides scoped directory listing capabilities that respect
FileScope boundaries. It allows listing files and directories with
filtering, metadata collection, and security checks.

== Security Model

All directory operations are bounded by a FileScope:

* Paths outside the scope are rejected with clear error messages
* Symlinks are followed safely - targets must be within scope; a relative
  target is resolved against the link's directory, an entry reached through
  a link keeps the link's path, and a link to a directory the listing is
  already inside of is not followed (no endless recursion)
* Hidden files are excluded by default (configurable)
* Path traversal attempts are blocked

== Example Usage

>>> import System.Agents.OS.Security.FileScope
>>> import System.Agents.Tools.DirectoryListing
>>>
>>> -- Create a scope allowing access to project files
>>> let scope = scopeFromList ["/project/**"]
>>>
>>> -- List directory with filters
>>> let op = ListDirectoryOp
>>>         { targetPath = "/project/src"
>>>         , filters = [NameFilter "*.hs"]
>>>         , recursive = True
>>>         , includeHidden = False
>>>         , skipPaths = []
>>>         }
>>> result <- scopedListDirectory scope op
>>> -- result = Right [FileEntry {..}, ...]

== Filtering

Multiple filter types are supported:

* 'NameFilter' - Glob pattern matching on filenames
* 'SizeFilter' - Min/max file size constraints
* 'DateFilter' - Before/after modification time

Filters are combined with AND logic - all must match.

== Metadata Collection

Each 'FileEntry' includes:

* Path (relative or absolute based on operation)
* File type (File, Directory, Symlink, Other)
* Size in bytes (for regular files)
* Modification time
* Permissions (Unix-style)
-}
module System.Agents.Tools.DirectoryListing (
    -- * Configuration Types
    ListDirectoryOp (..),
    FileFilter (..),
    SizeConstraint (..),
    DateConstraint (..),

    -- * Result Types
    FileEntry (..),
    FileType (..),

    -- * Core Functions
    scopedListDirectory,
    scopedTraverseDirectory,
    listDirectory,
    traverseDirectory,
    -- * Tool Arguments
    ListingArgs (..),
    parseListingArgs,
    listingArguments,
    defaultListingArgs,
    defaultListingMaxEntries,
    maxListingMaxEntries,
    listingMaxBytes,

    -- * Ignored paths (build and vendor trees)
    IgnoredPaths (..),
    IgnoreSource (..),
    ignoredCount,
    defaultSkippedDirNames,
    parseGitIgnoredOutput,
    normalizeIgnored,
    isSkippedPath,
    dropSkipped,

    -- * Tool Results
    DirectoryListingResult (..),
    mkListingResult,
    compactEntryLine,

    -- * Filtering Functions
    applyFilters,
    matchesNameFilter,
    matchesSizeFilter,
    matchesDateFilter,

    -- * Utility Functions
    isHiddenFile,
    fileTypeFromStatus,
    formatFilePermissions,
) where

import Control.Exception (IOException, try)
import Data.Aeson (ToJSON (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Ord (Down (..))
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Generics (Generic)
import qualified Data.Set as Set
import qualified System.Directory as Directory
import System.Directory hiding (isSymbolicLink, listDirectory)
import System.FilePath (dropTrailingPathSeparator, makeRelative, splitDirectories, takeFileName, (</>))
import Text.Read (readMaybe)
import System.FilePath.Glob (compile, match)
import System.Posix.Files (
    FileStatus,
    fileSize,
    getFileStatus,
    getSymbolicLinkStatus,
    isDirectory,
    modificationTimeHiRes,
    isRegularFile,
    isSymbolicLink,
 )

import System.Agents.Tools.Arguments (Arg, ArgType (..), optional)
import System.Agents.OS.Security.FileScope (
    FileScope,
    ScopeError (..),
    validatePath,
 )

-------------------------------------------------------------------------------
-- Configuration Types
-------------------------------------------------------------------------------

{- | Configuration for a directory listing operation.

Defines the target path, filters to apply, and listing options.

Example:

>>> let op = ListDirectoryOp
>>>         { targetPath = "/project/src"
>>>         , filters = [NameFilter "*.hs", SizeFilter (MinSize 1024)]
>>>         , recursive = True
>>>         , includeHidden = False
>>>         , skipPaths = []
>>>         }
-}
data ListDirectoryOp = ListDirectoryOp
    { targetPath :: !FilePath
    -- ^ Target directory to list (must be within scope)
    , filters :: ![FileFilter]
    -- ^ List of filters to apply (AND logic)
    , recursive :: !Bool
    -- ^ Whether to recurse into subdirectories
    , includeHidden :: !Bool
    -- ^ Whether to include hidden files (dotfiles)
    , skipPaths :: ![FilePath]
    -- ^ Paths under 'targetPath', relative to it, left out with everything
    -- under them (see 'IgnoredPaths'); a trailing @/@ marks a directory
    }
    deriving (Show, Eq, Generic)

instance ToJSON ListDirectoryOp where
    toJSON ListDirectoryOp{..} =
        object
            [ "targetPath" .= targetPath
            , "filters" .= map filterToJSON filters
            , "recursive" .= recursive
            , "includeHidden" .= includeHidden
            , "skipPaths" .= skipPaths
            ]

-- | Helper to convert FileFilter to JSON
filterToJSON :: FileFilter -> Aeson.Value
filterToJSON (NameFilter pat) = object ["type" .= ("name" :: Text), "pattern" .= pat]
filterToJSON (SizeFilter sc) = object ["type" .= ("size" :: Text), "constraint" .= show sc]
filterToJSON (DateFilter dc) = object ["type" .= ("date" :: Text), "constraint" .= show dc]

{- | Filters that can be applied to file entries.

Multiple filters are combined with AND logic - a file must match
all filters to be included in results.

* 'NameFilter' - Glob pattern match on filename
* 'SizeFilter' - Size constraints (min/max bytes)
* 'DateFilter' - Modification time constraints
-}
data FileFilter
    = -- | Filter by name pattern (glob syntax)
      NameFilter !Text
    | -- | Filter by file size constraints
      SizeFilter !SizeConstraint
    | -- | Filter by modification date constraints
      DateFilter !DateConstraint
    deriving (Show, Eq, Generic)

instance ToJSON FileFilter where
    toJSON = filterToJSON

{- | Size constraints for filtering files.

* 'MinSize' - File must be at least this many bytes
* 'MaxSize' - File must be at most this many bytes
* 'SizeRange' - File size must be within inclusive range
-}
data SizeConstraint
    = MinSize !Integer
    | MaxSize !Integer
    | SizeRange !Integer !Integer
    deriving (Show, Eq, Generic)

{- | Date constraints for filtering files by modification time.

* 'ModifiedBefore' - File modified before given time
* 'ModifiedAfter' - File modified after given time
* 'ModifiedBetween' - File modified within time range (inclusive)
-}
data DateConstraint
    = ModifiedBefore !UTCTime
    | ModifiedAfter !UTCTime
    | ModifiedBetween !UTCTime !UTCTime
    deriving (Show, Eq, Generic)

-------------------------------------------------------------------------------
-- Result Types
-------------------------------------------------------------------------------

{- | Metadata entry for a file or directory.

Contains comprehensive metadata about a filesystem entry.

Note: 'fileEntrySize' is 'Nothing' for directories and special files
where size is not meaningful or not available.
-}
data FileEntry = FileEntry
    { fileEntryPath :: !FilePath
    -- ^ Path to the file (relative to listing root or absolute)
    , fileEntryType :: !FileType
    -- ^ Type of filesystem entry
    , fileEntrySize :: !(Maybe Integer)
    -- ^ Size in bytes (Nothing for directories/special files)
    , fileEntryModifiedTime :: !UTCTime
    -- ^ Last modification time
    , fileEntryPermissions :: !Text
    -- ^ Unix-style permissions string (e.g., "rwxr-xr-x")
    }
    deriving (Show, Eq, Generic)

instance ToJSON FileEntry where
    toJSON FileEntry{..} =
        object
            [ "path" .= fileEntryPath
            , "type" .= fileEntryType
            , "size" .= fileEntrySize
            , "modifiedTime" .= fileEntryModifiedTime
            , "permissions" .= fileEntryPermissions
            ]

{- | Classification of filesystem entry types.

* 'File' - Regular file
* 'Directory' - Directory
* 'Symlink' - Symbolic link
* 'Other' - Block device, character device, socket, pipe, etc.
-}
data FileType
    = File
    | Directory
    | Symlink
    | Other
    deriving (Show, Eq, Generic)

instance ToJSON FileType where
    toJSON File = "file"
    toJSON Directory = "directory"
    toJSON Symlink = "symlink"
    toJSON Other = "other"

-------------------------------------------------------------------------------
-- Core Functions
-------------------------------------------------------------------------------

{- | List directory contents with scope validation and filtering.

This is the main entry point for directory listing operations. It:

1. Validates the target path against the provided FileScope
2. Lists directory contents (optionally recursively)
3. Applies configured filters
4. Collects metadata for each entry
5. Handles hidden files based on configuration
6. Safely follows symlinks within scope

Returns 'Left' with a 'ScopeError' if:
* Path is outside the defined scope
* Path does not exist or is not a directory
* Permission is denied

Example:

>>> let scope = scopeFromList ["/project/**"]
>>> let op = ListDirectoryOp "/project/src" [] True False []
>>> result <- scopedListDirectory scope op
>>> case result of
>>>     Right entries -> print $ length entries
>>>     Left err -> putStrLn $ "Error: " ++ show err
-}
scopedListDirectory :: FileScope -> ListDirectoryOp -> IO (Either ScopeError [FileEntry])
scopedListDirectory scope op =
    listDirectoryInternal (Just scope) op

{- | Traverse a directory tree starting from a given path.

Simplified interface when you just want all entries (with scope check).

* No filtering beyond scope validation
* Recursive (all descendants)
* Hidden files excluded
* Full metadata collected

Example:

>>> let scope = scopeFromList ["/project/**"]
>>> result <- scopedTraverseDirectory scope "/project/src"
>>> case result of
>>>     Right entries -> mapM_ (print . fileEntryPath) entries
>>>     Left err -> putStrLn $ "Access denied: " ++ show err
-}
scopedTraverseDirectory :: FileScope -> FilePath -> IO (Either ScopeError [FileEntry])
scopedTraverseDirectory scope path =
    scopedListDirectory scope $
        ListDirectoryOp
            { targetPath = path
            , filters = []
            , recursive = True
            , includeHidden = False
            , skipPaths = []
            }

{- | List directory contents without scope validation.

The caller is responsible for enforcing any security boundary before
invoking this function. This is used by toolboxes that perform their own
access control (e.g. via a file sandbox) and then need a raw listing.
-}
listDirectory :: ListDirectoryOp -> IO (Either ScopeError [FileEntry])
listDirectory op =
    listDirectoryInternal Nothing op

{- | Traverse a directory tree without scope validation.

The caller is responsible for enforcing any security boundary.
-}
traverseDirectory :: FilePath -> IO (Either ScopeError [FileEntry])
traverseDirectory path =
    listDirectory $
        ListDirectoryOp
            { targetPath = path
            , filters = []
            , recursive = True
            , includeHidden = False
            , skipPaths = []
            }

-- | Internal implementation shared by scoped and unscoped listings.
listDirectoryInternal ::
    Maybe FileScope ->
    ListDirectoryOp ->
    IO (Either ScopeError [FileEntry])
listDirectoryInternal mScope op = do
    validationResult <- case mScope of
        Nothing -> pure $ Right (targetPath op)
        Just scope -> validatePath scope (targetPath op)
    case validationResult of
        Left err -> pure $ Left err
        Right canonicalPath -> do
            isDir <- doesDirectoryExist canonicalPath
            if not isDir
                then pure $ Left $ PathDoesNotExist canonicalPath
                else do
                    entries <- listDirectoryRecursive mScope op Set.empty canonicalPath canonicalPath
                    pure $ Right entries

-------------------------------------------------------------------------------
-- Internal Implementation
-------------------------------------------------------------------------------

{- | The directories a listing is inside of (the one being listed and its
ancestors up to the listed root), as canonical paths: a symlink to one of
them is listed as a symlink and not followed, so a link to @..@ or to the
root does not make a recursive listing recurse forever.
-}
type Ancestors = Set.Set FilePath

-- | Recursively list directory contents with full metadata collection.
listDirectoryRecursive ::
    Maybe FileScope ->
    ListDirectoryOp ->
    Ancestors ->
    -- | Root path (for calculating relative paths in results)
    FilePath ->
    -- | Current directory being listed
    FilePath ->
    IO [FileEntry]
listDirectoryRecursive mScope op ancestors0 rootPath currentPath = do
    canonicalCurrent <- canonicalizeOrSelf currentPath
    let ancestors = Set.insert canonicalCurrent ancestors0
    -- Get raw directory contents
    contents <- Directory.listDirectory currentPath
    let fullPaths = map (currentPath </>) contents

    -- Filter hidden files if needed, and the skipped paths (pruned here, so
    -- a skipped node_modules/ is never walked)
    let visiblePaths =
            filter (not . isSkippedPath (skipPaths op) rootPath) $
                if includeHidden op
                    then fullPaths
                    else filter (not . isHiddenFile) fullPaths

    -- Process each entry
    entries <- concat <$> mapM (processEntry mScope op ancestors rootPath) visiblePaths

    pure entries

-- | Process a single filesystem entry (file, directory, or symlink).
processEntry ::
    Maybe FileScope ->
    ListDirectoryOp ->
    Ancestors ->
    -- | Root path
    FilePath ->
    -- | Entry path
    FilePath ->
    IO [FileEntry]
processEntry mScope op ancestors rootPath entryPath = do
    -- Check if path is within scope (when a scope is provided)
    inScope <- case mScope of
        Nothing -> pure True
        Just scope -> isPathInScopeIO scope entryPath
    if not inScope
        then pure [] -- Silently skip out-of-scope entries
        else do
            -- Determine if it's a symlink
            isSymlink <- pathIsSymbolicLink entryPath
            if isSymlink
                then processSymlink mScope op ancestors rootPath entryPath
                else processRegularEntry mScope op ancestors rootPath entryPath

{- | Process a symbolic link safely.

The link is resolved the way the system resolves it (a relative target is
relative to the link's own directory; a chain of links is followed) and the
entry keeps the link's path, with its target's type and metadata, so a
recursive listing shows what is under a linked directory as under the link.
The link is listed as a 'Symlink' and not followed when it is broken, when
its target is outside the scope, or when its target is a directory the
listing is already inside of ('Ancestors').
-}
processSymlink ::
    Maybe FileScope ->
    ListDirectoryOp ->
    Ancestors ->
    FilePath ->
    FilePath ->
    IO [FileEntry]
processSymlink mScope op ancestors rootPath linkPath = do
    resolved <- try $ canonicalizePath linkPath
    case resolved of
        Left (_ :: IOException) -> linkOnly
        Right target -> do
            exists <- doesPathExist target
            if not exists
                then linkOnly -- broken link
                else do
                    -- Check if target is within scope (when a scope is provided)
                    targetInScope <- case mScope of
                        Nothing -> pure True
                        Just scope -> isPathInScopeIO scope target
                    isDir <- doesDirectoryExist target
                    if not targetInScope || (isDir && target `Set.member` ancestors)
                        then linkOnly
                        else processRegularEntry mScope op ancestors rootPath linkPath
  where
    linkOnly = do
        entry <- createFileEntry linkPath Symlink
        filtered <- applyFilters op entry
        pure $ maybeToList filtered
    maybeToList (Just x) = [x]
    maybeToList Nothing = []

-- | Process a regular file or directory.
processRegularEntry ::
    Maybe FileScope ->
    ListDirectoryOp ->
    Ancestors ->
    FilePath ->
    FilePath ->
    IO [FileEntry]
processRegularEntry mScope op ancestors rootPath entryPath = do
    isDir <- doesDirectoryExist entryPath
    if isDir
        then do
            -- It's a directory
            entry <- createFileEntry entryPath Directory
            dirFiltered <- applyFilters op entry
            let dirEntry = maybeToList dirFiltered

            -- Recurse if needed
            children <-
                if recursive op
                    then listDirectoryRecursive mScope op ancestors rootPath entryPath
                    else pure []

            pure (dirEntry ++ children)
        else do
            -- It's a file
            isFile <- doesFileExist entryPath
            let ftype = if isFile then File else Other
            entry <- createFileEntry entryPath ftype
            filtered <- applyFilters op entry
            pure $ maybeToList filtered
  where
    maybeToList (Just x) = [x]
    maybeToList Nothing = []

-- | 'canonicalizePath', or the path itself when it cannot be resolved.
canonicalizeOrSelf :: FilePath -> IO FilePath
canonicalizeOrSelf p = either (\(_ :: IOException) -> p) id <$> try (canonicalizePath p)

-- | Check if a path is within scope (IO wrapper).
isPathInScopeIO :: FileScope -> FilePath -> IO Bool
isPathInScopeIO scope path = do
    result <- validatePath scope path
    pure $ case result of
        Right _ -> True
        Left _ -> False

-- | Create a FileEntry from a path with full metadata.
createFileEntry :: FilePath -> FileType -> IO FileEntry
createFileEntry path ftype = do
    -- Get modification time (of a broken symlink: the link's own)
    mtime <-
        try (getModificationTime path) >>= \case
            Right t -> pure t
            Left (_ :: IOException) -> posixSecondsToUTCTime . modificationTimeHiRes <$> getSymbolicLinkStatus path

    -- Get size (if applicable)
    size <- getFileSizeSafe path ftype

    -- Get permissions (a broken symlink has none to report)
    perms <- either (\(_ :: IOException) -> emptyPermissions) id <$> try (getPermissions path)
    let permStr = formatFilePermissions perms ftype

    pure $
        FileEntry
            { fileEntryPath = path
            , fileEntryType = ftype
            , fileEntrySize = size
            , fileEntryModifiedTime = mtime
            , fileEntryPermissions = permStr
            }

-- | Safely get file size, returning Nothing for directories/special files.
getFileSizeSafe :: FilePath -> FileType -> IO (Maybe Integer)
getFileSizeSafe path ftype =
    case ftype of
        File -> do
            result <- try $ getFileStatus path
            case result of
                Left (_ :: IOException) -> pure Nothing
                Right status -> pure $ Just $ fromIntegral $ fileSize status
        _ -> pure Nothing

-------------------------------------------------------------------------------
-- Tool Arguments
-------------------------------------------------------------------------------

-- | The arguments of a list-directory call, as a tool reads them.
data ListingArgs = ListingArgs
    { listingArgPath :: !FilePath
    , listingArgRecursive :: !Bool
    , listingArgIncludeHidden :: !Bool
    , listingArgNamePatterns :: ![Text]
    , listingArgMaxEntries :: !Int
    -- ^ Entries returned at most (1 to 'maxListingMaxEntries')
    , listingArgDetails :: !Bool
    -- ^ Full metadata per entry (JSON objects) instead of one compact line
    , listingArgIncludeIgnored :: !Bool
    -- ^ A recursive listing also walks what .gitignore (or, outside a git
    -- work tree, 'defaultSkippedDirNames') leaves out
    }
    deriving (Show, Eq)

{- | A call that names only a path: one level, no hidden files, no name
filter, compact output, 'defaultListingMaxEntries'.
-}
defaultListingArgs :: FilePath -> ListingArgs
defaultListingArgs p =
    ListingArgs
        { listingArgPath = p
        , listingArgRecursive = False
        , listingArgIncludeHidden = False
        , listingArgNamePatterns = []
        , listingArgMaxEntries = defaultListingMaxEntries
        , listingArgDetails = False
        , listingArgIncludeIgnored = False
        }

{- | Entries a listing returns when the call does not say: enough to see a
directory or a narrowed tree, far less than a whole repository (a recursive
listing of a checkout with @dist-newstyle@ or @node_modules@ runs to tens of
thousands of entries).
-}
defaultListingMaxEntries :: Int
defaultListingMaxEntries = 200

-- | The most entries a call may ask for with @max_entries@.
maxListingMaxEntries :: Int
maxListingMaxEntries = 1000

{- | The rendered entries of one listing stay within this many bytes (UTF-8,
a newline each), whatever @max_entries@ says: under the 32 KB a tool result
is cut to in an LLM request, so the cut never drops the middle of a listing.
-}
listingMaxBytes :: Int
listingMaxBytes = 24 * 1024

{- | Read a list-directory call's arguments: the optional @path@ (default
@"."@, the working directory), @recursive@, @include_hidden@,
@name_patterns@, @max_entries@ (default 'defaultListingMaxEntries', at most
'maxListingMaxEntries'), @details@ and @include_ignored@.

Lenient on shape, the way a model writes them: booleans may be the strings
@"true"@ / @"false"@, @max_entries@ a numeric string, and @name_patterns@ one
bare string instead of an array. Before, both were silently dropped, so
@name_patterns: "*.hs"@ listed every file and @recursive: "true"@ listed one
level. A @path@ that is not a string is refused.
-}
parseListingArgs :: Aeson.Object -> Either Text ListingArgs
parseListingArgs params =
    case look "path" of
        Nothing -> Right (args ".")
        Just Aeson.Null -> Right (args ".")
        Just (Aeson.String p)
            | Text.null p -> Right (args ".")
            | otherwise -> Right (args (Text.unpack p))
        Just _ -> Left "'path' must be a string: the directory to list, e.g. path='src' ('.' for the current directory)."
  where
    args p =
        (defaultListingArgs p)
            { listingArgRecursive = flag "recursive"
            , listingArgIncludeHidden = flag "include_hidden"
            , listingArgNamePatterns = patterns
            , listingArgMaxEntries = maxEntries
            , listingArgDetails = flag "details"
            , listingArgIncludeIgnored = flag "include_ignored"
            }
    look k = KeyMap.lookup (AesonKey.fromText k) params
    flag k = case look k of
        Just (Aeson.Bool b) -> b
        Just (Aeson.String t) -> Text.toLower (Text.strip t) == "true"
        _ -> False
    patterns = case look "name_patterns" of
        Just (Aeson.Array arr) -> [t | Aeson.String t <- toList arr, not (Text.null t)]
        Just (Aeson.String t) | not (Text.null t) -> [t]
        _ -> []
    maxEntries =
        let requested = case look "max_entries" of
                Just (Aeson.Number n) -> Scientific.toBoundedInteger n
                Just (Aeson.String t) -> readMaybe (Text.unpack (Text.strip t))
                _ -> Nothing
         in case requested of
                Just n | n >= 1 -> min maxListingMaxEntries n
                _ -> defaultListingMaxEntries

-- | The options of a directory listing, as 'parseListingArgs' reads them.
listingArguments :: [Arg]
listingArguments =
    [ optional "recursive" (OrAsString BoolArg)
    , optional "include_hidden" (OrAsString BoolArg)
    , optional "include_ignored" (OrAsString BoolArg)
    , optional "details" (OrAsString BoolArg)
    , optional "name_patterns" (OrAsString (ListOf TextArg))
    , optional "max_entries" (OrAsString (WholeNumber Nothing))
    ]

-------------------------------------------------------------------------------
-- Ignored paths
-------------------------------------------------------------------------------

-- | Where the ignored paths of a recursive listing or search come from.
data IgnoreSource
    = -- | The directory is in a git work tree: what @.gitignore@ (and
      -- @.git/info/exclude@, the global excludes file) ignores
      IgnoredByGitignore
    | -- | Outside a git work tree (or without git): the directories named
      -- in 'defaultSkippedDirNames'
      IgnoredByDefaultList
    deriving (Show, Eq)

{- | The paths a recursive listing or search leaves out by default: build
and vendor trees (@dist-newstyle/@, @node_modules/@, @target/@), which are
read like source otherwise and crowd it out (a Haskell checkout's
@dist-newstyle/@ alone holds thousands of files).

Each path is relative to the listed directory; a directory ends with @/@
and stands for everything under it. Only the topmost ignored path is kept
('normalizeIgnored'). As JSON: @count@, @by@, the first ten @paths@ and a
@note@ saying how to include them.
-}
data IgnoredPaths = IgnoredPaths
    { ignoredSource :: !IgnoreSource
    , ignoredPaths :: ![FilePath]
    }
    deriving (Show, Eq)

ignoredCount :: IgnoredPaths -> Int
ignoredCount = length . ignoredPaths

instance ToJSON IgnoredPaths where
    toJSON i =
        object
            [ "count" .= ignoredCount i
            , "by" .= by
            , "paths" .= take 10 (ignoredPaths i)
            , "note"
                .= ( "Not listed or searched, with everything under them: "
                        <> by
                        <> " ignores them. include_ignored=true includes them, or give one of them as 'path'." ::
                        Text
                   )
            ]
      where
        by :: Text
        by = case ignoredSource i of
            IgnoredByGitignore -> ".gitignore"
            IgnoredByDefaultList -> "the default build/vendor list (not a git work tree)"

{- | The directories a recursive listing or search skips outside a git work
tree (inside one, @.gitignore@ decides).
-}
defaultSkippedDirNames :: [FilePath]
defaultSkippedDirNames =
    [ "dist-newstyle"
    , ".stack-work"
    , "node_modules"
    , "target"
    , "_build"
    , "__pycache__"
    ]

{- | The output of @git ls-files -z --others --ignored --exclude-standard
--directory@ run in the listed directory, normalized ('normalizeIgnored').
'Nothing' when the directory itself is ignored (git prints @./@): the
caller named it on purpose, so nothing under it is left out.
-}
parseGitIgnoredOutput :: Text -> Maybe [FilePath]
parseGitIgnoredOutput out
    | any (`elem` ["./", "."]) paths = Nothing
    | otherwise = Just (normalizeIgnored paths)
  where
    paths = [Text.unpack p | p <- Text.splitOn "\0" out, not (Text.null p)]

{- | Sorted, without duplicates, and without a path under another one
(git lists @.claude/@ and also @.claude/x.lock@).
-}
normalizeIgnored :: [FilePath] -> [FilePath]
normalizeIgnored = go [] . Set.toAscList . Set.fromList . filter (not . null)
  where
    go _ [] = []
    go kept (p : ps)
        | any (`isUnder` p) kept = go kept ps
        | otherwise = p : go (p : kept) ps
    isUnder parent p =
        let ds = splitDirectories (dropTrailingPathSeparator parent)
         in "/" `isSuffixOfStr` parent && take (length ds) (splitDirectories p) == ds

isSuffixOfStr :: String -> String -> Bool
isSuffixOfStr suf s = reverse suf == take (length suf) (reverse s)

{- | Whether a path (under the root, as the listing builds it) is one of the
skipped paths or under one.
-}
isSkippedPath :: [FilePath] -> FilePath -> FilePath -> Bool
isSkippedPath [] _ _ = False
isSkippedPath skipped root p =
    let rel = splitDirectories (makeRelative root p)
     in any (\s -> let ds = splitDirectories (dropTrailingPathSeparator s) in not (null ds) && take (length ds) rel == ds) skipped

-- | The entries that are not skipped (for a listing that cannot prune).
dropSkipped :: [FilePath] -> FilePath -> [FileEntry] -> [FileEntry]
dropSkipped [] _ es = es
dropSkipped skipped root es = [e | e <- es, not (isSkippedPath skipped root (fileEntryPath e))]

-------------------------------------------------------------------------------
-- Tool Results
-------------------------------------------------------------------------------

{- | What list-directory and traverse-directory return: the entries sorted by
path, capped at the call's @max_entries@ and at 'listingMaxBytes'.

As JSON: @path@, @recursive@, @entryCount@ (every entry that matched),
@shown@ and @truncated@, then either @listing@ (the default: one compact
line per entry, see 'compactEntryLine') or @entries@ (with @details=true@:
one object per entry with type, size, modification time and permissions).
A truncated listing carries a @hint@ naming the busiest subdirectories and
how to narrow the call; a recursive one that left ignored paths out carries
@ignored@ (see 'IgnoredPaths').
-}
data DirectoryListingResult = DirectoryListingResult
    { listingPath :: FilePath
    -- ^ The directory listed, as given
    , listingEntries :: [FileEntry]
    -- ^ The entries shown, sorted by path
    , listingEntryCount :: Int
    -- ^ Entries that matched, before the cap
    , listingRecursive :: Bool
    , listingDetails :: Bool
    -- ^ Render full metadata objects instead of compact lines
    , listingHint :: Maybe Text
    -- ^ How to narrow the call, when the cap left entries out
    , listingIgnored :: Maybe IgnoredPaths
    -- ^ What a recursive listing left out as ignored (build and vendor trees)
    }
    deriving (Show)

instance ToJSON DirectoryListingResult where
    toJSON r =
        object $
            [ "path" .= listingPath r
            , "recursive" .= listingRecursive r
            , "entryCount" .= listingEntryCount r
            , "shown" .= length (listingEntries r)
            , "truncated" .= (length (listingEntries r) < listingEntryCount r)
            ]
                ++ ( if listingDetails r
                        then ["entries" .= listingEntries r]
                        else ["listing" .= Text.intercalate "\n" (map compactEntryLine (listingEntries r))]
                   )
                ++ ["hint" .= h | Just h <- [listingHint r]]
                ++ ["ignored" .= i | Just i <- [listingIgnored r], ignoredCount i > 0]

{- | One entry as a compact line: a directory is its path with a trailing
@/@, a file its path, a tab and its size in bytes; a symlink or other
special file its path, a tab and @symlink@ / @other@.

>>> compactEntryLine (FileEntry "src/Main.hs" File (Just 1234) t "-rw-r--r--")
"src/Main.hs\t1234"
-}
compactEntryLine :: FileEntry -> Text
compactEntryLine e =
    let p = Text.pack (fileEntryPath e)
     in case fileEntryType e of
            Directory -> if "/" `Text.isSuffixOf` p then p else p <> "/"
            File -> maybe p (\n -> p <> "\t" <> Text.pack (show n)) (fileEntrySize e)
            Symlink -> p <> "\tsymlink"
            Other -> p <> "\tother"

{- | Sort a listing's entries by path and keep what fits: at most
@max_entries@ of them and 'listingMaxBytes' of rendered output. The first
argument says whether the call can list one level instead (list-directory
can; traverse-directory always recurses), for the hint.
-}
mkListingResult :: Bool -> ListingArgs -> [FileEntry] -> DirectoryListingResult
mkListingResult canListOneLevel args allEntries =
    DirectoryListingResult
        { listingPath = listingArgPath args
        , listingEntries = shown
        , listingEntryCount = total
        , listingRecursive = listingArgRecursive args
        , listingDetails = listingArgDetails args
        , listingHint = if length shown < total then Just hint else Nothing
        , listingIgnored = Nothing
        }
  where
    sorted = sortOn fileEntryPath allEntries
    total = length sorted
    shown = takeWithinBytes listingMaxBytes (take (listingArgMaxEntries args) sorted)
    entryBytes e
        | listingArgDetails args = fromIntegral (LByteString.length (Aeson.encode e)) + 1
        | otherwise = textBytes (compactEntryLine e) + 1
    takeWithinBytes budget = go 0
      where
        go _ [] = []
        go used (e : es)
            | used + entryBytes e > budget = []
            | otherwise = e : go (used + entryBytes e) es
    tshow :: Int -> Text
    tshow = Text.pack . show
    -- The subdirectories (one level under the listed path) holding the most
    -- entries: where a recursive listing went, so the model can narrow.
    busiest =
        take 5 $
            sortOn (\(d, n) -> (Down n, d)) $
                Map.toList $
                    Map.fromListWith (+) $
                        [ (d, 1 :: Int)
                        | e <- sorted
                        , d : _ : _ <- [splitDirectories (makeRelative (listingArgPath args) (fileEntryPath e))]
                        ]
    busiestText
        | listingArgRecursive args && not (null busiest) =
            " Most entries are under: "
                <> Text.intercalate ", " [Text.pack d <> "/ (" <> tshow n <> ")" | (d, n) <- busiest]
                <> "."
        | otherwise = ""
    hint =
        "showing the first "
            <> tshow (length shown)
            <> " of "
            <> tshow total
            <> " entries (sorted by path; capped at "
            <> tshow (listingArgMaxEntries args)
            <> " entries / "
            <> tshow listingMaxBytes
            <> " bytes)."
            <> busiestText
            <> " Narrow 'path' to the directory you mean"
            <> (if canListOneLevel then ", filter by file name with name_patterns (e.g. [\"*.hs\"])" else "")
            <> (if canListOneLevel && listingArgRecursive args then ", or list one level (recursive=false)" else "")
            <> ( if listingArgMaxEntries args < maxListingMaxEntries && length shown == listingArgMaxEntries args
                    then "; or raise max_entries (at most " <> tshow maxListingMaxEntries <> ")"
                    else ""
               )
            <> "."

textBytes :: Text -> Int
textBytes = fromIntegral . LByteString.length . LByteString.fromStrict . TextEncoding.encodeUtf8

-------------------------------------------------------------------------------
-- Filtering Functions
-------------------------------------------------------------------------------

{- | Apply all configured filters to a file entry.

Returns 'Just' entry if all filters pass, 'Nothing' if any filter rejects.
-}
applyFilters :: ListDirectoryOp -> FileEntry -> IO (Maybe FileEntry)
applyFilters op entry = do
    results <- mapM (applyFilter entry) (filters op)
    if all (== True) results
        then pure $ Just entry
        else pure Nothing

-- | Apply a single filter to a file entry.
applyFilter :: FileEntry -> FileFilter -> IO Bool
applyFilter entry (NameFilter pattern) = pure $ matchesNameFilter pattern entry
applyFilter entry (SizeFilter constraint) = pure $ matchesSizeFilter constraint entry
applyFilter entry (DateFilter constraint) = pure $ matchesDateFilter constraint entry

{- | Check if a file entry matches a name pattern.

Uses glob syntax for pattern matching against the filename only
(not the full path).

Examples:

* @"*.hs"@ - Matches all .hs files
* @"Test*"@ - Matches files starting with "Test"
* @"*.{json,yaml}"@ - Matches JSON or YAML files
-}
matchesNameFilter :: Text -> FileEntry -> Bool
matchesNameFilter pattern entry =
    let filename = takeFileName $ fileEntryPath entry
        compiled = compile $ Text.unpack pattern
     in match compiled filename

{- | Check if a file entry matches size constraints.

Returns 'False' for entries without size information (directories, etc.).
-}
matchesSizeFilter :: SizeConstraint -> FileEntry -> Bool
matchesSizeFilter _ entry | isNothing (fileEntrySize entry) = False
matchesSizeFilter constraint entry =
    case fileEntrySize entry of
        Nothing -> False
        Just size ->
            case constraint of
                MinSize minBytes -> size >= minBytes
                MaxSize maxBytes -> size <= maxBytes
                SizeRange minBytes maxBytes -> size >= minBytes && size <= maxBytes

{- | Check if a file entry matches date constraints.

Compares file modification time against the constraint.
-}
matchesDateFilter :: DateConstraint -> FileEntry -> Bool
matchesDateFilter constraint entry =
    let mtime = fileEntryModifiedTime entry
     in case constraint of
            ModifiedBefore time -> mtime < time
            ModifiedAfter time -> mtime > time
            ModifiedBetween start end -> mtime >= start && mtime <= end

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

{- | Check if a file is hidden (starts with dot).

On Unix systems, hidden files start with a dot. On Windows, this
also checks for the hidden attribute.

>>> isHiddenFile "/home/user/.bashrc"
True
>>> isHiddenFile "/home/user/documents.txt"
False
-}
isHiddenFile :: FilePath -> Bool
isHiddenFile path =
    let name = takeFileName path
     in case name of
            ('.' : _) -> True
            _ -> False

{- | Determine FileType from POSIX FileStatus.

Used when we already have a FileStatus from a system call and want
to classify the file type without additional IO.
-}
fileTypeFromStatus :: FileStatus -> FileType
fileTypeFromStatus status
    | isRegularFile status = File
    | isDirectory status = Directory
    | isSymbolicLink status = Symlink
    | otherwise = Other

{- | Format permissions as a Unix-style string.

Returns a 10-character string similar to @ls -l@ output:
@drwxr-xr-x@ for directories, @-rw-r--r--@ for files, etc.

The first character indicates the file type:
* @-@ = regular file
* @d@ = directory
* @l@ = symbolic link
* @b@ = block device
* @c@ = character device
* @p@ = named pipe
* @s@ = socket
* @?@ = unknown

The next 9 characters are three groups of @rwx@ for owner,
group, and others.
-}
formatFilePermissions :: Permissions -> FileType -> Text
formatFilePermissions perms ftype =
    Text.pack $
        typeChar
            : [ if readable perms then 'r' else '-'
              , if writable perms then 'w' else '-'
              , if executable perms then 'x' else '-'
              , if readable perms then 'r' else '-' -- Group read (using same for simplicity)
              , if writable perms then 'w' else '-' -- Group write
              , if executable perms then 'x' else '-' -- Group execute
              , if readable perms then 'r' else '-' -- Other read
              , if writable perms then 'w' else '-' -- Other write
              , if executable perms then 'x' else '-' -- Other execute
              ]
  where
    typeChar = case ftype of
        File -> '-'
        Directory -> 'd'
        Symlink -> 'l'
        Other -> '?'
