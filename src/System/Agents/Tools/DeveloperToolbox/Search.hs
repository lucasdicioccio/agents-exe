{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
The search-files capability for the DeveloperToolbox.

Finds the lines that match a pattern in one file, or in every file under a
directory, and returns them with their line numbers so the model can read or
edit just those lines. It is the way to locate a symbol now that whole-file
reads are capped: without it a model pages through a large file blind.

The search stays inside the toolbox's file sandbox: the starting path and
every file read are checked with the same rule as read-file-range, and files
the sandbox refuses are skipped. Like reads, the result is capped (matches and
bytes); past the cap it says so and how to narrow the search.
-}
module System.Agents.Tools.DeveloperToolbox.Search (
    executeSearchFiles,
    parseSearchParams,
    SearchOptions (..),
    defaultSearchOptions,
    defaultSearchMaxResults,
    maxSearchMaxResults,
    searchMaxBytes,
    buildMatcher,
    searchLines,
) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import qualified Data.Scientific as Scientific
import Text.Read (readMaybe)
import qualified Data.ByteString as BS
import Control.Monad (join)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Text.Regex.TDFA (
    CompOption (..),
    ExecOption (..),
    Regex,
    defaultCompOpt,
    defaultExecOpt,
    makeRegexOptsM,
    matchTest,
 )
import Text.Regex.TDFA.Text ()

import Prod.Tracer (Tracer (..))

import System.Agents.FileSandbox (AccessResult (..))
import System.Agents.Tools.ToolFs (FileStat (..), ToolFs (..), fsDirExists, fsFileExists, fsIgnoredPaths, fsIsHost, fsReadOrThrow, fsValidateRead)
import System.Agents.Tools.DeveloperToolbox.Directory (checkSandboxPath)
import System.Agents.Tools.DeveloperToolbox.Types
import System.Agents.Tools.DirectoryListing (
    FileEntry (..),
    FileFilter (NameFilter),
    FileType (File),
    IgnoredPaths (..),
    ListDirectoryOp (..),
    ignoredCount,
 )

-- | What a search looks for and how much it returns.
data SearchOptions = SearchOptions
    { searchIgnoreCase :: Bool
    -- ^ Match regardless of case
    , searchRegex :: Bool
    -- ^ Treat the pattern as a POSIX extended regex instead of a literal substring
    , searchMaxResults :: Int
    -- ^ Matches returned at most (clamped to 1..'maxSearchMaxResults')
    , searchNamePatterns :: [Text]
    -- ^ Glob patterns on file names, for a directory search (empty: every file)
    , searchIncludeIgnored :: Bool
    -- ^ A directory search also reads what .gitignore (or, outside a git
    -- work tree, the default build/vendor list) leaves out
    }
    deriving (Show, Eq)

-- | Matches returned when the call does not say.
defaultSearchMaxResults :: Int
defaultSearchMaxResults = 50

-- | The most matches a call can ask for.
maxSearchMaxResults :: Int
maxSearchMaxResults = 200

-- | Bytes of match lines returned at most.
searchMaxBytes :: Int
searchMaxBytes = 16384

-- | Characters of a matching line shown; the rest is cut.
maxLineChars :: Int
maxLineChars = 240

-- | Files a directory search reads at most.
maxFilesSearched :: Int
maxFilesSearched = 5000

-- | Files larger than this are skipped.
maxFileBytes :: Integer
maxFileBytes = 16 * 1024 * 1024

defaultSearchOptions :: SearchOptions
defaultSearchOptions =
    SearchOptions
        { searchIgnoreCase = False
        , searchRegex = False
        , searchMaxResults = defaultSearchMaxResults
        , searchNamePatterns = []
        , searchIncludeIgnored = False
        }

{- | Compile the pattern into a line predicate. A literal pattern matches
as a substring; a regex is POSIX extended syntax.
-}
buildMatcher :: SearchOptions -> Text -> Either Text (Text -> Bool)
buildMatcher opts pat
    | Text.null pat = Left "Empty 'pattern': give the text to look for, e.g. pattern='hasCapability'."
    | searchRegex opts =
        case makeRegexOptsM compOpt execOpt pat of
            Nothing -> Left $ "Invalid regex in 'pattern' (POSIX extended syntax). Omit regex=true to search for the literal text."
            Just (re :: Regex) -> Right (matchTest re)
    | searchIgnoreCase opts =
        let needle = Text.toCaseFold pat in Right (\l -> needle `Text.isInfixOf` Text.toCaseFold l)
    | otherwise = Right (pat `Text.isInfixOf`)
  where
    compOpt = defaultCompOpt{caseSensitive = not (searchIgnoreCase opts), multiline = False}
    execOpt = defaultExecOpt{captureGroups = False}

{- | Read a search-files call's arguments: @pattern@, and the optional
@path@ (default @"."@: every file under the working directory), @regex@,
@ignore_case@, @max_results@, @name_patterns@ and @include_ignored@. Booleans and numbers are
also accepted as strings ("true", "20").
-}
parseSearchParams :: Aeson.Object -> Either Text (FilePath, Text, SearchOptions)
parseSearchParams params =
    case (path, str "pattern") of
        (Nothing, _) -> Left "'path' must be a string: the file or directory to search, e.g. path='src' (omit it to search the current directory)."
        (_, Nothing) -> Left "Missing 'pattern' parameter: the text to look for, e.g. pattern='hasCapability'."
        (Just p, Just pat) ->
            Right
                ( Text.unpack p
                , pat
                , SearchOptions
                    { searchIgnoreCase = fromMaybe False (bool "ignore_case")
                    , searchRegex = fromMaybe False (bool "regex")
                    , searchMaxResults = fromMaybe defaultSearchMaxResults (int "max_results")
                    , searchNamePatterns = fromMaybe [] (strs "name_patterns")
                    , searchIncludeIgnored = fromMaybe False (bool "include_ignored")
                    }
                )
  where
    look k = KeyMap.lookup (AesonKey.fromText k) params
    path = case look "path" of
        Nothing -> Just "."
        Just Aeson.Null -> Just "."
        Just (Aeson.String t) -> Just (if Text.null t then "." else t)
        Just _ -> Nothing
    str k = case look k of
        Just (Aeson.String t) -> Just t
        _ -> Nothing
    bool k = case look k of
        Just (Aeson.Bool b) -> Just b
        Just (Aeson.String "true") -> Just True
        Just (Aeson.String "false") -> Just False
        _ -> Nothing
    int k = case look k of
        Just (Aeson.Number n) -> Scientific.toBoundedInteger n
        Just (Aeson.String t) -> readMaybe (Text.unpack t)
        _ -> Nothing
    strs k = case look k of
        Just (Aeson.Array arr) -> Just [t | Aeson.String t <- toList arr]
        Just (Aeson.String t) -> Just [t]
        _ -> Nothing

-- | Numbered lines (1-based) that satisfy the matcher.
searchLines :: (Text -> Bool) -> [Text] -> [(Int, Text)]
searchLines matches ls = [(n, l) | (n, l) <- zip [1 ..] ls, matches l]

{- | Search a file, or every file under a directory, for a pattern.

Fails when the capability is off, the pattern is empty or invalid, or the
path is missing or refused by the sandbox. A directory search skips hidden
entries, binary files, files the sandbox refuses and files over 16 MB, and,
unless 'searchIncludeIgnored', what @.gitignore@ ignores (outside a git work
tree: the default build/vendor directories, see 'fsIgnoredPaths').
-}
executeSearchFiles ::
    Tracer IO Trace ->
    Toolbox ->
    FilePath ->
    Text ->
    SearchOptions ->
    IO (Either DeveloperToolError SearchResult)
executeSearchFiles tracer toolbox path pat opts0
    | DevToolSearchFiles `notElem` toolboxCapabilities toolbox =
        pure $ Left $ CapabilityNotEnabledError "search-files"
    | otherwise =
        case buildMatcher opts pat of
            Left msg -> pure $ Left $ ValidationError msg
            Right matcher -> do
                runTracer tracer (SearchFilesStartedTrace path pat)
                access <- checkSandboxPath toolbox path
                case access of
                  Left refusal -> pure $ Left $ FileAccessDeniedError path refusal
                  Right () -> do
                        isFile <- fsFileExists fs path
                        isDir <- fsDirExists fs path
                        result <-
                            if isFile
                                then Right <$> searchFile matcher
                                else
                                    if isDir
                                        then searchDirectory matcher
                                        else pure $ Left $ FileNotFoundError path
                        case result of
                            Right r -> runTracer tracer (SearchFilesCompletedTrace path (searchTotalMatches r))
                            Left err -> runTracer tracer (DeveloperToolErrorTrace "search-files" (Text.pack (show err)))
                        pure result
  where
    opts = opts0{searchMaxResults = max 1 (min maxSearchMaxResults (searchMaxResults opts0))}
    fs = toolboxFs toolbox

    searchFile matcher = do
        found <- matchesIn fs matcher path
        pure $ case found of
            Nothing -> buildResult path pat opts False Nothing 1 1 0 []
            Just ms -> buildResult path pat opts False Nothing 1 0 0 [(path, ms)]

    searchDirectory matcher = do
        ignored <-
            if searchIncludeIgnored opts
                then pure Nothing
                else Just <$> fsIgnoredPaths fs False path
        listed <-
            fs.fsListTree
                ListDirectoryOp
                    { targetPath = path
                    , filters = map NameFilter (searchNamePatterns opts)
                    , recursive = True
                    , includeHidden = False
                    , skipPaths = maybe [] ignoredPaths ignored
                    }
        case listed of
            Left err -> pure $ Left $ DirectoryScopeError $ Text.pack $ show err
            Right entries -> do
                let allFiles = sortOn fileEntryPath [e | e <- entries, fileEntryType e == File]
                    files = take maxFilesSearched allFiles
                    omitted = length allFiles - length files
                results <-
                    if fsIsHost fs
                        then mapM (\e -> searchOne matcher (fileEntryPath e)) files
                        else searchInSandbox matcher files
                let searched = [r | Just r <- results]
                    skipped = length files - length searched
                    hits = [(f, ms) | (f, ms) <- searched, not (null ms)]
                pure $ Right $ buildResult path pat opts True ignored (length files) skipped omitted hits

    -- A file of a directory search: Nothing when skipped.
    searchOne matcher f = do
        ok <- sandboxAllows toolbox f
        if not ok
            then pure Nothing
            else fmap (\ms -> (f, ms)) <$> matchesIn fs matcher f

    -- In a session sandbox (@todos/session-sandbox.md@ §9): the sizes come
    -- with the listing and the files are read in batches, one exec each.
    searchInSandbox matcher files = do
        allowed <- mapM (\e -> (,) e <$> sandboxAllows toolbox (fileEntryPath e)) files
        let small = [e | (e, True) <- allowed, maybe False (<= maxFileBytes) (fileEntrySize e)]
            ok = Set.fromList (map fileEntryPath small)
        contents <- fmap concat $ mapM (\chunk -> zip (map fileEntryPath chunk) <$> fs.fsReadMany (map fileEntryPath chunk)) (chunksOf 200 small)
        let found = Map.fromList [(f, matchesInBytes matcher b) | (f, Right b) <- contents]
        pure [if Set.member (fileEntryPath e) ok then fmap (\ms -> (fileEntryPath e, ms)) (join (Map.lookup (fileEntryPath e) found)) else Nothing | e <- files]
    chunksOf n xs = case splitAt n xs of
        (a, []) -> [a | not (null a)]
        (a, rest) -> a : chunksOf n rest

-- | The matching lines of one file, or Nothing for a file that cannot be
-- searched (unreadable, binary, too large).
matchesIn :: ToolFs -> (Text -> Bool) -> FilePath -> IO (Maybe [(Int, Text)])
matchesIn fs matcher f = do
    r <- try $ do
        size <- fs.fsStat f >>= either (ioError . userError . show) (pure . maybe 0 fstSize)
        if size > maxFileBytes
            then pure Nothing
            else matchesInBytes matcher <$> fsReadOrThrow fs f
    pure $ case r of
        Left (_ :: SomeException) -> Nothing
        Right x -> x

-- | The matching lines of a file's bytes, or Nothing for a binary file.
matchesInBytes :: (Text -> Bool) -> BS.ByteString -> Maybe [(Int, Text)]
matchesInBytes matcher bytes
    | BS.elem 0 (BS.take 8192 bytes) = Nothing
    | otherwise = Just (searchLines matcher (Text.lines (Text.decodeUtf8With Text.lenientDecode bytes)))

-- | Validate a path against the toolbox's file sandbox, if configured.
sandboxAllows :: Toolbox -> FilePath -> IO Bool
sandboxAllows toolbox p =
    case toolboxFileSandbox toolbox of
        Nothing -> pure True
        Just sandbox -> do
            res <- fsValidateRead (toolboxFs toolbox) sandbox p
            pure $ case res of
                AccessGranted -> True
                AccessDenied _ -> False

{- | Lay out the matches within the caps. A file search prints @N\\ttext@
(as read-file-range does), a directory search @path:N\\ttext@.
-}
buildResult ::
    FilePath ->
    Text ->
    SearchOptions ->
    -- | directory search
    Bool ->
    -- | what the directory search left out as ignored
    Maybe IgnoredPaths ->
    -- | files searched
    Int ->
    -- | files skipped
    Int ->
    -- | files left out by the 'maxFilesSearched' cap (never read)
    Int ->
    [(FilePath, [(Int, Text)])] ->
    SearchResult
buildResult root pat opts isDir ignored nFiles nSkipped nOmitted hits =
    SearchResult
        { searchPath = root
        , searchPattern = pat
        , searchMatches = Text.unlines shown
        , searchMatchCount = length shown
        , searchTotalMatches = total
        , searchFilesSearched = nFiles - nSkipped
        , searchFilesWithMatches = length hits
        , searchFilesSkipped = nSkipped
        , searchTruncated = truncated || nOmitted > 0
        , searchHint = combineHints hint omittedHint
        , searchIgnored = ignored
        }
  where
    total = sum (map (length . snd) hits)
    formatted = [render f n l | (f, ms) <- hits, (n, l) <- ms]
    render f n l =
        (if isDir then Text.pack f <> ":" else "")
            <> Text.pack (show n)
            <> "\t"
            <> clip l
    clip l
        | Text.length l > maxLineChars = Text.take maxLineChars l <> "..."
        | otherwise = l
    shown = takeWithin (searchMaxResults opts) searchMaxBytes formatted
    truncated = length shown < total
    tshow :: Int -> Text
    tshow = Text.pack . show
    what = if searchRegex opts then "regex" else "literal text"
    caseTxt = if searchIgnoreCase opts then "ignoring case" else "case-sensitive"
    hint
        | total == 0 =
            Just $
                "no line matches "
                    <> what
                    <> " '"
                    <> pat
                    <> "' ("
                    <> caseTxt
                    <> ") in "
                    <> tshow (nFiles - nSkipped)
                    <> " file(s)"
                    <> (if nSkipped > 0 then ", " <> tshow nSkipped <> " skipped (binary, too large or outside the sandbox)" else "")
                    <> ". Try a shorter pattern"
                    <> (if searchIgnoreCase opts then "" else " or ignore_case=true")
                    <> "."
                    <> ignoredText
        | truncated =
            Just $
                "showing "
                    <> tshow (length shown)
                    <> " of "
                    <> tshow total
                    <> " matches (capped at "
                    <> tshow (searchMaxResults opts)
                    <> " matches / "
                    <> tshow searchMaxBytes
                    <> " bytes). Use a more specific pattern"
                    <> (if isDir then ", a narrower path or name_patterns" else "")
                    <> ", or read a range around the lines shown with read-file-range."
        | otherwise = Nothing
    ignoredText = case ignored of
        Just i
            | ignoredCount i > 0 ->
                " "
                    <> tshow (ignoredCount i)
                    <> " ignored path(s) were not searched (see 'ignored'): include_ignored=true searches them too."
        _ -> ""
    -- A directory with more files than the cap: the files past it (in path
    -- order) were never read, so a match there is missing without a word.
    omittedHint
        | nOmitted > 0 =
            Just $
                "only the first "
                    <> tshow nFiles
                    <> " files (in path order) were searched, "
                    <> tshow nOmitted
                    <> " more were not: narrow 'path' to the directory you mean (e.g. 'src') or filter with name_patterns (e.g. [\"*.hs\"])."
        | otherwise = Nothing
    combineHints (Just a) (Just b) = Just (a <> " Also, " <> b)
    combineHints a b = maybe b Just a

-- | The leading lines within a count and a byte budget (each line counts
-- its UTF-8 bytes plus a newline).
takeWithin :: Int -> Int -> [Text] -> [Text]
takeWithin maxN maxB = go 0 0
  where
    go _ _ [] = []
    go n b (x : xs)
        | n >= maxN = []
        | b' > maxB = []
        | otherwise = x : go (n + 1) b' xs
      where
        b' = b + BS.length (Text.encodeUtf8 x) + 1
