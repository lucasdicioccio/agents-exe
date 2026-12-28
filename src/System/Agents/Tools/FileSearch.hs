{-# LANGUAGE OverloadedStrings #-}

{- | Searching the files under a directory, for the Developer Toolbox's
search-files and the Lua toolbox's @fs.search@: which files are read, and
what is left out. What a match is, and how it is shown, is up to each.
-}
module System.Agents.Tools.FileSearch (
    TreeSearchOptions (..),
    TreeSearch (..),
    FileOutcome (..),
    searchTree,
    isBinary,
) where

import Control.Exception (evaluate)
import qualified Data.ByteString as BS
import Data.List (sortOn)
import Data.Text (Text)

import System.Agents.OS.Security.FileScope (ScopeError)
import System.Agents.Tools.DirectoryListing (
    FileEntry (..),
    FileFilter (NameFilter),
    FileType (File),
    IgnoredPaths (..),
    ListDirectoryOp (..),
 )
import System.Agents.Tools.ToolFs (FileStat (..), ToolFs (..), fsIgnoredPaths, fsIsHost)

data TreeSearchOptions = TreeSearchOptions
    { treeNamePatterns :: [Text]
    -- ^ Glob patterns on file names (empty: every file)
    , treeIncludeIgnored :: Bool
    -- ^ Also read what @.gitignore@ ignores (see 'fsIgnoredPaths')
    , treeMaxFiles :: Maybe Int
    -- ^ Read only the first files, in path order
    , treeMaxFileBytes :: Integer
    -- ^ Skip larger files
    , treeAllowed :: FilePath -> IO Bool
    -- ^ Whether the caller may read a file
    }

-- | What became of one file.
data FileOutcome m
    = -- | Read: its matches, maybe none
      Searched [m]
    | -- | Binary, or it could not be read
      NotText
    | -- | Too large, or refused by 'treeAllowed'
      Refused
    deriving (Show, Eq)

data TreeSearch m = TreeSearch
    { treeOutcomes :: [(FilePath, FileOutcome m)]
    -- ^ In path order
    , treeFilesOmitted :: Int
    -- ^ Files past 'treeMaxFiles', not read
    , treeIgnored :: Maybe IgnoredPaths
    -- ^ What was left out as ignored, unless 'treeIncludeIgnored'
    }

{- | Search every file under a directory but hidden entries. The function gives
the matches in a file's bytes; it is not asked for a binary file.
-}
searchTree :: ToolFs -> TreeSearchOptions -> (BS.ByteString -> [m]) -> FilePath -> IO (Either ScopeError (TreeSearch m))
searchTree fs opts matchesIn root = do
    ignored <-
        if treeIncludeIgnored opts
            then pure Nothing
            else Just <$> fsIgnoredPaths fs False root
    listed <-
        fsListTree
            fs
            ListDirectoryOp
                { targetPath = root
                , filters = map NameFilter (treeNamePatterns opts)
                , recursive = True
                , includeHidden = False
                , skipPaths = maybe [] ignoredPaths ignored
                }
    case listed of
        Left err -> pure (Left err)
        Right entries -> do
            let allFiles = sortOn fileEntryPath [e | e <- entries, fileEntryType e == File]
                files = maybe id take (treeMaxFiles opts) allFiles
            outcomes <-
                if fsIsHost fs
                    then mapM searchOnHost files
                    else concat <$> mapM searchInSandbox (chunksOf 200 files)
            pure $
                Right
                    TreeSearch
                        { treeOutcomes = zip (map fileEntryPath files) outcomes
                        , treeFilesOmitted = length allFiles - length files
                        , treeIgnored = ignored
                        }
  where
    searchOnHost e = do
        let path = fileEntryPath e
        ok <- treeAllowed opts path
        size <- if ok then fsStat fs path else pure (Right Nothing)
        case size of
            _ | not ok -> pure Refused
            Right (Just st)
                | fstSize st > treeMaxFileBytes opts -> pure Refused
                | otherwise -> fsRead fs path >>= either (const (pure NotText)) outcomeOf
            _ -> pure NotText

    -- In a session sandbox (@todos/session-sandbox.md@ §9): the sizes come
    -- with the listing and the files are read in batches, one exec each.
    searchInSandbox chunk = do
        allowed <- mapM (treeAllowed opts . fileEntryPath) chunk
        let wanted = zipWith (\ok e -> ok && maybe False (<= treeMaxFileBytes opts) (fileEntrySize e)) allowed chunk
        contents <- fsReadMany fs [fileEntryPath e | (e, True) <- zip chunk wanted]
        merge wanted contents

    merge (True : ws) (c : cs) = (:) <$> either (const (pure NotText)) outcomeOf c <*> merge ws cs
    merge (_ : ws) cs = (Refused :) <$> merge ws cs
    merge [] _ = pure []

    -- Evaluated here, so that a file without a match is not kept in memory.
    outcomeOf bytes
        | isBinary bytes = pure NotText
        | otherwise = do
            let ms = matchesIn bytes
            _ <- evaluate (length ms)
            pure (Searched ms)

    chunksOf n xs = case splitAt n xs of
        ([], _) -> []
        (a, rest) -> a : chunksOf n rest

-- | Whether a file's bytes are not text: a NUL near the start.
isBinary :: BS.ByteString -> Bool
isBinary = BS.elem 0 . BS.take 8192
