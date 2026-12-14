{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Directory listing capability for the system toolbox. -}
module System.Agents.Tools.SystemToolbox.Directory (
    executeListDirectory,
) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..), runTracer)
import System.Directory (
    doesDirectoryExist,
    getFileSize,
    getModificationTime,
    getPermissions,
    listDirectory,
 )
import System.FilePath (takeFileName, (</>))

import System.Agents.Base (SystemToolCapability (..))
import System.Agents.FileSandbox (AccessResult (..), validateFileRead)
import System.Agents.Tools.DirectoryListing (
    FileEntry (..),
    FileFilter (NameFilter),
    FileType (..),
    applyFilters,
    formatFilePermissions,
    isHiddenFile,
 )
import System.Agents.Tools.DirectoryListing (ListDirectoryOp (..), ListingArgs (..), mkListingResult)
import System.Agents.Tools.SystemToolbox.Types (
    QueryError (..),
    Toolbox (..),
    Trace (..),
 )

{- | Execute directory listing.

Reads directory contents and returns metadata for each entry.
When a file sandbox is configured, the directory path is validated
against the sandbox before listing, matching the same behaviour as
read-file-range. Relative paths are supported.
-}
executeListDirectory ::
    Tracer IO Trace ->
    Toolbox ->
    ListingArgs ->
    IO (Either QueryError Aeson.Value)
executeListDirectory tracer toolbox args = do
    let path = listingArgPath args
    runTracer tracer $ SystemInfoRequestedTrace "list-directory"
    if SystemToolListDirectory `notElem` toolbox.toolboxCapabilities
        then pure $ Left $ CapabilityNotEnabledError "list-directory"
        else
            case toolbox.toolboxFileSandbox of
                Just sandbox -> do
                    accessResult <- validateFileRead sandbox path
                    case accessResult of
                        AccessDenied err ->
                            pure $ Left $ SystemInfoError $ "Access denied: " <> Text.pack (show err)
                        AccessGranted ->
                            proceedWithListing args
                Nothing ->
                    proceedWithListing args

{- | List, then sort by path and cap like the developer toolbox's
list-directory (compact lines by default, metadata objects with
@details=true@).
-}
proceedWithListing :: ListingArgs -> IO (Either QueryError Aeson.Value)
proceedWithListing args = do
    let path = listingArgPath args
    isDir <- doesDirectoryExist path
    if not isDir
        then pure $ Left $ SystemInfoError $ "Not a directory: " <> Text.pack path
        else do
            result <-
                try $
                    collectEntries
                        path
                        (listingArgRecursive args)
                        (listingArgIncludeHidden args)
                        (listingArgNamePatterns args)
            case result of
                Left (e :: SomeException) ->
                    pure $ Left $ SystemInfoError $ Text.pack $ show e
                Right entries ->
                    pure $ Right $ Aeson.toJSON $ mkListingResult True args entries

collectEntries ::
    FilePath ->
    Bool ->
    Bool ->
    [Text] ->
    IO [FileEntry]
collectEntries dir doRecurse doHidden namePatterns = do
    names <- listDirectory dir
    let paths = map (dir </>) names
    let visible = if doHidden then paths else filter (not . isHiddenFile . takeFileName) paths
    let op = ListDirectoryOp
            { targetPath = dir
            , filters = map NameFilter namePatterns
            , recursive = doRecurse
            , includeHidden = doHidden
            }
    entries <- concat <$> mapM (processEntry op doRecurse) visible
    pure entries

nameFiltersOf :: [FileFilter] -> [Text]
nameFiltersOf fs = [p | NameFilter p <- fs]

processEntry :: ListDirectoryOp -> Bool -> FilePath -> IO [FileEntry]
processEntry op doRecurse entryPath = do
    isDir <- doesDirectoryExist entryPath
    mtime <- getModificationTime entryPath
    perms <- getPermissions entryPath
    let ftype = if isDir then Directory else File
    size <-
        if isDir
            then pure Nothing
            else either (\(_ :: SomeException) -> Nothing) Just <$> try (getFileSize entryPath)
    let entry = FileEntry
            { fileEntryPath = entryPath
            , fileEntryType = ftype
            , fileEntrySize = size
            , fileEntryModifiedTime = mtime
            , fileEntryPermissions = formatFilePermissions perms ftype
            }
    mFiltered <- applyFilters op entry
    let thisEntry = maybe [] (:[]) mFiltered
    children <-
        if isDir && doRecurse
            then collectEntries entryPath doRecurse (op.includeHidden) (nameFiltersOf op.filters)
            else pure []
    pure (thisEntry ++ children)
