{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Directory listing capability for the system toolbox. -}
module System.Agents.Tools.SystemToolbox.Directory (
    executeListDirectory,
) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import Prod.Tracer (Tracer (..), runTracer)
import System.Directory (doesDirectoryExist)

import System.Agents.OS.Security.FileScope (scopeErrorText)
import System.Agents.FileSandbox.Predicate (pathErrorText)
import System.Agents.Base (SystemToolCapability (..))
import System.Agents.FileSandbox (AccessResult (..), validateFileRead)
import System.Agents.Tools.DirectoryListing (
    FileFilter (NameFilter),
    ListDirectoryOp (..),
    ListingArgs (..),
    mkListingResult,
 )
import qualified System.Agents.Tools.DirectoryListing as DirectoryListing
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
                            pure $ Left $ SystemInfoError $ "Access denied: " <> pathErrorText err
                        AccessGranted ->
                            proceedWithListing args
                Nothing ->
                    proceedWithListing args

{- | List, then sort by path and cap like the developer toolbox's
list-directory (compact lines by default, metadata objects with
@details=true@). The listing is the developer toolbox's
('DirectoryListing.listDirectory'), so symlinks are handled the same way: a
relative target resolves against the link's directory, a broken link is
listed as a symlink, and a link to a directory the listing is inside of is
not followed.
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
                    DirectoryListing.listDirectory
                        ListDirectoryOp
                            { targetPath = path
                            , filters = map NameFilter (listingArgNamePatterns args)
                            , recursive = listingArgRecursive args
                            , includeHidden = listingArgIncludeHidden args
                            , skipPaths = []
                            }
            case result of
                Left (e :: SomeException) ->
                    pure $ Left $ SystemInfoError $ Text.pack $ show e
                Right (Left err) ->
                    pure $ Left $ SystemInfoError $ scopeErrorText err
                Right (Right entries) ->
                    pure $ Right $ Aeson.toJSON $ mkListingResult True args entries
