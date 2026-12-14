{-# LANGUAGE OverloadedStrings #-}

{- |
Directory listing and traversal capabilities for the DeveloperToolbox.

This module implements the list-directory and traverse-directory capabilities.
When a file sandbox is configured, the requested directory path is validated
against the sandbox before listing; the listing itself is then performed
without an additional FileScope boundary (the sandbox is the authority).
-}
module System.Agents.Tools.DeveloperToolbox.Directory (
    executeListDirectory,
    executeTraverseDirectory,
    checkSandboxPath,
) where

import qualified Data.Aeson as Aeson
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Base (FileSandboxConfig (..))
import System.Agents.FileSandbox (AccessResult (..), FileSandbox (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (AlwaysDeny))
import System.Agents.Tools.ToolFs (ToolFs (..), fsValidateRead)
import System.Agents.Tools.DeveloperToolbox.Types
import System.Agents.Tools.DirectoryListing (
    FileEntry (..),
    FileFilter (NameFilter),
    ListDirectoryOp (..),
 )

-- | List directory contents with optional filtering and recursive traversal.
executeListDirectory ::
    Toolbox ->
    FilePath ->
    Bool ->
    Bool ->
    [Text] ->
    IO (Either DeveloperToolError DirectoryListingResult)
executeListDirectory toolbox path doRecurse doHidden namePatterns = do
    access <- checkSandboxPath toolbox path
    case access of
      Left refusal -> pure $ Left $ DirectoryScopeError refusal
      Right () -> do
            let op =
                    ListDirectoryOp
                        { targetPath = path
                        , filters = map NameFilter namePatterns
                        , recursive = doRecurse
                        , includeHidden = doHidden
                        }
            result <- (toolboxFs toolbox).fsListTree op
            case result of
                Left err ->
                    pure $ Left $ DirectoryScopeError $ Text.pack $ show err
                Right entries ->
                    pure $ Right $ DirectoryListingResult
                        { listingPath = path
                        , listingEntries = map Aeson.toJSON (sortOn fileEntryPath entries)
                        , listingEntryCount = length entries
                        , listingRecursive = doRecurse
                        }

-- | Recursively traverse a directory tree.
executeTraverseDirectory ::
    Toolbox ->
    FilePath ->
    IO (Either DeveloperToolError DirectoryListingResult)
executeTraverseDirectory toolbox path = do
    access <- checkSandboxPath toolbox path
    case access of
      Left refusal -> pure $ Left $ DirectoryScopeError refusal
      Right () -> do
            result <- (toolboxFs toolbox).fsListTree (ListDirectoryOp path [] True False)
            case result of
                Left err ->
                    pure $ Left $ DirectoryScopeError $ Text.pack $ show err
                Right entries ->
                    pure $ Right $ DirectoryListingResult
                        { listingPath = path
                        , listingEntries = map Aeson.toJSON (sortOn fileEntryPath entries)
                        , listingEntryCount = length entries
                        , listingRecursive = True
                        }

{- | Validate a path against the toolbox's file sandbox, if configured.

The refusal says which path and why. A toolbox whose sandbox refuses every
path (no @FileSandbox@ configured: the default denies all) says so, so a
model stops instead of trying path after path.
-}
checkSandboxPath :: Toolbox -> FilePath -> IO (Either Text ())
checkSandboxPath toolbox path =
    case toolboxFileSandbox toolbox of
        Nothing -> pure (Right ())
        Just sandbox -> do
            accessResult <- fsValidateRead (toolboxFs toolbox) sandbox path
            pure $ case accessResult of
                AccessGranted -> Right ()
                AccessDenied err
                    | fsbPredicate (sandboxConfig sandbox) == AlwaysDeny ->
                        Left $
                            "Access denied: this toolbox has no file access configured (its file sandbox refuses every path), "
                                <> "so no other path will work either. Tell the user the toolbox needs a FileSandbox."
                    | otherwise ->
                        Left $
                            "Access denied by the file sandbox for '"
                                <> Text.pack path
                                <> "' ("
                                <> Text.pack (show err)
                                <> "): only paths inside the sandbox can be listed or searched."
