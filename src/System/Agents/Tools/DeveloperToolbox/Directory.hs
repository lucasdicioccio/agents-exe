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

import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.OS.Security.FileScope (scopeErrorText)
import System.Agents.Base (FileSandboxConfig (..))
import System.Agents.FileSandbox (AccessResult (..), FileSandbox (..))
import System.Agents.FileSandbox.Predicate (PathPredicate (AlwaysDeny), pathErrorText)
import System.Agents.Tools.ToolFs (ToolFs (..), fsIgnoredPaths, fsValidateRead)
import System.Agents.Tools.DeveloperToolbox.Types
import System.Agents.Tools.DirectoryListing (
    FileFilter (NameFilter),
    IgnoredPaths (..),
    ListDirectoryOp (..),
    ListingArgs (..),
    mkListingResult,
 )

{- | List directory contents with optional filtering and recursive traversal,
sorted by path and capped (see 'mkListingResult').
-}
executeListDirectory ::
    Toolbox ->
    ListingArgs ->
    IO (Either DeveloperToolError DirectoryListingResult)
executeListDirectory toolbox args = listWith True toolbox args

{- | Recursively traverse a directory tree: list-directory with
@recursive=true@ and no name filter, capped the same way.
-}
executeTraverseDirectory ::
    Toolbox ->
    ListingArgs ->
    IO (Either DeveloperToolError DirectoryListingResult)
executeTraverseDirectory toolbox args =
    listWith
        False
        toolbox
        args
            { listingArgRecursive = True
            , listingArgIncludeHidden = False
            , listingArgNamePatterns = []
            }

listWith ::
    Bool ->
    Toolbox ->
    ListingArgs ->
    IO (Either DeveloperToolError DirectoryListingResult)
listWith canListOneLevel toolbox args = do
    let path = listingArgPath args
        fs = toolboxFs toolbox
    access <- checkSandboxPath toolbox path
    case access of
        Left refusal -> pure $ Left $ DirectoryScopeError refusal
        Right () -> do
            -- A recursive listing leaves build and vendor trees out unless
            -- asked (one level lists them: the model sees they exist).
            ignored <-
                if listingArgRecursive args && not (listingArgIncludeIgnored args)
                    then Just <$> fsIgnoredPaths fs (listingArgIncludeHidden args) path
                    else pure Nothing
            let op =
                    ListDirectoryOp
                        { targetPath = path
                        , filters = map NameFilter (listingArgNamePatterns args)
                        , recursive = listingArgRecursive args
                        , includeHidden = listingArgIncludeHidden args
                        , skipPaths = maybe [] ignoredPaths ignored
                        }
            result <- fs.fsListTree op
            pure $ case result of
                Left err -> Left $ DirectoryScopeError $ scopeErrorText err
                Right entries -> Right $ (mkListingResult canListOneLevel args entries){listingIgnored = ignored}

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
                                <> pathErrorText err
                                <> "): only paths inside the sandbox can be listed or searched."
