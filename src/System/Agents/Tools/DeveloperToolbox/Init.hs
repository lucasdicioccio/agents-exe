{-# LANGUAGE OverloadedRecordDot #-}

{- |
Initialization for the DeveloperToolbox.

This module provides the initializeToolbox function for creating
a Toolbox runtime from a configuration description.
-}
module System.Agents.Tools.DeveloperToolbox.Init (
    initializeToolbox,
) where

import Data.Maybe (isJust)
import Data.Time (getCurrentTime)
import System.Agents.Tools.ToolFs (hostFs)
import Prod.Tracer (Tracer (..))

import System.Agents.Base (DeveloperToolCapability (..), DeveloperToolboxDescription (..), defaultDeveloperFileSandbox, effectiveFileSandbox)
import System.Agents.FileSandbox (FileSandbox (..))
import System.Agents.Tools.DeveloperToolbox.Types (
    Toolbox (..),
    Trace (..),
    emptyEditSessionStore,
    emptySnapshotStore,
 )

-- | File-related capabilities that require sandbox validation.
fileCapabilities :: [DeveloperToolCapability]
fileCapabilities =
    [ DevToolReadFileRange
    , DevToolWriteFileRange
    , DevToolPatchFile
    , DevToolSearchFiles
    ]

{- | Initialize a developer toolbox from a description.

This function creates a 'Toolbox' value from a 'DeveloperToolboxDescription',
validating the configuration and preparing the runtime state.

Returns an error if the configuration is invalid.
-}
initializeToolbox ::
    Tracer IO Trace ->
    DeveloperToolboxDescription ->
    IO (Either String Toolbox)
initializeToolbox _tracer desc = do
    -- Validate that we have at least one capability
    if null desc.developerToolboxCapabilities
        then pure $ Left "Developer toolbox must have at least one capability enabled"
        else if DevToolBuildCommand `elem` desc.developerToolboxCapabilities && maybe True null desc.developerToolboxBuildCommand
            then pure $ Left "Developer toolbox capability build-command requires a non-empty buildCommand"
        else do
            -- Create the file sandbox if any file-related capability is
            -- enabled, or if one is configured: list-directory and
            -- traverse-directory check it too, and a toolbox with only those
            -- used to drop a configured sandbox and list any directory.
            let config = effectiveFileSandbox defaultDeveloperFileSandbox desc.developerToolboxFileSandbox
            mFileSandbox <-
                if any (`elem` desc.developerToolboxCapabilities) fileCapabilities || isJust desc.developerToolboxFileSandbox
                    then do
                        createdAt <- getCurrentTime
                        let sandbox =
                                FileSandbox
                                    { sandboxId = error "sandboxId not used for validation"
                                    , sandboxConfig = config
                                    , sandboxCreatedAt = createdAt
                                    }
                        pure $ Just sandbox
                    else pure Nothing

            {- Snapshots are always available: write-file-range and patch-file
            automatically record before/after snapshots of every edit, and
            restore-file can roll back to any of them. This used to require
            explicitly enabling the (now-deprecated, no-op) 'snapshot'
            capability.
            -}
            mSnapshotStore <- Just <$> emptySnapshotStore

            -- Create edit session store if write-file-range is enabled, to support
            -- multi-turn editing sessions pinned to an original snapshot.
            mEditSessionStore <-
                if DevToolWriteFileRange `elem` desc.developerToolboxCapabilities
                    then Just <$> emptyEditSessionStore
                    else pure Nothing

            let toolbox =
                    Toolbox
                        { toolboxName = desc.developerToolboxName
                        , toolboxDescription = desc.developerToolboxDescription
                        , toolboxCapabilities = desc.developerToolboxCapabilities
                        , toolboxConfig = desc
                        , toolboxFileSandbox = mFileSandbox
                        , toolboxSnapshotStore = mSnapshotStore
                        , toolboxEditSessionStore = mEditSessionStore
                        , toolboxFs = hostFs
                        }
            pure $ Right toolbox
