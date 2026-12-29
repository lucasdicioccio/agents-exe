{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Provides a runtime value capable to load and reload bash tools from multiple sources.

This module supports loading tools from:
- Multiple filesystem directories (with optional basename filtering)
- Single executable files

Note that reloads are asynchronous.

Note: Relative paths are always resolved relative to the execution's current
working directory.
-}
module System.Agents.Tools.BashToolbox where

import Control.Concurrent.STM (STM, atomically)
import Control.Concurrent.STM.TMVar (TMVar, newEmptyTMVarIO, takeTMVar, tryPutTMVar)
import Data.Either (partitionEithers)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Prod.Background as Background
import Prod.Tracer (Tracer, contramap)
import System.FilePath (takeFileName)

import System.Agents.Base (BashToolboxDescription (..), FileSystemDirectoryDescription (..), SingleToolDescription (..))
import System.Agents.Tools.Activation (Activation)
import qualified System.Agents.Tools.Bash as BashTools
import qualified System.Agents.Tools.ScriptCheck as ScriptCheck
import System.Agents.Tools.Bindings.Types (Binding)

-------------------------------------------------------------------------------

-- | Trace events for monitoring bash toolbox operations.
data Trace
    = BashToolsLoadingTrace !BashTools.LoadTrace
    | ReloadToolsTrace !(Background.Track [BashTools.ScriptDescription])
    | SourceLoadingError !FilePath String
    | {- | A capability's backends were probed at load: the capability, the
      active backend (if any), and the probes that ran, in order.
      -}
      CapabilitySelected !Text !(Maybe Text) ![ScriptCheck.ProbeResult]
    deriving (Show)

-------------------------------------------------------------------------------

{- | A source of bash tools.
Tracks the source configuration and the tools loaded from it.
-}
data ToolSource
    = -- | Directory source with filter, full path, activation and bindings config
      DirectorySource FilePath (Maybe Text) FilePath (Maybe Activation) [Binding]
    | -- | Single executable file with activation and bindings config
      SingleSource FilePath (Maybe Activation) [Binding]
    deriving (Show)

-- | Get the source path for display/tracing.
sourcePath :: ToolSource -> FilePath
sourcePath (DirectorySource origPath _ _ _ _) = origPath
sourcePath (SingleSource path _ _) = path

-- | Get the resolved path for loading.
resolvedPath :: ToolSource -> FilePath
resolvedPath (DirectorySource _ _ resolved _ _) = resolved
resolvedPath (SingleSource path _ _) = path

-- | Get the activation configuration for this source.
sourceActivation :: ToolSource -> Maybe Activation
sourceActivation (DirectorySource _ _ _ activation _) = activation
sourceActivation (SingleSource _ activation _) = activation

-- | Get the partial-application bindings configured for this source.
sourceBindings :: ToolSource -> [Binding]
sourceBindings (DirectorySource _ _ _ _ bindings) = bindings
sourceBindings (SingleSource _ _ bindings) = bindings

-------------------------------------------------------------------------------

-- | Background bash tools state for a single source.
data BackgroundBashTools = BackgroundBashTools
    { source :: ToolSource
    , tools :: Background.BackgroundVal [BashTools.ScriptDescription]
    , triggerReload :: STM Bool
    }

-- | Collection of background bash tools from multiple sources.
data MultiSourceBashTools = MultiSourceBashTools
    { sources :: [BackgroundBashTools]
    , triggerAllReloads :: STM Bool
    }

-------------------------------------------------------------------------------

{- | Convert a BashToolboxDescription to a ToolSource. Its path is absolute
(see "System.Agents.AgentTree.ToolPaths").

A 'Capability' is not a source: its backends are loaded and selected by
"System.Agents.Tools.Capability", so it has none here.
-}
descriptionToSource :: BashToolboxDescription -> Maybe ToolSource
descriptionToSource (FileSystemDirectory desc) =
    Just $ DirectorySource desc.fsDirPath desc.fsDirBasenameFilter desc.fsDirPath desc.fsDirActivation (fromMaybe [] desc.fsDirBindings)
descriptionToSource (SingleTool desc) =
    Just $ SingleSource desc.singleToolPath desc.singleToolActivation (fromMaybe [] desc.singleToolBindings)
descriptionToSource (Capability _) = Nothing

-------------------------------------------------------------------------------

-- | Loading error type.
data LoadingError
    = LoadingError String [BashTools.InvalidScriptError]
    deriving (Show)

{- | Initialize multiple bash tool sources.

This creates background loaders for each source, allowing async reloading.

The paths of the descriptions are absolute.
-}
initializeMultiSourceToolbox ::
    Tracer IO Trace ->
    [BashToolboxDescription] ->
    IO (Either LoadingError MultiSourceBashTools)
initializeMultiSourceToolbox tracer descriptions = do
    let toolSources = mapMaybe descriptionToSource descriptions
    results <- mapM (initializeSource tracer) toolSources
    let (errors, bgTools) = partitionEithers results
    if null errors
        then do
            -- Combine all reload triggers into one
            let combinedTrigger = fmap or $ sequence $ map triggerReload bgTools
            pure $ Right $ MultiSourceBashTools bgTools combinedTrigger
        else
            pure $ Left $ LoadingError "errors when loading tool sources" (concatMap extractScriptErrors errors)
  where
    extractScriptErrors :: LoadingError -> [BashTools.InvalidScriptError]
    extractScriptErrors (LoadingError _ errs) = errs

-- | Initialize a single tool source.
initializeSource ::
    Tracer IO Trace ->
    ToolSource ->
    IO (Either LoadingError BackgroundBashTools)
initializeSource tracer toolSource = case toolSource of
    DirectorySource _ mFilter path _ _ -> initializeDirectorySource tracer mFilter path toolSource
    SingleSource path _ _ -> initializeSingleSource tracer path toolSource

-- | Initialize a directory source.
initializeDirectorySource ::
    Tracer IO Trace ->
    Maybe Text ->
    FilePath ->
    ToolSource ->
    IO (Either LoadingError BackgroundBashTools)
initializeDirectorySource tracer mFilter path toolSource = do
    (startingTools, errs) <- loadDirectoryOnce mFilter
    if null errs
        then do
            lock <- newEmptyTMVarIO
            bgToolsVal <-
                Background.background
                    (contramap ReloadToolsTrace tracer)
                    ()
                    startingTools.scriptDescriptions
                    (const (reloadDirectoryOnTrigger lock mFilter))
            let triggerReloadTools = tryPutTMVar lock ()
            pure $ Right (BackgroundBashTools toolSource bgToolsVal triggerReloadTools)
        else do
            pure $ Left (LoadingError ("errors when loading directory: " ++ path) errs)
  where
    loadDirectoryOnce :: Maybe Text -> IO (BashTools.Scripts, [BashTools.InvalidScriptError])
    loadDirectoryOnce filterMay = do
        (scripts, errs) <- BashTools.loadDirectory (contramap BashToolsLoadingTrace tracer) path
        let filtered = case filterMay of
                Nothing -> scripts
                Just filt -> filterScriptsByBasename filt scripts
        pure (filtered, errs)

    reloadDirectoryOnTrigger :: TMVar () -> Maybe Text -> IO ([BashTools.ScriptDescription], ())
    reloadDirectoryOnTrigger lock filterMay = do
        _ <- atomically $ takeTMVar lock
        (scripts, _) <- loadDirectoryOnce filterMay
        pure (scripts.scriptDescriptions, ())

-- | Initialize a single tool source.
initializeSingleSource ::
    Tracer IO Trace ->
    FilePath ->
    ToolSource ->
    IO (Either LoadingError BackgroundBashTools)
initializeSingleSource tracer path toolSource = do
    result <- loadScriptOnce
    case result of
        Left err -> pure $ Left (LoadingError ("error when loading script: " ++ path) [err])
        Right scripts -> do
            lock <- newEmptyTMVarIO
            bgToolsVal <-
                Background.background
                    (contramap ReloadToolsTrace tracer)
                    ()
                    scripts
                    (const (reloadScriptOnTrigger lock))
            let triggerReloadTools = tryPutTMVar lock ()
            pure $ Right (BackgroundBashTools toolSource bgToolsVal triggerReloadTools)
  where
    -- One script may expose several tools (one per subcommand).
    loadScriptOnce :: IO (Either BashTools.InvalidScriptError [BashTools.ScriptDescription])
    loadScriptOnce = BashTools.loadScriptTools (contramap BashToolsLoadingTrace tracer) path

    reloadScriptOnTrigger :: TMVar () -> IO ([BashTools.ScriptDescription], ())
    reloadScriptOnTrigger lock = do
        _ <- atomically $ takeTMVar lock
        result <- loadScriptOnce
        case result of
            Left _ -> pure ([], ()) -- Keep empty on error, will retry on next reload
            Right scripts -> pure (scripts, ())

{- | Filter scripts by basename filter.
Only keeps scripts whose filename contains the filter string.
-}
filterScriptsByBasename :: Text -> BashTools.Scripts -> BashTools.Scripts
filterScriptsByBasename filt scripts =
    let filteredDescs = filter matchesFilter scripts.scriptDescriptions
        matchesFilter :: BashTools.ScriptDescription -> Bool
        matchesFilter desc = Text.isInfixOf filt (Text.pack $ takeFileName desc.scriptPath)
     in scripts{BashTools.scriptDescriptions = filteredDescs}

-------------------------------------------------------------------------------

{- | Legacy compatibility: Initialize a single directory toolbox.

This is kept for backward compatibility with existing code.
Note: The path is resolved relative to the current working directory.
-}
initializeBackroundToolbox ::
    Tracer IO Trace ->
    FilePath ->
    IO (Either LoadingError BackgroundBashTools)
initializeBackroundToolbox tracer tooldir = do
    let toolSource = DirectorySource tooldir Nothing tooldir Nothing []
    initializeSource tracer toolSource

-- | Read all tools from a multi-source toolbox along with their activation and bindings config.
readMultiSourceTools :: MultiSourceBashTools -> IO [(Maybe Activation, [Binding], [BashTools.ScriptDescription])]
readMultiSourceTools multi = do
    mapM readSourceTools multi.sources
  where
    readSourceTools :: BackgroundBashTools -> IO (Maybe Activation, [Binding], [BashTools.ScriptDescription])
    readSourceTools bg = do
        scripts <- Background.readBackgroundVal bg.tools
        pure (sourceActivation bg.source, sourceBindings bg.source, scripts)
