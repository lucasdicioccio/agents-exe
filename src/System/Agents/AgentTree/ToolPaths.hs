{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where the paths of an agent's bash tools (@toolDirectory@,
@bashToolboxes@) lead.

A relative path starts from the directory of the agent file, for the bash
tools as for the agent files in the same directory. It used to start from the
working directory for the bash tools, so what is there is still used, and a
'ToolPathWarning' says what to write instead:

* nothing beside the agent file: what the working directory has is used;
* a directory in both places: the agent has the tools of its own, and those
  of the other one are added, but for names it has already;
* a single tool, or a backend, in both places: the agent's own is used.
-}
module System.Agents.AgentTree.ToolPaths (
    ToolSourcePath (..),
    ToolPaths (..),
    ToolPathWarning (..),
    AddedTools (..),
    addedWarning,
    sourcePath,
    resolveToolPaths,
    resolveBackends,
    toolPathWarning,
) where

import Control.Exception (IOException, try)
import Control.Monad (filterM)
import qualified Data.List as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, getCurrentDirectory)
import System.FilePath (dropTrailingPathSeparator, isAbsolute, joinPath, normalise, splitDirectories, takeDirectory, takeFileName, (</>))

import System.Agents.Base (
    Agent (..),
    BashToolboxDescription (..),
    CapabilityDescription (..),
    FileSystemDirectoryDescription (..),
    SingleToolDescription (..),
 )

-- | A directory of tools or a single tool of an agent, by absolute paths.
data ToolSourcePath = ToolSourcePath
    { tspField :: Text
    -- ^ The field of the agent file that names it.
    , tspDescription :: BashToolboxDescription
    -- ^ What to load, its path absolute.
    , tspAlso :: Maybe BashToolboxDescription
    {- ^ The directory that the same path leads to from the working directory,
    if it is another one that the agent does not name in its own right.
    -}
    , tspWritten :: FilePath
    }
    deriving (Show)

data ToolPaths = ToolPaths
    { tpSources :: [ToolSourcePath]
    -- ^ In the order of the agent file, @toolDirectory@ first. Capabilities are not among them.
    , tpMissing :: [Text]
    -- ^ A sentence for each path that leads nowhere.
    , tpWarnings :: [ToolPathWarning]
    }

-- | Why an agent's tools do not only come from where its file says.
data ToolPathWarning
    = {- | Field, path as written, where it was found, where it should be, and
      what to write instead.
      -}
      FromWorkingDirectory Text FilePath FilePath FilePath FilePath
    | {- | A single tool, or a backend, found in both places: field, path as
      written, the one used, the one that is not, and how to write that one.
      -}
      OwnToolUsed Text FilePath FilePath FilePath FilePath
    | AddedFromWorkingDirectory AddedTools
    | {- | Field, path as written, the working directory's directory, and why
      its tools are not added to the agent's own.
      -}
      NotAddedFromWorkingDirectory Text FilePath FilePath Text
    deriving (Show, Eq)

-- | The tools of the working directory's directory, beside those of the agent's own.
data AddedTools = AddedTools
    { atField :: Text
    , atWritten :: FilePath
    , atOwn :: FilePath
    , atOther :: FilePath
    , atAdded :: [Text]
    , atHidden :: [Text]
    -- ^ Not added: the agent has a tool of that name.
    , atToKeep :: FilePath
    -- ^ How to write 'atOther' in the agent file.
    , atToDrop :: FilePath
    -- ^ How to write 'atOwn' so that it leads nowhere else.
    }
    deriving (Show, Eq)

-- | The path of a directory of tools or a single tool.
sourcePath :: BashToolboxDescription -> FilePath
sourcePath (FileSystemDirectory d) = d.fsDirPath
sourcePath (SingleTool d) = d.singleToolPath
sourcePath (Capability _) = ""

{- | The warning about 'tspAlso', for the names of its tools: those added, and
those that the agent has already.
-}
addedWarning :: FilePath -> ToolSourcePath -> BashToolboxDescription -> [Text] -> [Text] -> IO ToolPathWarning
addedWarning baseDir source also added hidden = do
    cwd <- getCurrentDirectory
    let own = sourcePath source.tspDescription
        other = sourcePath also
    keep <- spelling cwd baseDir other
    leave <- spelling cwd baseDir own
    pure (AddedFromWorkingDirectory (AddedTools source.tspField source.tspWritten own other added hidden keep leave))

-- | The warning as a sentence, for the agent of this slug.
toolPathWarning :: Text -> ToolPathWarning -> Text
toolPathWarning agentSlug warning =
    "agent " <> agentSlug <> ": " <> case warning of
        FromWorkingDirectory field written used own instead ->
            field <> " " <> quoted written <> " is not beside the agent file (" <> path own <> "), so " <> path used
                <> " is used, from the working directory. Write " <> quoted instead <> " instead: relative paths start from the agent file's directory"
        OwnToolUsed field written own other instead ->
            field <> " " <> quoted written <> " is " <> path own <> ", beside the agent file, and no longer " <> path other
                <> ", from the working directory. To use that one, write " <> quoted instead
        AddedFromWorkingDirectory a ->
            a.atField <> " " <> quoted a.atWritten <> " is " <> path a.atOwn <> ", beside the agent file. The working directory has "
                <> path a.atOther <> ", which was used until now"
                <> (if null a.atAdded then "" else ", so its tools are added: " <> Text.intercalate ", " a.atAdded)
                <> ". "
                <> ( if null a.atHidden
                        then ""
                        else "Not added, as the agent has its own of that name: " <> Text.intercalate ", " a.atHidden <> ". "
                   )
                <> ( if null a.atHidden
                        then "To keep them, add an entry with the path " <> quoted a.atToKeep <> " to bashToolboxes"
                        else "To use that directory instead, write " <> quoted a.atToKeep <> " for " <> a.atField
                   )
                <> "; to go without it, write " <> quoted a.atToDrop <> " for " <> a.atField
        NotAddedFromWorkingDirectory field written other why ->
            field <> " " <> quoted written <> " is read beside the agent file; the tools of " <> path other
                <> ", from the working directory, are left out, as some do not load: " <> why
  where
    path = Text.pack

quoted :: FilePath -> Text
quoted p = "\"" <> Text.pack p <> "\""

-- | Where a path leads.
data Found
    = -- | What the agent file names, and the other one that the working directory has.
      Own FilePath (Maybe FilePath)
    | -- | Only the working directory has it; and where it should be.
      WorkingDirectoryOnly FilePath FilePath
    | -- | The paths tried.
      Nowhere [FilePath]

{- | The directories and single tools of an agent, for the directory of its
file (relative to the working directory or absolute).
-}
resolveToolPaths :: FilePath -> Agent -> IO ToolPaths
resolveToolPaths baseDir agent = do
    cwd <- getCurrentDirectory
    let entries =
            [("toolDirectory", FileSystemDirectory (FileSystemDirectoryDescription Nothing dir Nothing Nothing Nothing Nothing)) | Just dir <- [toolDirectory agent]]
                <> [("bashToolboxes", d) | d <- fromMaybe [] (bashToolboxes agent)]
    found <- concat <$> mapM (find cwd) entries
    let named = [p | (_, _, _, Own p _) <- found] <> [p | (_, _, _, WorkingDirectoryOnly p _) <- found]
    namedIds <- mapM identity named
    results <- mapM (result cwd namedIds) found
    pure
        ToolPaths
            { tpSources = [s | (Just s, _, _) <- results]
            , tpMissing = concat [m | (_, m, _) <- results]
            , tpWarnings = concat [w | (_, _, w) <- results]
            }
  where
    find cwd (field, d) = case d of
        FileSystemDirectory desc -> do
            let written = fromMaybe "" desc.fsDirRoot </> desc.fsDirPath
                -- an absolute root was ignored
                before = if isAbsolute written then desc.fsDirPath else written
            f <- locate doesDirectoryExist canonicalDirectory cwd baseDir written before
            pure [(field, d, written, f)]
        SingleTool desc -> do
            f <- locate doesFileExist canonicalFile cwd baseDir desc.singleToolPath desc.singleToolPath
            pure [(field, d, desc.singleToolPath, f)]
        Capability _ -> pure []

    result cwd namedIds (field, d, written, found) =
        let source p also = Just (ToolSourcePath field (at p d) (flip at d <$> also) written)
         in case found of
                Nowhere tried -> pure (Nothing, [missing field written tried], [])
                WorkingDirectoryOnly used own -> do
                    instead <- spelling cwd baseDir used
                    pure (source used Nothing, [], [FromWorkingDirectory field written used own instead])
                Own own Nothing -> pure (source own Nothing, [], [])
                Own own (Just other) -> do
                    otherId <- identity other
                    case d of
                        FileSystemDirectory _
                            | otherId `elem` namedIds -> pure (source own Nothing, [], [])
                            | otherwise -> pure (source own (Just other), [], [])
                        _ | otherId `elem` namedIds -> pure (source own Nothing, [], [])
                        _ -> do
                            instead <- spelling cwd baseDir other
                            pure (source own Nothing, [], [OwnToolUsed field written own other instead])

    at p (FileSystemDirectory desc) = FileSystemDirectory desc{fsDirRoot = Nothing, fsDirPath = p}
    at p (SingleTool desc) = SingleTool desc{singleToolPath = p}
    at _ d@(Capability _) = d

    missing field written tried =
        field <> " " <> quoted written <> " does not exist; tried "
            <> Text.intercalate " and " (zipWith (<>) (map Text.pack tried) (if length tried > 1 then [" (beside the agent file)", " (from the working directory)"] else [""]))
            <> (if take 1 written == "~" then ". A ~ is not expanded: write the whole path" else "")

{- | The backends of a capability by absolute paths, in their order, with the
warnings, and a sentence for each that is nowhere (which is an error only
when no other backend works).
-}
resolveBackends :: FilePath -> CapabilityDescription -> IO (CapabilityDescription, [Text], [ToolPathWarning])
resolveBackends baseDir cap = do
    cwd <- getCurrentDirectory
    results <- mapM (one cwd) cap.capBackends
    pure (cap{capBackends = [p | (p, _, _) <- results]}, concat [m | (_, m, _) <- results], concat [w | (_, _, w) <- results])
  where
    field = "backend of " <> cap.capName
    one cwd written =
        locate doesFileExist canonicalFile cwd baseDir written written >>= \found -> case found of
            Nowhere tried ->
                pure (fromMaybe written (List.find (const True) tried), [quoted written <> " does not exist; tried " <> Text.intercalate " and " (map Text.pack tried)], [])
            WorkingDirectoryOnly used own -> do
                instead <- spelling cwd baseDir used
                pure (used, [], [FromWorkingDirectory field written used own instead])
            Own own Nothing -> pure (own, [], [])
            Own own (Just other) -> do
                instead <- spelling cwd baseDir other
                pure (own, [], [OwnToolUsed field written own other instead])

{- | Looks for a path beside the agent file, and from the working directory
for the path as it was read there. Where both are one, it is spelled as from
the working directory, as before.
-}
locate :: (FilePath -> IO Bool) -> (FilePath -> IO FilePath) -> FilePath -> FilePath -> FilePath -> FilePath -> IO Found
locate exists canonical cwd baseDir written before = do
    let own = dropTrailingPathSeparator (normalise (cwd </> baseDir </> written))
        other = dropTrailingPathSeparator (cwd </> before)
    ownThere <- exists own
    otherThere <- exists other
    ownId <- identity own
    otherId <- identity other
    if ownThere && otherThere && ownId == otherId
        then pure (Own other Nothing)
        else case (ownThere, otherThere) of
            (True, there) -> do
                spelled <- canonical own
                pure (Own spelled (if there then Just other else Nothing))
            (False, True) -> pure (WorkingDirectoryOnly other own)
            (False, False) -> pure (Nowhere (List.nub [own, normalise other]))

-- | A path without @..@ and symbolic links, or as it is when it can't be read.
identity :: FilePath -> IO FilePath
identity p = either (\e -> const p (e :: IOException)) id <$> try (canonicalizePath p)

canonicalDirectory :: FilePath -> IO FilePath
canonicalDirectory = identity

-- | The file keeps its name, which can be a symbolic link: a backend is known by it.
canonicalFile :: FilePath -> IO FilePath
canonicalFile p = (</> takeFileName p) <$> identity (takeDirectory p)

{- | How to write a path in an agent file so that it leads there and nowhere
else, whatever is in the working directory now: relative if possible.
-}
spelling :: FilePath -> FilePath -> FilePath -> IO FilePath
spelling cwd baseDir target = do
    base <- identity (cwd </> baseDir)
    targetId <- identity target
    let up = splitDirectories base
        down = splitDirectories targetId
        common = length (takeWhile id (zipWith (==) up down))
        rel = joinPath (map (const "..") (drop common up) <> drop common down)
        plain = if null rel then "." else rel
        good p = do
            there <- identity (base </> p)
            elsewhere <- identity (cwd </> p)
            clash <- if elsewhere == targetId then pure False else (||) <$> doesDirectoryExist elsewhere <*> doesFileExist elsewhere
            pure (there == targetId && not clash)
    fromMaybe target . List.find (const True) <$> filterM good [plain, normalise (".." </> takeFileName base </> plain)]
