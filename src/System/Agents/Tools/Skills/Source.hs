{-# LANGUAGE OverloadedRecordDot #-}

{- | Skill source loading from directories and git repositories.

This module handles loading skills from various sources:
- Local directories (recursively searched for SKILL.md files)
- Git repositories (cloned into the user's cache directory and then searched,
  see "System.Agents.Tools.Skills.Git")
-}
module System.Agents.Tools.Skills.Source (
    Trace (..),
    loadSkillsFromSource,
    loadSkillsFromSourceWith,
    loadSkillsFromSources,
    traceWarning,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import Prod.Tracer (Tracer, contramap, runTracer)

import System.Agents.Tools.Skills.Git (Checkout (..), GitSettings, checkoutRepository, checkoutSubdirectory, defaultGitSettings, redactAddress)
import System.Agents.Tools.Skills.Parser (parseSkillDirectory)
import qualified System.Agents.Tools.Skills.Parser as SkillsParser
import System.Agents.Tools.Skills.Types

data Trace
    = ParserTrace !SkillsParser.Trace
    | -- | A git source is at this commit (address without its password)
      GitSourceLoaded !Text !Text
    | -- | A git source could not be read, for this reason: its last commit is used
      GitSourceStale !Text !Text !Text
    deriving (Show)

-- | What a person should hear about, if anything.
traceWarning :: Trace -> Maybe Text
traceWarning (GitSourceStale _ commit reason) =
    Just $ "skills: " <> reason <> ". Using the files of its commit " <> Text.take 12 commit <> ", from an earlier load"
traceWarning _ = Nothing

-------------------------------------------------------------------------------
-- Loading from Sources
-------------------------------------------------------------------------------

{- | Load skills from a single source.

For directories: recursively searches for SKILL.md files.
For git repos: the same, in a copy of the repository that stays there, since
the scripts' paths point into it.
-}
loadSkillsFromSource :: Tracer IO Trace -> SkillSource -> IO (Either Text SkillsStore)
loadSkillsFromSource tracer source = do
    settings <- defaultGitSettings
    loadSkillsFromSourceWith settings tracer source

-- | 'loadSkillsFromSource', with where and how git repositories are cloned.
loadSkillsFromSourceWith :: GitSettings -> Tracer IO Trace -> SkillSource -> IO (Either Text SkillsStore)
loadSkillsFromSourceWith _ tracer (SkillDirectory path) = loadDirectory tracer path
loadSkillsFromSourceWith settings tracer (SkillGitRepo url mSubdir) = do
    checked <- checkoutRepository settings url
    case checked of
        Left err -> pure $ Left err
        Right checkout -> do
            runTracer tracer $ case checkout.checkoutStale of
                Nothing -> GitSourceLoaded (redactAddress url) checkout.checkoutCommit
                Just reason -> GitSourceStale (redactAddress url) checkout.checkoutCommit reason
            checkoutSubdirectory url checkout mSubdir >>= either (pure . Left) (loadDirectory tracer)

loadDirectory :: Tracer IO Trace -> FilePath -> IO (Either Text SkillsStore)
loadDirectory tracer path =
    fmap (foldr insertSkill emptySkillsStore) <$> parseSkillDirectory (contramap ParserTrace tracer) path

{- | Load skills from multiple sources.

Skills from later sources override skills from earlier sources if there
are name conflicts (last write wins).
-}
loadSkillsFromSources :: Tracer IO Trace -> [SkillSource] -> IO (Either Text SkillsStore)
loadSkillsFromSources tracer sources = do
    results <- mapM (loadSkillsFromSource tracer) sources
    let (errors, stores) = partitionEithers results
    if not (null errors)
        then return $ Left $ Text.intercalate "; " errors
        else return $ Right $ mconcat stores

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers = foldr go ([], [])
  where
    go (Left a) (as, bs) = (a : as, bs)
    go (Right b) (as, bs) = (as, b : bs)
