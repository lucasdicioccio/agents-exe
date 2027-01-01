{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Whether what an agent was loaded from is still the same, so that a
reload of the agent files ("System.Agents.Host") can keep the agent it has:
an agent with MCP servers then keeps them, instead of starting each again.
-}
module System.Agents.Host.Fingerprint (treeFingerprint, treeMark) where

import Control.Concurrent.Async (poll)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (IOException, try)
import Data.List (sort)
import qualified Data.Aeson as Aeson
import Data.Digest.Pure.MD5 (md5)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.ByteString.Lazy as LByteString
import System.Directory (listDirectory)
import System.FilePath (takeDirectory, (</>))
import Data.Time.Clock.POSIX (POSIXTime)
import System.Posix.Files (fileID, fileSize, getFileStatus, isDirectory, modificationTimeHiRes, statusChangeTimeHiRes)

import System.Agents.AgentTree (OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.ToolRegistration (ToolRegistration (..), mcp2LLMName)
import System.Agents.ToolSchema (ToolDescription (..), ToolName (..))
import System.Agents.Tools.Base (Tool (..), ToolDef (..))
import qualified System.Agents.Tools.McpToolbox as McpToolbox
import System.Agents.Tools.Params.Types (ParameterDecl (..))
import System.Agents.Tools.Secrets (SecretSource (..))
import System.Agents.Tools.Skills.Types (SkillSource (..))

{- | A digest of the files an agent and its helpers were loaded from: their
agent files, and the directories of their tools and skills (by size, time and
inode of each file). 'Nothing' when it cannot be told whether the agent would
load the same again: it reads something that is no file here (an API's
description, a repository, a default from the environment), one of its MCP
servers has stopped or lists other tools by now, or the directories are large.
-}
treeFingerprint :: OSAgentNode -> IO (Maybe Text)
treeFingerprint = fmap (fmap fst) . fingerprint

{- | The 'treeFingerprint' of an agent that has just been loaded, since this
time. 'Nothing' also when a file was written meanwhile: what was read may be
what was there before, so it must not pass for what is there now.
-}
treeMark :: POSIXTime -> OSAgentNode -> IO (Maybe Text)
treeMark started root = do
    found <- fingerprint root
    -- The clock files are stamped with is a few milliseconds coarse.
    pure $ case found of
        Just (mark, newest) | newest < started - 0.05 -> Just mark
        _ -> Nothing

-- | The digest, and when the last of the files was written.
fingerprint :: OSAgentNode -> IO (Maybe (Text, POSIXTime))
fingerprint root = fmap (\found -> (digest (map fst found), maximum (0 : map snd found))) . sequence . concat <$> mapM ofNode (nodesOf root)
  where
    digest :: [Text] -> Text
    digest = Text.pack . show . md5 . LByteString.fromStrict . TextEnc.encodeUtf8 . Text.unlines

nodesOf :: OSAgentNode -> [OSAgentNode]
nodesOf n = n : concatMap nodesOf n.osNodeChildren

ofNode :: OSAgentNode -> IO [Maybe (Text, POSIXTime)]
ofNode node
    | readsElsewhere = pure [Nothing]
    | otherwise = do
        steady <- and <$> (mapM serverIsSteady =<< readTVarIO node.osNodeMcpServers)
        if not steady
            then pure [Nothing]
            else do
                files <- mapM (walk maxDepth) (node.osNodeFile : toolPaths <> skillPaths)
                pure (Just (Text.pack (show (Aeson.encode cfg)), 0) : if length (concat files) > maxEntries then [Nothing] else map Just (concat files))
  where
    cfg = node.osNodeConfig
    dir = takeDirectory node.osNodeFile
    boxes = fromMaybe [] (Base.bashToolboxes cfg)
    skills = fromMaybe [] (Base.skillSources cfg)
    readsElsewhere =
        not (null (fromMaybe [] (Base.openApiToolboxes cfg)) && null (fromMaybe [] (Base.postgrestToolboxes cfg)))
            || or [True | SkillGitRepo _ _ <- skills]
            || or [True | Base.Capability _ <- boxes]
            || any (maybe False (not . isGiven) . (.paramDefault)) (fromMaybe [] (Base.parameters cfg))
    isGiven = \case
        Given _ -> True
        _ -> False
    toolPaths =
        [dir </> d | Just d <- [Base.toolDirectory cfg]]
            <> [dir </> Base.fsDirPath d | Base.FileSystemDirectory d <- boxes]
            <> [dir </> Base.singleToolPath t | Base.SingleTool t <- boxes]
    -- Relative to the working directory, as they are loaded.
    skillPaths = [d | SkillDirectory d <- skills]

    serverIsSteady :: McpToolbox.Toolbox -> IO Bool
    serverIsSteady box = do
        listed <- map (getToolName . mcp2LLMName box) <$> readTVarIO box.toolsList
        regs <- readTVarIO node.osNodeTools
        ended <- if isJust box.sessionResolver then pure False else isJust <$> poll box.job
        let registered = [n | r <- regs, MCPTool _ <- [r.innerTool.toolDef], let n = getToolName r.declareTool.toolDescriptionName, ("mcp_" <> box.name <> "_") `Text.isPrefixOf` n]
        pure (not ended && all (`elem` registered) listed && all (`elem` listed) registered)

maxDepth, maxEntries :: Int
maxDepth = 8
maxEntries = 5000

-- | A line for each file at or below a path, as it is now, and when it was written.
walk :: Int -> FilePath -> IO [(Text, POSIXTime)]
walk depth path =
    try (getFileStatus path) >>= \case
        Left (_ :: IOException) -> pure [(Text.pack path <> " missing", 0)]
        Right st
            | isDirectory st && depth > 0 ->
                try (listDirectory path) >>= \case
                    Left (_ :: IOException) -> pure [(Text.pack path <> " unreadable", 0)]
                    Right names -> concat <$> mapM (walk (depth - 1) . (path </>)) (sort names)
            | otherwise -> pure [(Text.pack (unwords [path, show (fileSize st), show (modificationTimeHiRes st), show (statusChangeTimeHiRes st), show (fileID st)]), statusChangeTimeHiRes st)]
