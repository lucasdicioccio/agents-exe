{-# LANGUAGE DeriveGeneric #-}

module Agq.Config (
    AgqConfig (..),
    AgqLabels (..),
    ProjectzConfig (..),
    defaultConfig,
    loadConfig,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import GHC.Generics (Generic)

data AgqLabels = AgqLabels
    { labelToBeTaken :: Text -- issue is ready to be picked up
    , labelTaken :: Text -- issue has been claimed
    , labelWait :: Text -- issue is waiting on dependencies
    , labelAgentPr :: Text -- PR was created by an agent
    , labelDoneInBranch :: Text -- issue was closed by a PR merged into a feature branch
    , labelArbitrageNeeded :: Text -- issue/PR is paused until human removes this label
    }
    deriving (Generic, Show)

instance FromJSON AgqLabels
instance ToJSON AgqLabels

defaultLabels :: AgqLabels
defaultLabels =
    AgqLabels
        { labelToBeTaken = "agq/to-be-taken"
        , labelTaken = "agq/taken"
        , labelWait = "agq/wait"
        , labelAgentPr = "agq/agent-pr"
        , labelDoneInBranch = "agq/done-in-branch"
        , labelArbitrageNeeded = "agq/arbitrage-needed"
        }

data AgqConfig = AgqConfig
    { queueDb :: FilePath
    , taskDir :: FilePath
    , sessionsDir :: FilePath
    , baseBranch :: Text
    , githubUsername :: Text
    , pollSeconds :: Int
    , lockStaleSeconds :: Int
    , defaultTries :: Int -- default tries_remaining for new tasks (clean worktree runs)
    , agentAttempts :: Int -- max agents-exe invocations per try (resuming same session)
    , hookTimeoutSeconds :: Int -- max seconds a hook may run before being killed
    , projects :: Map Text Text
    , agents :: Map Text Text
    , hooks :: Map Text Text -- label -> hook script path (relative to worktree project dir)
    , labels :: AgqLabels
    , projectz :: Maybe ProjectzConfig
    -- ^ When set, @agq projectz-process@ takes its work from a projectz
    -- project instead of the SQLite queue (see README, "projectz task source").
    }
    deriving (Generic, Show)

{- | Where agq finds its projectz project. Only 'pzBaseUrl', 'pzProject' and
'pzKeyFile' are required; the rest have defaults (see the README).
-}
data ProjectzConfig = ProjectzConfig
    { pzBaseUrl :: Text
    , pzProject :: Text
    , pzKeyFile :: FilePath
    -- ^ agq's root key (read, claim, mutate), a 0600 file outside every repository
    , pzRepoTag :: Maybe Text
    -- ^ e.g. @repo:agents-exe@: only features carrying it are taken
    , pzLabels :: Maybe [Text]
    -- ^ labels served (tag @agq:<label>@); default: the keys of 'projects'
    , pzRuntimeDir :: Maybe FilePath
    -- ^ where per-take child keys live; default @$XDG_STATE_HOME/agq/keys@
    , pzCli :: Maybe FilePath
    -- ^ the projectz CLI; default @projectz@ on PATH
    }
    deriving (Generic, Show)

pzOptions :: Aeson.Options
pzOptions =
    Aeson.defaultOptions
        { Aeson.fieldLabelModifier = lowerFirst . drop 2
        , Aeson.omitNothingFields = True
        }
  where
    lowerFirst (c : cs) = toLower c : cs
    lowerFirst [] = []

instance FromJSON ProjectzConfig where
    parseJSON = Aeson.genericParseJSON pzOptions
instance ToJSON ProjectzConfig where
    toJSON = Aeson.genericToJSON pzOptions

instance FromJSON AgqConfig
instance ToJSON AgqConfig

defaultConfig :: AgqConfig
defaultConfig =
    AgqConfig
        { queueDb = "tasks/agq.db"
        , taskDir = "tasks"
        , sessionsDir = "tasks-sessions"
        , baseBranch = "main"
        , githubUsername = "lucasdicioccio"
        , pollSeconds = 30
        , lockStaleSeconds = 7200
        , defaultTries = 3
        , agentAttempts = 1
        , hookTimeoutSeconds = 300
        , projects = Map.fromList [("root", "."), ("architect", ".")]
        , agents =
            Map.fromList
                [ ("default", "tasks-agents/kimi-agent-oneshot.json")
                , ("architect", "tasks-agents/kimi-architect.json")
                ]
        , hooks =
            Map.fromList
                [("default", "git-agent-task.sh")]
        , labels = defaultLabels
        , projectz = Nothing
        }

loadConfig :: FilePath -> IO AgqConfig
loadConfig path = do
    bs <- LBS.readFile path
    case Aeson.eitherDecode bs of
        Left err -> do
            putStrLn $ "Warning: failed to parse " <> path <> ": " <> err
            putStrLn "Using default config."
            return defaultConfig
        Right cfg -> return cfg
