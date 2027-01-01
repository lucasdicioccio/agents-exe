{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Where an agent, and the helpers it can call, call their models: what a
client has to know before it gives a key to a session of that agent.

For an agent whose template waits for values this comes in two parts. The
addresses are those of the agent files read with some values, as a session
does it. That they hold for all values, or which values they depend on, is
found by following the templates with unknown values
("System.Agents.FileLoader.TemplateDepends"): what could change is never
shown as an address.
-}
module System.Agents.AgentAddresses (
    AgentAddresses (..),
    HelperAddress (..),
    addressesOf,
    openAddressesOf,
    unknownAddresses,
    sameKey,
) where

import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.AgentTree (agentHasSpawnSession)
import qualified System.Agents.Base as Base
import System.Agents.FileLoader.TemplateDepends (Part, Unsure (..), partAt, partItems, partParams, partValue)
import System.Agents.ModelAddress (agentAddress, renderAddress)
import System.Agents.Tools.Params.Types (ParamName)

-- | The answer a client gets (@model_address@).
data AgentAddresses = AgentAddresses
    { aaAddress :: Maybe Text
    -- ^ Only when it is the address whatever the values are. Never with credentials.
    , aaDependsOn :: [ParamName]
    {- ^ The values to give before the address, the key and the helpers are
    known. A value that is not named here has no influence on them.
    -}
    , aaDetermined :: Bool
    -- ^ 'False' when that could not be found out: 'aaDependsOn' then names every value.
    , aaHelpers :: [HelperAddress]
    , aaHelpersComplete :: Bool
    {- ^ 'False' when the agent can call models that 'aaHelpers' does not
    list: the helpers are not known, or it may start sessions of any agent
    (@spawn-session@).
    -}
    }
    deriving (Show, Eq)

-- | An agent below the agent: a helper, or a helper's helper.
data HelperAddress = HelperAddress
    { haAgent :: Text
    , haAddress :: Maybe Text
    , haDependsOn :: [ParamName]
    , haSameKey :: Bool
    -- ^ It calls its model with the key the agent uses, or may do so.
    }
    deriving (Show, Eq)

instance Aeson.ToJSON AgentAddresses where
    toJSON a =
        Aeson.object $
            ["address" .= t | Just t <- [a.aaAddress]]
                <> [ "depends_on" .= a.aaDependsOn
                   , "determined" .= a.aaDetermined
                   , "helpers" .= a.aaHelpers
                   , "helpers_complete" .= a.aaHelpersComplete
                   ]

instance Aeson.FromJSON AgentAddresses where
    parseJSON = Aeson.withObject "AgentAddresses" $ \o ->
        AgentAddresses <$> o .:? "address" <*> o .: "depends_on" <*> o .: "determined" <*> o .: "helpers" <*> o .: "helpers_complete"

instance Aeson.ToJSON HelperAddress where
    toJSON h =
        Aeson.object $
            ["agent" .= h.haAgent]
                <> ["address" .= t | Just t <- [h.haAddress]]
                <> ["depends_on" .= h.haDependsOn, "same_key" .= h.haSameKey]

instance Aeson.FromJSON HelperAddress where
    parseJSON = Aeson.withObject "HelperAddress" $ \o ->
        HelperAddress <$> o .: "agent" <*> o .:? "address" <*> o .: "depends_on" <*> o .: "same_key"

-- | Whether two agents call their models with one key: one that is typed, or a stored one.
sameKey :: Base.Agent -> Base.Agent -> Bool
sameKey a b = typed || stored
  where
    typed = maybe False ((== Base.apiKeyParam b) . Just) (Base.apiKeyParam a)
    stored = not (Text.null (Base.apiKeyId a)) && Base.apiKeyId a == Base.apiKeyId b

-- | An agent as it runs, and all the agents below it.
addressesOf :: Base.Agent -> [Base.Agent] -> AgentAddresses
addressesOf root below =
    AgentAddresses
        { aaAddress = shown root
        , aaDependsOn = []
        , aaDetermined = True
        , aaHelpers = sortOn (.haAgent) [HelperAddress (Base.slug h) (shown h) [] (sameKey root h) | h <- helpers]
        , aaHelpersComplete = not (any agentHasSpawnSession (root : helpers))
        }
  where
    helpers = distinct (Set.singleton (Base.slug root)) below
    shown = fmap renderAddress . agentAddress
    distinct _ [] = []
    distinct seen (h : hs)
        | Base.slug h `Set.member` seen = distinct seen hs
        | otherwise = h : distinct (Set.insert (Base.slug h) seen) hs

-- | The answer when nothing can be said for sure, with every value there is.
unknownAddresses :: [ParamName] -> AgentAddresses
unknownAddresses names = AgentAddresses Nothing names False [] False

{- | The same for an agent whose values are still to come: the agent and those
below it as they are with some values, each with what its file comes to for
all of them ('Nothing' for a file that is no template). 'Left' when
the values may decide which agents these are, or cannot be followed.
-}
openAddressesOf :: (Base.Agent, Maybe Part) -> [(Base.Agent, Maybe Part)] -> Either Unsure AgentAddresses
openAddressesOf root below = do
    rootFacts <- uncurry factsOf root
    facts <- mapM (uncurry factsOf) below
    let fixed = addressesOf (fst root) (map fst below)
        helperOf :: (Base.Agent, Maybe Part) -> Facts -> HelperAddress
        helperOf (agent, _) f =
            HelperAddress
                { haAgent = Base.slug agent
                , haAddress = if Set.null f.fUrl then (.haAddress) =<< listed (Base.slug agent) else Nothing
                , haDependsOn = Set.toList f.fUrl
                , haSameKey = keyOpen f || maybe False (.haSameKey) (listed (Base.slug agent))
                }
        listed :: Text -> Maybe HelperAddress
        listed slug = lookup slug [(h.haAgent, h) | h <- fixed.aaHelpers]
        -- An agent whose own key is open may turn out to use any helper's.
        keyOpen :: Facts -> Bool
        keyOpen f = not (Set.null (rootFacts.fKey <> f.fKey))
        helpers :: [HelperAddress]
        helpers = zipWith helperOf below facts
        depends = mconcat ([rootFacts.fUrl, rootFacts.fKey] <> map (.fKey) facts <> [f.fUrl | (h, f) <- zip helpers facts, h.haSameKey])
    pure
        fixed
            { aaAddress = if Set.null rootFacts.fUrl then fixed.aaAddress else Nothing
            , aaDependsOn = Set.toList depends
            , aaHelpers = sortOn (.haAgent) helpers
            , aaHelpersComplete = fixed.aaHelpersComplete && not (any (.fMaySpawn) (rootFacts : facts))
            }

-- | What the values may change in one agent.
data Facts = Facts
    { fUrl :: Set ParamName
    , fKey :: Set ParamName
    , fMaySpawn :: Bool
    -- ^ Whether the values decide if it may start sessions of any agent.
    }

factsOf :: Base.Agent -> Maybe Part -> Either Unsure Facts
factsOf _ Nothing = Right (Facts mempty mempty False)
factsOf agent (Just file) = do
    contents <- partAt "contents" file
    url <- partAt "modelUrl" contents
    urlParams <- partParams url
    -- What both ways of reading the file say of a fixed address is the same.
    if Set.null urlParams && partValue url /= Just (Aeson.String (Base.modelUrl agent))
        then Left (Unsure "the address is not the one the agent has")
        else pure ()
    keyParams <- mconcat <$> mapM (\f -> partAt f contents >>= partParams) ["apiKeyParam", "apiKeyId"]
    fixedParts contents
    Facts urlParams keyParams <$> maySpawn contents
  where
    -- The agent's name, and which files its helpers are read from.
    fixedParts contents = do
        always "slug" =<< partAt "slug" contents
        always "toolDirectory" =<< partAt "toolDirectory" contents
        helpers <- itemsOf "extraAgents" contents
        mapM_ (\h -> mapM_ (\f -> always f =<< partAt f h) ["slug", "path"]) helpers
        boxes <- itemsOf "bashToolboxes" contents
        mapM_ toolbox boxes
    toolbox box = do
        tag <- partAt "tag" box
        if maybe False (/= "FileSystemDirectory") (partValue tag)
            then pure ()
            else always "a directory of tools" tag >> partAt "contents" box >>= partAt "Path" >>= always "a directory of tools"

    always :: Text -> Part -> Either Unsure ()
    always what part = do
        params <- partParams part
        if Set.null params then Right () else Left (Unsure (what <> " depends on " <> Text.intercalate ", " (Set.toList params)))

    itemsOf :: Text -> Part -> Either Unsure [Part]
    itemsOf what contents = partAt what contents >>= either (const (Left (Unsure (what <> " depends on a value")))) Right . partItems

    maySpawn contents = do
        boxes <- partAt "builtinToolboxes" contents
        either (const (pure True)) (fmap or . mapM spawning) (partItems boxes)
    spawning box = do
        tag <- partAt "tag" box
        if fromMaybe False ((/= "SystemToolbox") <$> partValue tag)
            then pure False
            else not . Set.null <$> ((<>) <$> partParams tag <*> (partAt "contents" box >>= partAt "Capabilities" >>= partParams))
