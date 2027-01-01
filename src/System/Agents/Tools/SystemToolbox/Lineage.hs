{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Which sessions the session that asks may look into: where it comes from
(its parents, theirs, and so on) and what comes from it.

A session comes from the one it was forked from, and from the one that called
it as a helper. Both links count, at any distance up to 'maxSteps', and a
session is never followed twice, so a cycle ends. All of it stays among the
sessions of one owner ('SessionStore.catFamily').
-}
module System.Agents.Tools.SystemToolbox.Lineage (
    Relation (..),
    unrelated,
    inScope,
    Lineage (..),
    lineageOf,
    maxSteps,
) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import System.Agents.Base (ConversationId, SessionIntrospectionScope (..))
import System.Agents.Session.Types (SessionId)
import System.Agents.SessionStore (SessionCatalog (..), SessionFamily (..), SessionNode (..), conversationIdToSessionId)
import System.Agents.Tools.SystemToolbox.Types (AskingSession (..))

-- | What a session is to the one that asks.
data Relation = Relation
    { relCurrent :: Bool
    , relParent :: Bool
    -- ^ The one that asks comes from it, directly or not.
    , relChild :: Bool
    -- ^ It comes from the one that asks, directly or not.
    }
    deriving (Show, Eq)

unrelated :: Relation
unrelated = Relation False False False

-- | Whether a scope gives access to a session with this relation.
inScope :: SessionIntrospectionScope -> Relation -> Bool
inScope scope rel = case scope of
    ScopeAll -> True
    ScopeParentsOnly -> rel.relParent
    ScopeChildrenOnly -> rel.relChild
    ScopeSubtree -> rel.relCurrent || rel.relParent || rel.relChild

-- | The surroundings of the session that asks.
data Lineage = Lineage
    { linStored :: Bool
    -- ^ Whether the session that asks is itself in the store.
    , linFind :: SessionId -> IO [SessionNode]
    -- ^ The sessions of the same owner with this id, related or not.
    , linRelation :: SessionNode -> IO Relation
    , linRelated :: IO [(SessionNode, Relation)]
    {- ^ Every session with a relation, most recently updated first. Reads
    the links of all the owner's sessions.
    -}
    }

-- | How many links away a session may be.
maxSteps :: Int
maxSteps = 1000

lineageOf :: SessionCatalog -> AskingSession -> IO Lineage
lineageOf catalog asking = do
    family <- catFamily catalog (conversationIdToSessionId asking.askConversation)
    own <- concat <$> mapM family.sfFind (Set.toList (Set.fromList [conversationIdToSessionId asking.askConversation, asking.askSession]))
    let selfIds = Set.fromList (conversationIdToSessionId asking.askConversation : asking.askSession : concatMap (.snIds) own)
        isSelf :: SessionNode -> Bool
        isSelf node = any (`Set.member` selfIds) node.snIds
        origins = maybe id (:) asking.askForkedFrom (concatMap (.snComesFrom) own)
        comesFromSelf :: SessionNode -> Bool
        comesFromSelf node = any (`Set.member` selfIds) node.snComesFrom
    ancestors <- filter (not . isSelf) . fst <$> walk maxSteps (const False) family.sfFind origins
    let ancestorIds = Set.fromList (map (.snConversationId) ancestors)
        relation :: Bool -> SessionNode -> Relation
        relation isChild node
            | isSelf node = Relation True False False
            | otherwise = Relation False (node.snConversationId `Set.member` ancestorIds) isChild
    pure
        Lineage
            { linStored = not (null own)
            , linFind = family.sfFind
            , linRelation = \node ->
                if isSelf node || comesFromSelf node
                    then pure (relation True node)
                    else (`relation` node) . snd <$> walk (maxSteps - 1) comesFromSelf family.sfFind node.snComesFrom
            , linRelated = do
                nodes <- family.sfAll
                let below = Map.fromListWith (<>) [(origin, [node]) | node <- nodes, origin <- node.snComesFrom]
                    descendants = descend below maxSteps Set.empty (Set.toList selfIds)
                -- A parent can be one that the list leaves out: an old
                -- session directory of a server is only read by id.
                let listed = Set.fromList (map (.snConversationId) nodes)
                    unlisted = filter ((`Set.notMember` listed) . (.snConversationId)) ancestors
                pure
                    [ (node, rel)
                    | node <- nodes <> unlisted
                    , let rel = relation (node.snConversationId `Set.member` descendants) node
                    , rel /= unrelated
                    ]
            }

-- | The sessions below these ids, given the direct children of each.
descend :: Map.Map SessionId [SessionNode] -> Int -> Set.Set ConversationId -> [SessionId] -> Set.Set ConversationId
descend below = go
  where
    go steps seen ids
        | steps <= 0 || null new = seen
        | otherwise = go (steps - 1) (Set.union seen (Set.fromList (map (.snConversationId) new))) (concatMap (.snIds) new)
      where
        new = [node | sid <- ids, node <- Map.findWithDefault [] sid below, node.snConversationId `Set.notMember` seen]

{- | Follow links up from these ids, nearest first and so many at most: the sessions found, and
whether one was what is looked for, which ends the walk.
-}
walk :: Int -> (SessionNode -> Bool) -> (SessionId -> IO [SessionNode]) -> [SessionId] -> IO ([SessionNode], Bool)
walk most wanted find = go most Set.empty []
  where
    go :: Int -> Set.Set SessionId -> [SessionNode] -> [SessionId] -> IO ([SessionNode], Bool)
    go steps seen found ids
        | steps <= 0 || null new = pure (found, False)
        | otherwise = do
            nodes <- concat <$> mapM find new
            if any wanted nodes
                then pure (found <> nodes, True)
                else go (steps - 1) (foldr Set.insert seen (new <> concatMap (.snIds) nodes)) (found <> nodes) (concatMap (.snComesFrom) nodes)
      where
        new = Set.toList (Set.fromList ids `Set.difference` seen)
