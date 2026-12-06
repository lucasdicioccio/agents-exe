{- | The pure half of agq's projectz task source: reading the pinned plan and
the feature list, picking what agq may take, and assembling the prompt.

Everything here works on the JSON the projectz server returns
(@GET /projects/:id/overview@, @GET /projects/:id/features@,
@GET /projects/:id/notes@), so it can be tested on fixtures without a server.
-}
module Agq.Projectz.Plan (
    -- * Plan
    PlanCard (..),
    parseOverviewCards,
    FeatureInfo (..),
    parseFeatures,
    labelTag,
    Verdict (..),
    verdictText,
    judgeCards,
    firstEligible,

    -- * Prompt
    Note (..),
    parseNotes,
    buildPrompt,
    prMarker,
    tailLines,
    taskNameFor,
) where

import Data.Aeson (Value (..), (.:), (.:?), (.!=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither, withObject)
import Data.List (find, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

-- ---------------------------------------------------------------------------
-- Plan
-- ---------------------------------------------------------------------------

-- | One card of the pinned plan's steps, with only what the pick reads.
data PlanCard = PlanCard
    { cardId :: Text
    , cardName :: Text
    , cardVirtual :: Bool
    , cardPlanState :: Maybe Text
    , cardDone :: Bool
    , cardBlocked :: Bool
    , cardTaken :: Bool
    , cardWithheldFromYou :: Bool
    , cardStatus :: Text
    }
    deriving (Show, Eq)

-- | The cards of @GET /overview@, steps in index order, cards in plan order.
parseOverviewCards :: Value -> Either String [PlanCard]
parseOverviewCards = parseEither $ withObject "overview" $ \o -> do
    steps <- o .:? "steps" .!= []
    indexed <- mapM step steps
    pure $ concatMap snd (sortOn fst indexed)
  where
    step :: Value -> Parser (Int, [PlanCard])
    step = withObject "step" $ \s -> do
        ix <- s .:? "index" .!= 0
        fs <- s .:? "features" .!= []
        cards <- mapM card fs
        pure (ix, cards)
    card :: Value -> Parser PlanCard
    card = withObject "card" $ \c -> do
        cid <- c .:? "id" .!= ""
        name <- c .:? "name" .!= ""
        virt <- c .:? "virtual" .!= False
        ps <- c .:? "planState"
        done <- c .:? "done" .!= False
        blocked <- c .:? "blocked" .!= False
        taken <- c .:? "taken"
        withheld <- c .:? "withheldFromYou" .!= False
        st <- c .:? "status" .!= ""
        pure
            PlanCard
                { cardId = cid
                , cardName = name
                , cardVirtual = virt || Text.null cid
                , cardPlanState = ps
                , cardDone = done
                , cardBlocked = blocked
                , cardTaken = maybe False (/= Null) (taken :: Maybe Value)
                , cardWithheldFromYou = withheld
                , cardStatus = st
                }

-- | A feature of @GET /features@: its tags and the agq metadata it carries.
data FeatureInfo = FeatureInfo
    { fiId :: Text
    , fiName :: Text
    , fiTags :: [Text]
    , fiBaseBranch :: Maybe Text
    -- ^ metadata @agq/base-branch@, when set
    }
    deriving (Show, Eq)

parseFeatures :: Value -> Either String (Map Text FeatureInfo)
parseFeatures = parseEither $ \v -> do
    fs <- Aeson.parseJSON v
    infos <- mapM feature fs
    pure $ Map.fromList [(fiId f, f) | f <- infos]
  where
    feature :: Value -> Parser FeatureInfo
    feature = withObject "feature" $ \f -> do
        fid <- f .: "id"
        name <- f .:? "name" .!= ""
        meta <- f .:? "metadata" .!= KeyMap.empty
        let tags = case KeyMap.lookup (Key.fromText "rampup/tags") meta of
                Just (Array xs) -> [t | String t <- foldr (:) [] xs]
                _ -> []
            base = case KeyMap.lookup (Key.fromText "agq/base-branch") meta of
                Just (String b) | not (Text.null (Text.strip b)) -> Just (Text.strip b)
                _ -> Nothing
        pure FeatureInfo{fiId = fid, fiName = name, fiTags = tags, fiBaseBranch = base}

-- | The tag that routes a feature to an agq label: @agq:<label>@.
labelTag :: Text -> Text
labelTag lbl = "agq:" <> lbl

-- | Why a plan card can or cannot be taken by agq.
data Verdict
    = -- | Takeable, under this label.
      Eligible Text FeatureInfo
    | SkipVirtual
    | SkipPlanState Text
    | SkipDone
    | SkipReview
    | SkipBlocked
    | SkipTaken
    | SkipWithheld
    | SkipRefusedThisRound
    | SkipNotTagged
    deriving (Show, Eq)

verdictText :: Verdict -> Text
verdictText v = case v of
    Eligible lbl _ -> "eligible (" <> lbl <> ")"
    SkipVirtual -> "virtual card"
    SkipPlanState s -> "plan state " <> s
    SkipDone -> "done"
    SkipReview -> "in review"
    SkipBlocked -> "blocked"
    SkipTaken -> "taken"
    SkipWithheld -> "withheld from agq (failed takes)"
    SkipRefusedThisRound -> "take refused this round"
    SkipNotTagged -> "not tagged for agq"

{- | Judge every card of the plan, in plan order.

@labels@ are the labels agq serves, in preference order; a card's label is
the first of them whose @agq:<label>@ tag it carries. With a @repoTag@,
the card must carry it too. @refused@ are features whose take was refused
earlier in this round.
-}
judgeCards ::
    [Text] ->
    Maybe Text ->
    Set Text ->
    Map Text FeatureInfo ->
    [PlanCard] ->
    [(PlanCard, Verdict)]
judgeCards labels repoTag refused features = map (\c -> (c, judge c))
  where
    judge c
        | cardVirtual c = SkipVirtual
        | Just s <- cardPlanState c, s /= "renamed" = SkipPlanState s
        | cardDone c || cardStatus c == "done" = SkipDone
        | cardStatus c == "review" = SkipReview
        | cardBlocked c = SkipBlocked
        | cardTaken c = SkipTaken
        | cardWithheldFromYou c = SkipWithheld
        | cardId c `Set.member` refused = SkipRefusedThisRound
        | otherwise = case Map.lookup (cardId c) features of
            Nothing -> SkipNotTagged
            Just fi
                | maybe False (`notElem` fiTags fi) repoTag -> SkipNotTagged
                | otherwise ->
                    case find (\l -> labelTag l `elem` fiTags fi) labels of
                        Nothing -> SkipNotTagged
                        Just l -> Eligible l fi

-- | The first eligible card, in plan order.
firstEligible :: [(PlanCard, Verdict)] -> Maybe (PlanCard, Text, FeatureInfo)
firstEligible js = case [(c, l, fi) | (c, Eligible l fi) <- js] of
    (x : _) -> Just x
    [] -> Nothing

-- ---------------------------------------------------------------------------
-- Prompt
-- ---------------------------------------------------------------------------

-- | A note on the feature, as @GET /notes@ returns it.
data Note = Note
    { noteId :: Text
    , noteCreatedAt :: UTCTime
    , noteMarkdown :: Text
    , noteAuthorKind :: Text
    , noteStatus :: Maybe Text
    , noteTags :: [Text]
    }
    deriving (Show, Eq)

-- | The notes, oldest first.
parseNotes :: Value -> Either String [Note]
parseNotes = parseEither $ \v -> do
    ns <- Aeson.parseJSON v
    sortOn noteCreatedAt <$> mapM note ns
  where
    note :: Value -> Parser Note
    note = withObject "note" $ \n -> do
        nid <- n .:? "id" .!= ""
        at <- n .: "createdAt"
        md <- n .:? "markdown" .!= ""
        kind <- n .:? "authorKind" .!= ""
        st <- n .:? "status"
        meta <- n .:? "metadata" .!= KeyMap.empty
        let tags = case KeyMap.lookup (Key.fromText "rampup/tags") meta of
                Just (Array xs) -> [t | String t <- foldr (:) [] xs]
                _ -> []
        pure Note{noteId = nid, noteCreatedAt = at, noteMarkdown = md, noteAuthorKind = kind, noteStatus = st, noteTags = tags}

-- | The line the PR body must carry, exactly, for projectz's merge webhook.
prMarker :: Text -> Text
prMarker fid = "projectz feature `" <> fid <> "`"

-- | The last @n@ lines of a text.
tailLines :: Int -> Text -> Text
tailLines n t = Text.unlines (reverse (take n (reverse (Text.lines t))))

-- | The agq task (worktree, branch prefix) name for a feature: @pz-<8 hex>@.
taskNameFor :: Text -> Text
taskNameFor fid = "pz-" <> Text.take 8 fid

{- | The instruction file handed to agents-exe:

1. the feature's name and its filing note (the oldest note);
2. the newest note tagged @spec@, when it is not the filing note;
3. the briefing (answers to the blockers it waited on), when non-empty;
4. after a failed take: the newest @take-failed@ note and every note written
   by a person after it.
-}
buildPrompt :: Text -> Text -> [Note] -> Maybe Text -> Text
buildPrompt fid name notes mBriefing =
    Text.intercalate "\n\n" $
        [ "# " <> name
        , prMarker fid
        ]
            <> section "Description" (noteMarkdown <$> filing)
            <> section "Spec" (noteMarkdown <$> spec)
            <> section "Answers to the questions this feature waited on" briefing
            <> section "The previous attempt failed" failure
            <> [ "## How this runs"
               , Text.unlines
                    [ "You work in a fresh git worktree of the repository. Make the change, with tests and docs as the repository expects."
                    , "Do not commit, push, open a pull request or call projectz: agq does that after you finish."
                    , "Your final answer is used as the commit message: a one-line summary, then a short body."
                    ]
               ]
  where
    sorted = sortOn noteCreatedAt notes
    filing = case sorted of
        (n : _) -> Just n
        [] -> Nothing
    spec = case reverse (filter (elem "spec" . noteTags) sorted) of
        (n : _) | Just (noteId n) /= (noteId <$> filing) -> Just n
        _ -> Nothing
    briefing = do
        b <- Text.strip <$> mBriefing
        if Text.null b || b == "No answered blockers." then Nothing else Just b
    failure = do
        let lastFailed = reverse (filter (elem "take-failed" . noteTags) sorted)
        f <- case lastFailed of
            (n : _) -> Just n
            [] -> Nothing
        let people = [n | n <- sorted, noteCreatedAt n > noteCreatedAt f, noteAuthorKind n == "user"]
        Just $
            Text.intercalate "\n\n" $
                ("What failed:\n\n" <> noteMarkdown f)
                    : [ "A person wrote since:\n\n" <> noteMarkdown n | n <- people
                      ]
    section title = maybe [] (\body -> ["## " <> title, Text.strip body])

