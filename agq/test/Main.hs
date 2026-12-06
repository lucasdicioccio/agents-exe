module Main (main) where

import Agq.Projectz.Plan

import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson
import Data.Aeson.Types (Pair)
import qualified Data.Map as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
    testGroup
        "agq projectz source"
        [ testGroup "pick" pickTests
        , testGroup "prompt" promptTests
        ]

-- ---------------------------------------------------------------------------
-- Fixtures, shaped like GET /overview and GET /features
-- ---------------------------------------------------------------------------

card :: Text -> [Pair] -> Value
card fid overrides =
    object $
        [ (k, v)
        | (k, v) <-
            [ "id" .= fid
            , "name" .= ("feature " <> fid)
            , "virtual" .= False
            , "planState" .= (Nothing :: Maybe Text)
            , "done" .= False
            , "blocked" .= False
            , "taken" .= (Nothing :: Maybe Value)
            , "withheldFromYou" .= False
            , "status" .= ("todo" :: Text)
            ]
        , k `notElem` map fst overrides
        ]
            <> overrides

overview :: [(Int, [Value])] -> Value
overview steps =
    object
        [ "steps"
            .= [ object ["index" .= ix, "status" .= ("todo" :: Text), "features" .= cs]
               | (ix, cs) <- steps
               ]
        ]

feature :: Text -> [Text] -> Value
feature fid tags = object ["id" .= fid, "name" .= fid, "metadata" .= object ["rampup/tags" .= tags]]

parseOrFail :: (Show e) => Either e a -> IO a
parseOrFail = either (assertFailure . show) pure

judge :: [Text] -> Maybe Text -> [Value] -> Value -> IO [(PlanCard, Verdict)]
judge labels repoTag fs ov = do
    cards <- parseOrFail (parseOverviewCards ov)
    infos <- parseOrFail (parseFeatures (toArray fs))
    pure (judgeCards labels repoTag Set.empty infos cards)
  where
    toArray = Data.Aeson.toJSON

pickedId :: [(PlanCard, Verdict)] -> Maybe Text
pickedId js = (\(c, _, _) -> cardId c) <$> firstEligible js

pickTests :: [TestTree]
pickTests =
    [ testCase "steps are read in index order, cards in plan order" $ do
        js <-
            judge
                ["root"]
                Nothing
                [feature "a" ["agq:root"], feature "b" ["agq:root"]]
                (overview [(1, [card "b" []]), (0, [card "a" []])])
        pickedId js @?= Just "a"
    , testCase "only tagged features are taken, under the first served label" $ do
        js <-
            judge
                ["architect", "root"]
                Nothing
                [feature "a" ["other"], feature "b" ["agq:root", "agq:architect"]]
                (overview [(0, [card "a" [], card "b" []])])
        map snd js @?= [SkipNotTagged, Eligible "architect" (FeatureInfo "b" "b" ["agq:root", "agq:architect"] Nothing)]
    , testCase "the repo tag must match too" $ do
        js <-
            judge
                ["root"]
                (Just "repo:agents-exe")
                [feature "a" ["agq:root", "repo:salmon"], feature "b" ["agq:root", "repo:agents-exe"]]
                (overview [(0, [card "a" [], card "b" []])])
        pickedId js @?= Just "b"
    , testCase "a feature outside the plan is never taken" $ do
        js <- judge ["root"] Nothing [feature "x" ["agq:root"]] (overview [(0, [])])
        assertBool "nothing" (isNothing (pickedId js))
    , testCase "skip reasons, in precedence order" $ do
        js <-
            judge
                ["root"]
                Nothing
                [feature f ["agq:root"] | f <- ["v", "arch", "ren", "d", "r", "bl", "t", "w", "ok"]]
                ( overview
                    [
                        ( 0
                        ,
                            [ card "" ["virtual" .= True]
                            , card "arch" ["planState" .= ("archived" :: Text)]
                            , card "d" ["done" .= True]
                            , card "r" ["status" .= ("review" :: Text)]
                            , card "bl" ["blocked" .= True]
                            , card "t" ["taken" .= object ["kind" .= ("robot" :: Text)]]
                            , card "w" ["withheldFromYou" .= True]
                            , card "ren" ["planState" .= ("renamed" :: Text)]
                            ]
                        )
                    ]
                )
        map snd js
            @?= [ SkipVirtual
                , SkipPlanState "archived"
                , SkipDone
                , SkipReview
                , SkipBlocked
                , SkipTaken
                , SkipWithheld
                , Eligible "root" (FeatureInfo "ren" "ren" ["agq:root"] Nothing)
                ]
    , testCase "a feature refused this round is skipped" $ do
        cards <- parseOrFail (parseOverviewCards (overview [(0, [card "a" [], card "b" []])]))
        infos <- parseOrFail (parseFeatures (Data.Aeson.toJSON [feature "a" ["agq:root"], feature "b" ["agq:root"]]))
        pickedId (judgeCards ["root"] Nothing (Set.singleton "a") infos cards) @?= Just "b"
    , testCase "agq/base-branch metadata is read" $ do
        infos <-
            parseOrFail
                ( parseFeatures
                    ( Data.Aeson.toJSON
                        [object ["id" .= ("a" :: Text), "metadata" .= object ["agq/base-branch" .= ("feat/x" :: Text)]]]
                    )
                )
        (fiBaseBranch <$> Map.lookup "a" infos) @?= Just (Just "feat/x")
    ]

-- ---------------------------------------------------------------------------
-- Prompt
-- ---------------------------------------------------------------------------

note :: Text -> Text -> Text -> [Text] -> Text -> Value
note nid at kind tags md =
    object
        [ "id" .= nid
        , "createdAt" .= at
        , "authorKind" .= kind
        , "markdown" .= md
        , "status" .= ("todo" :: Text)
        , "metadata" .= object ["rampup/tags" .= tags]
        ]

promptTests :: [TestTree]
promptTests =
    [ testCase "filing note, newest spec, briefing, then the failure and people's notes since" $ do
        notes <-
            parseOrFail $
                parseNotes $
                    Data.Aeson.toJSON
                        [ note "n3" "2026-11-03T00:00:00Z" "robot" ["spec"] "NEW SPEC"
                        , note "n1" "2026-11-01T00:00:00Z" "user" [] "FILING"
                        , note "n2" "2026-11-02T00:00:00Z" "robot" ["spec"] "OLD SPEC"
                        , note "n4" "2026-11-04T00:00:00Z" "user" [] "PERSON BEFORE FAILURE"
                        , note "n5" "2026-11-05T00:00:00Z" "robot" ["take-failed"] "STDERR TAIL"
                        , note "n6" "2026-11-06T00:00:00Z" "user" [] "PERSON AFTER"
                        , note "n7" "2026-11-07T00:00:00Z" "robot" [] "ROBOT AFTER"
                        ]
        let p = buildPrompt "a9746d73-0000" "Do the thing" notes (Just "ANSWER")
            has t = assertBool (Text.unpack t) (t `Text.isInfixOf` p)
            hasnt t = assertBool ("not " <> Text.unpack t) (not (t `Text.isInfixOf` p))
        has "# Do the thing"
        has "projectz feature `a9746d73-0000`"
        mapM_ has ["FILING", "NEW SPEC", "ANSWER", "STDERR TAIL", "PERSON AFTER"]
        mapM_ hasnt ["OLD SPEC", "PERSON BEFORE FAILURE", "ROBOT AFTER"]
        let pos t = Text.length (fst (Text.breakOn t p))
        assertBool "order" (pos "FILING" < pos "NEW SPEC" && pos "NEW SPEC" < pos "ANSWER" && pos "ANSWER" < pos "STDERR TAIL")
    , testCase "no spec section when the filing note is the only spec, no empty briefing" $ do
        notes <- parseOrFail (parseNotes (Data.Aeson.toJSON [note "n1" "2026-11-01T00:00:00Z" "robot" ["spec"] "FILING"]))
        let p = buildPrompt "f" "T" notes (Just "No answered blockers.\n")
        assertBool "no spec" (not ("## Spec" `Text.isInfixOf` p))
        assertBool "no briefing" (not ("No answered blockers" `Text.isInfixOf` p))
        assertBool "no failure" (not ("failed" `Text.isInfixOf` Text.toLower (fst (Text.breakOn "## How this runs" p))))
    , testCase "tailLines and taskNameFor" $ do
        tailLines 2 "a\nb\nc\n" @?= "b\nc\n"
        taskNameFor "a9746d73-0e93-4040" @?= "pz-a9746d73"
    ]
