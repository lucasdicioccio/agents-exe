{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The narrowing of one session ("System.Agents.Session.Narrow") as it is
asked for, combined and stored. What it does on a server is tested with the
server (@NarrowReloadTests@).
-}
module SessionNarrowTests (tests) where

import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Session.Base (HelperReportMode (..), SessionId (..))
import System.Agents.Session.Narrow
import System.Agents.SessionStore

tests :: TestTree
tests =
    testGroup
        "Session narrowing"
        [ testCase "a request has instructions and without_tools, and nothing else" requestTest
        , testCase "two narrowings together remove what either does" combineTest
        , testCase "stored: read back as it was; anything else is a lost narrowing, never none" storedTest
        , testCase "a server from before it counts a narrowed session as one that lost its narrowing" olderServerTest
        ]

requestTest :: Assertion
requestTest = do
    let parse = Aeson.parseEither parseNarrowRequest
    parse (Aeson.object []) @?= Right noSessionNarrow
    parse (Aeson.object ["instructions" Aeson..= ("  \n" :: Text.Text), "without_tools" Aeson..= ["a", "b", "a" :: Text.Text]]) @?= Right (SessionNarrow Nothing ["a", "b"] Nothing)
    forM_ [Aeson.object ["agent" Aeson..= ("x" :: Text.Text)], Aeson.object ["without_tools" Aeson..= ("a" :: Text.Text)], Aeson.toJSON [1 :: Int], Aeson.object ["withoutTools" Aeson..= ["a" :: Text.Text]]] $ \bad ->
        assertBool (show bad) (isLeft (parse bad))

combineTest :: Assertion
combineTest = do
    let above = SessionNarrow (Just "theirs") ["a"] (Just "lead")
        own = SessionNarrow Nothing ["b", "a"] Nothing
    (own <> onlyRemovals above) @?= SessionNarrow Nothing ["b", "a"] Nothing
    (own <> above).narrowInstructions @?= Just "theirs"
    instructionsFor "lead" False above @?= Just "theirs"
    instructionsFor "other" False above @?= Nothing
    instructionsFor "other" True above @?= Just "theirs"

storedTest :: Assertion
storedTest = do
    let narrow = SessionNarrow (Just "only review") ["a"] (Just "lead")
        calls = [HelperCallInfo [] [] (Map.fromList [("tenant", Aeson.String "acme")]) secret ReportNone Nothing (Narrowed narrow) | secret <- [False, True]]
    forM_ calls $ \call -> decodeHelperCall (encodeHelperCall call) @?= call
    (decodeHelperCall "{}").hciNarrow @?= NoNarrow
    forM_ ["", "null", "nonsense", "{\"narrow\": 1}", "{\"narrow\": {\"without_tools\": [\"a\"], \"only_tools\": []}}", "{\"narrow\": {\"without_tools\": [1]}}", "{\"here\": 1}"] $ \raw -> do
        let call = decodeHelperCall raw
        assertBool (show raw) (case call.hciNarrow of NarrowUnreadable _ -> True; _ -> False)
        call.hciSecretPart @?= True
        -- written again, it stays lost
        assertBool (show raw) (case (decodeHelperCall (encodeHelperCall call)).hciNarrow of NarrowUnreadable _ -> True; _ -> False)
    now <- getCurrentTime
    let meta = (freshSessionMeta (SessionId UUID.nil) now){smHelperCall = Just (head' calls)}
    -- through the API: the narrowing, and nothing of the helper call
    (smNarrow <$> Aeson.decode (Aeson.encode meta)) @?= Just (Narrowed narrow)
    case Aeson.toJSON meta of
        Aeson.Object o -> isNothing (KeyMap.lookup "helper_call" o) @? "the call is not shown"
        _ -> assertFailure "an object"
  where
    head' = foldr const (error "none")

olderServerTest :: Assertion
olderServerTest = case Aeson.toJSON (HelperCallInfo [] [] Map.empty False ReportFinal Nothing (Narrowed (SessionNarrow Nothing ["a"] Nothing))) of
    Aeson.Object o -> KeyMap.lookup "secret_part" o @?= Just (Aeson.Bool True)
    other -> assertFailure (show other)
