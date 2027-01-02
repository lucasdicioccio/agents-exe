{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The budget a session brings ("System.Agents.SessionBudget"): what a
request may say, what is stored, and the metadata of its reports. What a
server does with one is in @SessionBudgetServerTests@.
-}
module SessionBudgetTests (sessionBudgetTests) where

import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (getCurrentTime)
import Database.SQLite.Simple (execute_, open)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Budget.Session (withLabels)
import System.Agents.Budget.Types (ReportConfig (..))
import System.Agents.Session.Base (Session (..), SessionStatus (..), newSessionId, newTurnId)
import System.Agents.SessionBudget
import System.Agents.SessionStore

sessionBudgetTests :: TestTree
sessionBudgetTests =
    testGroup
        "a session's own budget"
        [ testCase "what a request says, and a key that is not shown" $ do
            asked <- parsed (Aeson.object ["bucket" .= t "b-1", "key" .= secret, "url" .= t "HTTPS://Budget.example.com/", "labels" .= Aeson.object ["project" .= t "red"]])
            (asked.baBucket, asked.baUrl, asked.baLabels, fmap revealBudgetKey asked.baKey) @?= (Just "b-1", Just "https://budget.example.com", Just (Map.singleton "project" "red"), Just secret)
            assertBool (show asked) (not (secret `Text.isInfixOf` Text.pack (show asked)))
            only <- parsed (Aeson.object ["key" .= secret, "bucket" .= Aeson.Null])
            (only.baBucket, only.baLabels) @?= (Nothing, Nothing)
        , testCase "a refusal does not repeat what was given" $
            forM_
                [ Aeson.object ["bucket" .= (secret <> "/../x")]
                , Aeson.object ["bucket" .= t ".."]
                , Aeson.object ["url" .= ("https://" <> secret <> "@budget.example.com")]
                , Aeson.object ["url" .= secret]
                , Aeson.object ["key" .= (secret <> "\n")]
                , Aeson.object ["key" .= Text.replicate 600 "k"]
                , Aeson.object ["key" .= [secret]]
                , Aeson.object ["labels" .= Aeson.object ["a" .= (secret <> "\n")]]
                , Aeson.object ["labels" .= Aeson.object ["a b" .= secret]]
                , Aeson.object ["labels" .= Aeson.object ["agent" .= secret]]
                , Aeson.object ["labels" .= [secret]]
                , Aeson.object ["token" .= secret]
                , Aeson.toJSON secret
                ]
                $ \bad -> case parseBudgetAsk bad of
                    Left why -> assertBool (Text.unpack why) (not (secret `Text.isInfixOf` why))
                    Right asked -> assertFailure ("taken: " <> show asked)
        , testCase "stored without the key; what cannot be read has no address" $ do
            decodeSessionBudget (encodeSessionBudget stored) @?= stored
            assertBool "no key" (not ("key" `Text.isInfixOf` encodeSessionBudget stored))
            forM_ ["", "nonsense", "{\"bucket\": \"b-1\"}"] $ \bad -> (.sbUrl) (decodeSessionBudget bad) @?= ""
        , testCase "sqlite keeps it, and a client sees it in no metadata" $ do
            conn <- open ":memory:"
            backend <- mkSqliteSessionStore conn
            loaded <- kept backend
            loaded.smBudget @?= Just stored
            assertBool "not in the metadata" ("budget" `notElem` keysOf (Aeson.toJSON loaded))
            execute_ conn "UPDATE sessions SET session_budget = 'nonsense'"
            Just (_, lost) <- backend.sbLoadMeta loaded.smSessionId
            fmap (.sbUrl) lost.smBudget @?= Just ""
        , testCase "a file keeps it" $ withSystemTempDirectory "session-budget" $ \dir -> do
            loaded <- mkFileSessionStore dir >>= kept
            loaded.smBudget @?= Just stored
        , testCase "the labels win, and the metadata fits in buckette's 1 KiB" $ do
            let labels = Map.fromList [("project", "red"), ("card", Text.replicate 300 "c")]
                meta = KeyMap.fromList ["project" .= t "the agent's", "session" .= t "s-1", "agent" .= Text.replicate 300 "a", "note" .= Text.replicate 900 "n", "team" .= t "search"]
                fitted = withLabels labels meta
            assertBool "fits" (LByteString.length (Aeson.encode (Aeson.Object fitted)) <= 1024)
            [KeyMap.lookup k fitted | k <- ["project", "card", "session", "team", "note"]] @?= [Just "red", Just (Aeson.String (Text.replicate 300 "c")), Just "s-1", Just "search", Nothing]
            withLabels Map.empty (KeyMap.fromList ["agent" .= t "a"]) @?= KeyMap.fromList ["agent" .= t "a"]
        ]
  where
    t = id :: Text -> Text
    secret = "bk-secret-Zq7" :: Text
    stored = SessionBudget "https://budget.example.com" "b-1" (Map.singleton "project" "red") "root" (Just (ReportConfig (Just "turns") Map.empty Nothing Map.empty Nothing))
    parsed = either (assertFailure . Text.unpack) pure . parseBudgetAsk
    keysOf = \case
        Aeson.Object o -> KeyMap.keys o
        _ -> []
    -- Stored, loaded, stored again and loaded.
    kept :: SessionBackend -> IO SessionMeta
    kept backend = do
        sid <- newSessionId
        tid <- newTurnId
        now <- getCurrentTime
        let sess = Session [] sid Nothing tid Nothing Nothing 0 Nothing
        Right _ <- backend.sbCompareAndStore (freshSessionMeta sid now){smBudget = Just stored} sess
        Just (_, once) <- backend.sbLoadMeta sid
        Right _ <- backend.sbCompareAndStore once{smStatus = StatusIdle} sess
        Just (_, twice) <- backend.sbLoadMeta sid
        pure twice
