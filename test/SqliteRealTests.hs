{-# LANGUAGE OverloadedStrings #-}

{- | A REAL column is written with the shortest digits that give the same
double, not with its whole binary expansion.
-}
module SqliteRealTests (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Scientific as Scientific
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), SqliteToolboxDescription (..), SqliteVersioningConfig (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox

tests :: TestTree
tests =
    testGroup
        "SQLite REAL values"
        [ written "2.35" "2.35" "2.35"
        , written "0.1" "0.1" "0.1"
        , written "a small value" "1e-7" "1.0e-7"
        , written "a negative value" "-2.35" "-2.35"
        , written "a whole number" "2.0" "2"
        , written "negative zero" "-0.0" "0"
        , written "a large value, in full" "1e22" ('1' : replicate 22 '0')
        , written "positive infinity" "9e999" "1.0e9999"
        , written "negative infinity" "-9e999" "-1.0e9999"
        , testCase "every finite double reads back as itself" $
            mapM_
                (\d -> Scientific.toRealFloat (realToScientific d) @?= d)
                [2.35, 0.1, 1 / 3, 0.1 + 0.2, 1e-7, 12345678.5, 9007199254740993, 1e22, 1.7976931348623157e308, -1.7976931348623157e308, 2.2250738585072014e-308, 5.0e-324, 0]
        , testCase "an infinity reads back as itself from the JSON text" $
            mapM_
                (\d -> Aeson.eitherDecode (Aeson.encode (Aeson.Number (realToScientific d))) @?= Right d)
                [1 / 0, -(1 / 0) :: Double]
        ]

-- | The JSON text of the one value @SELECT <literal>@ returns.
written :: TestName -> String -> String -> TestTree
written name literal expected =
    testCase (name <> ": " <> literal) $
        withSystemTempDirectory "sqlite-real" $ \dir -> do
            let desc =
                    SqliteToolboxDescription
                        { sqliteToolboxName = "db"
                        , sqliteToolboxDescription = "test database"
                        , sqliteToolboxVersioning = SqliteReadWrite (dir </> "db.sqlite")
                        , sqliteToolboxActivation = Nothing
                        }
            box <- either assertFailure pure =<< initializeToolbox silent desc
            r <- executeQuery silent box context (SqliteQueryInput (Text.pack ("SELECT " <> literal)) Nothing)
            case r of
                Right q -> LBS.unpack (Aeson.encode (resultRows q)) @?= "[[" <> expected <> "]]"
                Left e -> assertFailure (show e)
  where
    context =
        mkMinimalContext
            (SessionId (uuid 1))
            (ConversationId (uuid 1))
            (TurnId (uuid 2))
            (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
    uuid = UUID.fromWords 0 0 0
