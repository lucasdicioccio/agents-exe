{-# LANGUAGE OverloadedStrings #-}

{- | A value that is no valid text doesn't break a query: a BLOB is described,
by its size and its first bytes, and the invalid bytes of a TEXT are replaced.
The other columns and rows are there as ever.
-}
module SqliteBlobTests (tests) where

import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Prod.Tracer (silent)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (ConversationId (..), SqliteSharing (..), SqliteToolboxDescription (..), SqliteVersioningConfig (..), keepAllSnapshots)
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.Tools.Context (ToolExecutionContext, ToolResult (..), mkMinimalContext)
import System.Agents.Tools.SqliteToolbox

tests :: TestTree
tests =
    testGroup
        "SQLite values that are not text"
        [ gives "a BLOB that is not UTF-8, beside other columns and rows" "SELECT 1, x'ff00', 'a' UNION ALL SELECT 2, 'b', NULL" "[[1,{\"blobBytes\":2,\"hex\":\"FF00\"},\"a\"],[2,\"b\",null]]"
        , gives "a BLOB of 32 bytes: all of it" ("SELECT x'" <> Text.replicate 32 "ab" <> "'") ("[[{\"blobBytes\":32,\"hex\":\"" <> Text.replicate 32 "AB" <> "\"}]]")
        , gives "a longer one: its first 16 bytes" ("SELECT x'89504e470d0a1a0a" <> Text.replicate 25 "ab" <> "'") ("[[{\"blobBytes\":33,\"startsWithHex\":\"89504E470D0A1A0A" <> Text.replicate 8 "AB" <> "\"}]]")
        , gives "a BLOB that is UTF-8: its text" "SELECT x'68c3a9', x'00', x''" "[[\"h\233\",\"\\u0000\",\"\"]]"
        , gives "a BLOB with a text cut in a character" "SELECT x'68c3'" "[[{\"blobBytes\":2,\"hex\":\"68C3\"}]]"
        , gives "a TEXT with invalid bytes: each is replaced" "SELECT CAST(x'436166e92021' AS TEXT), 1" "[[\"Caf\65533 !\",1]]"
        , gives "a TEXT with a zero character: all of it" "SELECT 'a' || char(0) || 'b'" "[[\"a\\u0000b\"]]"
        , gives "the hex is what hex() and x'...' take" "SELECT hex(x'ff0a'), x'FF0A' = x'ff0a'" "[[\"FF0A\",1]]"
        , testCase "a large BLOB: a short answer" $
            everyKind $ \box -> do
                r <- ok box "WITH RECURSIVE n(b) AS (SELECT x'ff' UNION ALL SELECT CAST(b || b AS BLOB) FROM n WHERE length(b) < 1000000) SELECT b FROM n ORDER BY length(b) DESC LIMIT 1"
                let written = Aeson.encode (resultRows r)
                Aeson.decode written @?= decoded ("[[{\"blobBytes\":1048576,\"startsWithHex\":\"" <> Text.replicate 32 "F" <> "\"}]]")
                LBS.length written < 100 @? show (LBS.length written)
        , testCase "in the rows of an earlier statement" $
            everyKind $ \box -> do
                r <- ok box "SELECT x'ff'; SELECT CAST(x'ff' AS TEXT); SELECT 1"
                Just (Aeson.toJSON (map statementRows (resultEarlier r))) @?= decoded "[[[{\"blobBytes\":1,\"hex\":\"FF\"}]],[[\"\65533\"]]]"
                resultRows r @?= [[Aeson.Number 1]]
        , testCase "a write that returns a BLOB is kept, and the BLOB is stored as it was sent" $
            forM_ [readWrite, versioned] $ \kind -> withBox kind $ \box -> do
                r <- ok box "CREATE TABLE t (b); INSERT INTO t VALUES (x'ff00') RETURNING b"
                Just (Aeson.toJSON (resultRows r)) @?= decoded "[[{\"blobBytes\":2,\"hex\":\"FF00\"}]]"
                kept <- ok box "SELECT typeof(b), hex(b) FROM t"
                resultRows kept @?= [[Aeson.String "blob", Aeson.String "FF00"]]
        , testCase "what the tool's description says of them works" $
            everyKind $ \box -> do
                let text = queryToolDescription (sqliteToolboxVersioning (toolboxConfig box)) "The shop."
                forM_ ["{\"blobBytes\": its size, \"hex\": all its bytes}", "startsWithHex", "hex(substr(b, 1, 100))", "x'FF00'"] $ \part ->
                    part `Text.isInfixOf` text @? Text.unpack part
                r <- ok box "WITH t(b) AS (SELECT x'FF00') SELECT hex(substr(b, 1, 100)) FROM t WHERE b = x'FF00'"
                resultRows r @?= [[Aeson.String "FF00"]]
        ]
  where
    gives name sql expected = testCase name $ everyKind $ \box -> do
        r <- ok box sql
        -- through its JSON text: writing it out is where it failed
        Aeson.decode (Aeson.encode (resultRows r)) @?= decoded expected
    everyKind act = forM_ [readOnly, readWrite, versioned] (`withBox` act)

decoded :: Text -> Maybe Aeson.Value
decoded = Aeson.decodeStrictText

readOnly, readWrite, versioned :: FilePath -> SqliteVersioningConfig
readOnly = SqliteReadOnly . (</> "db.sqlite")
readWrite = SqliteReadWrite . (</> "db.sqlite")
versioned dir = SqliteVersioned SharingConversation (Just (dir </> "versions")) (dir </> "db.sqlite") keepAllSnapshots

-- | A toolbox of this kind on an empty database.
withBox :: (FilePath -> SqliteVersioningConfig) -> (Toolbox -> IO ()) -> IO ()
withBox kind act =
    withSystemTempDirectory "sqlite-blob" $ \dir -> do
        _ <- open (readWrite dir) -- creates the file
        act =<< open (kind dir)
  where
    open versioning =
        either assertFailure pure
            =<< initializeToolbox
                silent
                SqliteToolboxDescription
                    { sqliteToolboxName = "shop"
                    , sqliteToolboxDescription = "The shop."
                    , sqliteToolboxVersioning = versioning
                    , sqliteToolboxActivation = Nothing
                    }

ok :: Toolbox -> Text -> IO QueryResult
ok box sql = executeQuery silent box context (SqliteQueryInput sql Nothing) >>= either (\e -> assertFailure (Text.unpack sql <> ": " <> show e)) pure

context :: ToolExecutionContext
context = mkMinimalContext (SessionId (uuid 1)) (ConversationId (uuid 1)) (TurnId (uuid 2)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))
  where
    uuid = UUID.fromWords 0 0 0
