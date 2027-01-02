{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The budget a session brings: a bucket of buckette, a key for it, and
labels for every report (@budget@ on @POST \/v1\/sessions@ and the requests
that start a run). What is stored with the session is a 'SessionBudget',
which has no key. The key stays in memory ("System.Agents.Budget.Session").
-}
module System.Agents.SessionBudget (
    -- * What is stored
    SessionBudget (..),
    sameBudget,
    encodeSessionBudget,
    decodeSessionBudget,

    -- * What a client sends
    BudgetAsk (..),
    BudgetKey,
    budgetKey,
    revealBudgetKey,
    parseBudgetAsk,
    readBudgetUrl,
) where

import Control.Monad (forM, unless, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum, isAscii, isControl)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import System.Agents.Budget.Types (ReportConfig)
import System.Agents.ModelAddress (parseExpectedAddress, renderAddress)

-- | Where a session's use is reported, as stored with it and its helpers.
data SessionBudget = SessionBudget
    { sbUrl :: Text
    -- ^ buckette's address, as 'readBudgetUrl' writes it.
    , sbBucket :: Text
    , sbLabels :: Map Text Text
    , sbRoot :: Text
    -- ^ The session that brought it. Its helpers, at every depth, use the same key.
    , sbReport :: Maybe ReportConfig
    {- ^ For a helper that got a share of its caller's budget: how its use is
    counted once that share is over (a later message, a restart), if its
    agent has no @budget@ that says so.
    -}
    }
    deriving (Show, Eq)

-- | Whether both are the same account: the rest is the session's own.
sameBudget :: SessionBudget -> SessionBudget -> Bool
sameBudget a b = a{sbReport = Nothing} == b{sbReport = Nothing}

instance Aeson.ToJSON SessionBudget where
    toJSON b = Aeson.object (["url" .= b.sbUrl, "bucket" .= b.sbBucket, "labels" .= b.sbLabels, "root" .= b.sbRoot] <> ["report" .= x | Just x <- [b.sbReport]])

instance Aeson.FromJSON SessionBudget where
    parseJSON = Aeson.withObject "SessionBudget" $ \o -> SessionBudget <$> o .: "url" <*> o .: "bucket" <*> o .: "labels" <*> o .: "root" <*> o .:? "report"

encodeSessionBudget :: SessionBudget -> Text
encodeSessionBudget = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

{- | One that cannot be read is one without an address: no server reports
there, so the session is refused rather than charged to somebody else.
-}
decodeSessionBudget :: Text -> SessionBudget
decodeSessionBudget = fromMaybe (SessionBudget "" "" Map.empty "" Nothing) . Aeson.decodeStrict' . Text.encodeUtf8

-- | A key of buckette. It has no 'Show' of what it is and no JSON.
newtype BudgetKey = BudgetKey Text
    deriving (Eq)

instance Show BudgetKey where
    show _ = "<budget key>"

revealBudgetKey :: BudgetKey -> Text
revealBudgetKey (BudgetKey k) = k

-- | The reason never quotes what was given.
budgetKey :: Text -> Either Text BudgetKey
budgetKey raw
    | Text.null raw = Left "key is empty"
    | Text.length raw > 512 = Left "key is longer than 512 characters"
    | Text.any (\c -> not (isAscii c) || c <= ' ' || c == '\DEL') raw = Left "key has a space or a character that is not plain ASCII"
    | otherwise = Right (BudgetKey raw)

-- | The @budget@ of a request. What is left out is what the session has.
data BudgetAsk = BudgetAsk
    { baBucket :: Maybe Text
    , baUrl :: Maybe Text
    , baLabels :: Maybe (Map Text Text)
    , baKey :: Maybe BudgetKey
    }
    deriving (Show, Eq)

-- | buckette's address, written one way: two that are the same address are equal.
readBudgetUrl :: Text -> Either Text Text
readBudgetUrl = fmap renderAddress . parseExpectedAddress

{- | Read the @budget@ of a request. Written out rather than derived, so that
no message quotes a value: a key may be in the wrong field.
-}
parseBudgetAsk :: Aeson.Value -> Either Text BudgetAsk
parseBudgetAsk = \case
    Aeson.Object o -> do
        let unknown = [Key.toText k | k <- KeyMap.keys o, k `notElem` ["bucket", "url", "labels", "key"]]
        unless (null unknown) $ Left "it has a field other than bucket, key, url and labels"
        bucket <- text o "bucket" >>= traverse readBucket
        url <- text o "url" >>= traverse (either (\why -> Left ("url: " <> why)) Right . readBudgetUrl)
        key <- text o "key" >>= traverse budgetKey
        labels <- case KeyMap.lookup "labels" o of
            Nothing -> Right Nothing
            Just Aeson.Null -> Right Nothing
            Just (Aeson.Object ls) -> Just . Map.fromList <$> forM (KeyMap.toList ls) readLabel
            Just _ -> Left "labels is not an object"
        when (maybe False (\ls -> LByteString.length (Aeson.encode ls) > 400) labels) $ Left "labels are longer than 400 bytes of JSON"
        Right (BudgetAsk bucket url labels key)
    _ -> Left "it is not an object"
  where
    text o k = case KeyMap.lookup k o of
        Nothing -> Right Nothing
        Just Aeson.Null -> Right Nothing
        Just (Aeson.String t) -> Right (Just t)
        Just _ -> Left (Key.toText k <> " is not a string")

    -- It becomes a part of a path.
    readBucket b
        | Text.null b || Text.length b > 128 || Text.any (not . plain) b || Text.all (== '.') b = Left "bucket is not a bucket's id"
        | otherwise = Right b
    plain c = isAscii c && (isAlphaNum c || c `elem` ("-_." :: String))

    readLabel (k, v)
        | Text.null name || Text.length name > 64 || Text.any (not . plain) name = Left "a label's name has other characters than letters, digits, - _ and ."
        | name `elem` reserved = Left ("the label " <> name <> " is one the server sets itself")
        | Aeson.String t <- v, not (Text.null t), not (Text.any isControl t) = Right (name, t)
        | otherwise = Left ("the label " <> name <> " is not a text on one line")
      where
        name = Key.toText k

    -- What the server says about each report.
    reserved = ["agent", "session", "model", "kind", "parent", "tool", "toolCall", "end"]
