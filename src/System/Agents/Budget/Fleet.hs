{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- | The fleet operator's commands (@todos/buckette-integration.md@ §9 and
§2.4, slices 13 and 15):

* @agents-exe budget status [--json]@: what the configured bucket holds,
  read only (@ScopeRead@): each dimension's balance, held amount and mode,
  the class floors, the open reservations with their agent and session,
  the period's pacing, and what was consumed by agent and by class.
* @agents-exe budget init@: the tenant-side setup of the runbook (§2.4
  steps 2 and 3) from an admin key: the fleet bucket with its dimensions,
  title, labels and reservation policy, its class configuration, and the
  run-time key, written to the @--api-keys@ file and never printed.
-}
module System.Agents.Budget.Fleet (
    -- * Status
    budgetStatus,
    renderStatus,

    -- * Init
    InitSpec (..),
    DimensionSpec (..),
    KeySpec (..),
    InitResult (..),
    budgetInit,
    storeApiKey,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.Aeson (FromJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import System.Directory (doesFileExist, renameFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)

import System.Agents.Budget.Ledger

-------------------------------------------------------------------------------
-- Status
-------------------------------------------------------------------------------

{- | Everything @budget status@ shows about a bucket, as one JSON object:
@bucket@, @reservations@, @pacing@, @by_agent@, @by_class@ (the open
period of the per-period ledger). A read that fails is an @errors@ entry,
not a failure, except the bucket itself.
-}
budgetStatus :: Ledger -> BucketId -> IO (Either LedgerError Aeson.Value)
budgetStatus ledger b = do
    bucket <- ledger.lgRequest "GET" ("/buckets/" <> b) Nothing
    case bucket of
        Left e -> pure (Left e)
        Right bv -> do
            rest <-
                forM
                    [ ("reservations", "/buckets/" <> b <> "/reservations?status=active&limit=100")
                    , ("pacing", "/buckets/pacing?bucket_id=" <> b)
                    , ("by_agent", "/buckets/" <> b <> "/consume-breakdown?key=agent")
                    , ("periods", "/buckets/" <> b <> "/periods?limit=1")
                    ]
                    (\(k, path) -> (k,) <$> ledger.lgRequest "GET" path Nothing)
            let ok = [Key.fromText k .= v | (k, Right v) <- rest]
                errs = [Key.fromText k .= ledgerErrorText e | (k, Left e) <- rest]
            pure (Right (Aeson.object (["bucket" .= bv] <> ok <> ["errors" .= Aeson.object errs | not (null errs)])))

-- | The status for a person.
renderStatus :: Aeson.Value -> Text
renderStatus v =
    Text.unlines $
        concat
            [ ["bucket " <> str (at ["bucket", "bucketId"]) <> " (" <> str (at ["bucket", "bucketStatus"]) <> ")" <> title]
            , ["", "dimensions:"]
            , [ "  " <> Key.toText d <> "  " <> str (field "raMode" r) <> "  available " <> num (field "raAvailable" r) <> ", held " <> num (field "raReserved" r)
              | (d, r) <- objectPairs (at ["bucket", "bucketResources"])
              ]
            , section "class floors:" [ "  " <> Key.toText c <> ": " <> floors f | (c, f) <- objectPairs (at ["bucket", "bucketClassConfig", "classes"])]
            , section
                "open reservations:"
                [ "  " <> str (field "rvId" r) <> "  agent " <> str (meta "agent" r) <> ", session " <> str (meta "session" r) <> ", " <> amounts (field "rvAmounts" r)
                | r <- arrayItems (at ["reservations"])
                ]
            , section
                "consumed this period, by agent:"
                [ "  " <> str (field "bgValue" g) <> "  " <> amounts (field "bgAmounts" g)
                | g <- arrayItems (at ["by_agent", "brGroups"])
                ]
            , section
                "consumed this period, by class:"
                [ "  " <> Key.toText d <> "  " <> Key.toText c <> ": " <> compact f
                | p <- take 1 (arrayItems (at ["periods", "plPeriods"]))
                , (d, dp) <- objectPairs (field "pvDimensions" p)
                , (c, f) <- objectPairs (field "dpClasses" dp)
                ]
            , section "pacing:" ["  " <> compact p | p <- arrayItems (at ["pacing", "prBuckets"])]
            , section "could not read:" ["  " <> Key.toText k <> ": " <> str e | (k, e) <- objectPairs (at ["errors"])]
            ]
  where
    title = case at ["bucket", "bucketMetadata", "buckette/bucket-title"] of
        Aeson.String t -> " " <> t
        _ -> ""
    at :: [Text] -> Aeson.Value
    at = foldl (\acc k -> field k acc) v
    field :: Text -> Aeson.Value -> Aeson.Value
    field k = \case
        Aeson.Object o -> fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText k) o)
        _ -> Aeson.Null
    meta k r = field k (field "rvMetadata" r)
    objectPairs = \case
        Aeson.Object o -> KeyMap.toList o
        _ -> []
    arrayItems = \case
        Aeson.Array a -> Vector.toList a
        _ -> []
    str = \case
        Aeson.String t -> t
        Aeson.Null -> "-"
        other -> compact other
    num = \case
        Aeson.Number n -> showNum (toRealFloat n)
        other -> str other
    showNum :: Double -> Text
    showNum x
        | x == fromIntegral (round x :: Integer) = Text.pack (show (round x :: Integer))
        | otherwise = Text.pack (show x)
    amounts a = Text.intercalate ", " [Key.toText d <> " " <> num x | (d, x) <- objectPairs a]
    floors f = case objectPairs f of
        [] -> "{} (no floor)"
        fs -> Text.intercalate ", " [Key.toText d <> " >= " <> num (field "floor" x) <> " (" <> str (field "release" x) <> ")" | (d, x) <- fs]
    compact = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode
    section h ls = if null ls then [] else ["", h] <> ls

-------------------------------------------------------------------------------
-- Init
-------------------------------------------------------------------------------

-- | One dimension of the fleet bucket.
data DimensionSpec = DimensionSpec
    { dsAmount :: Double
    , dsMode :: Text
    -- ^ @Reporting@ (the default: §2.4 starts every dimension monitored), @Locking@ or @MeteredOverage@.
    , dsUnit :: Text
    , dsMaximum :: Maybe Double
    }
    deriving (Show, Eq)

instance FromJSON DimensionSpec where
    parseJSON = Aeson.withObject "dimension" $ \o ->
        DimensionSpec
            <$> o .:? "amount" .!= 0
            <*> o .:? "mode" .!= "Reporting"
            <*> o .:? "unit" .!= ""
            <*> o .:? "maximum"

-- | The run-time key to mint (§2.4 step 3).
data KeySpec = KeySpec
    { ksName :: Text
    , ksClasses :: [Text]
    -- ^ @cakreClasses@: the classes the fleet may spend as (empty: no limit).
    }
    deriving (Show, Eq)

instance FromJSON KeySpec where
    parseJSON = Aeson.withObject "key" $ \o -> KeySpec <$> o .:? "name" .!= "agents-exe fleet" <*> o .:? "classes" .!= []

{- | What @budget init@ sets up, read from a JSON file: the bucket, its
classes and the key. Applying it again is harmless: the bucket is created
under @idempotencyKey@, so a second run finds the same one.
-}
data InitSpec = InitSpec
    { isTitle :: Text
    , isLabels :: [Text]
    , isIdempotencyKey :: Text
    , isDimensions :: Map Text DimensionSpec
    , isDefaultTtlSeconds :: Maybe Int
    , isMaxTtlSeconds :: Maybe Int
    , isClasses :: Maybe Aeson.Value
    -- ^ buckette's @classes@ object: a class name to its floors per dimension.
    , isDefaultClass :: Maybe Text
    , isKey :: Maybe KeySpec
    }
    deriving (Show, Eq)

instance FromJSON InitSpec where
    parseJSON = Aeson.withObject "budget init spec" $ \o -> do
        policy <- o .:? "reservationPolicy"
        (dflt, mx) <- case policy of
            Nothing -> pure (Just 900, Just 3600)
            Just p -> flip (Aeson.withObject "reservationPolicy") p $ \po -> (,) <$> po .:? "defaultTtlSeconds" <*> po .:? "maxTtlSeconds"
        InitSpec
            <$> o .: "title"
            <*> o .:? "labels" .!= ["agents-exe"]
            <*> o .: "idempotencyKey"
            <*> o .: "dimensions"
            <*> pure dflt
            <*> pure mx
            <*> o .:? "classes"
            <*> o .:? "defaultClass"
            <*> o .:? "key"

-- | What was set up. The minted key is for the caller to store; it is never shown.
data InitResult = InitResult
    { irBucket :: BucketId
    , irClasses :: [Text]
    , irKey :: Maybe Text
    }

{- | Set the fleet up from an admin key's ledger (§2.4 steps 2 and 3):
create (or find again) the bucket, put its class configuration, and mint
the run-time key (@ScopeConsume@, @ScopeRead@, confined to the bucket,
limited to the spec's classes).
-}
budgetInit :: Ledger -> InitSpec -> Bool -> IO (Either Text InitResult)
budgetInit ledger spec mintKey = do
    let resources =
            Aeson.object
                [ Key.fromText d
                    .= Aeson.object
                        [ "raCurrent" .= ds.dsAmount
                        , "raReserved" .= (0 :: Double)
                        , "raMaximum" .= ds.dsMaximum
                        , "raUnit" .= ds.dsUnit
                        , "raMode" .= ds.dsMode
                        ]
                | (d, ds) <- Map.toList spec.isDimensions
                ]
        policy = Aeson.object (catMaybes [("default_ttl_seconds" .=) <$> spec.isDefaultTtlSeconds, ("max_ttl_seconds" .=) <$> spec.isMaxTtlSeconds])
        body =
            Aeson.object
                [ "cbrResources" .= resources
                , "cbrMetadata"
                    .= Aeson.object
                        [ "buckette/bucket-title" .= spec.isTitle
                        , "buckette/labels" .= spec.isLabels
                        , "buckette/breakdown-keys" .= (["agent", "model"] :: [Text])
                        ]
                , "cbrReservationPolicy" .= policy
                , "cbrIdempotencyKey" .= spec.isIdempotencyKey
                ]
    created <- ledger.lgRequest "POST" "/buckets" (Just body)
    case created of
        Left e -> pure (Left ("creating the bucket: " <> ledgerErrorText e))
        Right v -> case v of
            Aeson.Object o | Just (Aeson.String b) <- KeyMap.lookup "bucketId" o -> do
                classes <- case spec.isClasses of
                    Nothing -> pure (Right [])
                    Just cls -> do
                        r <- ledger.lgRequest "PUT" ("/buckets/" <> b <> "/class-config") (Just (Aeson.object (["classes" .= cls] <> catMaybes [("default_class" .=) <$> spec.isDefaultClass])))
                        pure $ case r of
                            Left e -> Left ("setting the classes: " <> ledgerErrorText e)
                            Right _ -> Right (case cls of Aeson.Object c -> map Key.toText (KeyMap.keys c); _ -> [])
                case classes of
                    Left e -> pure (Left e)
                    Right names
                        | not mintKey -> pure (Right (InitResult b names Nothing))
                        | otherwise -> do
                            let ks = fromMaybe (KeySpec "agents-exe fleet" []) spec.isKey
                            minted <-
                                ledger.lgRequest
                                    "POST"
                                    "/api-keys"
                                    ( Just
                                        ( Aeson.object
                                            ( [ "cakreName" .= ks.ksName
                                              , "cakreScopes" .= (["ScopeConsume", "ScopeRead"] :: [Text])
                                              , "cakreBucketId" .= b
                                              ]
                                                <> ["cakreClasses" .= ks.ksClasses | not (null ks.ksClasses)]
                                            )
                                        )
                                    )
                            pure $ case minted of
                                Left e -> Left ("minting the run-time key: " <> ledgerErrorText e)
                                Right (Aeson.Object k) | Just (Aeson.String key) <- KeyMap.lookup "cakrKey" k -> Right (InitResult b names (Just key))
                                Right _ -> Left "minting the run-time key: buckette's answer has no key"
            _ -> pure (Left "creating the bucket: buckette's answer has no bucketId")

{- | Put a key into an @--api-keys@ file under an id (replacing one with the
same id), keeping the file readable by its owner only. The key is written
nowhere else.
-}
storeApiKey :: FilePath -> Text -> Text -> IO (Either Text ())
storeApiKey path keyId value = do
    exists <- doesFileExist path
    current <-
        if exists
            then do
                raw <- try (LByteString.readFile path) :: IO (Either IOException LByteString.ByteString)
                pure $ case raw of
                    Left e -> Left (Text.pack (show e))
                    Right bytes -> case Aeson.eitherDecode bytes of
                        Right (Aeson.Object o) | Just (Aeson.Array ks) <- KeyMap.lookup "keys" o -> Right (Vector.toList ks)
                        Right _ -> Left "not an api-keys file ({\"keys\": [...]})"
                        Left e -> Left (Text.pack e)
            else pure (Right [])
    case current of
        Left e -> pure (Left (Text.pack path <> ": " <> e))
        Right keys -> do
            let others = [k | k <- keys, not (hasId k)]
                hasId = \case
                    Aeson.Object o -> KeyMap.lookup "id" o == Just (Aeson.String keyId)
                    _ -> False
                new = Aeson.object ["keys" .= (others <> [Aeson.object ["id" .= keyId, "value" .= value]])]
                tmp = path <> ".tmp"
            r <- try $ do
                LByteString.writeFile tmp ""
                setFileMode tmp (ownerReadMode `unionFileModes` ownerWriteMode)
                LByteString.writeFile tmp (Aeson.encode new)
                renameFile tmp path
            pure $ case r of
                Left (e :: IOException) -> Left (Text.pack path <> ": " <> Text.pack (show e))
                Right () -> Right ()
