{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The buckette HTTP client behind a 'Ledger' (@todos/buckette-integration.md@
slice 2): the tenant API, with the error classification of §8.2, retries of
what is unreachable, and nothing logged that could carry the key (requests
are not traced; the @Authorization@ header is set here and nowhere else).
-}
module System.Agents.Budget.Http (
    HttpLedgerConfig (..),
    newHttpLedger,
    SessionCalls (..),
    sessionHttpLedger,
    newSessionManager,

    -- * Exposed for tests
    classifyError,
    parseConsumeOutcome,
    parseReserveOutcome,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Tls
import qualified Network.HTTP.Types as HttpTypes

import System.Agents.Budget.Ledger
import System.Agents.Budget.Types (Amounts)
import System.Agents.HttpClient.Failure (describeException)

data HttpLedgerConfig = HttpLedgerConfig
    { hlUrl :: Text
    -- ^ The tenant's URL, e.g. @https://euw1-....api.buckette.co@.
    , hlKey :: Text
    -- ^ A tenant key (@bk_...@). Never logged.
    , hlTimeoutMs :: Int
    , hlRetries :: Int
    }

newHttpLedger :: HttpLedgerConfig -> IO Ledger
newHttpLedger cfg = do
    mgr <- newSessionManager cfg.hlTimeoutMs
    pure (ledgerOver (\key -> newHttpLedger cfg{hlKey = key}) (request cfg mgr 10 classifyError))

-- | The connections to one buckette, with the time an answer may take in milliseconds.
newSessionManager :: Int -> IO Http.Manager
newSessionManager timeoutMs = Tls.newTlsManagerWith Tls.tlsManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro (timeoutMs * 1000)}

-- | How the budget of a session calls buckette ("System.Agents.Budget.Session").
data SessionCalls = SessionCalls
    { scManager :: Http.Manager
    , scUrl :: Text
    , scRetries :: Int
    , scKey :: IO (Either LedgerError Text)
    -- ^ The key as it is now: asked for each call.
    }

{- | A ledger with the key a session brought. No redirect is followed, so the
key goes to the one address; a refused key is 'LedgerKeyRefused'; and no key
is made from it: a helper with a @scopedKey@ share uses the session's own.
-}
sessionHttpLedger :: SessionCalls -> Ledger
sessionHttpLedger calls = self
  where
    self = (ledgerOver (const (pure self)) call){lgScoped = \_ _ _ -> pure (Right self)}
    call method path body =
        calls.scKey >>= \case
            Left e -> pure (Left e)
            Right key -> request (HttpLedgerConfig calls.scUrl key 0 calls.scRetries) calls.scManager 0 classifyForSession method path body

{- | 'classifyError' where the key may be replaced: 401 and 403 are about the
key. A redirect is none of buckette's answers.
-}
classifyForSession :: Int -> LByteString.ByteString -> LedgerError
classifyForSession st raw = case classifyError st raw of
    e@(LedgerUnreachable _) -> e
    LedgerConfigError code msg | st `elem` [401, 403] -> LedgerKeyRefused code msg
    LedgerRequestError 403 code msg -> LedgerKeyRefused (if Text.null code then "forbidden" else code) msg
    LedgerRequestError s _ _ | s >= 300 && s < 400 -> LedgerConfigError "redirected" "the address answers with a redirect, which is not followed"
    e -> e

ledgerOver :: (Text -> IO Ledger) -> (HttpTypes.Method -> Text -> Maybe Aeson.Value -> IO (Either LedgerError (Int, LByteString.ByteString))) -> Ledger
ledgerOver withKey call =
    Ledger
        { lgHealth = unit "GET" "/health" Nothing
        , lgWhoAmI = json "GET" "/tenants/me" Nothing parseKeyInfo
        , lgBucket = \b -> json "GET" ("/buckets/" <> b) Nothing parseBucketInfo
        , lgCheck = \b r -> depletedAsShortfall r.crqAmounts ConsumeRefused <$> json "POST" ("/buckets/" <> b <> "/check") (Just (consumeBody r)) parseConsumeOutcome
        , lgConsume = \b r -> depletedAsShortfall r.crqAmounts ConsumeRefused <$> json "POST" ("/buckets/" <> b <> "/consume") (Just (consumeBody r)) parseConsumeOutcome
        , lgReserve = \b r -> depletedAsShortfall r.rrqAmounts ReserveRefused <$> json "POST" ("/buckets/" <> b <> "/reservations") (Just (reserveBody r)) parseReserveOutcome
        , lgGrow = \b rid amounts txn ->
            depletedAsShortfall amounts ReserveRefused
                <$> json
                    "POST"
                    ("/buckets/" <> b <> "/reservations/" <> rid <> "/grow")
                    (Just (Aeson.object (["grqAmounts" .= amounts] <> catMaybes [("grqTransactionId" .=) <$> txn])))
                    parseReserveOutcome
        , lgRefresh = \b rid at ->
            json "POST" ("/buckets/" <> b <> "/reservations/" <> rid <> "/refresh") (Just (Aeson.object ["rfrExpiresAt" .= at])) parseReservation
        , lgCommit = \b rid amounts meta ->
            unit "POST" ("/buckets/" <> b <> "/reservations/" <> rid <> "/commit") (Just (Aeson.object ["crqAmounts" .= amounts, "crqMetadata" .= meta]))
        , lgRelease = \b rid -> unit "POST" ("/buckets/" <> b <> "/reservations/" <> rid <> "/release") (Just (Aeson.object ["rlrOutcome" .= ("released" :: Text)]))
        , lgHoldStatus = \b rid -> json "GET" ("/buckets/" <> b <> "/reservations/" <> rid) Nothing (Aeson.withObject "Reservation" (.: "rvStatus"))
        , lgEta = \b amounts cls ->
            json "POST" ("/buckets/" <> b <> "/eta") (Just (Aeson.object (["etqAmounts" .= amounts] <> catMaybes [("etqClass" .=) <$> cls]))) parseEtaAnswer
        , lgActiveHolds = \b (k, v) ->
            json "GET" ("/buckets/" <> b <> "/reservations?status=active&metadata=" <> urlEncode (k <> ":" <> v)) Nothing (Aeson.listParser parseReservation)
        , lgSplit = \b s ->
            json
                "POST"
                ("/buckets/" <> b <> "/split")
                ( Just
                    ( Aeson.object
                        ( ["srAllocation" .= s.spqAllocation, "srMetadata" .= s.spqMetadata]
                            <> catMaybes [("srIdempotencyKey" .=) <$> s.spqIdempotencyKey, ("srExpiresAt" .=) <$> s.spqExpiresAt]
                        )
                    )
                )
                (Aeson.withObject "SplitResp" (.: "srChildId"))
        , lgReclaim = \b -> unit "POST" ("/buckets/" <> b <> "/reclaim") (Just (Aeson.object ["rrMode" .= ("ReclaimAll" :: Text), "rrCascade" .= True]))
        , lgScoped = \b name expires -> do
            minted <-
                json
                    "POST"
                    "/api-keys"
                    ( Just
                        ( Aeson.object
                            [ "cakreName" .= name
                            , "cakreScopes" .= (["ScopeConsume", "ScopeRead"] :: [Text])
                            , "cakreBucketId" .= b
                            , "cakreExpiresAt" .= expires
                            ]
                        )
                    )
                    (Aeson.withObject "CreateApiKeyResp" (.: "cakrKey"))
            case minted of
                Left e -> pure (Left e)
                Right key -> Right <$> withKey key
        , lgRequest = \method path body ->
            call (Text.encodeUtf8 method) path body >>= \case
                Left e -> pure (Left e)
                Right (_, raw)
                    | LByteString.null raw -> pure (Right Aeson.Null)
                    | otherwise -> pure (either (Left . decodeError) Right (Aeson.eitherDecode raw))
        }
  where
    json :: HttpTypes.Method -> Text -> Maybe Aeson.Value -> (Aeson.Value -> Aeson.Parser a) -> IO (Either LedgerError a)
    json method path body k =
        call method path body >>= \case
            Left e -> pure (Left e)
            Right (_, raw) -> pure $ either (Left . decodeError) Right (Aeson.eitherDecode raw >>= Aeson.parseEither k)
    unit method path body = fmap (const ()) <$> call method path body
    decodeError e = LedgerRequestError 200 "bad_response" ("could not read buckette's answer: " <> Text.pack e)
    urlEncode = Text.decodeUtf8 . HttpTypes.urlEncode True . Text.encodeUtf8

{- | A @422 depleted@ is a refusal like a shortfall, not a server error
(the tenant guide, "Start here"): the whole request is short.
-}
depletedAsShortfall :: Amounts -> (Shortfall -> a) -> Either LedgerError a -> Either LedgerError a
depletedAsShortfall amounts mk = \case
    Left (LedgerRequestError 422 "depleted" _) -> Right (mk (Shortfall amounts Map.empty (Just (EtaUnknown "BucketDepleted")) Nothing))
    other -> other

consumeBody :: ConsumeRequest -> Aeson.Value
consumeBody r =
    Aeson.object $
        [ "crAmounts" .= r.crqAmounts
        , "crMode" .= Aeson.object ["tag" .= (if r.crqPartial then "Partial" else "Strict" :: Text)]
        , "crMetadata" .= r.crqMetadata
        ]
            <> catMaybes [("crClass" .=) <$> r.crqClass, ("crIdempotencyKey" .=) <$> r.crqIdempotencyKey]

reserveBody :: ReserveRequest -> Aeson.Value
reserveBody r =
    Aeson.object $
        [ "rrvAmounts" .= r.rrqAmounts
        , "rrvMode" .= Aeson.object ["tag" .= ("Strict" :: Text)]
        , "rrvExpiresAt" .= r.rrqExpiresAt
        , "rrvMetadata" .= r.rrqMetadata
        ]
            <> catMaybes [("rrvClass" .=) <$> r.rrqClass, ("rrvTransactionId" .=) <$> r.rrqTransactionId]

{- | One request, retried while buckette is unreachable. The answer is the
status and body of a 2xx, or the classified error. At most so many redirects
are followed.
-}
request :: HttpLedgerConfig -> Http.Manager -> Int -> (Int -> LByteString.ByteString -> LedgerError) -> HttpTypes.Method -> Text -> Maybe Aeson.Value -> IO (Either LedgerError (Int, LByteString.ByteString))
request cfg mgr redirects classify method path body = attempt (max 0 cfg.hlRetries)
  where
    attempt :: Int -> IO (Either LedgerError (Int, LByteString.ByteString))
    attempt left = do
        r <- once
        case r of
            Left e | isUnreachable e && left > 0 -> threadDelay 200_000 >> attempt (left - 1)
            _ -> pure r
    once = do
        built <- try (Http.parseRequest (Text.unpack (Text.dropWhileEnd (== '/') cfg.hlUrl <> path)))
        case built of
            Left (e :: SomeException) -> pure (Left (LedgerConfigError "bad_url" (describeException e)))
            Right req0 -> do
                let req =
                        req0
                            { Http.method = method
                            , Http.redirectCount = redirects
                            , Http.requestHeaders =
                                [ ("Authorization", "Bearer " <> Text.encodeUtf8 cfg.hlKey)
                                , ("Content-Type", "application/json")
                                , ("Accept", "application/json")
                                ]
                            , Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body
                            }
                res <- try (Http.httpLbs req mgr)
                case res of
                    Left (e :: SomeException) -> pure (Left (LedgerUnreachable (transportError e)))
                    Right rsp -> do
                        let st = HttpTypes.statusCode (Http.responseStatus rsp)
                        pure $
                            if st >= 200 && st < 300
                                then Right (st, Http.responseBody rsp)
                                else Left (classify st (Http.responseBody rsp))
    -- An exception's text may quote the request; keep only what it is.
    transportError e =
        let s = Text.pack (show e)
         in if "ResponseTimeout" `Text.isInfixOf` s
                then "timeout"
                else
                    if "ConnectionFailure" `Text.isInfixOf` s || "ConnectionTimeout" `Text.isInfixOf` s
                        then "connection failed"
                        else "transport error"

{- | §8.2: what is about the network or the tenant is "unreachable"; a bad
key, a missing bucket and the class errors are configuration errors.
-}
classifyError :: Int -> LByteString.ByteString -> LedgerError
classifyError st raw =
    let (code, msg) = case Aeson.decode raw of
            Just (Aeson.Object o) -> (textField "errCode" o, textField "errMessage" o)
            _ -> ("", "")
        unreachable = LedgerUnreachable (Text.pack (show st) <> (if Text.null code then "" else " " <> code))
     in if
            | st >= 500 -> unreachable
            | st == 429 -> unreachable
            | code `elem` ["tenant_on_hold", "tenant_moved", "rate_limited"] -> unreachable
            | st == 410 -> unreachable
            | code == "transaction_id_used" -> LedgerTransactionUsed
            | st == 401 -> LedgerConfigError (if Text.null code then "unauthorized" else code) msg
            | code `elem` ["wrong_key_kind", "unknown_class", "class_required", "class_not_allowed", "class_limited_key", "bucket_not_active", "forbidden"] -> LedgerConfigError code msg
            | st == 404 -> LedgerConfigError (if Text.null code then "not_found" else code) msg
            | otherwise -> LedgerRequestError st code msg
  where
    textField k o = case KeyMap.lookup k o of
        Just (Aeson.String t) -> t
        _ -> ""

-------------------------------------------------------------------------------
-- Answers
-------------------------------------------------------------------------------

amountsAt :: Aeson.Object -> Aeson.Key -> Aeson.Parser Amounts
amountsAt o k = fromMaybe Map.empty <$> o .:? k

parseProtection :: Aeson.Value -> Aeson.Parser Protection
parseProtection = Aeson.withObject "ConsumeProtection" $ \o ->
    Protection <$> o .: "cpClass" <*> amountsAt o "cpFloor" <*> o .: "cpProtected"

parseEtaAnswer :: Aeson.Value -> Aeson.Parser Eta
parseEtaAnswer = Aeson.withObject "EtaAnswer" $ \o -> do
    tag <- o .: "tag"
    case tag :: Text of
        "EtaAt" -> EtaAt <$> o .: "eaSeconds"
        "EtaNever" -> EtaNever <$> (reason =<< o .:? "eaReason")
        "EtaUnknown" -> EtaUnknown <$> (reason =<< o .:? "eaReason")
        other -> fail ("unknown ETA " <> Text.unpack other)
  where
    reason :: Maybe Aeson.Value -> Aeson.Parser Text
    reason = \case
        Just (Aeson.String t) -> pure t
        Just (Aeson.Object r) -> fromMaybe "" <$> r .:? "tag"
        _ -> pure ""

parseShortfallEta :: Maybe Aeson.Value -> Aeson.Parser (Maybe Eta)
parseShortfallEta = \case
    Nothing -> pure Nothing
    Just Aeson.Null -> pure Nothing
    Just v -> flip (Aeson.withObject "ShortfallEta") v $ \o -> o .:? "seOverall" >>= traverse parseEtaAnswer

parseConsumeOutcome :: Aeson.Value -> Aeson.Parser ConsumeOutcome
parseConsumeOutcome = Aeson.withObject "ConsumeOutcome" $ \o -> do
    tag <- o .: "tag"
    prot <- o .:? "coProtection" >>= maybeParse parseProtection
    case tag :: Text of
        "ConsumeSuccess" -> Consumed <$> amountsAt o "coConsumed" <*> amountsAt o "coRemaining" <*> pure prot
        "ConsumeShortfall" -> do
            eta <- o .:? "coEta" >>= parseShortfallEta
            ConsumeRefused <$> (Shortfall <$> amountsAt o "coShortfall" <*> amountsAt o "coAvailable" <*> pure eta <*> pure prot)
        other -> fail ("unexpected consume outcome " <> Text.unpack other)

parseReservation :: Aeson.Value -> Aeson.Parser Reservation
parseReservation = Aeson.withObject "Reservation" $ \o ->
    Reservation <$> o .: "rvId" <*> amountsAt o "rvAmounts" <*> o .:? "rvExpiresAt" <*> o .:? "rvTransactionId"

parseReserveOutcome :: Aeson.Value -> Aeson.Parser ReserveOutcome
parseReserveOutcome = Aeson.withObject "ReserveOutcome" $ \o -> do
    tag <- o .: "tag"
    case tag :: Text of
        "ReserveSuccess" -> Reserved <$> (o .: "rsReservation" >>= parseReservation)
        "ReserveShortfall" -> do
            prot <- o .:? "roProtection" >>= maybeParse parseProtection
            ReserveRefused <$> (Shortfall <$> amountsAt o "roShortfall" <*> amountsAt o "roAvailable" <*> pure Nothing <*> pure prot)
        other -> fail ("unexpected reserve outcome " <> Text.unpack other)

parseKeyInfo :: Aeson.Value -> Aeson.Parser KeyInfo
parseKeyInfo = Aeson.withObject "TenantInfo" $ \o ->
    KeyInfo <$> o .: "tiName" <*> o .:? "tiKeyScopes" Aeson..!= [] <*> o .:? "tiKeyBucketIds" Aeson..!= []

parseBucketInfo :: Aeson.Value -> Aeson.Parser BucketInfo
parseBucketInfo = Aeson.withObject "Bucket" $ \o -> do
    dims <- o .: "bucketResources" >>= traverse (Aeson.withObject "ResourceAmount" (\r -> DimensionInfo <$> r .: "raMode" <*> (fromMaybe 0 <$> r .:? "raAvailable")))
    classes <- o .:? "bucketClassConfig" >>= maybeParse parseClasses
    schedule <- o .:? "bucketReplenishConfig" :: Aeson.Parser (Maybe Aeson.Value)
    policy <- o .:? "bucketReservationPolicy" :: Aeson.Parser (Maybe Aeson.Value)
    BucketInfo
        <$> o .: "bucketId"
        <*> o .: "bucketStatus"
        <*> pure dims
        <*> pure classes
        <*> pure (isJust (nonNull schedule))
        <*> pure (isJust (nonNull policy >>= nonEmptyObject))
  where
    nonNull = \case
        Just Aeson.Null -> Nothing
        other -> other
    nonEmptyObject = \case
        Aeson.Object m | KeyMap.null m -> Nothing
        v -> Just v
    parseClasses = Aeson.withObject "ClassConfig" $ \o -> do
        raw <- o .: "classes" :: Aeson.Parser (Map Text (Map Text Aeson.Value))
        cls <- traverse (traverse (Aeson.withObject "ClassFloor" (\f -> ClassFloorInfo <$> f .: "floor" <*> f .:? "release" Aeson..!= "linear"))) raw
        BucketClasses cls <$> o .:? "default_class"

maybeParse :: (Aeson.Value -> Aeson.Parser a) -> Maybe Aeson.Value -> Aeson.Parser (Maybe a)
maybeParse p = \case
    Nothing -> pure Nothing
    Just Aeson.Null -> pure Nothing
    Just v -> Just <$> p v
