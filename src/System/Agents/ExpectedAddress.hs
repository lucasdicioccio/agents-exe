{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The address a client expects a session to call its model at
(@expected_model_address@), and what of it holds for the session's helpers.

A client gives a session a key because it knows where the key goes. What it
knew can stop being true without it: the agent's file changes, a helper lives
elsewhere, the session goes on as another agent. So the address it expected is
kept with the session, and nothing is sent to another one:

* the session's own expectation holds for its agent, whatever agent that is
  by now and whatever key that uses;
* a helper's session has none of its own. It gets what its caller's session
  expects for the key that one uses ('HeldKey'), and only an agent that uses
  that same key is held to it. A helper with another key goes where its file
  says, and hands on what it was given to its own helpers.

With either, no redirect is followed from a model's server: that is another
address too.
-}
module System.Agents.ExpectedAddress (
    Expected (..),
    HeldKey (..),
    KeyRef (..),
    noExpected,
    expectAddress,
    expectedOwn,
    isExpecting,
    handedDown,
    addressRefusal,
    AddressRefusal (..),
    addressRefusalMessage,

    -- * Stored
    encodeExpected,
    decodeExpected,
) where

import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.List (find, nub)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import qualified System.Agents.Base as Base
import System.Agents.ModelAddress (ModelAddress, agentAddress, parseExpectedAddress, renderAddress, shownAddress)
import System.Agents.Tools.Params.Types (ParamName)

-- | Which key an agent calls its model with; never the key.
data KeyRef
    = -- | The one a person types for this parameter ('Base.apiKeyParam').
      TypedFor ParamName
    | -- | The stored one with this id ('Base.apiKeyId').
      StoredAs Text
    | -- | None. Nobody is held to an address by it, but it is no reason to follow redirects.
      NoKey
    deriving (Show, Eq)

-- | A key, and the only address it may be sent to.
data HeldKey = HeldKey KeyRef ModelAddress
    deriving (Show, Eq)

data Expected
    = Expected
        { exOwn :: Maybe ModelAddress
        -- ^ What was asked for this session.
        , exHeld :: [HeldKey]
        -- ^ What its caller's session expects, when it is a helper's.
        }
    | -- | What is stored cannot be read: nothing is sent at all, rather than anywhere.
      ExpectedUnreadable Aeson.Value
    deriving (Show, Eq)

noExpected :: Expected
noExpected = Expected Nothing []

-- | The same, with this address for the session's own agent.
expectAddress :: ModelAddress -> Expected -> Expected
expectAddress address = \case
    Expected _ held -> Expected (Just address) held
    lost -> lost

expectedOwn :: Expected -> Maybe ModelAddress
expectedOwn = \case
    Expected own _ -> own
    ExpectedUnreadable _ -> Nothing

isExpecting :: Expected -> Bool
isExpecting = \case
    Expected own held -> isJust own || not (null held)
    ExpectedUnreadable _ -> True

keysOf :: Base.Agent -> [KeyRef]
keysOf agent = case [TypedFor p | Just p <- [Base.apiKeyParam agent]] <> [StoredAs k | let k = Base.apiKeyId agent, not (Text.null k)] of
    [] -> [NoKey]
    keys -> keys

-- | What the helpers of this agent are held to, when it runs under this.
handedDown :: Base.Agent -> Expected -> [HeldKey]
handedDown agent = \case
    Expected own held -> nub ([HeldKey key address | Just address <- [own], key <- keysOf agent] <> held)
    ExpectedUnreadable _ -> []

-- | An agent that would call another address than the one expected.
data AddressRefusal = AddressRefusal
    { arExpected :: Text
    , arActual :: Text
    }
    deriving (Show, Eq)

-- | Why this agent may not call its model, if it may not.
addressRefusal :: Base.Agent -> Expected -> Maybe AddressRefusal
addressRefusal agent = \case
    ExpectedUnreadable _ -> Just (AddressRefusal "an address that cannot be read any more" actual)
    Expected own held -> refusal <$> find ((/= agentAddress agent) . Just) ([a | Just a <- [own]] <> [a | HeldKey key a <- held, key /= NoKey, key `elem` keysOf agent])
  where
    actual = shownAddress (agentAddress agent)
    refusal expected = AddressRefusal (renderAddress expected) actual

addressRefusalMessage :: AddressRefusal -> Text
addressRefusalMessage r =
    "this session is to call its model at " <> r.arExpected <> ", and the agent would call " <> r.arActual <> ": nothing was sent"

instance Aeson.ToJSON KeyRef where
    toJSON = \case
        TypedFor p -> Aeson.object ["param" .= p]
        StoredAs k -> Aeson.object ["id" .= k]
        NoKey -> Aeson.object []

instance Aeson.FromJSON KeyRef where
    parseJSON = Aeson.withObject "KeyRef" $ \o ->
        (,) <$> o .:? "param" <*> o .:? "id" >>= \case
            (Just p, Nothing) -> pure (TypedFor p)
            (Nothing, Just k) -> pure (StoredAs k)
            (Nothing, Nothing) -> pure NoKey
            _ -> fail "a key is typed or stored"

instance Aeson.ToJSON HeldKey where
    toJSON (HeldKey key address) = Aeson.object ["key" .= key, "address" .= renderAddress address]

instance Aeson.FromJSON HeldKey where
    parseJSON = Aeson.withObject "HeldKey" $ \o ->
        HeldKey <$> o .: "key" <*> (o .: "address" >>= address)
      where
        address = either (fail . Text.unpack) pure . parseExpectedAddress

instance Aeson.ToJSON Expected where
    toJSON = \case
        Expected own held -> Aeson.object $ ["own" .= renderAddress a | Just a <- [own]] <> ["held" .= held | not (null held)]
        ExpectedUnreadable raw -> raw

-- | Never fails: what cannot be read is 'ExpectedUnreadable'.
instance Aeson.FromJSON Expected where
    parseJSON raw = pure $ case Aeson.fromJSON raw of
        Aeson.Success (Just (Stored own held)) | isJust own || not (null held) -> Expected own held
        _ -> ExpectedUnreadable raw

data Stored = Stored (Maybe ModelAddress) [HeldKey]

instance Aeson.FromJSON Stored where
    parseJSON = Aeson.withObject "Expected" $ \o -> do
        own <- o .:? "own" >>= traverse (either (fail . Text.unpack) pure . parseExpectedAddress)
        held <- o .:? "held"
        pure (Stored own (maybe [] id held))

{- | What is kept with a session; 'Nothing' for one that expects nothing. -}
encodeExpected :: Expected -> Maybe Text
encodeExpected expected
    | isExpecting expected = Just $ case expected of
        ExpectedUnreadable (Aeson.String raw) -> raw
        _ -> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode expected))
    | otherwise = Nothing

decodeExpected :: Maybe Text -> Expected
decodeExpected = \case
    Nothing -> noExpected
    Just raw -> case Aeson.decodeStrict' (Text.encodeUtf8 raw) >>= \v -> case Aeson.fromJSON v of Aeson.Success e -> Just e; _ -> Nothing of
        Just expected -> expected
        Nothing -> ExpectedUnreadable (Aeson.String raw)
