{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The LLM key a person types for their own session (an agent's
@apiKeyParam@), as opposed to the keys of the API keys file.

Such a key lives in the memory of the process that received it, next to the
session ('System.Agents.Host.Runner.LiveSession'), and nowhere else. This
module holds what does not depend on the runner: which agents ask for one,
what is accepted as one, what makes an agent file refused at load, and how
the key is taken out of whatever the model's server answers.

A key is kept for a 'KeySlot': the parameter it was typed for and the
endpoint the agent had then. An agent whose endpoint is another one (a tail
call, a helper, an edited file) does not find it, so a key never goes to a
server the person was not shown.
-}
module System.Agents.TypedKey (
    -- * Which agents ask for a key
    KeySlot (..),
    agentKeySlot,
    keyParamErrors,

    -- * What is typed
    parseTypedKey,

    -- * Where an agent finds it
    TypedKeySource (..),
    typedKeyMissingMessage,
    typedKeyRefusedMessage,

    -- * Keeping it out of everything else
    redactKey,
    redactCutKey,
    redactKeyBytes,
    redactKeyValue,
    redactingDeltas,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import qualified System.Agents.Base as Base
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Tools.Params.Types (ParamName, ParamScope (..), ParameterDecl (..), ProcessParams)

-- | What a typed key is for: a parameter, and the endpoint it may be sent to.
data KeySlot = KeySlot
    { ksParam :: ParamName
    , ksEndpoint :: Text
    }
    deriving (Show, Eq, Ord)

-- | The key an agent asks the person for ('Base.apiKeyParam'), if it does.
agentKeySlot :: Base.Agent -> Maybe KeySlot
agentKeySlot agent = (`KeySlot` agent.modelUrl) <$> agent.apiKeyParam

{- | Why an agent's @apiKeyParam@ is refused at load; empty when it is fine
or when it has none. The parameter must be one that only a person can fill,
and that nothing but the call to the model reads.
-}
keyParamErrors :: ProcessParams -> Base.Agent -> [Text]
keyParamErrors processParams agent = case agent.apiKeyParam of
    Nothing -> []
    Just p -> map (("apiKeyParam '" <> p <> "': ") <>) (errorsOf p)
  where
    errorsOf :: ParamName -> [Text]
    errorsOf p =
        ["the agent also names the key '" <> agent.apiKeyId <> "' of the API keys file: set \"apiKeyId\": \"\"" | not (Text.null agent.apiKeyId)]
            <> maybe ["it is not one of the agent's parameters"] declErrors (find ((== p) . (.paramName)) (fromMaybe [] agent.parameters))
            <> ["the server was started with a value for it (--set, --pin or --params-file); only a person starting a session may give one" | Map.member p processParams]
            <> ["a tool, a toolbox secret, a helper's \"with\" or the budget reads it; only the call to the model may" | readsParam p (Aeson.toJSON agent)]
    declErrors :: ParameterDecl -> [Text]
    declErrors d =
        ["the parameter must be \"secret\": true" | not d.paramSecret]
            <> ["the parameter must be \"scope\": \"session\"" | d.paramScope /= ScopeSession]
            <> ["the parameter cannot be \"required\": false" | not d.paramRequired]
            <> ["the parameter cannot have a default" | isJust d.paramDefault]

{- | Whether a piece of an agent's configuration takes its value from the
parameter: a binding (@{"tag": "Param"}@), a toolbox secret
(@{"tag": "ParamSource"}@) or a budget's bucket (@{"param": ...}@).
-}
readsParam :: ParamName -> Aeson.Value -> Bool
readsParam p = \case
    Aeson.Object o ->
        ( KeyMap.lookup "contents" o == Just (Aeson.String p)
            && KeyMap.lookup "tag" o `elem` [Just "Param", Just "ParamSource"]
        )
            || KeyMap.lookup "param" o == Just (Aeson.String p)
            || any (readsParam p) (KeyMap.elems o)
    Aeson.Array xs -> any (readsParam p) (toList xs)
    _ -> False

{- | What is accepted as a key: a string of 8 to 4096 visible ASCII
characters without quotes or backslashes. This is what an HTTP header can
carry, what JSON writes as it is, and long enough for 'redactKey' to find
it without blanking ordinary text.
-}
parseTypedKey :: Aeson.Value -> Maybe OpenAI.ApiKey
parseTypedKey = \case
    Aeson.String raw
        | let t = Text.strip raw
        , Text.length t >= 8
        , Text.length t <= 4096
        , Text.all (\c -> c > ' ' && c < '\DEL' && c `notElem` ("\"\\" :: String)) t ->
            Just (OpenAI.ApiKey (Text.encodeUtf8 t))
    _ -> Nothing

-- | How an agent gets the key typed for its session, at each call to its model.
data TypedKeySource = TypedKeySource
    { tksLookup :: IO (Maybe OpenAI.ApiKey)
    , tksRefused :: OpenAI.ApiKey -> IO ()
    -- ^ The model's server refused this key: forget it, so it is asked for again.
    }

-- | The error of a call to the model while the session has no key.
typedKeyMissingMessage :: Text -> ParamName -> Text
typedKeyMissingMessage agentSlug p =
    "agent '"
        <> agentSlug
        <> "' calls its model with the key a person types, and this session has none now: it is kept in memory only, so a restart, a long idle time or a fork loses it. Type it again on the session's page, or send it as \"params\": {\""
        <> p
        <> "\": ...} (agents-server only)"

{- | The error of a call whose key the server refused, with the HTTP status.
The server's own words are left out: providers quote part of a wrong key.
-}
typedKeyRefusedMessage :: ParamName -> Int -> Text
typedKeyRefusedMessage p status =
    "LLM API call failed: HTTP error: "
        <> Text.pack (show status)
        <> ": the model's server refused the key typed for this session ('"
        <> p
        <> "')"
        <> (if status == 401 then "; it is forgotten now, type it again" else "")

redactedMark :: Text
redactedMark = "<redacted>"

{- | Blank every occurrence of the key, and of a piece of it from its start:
providers quote a wrong key with its end masked. Only from 16 characters on,
since the first ones ("sk-proj-") are not secret and are ordinary text.
-}
redactKey :: OpenAI.ApiKey -> Text -> Text
redactKey key = Text.decodeUtf8Lenient . redactKeyBytes key . Text.encodeUtf8

{- | 'redactKey' on an error message that may have been cut to a length
("... (truncated)"), hence in the middle of the key: the piece of it left
before the cut goes too.
-}
redactCutKey :: OpenAI.ApiKey -> Text -> Text
redactCutKey key = Text.intercalate cut . blankEnds . Text.splitOn cut . redactKey key
  where
    cut = "... (truncated)"
    blankEnds parts = [Text.dropEnd (keyStartAtEnd key p) p | p <- take (length parts - 1) parts] <> drop (length parts - 1) parts

-- | The length of the longest end of the text that is a start of the key.
keyStartAtEnd :: OpenAI.ApiKey -> Text -> Int
keyStartAtEnd key t = fromMaybe 0 (find (\n -> Text.takeEnd n t == Text.take n needle) [longest, longest - 1 .. 1])
  where
    needle = Text.decodeUtf8 (OpenAI.revealApiKey key)
    longest = min (Text.length t) (Text.length needle - 1)

-- | 'redactKey', on bytes.
redactKeyBytes :: OpenAI.ApiKey -> ByteString -> ByteString
redactKeyBytes key = go
  where
    (start, end) = ByteString.splitAt 16 (OpenAI.revealApiKey key)
    go s = case ByteString.breakSubstring start s of
        (before, rest)
            | ByteString.null rest -> before
            | otherwise -> before <> Text.encodeUtf8 redactedMark <> go (dropCommon end (ByteString.drop (ByteString.length start) rest))
    dropCommon k s = case (ByteString.uncons k, ByteString.uncons s) of
        (Just (a, k'), Just (b, s')) | a == b -> dropCommon k' s'
        _ -> s

-- | 'redactKey' on every string of a JSON value, object keys included.
redactKeyValue :: OpenAI.ApiKey -> Aeson.Value -> Aeson.Value
redactKeyValue key = go
  where
    go = \case
        Aeson.String t -> Aeson.String (redactKey key t)
        Aeson.Array xs -> Aeson.Array (fmap go xs)
        Aeson.Object o -> Aeson.Object (KeyMap.fromList [(Key.fromText (redactKey key (Key.toText k)), go v) | (k, v) <- KeyMap.toList o])
        v -> v

{- | Wrap a consumer of streamed text so that the key never passes, even cut
in several pieces: text that could be the start of the key is held back
until what follows tells. The second action sends what is still held, once
the answer is complete.
-}
redactingDeltas :: OpenAI.ApiKey -> (Text -> IO ()) -> IO (Text -> IO (), IO ())
redactingDeltas key emit = do
    heldRef <- newIORef ""
    let send t = if Text.null t then pure () else emit t
        onDelta delta = do
            held <- readIORef heldRef
            -- Whole keys first: the end of one can look like the start of the next.
            let text = Text.replace (Text.decodeUtf8 (OpenAI.revealApiKey key)) redactedMark (held <> delta)
                keep = keyStartAtEnd key text
                (out, rest) = Text.splitAt (Text.length text - keep) text
            writeIORef heldRef rest
            send (redactKey key out)
        flush = readIORef heldRef >>= send . redactKey key >> writeIORef heldRef ""
    pure (onDelta, flush)
