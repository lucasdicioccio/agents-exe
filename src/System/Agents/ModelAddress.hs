{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The address an agent calls its model at, read the way the call reads it:
by http-client, with the same path added. So what is shown and compared here
is where a request (and its key) goes, whatever the text looks like.

Two addresses are the same when their scheme, host, port and path are. The
case of the scheme and of the host, a port that is the scheme's own, and one
slash at the end of the path make no difference. Everything else does: the
case of the path, an encoded character, @localhost@ and @127.0.0.1@, a dot at
the end of the host's name. User info, a query and a fragment of an agent's
address are never shown, and not compared: they do not change where a request
goes.
-}
module System.Agents.ModelAddress (
    ModelAddress,
    agentAddress,
    readAddress,
    renderAddress,
    shownAddress,
    parseExpectedAddress,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Char (isAscii, toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as Http

import qualified System.Agents.Base as Base

-- | Equal when the addresses are the same. Made by 'readAddress'.
data ModelAddress = ModelAddress
    { maSecure :: Bool
    , maHost :: ByteString
    , maPort :: Int
    , maPath :: ByteString
    -- ^ Without the slash at its end.
    }
    deriving (Show, Eq, Ord)

-- | Where an agent's calls to its model go; 'Nothing' when they fail before they leave.
agentAddress :: Base.Agent -> Maybe ModelAddress
agentAddress = readAddress . Base.modelUrl

-- | The address of a base URL ('Base.modelUrl').
readAddress :: Text -> Maybe ModelAddress
readAddress url = do
    req <- Http.parseRequest (Text.unpack (url <> called))
    let path = Http.path req
        -- With a query in the URL, what the call adds ends up there.
        base = fromMaybe path (Char8.stripSuffix (Text.encodeUtf8 called) path)
    guard (not (Char8.null (Http.host req)))
    pure $ ModelAddress (Http.secure req) (Char8.map toLower (Http.host req)) (Http.port req) (fromMaybe base (Char8.stripSuffix "/" base))
  where
    called = "/chat/completions"

-- | Without user info, query or fragment, so that it holds no credentials.
renderAddress :: ModelAddress -> Text
renderAddress a =
    (if a.maSecure then "https://" else "http://")
        <> bracketed (text a.maHost)
        <> (if a.maPort == (if a.maSecure then 443 else 80) then "" else ":" <> Text.pack (show a.maPort))
        <> text a.maPath
  where
    text = Text.decodeUtf8Lenient
    bracketed host = if Text.any (== ':') host && not ("[" `Text.isPrefixOf` host) then "[" <> host <> "]" else host

-- | An agent's address, for a person or a client; never the text it was read from.
shownAddress :: Maybe ModelAddress -> Text
shownAddress = maybe "an address that cannot be read" renderAddress

{- | An address a client expects. Unlike an agent's, one with user info, a
query or a fragment is refused: nothing would hold it to them.
-}
parseExpectedAddress :: Text -> Either Text ModelAddress
parseExpectedAddress raw
    | not (any (`Text.isPrefixOf` Text.toLower raw) ["http://", "https://"]) = Left "it does not start with http:// or https://"
    | Text.any (\c -> not (isAscii c) || c <= ' ' || c == '\DEL' || c == '\\') raw = Left "it has a space, a backslash or a character that is not plain ASCII"
    | Text.any (== '@') authority = Left "it has user info"
    | Text.any (`elem` ("?#" :: String)) raw = Left "it has a query or a fragment"
    | otherwise = maybe (Left "it cannot be read") Right (readAddress raw)
  where
    authority = Text.takeWhile (/= '/') (Text.drop 3 (snd (Text.breakOn "://" raw)))
