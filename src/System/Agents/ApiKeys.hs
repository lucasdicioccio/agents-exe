{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module System.Agents.ApiKeys (
    -- * API Key types
    ApiKey (..),
    ApiKeys (..),

    -- * Loaded API keys
    LoadedApiKeys (..),
    lookupApiKey,
    addApiKeys,
    missingApiKeyMessage,
    readOpenApiKeysFile,
    readOpenApiKeysFileStrict,
    ApiKeysFileError (..),
) where

import Control.Exception (Exception (..), throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text.Encoding as TextEncoding
import System.Directory (doesFileExist)

import qualified System.Agents.LLMs.OpenAI as OpenAI

data ApiKey = ApiKey
    { apiKeyId :: Text
    , apiKeyValue :: Text
    }

instance ToJSON ApiKey where
    toJSON k = Aeson.object ["id" .= k.apiKeyId, "value" .= k.apiKeyValue]

instance FromJSON ApiKey where
    parseJSON = Aeson.withObject "ApiKey" $ \o ->
        ApiKey <$> o .: "id" <*> o .: "value"

data ApiKeys = ApiKeys [ApiKey]

instance ToJSON ApiKeys where
    toJSON (ApiKeys xs) = Aeson.object ["keys" .= xs]

instance FromJSON ApiKeys where
    parseJSON = Aeson.withObject "ApiKeys" $ \o ->
        ApiKeys <$> o .: "keys"

{- | The LLM API keys a process has. "No keys file" and "a keys file without
that key" are different: only the second makes a named key an error
('lookupApiKey').
-}
data LoadedApiKeys
    = -- | No API keys file: every agent calls its model without authentication.
      NoApiKeysFile
    | -- | The keys of an API keys file, by id.
      ApiKeysFile [(Text, OpenAI.ApiKey)]

{- | The key an agent's @apiKeyId@ names. 'Nothing' is no key on purpose: an
empty id, or no keys file at all. 'Left' is a keys file without that id
(the id, for 'missingApiKeyMessage'): never call the model then.
-}
lookupApiKey :: LoadedApiKeys -> Text -> Either Text (Maybe OpenAI.ApiKey)
lookupApiKey _ "" = Right Nothing
lookupApiKey NoApiKeysFile _ = Right Nothing
lookupApiKey (ApiKeysFile keys) keyId = maybe (Left keyId) (Right . Just) (lookup keyId keys)

{- | The first keys, plus the second ones when the first come from a file.
Without a file there is nothing to add to: every named key is accepted.
-}
addApiKeys :: LoadedApiKeys -> LoadedApiKeys -> LoadedApiKeys
addApiKeys (ApiKeysFile xs) (ApiKeysFile ys) = ApiKeysFile (xs <> ys)
addApiKeys keys _ = keys

-- | What to tell the user about an agent (its slug) naming a key (its id) no keys file has.
missingApiKeyMessage :: Text -> Text -> Text
missingApiKeyMessage agentSlug keyId =
    "agent '"
        <> agentSlug
        <> "' names the API key '"
        <> keyId
        <> "', which is not in the API keys file: add it there, or set \"apiKeyId\": \"\" if the endpoint needs no key"

-- | An API keys file, and what is wrong with it.
data ApiKeysFileError = ApiKeysFileError FilePath String
    deriving (Show)

instance Exception ApiKeysFileError where
    displayException (ApiKeysFileError file err) = "cannot read the API keys file " <> file <> ": " <> err

{- | Read an API keys file. A file that does not exist is 'NoApiKeysFile'; one
that does not parse throws 'ApiKeysFileError'.
-}
readOpenApiKeysFile :: FilePath -> IO LoadedApiKeys
readOpenApiKeysFile keysPath = do
    exists <- doesFileExist keysPath
    if exists
        then readOpenApiKeysFileStrict keysPath >>= either (throwIO . ApiKeysFileError keysPath) pure
        else pure NoApiKeysFile

{- | Like 'readOpenApiKeysFile', for a file that must exist, reporting one
that does not parse. An empty file holds no keys. The error does not quote
the JSON parser's, which can show a piece of the file, hence of a key.
-}
readOpenApiKeysFileStrict :: FilePath -> IO (Either String LoadedApiKeys)
readOpenApiKeysFileStrict keysPath = do
    content <- LByteString.readFile keysPath
    pure $ case Aeson.decode content of
        Just (ApiKeys keys) ->
            Right $ ApiKeysFile [(k.apiKeyId, OpenAI.ApiKey $ TextEncoding.encodeUtf8 (k.apiKeyValue)) | k <- keys]
        Nothing
            | LByteString.null content -> Right (ApiKeysFile [])
            | otherwise -> Left "not a valid API keys file, expected {\"keys\": [{\"id\": \"...\", \"value\": \"...\"}]}"
