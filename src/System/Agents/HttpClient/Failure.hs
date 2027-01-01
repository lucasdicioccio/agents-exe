{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

{- | HTTP requests that failed without an answer, in words that hold nothing of
the request but the host it was for.

The 'Show' instance of http-client's 'HttpException' prints the request: its
query string and its headers, of which it hides @Authorization@ alone. A key
sent in a header of another name (@X-API-Key@) or in the query is in there in
clear. Such a text goes to the model, into the stored session and into logs,
so no 'HttpException' may be shown: use 'hidingRequest' around the request, or
'describeException' on what was caught.
-}
module System.Agents.HttpClient.Failure (
    HttpFailed (..),
    HttpFailedAt (..),
    hidingRequest,
    sending,
    describeException,
    describeHttpException,
    failureCause,
    urlWithoutSecrets,
    hostOf,
) where

import Control.Exception (Exception (..), Handler (..), IOException, SomeException, catches, handle, throwIO)
import qualified Data.ByteString.Char8 as Char8
import Data.CaseInsensitive (original)
import Data.Char (toLower)
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.IO.Exception (ioe_description, ioe_type)
import Network.Connection (HostCannotConnect (..), HostNotResolved (..))
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Request, host, port, requestHeaders, responseStatus, secure)
import Network.HTTP.Client.Internal (toHttpException, unHttpExceptionContentWrapper)
import Network.HTTP.Types (statusCode)
import Network.TLS (TLSError (..), TLSException (..))

{- | An HTTP request got no answer. The text is a sentence for the model and
for people, see 'describeHttpException'.
-}
data HttpFailed = HttpFailed HttpFailedAt Text
    deriving (Eq)

-- | How far a request that failed had come.
data HttpFailedAt
    = -- | The server was not reached within the time limit for it.
      NotReachedInTime
    | -- | The server was not reached, for another reason.
      NotReached
    | -- | The server was reached, and its answer was not there in time.
      NoAnswerInTime
    | -- | Anything else.
      FailedOtherwise
    deriving (Show, Eq)

instance Show HttpFailed where
    show (HttpFailed _ text) = Text.unpack text

instance Exception HttpFailed where
    displayException = show

-- | Run an action that makes an HTTP request, with 'HttpFailed' in place of an 'HttpException'.
hidingRequest :: IO a -> IO a
hidingRequest act =
    act
        `catches` [ Handler (\e -> throwIO (HttpFailed (failedAt e) (describeHttpException e)))
                  , Handler (throwIO . HttpFailed FailedOtherwise . describeContent . unHttpExceptionContentWrapper)
                  ]

{- | http-client throws some failures (a header with a line break) without the
request. This adds it, for their description to name the host.
-}
sending :: Request -> IO a -> IO a
sending req = handle (throwIO . toHttpException req)

-- | The text of an exception, for a caught one that may be an 'HttpException'.
describeException :: SomeException -> Text
describeException e
    | Just http <- fromException e = describeHttpException http
    | Just content <- unHttpExceptionContentWrapper <$> fromException e = describeContent content
    | otherwise = Text.pack (displayException e)

-- | A failure of a request that is not known.
describeContent :: HttpExceptionContent -> Text
describeContent content = "the request failed: " <> contentCause Nothing content

-- | Which host the request was for and what went wrong, in a sentence.
describeHttpException :: HttpException -> Text
describeHttpException e = case e of
    InvalidUrlException _ _ -> "the request was not sent: " <> failureCause e
    HttpExceptionRequest req content -> case content of
        ResponseTimeout -> hostOf req <> " did not answer in time"
        InvalidRequestHeader _ -> "the request to " <> hostOf req <> " was not sent: " <> failureCause e
        _
            | failedAt e `elem` [NotReached, NotReachedInTime] -> "could not reach " <> hostOf req <> ": " <> failureCause e
            | otherwise -> "the request to " <> hostOf req <> " failed: " <> failureCause e

-- | How far the request had come.
failedAt :: HttpException -> HttpFailedAt
failedAt = \case
    InvalidUrlException _ _ -> FailedOtherwise
    HttpExceptionRequest _ content -> case content of
        ResponseTimeout -> NoAnswerInTime
        ConnectionTimeout -> NotReachedInTime
        ConnectionFailure inner | not (isTls inner) -> NotReached
        InvalidDestinationHost _ -> NotReached
        ProxyConnectException{} -> NotReached
        InternalException inner | isConnect inner -> NotReached
        _ -> FailedOtherwise
  where
    isTls inner = isJust (fromException @TLSException inner)
    isConnect inner = isJust (fromException @HostNotResolved inner) || isJust (fromException @HostCannotConnect inner)

{- | What went wrong, without the host. Every constructor is spelled out: some
hold a header, a URL or a proxy's address with its password.
-}
failureCause :: HttpException -> Text
failureCause = \case
    -- The URL may hold a key, the reason does not quote it.
    InvalidUrlException _ reason -> "its URL is not valid (" <> Text.pack reason <> ")"
    HttpExceptionRequest req content -> contentCause (Just req) content

contentCause :: Maybe Request -> HttpExceptionContent -> Text
contentCause mReq = \case
    ConnectionFailure inner -> innerCause inner
    ConnectionTimeout -> "the connection timed out"
    ResponseTimeout -> "no answer in time"
    InternalException inner -> innerCause inner
    NoResponseDataReceived -> "the connection was closed without an answer"
    ConnectionClosed -> "the connection was closed"
    IncompleteHeaders -> "the connection was closed in the middle of the answer"
    ResponseBodyTooShort _ _ -> "the connection was closed in the middle of the answer"
    StatusCodeException rsp _ -> "HTTP status " <> tshow (statusCode (responseStatus rsp))
    TooManyRedirects _ -> "too many redirects"
    OverlongHeaders -> "the headers of the answer are too long"
    TooManyHeaderFields -> "the answer has too many headers"
    InvalidStatusLine _ -> "the answer is not HTTP"
    InvalidHeader _ -> "the answer has a header that is not valid"
    InvalidChunkHeaders -> "the answer has a chunk that is not valid"
    HttpZlibException _ -> "the answer could not be decompressed"
    InvalidRequestHeader _ -> "the value of " <> maybe "a header" brokenHeaders mReq <> " has a line break in it"
    ProxyConnectException _ _ status -> "the proxy answered with HTTP status " <> tshow (statusCode status)
    InvalidProxyEnvironmentVariable name _ -> "the environment variable " <> name <> " is not a valid proxy address"
    InvalidProxySettings _ -> "the proxy settings are not valid"
    TlsNotSupported -> "TLS is not available"
    WrongRequestBodyStreamSize _ _ -> "the body does not have the announced size"
    InvalidDestinationHost _ -> "the name of the host is not valid"

-- | The names of the headers that cannot be sent (a key read from a file with its last newline, say).
brokenHeaders :: Request -> Text
brokenHeaders req = case [name | (name, value) <- requestHeaders req, Char8.any (`elem` ("\r\n" :: String)) value] of
    [] -> "a header"
    names -> "the header " <> Text.intercalate ", " (map (Text.decodeUtf8Lenient . original) names)

-- | An exception of the layers below http-client. Of an unknown one only that it happened.
innerCause :: SomeException -> Text
innerCause inner
    | Just e <- fromException inner = ioCause e
    | Just (HostNotResolved _) <- fromException inner = "the name of the host is not known"
    | Just (HostCannotConnect _ errors) <- fromException inner =
        if null errors then "no connection" else Text.intercalate ", " (nub (map ioCause errors))
    | Just e <- fromException inner = "TLS: " <> tlsCause e
    | Just e <- fromException inner = failureCause e
    | Just (HttpFailed _ text) <- fromException inner = text
    | otherwise = "an error in the connection"

-- | The system's words for it ("connection refused"), without the call and the socket.
ioCause :: IOException -> Text
ioCause e = case ioe_description e of
    "" -> tshow (ioe_type e)
    (c : cs) -> Text.pack (toLower c : cs)

tlsCause :: TLSException -> Text
tlsCause = \case
    Terminated _ reason _ -> Text.pack reason
    HandshakeFailed e -> tlsErrorCause e
    PostHandshake e -> tlsErrorCause e
    Uncontextualized e -> tlsErrorCause e
    ConnectionNotEstablished -> "no connection"
    MissingHandshake -> "no handshake"

tlsErrorCause :: TLSError -> Text
tlsErrorCause = \case
    Error_Protocol reason _ -> Text.pack reason
    Error_Protocol_Warning reason _ -> Text.pack reason
    Error_Certificate reason -> Text.pack reason
    Error_EOF -> "the connection was closed"
    e -> tshow e

-- | The host, with its port unless it is the usual one.
hostOf :: Request -> Text
hostOf req
    | port req == (if secure req then 443 else 80) = name
    | otherwise = name <> ":" <> tshow (port req)
  where
    name = Text.decodeUtf8Lenient (host req)

{- | A URL as it may be shown: without its query, its fragment and the user and
password before its host.
-}
urlWithoutSecrets :: Text -> Text
urlWithoutSecrets url = case Text.breakOn "://" bare of
    (_, "") -> bare
    (scheme, rest) ->
        let (authority, path) = Text.breakOn "/" (Text.drop 3 rest)
         in scheme <> "://" <> Text.takeWhileEnd (/= '@') authority <> path
  where
    bare = Text.takeWhile (`notElem` ("?#" :: String)) url

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
