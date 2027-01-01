{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module System.Agents.HttpClient where

import Control.Exception (bracket, throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.CaseInsensitive (CI)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Base (Symbol)
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Client as HttpClient
import Network.HTTP.Client.TLS as TlsHttpClient
import Network.HTTP.Types as HttpTypes
import Prod.Tracer (Tracer, runTracer)
import System.Timeout (timeout)

import System.Agents.HttpClient.Failure (HttpFailed (..), HttpFailedAt (..), hidingRequest, hostOf, sending)

-------------------------------------------------------------------------------
data Trace
    = RunRequest
        (HttpClient.Request)
        (HttpClient.Response LByteString.ByteString)

{- | The method, the address without its query, the status and the size: the
headers and the query hold keys, and a response holds its request.
-}
instance Show Trace where
    showsPrec d (RunRequest req rsp) =
        showParen (d > 10) $
            showString "RunRequest "
                . showString (Text.unpack (Text.decodeUtf8Lenient (HttpClient.method req)))
                . showString (if HttpClient.secure req then " https://" else " http://")
                . showString (Text.unpack (Text.decodeUtf8Lenient (HttpClient.host req)))
                . showString ":"
                . shows (HttpClient.port req)
                . showString (Text.unpack (Text.decodeUtf8Lenient (HttpClient.path req)))
                . showString " -> "
                . shows (HttpTypes.statusCode (HttpClient.responseStatus rsp))
                . showString " ("
                . shows (LByteString.length (HttpClient.responseBody rsp))
                . showString " bytes)"

-------------------------------------------------------------------------------
data ScoopError
    = SomeError String
    deriving (Show)

{- | HTTP client runtime for making requests.

The runtime provides:
* Simple GET/POST functions for basic use cases
* A 'runRequest' function for executing fully custom requests with headers

The 'runRequest' function is essential for OpenAPI toolbox execution where
custom headers need to be passed per-request.

A request that gets no answer throws
'System.Agents.HttpClient.Failure.HttpFailed', never http-client's exception,
whose text holds the request with its keys.
-}
data Runtime = Runtime
    { get :: Tracer IO Trace -> Text -> IO (Either ScoopError (HttpClient.Response LByteString.ByteString))
    , post :: Tracer IO Trace -> Text -> Maybe Aeson.Value -> IO (Either ScoopError (HttpClient.Response LByteString.ByteString))
    , runRequest :: Tracer IO Trace -> HttpClient.Request -> IO (Either ScoopError (HttpClient.Response LByteString.ByteString))
    {- ^ Execute a fully-built HTTP request.
    This allows custom headers, methods, and body to be specified.
    -}
    , postStream ::
        forall a.
        Tracer IO Trace ->
        Text ->
        Maybe Aeson.Value ->
        (HttpClient.BodyReader -> IO a) ->
        IO (Either ScoopError (HttpTypes.Status, Either LByteString.ByteString a))
    {- ^ POST, and read a successful response's body as it arrives with the
    given reader. Other responses are read whole ('Left'). The trace carries
    the response without its body.
    -}
    , waitSeconds :: Int
    {- ^ The time limit a request of this runtime is under, see
    'newRuntimeWithin'.
    -}
    }

data Token
    = NoToken
    | BasicToken Text
    | BearerToken Text

-- | How long a server may take to begin its answer, when nothing else is said: 10 minutes.
defaultWaitSeconds :: Int
defaultWaitSeconds = 600

{- | A runtime that waits 'defaultWaitSeconds' for the headers of an answer,
connecting included. What comes after them has no limit.
-}
newRuntime :: Token -> IO Runtime
newRuntime = newRuntimeWithin Nothing

{- | A runtime whose requests have to be answered within that many seconds.
'Nothing' is 'newRuntime'.

The limit is on each request, redirects included:

* 'get', 'post' and 'runRequest': the whole answer has to be there, counted
  from before the connection is made;
* 'postStream': the first piece of the body has to be there, counted
  likewise. After it, the limit is on each silence between two pieces, so an
  answer that keeps coming is never cut, however long it takes.

A request that is cut closes its connection.
-}
newRuntimeWithin :: Maybe Int -> Token -> IO Runtime
newRuntimeWithin limit token = httpsClientApiWithin limit token <$> TlsHttpClient.newTlsManagerWith defaultWaitSettings

{- | 'newRuntimeWithin' that follows no redirect while this says so, asked
before each request.
-}
newRuntimeStaying :: IO Bool -> Maybe Int -> Token -> IO Runtime
newRuntimeStaying stays limit token =
    httpsClientApiWithin limit token
        <$> TlsHttpClient.newTlsManagerWith defaultWaitSettings{HttpClient.managerModifyRequest = \req -> (\stay -> if stay then req{HttpClient.redirectCount = 0} else req) <$> stays}

defaultWaitSettings :: HttpClient.ManagerSettings
defaultWaitSettings =
    TlsHttpClient.tlsManagerSettings
        { HttpClient.managerResponseTimeout = HttpClient.responseTimeoutMicro (defaultWaitSeconds * 1_000_000)
        }

{- | Runtimes for tokens only known at each call, over one connection
manager, with a limit like 'newRuntimeWithin'. Redirects are not followed:
http-client would send the @Authorization@ header along to wherever one
points.
-}
newRuntimeForTokens :: Maybe Int -> IO (Token -> Runtime)
newRuntimeForTokens limit = do
    manager <- TlsHttpClient.newTlsManagerWith defaultWaitSettings{HttpClient.managerModifyRequest = \req -> pure req{HttpClient.redirectCount = 0}}
    pure (\token -> httpsClientApiWithin limit token manager)

-- | What the limit of 'withAnswer' counts.
data Pace
    = -- | The time until the answer is whole.
      WholeAnswer
    | -- | The time until its first piece, then each silence.
      EachSilence

{- | Send a request and read its answer under the limit of
'newRuntimeWithin'.

http-client's own limit ends where the headers are read, and it alone knows
whether the request was still connecting. So it is set too, and the limit
here, which also covers sending the request and redirects, comes just after
it for that part.
-}
withAnswer :: Maybe Int -> Pace -> HttpClient.Request -> Manager -> (HttpClient.Response HttpClient.BodyReader -> IO a) -> IO a
withAnswer Nothing _ req manager use = HttpClient.withResponse req manager use
withAnswer (Just seconds) pace req manager use = do
    start <- getMonotonicTimeNSec
    begun <- newIORef False
    let left = do
            now <- getMonotonicTimeNSec
            pure $ max 0 (limit - fromIntegral ((now - start) `div` 1000))
        readWithin body = do
            silence <- case pace of
                WholeAnswer -> pure False
                EachSilence -> readIORef begun
            piece <-
                if silence
                    then within limit (HttpFailed NoAnswerInTime (hostOf req <> " stopped in the middle of its answer")) (HttpClient.brRead body)
                    else left >>= \micros -> within micros (HttpFailed NoAnswerInTime (hostOf req <> " did not answer in time")) (HttpClient.brRead body)
            writeIORef begun True
            pure piece
        open =
            within (limit + 250_000) (HttpFailed NoAnswerInTime (hostOf req <> " did not answer in time")) $
                HttpClient.responseOpen req{HttpClient.responseTimeout = HttpClient.responseTimeoutMicro limit} manager
    bracket open HttpClient.responseClose $ \rsp -> use (readWithin (HttpClient.responseBody rsp) <$ rsp)
  where
    limit = seconds * 1_000_000
    within micros late act = timeout micros act >>= maybe (throwIO late) pure

httpsClientApi :: Token -> Manager -> Runtime
httpsClientApi = httpsClientApiWithin Nothing

httpsClientApiWithin :: Maybe Int -> Token -> Manager -> Runtime
httpsClientApiWithin limit token manager =
    Runtime getF postF runRequestF postStreamF (maybe defaultWaitSeconds id limit)
  where
    wholeAnswer req = withAnswer limit WholeAnswer req manager $ \rsp -> do
        chunks <- HttpClient.brConsume (HttpClient.responseBody rsp)
        pure (LByteString.fromChunks chunks <$ rsp)

    getF tracer u = hidingRequest $ do
        let modHeaders = addHeaders defaultHeaders . addBasicTokenAuth token
        req <- modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        rsp <- sending req $ wholeAnswer req
        runTracer tracer $ RunRequest req rsp
        pure $ Right rsp
    postF tracer u mbodyVal = hidingRequest $ do
        let modHeaders = (\r -> r{HttpClient.method = "POST"}) . addHeaders defaultHeaders . addBasicTokenAuth token
        let modbody = maybe id (\val -> \r -> r{HttpClient.requestBody = HttpClient.RequestBodyLBS (Aeson.encode val)}) mbodyVal
        req <- modbody . modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        rsp <- sending req $ wholeAnswer req
        runTracer tracer $ RunRequest req rsp
        pure $ Right rsp

    postStreamF :: Tracer IO Trace -> Text -> Maybe Aeson.Value -> (HttpClient.BodyReader -> IO a) -> IO (Either ScoopError (HttpTypes.Status, Either LByteString.ByteString a))
    postStreamF tracer u mbodyVal readBody = hidingRequest $ do
        let modHeaders = (\r -> r{HttpClient.method = "POST"}) . addHeaders defaultHeaders . addBasicTokenAuth token
        let modbody = maybe id (\val -> \r -> r{HttpClient.requestBody = HttpClient.RequestBodyLBS (Aeson.encode val)}) mbodyVal
        req <- modbody . modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        sending req $ withAnswer limit EachSilence req manager $ \rsp -> do
            runTracer tracer $ RunRequest req (LByteString.empty <$ rsp)
            let status = HttpClient.responseStatus rsp
            if HttpTypes.statusIsSuccessful status
                then (\a -> Right (status, Right a)) <$> readBody (HttpClient.responseBody rsp)
                else (\chunks -> Right (status, Left (LByteString.fromChunks chunks))) <$> HttpClient.brConsume (HttpClient.responseBody rsp)

    -- \| Execute a fully-built request, adding auth headers but preserving
    -- all other request properties (method, body, custom headers).
    runRequestF tracer customReq = hidingRequest $ do
        -- Add auth headers to the existing request headers
        let reqWithAuth = addBasicTokenAuthToReq token customReq
        rsp <- sending reqWithAuth $ wholeAnswer reqWithAuth
        runTracer tracer $ RunRequest reqWithAuth rsp
        pure $ Right rsp

    -- \| Add auth headers to a request, preserving existing headers
    addBasicTokenAuthToReq :: Token -> HttpClient.Request -> HttpClient.Request
    addBasicTokenAuthToReq NoToken req = req
    addBasicTokenAuthToReq (BasicToken tokval) req =
        req{HttpClient.requestHeaders = ("Authorization", Text.encodeUtf8 tokval) : HttpClient.requestHeaders req}
    addBasicTokenAuthToReq (BearerToken tokval) req =
        req{HttpClient.requestHeaders = ("Authorization", "Bearer " <> Text.encodeUtf8 tokval) : HttpClient.requestHeaders req}

    addBasicTokenAuth NoToken = id
    addBasicTokenAuth (BasicToken tokval) =
        addHeaders
            [ ("Authorization", Text.encodeUtf8 tokval)
            ]
    addBasicTokenAuth (BearerToken tokval) =
        addHeaders
            [ ("Authorization", "Bearer " <> Text.encodeUtf8 tokval)
            ]
    defaultHeaders =
        [ ("User-Agent", "haskell-http-client+agents-exe")
        , ("Content-Type", "application/json")
        ]
    addHeaders extra req =
        let currentHeaders = HttpClient.requestHeaders req
         in req{HttpClient.requestHeaders = currentHeaders <> extra}

type ScoopIO a = Runtime -> IO (Either ScoopError a)

runScoopIO :: Runtime -> ScoopIO a -> IO (Either ScoopError a)
runScoopIO api run = run api

-------------------------------------------------------------------------------
type Url (a :: Symbol) = Text

type RawResponse = HttpClient.Response LByteString.ByteString
data J a = J {raw :: RawResponse}
    deriving (Show)

decodeBody :: (Aeson.FromJSON a) => J a -> Maybe a
decodeBody j = Aeson.decode $ HttpClient.responseBody j.raw

readHeaderWith :: CI ByteString.ByteString -> (ByteString.ByteString -> Maybe o) -> J a -> Maybe o
readHeaderWith hdr f j = do
    val <- lookup hdr (HttpClient.responseHeaders j.raw)
    f val

responseHeaders :: HttpClient.Response body -> HttpTypes.ResponseHeaders
responseHeaders = HttpClient.responseHeaders
