{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module System.Agents.HttpClient where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.CaseInsensitive (CI)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Base (Symbol)
import Network.HTTP.Client as HttpClient
import Network.HTTP.Client.TLS as TlsHttpClient
import Network.HTTP.Types as HttpTypes
import Prod.Tracer (Tracer, runTracer)

import System.Agents.HttpClient.Failure (hidingRequest, sending)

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
    }

data Token
    = NoToken
    | BasicToken Text
    | BearerToken Text

newRuntime :: Token -> IO Runtime
newRuntime token =
    httpsClientApi token <$> manager
  where
    manager :: IO HttpClient.Manager
    manager = do
        let setts =
                TlsHttpClient.tlsManagerSettings
                    { HttpClient.managerResponseTimeout =
                        HttpClient.responseTimeoutMicro 600_000_000
                    }
        TlsHttpClient.newTlsManagerWith setts

{- | Runtimes for tokens only known at each call, over one connection
manager. Redirects are not followed: http-client would send the
@Authorization@ header along to wherever one points.
-}
newRuntimeForTokens :: IO (Token -> Runtime)
newRuntimeForTokens = do
    let setts =
            TlsHttpClient.tlsManagerSettings
                { HttpClient.managerResponseTimeout = HttpClient.responseTimeoutMicro 600_000_000
                , HttpClient.managerModifyRequest = \req -> pure req{HttpClient.redirectCount = 0}
                }
    manager <- TlsHttpClient.newTlsManagerWith setts
    pure (`httpsClientApi` manager)

httpsClientApi :: Token -> Manager -> Runtime
httpsClientApi token manager =
    Runtime getF postF runRequestF postStreamF
  where
    getF tracer u = hidingRequest $ do
        let modHeaders = addHeaders defaultHeaders . addBasicTokenAuth token
        req <- modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        rsp <- sending req $ HttpClient.httpLbs req manager
        runTracer tracer $ RunRequest req rsp
        pure $ Right rsp
    postF tracer u mbodyVal = hidingRequest $ do
        let modHeaders = (\r -> r{HttpClient.method = "POST"}) . addHeaders defaultHeaders . addBasicTokenAuth token
        let modbody = maybe id (\val -> \r -> r{HttpClient.requestBody = HttpClient.RequestBodyLBS (Aeson.encode val)}) mbodyVal
        req <- modbody . modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        rsp <- sending req $ HttpClient.httpLbs req manager
        runTracer tracer $ RunRequest req rsp
        pure $ Right rsp

    postStreamF :: Tracer IO Trace -> Text -> Maybe Aeson.Value -> (HttpClient.BodyReader -> IO a) -> IO (Either ScoopError (HttpTypes.Status, Either LByteString.ByteString a))
    postStreamF tracer u mbodyVal readBody = hidingRequest $ do
        let modHeaders = (\r -> r{HttpClient.method = "POST"}) . addHeaders defaultHeaders . addBasicTokenAuth token
        let modbody = maybe id (\val -> \r -> r{HttpClient.requestBody = HttpClient.RequestBodyLBS (Aeson.encode val)}) mbodyVal
        req <- modbody . modHeaders <$> HttpClient.parseRequest (Text.unpack u)
        sending req $ HttpClient.withResponse req manager $ \rsp -> do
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
        rsp <- sending reqWithAuth $ HttpClient.httpLbs reqWithAuth manager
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
