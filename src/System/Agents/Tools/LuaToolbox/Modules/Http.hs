{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- | HTTP client module for LuaToolbox with host filtering.

This module provides HTTP request capabilities restricted by an 'HttpConfig'.
Key security features:

* Proper URI parsing for host extraction
* Two modes ('HttpMode'): an allowlist (the default; empty allowedHosts means
  NO network access) or a denylist (every host except deniedHosts)
* deniedHosts apply in both modes and win over allowedHosts; an IP-literal
  entry also refuses any host that resolves to that address
* Redirects are followed by hand and every hop is checked again
* Standard HTTP methods: GET, POST, and generic request
-}
module System.Agents.Tools.LuaToolbox.Modules.Http (
    HttpConfig (..),
    HttpMode,
    LuaHttpMode (..),
    HttpTrace (..),
    RequestOptions (..),
    registerHttpModule,
    extractHost,
    validateHost,
    checkUrl,
    maxRedirects,
    parseOptions,
) where

import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.CaseInsensitive (foldedCase, mk)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

-- import Foreign.C.Types (CInt (..))
import qualified HsLua as Lua
import Network.HTTP.Client (
    Manager,
    Request (..),
    RequestBody (RequestBodyBS, RequestBodyLBS),
    Response (..),
    getUri,
    httpLbs,
    parseRequest,
 )
import Network.HTTP.Client.Internal (getRedirectedRequest)
import qualified Network.HTTP.Client.TLS as HTTPS
import Network.HTTP.Types (statusCode)
import qualified Network.Socket as NS
import Network.URI (URI (..), parseURI, uriAuthority, uriRegName)
import Prod.Tracer (Tracer (..), runTracer)
import System.Agents.Base (LuaHttpMode (..))
import System.Agents.HttpClient.Failure (describeException)
import System.Agents.Tools.LuaToolbox.Stop (Stop, bounded)
import System.Agents.Tools.LuaToolbox.Utils (argBytes, argText, decodeLenient, pushModuleFunction)

stackIdxToInt :: Lua.StackIndex -> Int
stackIdxToInt (Lua.StackIndex n) = fromIntegral n

getStackInt :: Lua.StackIndex -> Int
getStackInt = stackIdxToInt

{- | Trace events for HTTP operations.

These events allow tracking of all HTTP requests for debugging,
auditing, and monitoring purposes.
-}
data HttpTrace
    = -- | HTTP GET request
      HttpGetTrace !Text !Int !(Maybe Text) !(Maybe Int)
    | -- | HTTP POST request
      HttpPostTrace !Text !Int !(Maybe Text) !(Maybe Int)
    | -- | HTTP generic request
      HttpRequestTrace !Text !Text !Int !(Maybe Text) !(Maybe Int)
    deriving (Show, Eq)

-- | How hosts are filtered (the toolbox's @HttpMode@).
type HttpMode = LuaHttpMode

{- | HTTP module configuration.

Security defaults:
* In allowlist mode, empty allowedHosts means NO network access
* deniedHosts win over allowedHosts, in both modes

Example:
@
HttpConfig
    { httpMode = LuaHttpAllowlist
    , httpAllowedHosts = ["localhost", "127.0.0.1", "api.example.com"]
    , httpDeniedHosts = []
    }
@
-}
data HttpConfig = HttpConfig
    { httpMode :: HttpMode
    -- ^ 'LuaHttpAllowlist': only allowedHosts; 'LuaHttpDenylist': all but deniedHosts.
    , httpAllowedHosts :: [Text]
    -- ^ Whitelist of allowed hosts (allowlist mode). If empty, NO hosts are allowed.
    , httpDeniedHosts :: [Text]
    -- ^ Hosts never reached, in either mode.
    }
    deriving (Show, Eq)

-- | How many redirects a request follows (each hop is re-checked).
maxRedirects :: Int
maxRedirects = 10

-- | Register the http module.
registerHttpModule :: Tracer IO HttpTrace -> Stop -> Lua.State -> HttpConfig -> IO ()
registerHttpModule tracer stop lstate config = do
    manager <- HTTPS.newTlsManager
    Lua.runWith lstate $ do
        Lua.newtable

        Lua.pushName "get"
        pushModuleFunction (luaGet tracer stop config manager)
        Lua.settable (Lua.nthTop 3)

        Lua.pushName "post"
        pushModuleFunction (luaPost tracer stop config manager)
        Lua.settable (Lua.nthTop 3)

        Lua.pushName "request"
        pushModuleFunction (luaRequest tracer stop config manager)
        Lua.settable (Lua.nthTop 3)

        Lua.setglobal (Lua.Name "http")

{- | Extract host from URL using proper URI parsing.

This function properly parses the URL and extracts the host component,
handling various URL formats correctly.

Returns Left with error message if URL is invalid or has no host.
-}
extractHost :: Text -> Either Text Text
extractHost url =
    case parseURI (Text.unpack url) of
        Nothing -> Left "Invalid URL"
        Just uri -> case uriAuthority uri of
            Nothing -> Left "No host in URL"
            Just auth ->
                let hostVal = Text.pack $ uriRegName auth
                 in if Text.null hostVal
                        then Left "No host in URL"
                        else Right hostVal

{- | Validate a host name against the config, by name only.

In allowlist mode an empty whitelist means no hosts are allowed (secure
default). Denied hosts win in both modes. Hosts are compared ignoring case
and a trailing dot. Returns Left with an error message if the host is refused.

This does not resolve the host: 'checkUrl' also refuses hosts that resolve to
an IP-literal entry of deniedHosts.
-}
validateHost :: HttpConfig -> Text -> Either Text ()
validateHost config hostVal
    | normHost hostVal `elem` map normHost (httpDeniedHosts config) =
        Left $ "Host is in denied list: " <> hostVal
    | otherwise = case httpMode config of
        LuaHttpDenylist -> Right ()
        LuaHttpAllowlist
            | null (httpAllowedHosts config) -> Left "No hosts allowed (empty whitelist)"
            | normHost hostVal `elem` map normHost (httpAllowedHosts config) -> Right ()
            | otherwise -> Left $ "Host not in allowed list: " <> hostVal

-- | Lowercase, and drop IPv6 brackets and one trailing dot.
normHost :: Text -> Text
normHost h0 =
    let h1 = Text.toLower (Text.strip h0)
        h2 = fromMaybe h1 (Text.stripPrefix "[" h1 >>= Text.stripSuffix "]")
     in fromMaybe h2 (Text.stripSuffix "." h2)

{- | Check a URL before a request (or a redirect hop) is made.

Returns @Left (status, message)@ when the URL is refused: 400 for a URL with
no usable host, 403 for a host the config refuses.
-}
checkUrl :: HttpConfig -> Text -> IO (Either (Int, Text) ())
checkUrl config url =
    case extractHost url of
        Left err -> pure (Left (400, err))
        Right hostVal -> case validateHost config hostVal of
            Left err -> pure (Left (403, err))
            Right () -> checkResolved config hostVal

{- | Refuse a host that resolves to an IP-literal entry of deniedHosts.

Only resolves when deniedHosts has IP literals. Fails closed: a host that
cannot be resolved is refused, since it could not be checked.
-}
checkResolved :: HttpConfig -> Text -> IO (Either (Int, Text) ())
checkResolved config hostVal = do
    deniedAddrs <- concat <$> mapM numericAddrs (httpDeniedHosts config)
    if null deniedAddrs
        then pure (Right ())
        else do
            r <- try (NS.getAddrInfo (Just NS.defaultHints) (Just (Text.unpack (normHost hostVal))) Nothing)
            case r of
                Left (_ :: SomeException) ->
                    pure (Left (403, "Could not resolve host to check it against the denied list: " <> hostVal))
                Right infos ->
                    let addrs = mapMaybe (addrKey . NS.addrAddress) infos
                     in if any (`elem` deniedAddrs) addrs
                            then pure (Left (403, "Host resolves to a denied address: " <> hostVal))
                            else pure (Right ())

-- | The addresses of a deniedHosts entry if it is an IP literal, else [].
numericAddrs :: Text -> IO [AddrKey]
numericAddrs entry = do
    let hints = NS.defaultHints{NS.addrFlags = [NS.AI_NUMERICHOST]}
    r <- try (NS.getAddrInfo (Just hints) (Just (Text.unpack (normHost entry))) Nothing)
    pure $ case r of
        Left (_ :: SomeException) -> []
        Right infos -> mapMaybe (addrKey . NS.addrAddress) infos

-- | An address without port, with IPv4-mapped IPv6 folded into IPv4.
data AddrKey = AddrV4 (Int, Int, Int, Int) | AddrV6 NS.HostAddress6
    deriving (Eq, Show)

addrKey :: NS.SockAddr -> Maybe AddrKey
addrKey (NS.SockAddrInet _ h) =
    let (a, b, c, d) = NS.hostAddressToTuple h
     in Just (AddrV4 (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))
addrKey (NS.SockAddrInet6 _ _ h _) =
    case NS.hostAddress6ToTuple h of
        (0, 0, 0, 0, 0, 0xffff, hi, lo) ->
            Just (AddrV4 (fromIntegral (hi `shiftR` 8), fromIntegral (hi .&. 0xff), fromIntegral (lo `shiftR` 8), fromIntegral (lo .&. 0xff)))
        _ -> Just (AddrV6 h)
addrKey _ = Nothing

-- | HTTP GET request with host validation.
luaGet :: Tracer IO HttpTrace -> Stop -> HttpConfig -> Manager -> Lua.LuaE Lua.Exception Lua.NumResults
luaGet tracer stop config manager = do
    top <- Lua.gettop
    let nargs = getStackInt top
    if nargs < 1
        then do
            Lua.pop (getStackInt top)
            Lua.pushnil
            Lua.pushstring "Usage: http.get(url, [options])"
            liftIO $ runTracer tracer (HttpGetTrace "" 400 (Just "Usage: http.get(url, [options])") Nothing)
            pure 2
        else do
            url <- argText (Lua.nthBottom 1)
            parsed <-
                if nargs >= 2
                    then parseOptions getUsage [] (Lua.nthBottom 2)
                    else pure (Right defaultOptions)
            Lua.pop (getStackInt top)

            -- Validate host
            checked <- either (pure . Left . (400,)) (\opts -> (opts <$) <$> liftIO (bounded stop (checkUrl config url))) parsed
            case checked of
                Left (code, err) -> do
                    liftIO $ runTracer tracer (HttpGetTrace url code (Just err) Nothing)
                    Lua.pushnil
                    Lua.pushstring (Text.encodeUtf8 err)
                    pure 2
                Right opts ->
                    performRequest tracer stop config manager "GET" url opts (RequestBodyLBS LBS.empty)

-- | HTTP POST request with host validation: @http.post(url, body, [options])@.
luaPost :: Tracer IO HttpTrace -> Stop -> HttpConfig -> Manager -> Lua.LuaE Lua.Exception Lua.NumResults
luaPost tracer stop config manager = do
    top <- Lua.gettop
    let nargs = getStackInt top
    if nargs < 2
        then do
            Lua.pop (getStackInt top)
            Lua.pushnil
            Lua.pushstring "Usage: http.post(url, body, [options])"
            liftIO $ runTracer tracer (HttpPostTrace "" 400 (Just "Usage: http.post(url, body, [options])") Nothing)
            pure 2
        else do
            url <- argText (Lua.nthBottom 1)
            bodyBs <- argBytes (Lua.nthBottom 2)
            parsed <-
                refuseTableBody postUsage (Lua.nthBottom 2) >>= \case
                    Just err -> pure (Left err)
                    Nothing
                        | nargs >= 3 -> parseOptions postUsage [] (Lua.nthBottom 3)
                        | otherwise -> pure (Right defaultOptions)
            Lua.pop (getStackInt top)

            -- Validate host
            checked <- either (pure . Left . (400,)) (\opts -> (opts <$) <$> liftIO (bounded stop (checkUrl config url))) parsed
            case checked of
                Left (code, err) -> do
                    liftIO $ runTracer tracer (HttpPostTrace url code (Just err) Nothing)
                    Lua.pushnil
                    Lua.pushstring (Text.encodeUtf8 err)
                    pure 2
                Right opts ->
                    performRequest tracer stop config manager "POST" url opts (RequestBodyBS bodyBs)

-- | Generic HTTP request with host validation.
luaRequest :: Tracer IO HttpTrace -> Stop -> HttpConfig -> Manager -> Lua.LuaE Lua.Exception Lua.NumResults
luaRequest tracer stop config manager = do
    top <- Lua.gettop
    isTable <- (== Lua.TypeTable) <$> Lua.ltype (Lua.nthBottom 1)
    if not isTable
        then do
            Lua.pop (getStackInt top)
            Lua.pushnil
            Lua.pushstring "Usage: http.request({method = 'GET', url = '...', headers = {...}, body = '...'})"
            liftIO $ runTracer tracer (HttpRequestTrace "" "" 400 (Just "Usage: http.request({method = 'GET', url = '...', headers = {...}, body = '...'})") Nothing)
            pure 2
        else do
            let optsIdx = Lua.nthBottom 1
                stringField name = do
                    Lua.pushstring name
                    _ <- Lua.gettable optsIdx
                    ltype <- Lua.ltype (Lua.nthTop 1)
                    val <-
                        if ltype == Lua.TypeString
                            then Just <$> argBytes (Lua.nthTop 1)
                            else pure Nothing
                    Lua.pop 1
                    pure val

            reqMethod <- maybe "GET" decodeLenient <$> stringField "method"
            url <- maybe "" decodeLenient <$> stringField "url"
            mBodyBs <- stringField "body"

            Lua.pushstring "body"
            _ <- Lua.gettable optsIdx
            tableBody <- refuseTableBody requestUsage (Lua.nthTop 1)
            Lua.pop 1
            parsed <- maybe (parseOptions requestUsage ["method", "url", "body"] optsIdx) (pure . Left) tableBody

            Lua.pop (getStackInt top)

            -- Validate host
            checked <- either (pure . Left . (400,)) (\opts -> (opts <$) <$> liftIO (bounded stop (checkUrl config url))) parsed
            case checked of
                Left (code, err) -> do
                    liftIO $ runTracer tracer (HttpRequestTrace reqMethod url code (Just err) Nothing)
                    Lua.pushnil
                    Lua.pushstring (Text.encodeUtf8 err)
                    pure 2
                Right opts -> do
                    let reqBody = case mBodyBs of
                            Just bs -> RequestBodyBS bs
                            Nothing -> RequestBodyLBS LBS.empty
                    performRequest tracer stop config manager (Text.unpack reqMethod) url opts reqBody

-- | Request options.
data RequestOptions = RequestOptions
    { optHeaders :: [(ByteString, ByteString)]
    }
    deriving (Show, Eq)

defaultOptions :: RequestOptions
defaultOptions = RequestOptions []

-- | How to call each function, as the errors show it.
getUsage, postUsage, requestUsage :: Text
getUsage = "http.get(url, {headers = {['Accept'] = 'application/json'}})"
postUsage = "http.post(url, body, {headers = {['Content-Type'] = 'application/json'}})"
requestUsage = "http.request({method = 'POST', url = url, body = body, headers = {['Content-Type'] = 'application/json'}})"

{- | Read the options table at an index: its @headers@.

Anything else in it would be ignored, and what a script writes there matters
to it: headers placed next to @headers@ instead of inside, say. So an option
that is neither @headers@ nor one of the given names is refused, with a
message that shows the right call, before anything is sent. @nil@ is no
options.

Leaves the stack as it was.
-}
parseOptions :: Text -> [Text] -> Lua.StackIndex -> Lua.LuaE Lua.Exception (Either Text RequestOptions)
parseOptions usage otherNames idx = do
    absIdx <- Lua.absindex idx
    Lua.ltype absIdx >>= \case
        Lua.TypeNil -> pure (Right defaultOptions)
        Lua.TypeTable -> do
            names <- map (decodeLenient . fst) <$> tablePairs absIdx
            case filter (`notElem` ("headers" : otherNames)) names of
                (name : _) -> refuse ("unknown option '" <> name <> "', the options are: " <> Text.intercalate ", " (otherNames <> ["headers"]) <> ". Headers go inside headers")
                [] -> do
                    Lua.pushstring "headers"
                    _ <- Lua.gettable absIdx
                    headersType <- Lua.ltype (Lua.nthTop 1)
                    headers <- case headersType of
                        Lua.TypeNil -> pure (Right defaultOptions)
                        Lua.TypeTable -> do
                            listed <- (/= Lua.TypeNil) <$> Lua.rawgeti (Lua.nthTop 1) 1
                            Lua.pop 1
                            if listed
                                then refuse "headers is a list, it must have the header names as keys"
                                else Right . RequestOptions <$> tablePairs (Lua.nthTop 1)
                        _ -> refuse "headers must be a table"
                    Lua.pop 1
                    pure headers
        _ -> refuse "the options must be a table"
  where
    refuse why = pure (Left (refusal usage why))

-- | Refuse a table as the body: it has no text to send.
refuseTableBody :: Text -> Lua.StackIndex -> Lua.LuaE Lua.Exception (Maybe Text)
refuseTableBody usage idx = do
    ltype <- Lua.ltype idx
    pure $
        if ltype == Lua.TypeTable
            then Just (refusal usage "the body must be a string, not a table: use json.encode(body)")
            else Nothing

refusal :: Text -> Text -> Text
refusal usage why = "Nothing was sent: " <> why <> ". Usage: " <> usage

-- | The keys and values of the table at an index, leaving the stack as it was.
tablePairs :: Lua.StackIndex -> Lua.LuaE Lua.Exception [(ByteString, ByteString)]
tablePairs idx = do
    tableIdx <- Lua.absindex idx
    let go acc = do
            hasNext <- Lua.next tableIdx
            if not hasNext
                then pure acc
                else do
                    pair <- (,) <$> argBytes (Lua.nthTop 2) <*> argBytes (Lua.nthTop 1)
                    Lua.pop 1 -- the value; the key is for the next step
                    go (pair : acc)
    Lua.pushnil
    go []

{- | Perform HTTP request.

Redirects are not left to http-client: each 3xx with a Location is turned
into the next request ('getRedirectedRequest', so methods and headers change
as http-client would change them), and that hop's URL goes through
'checkUrl' before it is sent. A refused hop ends the call with an error.
-}
performRequest :: Tracer IO HttpTrace -> Stop -> HttpConfig -> Manager -> String -> Text -> RequestOptions -> RequestBody -> Lua.LuaE Lua.Exception Lua.NumResults
performRequest tracer stop config manager reqMethod url opts reqBody = do
    result <- liftIO $ bounded stop $ try $ do
        initReq <- parseRequest (Text.unpack url)
        let req =
                initReq
                    { method = Text.encodeUtf8 $ Text.pack reqMethod
                    , requestBody = reqBody
                    , requestHeaders = map (\(k, v) -> (mk k, v)) (optHeaders opts)
                    , redirectCount = 0
                    }
        followRedirects config manager maxRedirects req

    case result of
        Left (e :: SomeException) -> do
            let errMsg = describeException e
            liftIO $ traceOutcome 0 (Just errMsg) Nothing
            Lua.pushnil
            Lua.pushstring (Text.encodeUtf8 errMsg)
            pure 2
        Right (Left (code, errMsg)) -> do
            liftIO $ traceOutcome code (Just errMsg) Nothing
            Lua.pushnil
            Lua.pushstring (Text.encodeUtf8 errMsg)
            pure 2
        Right (Right response) -> do
            let status = statusCode $ responseStatus response
            let bodySize = Just $ fromIntegral $ LBS.length $ responseBody response
            liftIO $ traceOutcome status Nothing bodySize
            pushResponse response
            pure 1
  where
    traceOutcome code mErr mSize = case reqMethod of
        "GET" -> runTracer tracer (HttpGetTrace url code mErr mSize)
        "POST" -> runTracer tracer (HttpPostTrace url code mErr mSize)
        _ -> runTracer tracer (HttpRequestTrace (Text.pack reqMethod) url code mErr mSize)

{- | Send a request with redirects disabled, and follow 3xx responses by hand,
checking each hop's URL first. @Left (status, message)@ when a hop is refused
or there are too many redirects.
-}
followRedirects :: HttpConfig -> Manager -> Int -> Request -> IO (Either (Int, Text) (Response LBS.ByteString))
followRedirects config manager hopsLeft req = do
    response <- httpLbs req manager
    let code = statusCode (responseStatus response)
    case getRedirectedRequest req req (responseHeaders response) (responseCookieJar response) code of
        Nothing -> pure (Right response)
        Just next
            | hopsLeft <= 0 -> pure (Left (400, "Too many redirects (more than " <> Text.pack (show maxRedirects) <> ")"))
            | otherwise -> do
                let nextUrl = Text.pack (show (getUri next))
                checked <- checkUrl config nextUrl
                case checked of
                    Left (c, err) -> pure (Left (c, "Redirect to " <> nextUrl <> " refused: " <> err))
                    Right () -> followRedirects config manager (hopsLeft - 1) next{redirectCount = 0}

-- | Push response as Lua table.
pushResponse :: Response LBS.ByteString -> Lua.LuaE Lua.Exception ()
pushResponse response = do
    Lua.newtable

    Lua.pushstring "status"
    Lua.pushinteger (fromIntegral $ statusCode $ responseStatus response)
    Lua.settable (Lua.nthTop 3)

    Lua.pushstring "headers"
    Lua.newtable
    mapM_
        ( \(name, val) -> do
            Lua.pushstring (foldedCase name)
            Lua.pushstring val
            Lua.settable (Lua.nthTop 3)
        )
        (responseHeaders response)
    Lua.settable (Lua.nthTop 3)

    Lua.pushstring "body"
    Lua.pushstring (LBS.toStrict $ responseBody response)
    Lua.settable (Lua.nthTop 3)
