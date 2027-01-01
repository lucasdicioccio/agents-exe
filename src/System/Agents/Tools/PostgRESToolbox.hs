{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | PostgREST Toolbox runtime for executing database API tools.

This module provides a runtime that:
* Fetches PostgREST OpenAPI specifications from URLs
* Converts table endpoints to executable tools (GET, HEAD, POST, PUT, PATCH, DELETE, OPTIONS)
* Handles HTTP execution with PostgREST-specific query parameter building
* Integrates with the LLM tool registration system
* Supports flexible secret management via the 'Secrets' configuration
* Supports progressive disclosure via the 'configActivation' field

The toolbox follows patterns similar to OpenAPIToolbox, McpToolbox,
and BashToolbox for consistent integration with the agents system.

Key features:
* Structured query parameters (filters/subset/ranking) for read operations
* Request body support for write operations (POST/PUT/PATCH)
* Configurable HTTP method exposure (read-only by default for safety)
* Column-based row filtering
* Automatic pagination and ordering support
* JWT Bearer token authentication via secrets
* Progressive disclosure via activation configuration

Secret Management:
The toolbox supports flexible secret configuration via the 'secrets' field.
Secrets can be sourced from environment variables, files, commands, or API
key files, and can be serialized as custom headers or query string parameters.

Activation:
The 'configActivation' field controls progressive disclosure for all tools
from this toolbox. If not specified, defaults to always activated.

Example usage:

@
import System.Agents
import qualified System.Agents.Tools.PostgRESToolbox as PostgREST
import System.Agents.Tools.Secrets

main :: IO ()
main = do
    let config = PostgREST.Config
            { configUrl = "http://localhost:3000/"
            , configBaseUrl = "http://localhost:3000"
            , configHeaders = Map.empty
            , configToken = Nothing  -- Legacy token, prefer secrets
            , configAllowedMethods = [GET, POST, PATCH]  -- Enable read and write
            , configFilter = Just (PathPrefix "/public")  -- Only public schema tables
            , configSecrets =
                [ Secret
                    { secretSource = FileSystem "/run/secrets/jwt_token"
                    , secretDecoder = Clear True
                    , secretSerializer = Header "Authorization" (Just "Bearer {{secret}}")
                    }
                , Secret
                    { secretSource = EnvVar "POSTGREST_ROLE"
                    , secretDecoder = Clear False
                    , secretSerializer = Header "X-Client-Info" Nothing
                    }
                ]
            , configActivation = Nothing  -- Use default activation
            }
    result <- PostgREST.initializeToolbox apiKeysFile tracer config
    case result of
        Right toolbox -> do
            -- Register tools with LLM
            regResult <- registerPostgRESTools toolbox
            case regResult of
                Right registrations -> useWithAgent registrations
                Left err -> handleError err
        Left err -> handleError err
@
-}
module System.Agents.Tools.PostgRESToolbox (
    -- * Core types
    Trace,
    Toolbox (..),
    Config (..),
    HttpMethod (..),
    defaultAllowedMethods,
    InitializationError (..),

    -- * Re-exports from Types
    ToolResult,
    PostgRESTool (..),
    RowFilter (..),
    isReadOnlyMethod,

    -- * Re-export EndpointPredicate for filter configuration
    EndpointPredicate,

    -- * Initialization
    initializeToolbox,

    -- * Tool execution
    createToolHandler,
    handleToolCall,

    -- * Query string building
    buildQueryString,
    buildFilterParams,
    buildSubsetParams,
    buildRankingParams,

    -- * Response handling
    handleResponse,

    -- * URL helpers
    isFileUrl,
    fileUrlToPath,

    -- * Secrets
    Secrets.ResolvedSecret,
    Secrets.Secret (..),
    Secrets.SecretSource (..),
    Secrets.SecretDecoder (..),
    Secrets.SecretSerializer (..),
) where

import Control.Exception (try)
import Data.Aeson (Object, Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.CaseInsensitive (mk)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import qualified Network.HTTP.Client as HttpClient
import qualified Network.HTTP.Types as HttpTypes
import Numeric (showHex)
import Prod.Tracer (Tracer (..), contramap, runTracer)

import qualified System.Agents.HttpClient as HttpClient
import System.Agents.HttpClient.Failure (HttpFailed (..), hidingRequest, urlWithoutSecrets)
import System.Agents.Tools.Arguments (Arg (..), ArgType (..), checkArguments, invalidArguments, optional, quoted, quotedList)
import System.Agents.Tools.Activation (Activation)
import System.Agents.Tools.Base (CallResult (..))
import System.Agents.Tools.ScriptTypes (scriptArgumentText)
import System.Agents.Tools.Context (ToolExecutionContext)
import System.Agents.Tools.EndpointPredicate (
    EndpointPredicate,
    matchesPostgRESTool,
 )
import System.Agents.Tools.IO (RunError (..))
import System.Agents.Tools.OpenAPI.Converter (normalizeForLLM)
import System.Agents.Tools.PostgREST.Converter (
    PostgRESTool (..),
    buildToolParameters,
    convertPostgRESToTools,
    methodToText,
 )
import System.Agents.Tools.PostgREST.Types (
    HttpMethod (..),
    RowFilter (..),
    ToolParameters (..),
    ToolResult (..),
    Trace (..),
    defaultAllowedMethods,
    isReadOnlyMethod,
 )
import qualified System.Agents.Tools.PostgREST.Types as Types
import qualified System.Agents.Tools.Secrets as Secrets

-- -------------------------------------------------------------------------
-- Core types
-- -------------------------------------------------------------------------

-- | Errors that can occur during toolbox initialization.
data InitializationError
    = -- | Network error fetching spec
      NetworkError !Text
    | -- | File error loading spec from disk
      FileError !Text
    | -- | JSON parse error
      ParseError !Text
    | -- | OpenAPI spec validation error
      SpecError !Text
    | -- | Secret resolution error
      SecretError !Secrets.SecretResolutionError
    deriving (Show, Eq)

{- | Configuration for initializing a PostgREST toolbox.

This configuration type extends the base 'Types.Config' with an optional
'EndpointPredicate' filter, secret management capabilities, and activation
configuration for progressive disclosure.

The 'configActivation' field controls progressive disclosure for all tools
from this toolbox. If not specified, defaults to always activated.
-}
data Config = Config
    { configUrl :: Text
    -- ^ URL to PostgREST OpenAPI spec (e.g., "http://localhost:3000/" or "file:///path/to/spec.json")
    , configBaseUrl :: Text
    -- ^ Base URL for API calls (e.g., "http://localhost:3000")
    , configHeaders :: Map Text Text
    -- ^ Static headers to include in all requests
    , configToken :: Maybe Text
    -- ^ Optional Bearer token for JWT authentication (legacy, prefer secrets)
    , configAllowedMethods :: [HttpMethod]
    -- ^ HTTP methods to expose as tools (default: read-only methods)
    , configFilter :: Maybe EndpointPredicate
    {- ^ Optional filter to restrict which tables/endpoints are exposed as tools.
    If not specified, all tables are included.
    -}
    , configSecrets :: [Secrets.Secret]
    -- ^ Secrets to resolve and include in requests
    , configActivation :: Maybe Activation
    -- ^ Optional activation mode for tools from this toolbox (default: always activated)
    }
    deriving (Show, Eq)

-- | Convert toolbox Config to base Types.Config.
_toBaseConfig :: Config -> Types.Config
_toBaseConfig cfg =
    Types.Config
        { Types.configUrl = cfg.configUrl
        , Types.configBaseUrl = cfg.configBaseUrl
        , Types.configHeaders = cfg.configHeaders
        , Types.configToken = cfg.configToken
        , Types.configAllowedMethods = cfg.configAllowedMethods
        }

{- | Runtime state for a PostgREST toolbox.

The toolbox maintains:
* A name for identification
* The base URL for API calls
* A list of available tools (one per table/method combination, filtered by configFilter if provided)
* The HTTP runtime for making requests
* Resolved secrets for authentication
* Static headers from config
* The list of allowed HTTP methods
* Activation configuration for progressive disclosure
-}
data Toolbox = Toolbox
    { toolboxName :: Text
    , toolboxBaseUrl :: Text
    , toolboxTools :: [PostgRESTool]
    -- ^ Tools converted from the PostgREST spec (filtered if configFilter was provided)
    , httpRuntime :: HttpClient.Runtime
    -- ^ HTTP client runtime
    , resolvedSecrets :: [Secrets.ResolvedSecret]
    -- ^ Secrets resolved at initialization
    , staticHeaders :: Map Text Text
    -- ^ Static headers from config
    , toolboxAllowedMethods :: [HttpMethod]
    -- ^ HTTP methods exposed by this toolbox
    , toolboxFilter :: Maybe EndpointPredicate
    -- ^ The filter used during initialization (stored for reference)
    , postgrestActivation :: Maybe Activation
    -- ^ Activation configuration for progressive disclosure
    }

-- -------------------------------------------------------------------------
-- URL Helpers
-- -------------------------------------------------------------------------

{- | Check if a URL is a file:// URL.

Example:

>>> isFileUrl "file:///path/to/spec.json"
True

>>> isFileUrl "http://localhost:3000/"
False
-}
isFileUrl :: Text -> Bool
isFileUrl url = Text.isPrefixOf "file://" url

{- | Convert a file:// URL to a file path.

Handles both "file:///absolute/path" and "file://relative/path" formats.

Example:

>>> fileUrlToPath "file:///home/user/spec.json"
"/home/user/spec.json"

>>> fileUrlToPath "file://spec.json"
"spec.json"
-}
fileUrlToPath :: Text -> FilePath
fileUrlToPath url =
    let withoutPrefix = Text.drop 7 url -- Drop "file://"
     in Text.unpack withoutPrefix

-- -------------------------------------------------------------------------
-- Initialization
-- -------------------------------------------------------------------------

{- | Initialize a PostgREST toolbox from a configuration.

This function:
1. Resolves any configured secrets from their sources
2. Creates an HTTP runtime with authentication (legacy token support)
3. Fetches the OpenAPI spec from the configured URL (supports file:// URLs)
4. Parses the JSON to an OpenAPISpec
5. Converts table operations to tools based on allowed methods
6. Applies the optional filter to subset tools (using 'matchesPostgRESTool')
7. Detects row filters and builds parameter schemas

Returns an 'InitializationError' if any step fails.
-}
initializeToolbox ::
    -- | Path to API keys file (for ApiKey secret source)
    FilePath ->
    Tracer IO Trace ->
    Config ->
    IO (Either InitializationError Toolbox)
initializeToolbox apiKeysFile tracer config = do
    -- Resolve secrets first
    eResolvedSecrets <- Secrets.resolveSecrets apiKeysFile (configSecrets config)
    case eResolvedSecrets of
        Left err -> do
            runTracer tracer $ Types.ExecutionErrorTrace (Text.pack $ show err)
            pure $ Left $ SecretError err
        Right resolvedSecrets -> do
            -- Create HTTP runtime with auth (legacy token support)
            let token = case config.configToken of
                    Just t -> HttpClient.BearerToken t
                    Nothing -> HttpClient.NoToken
            runtime <- HttpClient.newRuntime token

            -- Fetch OpenAPI spec (from URL or file)
            -- Pass resolved secrets so they can be applied to the initial request
            fetchResult <- fetchSpec tracer runtime resolvedSecrets config.configUrl

            case fetchResult of
                Left err -> pure $ Left err
                Right body -> do
                    -- Parse JSON to OpenAPISpec
                    case Aeson.decode body of
                        Nothing -> pure $ Left $ ParseError "Failed to parse PostgREST OpenAPI spec JSON"
                        Just spec -> do
                            -- Get allowed methods (default to read-only if not specified)
                            let allowedMethods = case config.configAllowedMethods of
                                    [] -> defaultAllowedMethods
                                    methods -> methods

                            -- Convert to tools
                            let toolboxName = extractToolboxName config.configUrl
                            let allTools = convertPostgRESToTools toolboxName allowedMethods spec

                            -- Apply filter if provided
                            let filteredTools = case config.configFilter of
                                    Nothing -> allTools
                                    Just predicate -> filter (matchesPostgRESTool predicate) allTools

                            -- Trace tool conversions
                            mapM_ (\t -> runTracer tracer (TableConvertedTrace (prtPath t))) filteredTools

                            -- Trace filtering results
                            runTracer tracer (ToolsFilteredTrace (length allTools) (length filteredTools))

                            -- Trace filter detection
                            mapM_ (\t -> runTracer tracer (ColumnFiltersDetectedTrace (prtPath t) (length (prtRowFilters t)))) filteredTools

                            -- Create toolbox
                            pure $
                                Right $
                                    Toolbox
                                        { toolboxName = toolboxName
                                        , toolboxBaseUrl = config.configBaseUrl
                                        , toolboxTools = filteredTools
                                        , httpRuntime = runtime
                                        , resolvedSecrets = resolvedSecrets
                                        , staticHeaders = config.configHeaders
                                        , toolboxAllowedMethods = allowedMethods
                                        , toolboxFilter = config.configFilter
                                        , postgrestActivation = config.configActivation
                                        }

{- | Extract a toolbox name from the spec URL.

Uses the hostname as the toolbox name.
-}
extractToolboxName :: Text -> Text
extractToolboxName url =
    let withoutProtocol = Text.dropWhile (/= '/') $ Text.drop 8 url
        hostPart = Text.takeWhile (/= '/') withoutProtocol
     in if Text.null hostPart
            then "postgrest"
            else normalizeForLLM hostPart

{- | Fetch the OpenAPI spec from a URL or file.

Supports both HTTP/HTTPS URLs and file:// URLs. For file URLs,
the spec is read directly from the filesystem.

For HTTP URLs, resolved secrets are applied to headers and query string
parameters, allowing authentication when fetching protected specs.
-}
fetchSpec ::
    Tracer IO Trace ->
    HttpClient.Runtime ->
    [Secrets.ResolvedSecret] ->
    Text ->
    IO (Either InitializationError LByteString.ByteString)
fetchSpec tracer runtime resolvedSecrets url
    | isFileUrl url = fetchSpecFromFile tracer (fileUrlToPath url)
    | otherwise = fetchSpecFromUrl tracer runtime resolvedSecrets url

-- | Fetch the OpenAPI spec from a file on disk.
fetchSpecFromFile ::
    Tracer IO Trace ->
    FilePath ->
    IO (Either InitializationError LByteString.ByteString)
fetchSpecFromFile tracer path = do
    runTracer tracer (FetchingSpecFromFileTrace (Text.pack path))
    result <- try $ LByteString.readFile path
    case result of
        Left (e :: IOError) ->
            pure $ Left $ FileError (Text.pack $ show e)
        Right content -> do
            runTracer tracer (SpecLoadedFromFileTrace path)
            pure $ Right content

{- | Fetch the OpenAPI spec from an HTTP URL.

This function applies resolved secrets to both headers and query string
parameters, allowing authentication when fetching protected PostgREST specs.
-}
fetchSpecFromUrl ::
    Tracer IO Trace ->
    HttpClient.Runtime ->
    [Secrets.ResolvedSecret] ->
    Text ->
    IO (Either InitializationError LByteString.ByteString)
fetchSpecFromUrl tracer runtime resolvedSecrets url = do
    runTracer tracer (FetchingSpecTrace (urlWithoutSecrets url))

    -- Apply secrets to headers and query string for the initial request
    let secretHeaders = Secrets.applySecretsToHeaders resolvedSecrets Map.empty
    let secretQueryParams = Secrets.applySecretsToQueryString resolvedSecrets Map.empty

    -- Build and execute the request with secrets applied
    result <- try $ hidingRequest $ do
        let urlWithQuery = url <> buildQueryString secretQueryParams
        req <- buildRequest GET urlWithQuery secretHeaders Nothing
        HttpClient.runRequest runtime (contramap FetchingSpecFromUrlTrace tracer) req

    case result of
        Left (HttpFailed _ why) ->
            pure $ Left $ NetworkError why
        Right (Left err) ->
            pure $ Left $ NetworkError (Text.pack $ show err)
        Right (Right response) ->
            let status = HttpTypes.statusCode (HttpClient.responseStatus response)
                body = HttpClient.responseBody response
             in do
                    runTracer tracer (SpecFetchedTrace status)
                    pure $ Right body

-- -------------------------------------------------------------------------
-- Tool Handler Creation
-- -------------------------------------------------------------------------

{- | Creates a handler function for a PostgREST tool.

This handler integrates with the ToolExecutionContext system and
returns results in the standard CallResult format.
-}
createToolHandler ::
    Toolbox ->
    PostgRESTool ->
    Tracer IO Trace ->
    ToolExecutionContext ->
    Value ->
    IO (CallResult ())
createToolHandler toolbox tool tracer _ctx args = do
    result <- handleToolCall tracer toolbox tool args
    case result of
        Left err -> do
            pure $ IOToolError () (ScriptExecutionError (Text.unpack err))
        Right (textResult, _toolResult) -> do
            pure $ BlobToolSuccess () (Text.encodeUtf8 textResult) Nothing

{- | Handle a tool call by executing the HTTP request.

This function:
1. Extracts structured arguments (filters, subset, ranking, body)
2. Builds the query string from arguments
3. Builds full URL
4. Applies resolved secrets to headers
5. Makes HTTP request with the appropriate method
6. Returns result
-}
handleToolCall ::
    Tracer IO Trace ->
    Toolbox ->
    PostgRESTool ->
    Value ->
    IO (Either Text (Text, ToolResult))
handleToolCall tracer toolbox tool args = do
    case checkTableArguments (buildToolParameters tool) args of
        Left problem -> pure $ Left (invalidArguments problem)
        Right obj -> do
            -- Build query string from structured arguments (for read operations)
            let queryString = buildQueryStringFromArgs obj (buildToolParameters tool)

            -- Build full URL
            let fullUrl = toolboxBaseUrl toolbox <> prtPath tool <> queryString

            -- Build headers: static headers + resolved secrets
            let secretHeaders = Secrets.applySecretsToHeaders (resolvedSecrets toolbox) Map.empty
            let allHeaders = Map.unions [secretHeaders, staticHeaders toolbox]

            -- Extract request body if present (for POST/PUT/PATCH)
            let requestBody = extractRequestBody obj (buildToolParameters tool)

            -- Make HTTP request with appropriate method
            result <- executeRequest tracer toolbox.httpRuntime (prtMethod tool) fullUrl allHeaders requestBody

            case result of
                Left err -> pure $ Left err
                Right (textResult, toolResult) -> do
                    pure $ Right (textResult, toolResult)

{- | Check the arguments of a request on a table. Nothing is left out in
silence: a filter that is ignored widens the request, for a delete to the
whole table.
-}
checkTableArguments :: ToolParameters -> Value -> Either Text Object
checkTableArguments params args = do
    given <- checkArguments known args
    case [name | name <- Map.keys (KeyMap.toMapText given), name `notElem` map argKey known] of
        [] -> Right given
        (name : _) ->
            Left $
                "there is no argument " <> quoted name <> ", the arguments are " <> quotedList (map argKey known)
                    <> (if isJust (tpFilters params) then ": a condition on a column goes inside 'filters'" else "")
  where
    known =
        [optional "filters" (ObjectOf Scalar) | isJust (tpFilters params)]
            <> [optional "subset" (ObjectWith [optional "limit" Scalar, optional "offset" Scalar, optional "columns" TextArg]) | isJust (tpSubset params)]
            <> [optional "ranking" (ObjectWith [optional "order" TextArg]) | isJust (tpRanking params)]
            <> [optional "body" AnyValue | isJust (tpRequestBody params)]

-- | Extract request body from arguments.
extractRequestBody :: Object -> ToolParameters -> Maybe Value
extractRequestBody obj _params =
    case KeyMap.lookup "body" obj of
        Just val -> Just val
        Nothing -> Nothing

-- | Execute an HTTP request with the specified method.
executeRequest ::
    Tracer IO Trace ->
    HttpClient.Runtime ->
    HttpMethod ->
    Text ->
    Map Text Text ->
    Maybe Value ->
    IO (Either Text (Text, ToolResult))
executeRequest tracer runtime method url headers mbody = do
    -- Build request based on method
    req <- hidingRequest $ buildRequest method url headers mbody

    -- Execute the request
    result <- HttpClient.runRequest runtime (contramap ExecuteRequest tracer) req

    case result of
        Left err -> pure $ Left (Text.pack $ show err)
        Right response -> handleResponse method url response

-- | Build an HTTP request with the specified method.
buildRequest ::
    HttpMethod ->
    Text ->
    Map Text Text ->
    Maybe Value ->
    IO HttpClient.Request
buildRequest method url headers mbody = do
    req <- HttpClient.parseRequest (Text.unpack url)

    -- Set the HTTP method
    let methodBytes = Text.encodeUtf8 $ methodToText method
    let reqWithMethod = req{HttpClient.method = methodBytes}

    -- Add custom headers
    let headerList = map (\(k, v) -> (mk (Text.encodeUtf8 k), Text.encodeUtf8 v)) $ Map.toList headers
    let reqWithHeaders = reqWithMethod{HttpClient.requestHeaders = HttpClient.requestHeaders reqWithMethod ++ headerList}

    -- Add request body if present (for POST, PUT, PATCH)
    let finalReq = case mbody of
            Just body ->
                reqWithHeaders
                    { HttpClient.requestBody = HttpClient.RequestBodyLBS (Aeson.encode body)
                    , HttpClient.requestHeaders = (mk "Content-Type", "application/json") : HttpClient.requestHeaders reqWithHeaders
                    }
            Nothing -> reqWithHeaders

    pure finalReq

-- -------------------------------------------------------------------------
-- Query String Building
-- -------------------------------------------------------------------------

{- | Build query string from tool arguments.

Extracts filters, subset, and ranking from the arguments object
and converts them to PostgREST query parameters.
-}
buildQueryStringFromArgs :: Object -> ToolParameters -> Text
buildQueryStringFromArgs obj _params =
    let objMap = KeyMap.toMapText obj

        -- Extract filters
        filterParams = case Map.lookup "filters" objMap of
            Just (Object filterObj) -> buildFilterParams filterObj
            _ -> Map.empty

        -- Extract subset
        subsetParams = case Map.lookup "subset" objMap of
            Just (Object subsetObj) -> buildSubsetParams subsetObj
            _ -> Map.empty

        -- Extract ranking
        rankingParams = case Map.lookup "ranking" objMap of
            Just (Object rankingObj) -> buildRankingParams rankingObj
            _ -> Map.empty

        -- Combine all params
        allParams = Map.unions [filterParams, subsetParams, rankingParams]
     in if Map.null allParams
            then ""
            else "?" <> Text.intercalate "&" (map encodeParam $ Map.toList allParams)
  where
    encodeParam (k, v) = urlEncode k <> "=" <> urlEncode v

{- | Build filter parameters from filters object.

Converts filter values directly to query parameters.
PostgREST infers the eq operator when no operator is specified.

Examples:
>>> buildFilterParams (KeyMap.fromList [("name", String "John")])
fromList [("name","John")]
>>> buildFilterParams (KeyMap.fromList [("age", String "gt.18")])
fromList [("age","gt.18")]
-}
buildFilterParams :: Object -> Map Text Text
buildFilterParams filterObj =
    let objMap = KeyMap.toMapText filterObj
     in Map.mapMaybe extractValue objMap
  where
    extractValue :: Value -> Maybe Text
    extractValue (String s) = Just s
    extractValue v@(Number _) = scriptArgumentText v
    extractValue (Bool b) = Just (if b then "true" else "false")
    extractValue _ = Nothing

{- | Build subset parameters from subset object.

Extracts limit, offset, and columns (mapped to select).
-}
buildSubsetParams :: Object -> Map Text Text
buildSubsetParams subsetObj =
    let objMap = KeyMap.toMapText subsetObj
        extract key = case Map.lookup key objMap of
            Just v | Just s <- scriptArgumentText v, not (Text.null s) -> Just s
            _ -> Nothing
     in Map.fromList $
            catMaybes
                [ fmap (\v -> ("limit", v)) (extract "limit")
                , fmap (\v -> ("offset", v)) (extract "offset")
                , fmap (\v -> ("select", v)) (extract "columns")
                ]
  where
    catMaybes = mapMaybe id

{- | Build ranking parameters from ranking object.

Extracts the order parameter.
-}
buildRankingParams :: Object -> Map Text Text
buildRankingParams rankingObj =
    let objMap = KeyMap.toMapText rankingObj
     in case Map.lookup "order" objMap of
            Just (String s) | not (Text.null s) -> Map.singleton "order" s
            _ -> Map.empty

{- | Build query string from parameters map.

This is a lower-level function for building query strings directly.
-}
buildQueryString :: Map Text Text -> Text
buildQueryString params
    | Map.null params = ""
    | otherwise =
        "?" <> Text.intercalate "&" (map encodeParam $ Map.toList params)
  where
    encodeParam (k, v) = urlEncode k <> "=" <> urlEncode v

{- | URL-encode a query parameter.

Basic URL encoding for query string parameters.
-}
urlEncode :: Text -> Text
urlEncode = Text.concatMap encodeChar
  where
    encodeChar :: Char -> Text
    encodeChar c
        | c `elem` (safeChars :: [Char]) = Text.singleton c
        | c == ' ' = "+"
        | otherwise = percentEncode c

    safeChars :: [Char]
    safeChars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.~"

    percentEncode :: Char -> Text
    percentEncode c = Text.pack $ "%" ++ showHex (fromEnum c) ""

-- -------------------------------------------------------------------------
-- Response Handling
-- -------------------------------------------------------------------------

{- | Handle an HTTP response, converting to ToolResult.

Returns both text for the LLM and a structured ToolResult.

Note: Uses lenient UTF-8 decoding to handle binary data safely.
Invalid bytes are replaced with U+FFFD (replacement character).
-}
handleResponse ::
    HttpMethod ->
    Text ->
    HttpClient.Response LByteString.ByteString ->
    IO (Either Text (Text, ToolResult))
handleResponse method url response = do
    let status = HttpTypes.statusCode (HttpClient.responseStatus response)
    let body = HttpClient.responseBody response

    -- Parse body as JSON if possible, otherwise use lenient UTF-8 decoding
    let payload = case Aeson.decode body of
            Just val -> val
            Nothing -> String (Text.decodeUtf8With lenientDecode $ LByteString.toStrict body)

    -- Create text representation for LLM using lenient UTF-8 decoding
    -- For HEAD requests, don't include body (there shouldn't be one)
    let textResult = case method of
            HEAD ->
                "HTTP " <> Text.pack (show status) <> " (HEAD request - no body)"
            _ ->
                "HTTP "
                    <> Text.pack (show status)
                    <> "\n"
                    <> Text.decodeUtf8With lenientDecode (LByteString.toStrict body)

    pure $
        Right
            ( textResult
            , ToolResult
                { resultPath = url
                , resultMethod = methodToText method
                , resultStatus = status
                , resultPayload = payload
                }
            )
