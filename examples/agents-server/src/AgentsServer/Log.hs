{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | JSON-line logs on stderr.

Each line is one object with @ts@, @kind@, and, when known, @session_id@.
Traces are summarised field by field rather than 'show'n: LLM payloads,
HTTP headers, and API keys are never printed.
-}
module AgentsServer.Log (
    Logger,
    newHandleLogger,
    silentLogger,
    logLine,
    hostTraceLogger,
    requestLogger,

    -- * @session.failed@
    failureReason,
    failureReasonLimit,
    failureCategory,
) where

import Control.Concurrent.MVar (newMVar, withMVar)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Foldable (for_)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as HttpClient
import Network.HTTP.Types (statusCode)
import Network.Wai (Middleware, rawPathInfo, requestMethod, responseStatus)
import Prod.Tracer (Tracer (..))
import System.IO (Handle, hFlush)

import qualified System.Agents.AgentFactory as AgentFactory
import System.Agents.AgentTree (treeWarning)
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Host (HostTrace (..), ReloadReport (..))
import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Session.Async.Engine (asyncTraceFields, asyncTraceKind)

-- | Writes one JSON object per line.
newtype Logger = Logger ([Pair] -> IO ())

-- | A logger writing to a handle (stderr for the server), one line at a time.
newHandleLogger :: Handle -> IO Logger
newHandleLogger h = do
    lock <- newMVar ()
    pure $ Logger $ \pairs -> do
        now <- getCurrentTime
        let line = Aeson.encode (Aeson.object (("ts" .= now) : pairs))
        withMVar lock $ \_ -> LChar8.hPutStrLn h line >> hFlush h

silentLogger :: Logger
silentLogger = Logger (const (pure ()))

logLine :: Logger -> Text -> [Pair] -> IO ()
logLine (Logger write) kind pairs = write (("kind" .= kind) : pairs)

-- | Host traces, summarised.
hostTraceLogger :: Logger -> Tracer IO HostTrace
hostTraceLogger logger = Tracer $ \case
    HostRunnerTrace kind sid -> logLine logger kind ["session_id" .= sid]
    HostSessionFailed sid reason ->
        logLine logger "session.failed" ["session_id" .= sid, "reason" .= failureReason reason, "category" .= failureCategory reason]
    HostRecoveredSessions sids -> logLine logger "sessions.recovered" ["session_ids" .= sids]
    HostResumedForReruns sids -> logLine logger "sessions.resumed_for_reruns" ["session_ids" .= sids]
    HostHelperReportDropped child parent reason -> logLine logger "sessions.helper_report_dropped" ["session_id" .= child, "parent_session_id" .= parent, "reason" .= reason]
    HostNarrowingLost sid -> logLine logger "sessions.narrowing_lost" ["session_id" .= sid]
    HostRecoveredParamsRequired sid names -> logLine logger "sessions.params_required" ["session_id" .= sid, "params" .= names]
    HostRecoveredWatches watchIds -> logLine logger "watches.recovered" ["watch_ids" .= watchIds]
    HostTookOverSessions sids -> logLine logger "sessions.taken_over" ["session_ids" .= sids]
    HostRunLeaseLost sid -> logLine logger "run.lease_lost" ["session_id" .= sid]
    HostCoordinationFailed reason -> logLine logger "coordination.failed" ["reason" .= reason]
    HostStoredAgentSkipped slug reason -> logLine logger "agents.stored_skipped" ["slug" .= slug, "reason" .= reason]
    HostAgentsReloaded r -> do
        for_ r.rrFailed $ \(file, reason, kept) ->
            logLine logger "agents.file_not_loaded" ["file" .= file, "reason" .= reason, "kept" .= kept]
        logLine logger "agents.reloaded" ["added" .= r.rrAdded, "changed" .= r.rrChanged, "removed" .= r.rrRemoved, "unchanged" .= r.rrUnchanged, "failed" .= length r.rrFailed]
    HostAgentsNotReloaded reason -> logLine logger "agents.not_reloaded" ["reason" .= reason]
    HostSandboxReconciled report -> logLine logger "sandbox.reconciled" ["report" .= report]
    HostSandboxKept containers snapshots why commands -> logLine logger "sandbox.kept" ["containers" .= containers, "snapshots" .= snapshots, "reason" .= why, "remove_with" .= commands]
    HostSandboxDeclarationIgnored sid agent kept declared -> logLine logger "sandbox.declaration_ignored" ["session_id" .= sid, "agent" .= agent, "image_kept" .= kept, "image_declared" .= declared]
    HostSandboxRecovered sid choice outcome -> logLine logger "sandbox.recovered" (["session_id" .= sid, "choice" .= choice] <> either (\e -> ["error" .= e]) (\from -> ["started_from" .= from]) outcome)
    HostAgentTrace t -> agentTrace [] t
    HostSubAgentTrace (OneShotTool.OneShotTrace t) -> agentTrace ["sub_agent" .= True] t
    HostTreeTrace t | Just warning <- treeWarning t -> logLine logger "agent_tree.warning" ["message" .= warning]
    HostTreeTrace t -> logLine logger "agent_tree" ["event" .= constructorName t]
  where
    agentTrace :: [Pair] -> AgentFactory.Trace -> IO ()
    agentTrace extra = \case
        AgentFactory.OpenAITrace t -> openAITrace extra t
        AgentFactory.ToolRegistrationTrace t -> logLine logger "tool" (("event" .= constructorName t) : extra)
        AgentFactory.ToolPortalTrace t -> logLine logger "tool.portal" (("event" .= constructorName t) : extra)
        AgentFactory.AsyncToolCallTrace t -> logLine logger (asyncTraceKind t) (asyncTraceFields t <> extra)

    openAITrace :: [Pair] -> OpenAI.Trace -> IO ()
    openAITrace extra = \case
        OpenAI.CallChatCompletion _payload bytes estimated ->
            logLine logger "llm.request" (["bytes" .= bytes, "estimated_tokens" .= estimated] <> extra)
        OpenAI.GotChatCompletion _payload bytes usage ->
            logLine logger "llm.response" (["bytes" .= bytes] <> usagePairs usage <> extra)
        OpenAI.OverloadedBackoff attempt delay ->
            logLine logger "llm.backoff" (["attempt" .= attempt, "delay_seconds" .= delay] <> extra)
        OpenAI.ImagesRefused images files err ->
            logLine logger "llm.images_refused" (["images" .= images, "files" .= files, "error" .= err] <> extra)
        -- Method, host, path, and status only: headers carry the API key.
        OpenAI.HttpClientTrace (HttpClient.RunRequest req rsp) ->
            logLine
                logger
                "llm.http"
                ( [ "method" .= decode (HttpClient.method req)
                  , "host" .= decode (HttpClient.host req)
                  , "path" .= decode (HttpClient.path req)
                  , "status" .= statusCode (HttpClient.responseStatus rsp)
                  ]
                    <> extra
                )

    usagePairs :: Maybe OpenAI.TokenUsage -> [Pair]
    usagePairs = \case
        Nothing -> []
        Just u ->
            [ "prompt_tokens" .= u.tokenPromptTokens
            , "completion_tokens" .= u.tokenCompletionTokens
            , "cached_tokens" .= u.tokenCachedTokens
            ]

-- | One line per request, when the response starts: method, path, status, time.
requestLogger :: Logger -> Middleware
requestLogger logger app req respond = do
    start <- getCurrentTime
    app req $ \rsp -> do
        end <- getCurrentTime
        logLine
            logger
            "http.request"
            [ "method" .= decode (requestMethod req)
            , "path" .= decode (rawPathInfo req)
            , "status" .= statusCode (responseStatus rsp)
            , "ms" .= (round (realToFrac (diffUTCTime end start) * 1000 :: Double) :: Int)
            ]
        respond rsp

-------------------------------------------------------------------------------
-- session.failed
-------------------------------------------------------------------------------

-- | How many characters of a failure reason a log line keeps.
failureReasonLimit :: Int
failureReasonLimit = 4096

{- | A failure reason (a session's @status_detail@) as logged: secrets
scrubbed, then cut to 'failureReasonLimit' characters.

The detail is usually the text of an exception. A failed HTTP request is a
sentence without the request ("System.Agents.HttpClient.Failure"); this blanks
the value of a credential header written as a Haskell pair
(@("x-api-key","…")@) and any @Bearer@ token, in case some other layer, or a
session stored by an older version, put one in the text.
-}
failureReason :: Text -> Text
failureReason = bound . redactBearer . redactHeaders
  where
    bound t
        | Text.length t <= failureReasonLimit = t
        | otherwise =
            Text.take failureReasonLimit t
                <> "… (truncated, "
                <> Text.pack (show (Text.length t - failureReasonLimit))
                <> " more characters)"

-- | Blank the value of credential headers shown as @("name","value")@.
redactHeaders :: Text -> Text
redactHeaders = go
  where
    go s = case Text.breakOn "(\"" s of
        (pre, rest)
            | Text.null rest -> pre
            | otherwise ->
                let after = Text.drop 2 rest
                    (name, r1) = Text.breakOn "\"" after
                 in if Text.toLower name `elem` secretHeaders && "\",\"" `Text.isPrefixOf` r1
                        then
                            let (_, r2) = Text.breakOn "\")" (Text.drop 3 r1)
                             in pre <> "(\"" <> name <> "\",\"<REDACTED>" <> go r2
                        else pre <> "(\"" <> go after
    secretHeaders = ["authorization", "proxy-authorization", "x-api-key", "api-key", "cookie", "set-cookie"]

-- | Blank the token after @Bearer @.
redactBearer :: Text -> Text
redactBearer t0 = foldr scrub t0 ["Bearer ", "bearer "]
  where
    scrub marker t = case Text.splitOn marker t of
        [] -> t
        first : rest -> Text.intercalate marker (first : map blank rest)
    blank seg = "<REDACTED>" <> Text.dropWhile (\c -> not (c `elem` (" \t\r\n\"',()" :: String))) seg

{- | A short, machine-readable cause for a failure reason, read off its
text (the reason is all a @session.failed@ event carries):

* @llm_connection@: the LLM endpoint could not be reached (refused,
  unresolved, timed out connecting);
* @llm_timeout@: it was reached but did not answer in time;
* @llm_context_overflow@: it answered with an error status saying the
  request is too long for the model's context (the provider's message
  names a context size or length, or too many tokens);
* @llm_http_status@: it answered with any other error status;
* @llm_bad_response@: it answered something that is not a completion;
* @llm_error@: any other failed LLM call;
* @narrowing_lost@: a narrowed helper lost its narrowing;
* @conflict@: another writer changed the session under the run;
* @budget_refused@: a budget refusal (these normally pause rather than fail);
* @cancelled@: the run was cancelled (these normally stop rather than fail);
* @tool_error@: a tool failed in a way that ended the run (a hook tool's
  bad answer, a toolbox that could not start);
* @other@: none of the above.
-}
failureCategory :: Text -> Text
failureCategory reason
    | reason == "narrowing_lost" = "narrowing_lost"
    | has "ConnectionFailure" || has "ConnectionTimeout" || has "Connection refused" || has "could not reach " = "llm_connection"
    | has "ResponseTimeout" || has " did not answer in time" = "llm_timeout"
    | has "LLM API call failed: HTTP error" && contextOverflow = "llm_context_overflow"
    | has "LLM API call failed: HTTP error" || has "StatusCodeException" = "llm_http_status"
    | has "Failed to parse LLM response" || has "json decode body error" = "llm_bad_response"
    | has "LLM API call failed" || has "LLM stream error" || has "HttpExceptionRequest" || (has "the request to " && has " failed: ") = "llm_error"
    | has "ConcurrentModification" = "conflict"
    | "budget_" `Text.isPrefixOf` reason || has "BudgetRefused" = "budget_refused"
    | has "AsyncCancelled" || has "thread killed" = "cancelled"
    | has "hook tool" || has "tool-invocation hook" || has "Toolbox:" = "tool_error"
    | otherwise = "other"
  where
    has needle = needle `Text.isInfixOf` reason
    lower = Text.toLower reason
    contextOverflow =
        any
            (`Text.isInfixOf` lower)
            ["context size", "context length", "context window", "maximum context", "too many tokens"]

-- | The constructor of a trace, without its (possibly large) arguments.
constructorName :: (Show a) => a -> Text
constructorName = Text.pack . takeWhile (/= ' ') . show

decode :: Char8.ByteString -> Text
decode = Text.decodeUtf8Lenient
