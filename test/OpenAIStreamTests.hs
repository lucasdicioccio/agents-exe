{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests for folding streamed chat completions.
module OpenAIStreamTests (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Network.HTTP.Types.Status as HttpStatus
import Prod.Tracer (Tracer (..))
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.LLMs.OpenAIStream

tests :: TestTree
tests =
    testGroup
        "OpenAI streaming"
        [ testCase "text deltas fold into the message content" textTest
        , testCase "tool calls are assembled from their pieces" toolCallTest
        , testCase "a stream with only tool calls has null content" noContentTest
        , testCase "chunks split anywhere, CRLF, comments, and [DONE]" readerTest
        , testCase "an error in the stream is returned" errorTest
        , testCase "an HTTP error keeps the provider's message" httpErrorMessageTest
        , testCase "an HTTP error's message is bounded, other bodies shown compactly" httpErrorBoundTest
        , testCase "an overloaded 429 is still retried, not an HTTP error" overloadedRetryTest
        ]

chunk :: Aeson.Value -> Aeson.Value
chunk delta = Aeson.object ["id" Aeson..= ("c1" :: Text), "model" Aeson..= ("m" :: Text), "choices" Aeson..= [Aeson.object ["index" Aeson..= (0 :: Int), "delta" Aeson..= delta]]]

textChunk :: Text -> Aeson.Value
textChunk t = chunk (Aeson.object ["content" Aeson..= t])

finishChunk :: Aeson.Value
finishChunk = Aeson.object ["choices" Aeson..= [Aeson.object ["index" Aeson..= (0 :: Int), "delta" Aeson..= Aeson.object [], "finish_reason" Aeson..= ("stop" :: Text)]]]

usageChunk :: Aeson.Value
usageChunk =
    Aeson.object
        [ "choices" Aeson..= ([] :: [Aeson.Value])
        , "usage" Aeson..= Aeson.object ["prompt_tokens" Aeson..= (3 :: Int), "completion_tokens" Aeson..= (2 :: Int), "total_tokens" Aeson..= (5 :: Int)]
        ]

-- | The folded completion, parsed as a non-streamed one would be.
parsed :: Either Aeson.Value Aeson.Value -> IO OpenAI.Response
parsed (Left err) = assertFailure ("stream error: " <> show err)
parsed (Right v) = either (\e -> assertFailure ("unparsable: " <> e <> " in " <> show v)) pure (Aeson.parseEither OpenAI.parseLLMResponse v)

textTest :: Assertion
textTest = do
    rsp <- parsed $ foldStreamChunks [chunk (Aeson.object ["role" Aeson..= ("assistant" :: Text), "content" Aeson..= ("" :: Text)]), textChunk "Hel", textChunk "lo", finishChunk, usageChunk]
    rsp.rspContent @?= Just "Hello"
    fmap (.tokenTotalTokens) rsp.rspTokenUsage @?= Just 5

toolCallTest :: Assertion
toolCallTest = do
    let callPiece fields = chunk (Aeson.object ["tool_calls" Aeson..= [Aeson.object fields]])
    rsp <-
        parsed $
            foldStreamChunks
                [ callPiece ["index" Aeson..= (0 :: Int), "id" Aeson..= ("call_a" :: Text), "type" Aeson..= ("function" :: Text), "function" Aeson..= Aeson.object ["name" Aeson..= ("get_weather" :: Text), "arguments" Aeson..= ("" :: Text)]]
                , callPiece ["index" Aeson..= (1 :: Int), "id" Aeson..= ("call_b" :: Text), "function" Aeson..= Aeson.object ["name" Aeson..= ("get_time" :: Text), "arguments" Aeson..= ("{}" :: Text)]]
                , callPiece ["index" Aeson..= (0 :: Int), "function" Aeson..= Aeson.object ["arguments" Aeson..= ("{\"city\": " :: Text)]]
                , callPiece ["index" Aeson..= (0 :: Int), "function" Aeson..= Aeson.object ["arguments" Aeson..= ("\"Paris\"}" :: Text)]]
                , finishChunk
                ]
    case rsp.rspToolCalls of
        Just [a, b] -> do
            (a.toolCallId, a.toolCallFunction.toolCallFunctionName, a.toolCallFunction.toolCallFunctionArgsUnparsed)
                @?= ("call_a", OpenAI.ToolName "get_weather", "{\"city\": \"Paris\"}")
            a.toolCallFunction.toolCallFunctionArgs @?= Just (Aeson.object ["city" Aeson..= ("Paris" :: Text)])
            (b.toolCallId, b.toolCallType) @?= ("call_b", Just "function")
        other -> assertFailure ("expected two tool calls, got " <> show (fmap length other))

noContentTest :: Assertion
noContentTest = do
    rsp <- parsed $ foldStreamChunks [chunk (Aeson.object ["tool_calls" Aeson..= [Aeson.object ["index" Aeson..= (0 :: Int), "id" Aeson..= ("x" :: Text), "function" Aeson..= Aeson.object ["name" Aeson..= ("t" :: Text), "arguments" Aeson..= ("{}" :: Text)]]]])]
    rsp.rspContent @?= Nothing

readerTest :: Assertion
readerTest = do
    let frame v = "data: " <> ByteString.toStrict (Aeson.encode v) <> "\r\n\r\n"
        body =
            ": a comment\n\n"
                <> frame (textChunk "Hel")
                <> frame (textChunk "lo, ")
                <> frame (textChunk "world")
                <> "data: [DONE]\n\n"
                <> frame (textChunk "ignored after DONE")
    -- Hand the body over in 7-byte pieces, splitting lines and JSON.
    remaining <- newIORef (Char8.unpack body)
    deltas <- newIORef []
    let readPiece = atomicModifyIORef' remaining (\s -> (drop 7 s, Char8.pack (take 7 s)))
    result <- readChatCompletionStream (\t -> modifyIORef' deltas (t :)) readPiece
    rsp <- parsed result
    rsp.rspContent @?= Just "Hello, world"
    reverse <$> readIORef deltas >>= (@?= ["Hel", "lo, ", "world"])

errorTest :: Assertion
errorTest =
    case foldStreamChunks [textChunk "partial", Aeson.object ["error" Aeson..= Aeson.object ["message" Aeson..= ("overloaded" :: Text)]]] of
        Left err -> err @?= Aeson.object ["message" Aeson..= ("overloaded" :: Text)]
        Right v -> assertFailure ("expected an error, got " <> show v)

-- | LiteLLM's answer to a request longer than the model's context.
liteLLMContextBody :: Aeson.Value
liteLLMContextBody =
    case Aeson.decodeStrict (Char8.pack raw) of
        Just v -> v
        Nothing -> error "bad fixture"
  where
    raw = "{\"error\":{\"message\":\"litellm.BadRequestError: OpenAIException - request (70024 tokens) exceeds the available context size (65536 tokens), try increasing it. Received Model Group=Qwen/Qwen4-35B-A3B\\nAvailable Model Group Fallbacks=None\",\"type\":null,\"param\":null,\"code\":\"400\"}}"

httpErrorMessageTest :: Assertion
httpErrorMessageTest = do
    OpenAI.httpErrorMessage HttpStatus.status400 liteLLMContextBody
        @?= "HTTP error: 400 Bad Request: litellm.BadRequestError: OpenAIException - request (70024 tokens) exceeds the available context size (65536 tokens), try increasing it. Received Model Group=Qwen/Qwen4-35B-A3B Available Model Group Fallbacks=None"
    OpenAI.httpErrorMessage HttpStatus.status401 (Aeson.object ["error" Aeson..= ("invalid key, sent Bearer sk-123" :: Text)])
        @?= "HTTP error: 401 Unauthorized: invalid key, sent Bearer <REDACTED>"
    OpenAI.httpErrorMessage HttpStatus.status502 (Aeson.String "<html>bad gateway</html>")
        @?= "HTTP error: 502 Bad Gateway: <html>bad gateway</html>"
    OpenAI.httpErrorMessage HttpStatus.status500 Aeson.Null @?= "HTTP error: 500 Internal Server Error"
    OpenAI.httpErrorMessage HttpStatus.status429 (Aeson.object ["error" Aeson..= Aeson.object ["message" Aeson..= ("rate limited" :: Text)]])
        @?= "HTTP error: 429 Too Many Requests: rate limited"

httpErrorBoundTest :: Assertion
httpErrorBoundTest = do
    let huge = Text.replicate 3000 "\233" -- two bytes each in UTF-8
        msg = Text.pack (OpenAI.httpErrorMessage HttpStatus.status400 (Aeson.String huge))
        kept = Text.length (Text.filter (== '\233') msg)
    kept @?= 512
    assertBool ("says it was cut: " <> show (Text.takeEnd 20 msg)) ("(truncated)" `Text.isSuffixOf` msg)
    OpenAI.httpErrorMessage HttpStatus.status400 (Aeson.object ["detail" Aeson..= ("nope" :: Text)])
        @?= "HTTP error: 400 Bad Request: {\"detail\":\"nope\"}"

overloadedRetryTest :: Assertion
overloadedRetryTest = do
    traces <- newIORef []
    let tracer = Tracer $ \t -> modifyIORef' traces (t :)
        overloaded = Aeson.object ["error" Aeson..= Aeson.object ["message" Aeson..= ("The engine is currently overloaded" :: Text), "type" Aeson..= ("engine_overloaded_error" :: Text)]]
    -- The first back-off sleeps a minute: seeing it start is enough.
    res <- timeout 300000 (OpenAI.withOverloadedRetry tracer (pure (Right (HttpStatus.status429, overloaded))))
    case res of
        Nothing -> pure ()
        Just r -> assertFailure ("expected a retry, got " <> show r)
    seen <- readIORef traces
    assertBool "backed off once" (any isBackoff seen)
  where
    isBackoff (OpenAI.OverloadedBackoff 1 _) = True
    isBackoff _ = False
