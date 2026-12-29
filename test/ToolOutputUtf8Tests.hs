{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Tool output with invalid UTF-8 (feature a7afe203).

A tool whose text output had one bad byte (a multibyte character cut by
@head -c@) used to be stored as an @application/octet-stream@ attachment and
sent to the LLM as an @image_url@ part. Text-only servers answer 500 to that,
and since the part is stored, the session could never be resumed.
-}
module ToolOutputUtf8Tests (tests) where

import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as Http
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Prod.Tracer (silent)
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), decodeMostlyText)
import System.Agents.Session.Base
import System.Agents.Session.Compat (callResultToUserToolResponse)
import System.Agents.Session.OpenAI (OpenAICompletionConfig (..), buildOpenAIPayload, mediaContentPart, mkOpenAICompletion, newRefusedImages, toolMediaContentPart)
import System.Agents.Tools.Base (CallResult (..))

tests :: TestTree
tests =
    testGroup
        "Tool output with invalid UTF-8"
        [ testGroup
            "store time"
            [ testCase "a truncated multibyte character gives text with U+FFFD" truncatedTest
            , testCase "valid UTF-8 is kept as it is" validTest
            , testCase "real binary stays an attachment" binaryStoreTest
            , testCase "a NUL byte with bad bytes is binary" nulTest
            ]
        , testGroup
            "send time"
            [ testCase "a stored octet-stream tool response has no image_url" storedOctetTest
            , testCase "a stored binary tool response becomes a placeholder" storedBinaryTest
            , testCase "octet-stream inside a mixed tool response has no image_url" mixedTest
            , testCase "other non-image types in a tool response are not images" otherTypesTest
            , testCase "an image in a tool response is still an image" imageTest
            , testCase "octet-stream is never an image, even as a user attachment" userOctetTest
            ]
        , testCase "a stored session resumes against a text-only endpoint" resumeTest
        ]

-- | Shell output cut after the first byte of a 4-byte emoji (U+1F600).
truncatedOutput :: ByteString
truncatedOutput = Text.encodeUtf8 (Text.replicate 40 "line of curl output\n") <> "\xF0"

storeBlob :: ByteString -> UserToolResponse
storeBlob bytes = callResultToUserToolResponse () (BlobToolSuccess () bytes Nothing)

truncatedTest :: Assertion
truncatedTest = case storeBlob truncatedOutput of
    TextResponse txt -> do
        assertBool "keeps the text" ("line of curl output" `Text.isInfixOf` txt)
        assertBool "ends with U+FFFD" ("\xFFFD" `Text.isSuffixOf` txt)
    other -> assertFailure ("expected a text response, got " <> show other)

validTest :: Assertion
validTest = storeBlob (Text.encodeUtf8 "caf\233 \128512") @?= TextResponse "caf\233 \128512"

-- | Mostly bytes that are not UTF-8 at all.
binaryBytes :: ByteString
binaryBytes = ByteString.pack (concat (replicate 64 [0x89, 0xFF, 0xFE, 0x80, 0xC3]))

binaryStoreTest :: Assertion
binaryStoreTest = case storeBlob binaryBytes of
    MediaResponse m -> m.mediaMimeType @?= "application/octet-stream"
    other -> assertFailure ("expected media, got " <> show other)

nulTest :: Assertion
nulTest = do
    decodeMostlyText (Text.encodeUtf8 (Text.replicate 50 "abc") <> "\x00\xF0") @?= Nothing
    case storeBlob (Text.encodeUtf8 (Text.replicate 50 "abc") <> "\x00\xF0") of
        MediaResponse _ -> pure ()
        other -> assertFailure ("expected media, got " <> show other)

-- | What sessions stored before the fix: the truncated output as octet-stream.
storedOctet :: ByteString -> MediaAttachment
storedOctet bytes =
    MediaAttachment
        { mediaMimeType = "application/octet-stream"
        , mediaBase64Data = Text.decodeUtf8 (Base64.encode bytes)
        , mediaFilename = Nothing
        }

bashCall :: LlmToolCall
bashCall =
    LlmToolCall
        ( Aeson.object
            [ "id" Aeson..= ("call_1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("bash" :: Text), "arguments" Aeson..= ("{}" :: Text)]
            ]
        )

-- | A completion resuming a session whose last turn holds @response@.
resumed :: UserToolResponse -> LlmCompletion
resumed response =
    LlmCompletion
        { completePrompt = SystemPrompt "you are a test"
        , completeTools = []
        , completeQuery = Nothing
        , completeToolResponses = [(bashCall, response)]
        , completeConversationHistory =
            [ UserTurn
                (UserTurnContent (SystemPrompt "you are a test") [] (Just (UserQuery "go" [])) [(bashCall, response)] [])
                Nothing
            ]
        , completeMedia = []
        , completeSessionId = Nothing
        , completeAfterFailure = False
        }

payloadText :: LlmCompletion -> Text
payloadText = encoded . buildOpenAIPayload "test-model" OpenAI.OpenAIv1 False

storedOctetTest :: Assertion
storedOctetTest = do
    let p = payloadText (resumed (MediaResponse (storedOctet truncatedOutput)))
    p `lacks` "image_url"
    p `lacks` "base64"
    p `contains` "line of curl output"
    p `contains` "\xFFFD"

storedBinaryTest :: Assertion
storedBinaryTest = do
    let p = payloadText (resumed (MediaResponse (storedOctet binaryBytes)))
    p `lacks` "image_url"
    p `contains` ("[binary output, " <> Text.pack (show (ByteString.length binaryBytes)) <> " bytes, not shown]")

mixedTest :: Assertion
mixedTest = do
    let p = payloadText (resumed (MixedResponse [MediaPart (storedOctet truncatedOutput), TextPart "mail arrived"]))
    p `lacks` "image_url"
    p `contains` "line of curl output"
    p `contains` "mail arrived"

otherTypesTest :: Assertion
otherTypesTest = do
    let att mime = MediaAttachment mime (Text.decodeUtf8 (Base64.encode binaryBytes)) (Just "f")
    mapM_
        (\mime -> encoded (toolMediaContentPart (att mime)) `lacks` "image_url")
        ["audio/mpeg", "application/zip", "text/plain", "video/mp4"]
    encoded (toolMediaContentPart (att "application/zip")) `contains` "[binary output, 320 bytes, application/zip, f, not shown]"

imageTest :: Assertion
imageTest = do
    let png = MediaAttachment "image/png" (Text.decodeUtf8 (Base64.encode binaryBytes)) Nothing
    encoded (toolMediaContentPart png) `contains` "\"type\":\"image_url\""
    payloadText (resumed (MediaResponse png)) `contains` "image_url"

userOctetTest :: Assertion
userOctetTest = do
    encoded (mediaContentPart (storedOctet truncatedOutput)) `lacks` "image_url"
    encoded (mediaContentPart (storedOctet binaryBytes)) `lacks` "image_url"

{- | The session-level case: a fake text-only endpoint that answers 500 to any
request with an @image_url@ part, as the real server did. Resuming a session
that stored the octet-stream response must now get an answer.
-}
resumeTest :: Assertion
resumeTest = do
    seen <- newIORef (0 :: Int)
    let app req respond = do
            body <- Wai.strictRequestBody req
            atomicModifyIORef' seen (\n -> (n + 1, ()))
            if "image_url" `ByteString.isInfixOf` LByteString.toStrict body
                then respond (Wai.responseLBS Http.status500 [(Http.hContentType, "application/json")] "{\"error\":\"image input not supported\"}")
                else respond (Wai.responseLBS Http.status200 [(Http.hContentType, "application/json")] okAnswer)
    Warp.testWithApplication (pure app) $ \port -> do
        rt <- HttpClient.newRuntime HttpClient.NoToken
        refused <- newRefusedImages
        let complete =
                mkOpenAICompletion
                    OpenAICompletionConfig
                        { cfgTracer = silent
                        , cfgRuntime = rt
                        , cfgBaseUrl = OpenAI.ApiBaseUrl ("http://127.0.0.1:" <> Text.pack (show port))
                        , cfgModelName = "text-only"
                        , cfgModelFlavor = OpenAI.OpenAIv1
                        , cfgOnTextDelta = Nothing
                        , cfgToolResultMaxBytes = Nothing
                        , cfgMaxOutputTokens = Nothing
                        , cfgSendImages = True
                        , cfgRefusedImages = refused
                        }
        (rsp, calls) <- complete (resumed (MediaResponse (storedOctet truncatedOutput)))
        rsp.responseText @?= Just "resumed"
        length calls @?= 0
        readIORef seen >>= (@?= 1)
  where
    okAnswer =
        "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"resumed\"}}]}"

encoded :: Aeson.Value -> Text
encoded = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

contains :: Text -> Text -> Assertion
contains haystack needle =
    assertBool (Text.unpack (needle <> " not in " <> Text.take 2000 haystack)) (needle `Text.isInfixOf` haystack)

lacks :: Text -> Text -> Assertion
lacks haystack needle =
    assertBool (Text.unpack (needle <> " unexpectedly in " <> Text.take 2000 haystack)) (not (needle `Text.isInfixOf` haystack))
