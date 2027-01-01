{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A cap on one tool result's size in an LLM request (feature f33b9269).

A session on a 65,536-token model went from about 52k to 72k tokens after
one tool result, and every resume failed with a 400 until the compaction
threshold was lowered. A request now carries at most @toolResultMaxBytes@ of
each tool result's text (32 KiB unless the agent says otherwise): the head
and the tail, around a line saying what was left out. The session keeps the
whole result; the cut is made when the request is built.
-}
module ToolResultCapTests (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson.Types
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

import System.Agents.Base (AgentDescription (..), defaultToolResultMaxBytes, effectiveToolResultMaxBytes)
import qualified System.Agents.Base as Base
import System.Agents.FileLoader.Template (defaultTemplateEnv, evalAgentTemplate, renderTemplateError)
import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..))
import System.Agents.Session.Base
import System.Agents.Session.OpenAI (OpenAICompletionConfig (..), buildOpenAIPayload, buildOpenAIPayloadWith, capToolResultText, mkOpenAICompletion, newRefusedImages)

tests :: TestTree
tests =
    testGroup
        "Tool result cap"
        [ testGroup
            "capToolResultText"
            [ testCase "a result within the cap is unchanged" fitsTest
            , testCase "a longer one keeps its head and tail" headTailTest
            , testCase "cuts fall on character boundaries" multibyteTest
            ]
        , testGroup
            "request"
            [ testCase "an oversized result of an earlier turn is cut in the request" historyTest
            , testCase "no cap sends the result whole" uncappedTest
            , testCase "a JSON response is cut as the text it is sent as" jsonTest
            , testCase "a text attachment is cut, an image is not" mediaTest
            , testCase "text parts of a mixed response share the cap" mixedTest
            ]
        , testGroup
            "config"
            [ testCase "JSON: unset, a value, 0, a negative value" jsonConfigTest
            , testCase "tramaj: the field reaches the agent" tramajConfigTest
            ]
        , testCase "a session holding an oversized result resumes against a size-limited endpoint" resumeTest
        ]

-------------------------------------------------------------------------------

-- | Numbered lines, so that what was kept can be told apart.
bigOutput :: Int -> Text
bigOutput n = Text.concat ["line " <> Text.pack (show i) <> " of the build log\n" | i <- [1 .. n]]

byteLength :: Text -> Int
byteLength = ByteString.length . Text.encodeUtf8

fitsTest :: Assertion
fitsTest = do
    capToolResultText 100 "short" @?= "short"
    let exact = Text.replicate 100 "a"
    capToolResultText 100 exact @?= exact

headTailTest :: Assertion
headTailTest = do
    let txt = bigOutput 10000
        capped = capToolResultText 4096 txt
    assertBool "starts with the head" ("line 1 of the build log\n" `Text.isPrefixOf` capped)
    assertBool "ends with the tail" ("line 10000 of the build log\n" `Text.isSuffixOf` capped)
    assertBool "says it was cut" ("tool result truncated" `Text.isInfixOf` capped)
    assertBool "says how big it was" (Text.pack (show (byteLength txt)) `Text.isInfixOf` capped)
    assertBool "the middle is gone" (not ("line 5000 of" `Text.isInfixOf` capped))
    assertBool ("about the cap: " <> show (byteLength capped)) (byteLength capped <= 4096 + 300)

multibyteTest :: Assertion
multibyteTest = do
    -- 3-byte and 4-byte characters: no cut may land inside one.
    let txt = Text.replicate 1000 "\233\8364\128512"
        capped = capToolResultText 1001 txt
    assertBool "no replacement character" (not ("\xFFFD" `Text.isInfixOf` capped))
    assertBool "keeps a head" ("\233\8364" `Text.isPrefixOf` capped)
    assertBool "keeps a tail" ("\128512" `Text.isSuffixOf` capped)

-------------------------------------------------------------------------------

bashCall :: LlmToolCall
bashCall =
    LlmToolCall
        ( Aeson.object
            [ "id" Aeson..= ("call_1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("bash" :: Text), "arguments" Aeson..= ("{}" :: Text)]
            ]
        )

-- | A completion whose history holds @response@ in an earlier turn.
resumed :: UserToolResponse -> LlmCompletion
resumed response =
    LlmCompletion
        { completePrompt = SystemPrompt "you are a test"
        , completeTools = []
        , completeQuery = Just (UserQuery "go on" [])
        , completeToolResponses = []
        , completeConversationHistory =
            [ UserTurn
                (UserTurnContent (SystemPrompt "you are a test") [] Nothing [(bashCall, response)] [])
                Nothing
            ]
        , completeMedia = []
        , completeSessionId = Nothing
        , completeAfterFailure = False
        }

payloadWith :: Maybe Int -> LlmCompletion -> Text
payloadWith cap = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode . buildOpenAIPayloadWith cap "test-model" OpenAI.OpenAIv1 False

historyTest :: Assertion
historyTest = do
    let txt = bigOutput 20000
        p = payloadWith (Just 8192) (resumed (TextResponse txt))
    assertBool "much smaller" (byteLength p < 8192 + 2000)
    assertBool "head" ("line 1 of the build log" `Text.isInfixOf` p)
    assertBool "tail" ("line 20000 of the build log" `Text.isInfixOf` p)
    assertBool "marker" ("tool result truncated" `Text.isInfixOf` p)

uncappedTest :: Assertion
uncappedTest = do
    let txt = bigOutput 20000
        r = resumed (TextResponse txt)
    payloadWith Nothing r @?= Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (buildOpenAIPayload "test-model" OpenAI.OpenAIv1 False r)))
    assertBool "whole" ("line 10000 of the build log" `Text.isInfixOf` payloadWith Nothing r)

jsonTest :: Assertion
jsonTest = do
    let val = Aeson.toJSON [bigOutput 5 | _ <- [1 .. 2000 :: Int]]
        p = payloadWith (Just 4096) (resumed (JsonResponse val))
    assertBool "cut" (byteLength p < 4096 + 2000)
    assertBool "marker" ("tool result truncated" `Text.isInfixOf` p)

attachment :: Text -> ByteString.ByteString -> MediaAttachment
attachment mime bytes = MediaAttachment mime (Text.decodeUtf8 (Base64.encode bytes)) (Just "out")

mediaTest :: Assertion
mediaTest = do
    let textAtt = attachment "text/plain" (Text.encodeUtf8 (bigOutput 20000))
        p = payloadWith (Just 4096) (resumed (MediaResponse textAtt))
    assertBool "text attachment cut" (byteLength p < 4096 + 2000)
    assertBool "text attachment labelled" ("Attached file out" `Text.isInfixOf` p)
    let png = attachment "image/png" (ByteString.replicate 20000 0x89)
        pImg = payloadWith (Just 4096) (resumed (MediaResponse png))
    assertBool "image kept whole" (png.mediaBase64Data `Text.isInfixOf` pImg)

mixedTest :: Assertion
mixedTest = do
    let p = payloadWith (Just 8192) (resumed (MixedResponse [TextPart (bigOutput 20000), TextPart (bigOutput 20000)]))
    assertBool ("both cut, within the cap: " <> show (byteLength p)) (byteLength p < 8192 + 2000)
    assertBool "both marked" (length (Text.breakOnAll "tool result truncated" p) == 2)

-------------------------------------------------------------------------------

agentJson :: [(Aeson.Key, Aeson.Value)] -> Aeson.Value
agentJson extra =
    Aeson.object $
        [ "slug" Aeson..= ("capped" :: Text)
        , "apiKeyId" Aeson..= ("k" :: Text)
        , "flavor" Aeson..= ("OpenAIv1" :: Text)
        , "modelUrl" Aeson..= ("http://localhost" :: Text)
        , "modelName" Aeson..= ("m" :: Text)
        , "announce" Aeson..= ("a" :: Text)
        , "systemPrompt" Aeson..= ["hi" :: Text]
        ]
            <> extra

parseAgent :: Aeson.Value -> Either String Base.Agent
parseAgent = Aeson.Types.parseEither Aeson.parseJSON

jsonConfigTest :: Assertion
jsonConfigTest = do
    fmap effectiveToolResultMaxBytes (parseAgent (agentJson [])) @?= Right (Just defaultToolResultMaxBytes)
    fmap effectiveToolResultMaxBytes (parseAgent (agentJson ["toolResultMaxBytes" Aeson..= (1000 :: Int)])) @?= Right (Just 1000)
    fmap effectiveToolResultMaxBytes (parseAgent (agentJson ["toolResultMaxBytes" Aeson..= (0 :: Int)])) @?= Right Nothing
    case parseAgent (agentJson ["toolResultMaxBytes" Aeson..= (-1 :: Int)]) of
        Left err -> assertBool err ("toolResultMaxBytes must be" `Text.isInfixOf` Text.pack err)
        Right _ -> assertFailure "a negative cap was accepted"
    -- It survives a round trip, so a stored agent keeps it.
    case parseAgent (agentJson ["toolResultMaxBytes" Aeson..= (1000 :: Int)]) of
        Right agent -> parseAgent (Aeson.toJSON agent) @?= Right agent
        Left err -> assertFailure err

tramajConfigTest :: Assertion
tramajConfigTest = do
    let src =
            Text.unlines
                [ "@a=import(\"agents\", {}).vals"
                , "$a.agent({"
                , "  slug: \"templated\", apiKeyId: \"k\", flavor: \"OpenAIv1\","
                , "  modelUrl: \"http://localhost\", modelName: \"m\", announce: \"a\","
                , "  systemPrompt: [\"hi\"],"
                , "  toolResultMaxBytes: 12000"
                , "})"
                ]
    case evalAgentTemplate defaultTemplateEnv src of
        Left e -> assertFailure (renderTemplateError e)
        Right (_, AgentDescription agent) -> do
            agent.toolResultMaxBytes @?= Just 12000
            effectiveToolResultMaxBytes agent @?= Just 12000

-------------------------------------------------------------------------------

{- | The incident: an endpoint that answers 400 to a request over its context
(here, 64 KiB of body) and a session that stored a 200 KB tool result. With
no cap every resume fails; with the default cap the resume gets an answer.
-}
resumeTest :: Assertion
resumeTest = do
    seen <- newIORef (0 :: Int)
    let app req respond = do
            body <- Wai.strictRequestBody req
            atomicModifyIORef' seen (\n -> (n + 1, ()))
            if LByteString.length body > 65536
                then respond (Wai.responseLBS Http.status400 [(Http.hContentType, "application/json")] "{\"error\":\"context length exceeded\"}")
                else respond (Wai.responseLBS Http.status200 [(Http.hContentType, "application/json")] okAnswer)
        bigSession = resumed (TextResponse (bigOutput 8000))
    assertBool "the stored result alone is over the limit" (byteLength (bigOutput 8000) > 65536)
    Warp.testWithApplication (pure app) $ \port -> do
        rt <- HttpClient.newRuntime HttpClient.NoToken
        refused <- newRefusedImages
        let complete cap =
                mkOpenAICompletion
                    OpenAICompletionConfig
                        { cfgTracer = silent
                        , cfgRuntime = rt
                        , cfgBaseUrl = OpenAI.ApiBaseUrl ("http://127.0.0.1:" <> Text.pack (show port))
                        , cfgModelName = "small-context"
                        , cfgModelFlavor = OpenAI.OpenAIv1
                        , cfgOnTextDelta = Nothing
                        , cfgToolResultMaxBytes = cap
                        , cfgMaxOutputTokens = Nothing
                        , cfgSendImages = True
                        , cfgRefusedImages = refused
                        }
        uncapped <- try (complete Nothing bigSession)
        case uncapped of
            Left (_ :: SomeException) -> pure ()
            Right _ -> assertFailure "the uncapped request was expected to be refused"
        (rsp, _) <- complete (Just defaultToolResultMaxBytes) bigSession
        rsp.responseText @?= Just "resumed"
        readIORef seen >>= (@?= 2)

okAnswer :: LByteString.ByteString
okAnswer =
    "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"resumed\"}}]}"
