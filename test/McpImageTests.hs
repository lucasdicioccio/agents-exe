{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | An image in an MCP tool's result (feature 78b2cef8): it is stored as an
image, reaches a model that takes images, and never breaks the request to one
that does not.
-}
module McpImageTests (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson.Types
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import qualified Network.HTTP.Types as Http
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Prod.Tracer (Tracer (..))
import Test.Tasty
import Test.Tasty.HUnit

import qualified System.Agents.Base as Base
import qualified System.Agents.HttpClient as HttpClient
import qualified System.Agents.LLMs.OpenAI as OpenAI
import System.Agents.MCP.ResultImages (maxResultImageBytes)
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), mediaByteSize)
import System.Agents.Session.Base
import System.Agents.Session.Compat (callResultToUserToolResponse)
import System.Agents.Session.Continue (summaryRequest)
import System.Agents.Session.OpenAI (OpenAICompletionConfig (..), mayBeOverAttachments, mayBeOverImages, mkOpenAICompletion, newRefusedImages)
import System.Agents.Tools.Base (CallResult (McpToolResult))

tests :: TestTree
tests =
    testGroup
        "MCP images"
        [ testGroup
            "stored"
            [ testCase "texts and images, in order" orderTest
            , testCase "what the result says besides its items comes first" aboutTest
            , testCase "the type is that of the bytes" sniffTest
            , testCase "an SVG or a page called an image is not one" notAnImageTest
            , testCase "a line for an image over the limit, the others stay" sizeTest
            , testCase "audio and files keep their size only" otherBytesTest
            , testCase "a stored session reads back the same" roundTripTest
            , testCase "an image weighs the same in the context whatever its size" contextTest
            , testCase "a summary gets the text of the result, not the bytes" summaryTest
            ]
        , testGroup
            "request"
            [ testCase "the model gets the image between the texts" sentTest
            , testCase "sendImages false: text only, in one string" neverTest
            , testCase "a refused image goes as text, now and later; a new one is tried" refusedTest
            , testCase "an error that is not the images' stays as it was" otherErrorTest
            , testCase "a refused attachment of a first message is an error" attachmentTest
            , testCase "going on after that failure: asked without it, and the answer says so" goOnTest
            , testCase "one bad file does not cost the model the earlier images" onlyTheNewOneTest
            , testCase "an image of an earlier message is left out of a new one's request" earlierTest
            , testCase "going on after an error that is not the image's: the same error, the image kept" goOnOtherErrorTest
            , testCase "which errors are worth a second try" errorsTest
            ]
        , testGroup
            "a refused PDF"
            [ testCase "of a first message: an error, then asked without it, with its name in the line" pdfGoOnTest
            , testCase "the images next to it stay, and the other way round" pdfAndImageTest
            , testCase "a model that takes neither: asked without both" pdfNeitherTest
            , testCase "several files, each named; a second name of a refused one too" pdfSeveralTest
            , testCase "one of an earlier message does not cost a new image, nor a new one the earlier" pdfEarlierTest
            , testCase "from a tool: text in its place, at once" pdfToolTest
            , testCase "an error that is not the file's: the same error, the file kept" pdfOtherErrorTest
            , testCase "sendImages false: the PDF is sent, and left out when refused" pdfNoImagesTest
            , testCase "which errors are worth a second try" pdfErrorsTest
            , testCase "what an answer was given without, stored and read back" leftOutStoredTest
            ]
        ]

-------------------------------------------------------------------------------

png, jpeg, svg :: ByteString
png = "\x89PNG\r\n\x1a\n" <> ByteString.replicate 40 1
jpeg = "\xff\xd8\xff\xe0" <> ByteString.replicate 40 2
svg = "<svg xmlns='http://www.w3.org/2000/svg'><script>alert(1)</script></svg>"

b64 :: ByteString -> Text
b64 = Text.decodeUtf8 . Base64.encode

text :: Text -> Aeson.Value
text t = Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= t]

image :: Text -> ByteString -> Aeson.Value
image mime bytes = Aeson.object ["type" Aeson..= ("image" :: Text), "mimeType" Aeson..= mime, "data" Aeson..= b64 bytes]

storedWith :: [Aeson.Types.Pair] -> [Aeson.Value] -> IO UserToolResponse
storedWith more items =
    case Aeson.fromJSON (Aeson.object (("content" Aeson..= items) : more)) of
        Aeson.Success r -> pure (callResultToUserToolResponse () (McpToolResult () r))
        Aeson.Error err -> assertFailure err

stored :: [Aeson.Value] -> IO UserToolResponse
stored = storedWith []

media :: Text -> ByteString -> ContentPart
media mime bytes = MediaPart (MediaAttachment mime (b64 bytes) Nothing)

has, hasNot :: Text -> Text -> Assertion
has part whole = assertBool (Text.unpack (part <> " in " <> Text.take 2000 whole)) (part `Text.isInfixOf` whole)
hasNot part whole = assertBool (Text.unpack (part <> " not in " <> Text.take 2000 whole)) (not (part `Text.isInfixOf` whole))

jsonText :: (Aeson.ToJSON a) => a -> Text
jsonText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

-------------------------------------------------------------------------------

orderTest :: Assertion
orderTest = do
    stored [text "before", text "it", image "image/png" png, text "between", image "image/jpeg" jpeg]
        >>= (@?= MixedResponse [TextPart "before\nit", media "image/png" png, TextPart "between", media "image/jpeg" jpeg])
    stored [image "image/png" png] >>= (@?= MixedResponse [media "image/png" png])
    stored [image "image/png" png, Aeson.object ["type" Aeson..= ("resource_link" :: Text), "uri" Aeson..= ("file:///b" :: Text)]] >>= \case
        MixedResponse [MediaPart _, TextPart link] -> has "file:///b" link
        other -> assertFailure (show other)

aboutTest :: Assertion
aboutTest = do
    storedWith ["isError" Aeson..= True] [text "crashed", image "image/png" png]
        >>= (@?= MixedResponse [TextPart "{\"isError\":true}\ncrashed", media "image/png" png])
    storedWith ["isError" Aeson..= False] [image "image/png" png] >>= (@?= MixedResponse [media "image/png" png])
    storedWith ["structuredContent" Aeson..= Aeson.object ["w" Aeson..= (3 :: Int)]] [image "image/png" png]
        >>= (@?= MixedResponse [TextPart "{\"structuredContent\":{\"w\":3}}", media "image/png" png])
    storedWith ["structuredContent" Aeson..= Aeson.object ["w" Aeson..= (3 :: Int)]] [text "w is 3", image "image/png" png]
        >>= (@?= MixedResponse [TextPart "w is 3", media "image/png" png])

sniffTest :: Assertion
sniffTest = do
    stored [image "image/png" jpeg] >>= (@?= MixedResponse [media "image/jpeg" jpeg])
    stored [image "image/webp" ("RIFF\0\0\0\0WEBPVP8 " <> png)] >>= (@?= MixedResponse [media "image/webp" ("RIFF\0\0\0\0WEBPVP8 " <> png)])
    stored [image "image/gif" "GIF89a..."] >>= (@?= MixedResponse [media "image/gif" "GIF89a..."])

notAnImageTest :: Assertion
notAnImageTest = do
    stored [text "see", image "image/svg+xml" svg] >>= \case
        r@(JsonResponse _) -> do
            has "declared image/svg+xml, its bytes are not a PNG, JPEG, GIF or WebP image" (jsonText r)
            hasNot (b64 svg) (jsonText r)
        other -> assertFailure (show other)
    stored [image "image/png" png, image "image/png" "<html><script>alert(1)</script></html>"] >>= \case
        MixedResponse [MediaPart _, TextPart line] -> line @?= "[image left out: declared image/png, its bytes are not a PNG, JPEG, GIF or WebP image]"
        other -> assertFailure (show other)
    case Aeson.fromJSON (Aeson.object ["content" Aeson..= [Aeson.object ["type" Aeson..= ("image" :: Text), "mimeType" Aeson..= ("image/png" :: Text), "data" Aeson..= ("%%%%" :: Text)]]]) of
        Aeson.Success r -> has "its data is not base64" (jsonText (callResultToUserToolResponse () (McpToolResult () r)))
        Aeson.Error err -> assertFailure err

sizeTest :: Assertion
sizeTest = do
    let big n = png <> ByteString.replicate (n - ByteString.length png) 7
        fits = big maxResultImageBytes
    stored [image "image/png" fits] >>= (@?= MixedResponse [media "image/png" fits])
    stored [image "image/png" png, image "image/png" (big (maxResultImageBytes + 1))]
        >>= (@?= MixedResponse [media "image/png" png, TextPart "[image left out: declared image/png, over 5 MB]"])
    stored (replicate 5 (image "image/png" fits)) >>= \case
        MixedResponse parts -> do
            length [() | MediaPart _ <- parts] @?= 4
            last parts @?= TextPart "[image left out: declared image/png, the images of this result are over 20 MB together]"
        other -> assertFailure (take 200 (show other))

otherBytesTest :: Assertion
otherBytesTest =
    stored
        [ image "image/png" png
        , Aeson.object ["type" Aeson..= ("audio" :: Text), "mimeType" Aeson..= ("audio/wav" :: Text), "data" Aeson..= ("c25k" :: Text)]
        , Aeson.object ["type" Aeson..= ("resource" :: Text), "resource" Aeson..= Aeson.object ["uri" Aeson..= ("file:///a.png" :: Text), "blob" Aeson..= b64 jpeg]]
        ]
        >>= \case
            MixedResponse [MediaPart _, TextPart rest] -> do
                has "(4 base64 characters left out)" rest
                has "file:///a.png" rest
                hasNot (b64 jpeg) rest
            other -> assertFailure (show other)

roundTripTest :: Assertion
roundTripTest = do
    r <- stored [text "see", image "image/png" png]
    Aeson.eitherDecode (Aeson.encode r) @?= Right r

contextTest :: Assertion
contextTest = do
    small <- stored [text "see", image "image/png" (png <> ByteString.replicate 20000 0)]
    large <- stored [text "see", image "image/png" (png <> ByteString.replicate 4000000 0)]
    let total r = sessionTotalBytes (sessionWith r)
    total small @?= total large
    assertBool (show (total large)) (total large < 10000)

summaryTest :: Assertion
summaryTest = do
    r <- stored [text "the chart of May", image "image/png" png]
    let request = summaryRequest Nothing (sessionWith r)
    has "the chart of May" request
    has "[attached image/png, 48 bytes]" request
    mediaByteSize (MediaAttachment "image/png" (b64 png) Nothing) @?= ByteString.length png

-------------------------------------------------------------------------------

call :: LlmToolCall
call =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= ("call_1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("mcp_browser_shot" :: Text), "arguments" Aeson..= ("{}" :: Text)]
            ]

turnWith :: UserToolResponse -> Turn
turnWith r = UserTurn (UserTurnContent (SystemPrompt "a test") [] (Just (UserQuery "go" [])) [(call, r)] []) Nothing

sessionWith :: UserToolResponse -> Session
sessionWith r = Session [turnWith r] (SessionId UUID.nil) Nothing (TurnId UUID.nil) (Just 2) Nothing 0 Nothing

completionOf :: [UserToolResponse] -> LlmCompletion
completionOf rs =
    LlmCompletion
        { completePrompt = SystemPrompt "a test"
        , completeTools = []
        , completeQuery = Nothing
        , completeToolResponses = []
        , completeConversationHistory = map turnWith rs
        , completeMedia = []
        , completeSessionId = Nothing
        , completeAfterFailure = False
        }

data Seen = Seen {seenBodies :: [Text], seenAnswers :: [Either Text Text], seenRefusals :: [Int], seenLeftOut :: [Maybe ImagesLeftOut]}

{- | Complete each request in turn, with one completion function, against a
model that answers a body by the given rule. What it received, the answers,
and the refusals traced.
-}
asking :: Bool -> (Text -> (Http.Status, LByteString.ByteString)) -> [LlmCompletion] -> IO Seen
asking sendImages rule completions = do
    bodies <- newIORef []
    refusals <- newIORef []
    leftOut <- newIORef []
    refused <- newRefusedImages
    let app req respond = do
            body <- Text.decodeUtf8 . LByteString.toStrict <$> Wai.strictRequestBody req
            modifyIORef' bodies (body :)
            let (status, answer) = rule body
            respond (Wai.responseLBS status [(Http.hContentType, "application/json")] answer)
    answers <- Warp.testWithApplication (pure app) $ \port -> do
        rt <- HttpClient.newRuntime HttpClient.NoToken
        let complete =
                mkOpenAICompletion
                    OpenAICompletionConfig
                        { cfgTracer = Tracer $ \case
                            OpenAI.ImagesRefused n files _ -> modifyIORef' refusals (n + files :)
                            _ -> pure ()
                        , cfgRuntime = rt
                        , cfgBaseUrl = OpenAI.ApiBaseUrl ("http://127.0.0.1:" <> Text.pack (show port))
                        , cfgModelName = "m"
                        , cfgModelFlavor = OpenAI.OpenAIv1
                        , cfgOnTextDelta = Nothing
                        , cfgToolResultMaxBytes = Just 32768
                        , cfgMaxOutputTokens = Nothing
                        , cfgSendImages = sendImages
                        , cfgRefusedImages = refused
                        }
        mapM
            ( \c ->
                try (complete c) >>= \case
                    Left (e :: SomeException) -> pure (Left (Text.pack (show e)))
                    Right (rsp, _) -> do
                        modifyIORef' leftOut (imagesLeftOut rsp :)
                        pure (Right (maybe "" id rsp.responseText))
            )
            completions
    Seen <$> (reverse <$> readIORef bodies) <*> pure answers <*> (reverse <$> readIORef refusals) <*> (reverse <$> readIORef leftOut)

okAnswer :: (Http.Status, LByteString.ByteString)
okAnswer = (Http.status200, "{\"id\":\"x\",\"object\":\"chat.completion\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}")

-- | A model that takes no images.
textOnly :: Text -> (Http.Status, LByteString.ByteString)
textOnly body
    | "image_url" `Text.isInfixOf` body = (Http.status500, "{\"error\":{\"message\":\"image input is not supported - hint: you may need to provide the mmproj\"}}")
    | otherwise = okAnswer

sentTest :: Assertion
sentTest = do
    r <- stored [text "before", image "image/png" png, text "after"]
    seen <- asking True (const okAnswer) [completionOf [r]]
    case seen.seenBodies of
        [body] ->
            has
                ( "\"content\":[{\"text\":\"before\",\"type\":\"text\"},{\"image_url\":{\"url\":\"data:image/png;base64,"
                    <> b64 png
                    <> "\"},\"type\":\"image_url\"},{\"text\":\"after\",\"type\":\"text\"}],\"role\":\"tool\""
                )
                body
        other -> assertFailure (show other)

neverTest :: Assertion
neverTest = do
    r <- stored [text "before", image "image/png" png, text "after"]
    seen <- asking False textOnly [completionOf [r]]
    seen.seenAnswers @?= [Right "ok"]
    case seen.seenBodies of
        [body] -> has "\"content\":\"before\\n[an image you can't see: image/png, 48 bytes; this model did not take it]\\nafter\",\"role\":\"tool\"" body
        other -> assertFailure (show other)

refusedTest :: Assertion
refusedTest = do
    a <- stored [text "a", image "image/png" png]
    b <- stored [text "b", image "image/jpeg" jpeg]
    seen <- asking True textOnly [completionOf [a], completionOf [a], completionOf [b, a]]
    seen.seenAnswers @?= [Right "ok", Right "ok", Right "ok"]
    seen.seenRefusals @?= [1, 1]
    -- asked and refused, asked again; then not tried; then only the new one
    map (Text.count "image_url\":{") seen.seenBodies @?= [1, 0, 0, 1, 0]

otherErrorTest :: Assertion
otherErrorTest = do
    r <- stored [image "image/png" png]
    seen <- asking True (const (Http.status400, "{\"error\":\"no such model\"}")) [completionOf [r], completionOf [r]]
    mapM_ (either (has "no such model") (assertFailure . Text.unpack)) seen.seenAnswers
    -- the image is not held refused for it
    map (Text.count "image_url\":{") seen.seenBodies @?= [1, 0, 1, 0]
    limited <- asking True (const (Http.status401, "{\"error\":\"bad key for image model\"}")) [completionOf [r]]
    length limited.seenBodies @?= 1

attachmentTest :: Assertion
attachmentTest = do
    let query = (completionOf []){completeQuery = Just (UserQuery "what is this" [MediaAttachment "image/png" (b64 png) Nothing])}
    seen <- asking True textOnly [query]
    length seen.seenBodies @?= 1
    mapM_ (either (has "image input is not supported") (assertFailure . Text.unpack)) seen.seenAnswers

-- | A message with one image.
attached :: ByteString -> LlmCompletion
attached bytes = (completionOf []){completeQuery = Just (UserQuery "what is this" [MediaAttachment "image/png" (b64 bytes) Nothing])}

answered :: Text -> Turn
answered t = LlmTurn (LlmTurnContent (LlmResponse (Just t) Nothing (Aeson.object ["choices" Aeson..= [Aeson.object ["index" Aeson..= (0 :: Int), "finish_reason" Aeson..= ("stop" :: Text), "message" Aeson..= Aeson.object ["role" Aeson..= ("assistant" :: Text), "content" Aeson..= t]]], "id" Aeson..= ("x" :: Text), "object" Aeson..= ("chat.completion" :: Text)]) Nothing) []) Nothing

asked :: LlmCompletion -> Turn
asked c = UserTurn (UserTurnContent c.completePrompt [] c.completeQuery [] []) Nothing

goOnTest :: Assertion
goOnTest = do
    let again = (attached png){completeAfterFailure = True}
    seen <- asking True textOnly [attached png, again, attached png]
    map (either (const "failed") id) seen.seenAnswers @?= ["failed", "ok", "ok"]
    -- refused; tried again and then without; attached once more: not tried
    map (Text.count "image_url\":{") seen.seenBodies @?= [1, 1, 0, 0]
    has "[an image you can't see: image/png, 48 bytes; this model did not take it]" (seen.seenBodies !! 2)
    case seen.seenLeftOut of
        [Just now, Just later] -> do
            now.iloImages @?= ["image/png, 48 bytes"]
            has "image input is not supported" (maybe "" id now.iloReason)
            has "Answered without 1 image (image/png, 48 bytes)" (imagesLeftOutText now)
            later @?= ImagesLeftOut ["image/png, 48 bytes"] [] Nothing
        other -> assertFailure (show other)

onlyTheNewOneTest :: Assertion
onlyTheNewOneTest = do
    let bad = png <> "bad"
        rule body
            | b64 bad `Text.isInfixOf` body = (Http.status400, "{\"error\":\"could not process image\"}")
            | otherwise = okAnswer
        next = (attached bad){completeConversationHistory = [answered "a png", asked (attached png)], completeAfterFailure = True}
    seen <- asking True rule [next]
    seen.seenAnswers @?= [Right "ok"]
    map (Text.count "image_url\":{") seen.seenBodies @?= [2, 1]
    map (fmap (length . iloImages)) seen.seenLeftOut @?= [Just 1]
    -- a model that takes none: then all of them
    none <- asking True textOnly [next]
    none.seenAnswers @?= [Right "ok"]
    map (Text.count "image_url\":{") none.seenBodies @?= [2, 1, 0]

earlierTest :: Assertion
earlierTest = do
    let next = (completionOf []){completeQuery = Just (UserQuery "thanks" []), completeConversationHistory = [answered "no idea", asked (attached png)]}
    seen <- asking True textOnly [next, next]
    seen.seenAnswers @?= [Right "ok", Right "ok"]
    map (Text.count "image_url\":{") seen.seenBodies @?= [1, 0, 0]
    -- said once, not at each later answer
    map (fmap (length . iloImages)) seen.seenLeftOut @?= [Just 1, Nothing]

goOnOtherErrorTest :: Assertion
goOnOtherErrorTest = do
    let again = (attached png){completeAfterFailure = True}
        failing status err = do
            seen <- asking True (const (status, "{\"error\":\"" <> err <> "\"}")) [again, again]
            mapM_ (either (has (Text.decodeUtf8 (LByteString.toStrict err))) (assertFailure . Text.unpack)) seen.seenAnswers
            pure (map (Text.count "image_url\":{") seen.seenBodies)
    failing Http.status400 "no such model" >>= (@?= [1, 0, 1, 0])
    failing Http.status401 "bad key for image model" >>= (@?= [1, 1])
    failing Http.status403 "image" >>= (@?= [1, 1])
    failing Http.status503 "image service down" >>= (@?= [1, 1])
    failing Http.status500 "could not provision" >>= (@?= [1, 1])

errorsTest :: Assertion
errorsTest = do
    mapM_
        (\e -> assertBool e (mayBeOverImages e))
        [ "HTTP error: 400 Bad Request: messages[3]: invalid type: sequence, expected a string"
        , "HTTP error: 404 Not Found: No endpoints found that support image input"
        , "HTTP error: 413 Payload Too Large"
        , "HTTP error: 500 Internal Server Error: image input is not supported"
        ]
    mapM_
        (\e -> assertBool e (not (mayBeOverImages e)))
        [ "HTTP error: 401 Unauthorized: image"
        , "HTTP error: 429 Too Many Requests: images per minute"
        , "HTTP error: 500 Internal Server Error"
        , "HTTP error: 500 Internal Server Error: failed to provision a worker"
        , "HTTP error: 502 Bad Gateway: image"
        , "HTTP error: 503 Service Unavailable: no server for image input"
        , "HTTP error: 404 Not Found: model"
        , "connection refused"
        ]
    fmap Base.sendImages (Aeson.eitherDecode agent) @?= Right (Just False)
  where
    agent = "{\"slug\":\"a\",\"apiKeyId\":\"\",\"flavor\":\"OpenAIv1\",\"modelUrl\":\"u\",\"modelName\":\"m\",\"announce\":\"\",\"systemPrompt\":[],\"toolDirectory\":\"t\",\"sendImages\":false}"

-------------------------------------------------------------------------------
-- PDFs, which go as file parts
-------------------------------------------------------------------------------

pdf :: ByteString -> Text -> MediaAttachment
pdf bytes name = MediaAttachment "application/pdf" (b64 ("%PDF-1.4 " <> bytes)) (Just name)

pngFile :: ByteString -> MediaAttachment
pngFile more = MediaAttachment "image/png" (b64 (png <> more)) Nothing

attaching :: [MediaAttachment] -> LlmCompletion
attaching media = (completionOf []){completeQuery = Just (UserQuery "what is this" media)}

goingOn :: LlmCompletion -> LlmCompletion
goingOn c = c{completeAfterFailure = True}

-- | A model that takes images and no PDF.
noPdf :: Text -> (Http.Status, LByteString.ByteString)
noPdf body
    | "\"file_data\"" `Text.isInfixOf` body = (Http.status400, "{\"error\":{\"message\":\"unsupported content part\"}}")
    | otherwise = okAnswer

-- | A model that takes text only.
neither :: Text -> (Http.Status, LByteString.ByteString)
neither body
    | "\"image_url\":{" `Text.isInfixOf` body = (Http.status400, "{\"error\":{\"message\":\"expected a string\"}}")
    | otherwise = noPdf body

-- | How many images and files each request held.
held :: Seen -> [(Int, Int)]
held seen = [(Text.count "\"image_url\":{" b, Text.count "\"file_data\":" b) | b <- seen.seenBodies]

-- | What each answer was given without.
without :: Seen -> [Maybe ([Text], [Text])]
without seen = map (fmap (\l -> (l.iloImages, l.iloFiles))) seen.seenLeftOut

pdfGoOnTest :: Assertion
pdfGoOnTest = do
    let c = attaching [pdf "a" "report.pdf"]
    seen <- asking True noPdf [c, goingOn c, c]
    map (either (const "failed") id) seen.seenAnswers @?= ["failed", "ok", "ok"]
    held seen @?= [(0, 1), (0, 1), (0, 0), (0, 0)]
    mapM_ (has "[a file you can't see: report.pdf, application/pdf, 10 bytes; this model did not take it]") (drop 2 seen.seenBodies)
    without seen @?= [Just ([], ["report.pdf, application/pdf, 10 bytes"]), Just ([], ["report.pdf, application/pdf, 10 bytes"])]
    case seen.seenLeftOut of
        Just now : _ -> do
            has "Answered without 1 file (report.pdf, application/pdf, 10 bytes): the model did not take it: " (imagesLeftOutText now)
            has "unsupported content part" (imagesLeftOutText now)
        other -> assertFailure (show other)

pdfAndImageTest :: Assertion
pdfAndImageTest = do
    let c = goingOn (attaching [pngFile "", pdf "a" "a.pdf"])
    seen <- asking True noPdf [c, c]
    seen.seenAnswers @?= [Right "ok", Right "ok"]
    held seen @?= [(1, 1), (1, 0), (1, 0)]
    map (fmap fst) (without seen) @?= [Just [], Just []]
    seen.seenRefusals @?= [2]
    -- the image is the bad one: the PDF stays
    images <- asking True textOnly [c]
    held images @?= [(1, 1), (1, 0), (0, 1)]
    without images @?= [Just (["image/png, 48 bytes"], [])]

pdfNeitherTest :: Assertion
pdfNeitherTest = do
    seen <- asking True neither [goingOn (attaching [pngFile "", pdf "a" "a.pdf"])]
    seen.seenAnswers @?= [Right "ok"]
    held seen @?= [(1, 1), (1, 0), (0, 1), (0, 0)]
    map (fmap (Text.takeWhile (/= ':') . imagesLeftOutText)) seen.seenLeftOut
        @?= [Just "Answered without 1 image and 1 file (image/png, 48 bytes; a.pdf, application/pdf, 10 bytes)"]

pdfSeveralTest :: Assertion
pdfSeveralTest = do
    seen <- asking True noPdf [goingOn (attaching [pdf "a" "a.pdf", pdf "bb" "b.pdf"]), attaching [pdf "a" "copy.pdf"]]
    seen.seenAnswers @?= [Right "ok", Right "ok"]
    held seen @?= [(0, 2), (0, 0), (0, 0)]
    without seen @?= [Just ([], ["a.pdf, application/pdf, 10 bytes", "b.pdf, application/pdf, 11 bytes"]), Just ([], ["copy.pdf, application/pdf, 10 bytes"])]

pdfEarlierTest :: Assertion
pdfEarlierTest = do
    let after media old = goingOn (attaching media){completeConversationHistory = [answered "seen", asked (attaching old)]}
    thanks <- asking True noPdf [(attaching []){completeConversationHistory = [answered "no idea", asked (attaching [pdf "a" "a.pdf"])]}]
    (thanks.seenAnswers, held thanks) @?= ([Right "ok"], [(0, 1), (0, 0)])
    newImage <- asking True noPdf [after [pngFile ""] [pdf "a" "a.pdf"]]
    (newImage.seenAnswers, held newImage) @?= ([Right "ok"], [(1, 1), (0, 1), (1, 0)])
    newPdf <- asking True noPdf [after [pdf "a" "a.pdf"] [pngFile ""]]
    (newPdf.seenAnswers, held newPdf) @?= ([Right "ok"], [(1, 1), (1, 0)])
    -- one damaged PDF, a model that takes them
    let damaged body
            | b64 "%PDF-1.4 bad" `Text.isInfixOf` body = (Http.status400, "{\"error\":\"could not read the document\"}")
            | otherwise = okAnswer
    bad <- asking True damaged [after [pdf "bad" "bad.pdf"] [pdf "a" "a.pdf"]]
    (bad.seenAnswers, held bad) @?= ([Right "ok"], [(0, 2), (0, 1)])
    without bad @?= [Just ([], ["bad.pdf, application/pdf, 12 bytes"])]

pdfToolTest :: Assertion
pdfToolTest = do
    seen <- asking True noPdf [completionOf [MediaResponse (pdf "a" "a.pdf")], completionOf [MixedResponse [TextPart "before", MediaPart (pdf "a" "a.pdf")]]]
    seen.seenAnswers @?= [Right "ok", Right "ok"]
    held seen @?= [(0, 1), (0, 0), (0, 0)]
    has "\"content\":\"[a file you can't see: a.pdf, application/pdf, 10 bytes; this model did not take it]\",\"role\":\"tool\"" (seen.seenBodies !! 1)
    has "\"content\":\"before\\n[a file you can't see: a.pdf" (seen.seenBodies !! 2)

pdfOtherErrorTest :: Assertion
pdfOtherErrorTest = do
    let c = goingOn (attaching [pdf "a" "a.pdf"])
        failing status err = do
            seen <- asking True (const (status, "{\"error\":\"" <> err <> "\"}")) [c, c]
            mapM_ (either (has (Text.decodeUtf8 (LByteString.toStrict err))) (assertFailure . Text.unpack)) seen.seenAnswers
            pure (held seen)
    failing Http.status400 "no such model" >>= (@?= [(0, 1), (0, 0), (0, 1), (0, 0)])
    failing Http.status401 "bad key for pdf" >>= (@?= [(0, 1), (0, 1)])
    failing Http.status403 "pdf" >>= (@?= [(0, 1), (0, 1)])
    failing Http.status503 "pdf service down" >>= (@?= [(0, 1), (0, 1)])
    failing Http.status500 "could not open file" >>= (@?= [(0, 1), (0, 1)])

pdfNoImagesTest :: Assertion
pdfNoImagesTest = do
    let c = goingOn (attaching [pngFile "", pdf "a" "a.pdf"])
    taken <- asking False (const okAnswer) [c]
    (held taken, without taken) @?= ([(0, 1)], [Nothing])
    seen <- asking False noPdf [c]
    held seen @?= [(0, 1), (0, 0)]
    map (fmap fst) (without seen) @?= [Just []]

pdfErrorsTest :: Assertion
pdfErrorsTest = do
    mapM_
        (\e -> (e, mayBeOverAttachments True e, mayBeOverAttachments False e) @?= (e, True, False))
        [ "HTTP error: 404 Not Found: No endpoints found that support file input"
        , "HTTP error: 500 Internal Server Error: unsupported content[].type"
        , "HTTP error: 500 Internal Server Error: this model does not read PDFs"
        ]
    mapM_
        (\e -> assertBool e (not (mayBeOverAttachments True e)))
        [ "HTTP error: 401 Unauthorized: pdf"
        , "HTTP error: 429 Too Many Requests: file input"
        , "HTTP error: 500 Internal Server Error: cannot open model file"
        , "HTTP error: 503 Service Unavailable: no server for file input"
        , "connection refused"
        ]

leftOutStoredTest :: Assertion
leftOutStoredTest = do
    let left = ImagesLeftOut ["image/png, 48 bytes"] ["a.pdf, application/pdf, 10 bytes"] (Just "no")
    Aeson.decode (Aeson.encode left) @?= Just left
    -- as an earlier version stored it, and as it goes on being stored without files
    let old = ImagesLeftOut ["image/png, 48 bytes"] [] Nothing
    Aeson.toJSON old @?= Aeson.object ["images" Aeson..= ["image/png, 48 bytes" :: Text]]
    Aeson.decode "{\"images\":[\"image/png, 48 bytes\"]}" @?= Just old
