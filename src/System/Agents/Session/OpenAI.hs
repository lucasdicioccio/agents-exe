{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

module System.Agents.Session.OpenAI where

import Control.Exception (Exception, handle, throwIO)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Bifunctor (first)
import Data.Char (isAlpha)
import Data.Foldable (toList)
import Data.Hashable (hash)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (nub, partition)
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID

import Prod.Tracer (Tracer, runTracer)
import System.Agents.FailureCause (FailureCause (..), FailureCode (..), LlmCallFailed (..), causeOfText, failureCause)
import qualified System.Agents.HttpClient as HttpClient
import System.Agents.HttpClient.Failure (HttpFailed (..), HttpFailedAt (..))
import qualified System.Agents.LLMs.OpenAI as OpenAI

import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), byteSizeText, decodeMostlyText, mediaByteSize, presentedImageForModel, presentedModelText)
import System.Agents.Session.Base
import System.Agents.Session.Step (partialTurnForLlm)
import System.Agents.ToolSchema

-------------------------------------------------------------------------------

-- | Configuration for OpenAI-based completion
data OpenAICompletionConfig = OpenAICompletionConfig
    { cfgTracer :: Tracer IO OpenAI.Trace
    , cfgRuntime :: HttpClient.Runtime
    , cfgBaseUrl :: OpenAI.ApiBaseUrl
    , cfgModelName :: Text
    , cfgModelFlavor :: OpenAI.ModelFlavor
    , cfgOnTextDelta :: Maybe (Text -> IO ())
    {- ^ When set, the completion is streamed and each piece of the answer's
    text is passed here as it arrives.
    -}
    , cfgToolResultMaxBytes :: Maybe Int
    {- ^ The cap on one tool result's text in the request
    ('capToolResultText'); 'Nothing' sends results whole. The agent's
    @toolResultMaxBytes@ ('System.Agents.Base.effectiveToolResultMaxBytes').
    -}
    , cfgMaxOutputTokens :: Maybe Int
    -- ^ What one completion may write (@runLimits.maxOutputTokens@), when limited ('withMaxOutputTokens').
    , cfgSendImages :: Bool
    -- ^ The agent's @sendImages@: 'False' puts a text in place of every image ('withoutAttachments').
    , cfgRefusedImages :: RefusedImages
    -- ^ The images and files the provider refused so far, which are not sent again.
    }

{- | The images and files (PDFs) a provider refused a request over, by a hash of
their data URL.

Kept per attachment and not as "this model takes no images": a provider also
refuses a single damaged or oversized one, and the next image must still get
its chance. In this process only: after a restart the first request finds out
again.
-}
newtype RefusedImages = RefusedImages (IORef (Set Int))

newRefusedImages :: IO RefusedImages
newRefusedImages = RefusedImages <$> newIORef Set.empty

{- | Creates a completion function that uses OpenAI's API via callLLMPayload.
This function converts the LlmCompletion into an OpenAI-compatible payload,
calls the LLM, and parses the response into LlmResponse and [LlmToolCall].
-}

{- | One attachment, as an OpenAI content part.

A PDF travels as a @file@ part and an image as an @image_url@ part. Anything
else used to be sent as an image too, which providers reject outright
(@invalid image input@), so a text attachment could never work. Text is now
inlined as a @text@ part instead, labelled with its filename so the model can
tell it from the prompt.

Only content that really is text is inlined: the MIME type must say so and
the bytes must decode as UTF-8. Whatever is left over keeps the old
behaviour, since some providers do accept audio and video that way, with one
exception: @application/octet-stream@ says nothing about what the bytes are,
so it is never sent as an image (text-only servers answer 500 to that, and a
session holding such a part could never be resumed). It goes through
'unshowableMediaPart' instead.
-}
mediaContentPart :: MediaAttachment -> Aeson.Value
mediaContentPart media
    | mediaMime media == "application/octet-stream" = unshowableMediaPart media
    | otherwise = mediaContentPartWith asImage media
  where
    asImage =
        Aeson.object
            [ "type" .= ("image_url" :: Text)
            , "image_url" .= Aeson.object ["url" .= mediaDataUrl media]
            ]

{- | One attachment of a tool response, as an OpenAI content part.

Stricter than 'mediaContentPart': a tool response only sends a PDF as a file,
an image as an image and text as text. Anything else (@application/octet-stream@,
audio, an archive, bytes mislabelled as text) goes through
'unshowableMediaPart': text when the bytes are mostly text, a short
placeholder otherwise. This is what lets a session that stored such a
response (before tool output was decoded leniently) be resumed.
-}
toolMediaContentPart :: MediaAttachment -> Aeson.Value
toolMediaContentPart media
    | "image/" `Text.isPrefixOf` mediaMime media
    , not ("+xml" `Text.isSuffixOf` mediaMime media) =
        mediaContentPart media
    | otherwise = mediaContentPartWith (unshowableMediaPart media) media

{- | An attachment that can't be shown as itself: its bytes as a text part
when they are mostly text (bad bytes become U+FFFD), else a one-line
placeholder saying how big it was.
-}
unshowableMediaPart :: MediaAttachment -> Aeson.Value
unshowableMediaPart media =
    Aeson.object
        [ "type" .= ("text" :: Text)
        , "text" .= unshowableMediaText media
        ]

-- | The text 'unshowableMediaPart' sends.
unshowableMediaText :: MediaAttachment -> Text
unshowableMediaText media = case Base64.decode (Text.encodeUtf8 media.mediaBase64Data) of
    Left _ -> placeholder Nothing
    Right bytes -> case decodeMostlyText bytes of
        Just txt -> label <> txt
        Nothing -> placeholder (Just (ByteString.length bytes))
  where
    mime = mediaMime media
    label = case media.mediaFilename of
        Nothing -> ""
        Just fname -> "Attached file " <> fname <> " (" <> mime <> "):\n"
    placeholder :: Maybe Int -> Text
    placeholder mlen =
        "[binary output"
            <> maybe "" (\n -> ", " <> Text.pack (show n) <> " bytes") mlen
            <> (if mime == "application/octet-stream" then "" else ", " <> mime)
            <> maybe "" (\fname -> ", " <> fname) media.mediaFilename
            <> ", not shown]"

-- | The MIME type alone, lower-cased, without any "; charset=..." that follows it.
mediaMime :: MediaAttachment -> Text
mediaMime media = Text.toLower (Text.strip (Text.takeWhile (/= ';') media.mediaMimeType))

mediaDataUrl :: MediaAttachment -> Text
mediaDataUrl media = "data:" <> media.mediaMimeType <> ";base64," <> media.mediaBase64Data

{- | A PDF as a file part, text as a text part, and anything else as the
given fallback part.
-}
mediaContentPartWith :: Aeson.Value -> MediaAttachment -> Aeson.Value
mediaContentPartWith fallback media
    | isPdf =
        Aeson.object
            [ "type" .= ("file" :: Text)
            , "file"
                .= Aeson.object
                    [ "filename" .= maybe "document.pdf" id media.mediaFilename
                    , "file_data" .= dataUrl
                    ]
            ]
    | Just contents <- inlinableText =
        Aeson.object
            [ "type" .= ("text" :: Text)
            , "text" .= (label <> contents)
            ]
    | otherwise = fallback
  where
    dataUrl = mediaDataUrl media
    mime = mediaMime media
    isPdf = mime == "application/pdf"
    label =
        "Attached file "
            <> maybe "(unnamed)" id media.mediaFilename
            <> " ("
            <> mime
            <> "):\n"
    isTextual =
        "text/" `Text.isPrefixOf` mime
            || "+json" `Text.isSuffixOf` mime
            || "+xml" `Text.isSuffixOf` mime
            || mime
                `elem` [ "application/json"
                       , "application/xml"
                       , "application/javascript"
                       , "application/x-ndjson"
                       , "application/yaml"
                       , "application/x-yaml"
                       , "application/toml"
                       , "application/sql"
                       ]
    inlinableText
        | not isTextual = Nothing
        | otherwise = case Base64.decode (Text.encodeUtf8 media.mediaBase64Data) of
            Left _ -> Nothing
            Right bytes -> either (const Nothing) Just (Text.decodeUtf8' bytes)

{- | A request refused over the images and files the user has just attached, as
far as one can tell ('mayBeOverAttachments'): how many images, how many files,
and the error. It shows as the 'userError' any other failed request is.
-}
data RefusedWithImages = RefusedWithImages Int Int Text

instance Show RefusedWithImages where
    show (RefusedWithImages _ _ err) = "user error (" ++ Text.unpack err ++ ")"

instance Exception RefusedWithImages

mkOpenAICompletion :: OpenAICompletionConfig -> (LlmCompletion -> IO (LlmResponse, [LlmToolCall]))
mkOpenAICompletion config completion = do
    let RefusedImages refusedRef = config.cfgRefusedImages
    refused <- readIORef refusedRef
    let whole = maybe id (withMaxOutputTokens config.cfgBaseUrl) config.cfgMaxOutputTokens $ buildOpenAIPayloadWith config.cfgToolResultMaxBytes config.cfgModelName config.cfgModelFlavor (isJust config.cfgOnTextDelta) completion
        neverSent a = not config.cfgSendImages && isImage a
        payload = withoutAttachments (\a -> neverSent a || attachmentKey a `Set.member` refused) whole
        sent = payloadAttachments payload
        new = latestAttachments payload
        keys = Set.fromList . map attachmentKey
        mayBeOver = mayBeOverAttachments (any (not . isImage) sent)
        -- An attachment the user has just sent, in a session without tool
        -- calls: its refusal is for them to see. Once they have seen it and
        -- go on ('completeAfterFailure'), or when the refused ones are of
        -- earlier messages, the model is asked without them.
        goesOn = hasToolMessage payload || completion.completeAfterFailure || null new
        -- First only what was not there for the last answer, and of that one
        -- kind before both: one bad file must not cost the model the others,
        -- and a model that takes images may take no PDF.
        attempts = filter (not . Set.null) . nub $ map keys (concat [[filter (not . isImage) as, filter isImage as, as] | as <- [new, sent]])

        -- Ask without each of these sets in turn, until one is accepted.
        askWithout err [] = pure (Left err, Set.empty)
        askWithout err (left : more) =
            call (withoutAttachments ((`Set.member` left) . attachmentKey) payload) >>= \case
                Right answer -> do
                    atomicModifyIORef' refusedRef $ \known -> (Set.union left known, ())
                    pure (Right answer, left)
                Left again
                    | mayBeOver again -> askWithout err more
                    -- It was not the attachments.
                    | otherwise -> pure (Left err, Set.empty)

    (result, leftNow) <-
        call payload >>= \case
            Left err
                | not (null sent)
                , mayBeOver err ->
                    if goesOn
                        then do
                            runTracer config.cfgTracer $ uncurry OpenAI.ImagesRefused (countKinds sent) (Text.pack err)
                            (outcome, left) <- askWithout err attempts
                            pure (outcome, (left, Just (Text.pack err)))
                        else throwIO $ uncurry RefusedWithImages (countKinds new) (Text.pack (failed err))
            other -> pure (other, (Set.empty, Nothing))

    -- What the person is told: the attachments this request met a refusal
    -- for, and one refused before that is attached again.
    let known = Set.intersection refused (keys (latestAttachments whole))
        leftOut = nub [a | a <- payloadAttachments whole, not (neverSent a), attachmentKey a `Set.member` Set.union known (fst leftNow)]
        (images, files) = partition isImage leftOut
        told
            | null leftOut = id
            | otherwise = withImagesLeftOut (ImagesLeftOut (map attachmentText images) (map attachmentText files) (if Set.null (fst leftNow) then Nothing else snd leftNow))

    case result of
        Left err -> failWith (failed err)
        Right responseValue ->
            case Aeson.parse OpenAI.parseLLMResponse responseValue of
                Aeson.Error parseErr -> failWith $ "Failed to parse LLM response: " ++ parseErr
                Aeson.Success response -> pure $ first told $ extractResponse responseValue response
  where
    failed err = "LLM API call failed: " ++ err

    -- Reads as the 'userError' it was before it carried a cause.
    failWith why =
        let text = "user error (" <> Text.pack why <> ")"
         in throwIO $ LlmCallFailed (causeOfText text) text

    -- A request without an answer, with the limit when it was for that.
    noAnswer (HttpFailed at text) =
        throwIO $ flip LlmCallFailed text $ case at of
            NotReachedInTime -> FailureCause LlmConnection reached
            NotReached -> failureCause LlmConnection
            NoAnswerInTime -> FailureCause LlmTimeout reached
            FailedOtherwise -> failureCause LlmError
      where
        reached = Just config.cfgRuntime.waitSeconds

    call :: Aeson.Value -> IO (Either String Aeson.Value)
    call payload = handle noAnswer $ case config.cfgOnTextDelta of
        Nothing -> OpenAI.callLLMPayload config.cfgTracer config.cfgRuntime config.cfgBaseUrl payload
        Just onText -> OpenAI.callLLMPayloadStreaming config.cfgTracer config.cfgRuntime config.cfgBaseUrl payload onText

    -- Extract LlmResponse and [LlmToolCall] from parsed Response
    extractResponse :: Aeson.Value -> OpenAI.Response -> (LlmResponse, [LlmToolCall])
    extractResponse rawValue rsp =
        let llmRsp =
                LlmResponse
                    { responseText = rsp.rspContent
                    , responseThinking = rsp.rspReasoningContent
                    , rawResponse = rawValue
                    , responseTokenUsage = rsp.rspTokenUsage
                    }
            toolCalls = case rsp.rspToolCalls of
                Nothing -> []
                Just calls -> map toolCallToLlmToolCall calls
         in (llmRsp, toolCalls)

    -- Convert OpenAI OpenAIToolCall to LlmToolCall (wrapping the raw object)
    toolCallToLlmToolCall :: OpenAI.OpenAIToolCall -> LlmToolCall
    toolCallToLlmToolCall tc = LlmToolCall $ Aeson.Object tc.rawToolCall


{- | A request with a cap on what the answer may hold. The field is
@max_tokens@, which OpenAI-compatible servers know; OpenAI's own endpoint
takes @max_completion_tokens@, and its newer models refuse the other.
-}
withMaxOutputTokens :: OpenAI.ApiBaseUrl -> Int -> Aeson.Value -> Aeson.Value
withMaxOutputTokens (OpenAI.ApiBaseUrl url) n = \case
    Aeson.Object o -> Aeson.Object (KeyMap.insert field (Aeson.toJSON n) o)
    other -> other
  where
    field
        | "https://api.openai.com" `Text.isPrefixOf` url = "max_completion_tokens"
        | otherwise = "max_tokens"

{- | The OpenAI-compatible request body for one completion: the model, the
messages (system prompt, history, tool responses, user query) and the tools.
@streaming@ adds the fields that ask for a streamed answer.
-}
buildOpenAIPayload :: Text -> OpenAI.ModelFlavor -> Bool -> LlmCompletion -> Aeson.Value
buildOpenAIPayload = buildOpenAIPayloadWith Nothing

{- | 'buildOpenAIPayload' with a cap on the text of each tool result, in
UTF-8 bytes ('capToolResultText'): a result longer than that is sent as its
head and tail. The cap applies to every tool message of the request, those
of earlier turns included, so a session that stored an oversized result
before can be resumed. It applies to text only (a text response, a JSON
response as the text it is sent as, a media response or part sent as text);
an image or a PDF goes as it is.
-}
buildOpenAIPayloadWith :: Maybe Int -> Text -> OpenAI.ModelFlavor -> Bool -> LlmCompletion -> Aeson.Value
buildOpenAIPayloadWith toolResultCap modelName flavor streaming = buildPayload
  where
    -- The cap of a tool message carrying one text.
    capWhole :: Text -> Text
    capWhole = maybe id capToolResultText toolResultCap

    {- The text parts of a mixed tool response share the cap: each gets its
    share of it, and never less than 1 KiB (or the cap, when smaller).
    -}
    capParts :: [Aeson.Value] -> [Aeson.Value]
    capParts parts = case toolResultCap of
        Nothing -> parts
        Just limit ->
            let nText = length (filter isTextPart parts)
                share = max (min limit 1024) (limit `div` max 1 nText)
             in map (capTextPart share) parts
    isTextPart :: Aeson.Value -> Bool
    isTextPart (Aeson.Object part) = KeyMap.lookup "type" part == Just (Aeson.String "text")
    isTextPart _ = False
    capTextPart :: Int -> Aeson.Value -> Aeson.Value
    capTextPart share (Aeson.Object part)
        | Just (Aeson.String "text") <- KeyMap.lookup "type" part
        , Just (Aeson.String txt) <- KeyMap.lookup "text" part =
            Aeson.Object (KeyMap.insert "text" (Aeson.String (capToolResultText share txt)) part)
    capTextPart _ other = other

    -- Build the OpenAI-compatible payload from LlmCompletion
    buildPayload :: LlmCompletion -> Aeson.Value
    buildPayload comp =
        let
            tools = map systemToolToOpenAI comp.completeTools
            messages = buildMessages comp
            -- Convert session ID to text for prompt_cache_key
            promptCacheKey = case comp.completeSessionId of
                Just (SessionId uuid) -> Just $ Text.pack $ UUID.toString uuid
                Nothing -> Nothing
         in
            Aeson.object $
                [ "model" .= modelName
                , "messages" .= messages
                ]
                    ++ ["tools" .= tools | not (null tools)]
                    ++ ["prompt_cache_key" .= key | Just key <- [promptCacheKey]]
                    ++ flavorSpecificFields flavor
                    ++ streamFields

    -- Usage in the last chunk is an OpenAI option that other providers may refuse.
    streamFields
        | not streaming = []
        | otherwise =
            ["stream" .= True]
                ++ ["stream_options" .= Aeson.object ["include_usage" .= True] | flavor == OpenAI.OpenAIv1]

    -- Convert SystemTool (which contains JSON text) to OpenAI Tool.
    -- Since OpenAI.Tool doesn't have a FromJSON instance, we parse the JSON
    -- manually to extract name, description, and parameters.
    systemToolToOpenAI :: SystemTool -> OpenAI.Tool
    systemToolToOpenAI (SystemTool (V1 tool)) =
        OpenAI.Tool $
            ToolDescription
                { toolDescriptionName = OpenAI.ToolName $ tool.llmName
                , toolDescriptionText = tool.description
                , toolDescriptionParamProperties = tool.properties
                }
    systemToolToOpenAI (SystemTool (V0 (Aeson.Object v0obj))) =
        OpenAI.Tool $
            ToolDescription
                { toolDescriptionName = ToolName $ extractName v0obj
                , toolDescriptionText = extractDescription v0obj
                , toolDescriptionParamProperties = extractParams v0obj
                }
      where
        extractName :: KeyMap.KeyMap Aeson.Value -> Text
        extractName obj =
            case KeyMap.lookup "name" obj of
                Just (Aeson.String n) -> n
                _ -> case KeyMap.lookup "function" obj of
                    Just (Aeson.Object func) ->
                        case KeyMap.lookup "name" func of
                            Just (Aeson.String n) -> n
                            _ -> "no_name"
                    _ -> "no_name"

        extractDescription :: KeyMap.KeyMap Aeson.Value -> Text
        extractDescription obj =
            case KeyMap.lookup "description" obj of
                Just (Aeson.String d) -> d
                _ -> case KeyMap.lookup "function" obj of
                    Just (Aeson.Object func) ->
                        case KeyMap.lookup "description" func of
                            Just (Aeson.String d) -> d
                            _ -> ""
                    _ -> ""

        extractParams :: KeyMap.KeyMap Aeson.Value -> [ParamProperty]
        extractParams obj =
            case KeyMap.lookup "parameters" obj of
                Just params -> parseParamsObject params
                _ -> case KeyMap.lookup "function" obj of
                    Just (Aeson.Object func) ->
                        case KeyMap.lookup "parameters" func of
                            Just params -> parseParamsObject params
                            _ -> []
                    _ -> []

        parseParamsObject :: Aeson.Value -> [ParamProperty]
        parseParamsObject (Aeson.Object params) =
            let requiredSet = case KeyMap.lookup "required" params of
                    Just (Aeson.Array arr) ->
                        foldr (\v acc -> case v of Aeson.String s -> Set.insert s acc; _ -> acc) Set.empty arr
                    _ -> Set.empty
             in case KeyMap.lookup "properties" params of
                    Just (Aeson.Object props) ->
                        KeyMap.toList props >>= \(key, val) -> parseProperty requiredSet key val
                    _ -> []
        parseParamsObject _ = []

        parseProperty :: Set Text -> Key.Key -> Aeson.Value -> [ParamProperty]
        parseProperty requiredSet key (Aeson.Object propObj) =
            let propType = case KeyMap.lookup "type" propObj of
                    Just (Aeson.String t) -> parseParamType requiredSet t propObj
                    _ -> StringParamType
                propDesc = case KeyMap.lookup "description" propObj of
                    Just (Aeson.String d) -> d
                    _ -> ""
                propRequired = Set.member (Key.toText key) requiredSet
             in [ParamProperty (Key.toText key) propType propDesc propRequired]
        parseProperty _ _ _ = []

        parseParamType :: Set Text -> Text -> KeyMap.KeyMap Aeson.Value -> ParamType
        parseParamType _ "string" _ = StringParamType
        parseParamType _ "integer" _ = NumberParamType
        parseParamType _ "number" _ = NumberParamType
        parseParamType _ "boolean" _ = BoolParamType
        parseParamType _ "null" _ = NullParamType
        parseParamType _requiredSet "object" obj =
            case KeyMap.lookup "properties" obj of
                Just (Aeson.Object props) ->
                    let nestedRequiredSet = case KeyMap.lookup "required" obj of
                            Just (Aeson.Array arr) ->
                                foldr (\v acc -> case v of Aeson.String s -> Set.insert s acc; _ -> acc) Set.empty arr
                            _ -> Set.empty
                     in ObjectParamType $ KeyMap.toList props >>= \(k, v) -> parseProperty nestedRequiredSet k v
                _ -> ObjectParamType []
        parseParamType _ "array" _ = OpaqueParamType "array"
        parseParamType _ other _ = OpaqueParamType other
    systemToolToOpenAI (SystemTool (V0 other)) =
        -- Handle non-object V0 values by creating a minimal tool
        OpenAI.Tool $
            ToolDescription
                { toolDescriptionName = OpenAI.ToolName "unknown_tool"
                , toolDescriptionText = "Unknown tool format: " <> Text.pack (show other)
                , toolDescriptionParamProperties = []
                }

    -- Build the messages array for the OpenAI API
    buildMessages :: LlmCompletion -> [Aeson.Value]
    buildMessages comp =
        let (SystemPrompt sysPromptTxt) = comp.completePrompt
            systemMsg =
                Aeson.object
                    [ "role" .= ("system" :: Text)
                    , "content" .= sysPromptTxt
                    ]
            userMsg = userQueryToMessages comp.completeQuery comp.completeMedia
            toolResponses = comp.completeToolResponses
            toolMsgs = concatMap toolResponseToMessages toolResponses
            histMsgs = historyToMessages comp.completeConversationHistory
         in -- Tool messages must directly follow the assistant message that
            -- issued the calls, so they come before any user message.
            systemMsg : histMsgs ++ toolMsgs ++ userMsg

    -- Convert conversation history turns to OpenAI messages
    historyToMessages :: [Turn] -> [Aeson.Value]
    historyToMessages ts = concatMap turnToMessages (reverse ts)

    turnToMessages :: Turn -> [Aeson.Value]
    turnToMessages (LlmTurn turn _mUsage) =
        case Aeson.parse OpenAI.parseLLMResponse turn.llmResponse.rawResponse of
            Aeson.Error _ -> []
            Aeson.Success rsp -> [Aeson.Object rsp.chosenMessage]
    turnToMessages (UserTurn turn _mUsage) =
        let
            userMsg = userQueryToMessages turn.userQuery []
            toolResponses = turn.userToolResponses
            toolMsgs = concatMap toolResponseToMessages toolResponses
         in
            toolMsgs ++ userMsg
    turnToMessages (PartialUserTurn turn _mUsage) =
        -- Partial user turns: one tool message per call, with a placeholder
        -- for calls that were still running when the LLM saw this turn
        let
            (mQuery, toolResponses) = partialTurnForLlm turn
            userMsg = userQueryToMessages mQuery []
            toolMsgs = concatMap toolResponseToMessages toolResponses
         in
            toolMsgs ++ userMsg

    -- Convert a UserQuery to OpenAI message format: its text and its own
    -- media, then the additional media, which are not to repeat them.
    userQueryToMessages :: Maybe UserQuery -> [MediaAttachment] -> [Aeson.Value]
    userQueryToMessages Nothing _ = []
    userQueryToMessages (Just (UserQuery text userMedia)) additional =
        [ Aeson.object
            [ "role" .= ("user" :: Text)
            , case userMedia ++ additional of
                [] -> "content" .= text
                allMedia -> "content" .= buildContentParts text allMedia
            ]
        ]

    -- Build content parts array for multi-modal messages
    -- The text part comes first, followed by all media attachments
    buildContentParts :: Text -> [MediaAttachment] -> [Aeson.Value]
    buildContentParts text media =
        [ Aeson.object
            [ "type" .= ("text" :: Text)
            , "text" .= text
            ]
        ]
            ++ map mediaAttachmentToContentPart media

    -- Convert a MediaAttachment to OpenAI content part format
    mediaAttachmentToContentPart :: MediaAttachment -> Aeson.Value
    mediaAttachmentToContentPart = mediaContentPart

    -- Convert a tool call/response pair to OpenAI message format
    toolResponseToMessages :: (LlmToolCall, UserToolResponse) -> [Aeson.Value]
    toolResponseToMessages (LlmToolCall callVal, response) =
        -- Extract tool_call_id from the call if available
        let toolCallId = case callVal of
                Aeson.Object obj -> case KeyMap.lookup "id" obj of
                    Just (Aeson.String tid) -> tid
                    _ -> ""
                _ -> ""
         in case response of
                TextResponse txt ->
                    [ Aeson.object
                        [ "role" .= ("tool" :: Text)
                        , "tool_call_id" .= toolCallId
                        , "content" .= capWhole txt
                        ]
                    ]
                JsonResponse val ->
                    [ Aeson.object
                        [ "role" .= ("tool" :: Text)
                        , "tool_call_id" .= toolCallId
                        , "content" .= capWhole (Text.decodeUtf8 (BSL.toStrict $ Aeson.encode val))
                        ]
                    ]
                MediaResponse media ->
                    [ Aeson.object
                        [ "role" .= ("tool" :: Text)
                        , "tool_call_id" .= toolCallId
                        , "content" .= case toolMediaContentPart media of
                            -- Text alone goes as a plain string, which
                            -- every OpenAI-compatible server takes.
                            Aeson.Object part
                                | Just (Aeson.String "text") <- KeyMap.lookup "type" part
                                , Just (Aeson.String txt) <- KeyMap.lookup "text" part ->
                                    Aeson.String (capWhole txt)
                            part -> Aeson.toJSON [part]
                        ]
                    ]
                MixedResponse parts ->
                    [ Aeson.object
                        [ "role" .= ("tool" :: Text)
                        , "tool_call_id" .= toolCallId
                        , "content" .= case concatMap contentPartToOpenAI parts of
                            -- One text alone (a presented file's line) goes
                            -- as a plain string, as for a text response.
                            [Aeson.Object part]
                                | Just (Aeson.String "text") <- KeyMap.lookup "type" part
                                , Just (Aeson.String txt) <- KeyMap.lookup "text" part ->
                                    Aeson.String (capWhole txt)
                            converted -> Aeson.toJSON (capParts converted)
                        ]
                    ]

    -- Convert a ContentPart to OpenAI format
    contentPartToOpenAI :: ContentPart -> [Aeson.Value]
    contentPartToOpenAI (TextPart txt) = [textPart txt]
    contentPartToOpenAI (MediaPart media) = [toolMediaContentPart media]
    -- A file presented to the user: the model is told it was shown, and
    -- gets the image itself only when the agent opted in.
    contentPartToOpenAI (PresentedPart p) =
        textPart (presentedModelText p) : map toolMediaContentPart (maybe [] pure (presentedImageForModel p))

    textPart :: Text -> Aeson.Value
    textPart txt =
        Aeson.object
            [ "type" .= ("text" :: Text)
            , "text" .= txt
            ]

    -- Add flavor-specific fields to the payload
    flavorSpecificFields :: OpenAI.ModelFlavor -> [(Aeson.Key, Aeson.Value)]
    flavorSpecificFields OpenAI.MistralV1 =
        [ "tool_choice" .= ("auto" :: Text)
        , "parallel_tool_calls" .= True
        ]
    flavorSpecificFields OpenAI.KimiV1 =
        [] -- Kimi uses default settings
    flavorSpecificFields OpenAI.ClaudeV1 =
        [ "thinking"
            .= Aeson.object
                [ "type" .= ("enabled" :: Text)
                , "budget_tokens" .= (10000 :: Int)
                ]
        ]
    flavorSpecificFields OpenAI.OpenAIv1 =
        [] -- OpenAI uses default settings

-------------------------------------------------------------------------------
-- Models that take no images, or no files
-------------------------------------------------------------------------------

{- | Whether a refused request (an 'OpenAI.httpErrorMessage') may have been
refused over its images. Providers have no common error for it: some answer
400 with a message about the schema (@expected a string@), llama.cpp a 500,
OpenRouter a 404. So a 400, 413, 415 or 422 is worth one more try without
them, and another status only when the message is about images. Never one
that is about the key, the rate or a server that is down for now, whatever
its message.
-}
mayBeOverImages :: String -> Bool
mayBeOverImages = mayBeOverAttachments False

{- | 'mayBeOverImages' for a request that may hold files too ('True'): then a
message about files counts as well. The word "file" alone does not, since a
server also says it of its own files.
-}
mayBeOverAttachments :: Bool -> String -> Bool
mayBeOverAttachments withFiles err = case Text.take 3 <$> Text.stripPrefix "http error: " lowered of
    Nothing -> False
    Just status
        | status `elem` ["400", "413", "415", "422"] -> True
        | status `elem` ["401", "403", "408", "429", "502", "503", "504", "529"] -> False
        | otherwise -> says ["image", "multimodal", "multi-modal", "mmproj"] || "vision" `elem` ws || (withFiles && (says fileInput || any (`elem` ws) ["pdf", "pdfs"]))
  where
    says = any (`Text.isInfixOf` lowered)
    ws = Text.split (not . isAlpha) lowered
    fileInput = ["file input", "input file", "file content", "file part", "file type", "file_data", "unsupported content"]
    lowered = Text.toLower (Text.pack err)

-- | Whether a request holds the answer to a tool call, of any turn.
hasToolMessage :: Aeson.Value -> Bool
hasToolMessage payload = or [KeyMap.lookup "role" m == Just (Aeson.String "tool") | m <- payloadMessages payload]

payloadMessages :: Aeson.Value -> [Aeson.Object]
payloadMessages payload = case payload of
    Aeson.Object o | Just (Aeson.Array ms) <- KeyMap.lookup "messages" o -> [m | Aeson.Object m <- toList ms]
    _ -> []

-- | What a provider may refuse in a request, by its data URL: an image, or a file with its name.
data Attachment
    = AttachedImage Text
    | AttachedFile Text Text
    deriving (Show, Eq)

isImage :: Attachment -> Bool
isImage a = case a of
    AttachedImage _ -> True
    AttachedFile _ _ -> False

-- | What 'RefusedImages' knows an attachment by: its bytes and type, not its name.
attachmentKey :: Attachment -> Int
attachmentKey a = case a of
    AttachedImage url -> hash url
    AttachedFile _ url -> hash url

-- | How many images, and how many files.
countKinds :: [Attachment] -> (Int, Int)
countKinds as = (length images, length files)
  where
    (images, files) = partition isImage as

-- | The image or file that a content part is ('mediaContentPartWith').
partAttachment :: Aeson.Value -> Maybe Attachment
partAttachment part = case part of
    Aeson.Object o
        | Just (Aeson.Object i) <- KeyMap.lookup "image_url" o
        , Just (Aeson.String url) <- KeyMap.lookup "url" i ->
            Just (AttachedImage url)
        | Just (Aeson.Object f) <- KeyMap.lookup "file" o
        , Just (Aeson.String fname) <- KeyMap.lookup "filename" f
        , Just (Aeson.String url) <- KeyMap.lookup "file_data" f ->
            Just (AttachedFile fname url)
    _ -> Nothing

-- | The images and files of a request.
payloadAttachments :: Aeson.Value -> [Attachment]
payloadAttachments = concatMap messageAttachments . payloadMessages

messageAttachments :: Aeson.Object -> [Attachment]
messageAttachments m =
    [ a
    | Just (Aeson.Array parts) <- [KeyMap.lookup "content" m]
    , Just a <- map partAttachment (toList parts)
    ]

-- | Those of what the model has not answered yet: the messages after its last one.
latestAttachments :: Aeson.Value -> [Attachment]
latestAttachments payload = concatMap messageAttachments (takeWhile (not . byModel) (reverse (payloadMessages payload)))
  where
    byModel m = KeyMap.lookup "role" m == Just (Aeson.String "assistant")

{- | A request with a text in place of the chosen images and files. A tool
message that is then only text goes as one string: a server that takes no
images often takes no parts in it either.
-}
withoutAttachments :: (Attachment -> Bool) -> Aeson.Value -> Aeson.Value
withoutAttachments chosen payload = case payload of
    Aeson.Object o
        | Just (Aeson.Array ms) <- KeyMap.lookup "messages" o ->
            Aeson.Object (KeyMap.insert "messages" (Aeson.Array (fmap message ms)) o)
    _ -> payload
  where
    message m = case m of
        Aeson.Object o
            | Just (Aeson.Array parts) <- KeyMap.lookup "content" o
            , any (maybe False chosen . partAttachment) parts ->
                let replaced = map part (toList parts)
                    content = case traverse partText replaced of
                        Just texts | KeyMap.lookup "role" o == Just (Aeson.String "tool") -> Aeson.String (Text.intercalate "\n" texts)
                        _ -> Aeson.toJSON replaced
                 in Aeson.Object (KeyMap.insert "content" content o)
        _ -> m
    part p = case partAttachment p of
        Just a | chosen a -> Aeson.object ["type" .= ("text" :: Text), "text" .= notSent a]
        _ -> p
    partText p = case p of
        Aeson.Object o
            | KeyMap.lookup "type" o == Just (Aeson.String "text")
            , Just (Aeson.String txt) <- KeyMap.lookup "text" o ->
                Just txt
        _ -> Nothing
    notSent a = "[" <> (if isImage a then "an image you can't see: " else "a file you can't see: ") <> attachmentText a <> "; this model did not take it]"

-- | The type and size of an image or a file, after the file's name.
attachmentText :: Attachment -> Text
attachmentText a = case a of
    AttachedImage url -> typeAndSize url
    AttachedFile fname url -> fname <> ", " <> typeAndSize url
  where
    typeAndSize url =
        let (mime, rest) = Text.breakOn ";base64," (Text.drop (Text.length "data:") url)
         in mime <> ", " <> byteSizeText (mediaByteSize (MediaAttachment mime (Text.drop (Text.length ";base64,") rest) Nothing))

{- | One tool result's text cut to about @limit@ UTF-8 bytes: unchanged when
it fits, otherwise its first and last @limit / 2@ bytes (cut on character
boundaries) around a line saying how many bytes were left out of how many.
The tail is kept as well as the head because that is where a build or a
test run puts its errors. The line adds about 200 bytes to the limit.
-}
capToolResultText :: Int -> Text -> Text
capToolResultText limit txt
    | total <= limit = txt
    | otherwise =
        Text.decodeUtf8 headBytes
            <> "\n\n[... tool result truncated: "
            <> showInt omitted
            <> " of "
            <> showInt total
            <> " bytes left out in the middle; the first "
            <> showInt (ByteString.length headBytes)
            <> " and the last "
            <> showInt (ByteString.length tailBytes)
            <> " are shown. Narrow the command (a range, head, tail, grep) to see the rest. ...]\n\n"
            <> Text.decodeUtf8 tailBytes
  where
    bytes = Text.encodeUtf8 txt
    total = ByteString.length bytes
    half = max 0 limit `div` 2
    isContinuation i = i > 0 && i < total && ByteString.index bytes i >= 0x80 && ByteString.index bytes i < 0xC0
    -- Back off to the start of the character the cut falls in.
    headEnd = until (not . isContinuation) (subtract 1) half
    -- Move on to the start of the next character.
    tailStart = until (not . isContinuation) (+ 1) (max headEnd (total - half))
    headBytes = ByteString.take headEnd bytes
    tailBytes = ByteString.drop tailStart bytes
    omitted = total - ByteString.length headBytes - ByteString.length tailBytes
    showInt = Text.pack . show
