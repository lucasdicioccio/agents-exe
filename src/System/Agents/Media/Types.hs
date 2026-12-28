{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Core media types for multi-modal LLM interactions.

This module defines LLM-agnostic media types for handling binary content
in agent sessions. The types support base64-encoded media attachments and
mixed multi-modal responses.

Design principles:
* LLM-agnostic core types - no OpenAI/Claude-specific formats
* Explicit media type declarations via MIME types
* Support for mixed text + media content parts
* Base64 encoding for binary data transport
-}
module System.Agents.Media.Types (
    -- * Media Type Classification
    MediaType (..),
    ImageType (..),
    AudioType (..),
    VideoType (..),
    ApplicationType (..),
    TextSubtype (..),

    -- * Media Attachments
    MediaAttachment (..),
    ContentPart (..),
    contentPartText,
    mediaByteSize,
    byteSizeText,

    -- * Raster images
    isRasterImage,
    rasterImageMime,

    -- * Files presented to the user
    PresentedFile (..),
    presentedModelText,
    presentedImageForModel,

    -- * MIME Type Conversion
    mediaTypeToMime,
    mimeToMediaType,
    parseMimeType,

    -- * Content-Type Header Extraction
    extractContentType,

    -- * Mostly-text bytes
    decodeMostlyText,
) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON, ToJSON, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson (Parser)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.CaseInsensitive as CI
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Generics (Generic)
import qualified Network.HTTP.Types as HttpTypes

-------------------------------------------------------------------------------
-- Media Type Classification
-------------------------------------------------------------------------------

{- | High-level media type classification.

Represents the major MIME type categories that are relevant for LLM interactions.
-}
data MediaType
    = MediaImage ImageType
    | MediaAudio AudioType
    | MediaVideo VideoType
    | MediaApplication ApplicationType
    | MediaText TextSubtype
    deriving (Show, Eq, Ord, Generic)

instance ToJSON MediaType where
    toJSON mt = Aeson.String (mediaTypeToMime mt)

instance FromJSON MediaType where
    parseJSON = Aeson.withText "MediaType" $ \txt ->
        case mimeToMediaType txt of
            Just mt -> pure mt
            Nothing -> fail $ "Unknown media type: " <> Text.unpack txt

-- | Image format types supported by major LLM providers.
data ImageType
    = ImagePNG
    | ImageJPEG
    | ImageGIF
    | ImageWebP
    | ImageSVG
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ImageType where
    toJSON = Aeson.String . imageTypeToMime

instance FromJSON ImageType where
    parseJSON = Aeson.withText "ImageType" $ \txt ->
        case parseImageType txt of
            Just (MediaImage it) -> pure it
            _ -> fail $ "Unknown image type: " <> Text.unpack txt

-- | Audio format types.
data AudioType
    = AudioMPEG
    | AudioWAV
    | AudioOGG
    | AudioMP3
    | AudioAAC
    | AudioFLAC
    deriving (Show, Eq, Ord, Generic)

instance ToJSON AudioType where
    toJSON = Aeson.String . audioTypeToMime

instance FromJSON AudioType where
    parseJSON = Aeson.withText "AudioType" $ \txt ->
        case parseAudioType txt of
            Just at -> pure at
            Nothing -> fail $ "Unknown audio type: " <> Text.unpack txt

-- | Video format types.
data VideoType
    = VideoMP4
    | VideoWebM
    | VideoOGG
    | VideoAVI
    | VideoMOV
    deriving (Show, Eq, Ord, Generic)

instance ToJSON VideoType where
    toJSON = Aeson.String . videoTypeToMime

instance FromJSON VideoType where
    parseJSON = Aeson.withText "VideoType" $ \txt ->
        case parseVideoType txt of
            Just vt -> pure vt
            Nothing -> fail $ "Unknown video type: " <> Text.unpack txt

-- | Application/Document format types.
data ApplicationType
    = AppPDF
    | AppJSON
    | AppXML
    | AppOctetStream
    | AppZip
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ApplicationType where
    toJSON = Aeson.String . appTypeToMime

instance FromJSON ApplicationType where
    parseJSON = Aeson.withText "ApplicationType" $ \txt ->
        case parseAppType txt of
            Just at -> pure at
            Nothing -> fail $ "Unknown application type: " <> Text.unpack txt

-- | Text subtypes (when text content should be treated as a specific format).
data TextSubtype
    = TextPlain
    | TextHTML
    | TextCSS
    | TextCSV
    | TextMarkdown
    deriving (Show, Eq, Ord, Generic)

instance ToJSON TextSubtype where
    toJSON = Aeson.String . textSubtypeToMime

instance FromJSON TextSubtype where
    parseJSON = Aeson.withText "TextSubtype" $ \txt ->
        case parseTextSubtype txt of
            Just st -> pure st
            Nothing -> fail $ "Unknown text subtype: " <> Text.unpack txt

-------------------------------------------------------------------------------
-- Media Attachment
-------------------------------------------------------------------------------

{- | A media attachment containing base64-encoded binary data.

This represents a single piece of media (image, audio, video, etc.) that can
be included in LLM conversations. The data is always base64-encoded for safe
JSON transport.
-}
data MediaAttachment = MediaAttachment
    { mediaMimeType :: Text
    -- ^ MIME type of the content (e.g., "image/png")
    , mediaBase64Data :: Text
    -- ^ Base64-encoded content (already UTF-8 safe)
    , mediaFilename :: Maybe Text
    -- ^ Optional filename for the attachment
    }
    deriving (Show, Eq, Ord, Generic)

instance ToJSON MediaAttachment where
    toJSON media =
        Aeson.object $
            [ "mimeType" .= media.mediaMimeType
            , "base64Data" .= media.mediaBase64Data
            ]
                ++ ["filename" .= fname | Just fname <- [media.mediaFilename]]

instance FromJSON MediaAttachment where
    parseJSON = Aeson.withObject "MediaAttachment" $ \v ->
        MediaAttachment
            <$> v .: "mimeType"
            <*> v .: "base64Data"
            <*> v .:? "filename"

-------------------------------------------------------------------------------
-- Content Part (for mixed responses)
-------------------------------------------------------------------------------

{- | Individual part of a mixed multi-modal response.

A mixed response can contain alternating text and media parts, allowing
rich multi-modal interactions like:
- "Here's the chart:" (TextPart)
- [image of chart] (MediaPart)
- "As you can see..." (TextPart)
-}
data ContentPart
    = TextPart Text
    | MediaPart MediaAttachment
    | {- | A file the agent presented to the user (the @show-file@ capability):
      the bytes are for the user's eyes, the model gets 'presentedModelText'.
      -}
      PresentedPart PresentedFile
    deriving (Show, Eq, Ord, Generic)

instance ToJSON ContentPart where
    toJSON (TextPart txt) =
        Aeson.object
            [ "type" .= ("text" :: Text)
            , "text" .= txt
            ]
    toJSON (MediaPart media) =
        Aeson.object $
            [ "type" .= ("media" :: Text)
            , "mimeType" .= media.mediaMimeType
            , "base64Data" .= media.mediaBase64Data
            ]
                ++ ["filename" .= fname | Just fname <- [media.mediaFilename]]
    toJSON (PresentedPart p) = presentedToJSON p

instance FromJSON ContentPart where
    parseJSON = Aeson.withObject "ContentPart" $ \v -> do
        partType <- v .: "type"
        case partType :: Text of
            "text" -> TextPart <$> v .: "text"
            "media" ->
                MediaPart
                    <$> ( MediaAttachment
                            <$> v .: "mimeType"
                            <*> v .: "base64Data"
                            <*> v .:? "filename"
                        )
            "presented" -> PresentedPart <$> presentedFromObject v
            _ -> fail $ "Unknown content part type: " <> Text.unpack partType

-------------------------------------------------------------------------------
-- Files presented to the user
-------------------------------------------------------------------------------

{- | A file an agent presented to the user during its turn (the system
toolbox's @show-file@ capability, tool @show_file@).

It is stored in the session like any media, so the web UI can render it in
the agent's turn, but it is meant for the user: the LLM payload builders
send the model 'presentedModelText' (a short line: the name, size and type)
and never the bytes, unless the agent opted in and the file is an image
('presentedImageForModel').

JSON, as a content part:
@{"type": "presented", "mimeType", "base64Data", "filename", "path", "size", "caption"?, "toModel"?}@
-}
data PresentedFile = PresentedFile
    { presentedMedia :: MediaAttachment
    -- ^ The bytes, their MIME type, and the file's name.
    , presentedPath :: Text
    -- ^ The path the agent gave.
    , presentedSize :: Int
    -- ^ Size in bytes.
    , presentedCaption :: Maybe Text
    , presentedToModel :: Bool
    {- ^ The agent's toolbox opted in to send an image to the model as well
    (@showFileToModel@). Never anything but an image, see
    'presentedImageForModel'.
    -}
    }
    deriving (Show, Eq, Ord, Generic)

presentedToJSON :: PresentedFile -> Aeson.Value
presentedToJSON p =
    Aeson.object $
        [ "type" .= ("presented" :: Text)
        , "mimeType" .= p.presentedMedia.mediaMimeType
        , "base64Data" .= p.presentedMedia.mediaBase64Data
        , "path" .= p.presentedPath
        , "size" .= p.presentedSize
        ]
            ++ ["filename" .= fname | Just fname <- [p.presentedMedia.mediaFilename]]
            ++ ["caption" .= c | Just c <- [p.presentedCaption]]
            ++ ["toModel" .= True | p.presentedToModel]

presentedFromObject :: Aeson.Object -> Aeson.Parser PresentedFile
presentedFromObject v =
    PresentedFile
        <$> (MediaAttachment <$> v .: "mimeType" <*> v .: "base64Data" <*> v .:? "filename")
        <*> v .: "path"
        <*> v .: "size"
        <*> v .:? "caption"
        <*> (fromMaybe False <$> v .:? "toModel")

{- | What the model is told of a presented file instead of its bytes, e.g.
@[shown to the user: plot.png (34 KB, image/png), caption: Weekly totals]@.
-}
presentedModelText :: PresentedFile -> Text
presentedModelText p =
    "[shown to the user: "
        <> fromMaybe p.presentedPath p.presentedMedia.mediaFilename
        <> " ("
        <> byteSizeText p.presentedSize
        <> ", "
        <> p.presentedMedia.mediaMimeType
        <> ")"
        <> maybe "" (", caption: " <>) p.presentedCaption
        <> "]"

-- | A size as people read it, rounded up: @34 KB@.
byteSizeText :: Int -> Text
byteSizeText n
    | n < 1024 = Text.pack (show n) <> " bytes"
    | n < 1024 * 1024 = Text.pack (show ((n + 1023) `div` 1024)) <> " KB"
    | otherwise = Text.pack (show ((n + 1024 * 1024 - 1) `div` (1024 * 1024))) <> " MB"

-- | The size of an attachment's bytes, from the length of their base64.
mediaByteSize :: MediaAttachment -> Int
mediaByteSize m =
    Text.length m.mediaBase64Data * 3 `div` 4 - Text.length (Text.takeWhileEnd (== '=') m.mediaBase64Data)

{- | A part as text, for a reader that only takes text: a summary, a search
index. An attachment is named by its type and size.
-}
contentPartText :: ContentPart -> Text
contentPartText part = case part of
    TextPart txt -> txt
    MediaPart m -> "[attached " <> m.mediaMimeType <> maybe "" (" " <>) m.mediaFilename <> ", " <> byteSizeText (mediaByteSize m) <> "]"
    PresentedPart p -> presentedModelText p

-------------------------------------------------------------------------------
-- Raster images
-------------------------------------------------------------------------------

-- | Whether an attachment says it is a PNG, JPEG, GIF or WebP image.
isRasterImage :: MediaAttachment -> Bool
isRasterImage m =
    Text.toLower (Text.strip (Text.takeWhile (/= ';') m.mediaMimeType))
        `elem` ["image/png", "image/jpeg", "image/jpg", "image/gif", "image/webp"]

-- | The type of a PNG, JPEG, GIF or WebP image, by its first bytes.
rasterImageMime :: ByteString -> Maybe Text
rasterImageMime bytes
    | starts "\x89PNG\r\n\x1a\n" = Just "image/png"
    | starts "\xff\xd8\xff" = Just "image/jpeg"
    | starts "GIF87a" || starts "GIF89a" = Just "image/gif"
    | starts "RIFF" && ByteString.take 4 (ByteString.drop 8 bytes) == "WEBP" = Just "image/webp"
    | otherwise = Nothing
  where
    starts prefix = prefix `ByteString.isPrefixOf` bytes

{- | The image the model also gets, when the agent opted in
('presentedToModel') and the file is a raster image. An SVG (@+xml@) or
anything else is never sent, whatever the option says: the payload
builders' own rules for tool media still apply to what is sent.
-}
presentedImageForModel :: PresentedFile -> Maybe MediaAttachment
presentedImageForModel p
    | p.presentedToModel
    , "image/" `Text.isPrefixOf` mime
    , not ("+xml" `Text.isSuffixOf` mime) =
        Just p.presentedMedia
    | otherwise = Nothing
  where
    mime = Text.toLower (Text.takeWhile (/= ';') p.presentedMedia.mediaMimeType)

-------------------------------------------------------------------------------
-- MIME Type Conversion
-------------------------------------------------------------------------------

-- | Convert a MediaType to its MIME type string.
mediaTypeToMime :: MediaType -> Text
mediaTypeToMime (MediaImage it) = imageTypeToMime it
mediaTypeToMime (MediaAudio at) = audioTypeToMime at
mediaTypeToMime (MediaVideo vt) = videoTypeToMime vt
mediaTypeToMime (MediaApplication at) = appTypeToMime at
mediaTypeToMime (MediaText st) = textSubtypeToMime st

imageTypeToMime :: ImageType -> Text
imageTypeToMime ImagePNG = "image/png"
imageTypeToMime ImageJPEG = "image/jpeg"
imageTypeToMime ImageGIF = "image/gif"
imageTypeToMime ImageWebP = "image/webp"
imageTypeToMime ImageSVG = "image/svg+xml"

audioTypeToMime :: AudioType -> Text
audioTypeToMime AudioMPEG = "audio/mpeg"
audioTypeToMime AudioWAV = "audio/wav"
audioTypeToMime AudioOGG = "audio/ogg"
audioTypeToMime AudioMP3 = "audio/mp3"
audioTypeToMime AudioAAC = "audio/aac"
audioTypeToMime AudioFLAC = "audio/flac"

videoTypeToMime :: VideoType -> Text
videoTypeToMime VideoMP4 = "video/mp4"
videoTypeToMime VideoWebM = "video/webm"
videoTypeToMime VideoOGG = "video/ogg"
videoTypeToMime VideoAVI = "video/avi"
videoTypeToMime VideoMOV = "video/quicktime"

appTypeToMime :: ApplicationType -> Text
appTypeToMime AppPDF = "application/pdf"
appTypeToMime AppJSON = "application/json"
appTypeToMime AppXML = "application/xml"
appTypeToMime AppOctetStream = "application/octet-stream"
appTypeToMime AppZip = "application/zip"

textSubtypeToMime :: TextSubtype -> Text
textSubtypeToMime TextPlain = "text/plain"
textSubtypeToMime TextHTML = "text/html"
textSubtypeToMime TextCSS = "text/css"
textSubtypeToMime TextCSV = "text/csv"
textSubtypeToMime TextMarkdown = "text/markdown"

-- | Parse a MIME type string to MediaType.
mimeToMediaType :: Text -> Maybe MediaType
mimeToMediaType mime =
    parseImageType mime
        <|> (MediaAudio <$> parseAudioType mime)
        <|> (MediaVideo <$> parseVideoType mime)
        <|> (MediaApplication <$> parseAppType mime)
        <|> (MediaText <$> parseTextSubtype mime)

parseImageType :: Text -> Maybe MediaType
parseImageType mime =
    MediaImage <$> case Text.toLower mime of
        "image/png" -> Just ImagePNG
        "image/jpeg" -> Just ImageJPEG
        "image/jpg" -> Just ImageJPEG
        "image/gif" -> Just ImageGIF
        "image/webp" -> Just ImageWebP
        "image/svg" -> Just ImageSVG
        "image/svg+xml" -> Just ImageSVG
        _ -> Nothing

parseAudioType :: Text -> Maybe AudioType
parseAudioType mime = case Text.toLower mime of
    "audio/mpeg" -> Just AudioMPEG
    "audio/wav" -> Just AudioWAV
    "audio/wave" -> Just AudioWAV
    "audio/x-wav" -> Just AudioWAV
    "audio/ogg" -> Just AudioOGG
    "audio/mp3" -> Just AudioMP3
    "audio/aac" -> Just AudioAAC
    "audio/flac" -> Just AudioFLAC
    _ -> Nothing

parseVideoType :: Text -> Maybe VideoType
parseVideoType mime = case Text.toLower mime of
    "video/mp4" -> Just VideoMP4
    "video/webm" -> Just VideoWebM
    "video/ogg" -> Just VideoOGG
    "video/avi" -> Just VideoAVI
    "video/quicktime" -> Just VideoMOV
    "video/mov" -> Just VideoMOV
    _ -> Nothing

parseAppType :: Text -> Maybe ApplicationType
parseAppType mime = case Text.toLower mime of
    "application/pdf" -> Just AppPDF
    "application/json" -> Just AppJSON
    "application/xml" -> Just AppXML
    "application/octet-stream" -> Just AppOctetStream
    "application/zip" -> Just AppZip
    _ -> Nothing

parseTextSubtype :: Text -> Maybe TextSubtype
parseTextSubtype mime = case Text.toLower mime of
    "text/plain" -> Just TextPlain
    "text/html" -> Just TextHTML
    "text/css" -> Just TextCSS
    "text/csv" -> Just TextCSV
    "text/markdown" -> Just TextMarkdown
    "text/md" -> Just TextMarkdown
    _ -> Nothing

-- | Parse a MIME type string, handling parameters (e.g., "application/json; charset=utf-8").
parseMimeType :: Text -> Maybe Text
parseMimeType = Just . Text.takeWhile (/= ';') . Text.strip

-------------------------------------------------------------------------------
-- Content-Type Header Extraction
-------------------------------------------------------------------------------

{- | Extract the Content-Type from HTTP response headers.

Returns the MIME type (without parameters) if a Content-Type header is present.
-}
extractContentType :: HttpTypes.ResponseHeaders -> Maybe Text
extractContentType headers = do
    (_, contentType) <- listToMaybe $ filter isContentTypeHeader headers
    let contentTypeText = Text.Encoding.decodeUtf8 contentType
    parseMimeType contentTypeText
  where
    isContentTypeHeader (name, _) = CI.foldedCase name == "content-type"

-------------------------------------------------------------------------------
-- Mostly-text bytes
-------------------------------------------------------------------------------

{- | Bytes that are text with a few bad bytes, decoded leniently.

Tool output is text far more often than not, and a single invalid byte
(a multibyte character cut by @head -c@, say) must not turn it into binary.
So: no NUL byte, and at most one byte in twenty fails to decode. Each bad
byte becomes U+FFFD. Anything else is treated as binary and gives 'Nothing'.
-}
decodeMostlyText :: ByteString -> Maybe Text
decodeMostlyText bytes
    | Right txt <- Text.Encoding.decodeUtf8' bytes = Just txt
    | ByteString.elem 0 bytes = Nothing
    | replaced * 20 <= ByteString.length bytes = Just lenient
    | otherwise = Nothing
  where
    lenient = Text.Encoding.decodeUtf8With lenientDecode bytes
    -- Replacement characters in the lenient decode. Any U+FFFD the input
    -- already held counts too, which only errs towards binary.
    replaced = Text.count "\xFFFD" lenient
