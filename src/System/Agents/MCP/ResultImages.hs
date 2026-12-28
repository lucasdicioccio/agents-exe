{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The images of an MCP tool's result, as the media a session stores.

An image becomes a 'MediaPart', the way a bash tool's image output or an
attached file does, so the request to the model, the web UI and the session
printers treat it as they treat those. The rest of the result stays around
it as text, in the order the server sent it.
-}
module System.Agents.MCP.ResultImages (
    resultParts,
    resultWithoutImages,
    maxResultImageBytes,
    maxResultImagesBytes,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Text as Aeson (encodeToLazyText)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import Data.Char (isSpace)
import Data.List (mapAccumL)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LText

import System.Agents.MCP.Base (CallToolResult (..), Content (..), ImageContentImpl (..), TextContentImpl (..), resultForModel, withoutBytes)
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), byteSizeText, rasterImageMime)

-- | The largest image kept from a result: 5 MiB, what the strictest common provider takes.
maxResultImageBytes :: Int
maxResultImageBytes = 5 * 1024 * 1024

-- | What the images of one result may hold together: 20 MiB, as a presented file.
maxResultImagesBytes :: Int
maxResultImagesBytes = 20 * 1024 * 1024

{- | A result that has at least one image to show, as parts; 'Nothing' when it
has none (the model then reads 'resultWithoutImages').

Texts are given as they are, any other item as JSON without its bytes, an
image that can't be kept as a line that says why. What the result says
besides its items (@isError@ when it failed, @_meta@, the structured content
when no text says the same) comes first, as one JSON object.
-}
resultParts :: CallToolResult -> Maybe [ContentPart]
resultParts result
    | null [() | MediaPart _ <- parts] = Nothing
    | otherwise = Just (joinTexts ([TextPart (jsonText (Aeson.Object about)) | not (KeyMap.null about)] <> parts))
  where
    parts = snd (mapAccumL part maxResultImagesBytes result.content)

    part :: Int -> Content -> (Int, ContentPart)
    part left item = case item of
        ImageContent i -> case keptImage left i of
            Right (size, media) -> (left - size, MediaPart media)
            Left why -> (left, TextPart ("[image left out: " <> why <> "]"))
        TextContent t -> (left, TextPart t.text)
        _ -> (left, TextPart (jsonText (Aeson.toJSON (withoutBytes item))))

    about :: Aeson.Object
    about = case Aeson.toJSON (resultWithoutImages (withContent result [c | c@(TextContent _) <- result.content])) of
        Aeson.Object o -> KeyMap.filterWithKey (\k v -> k /= "content" && v /= Aeson.Null && not (k == "isError" && v == Aeson.Bool False)) o
        _ -> KeyMap.empty

    -- Neighbouring texts as one: the parts of a result share its cap.
    joinTexts :: [ContentPart] -> [ContentPart]
    joinTexts (TextPart a : TextPart b : rest) = joinTexts (TextPart (a <> "\n" <> b) : rest)
    joinTexts (p : rest) = p : joinTexts rest
    joinTexts [] = []

    jsonText :: Aeson.Value -> Text
    jsonText = LText.toStrict . Aeson.encodeToLazyText

{- | 'resultForModel', where an image also says why it could not be kept, when
that is about the image.
-}
resultWithoutImages :: CallToolResult -> CallToolResult
resultWithoutImages result = withContent shown (zipWith why result.content shown.content)
  where
    shown = resultForModel result
    why (ImageContent i) (ImageContent s)
        | Left reason <- keptImage maxResultImagesBytes i =
            ImageContent (ImageContentImpl (s.data_ <> ": " <> reason) s.mimeType s.annotations)
    why _ s = s

withContent :: CallToolResult -> [Content] -> CallToolResult
withContent r items = CallToolResult items r.isError r.meta r.structuredContent

{- | An image to keep, with its size: PNG, JPEG, GIF or WebP by its bytes, whatever the
server calls it. The type kept is that of the bytes: a provider refuses an
image whose type is wrong, and the web UI must not take a page for an image.
-}
keptImage :: Int -> ImageContentImpl -> Either Text (Int, MediaAttachment)
keptImage left image
    -- Before decoding: 4 characters hold 3 bytes.
    | Text.length encoded `div` 4 * 3 > maxResultImageBytes + 3 = Left tooLarge
    | otherwise = case Base64.decode (Text.encodeUtf8 encoded) of
        Left _ -> Left (declared <> ", its data is not base64")
        Right bytes
            | size > maxResultImageBytes -> Left tooLarge
            | Just mime <- rasterImageMime bytes ->
                if size > left
                    then Left (declared <> ", the images of this result are over " <> byteSizeText maxResultImagesBytes <> " together")
                    else Right (size, MediaAttachment mime encoded Nothing)
            | otherwise -> Left (declared <> ", its bytes are not a PNG, JPEG, GIF or WebP image")
          where
            size = ByteString.length bytes
  where
    encoded = Text.filter (not . isSpace) image.data_
    declared = "declared " <> image.mimeType
    tooLarge = declared <> ", over " <> byteSizeText maxResultImageBytes
