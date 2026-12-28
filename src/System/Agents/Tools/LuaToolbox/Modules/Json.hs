{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | JSON module for LuaToolbox.
module System.Agents.Tools.LuaToolbox.Modules.Json (
    JsonTrace (..),
    registerJsonModule,
    decodeJson,
    aesonToLuaValue,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Text as AesonText
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Vector as Vector
import qualified HsLua as Lua
import Prod.Tracer (Tracer (..), runTracer)

import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified System.Agents.Tools.LuaToolbox.Utils as Utils

{- | Trace events for JSON operations.

These events allow tracking of all JSON encoding/decoding operations for debugging,
auditing, and monitoring purposes.
-}
data JsonTrace
    = -- | JSON encode operation
      JsonEncodeTrace !Aeson.Value !Text
    | -- | JSON decode operation
      JsonDecodeTrace !Text !(Either Text Aeson.Value)
    deriving (Show, Eq)

-- | Register the json module in the Lua state.
registerJsonModule :: Tracer IO JsonTrace -> Lua.State -> IO ()
registerJsonModule tracer lstate = Lua.runWith lstate $ do
    Lua.newtable

    Lua.pushName "encode"
    Utils.pushModuleFunction (luaEncode tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "decode"
    Utils.pushModuleFunction (luaDecode tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.setglobal (Lua.Name "json")

-- | Encode a Lua value to JSON string.
luaEncode :: Tracer IO JsonTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaEncode tracer = do
    Utils.onlyArgument
    jsonVal <- luaToAesonValue
    -- Lua.liftIO $ print jsonVal
    let txt = LazyText.toStrict $ AesonText.encodeToLazyText jsonVal
    Lua.liftIO $ runTracer tracer (JsonEncodeTrace jsonVal txt)
    -- Lua.liftIO $ print txt
    Lua.pushstring (Text.encodeUtf8 txt)
    pure 1

-- | Decode a JSON string to a Lua value.
luaDecode :: Tracer IO JsonTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaDecode tracer = do
    Utils.onlyArgument
    str <- Utils.argBytes (Lua.nthTop 1)
    Lua.pop 1
    let textStr = Utils.decodeLenient str
    case decodeJson str of
        Left err -> do
            Lua.liftIO $ runTracer tracer (JsonDecodeTrace textStr (Left (Text.pack err)))
            Lua.pushnil
            Lua.pushstring (Text.encodeUtf8 $ Text.pack err)
            pure 2
        Right val -> do
            Lua.liftIO $ runTracer tracer (JsonDecodeTrace textStr (Right val))
            aesonToLuaValue val
            pure 1

-- | Read a JSON text, or say why it can't be.
decodeJson :: BS.ByteString -> Either String Aeson.Value
decodeJson str
    | hugeExponent str = Left "a number has an exponent too large to read"
    | otherwise = Aeson.eitherDecodeStrict' str

{- | Whether a number, outside the strings, has an exponent of 19 digits or
more. aeson reads an exponent into an 'Int' and lets it wrap, so that
@1e18446744073709551617@ would be read as 10.
-}
hugeExponent :: BS.ByteString -> Bool
hugeExponent = outside
  where
    outside s = case BS8.uncons (BS8.dropWhile (`notElem` ['"', 'e', 'E']) s) of
        Nothing -> False
        Just ('"', rest) -> inString rest
        Just (_, rest) -> digits (unsigned rest) > 18 || outside rest
    inString s = case BS8.uncons (BS8.dropWhile (`notElem` ['"', '\\']) s) of
        Nothing -> False
        Just ('"', rest) -> outside rest
        Just (_, escaped) -> inString (BS.drop 1 escaped)
    unsigned s = case BS8.uncons s of
        Just (sign, rest) | sign == '+' || sign == '-' -> rest
        _ -> s
    digits = BS.length . BS8.takeWhile isDigit . BS8.dropWhile (== '0')

-- | Convert Lua value at top of stack to Aeson Value.
luaToAesonValue :: Lua.LuaE Lua.Exception Aeson.Value
luaToAesonValue = do
    Utils.luaToJsonValue

-- | Push a JSON value as a Lua value.
aesonToLuaValue :: Aeson.Value -> Lua.LuaE Lua.Exception ()
aesonToLuaValue v = Utils.checkBeforeValue >> pushAeson v

pushAeson :: Aeson.Value -> Lua.LuaE Lua.Exception ()
pushAeson Aeson.Null = Lua.pushnil
pushAeson (Aeson.Bool b) = Lua.pushboolean b
pushAeson (Aeson.Number n) = pushNumber n
pushAeson (Aeson.String t) = Lua.pushstring (Text.encodeUtf8 t)
pushAeson (Aeson.Array arr) = do
    Lua.newtable
    mapM_
        ( \(i :: Int, val) -> do
            aesonToLuaValue val
            Lua.pushinteger (fromIntegral (i + 1))
            Lua.insert (Lua.nthTop 2)
            Lua.settable (Lua.nthTop 3)
        )
        (zip [0 ..] (Vector.toList arr))
pushAeson (Aeson.Object obj) = do
    Lua.newtable
    mapM_
        ( \(k, val) -> do
            Lua.pushstring (Text.encodeUtf8 $ AesonKey.toText k)
            aesonToLuaValue val
            Lua.settable (Lua.nthTop 3)
        )
        (KeyMap.toList obj)

{- | A whole number that fits in a Lua integer (64 bits) is one, exactly.
Any other number is a float: the nearest double, or an infinity when too
large for one.

Both conversions answer a huge exponent without computing @10 ^ exponent@,
unlike 'Scientific.floatingOrInteger'. 'hugeExponent' keeps the exponent far
from the bounds of 'Int'.
-}
pushNumber :: Scientific -> Lua.LuaE Lua.Exception ()
pushNumber n =
    case Scientific.toBoundedInteger n :: Maybe Int64 of
        Just i -> Lua.pushinteger (Lua.Integer i)
        Nothing -> Lua.pushnumber (Lua.Number (Scientific.toRealFloat n))
