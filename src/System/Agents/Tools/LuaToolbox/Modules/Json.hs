{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | JSON module for LuaToolbox.
module System.Agents.Tools.LuaToolbox.Modules.Json (
    JsonTrace (..),
    registerJsonModule,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Text as AesonText
import Data.Scientific (floatingOrInteger)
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
    str <- Utils.argBytes (Lua.nthTop 1)
    Lua.pop 1
    let textStr = Utils.decodeLenient str
    case Aeson.eitherDecodeStrict' str of
        Left err -> do
            Lua.liftIO $ runTracer tracer (JsonDecodeTrace textStr (Left (Text.pack err)))
            Lua.pushnil
            Lua.pushstring (Text.encodeUtf8 $ Text.pack err)
            pure 2
        Right val -> do
            Lua.liftIO $ runTracer tracer (JsonDecodeTrace textStr (Right val))
            aesonToLuaValue val
            pure 1

-- | Convert Lua value at top of stack to Aeson Value.
luaToAesonValue :: Lua.LuaE Lua.Exception Aeson.Value
luaToAesonValue = do
    Utils.luaToJsonValue

aesonToLuaValue :: Aeson.Value -> Lua.LuaE Lua.Exception ()
aesonToLuaValue v = Utils.checkBeforeValue >> pushAeson v

pushAeson :: Aeson.Value -> Lua.LuaE Lua.Exception ()
pushAeson Aeson.Null = Lua.pushnil
pushAeson (Aeson.Bool b) = Lua.pushboolean b
pushAeson (Aeson.Number n) =
    case floatingOrInteger @Double @Integer n of
        Left d -> Lua.pushnumber (realToFrac d)
        Right i -> Lua.pushinteger (fromIntegral i)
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
