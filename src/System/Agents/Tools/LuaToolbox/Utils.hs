{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module System.Agents.Tools.LuaToolbox.Utils (
    argBytes,
    argText,
    checkBeforeValue,
    decodeLenient,
    luaToJsonValue,
    onlyArgument,
    pushModuleFunction,
    toName,
) where

import Control.Exception (SomeException (..), displayException, evaluate, fromException, throwIO, try)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.Scientific as Scientific
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Vector as Vector
import Foreign.C.Types (CInt (..))
import qualified HsLua as Lua

-- | Convert Text to Lua Name
toName :: Text.Text -> Lua.Name
toName = Lua.Name . Text.encodeUtf8

-------------------------------------------------------------------------------
-- Module functions
-------------------------------------------------------------------------------

{- | Push a Haskell function for scripts to call. An exception in it is an
error in the script, which @pcall@ can catch.

'Lua.pushHaskellFunction' alone turns only a 'Lua.Exception' into an error.
Any other one would leave the call from C, which ends the whole process.
-}
pushModuleFunction :: Lua.HaskellFunction Lua.Exception -> Lua.LuaE Lua.Exception ()
pushModuleFunction fn = Lua.pushHaskellFunction $ do
    lstate <- Lua.state
    Lua.liftIO $
        try (Lua.runWith lstate fn >>= evaluate) >>= \case
            Right n -> pure n
            Left e@(SomeException inner) -> case fromException e of
                Just (luaError :: Lua.Exception) -> throwIO luaError
                Nothing -> throwIO (Lua.Exception (displayException inner))

{- | What to check before handling each value of a conversion between Lua and
JSON: that the script was not stopped (a table can hold the same one twice at
each level, and so be endless in practice), and that the Lua stack has room.
-}
checkBeforeValue :: Lua.LuaE Lua.Exception ()
checkBeforeValue = do
    Lua.checkstack' 10 "a value is nested too deeply"
    lstate <- Lua.state
    stopped <- Lua.liftIO $ c_stopped lstate
    when (stopped /= 0) $
        Lua.failLua "the script was stopped (time limit or cancelled)"

foreign import ccall unsafe "agents_timelimit_stopped"
    c_stopped :: Lua.State -> IO CInt

-------------------------------------------------------------------------------
-- Reading arguments
-------------------------------------------------------------------------------

{- | For a function of one argument: drop the others, as Lua functions do, so
that the argument is on top of the stack (@nil@ when there is none).
-}
onlyArgument :: Lua.LuaE Lua.Exception ()
onlyArgument = Lua.settop 1

{- | The value at an index as bytes, leaving the stack as it was.

'Lua.tostring'' pushes the string it returns, so an index counted from the
top ('Lua.nthTop') names another value right after it. A function that reads
several arguments must use this instead.
-}
argBytes :: Lua.StackIndex -> Lua.LuaE Lua.Exception BS.ByteString
argBytes idx = Lua.tostring' idx <* Lua.pop 1

{- | Like 'argBytes', as text. Bytes that are not UTF-8 become U+FFFD: an
exception thrown under a Lua call would end the process.
-}
argText :: Lua.StackIndex -> Lua.LuaE Lua.Exception Text.Text
argText idx = decodeLenient <$> argBytes idx

-- | Decode UTF-8, with U+FFFD for the bytes that are not.
decodeLenient :: BS.ByteString -> Text.Text
decodeLenient = Text.decodeUtf8With Text.lenientDecode

-------------------------------------------------------------------------------
-- Lua to JSON Conversion
-------------------------------------------------------------------------------

{- | Convert the value at the top of the Lua stack to JSON.

Handles:
* nil -> Null
* boolean -> Bool
* number -> Number (integer if whole number; see 'floatToJson')
* string -> String
* table -> Object or Array (detected by keys)

Fails on a table nested deeper than 'maxNesting', such as one that contains
itself.
-}
luaToJsonValue :: Lua.Lua Aeson.Value
luaToJsonValue = valueAtDepth 0

-- | How deep a table can be nested to become JSON.
maxNesting :: Int
maxNesting = 200

valueAtDepth :: Int -> Lua.Lua Aeson.Value
valueAtDepth depth = do
    when (depth > maxNesting) $
        Lua.failLua $
            "a table that contains itself, or is nested deeper than " <> show maxNesting <> " levels, has no JSON form"
    checkBeforeValue
    ltype <- Lua.ltype (Lua.nthTop 1)
    case ltype of
        Lua.TypeNil -> do
            Lua.pop 1
            pure Aeson.Null
        Lua.TypeBoolean -> do
            b <- Lua.toboolean (Lua.nthTop 1)
            Lua.pop 1
            pure $ Aeson.Bool b
        Lua.TypeNumber -> do
            -- Exact for a Lua integer, and for a float that is a 64-bit
            -- whole number. A double cannot hold every 64-bit integer.
            mInt <- Lua.tointeger (Lua.nthTop 1)
            mNum <- Lua.tonumber (Lua.nthTop 1)
            Lua.pop 1
            case (mInt, mNum) of
                (Just (Lua.Integer i), _) -> pure $ Aeson.Number (fromIntegral i)
                (Nothing, Nothing) -> pure Aeson.Null
                (Nothing, Just (Lua.Number n)) -> floatToJson n
        Lua.TypeString -> do
            s <- Lua.tostring' (Lua.nthTop 1)
            Lua.pop 2 -- tostring' actually pushes the converted string
            pure $ Aeson.String (decodeLenient s)
        Lua.TypeTable -> do
            convertTable (depth + 1)
        _ -> do
            -- For other types (function, userdata, thread, lightuserdata),
            -- convert to string representation, as tostring does
            s <- Lua.tostring' (Lua.nthTop 1)
            Lua.pop 2 -- the value, and the string tostring' pushed
            pure $ Aeson.String (decodeLenient s)

{- | A float outside the 64-bit integers, or with a fraction. JSON has no
infinity: it is written @1.0e9999@ or @-1.0e9999@, which a reader of doubles
takes as one, as the SQLite toolbox does. A NaN has no such form and is an
error.
-}
floatToJson :: Double -> Lua.Lua Aeson.Value
floatToJson n
    | isNaN n = Lua.failLua "a number that is not a number (NaN) has no JSON form"
    | isInfinite n = pure $ Aeson.Number (Scientific.scientific (if n > 0 then 1 else -1) 9999)
    | fromIntegral whole == n = pure $ Aeson.Number (fromIntegral whole)
    | otherwise = pure $ Aeson.Number (Scientific.fromFloatDigits n)
  where
    whole = round n :: Integer

-- | Convert a Lua table to JSON (object or array)
convertTable :: Int -> Lua.Lua Aeson.Value
convertTable depth = do
    -- Check if it's an array (integer keys starting at 1, contiguous)
    isArr <- isArray
    if isArr
        then convertArray depth
        else convertObject depth

{- | Check if the table at top of stack is an array

An array is defined as a table with sequential integer keys starting at 1.
The table is at position 1 (top of stack when this function is called).
We push nil as the first key, then iterate using Lua.next.

Stack layout during iteration:
  - nthTop 3: the table (original)
  - nthTop 2: the current key
  - nthTop 1: the current value

We must check the KEY (nthTop 2) to determine if it's an array index.
-}
isArray :: Lua.Lua Bool
isArray = do
    Lua.pushnil -- first key (pushed onto stack, now at position 1)
    isSequential 1
  where
    isSequential :: Int -> Lua.Lua Bool
    isSequential expectedIdx = do
        -- Lua.next expects the table at the given index (nthTop 2 includes the nil we pushed)
        -- After a successful call, it pops the key and pushes the next key-value pair.
        hasNext <- Lua.next (Lua.nthTop 2)
        if not hasNext
            then pure True -- No more keys, all were sequential integers starting at 1
            else do
                -- After Lua.next succeeds:
                -- Stack: table (nthTop 3), key (nthTop 2), value (nthTop 1)
                -- Check if the KEY is the expected integer index
                isNum <- Lua.isnumber (Lua.nthTop 2) -- Check the KEY, not the value
                if isNum
                    then do
                        mIdx <- Lua.tointeger (Lua.nthTop 2) -- Read the KEY
                        case mIdx of
                            Just idx
                                | idx == fromIntegral expectedIdx -> do
                                    -- Key matches expected index, pop value and continue
                                    Lua.pop 1 -- pop value, keep key for next iteration
                                    isSequential (expectedIdx + 1)
                            _ -> do
                                -- Key is not the expected sequential integer, not an array
                                Lua.pop 2 -- pop key and value
                                pure False
                    else do
                        -- Key is not a number, not an array
                        Lua.pop 2 -- pop key and value
                        pure False

-- | Convert array table to JSON Array
convertArray :: Int -> Lua.Lua Aeson.Value
convertArray depth = do
    vals <- collectArrayValues depth
    pure $ Aeson.Array (Vector.fromList vals)

{- | Collect values from an array table using Lua # operator
Pop the table when done
-}
collectArrayValues :: Int -> Lua.Lua [Aeson.Value]
collectArrayValues depth = do
    -- Get table length using # operator
    len' <- Lua.rawlen (Lua.nthTop 1)

    vals <-
        mapM
            ( \(i :: Integer) -> do
                Lua.pushinteger (fromIntegral i)
                _ <- Lua.gettable (Lua.nthTop 2)
                valueAtDepth depth -- This will pop the value
            )
            [1 .. fromIntegral len']

    Lua.pop 1 -- pop the table
    pure vals

-- | Convert object table to JSON Object
convertObject :: Int -> Lua.Lua Aeson.Value
convertObject depth = do
    -- Pop the table when done
    pairs <- collectObjectPairs depth
    pure $ Aeson.Object (KeyMap.fromList pairs)

collectObjectPairs :: Int -> Lua.Lua [(Aeson.Key, Aeson.Value)]
collectObjectPairs depth = do
    Lua.pushnil -- first key
    go []
  where
    go :: [(Aeson.Key, Aeson.Value)] -> Lua.Lua [(Aeson.Key, Aeson.Value)]
    go acc = do
        hasNext <- Lua.next (Lua.nthTop 2)
        if not hasNext
            then do
                Lua.pop 1 -- pop the table
                pure acc
            else do
                -- Stack: table, key, value
                key <- Lua.tostring' (Lua.nthTop 2)
                Lua.pop 1
                -- Stack: table, key, value, str-key
                -- Stack: table, key, value
                val <- valueAtDepth depth -- This pops the value
                -- Stack: table, key
                go ((Aeson.Key.fromText (decodeLenient key), val) : acc)
