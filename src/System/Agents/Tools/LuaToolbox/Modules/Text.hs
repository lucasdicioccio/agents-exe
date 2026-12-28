{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | UTF-8 text utilities module for LuaToolbox.

@text.find@ and @text.gsub@ have the names of Lua's functions but take exact
text. They answer when Lua's own function would give the same, and are an
error when it would not (see 'patternGuard'): a pattern passed to them used to
replace nothing, without a word. Their last argument, @plain@, asks for exact text.
-}
module System.Agents.Tools.LuaToolbox.Modules.Text (
    TextTrace (..),
    registerTextModule,
) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified HsLua as Lua
import Prod.Tracer (Tracer (..), runTracer)

import System.Agents.Tools.LuaToolbox.Utils (argText, onlyArgument, pushModuleFunction)

stackIdxToInt :: Lua.StackIndex -> Int
stackIdxToInt (Lua.StackIndex n) = fromIntegral n

getStackInt :: Lua.StackIndex -> Int
getStackInt = stackIdxToInt

{- | Trace events for text operations.

These events allow tracking of all text manipulation operations for debugging,
auditing, and monitoring purposes.
-}
data TextTrace
    = -- | Split text by delimiter
      TextSplitTrace !Text !Text ![Text]
    | -- | Find substring position
      TextFindTrace !Text !Text !(Maybe (Int, Int))
    | -- | Global substitution
      TextGsubTrace !Text !Text !Text !Text !Int
    | -- | Trim whitespace
      TextTrimTrace !Text !Text
    | -- | Check if starts with prefix
      TextStartswithTrace !Text !Text !Bool
    | -- | Check if ends with suffix
      TextEndswithTrace !Text !Text !Bool
    | -- | Convert to lowercase
      TextLowerTrace !Text !Text
    | -- | Convert to uppercase
      TextUpperTrace !Text !Text
    | -- | Get string length
      TextLenTrace !Text !Int
    | -- | Get substring
      TextSubTrace !Text !Int !Int !Text
    deriving (Show, Eq)

-- | Register the text module in the Lua state.
registerTextModule :: Tracer IO TextTrace -> Lua.State -> IO ()
registerTextModule tracer lstate = Lua.runWith lstate $ do
    Lua.newtable

    Lua.pushName "split"
    pushModuleFunction (luaSplit tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "trim"
    pushModuleFunction (luaTrim tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "startswith"
    pushModuleFunction (luaStartswith tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "endswith"
    pushModuleFunction (luaEndswith tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "lower"
    pushModuleFunction (luaLower tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "upper"
    pushModuleFunction (luaUpper tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "len"
    pushModuleFunction (luaLen tracer)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "sub"
    pushModuleFunction (luaSub tracer)
    Lua.settable (Lua.nthTop 3)

    -- patternGuard(text, exactFind, exactReplace, decode)
    loaded <- Lua.loadbuffer patternGuard "=text"
    when (loaded /= Lua.OK) Lua.throwErrorAsException
    Lua.pushvalue (Lua.nthTop 2)
    pushModuleFunction (luaExactFind tracer)
    pushModuleFunction (luaExactReplace tracer)
    pushModuleFunction luaDecode
    Lua.call 4 0

    Lua.setglobal (Lua.Name "text")

{- | Defines @text.find@ and @text.gsub@.

Unless @plain@ is given, a search text with characters that are special in a
pattern (or a replacement with a @%@) is also tried as one, with Lua's own
functions. When both readings give the same result, that is the result; when
they differ, the call is an error that shows the two calls to choose from. So
a script written for exact text goes on working, unless Lua would have done
something else with it.

A search text that is not a valid pattern (@'('@) can only be exact text, and
a function or a table as the replacement can only be meant for Lua's @gsub@.

It is Lua, not Haskell, so that the pattern functions are the ones that stop
at the time limit, and an error has the line of the script.
-}
patternGuard :: ByteString
patternGuard =
    Text.encodeUtf8 $
        Text.unlines
            [ "local text, exactFind, exactReplace, decode = ..."
            , "local find, gsub, format = string.find, string.gsub, string.format"
            , "local ulen, uoffset, toint, max = utf8.len, utf8.offset, math.tointeger, math.max"
            , "local type, pcall, error, tostring, select = type, pcall, error, tostring, select"
            , ""
            , "local SPECIAL = '[%^%$%*%+%?%.%(%[%%%-]'"
            , ""
            , "local function str(fn, i, v)"
            , "  local t = type(v)"
            , "  if t == 'string' then return ulen(v) and v or decode(v) end"
            , "  if t == 'number' or t == 'boolean' then return tostring(v) end"
            , "  error('text.' .. fn .. ': argument ' .. i .. ' must be a string, not ' .. t, 3)"
            , "end"
            , ""
            , "local function int(fn, i, v, default)"
            , "  if v == nil then return default end"
            , "  return toint(v) or error('text.' .. fn .. ': argument ' .. i .. ' must be a whole number', 3)"
            , "end"
            , ""
            , "local function quote(s)"
            , "  if #s > 60 then return '...' end"
            , "  return \"'\" .. gsub(gsub(gsub(s, '\\\\', '\\\\\\\\'), \"'\", \"\\\\'\"), '\\n', '\\\\n') .. \"'\""
            , "end"
            , ""
            , "-- Lua finds these errors only when a match gets to them"
            , "local function notAPattern(e)"
            , "  return find(e, 'malformed pattern', 1, true) or find(e, 'unfinished capture', 1, true)"
            , "    or find(e, 'invalid pattern capture', 1, true) or find(e, 'after \\'%f\\' in pattern', 1, true)"
            , "    or find(e, 'invalid capture index', 1, true)"
            , "end"
            , ""
            , "local function mustBeExact(s, old)"
            , "  -- string.gsub takes '(' for a capture that never ends, string.find does not"
            , "  local ok, e = pcall(find, s, old)"
            , "  return not ok and (notAPattern(e) or error(e, 0))"
            , "end"
            , ""
            , "local function refuse(fn, what, pattern, exact)"
            , "  error(format(\"text.%s takes exact text, and as a Lua pattern %s gives another result. Use %s for the pattern, or %s for the exact text\", fn, what, pattern, exact), 3)"
            , "end"
            , ""
            , "local function same(first, last, ok, pfirst, plast, ...)"
            , "  if not ok then return notAPattern(pfirst) or error(pfirst, 0) end"
            , "  return pfirst == first and plast == last and select('#', ...) == 0"
            , "end"
            , ""
            , "function text.find(s, old, init, plain)"
            , "  s, old, init = str('find', 1, s), str('find', 2, old), int('find', 3, init, 1)"
            , "  if old == '' then return nil, 'text.find: the text to find must not be empty' end"
            , "  -- positions count characters here, bytes in string.find"
            , "  if init < 0 then init = ulen(s) + init + 1 end"
            , "  init = max(init, 1)"
            , "  local first, last = exactFind(s, old, init)"
            , "  if not plain and find(old, SPECIAL) then"
            , "    local from = uoffset(s, init)"
            , "    local bfirst = first and uoffset(s, first)"
            , "    local blast = first and uoffset(s, last + 1) - 1"
            , "    if from and not same(bfirst, blast, pcall(find, s, old, from)) then"
            , "      local q = quote(old)"
            , "      refuse('find', q, 'string.find(s, ' .. q .. ')', 'text.find(s, ' .. q .. ', 1, true)')"
            , "    end"
            , "  end"
            , "  if first then return first, last end"
            , "  return nil"
            , "end"
            , ""
            , "function text.gsub(s, old, new, n, plain)"
            , "  s, old, n = str('gsub', 1, s), str('gsub', 2, old), int('gsub', 4, n)"
            , "  if old == '' then return nil, 'text.gsub: the text to replace must not be empty' end"
            , "  if not plain and (type(new) == 'function' or type(new) == 'table') then return gsub(s, old, new, n) end"
            , "  new = str('gsub', 3, new)"
            , "  local result, count = exactReplace(s, old, new, n)"
            , "  if not plain and (find(old, SPECIAL) or find(new, '%', 1, true)) and not mustBeExact(s, old) then"
            , "    local ok, presult, pcount = pcall(gsub, s, old, new, n)"
            , "    if not ok and find(new, '%', 1, true) then"
            , "      -- '50%' and '%20' are no replacements for Lua: only what is matched counts"
            , "      ok, presult, pcount = pcall(gsub, s, old, (gsub(new, '%%', '%%%%')), n)"
            , "    end"
            , "    if not ok then"
            , "      if not notAPattern(presult) then error(presult, 0) end"
            , "    elseif presult ~= result or pcount ~= count then"
            , "      local args = 'gsub(s, ' .. quote(old) .. ', ' .. quote(new)"
            , "      refuse('gsub', quote(old), 'string.' .. args .. ')', 'text.' .. args .. ', nil, true)')"
            , "    end"
            , "  end"
            , "  return result, count"
            , "end"
            ]

-- | Split a string by a delimiter.
luaSplit :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaSplit tracer = do
    str <- getTextArg (Lua.nthBottom 1)
    delim <- getTextArg (Lua.nthBottom 2)
    Lua.settop 0
    if Text.null delim
        then do
            Lua.pushnil
            Lua.pushstring "text.split: the separator must not be empty"
            pure 2
        else do
            let parts = Text.splitOn delim str
            Lua.liftIO $ runTracer tracer (TextSplitTrace str delim parts)
            pushTextList parts
            pure 1

-- | The first place of a text, from a character on: 'patternGuard' checks the arguments.
luaExactFind :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaExactFind tracer = do
    str <- getTextArg (Lua.nthBottom 1)
    needle <- getTextArg (Lua.nthBottom 2)
    skipped <- maybe 0 (subtract 1 . fromIntegral) <$> Lua.tointeger (Lua.nthBottom 3)
    Lua.settop 0
    let (before, found) = Text.breakOn needle (Text.drop skipped str)
        startPos = skipped + Text.length before + 1
        endPos = startPos + Text.length needle - 1
    if Text.null found
        then do
            Lua.liftIO $ runTracer tracer (TextFindTrace str needle Nothing)
            Lua.pushnil
            pure 1
        else do
            Lua.liftIO $ runTracer tracer (TextFindTrace str needle (Just (startPos, endPos)))
            Lua.pushinteger (fromIntegral startPos)
            Lua.pushinteger (fromIntegral endPos)
            pure 2

-- | Replaces a text, at most as often as the 4th argument says.
luaExactReplace :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaExactReplace tracer = do
    str <- getTextArg (Lua.nthBottom 1)
    needle <- getTextArg (Lua.nthBottom 2)
    replacement <- getTextArg (Lua.nthBottom 3)
    limit <- Lua.tointeger (Lua.nthBottom 4)
    Lua.settop 0
    let parts = Text.splitOn needle str
        found = length parts - 1
        count = maybe found (fromIntegral . max 0 . min (fromIntegral found)) limit
        (replaced, kept) = splitAt count parts
        result = Text.concat (concatMap (\part -> [part, replacement]) replaced) <> Text.intercalate needle kept
    Lua.liftIO $ runTracer tracer (TextGsubTrace str needle replacement result count)
    Lua.pushstring (Text.encodeUtf8 result)
    Lua.pushinteger (fromIntegral count)
    pure 2

-- | The text with U+FFFD for the bytes that are not UTF-8.
luaDecode :: Lua.LuaE Lua.Exception Lua.NumResults
luaDecode = do
    str <- getTextArg (Lua.nthBottom 1)
    Lua.settop 0
    Lua.pushstring (Text.encodeUtf8 str)
    pure 1

-- | Trim whitespace from both ends.
luaTrim :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaTrim tracer = do
    onlyArgument
    str <- getTextArg (Lua.nthTop 1)
    Lua.pop 1
    let result = Text.strip str
    Lua.liftIO $ runTracer tracer (TextTrimTrace str result)
    Lua.pushstring (Text.encodeUtf8 result)
    pure 1

-- | Check if string starts with prefix.
luaStartswith :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaStartswith tracer = do
    str <- getTextArg (Lua.nthBottom 1)
    prefix <- getTextArg (Lua.nthBottom 2)
    Lua.settop 0
    let result = prefix `Text.isPrefixOf` str
    Lua.liftIO $ runTracer tracer (TextStartswithTrace str prefix result)
    Lua.pushboolean result
    pure 1

-- | Check if string ends with suffix.
luaEndswith :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaEndswith tracer = do
    str <- getTextArg (Lua.nthBottom 1)
    suffix <- getTextArg (Lua.nthBottom 2)
    Lua.settop 0
    let result = suffix `Text.isSuffixOf` str
    Lua.liftIO $ runTracer tracer (TextEndswithTrace str suffix result)
    Lua.pushboolean result
    pure 1

-- | Convert to lowercase.
luaLower :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaLower tracer = do
    onlyArgument
    str <- getTextArg (Lua.nthTop 1)
    Lua.pop 1
    let result = Text.toLower str
    Lua.liftIO $ runTracer tracer (TextLowerTrace str result)
    Lua.pushstring (Text.encodeUtf8 result)
    pure 1

-- | Convert to uppercase.
luaUpper :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaUpper tracer = do
    onlyArgument
    str <- getTextArg (Lua.nthTop 1)
    Lua.pop 1
    let result = Text.toUpper str
    Lua.liftIO $ runTracer tracer (TextUpperTrace str result)
    Lua.pushstring (Text.encodeUtf8 result)
    pure 1

-- | Get string length.
luaLen :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaLen tracer = do
    onlyArgument
    str <- getTextArg (Lua.nthTop 1)
    Lua.pop 1
    let len = Text.length str
    Lua.liftIO $ runTracer tracer (TextLenTrace str len)
    Lua.pushinteger (fromIntegral len)
    pure 1

-- | Get substring.
luaSub :: Tracer IO TextTrace -> Lua.LuaE Lua.Exception Lua.NumResults
luaSub tracer = do
    top <- Lua.gettop
    let topInt = getStackInt top
    let nargs = topInt
    str <- getTextArg (Lua.nthBottom 1)
    mStart <- if nargs >= 2 then Lua.tointeger (Lua.nthBottom 2) else pure Nothing
    mEnd <- if nargs >= 3 then Lua.tointeger (Lua.nthBottom 3) else pure Nothing
    Lua.pop topInt
    case mStart of
        Nothing -> do
            Lua.pushnil
            Lua.pushstring "Invalid start index"
            pure 2
        Just startIdx' -> do
            let len = Text.length str
            let start = fromIntegral startIdx' - 1
            -- a start before the text is its beginning, as in string.sub
            let actualStart
                    | startIdx' == 0 = 0
                    | start < 0 = max 0 (len + start + 1)
                    | otherwise = start
            let endPos = maybe len (fromIntegral) mEnd
            let actualEnd = if endPos < 0 then len + endPos + 1 else endPos
            if actualStart >= len
                then do
                    Lua.liftIO $ runTracer tracer (TextSubTrace str (fromIntegral startIdx') (maybe (-1) fromIntegral mEnd) "")
                    Lua.pushstring ""
                    pure 1
                else do
                    let result = Text.take (actualEnd - actualStart) (Text.drop actualStart str)
                    Lua.liftIO $ runTracer tracer (TextSubTrace str (fromIntegral startIdx') (maybe (-1) fromIntegral mEnd) result)
                    Lua.pushstring (Text.encodeUtf8 result)
                    pure 1

-- | Helper to get a text argument from the stack.
getTextArg :: Lua.StackIndex -> Lua.LuaE Lua.Exception Text
getTextArg = argText

-- | Push a list of Text values as a Lua table.
pushTextList :: [Text] -> Lua.LuaE Lua.Exception ()
pushTextList items = do
    Lua.newtable
    mapM_
        ( \(i :: Int, txt) -> do
            Lua.pushstring (Text.encodeUtf8 txt)
            Lua.pushinteger (fromIntegral i)
            Lua.insert (Lua.nthTop 2)
            Lua.settable (Lua.nthTop 3)
        )
        (zip [1 ..] items)
