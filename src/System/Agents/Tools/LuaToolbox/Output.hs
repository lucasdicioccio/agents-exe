{-# LANGUAGE OverloadedStrings #-}

{- | What a script prints, kept for the tool result.

The process's standard output is not the script's: @mcp-server@ speaks JSON-RPC
on it, the TUI draws on it. So the functions that write to it, or to the
standard error, write to an 'Output' instead.
-}
module System.Agents.Tools.LuaToolbox.Output (
    Output,
    newOutput,
    registerOutput,
    readOutput,
    maxPrintedBytes,
) where

import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified HsLua as Lua

import System.Agents.Tools.LuaToolbox.Utils (argBytes, decodeLenient, pushModuleFunction)

-- | What was printed: the bytes in between the two ends are only counted.
data Printed = Printed
    { printedTotal :: !Int
    , printedHead :: !BS.ByteString
    , printedTail :: !BS.ByteString
    }

newtype Output = Output (IORef Printed)

newOutput :: IO Output
newOutput = Output <$> newIORef (Printed 0 BS.empty BS.empty)

{- | How much of what a script prints is kept: half from its start, half from
its end. Below the default cap of a tool result, so that the values the script
returns have room next to it.
-}
maxPrintedBytes :: Int
maxPrintedBytes = 2 * keptAtEachEnd

keptAtEachEnd :: Int
keptAtEachEnd = 8 * 1024

appendOutput :: Output -> BS.ByteString -> IO ()
appendOutput (Output ref) bytes = atomicModifyIORef' ref $ \p ->
    let (forHead, forTail) = BS.splitAt (keptAtEachEnd - BS.length (printedHead p)) bytes
     in ( Printed
            { printedTotal = printedTotal p + BS.length bytes
            , printedHead = extend id (printedHead p) forHead
            , printedTail = extend (BS.takeEnd keptAtEachEnd) (printedTail p) forTail
            }
        , ()
        )
  where
    -- a copy, not to hold on to a large string for a slice of it
    extend keep old new
        | BS.null new = old
        | otherwise = BS.copy (keep (old <> keep new))

-- | What was printed so far, or 'Nothing'. Bytes that are not UTF-8 become U+FFFD.
readOutput :: Output -> IO (Maybe Text)
readOutput (Output ref) = render <$> readIORef ref
  where
    render p
        | printedTotal p == 0 = Nothing
        | printedTotal p <= maxPrintedBytes = Just $ decodeLenient (printedHead p <> printedTail p)
        | otherwise =
            let start = dropCutEnd (printedHead p)
                end = BS.dropWhile isContinuation (printedTail p)
                left = printedTotal p - BS.length start - BS.length end
             in Just $
                    decodeLenient start
                        <> "\n[... "
                        <> Text.pack (show left)
                        <> " bytes not shown ...]\n"
                        <> decodeLenient end

    isContinuation b = b .&. 0xC0 == 0x80

    -- without the character the cut went through
    dropCutEnd bytes =
        let (before, continuation) = BS.spanEnd isContinuation bytes
         in case BS.unsnoc before of
                Just (rest, lead) | sequenceLength lead > 1 + BS.length continuation -> rest
                _ -> bytes

    sequenceLength lead
        | lead >= 0xF0 = 4
        | lead >= 0xE0 = 3
        | lead >= 0xC0 = 2
        | otherwise = 1 :: Int

{- | Point @print@, @warn@ and what the @io@ library has left at an 'Output'.
Needs the standard libraries.

@io.stdout@ and @io.stderr@ become tables with the methods that write: the
files they were could be written to, and closed, for the whole process.
-}
registerOutput :: Output -> Lua.State -> IO ()
registerOutput output lstate = Lua.runWith lstate $ do
    status <- Lua.loadbuffer printFunctions (Lua.Name "=print")
    if status /= Lua.OK
        then Lua.throwErrorAsException
        else do
            pushModuleFunction $ do
                bytes <- argBytes (Lua.nthBottom 1)
                Lua.liftIO $ appendOutput output bytes
                pure 0
            Lua.call 1 0

printFunctions :: BS.ByteString
printFunctions =
    "local emit = ...\n\
    \local pack, concat, tostring, type, error = table.pack, table.concat, tostring, type, error\n\
    \local function write(file, ...)\n\
    \  local args = pack(...)\n\
    \  for i = 1, args.n do\n\
    \    local t = type(args[i])\n\
    \    if t ~= 'string' and t ~= 'number' then\n\
    \      error(\"bad argument #\" .. i .. \" to 'write' (string expected, got \" .. (t == 'nil' and 'no value' or t) .. ')', 3)\n\
    \    end\n\
    \  end\n\
    \  emit(concat(args))\n\
    \  return file\n\
    \end\n\
    \local methods = {}\n\
    \function methods.write(file, ...) return (write(file, ...)) end\n\
    \function methods.flush(file) return file end\n\
    \function methods.setvbuf() return true end\n\
    \function methods.close() return true end\n\
    \local function file() return setmetatable({}, {__index = methods, __name = 'FILE*', __metatable = false}) end\n\
    \local stdout = file()\n\
    \io.stdout, io.stderr = stdout, file()\n\
    \function io.write(...) return (write(stdout, ...)) end\n\
    \function io.flush() return stdout end\n\
    \function io.close() return true end\n\
    \function print(...)\n\
    \  local args = pack(...)\n\
    \  for i = 1, args.n do args[i] = tostring(args[i]) end\n\
    \  emit(concat(args, '\\t') .. '\\n')\n\
    \end\n\
    \function warn(...)\n\
    \  local message = concat({...})\n\
    \  if message:sub(1, 1) ~= '@' then emit('Lua warning: ' .. message .. '\\n') end\n\
    \end\n"
