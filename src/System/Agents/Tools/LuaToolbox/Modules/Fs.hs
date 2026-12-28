{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Sandboxed filesystem module for LuaToolbox using unified FileSandbox.

This module provides filesystem operations that are sandboxed using the
unified FileSandbox mechanism from System.Agents.FileSandbox. Key security
features:

* Path canonicalization to prevent symlink traversal attacks
* Predicate-based access control (PathPredicate)
* Unified sandbox validation via validateFileRead/validateFileWrite
* Secure default: AlwaysDeny predicate means NO access by default
* fs.search() to find the lines that contain a text, fs.read() of a range of lines
* fs.patch() for code patching with diff generation

The sandbox configuration comes from FileSandboxConfig which uses
PathPredicate for flexible access control (directories, path patterns, etc.).
-}
module System.Agents.Tools.LuaToolbox.Modules.Fs (
    FsTrace (..),
    registerFsModule,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import qualified HsLua as Lua
import Prod.Tracer (Tracer (..), runTracer)
import System.FilePath (takeDirectory)

import System.Agents.Base (FileSandboxConfig (..))
import System.Agents.FileSandbox (
    AccessResult (..),
    FileSandbox (..),
 )
import qualified System.Agents.FileSandbox.Predicate as Predicate
import System.Agents.Tools.DirectoryListing (ignoredCount)
import System.Agents.Tools.FileSearch (FileOutcome (..), TreeSearch (..), TreeSearchOptions (..), isBinary, searchTree)
import System.Agents.Tools.LuaToolbox.Utils (argBytes, argText, checkBeforeValue, decodeLenient, onlyArgument, pushModuleFunction)
import System.Agents.Tools.ToolFs (FileKind (..), FileStat (..), FsError (..), ToolFs (..), fsDirExists, fsErrorText, fsFileExists, fsReadOrThrow, fsValidateAccess, fsValidateRead, fsValidateWrite)

stackIdxToInt :: Lua.StackIndex -> Int
stackIdxToInt (Lua.StackIndex n) = fromIntegral n

getStackInt :: Lua.StackIndex -> Int
getStackInt = stackIdxToInt

{- | Trace events for filesystem operations.

These events allow tracking of all filesystem operations for debugging,
auditing, and monitoring purposes.
-}
data FsTrace
    = -- | File read operation
      FsReadTrace !FilePath !(Either PathError (Maybe BS.ByteString))
    | -- | Search for a text: how many lines matched
      FsSearchTrace !FilePath !Text !(Either PathError Int)
    | -- | File write operation
      FsWriteTrace !FilePath !Bool !(Maybe String)
    | -- | Path existence check
      FsExistsTrace !FilePath !Bool
    | -- | Directory listing operation
      FsListTrace !FilePath !(Either PathError [FilePath])
    | -- | Directory creation operation
      FsMkdirTrace !FilePath !Bool !(Maybe String)
    | -- | Directory check operation
      FsIsDirTrace !FilePath !Bool
    | -- | File check operation
      FsIsFileTrace !FilePath !Bool
    | -- | File patch operation
      FsPatchTrace !FilePath !Text !Text !Bool !Int !(Maybe String)
    deriving (Show, Eq)

{- | Path validation error types.

These errors provide detailed information about why a path was rejected,
useful for debugging and logging.
-}
data PathError
    = -- | Path is not in the allowed whitelist
      PathNotAllowed FilePath
    | -- | IO error during path validation
      PathIOError FilePath String
    deriving (Show, Eq)

-- | Register the fs module in the Lua state.
registerFsModule :: Tracer IO FsTrace -> ToolFs -> Lua.State -> FileSandboxConfig -> IO ()
registerFsModule tracer fs lstate config = Lua.runWith lstate $ do
    Lua.newtable

    Lua.pushName "read"
    pushModuleFunction (luaRead tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "search"
    pushModuleFunction (luaSearch tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "write"
    pushModuleFunction (luaWrite tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "exists"
    pushModuleFunction (luaExists tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "list"
    pushModuleFunction (luaList tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "mkdir"
    pushModuleFunction (luaMkdir tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "isdir"
    pushModuleFunction (luaIsDir tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "isfile"
    pushModuleFunction (luaIsFile tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.pushName "patch"
    pushModuleFunction (luaPatch tracer fs config)
    Lua.settable (Lua.nthTop 3)

    Lua.setglobal (Lua.Name "fs")

-- | A failed operation as an 'IOException', for the handlers below.
orThrow :: IO (Either FsError a) -> IO a
orThrow act = act >>= either (ioError . userError . Text.unpack . fsErrorText) pure

-- | Create a FileSandbox from config (lightweight, no resource registration).
createSandbox :: FileSandboxConfig -> FileSandbox
createSandbox config =
    FileSandbox
        { sandboxId = error "sandboxId not used for Lua FS"
        , sandboxConfig = config
        , sandboxCreatedAt = error "sandboxCreatedAt not used for Lua FS"
        }

{- | Read a file, or a range of its lines.

fs.read(path) -> the whole content, as it is

fs.read(path, first, last) -> lines first to last, counted from 1 and both
included, without the line break after the last one. Without @last@, up to the
end; a @last@ past the end stops there. A @first@ past the end is an error, so
that a script reading a file in parts knows when to stop.
-}
luaRead :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaRead tracer fs config = do
    Lua.settop 3
    path <- Text.unpack <$> argText (Lua.nthBottom 1)
    first <- argWholeNumber (Lua.nthBottom 2)
    end <- argWholeNumber (Lua.nthBottom 3)
    Lua.settop 0

    result <- liftIO $ case lineRange first end of
        Left why -> pure $ Left $ PathIOError path (Text.unpack why)
        Right range ->
            checkRead fs config path >>= \case
                Left err -> pure (Left err)
                Right () -> case range of
                    Nothing -> either (Left . PathIOError path . Text.unpack . fsErrorText) Right <$> fs.fsRead path
                    Just (from, to) -> (>>= takeLines path from to) <$> readForLines fs path
    liftIO $ runTracer tracer (FsReadTrace path (Just <$> result))
    either pushFailure (\content -> Lua.pushstring content >> pure 1) result
  where
    lineRange NoNumber NoNumber = Right Nothing
    lineRange first end = do
        from <- lineNumber "first" 1 first
        to <- lineNumber "last" maxBound end
        if to < from
            then Left $ usage <> ": last (" <> tshow to <> ") is before first (" <> tshow from <> ")"
            else Right (Just (from, to))

    lineNumber name def = \case
        NoNumber -> Right def
        WholeNumber n | n >= 1 -> Right n
        WholeNumber n -> notALine name (tshow n)
        OtherValue shown -> notALine name shown
    notALine :: Text -> Text -> Either Text Int
    notALine name shown = Left $ usage <> ": " <> name <> " must be a line number, from 1, not " <> shown
    usage = "fs.read(path, first, last)"

    takeLines path from to content = case linesBetween from to content of
        Just part -> Right part
        Nothing ->
            Left . PathIOError path $
                "line " <> show from <> " is past the end of " <> path <> ", which has " <> show (length (BS8.lines content)) <> " lines"

-- | Lines @from@ to @to@, or 'Nothing' when the text ends before @from@.
linesBetween :: Int -> Int -> BS.ByteString -> Maybe BS.ByteString
linesBetween from to content
    | BS.null start = Nothing
    | otherwise = Just $ case afterLines (to - from + 1) start of
        rest
            | upTo <- BS.take (BS.length start - BS.length rest) start ->
                fromMaybe upTo (BS.stripSuffix "\n" upTo)
  where
    start = afterLines (from - 1) content
    afterLines :: Int -> BS.ByteString -> BS.ByteString
    afterLines n bytes
        | n <= 0 || BS.null bytes = bytes
        | otherwise = maybe BS.empty (\i -> afterLines (n - 1) (BS.drop (i + 1) bytes)) (BS8.elemIndex '\n' bytes)

{- | Find the lines that contain a text, exactly as given (no pattern).

fs.search(path, text) -> array of {line, text}, in order; for a directory each
also has its path

fs.search(path, text, around) -> each also has @around@, the exact text of the
line with that many lines before and after it

Bytes are compared, and lines given, as they are in the file. An empty array
may be followed by a note, when there is a likely reason for it.
-}
luaSearch :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaSearch tracer fs config = do
    Lua.settop 3
    path <- Text.unpack <$> argText (Lua.nthBottom 1)
    textType <- Lua.ltype (Lua.nthBottom 2)
    needle <- argBytes (Lua.nthBottom 2)
    around <- argWholeNumber (Lua.nthBottom 3)
    Lua.settop 0

    result <- liftIO $ case searchArguments textType needle around of
        Left why -> pure $ Left $ PathIOError path (Text.unpack why)
        Right n ->
            checkRead fs config path >>= \case
                Left err -> pure (Left err)
                Right () -> do
                    isDir <- fsDirExists fs path
                    found <- if isDir then inDirectory path needle n else inFile path needle n
                    pure $ found >>= notTooMany path
    liftIO $ runTracer tracer (FsSearchTrace path (decodeLenient needle) (length . fst <$> result))
    case result of
        Left err -> pushFailure err
        Right (hits, note) -> do
            Lua.newtable
            forM_ (zip [1 ..] hits) $ \(i, hit) -> do
                checkBeforeValue
                pushHit hit
                Lua.rawseti (Lua.nthTop 2) i
            case note of
                Just txt | null hits -> Lua.pushstring (Text.encodeUtf8 txt) >> pure 2
                _ -> pure 1
  where
    searchArguments textType needle around
        | textType `notElem` [Lua.TypeString, Lua.TypeNumber] = Left $ usage <> ": text must be a string"
        | BS.null needle = Left $ usage <> ": the text to search for must not be empty"
        | BS8.elem '\n' needle = Left $ usage <> ": the text must be part of one line, without a line break"
        | otherwise = case around of
            NoNumber -> Right Nothing
            WholeNumber n | n >= 0 && n <= maxAround -> Right (Just n)
            WholeNumber n -> badAround (tshow n)
            OtherValue shown -> badAround shown
    badAround shown = Left $ usage <> ": around must be a number of lines, 0 to " <> tshow maxAround <> ", not " <> shown
    usage = "fs.search(path, text, around)"

    inFile path needle around =
        readForLines fs path >>= \case
            Left err -> pure (Left err)
            Right bytes
                | isBinary bytes -> pure $ Left $ PathIOError path ("not a text file: " <> path)
                | otherwise -> pure $ Right (matchingLines needle around bytes, patternNote needle)

    inDirectory path needle around = do
        let sandbox = createSandbox config
            allowed p = (== AccessGranted) <$> fsValidateRead fs sandbox p
            opts =
                TreeSearchOptions
                    { treeNamePatterns = []
                    , treeIncludeIgnored = False
                    , treeMaxFiles = Nothing
                    , treeMaxFileBytes = maxBytesInMemory
                    , treeAllowed = allowed
                    }
        searchTree fs opts (matchingLines needle around) path >>= \case
            Left err -> pure $ Left $ PathIOError path (show err)
            Right tree -> do
                let hits = [hit{hitPath = Just f} | (f, Searched ms) <- treeOutcomes tree, hit <- ms]
                    left = length [() | (_, Refused) <- treeOutcomes tree]
                    nIgnored = maybe 0 ignoredCount (treeIgnored tree)
                    notes =
                        maybe [] pure (patternNote needle)
                            <> [tshow left <> " file(s) were not searched: too large, or outside the file sandbox" | left > 0]
                            <> [tshow nIgnored <> " path(s) ignored by git, or build output, were not searched: give such a path to search it" | nIgnored > 0]
                pure $ Right (hits, if null notes then Nothing else Just (Text.intercalate ". " notes))

    -- What Haskell pushes is not held back by the script's memory limit.
    notTooMany path (hits, note)
        | sum (map hitBytes hits) > maxResultBytes =
            Left $ PathIOError path (show (length hits) <> " lines contain the text, too many to return: search for a longer text")
        | otherwise = Right (hits, note)
    hitBytes :: Hit -> Int
    hitBytes hit = 200 + BS.length hit.hitText + maybe 0 BS.length hit.hitAround + maybe 0 length hit.hitPath

    pushHit :: Hit -> Lua.LuaE Lua.Exception ()
    pushHit hit = do
        Lua.newtable
        forM_ hit.hitPath $ \p -> field "path" (Lua.pushstring (Text.encodeUtf8 (Text.pack p)))
        field "line" (Lua.pushinteger (fromIntegral hit.hitLine))
        field "text" (Lua.pushstring hit.hitText)
        forM_ hit.hitAround $ \t -> field "around" (Lua.pushstring t)
    field :: Lua.Name -> Lua.LuaE Lua.Exception () -> Lua.LuaE Lua.Exception ()
    field name pushValue = do
        Lua.pushName name
        pushValue
        Lua.settable (Lua.nthTop 3)

-- | Lines given before and after a match at most.
maxAround :: Int
maxAround = 100

{- | The largest file read to find or count lines, when the sandbox sets no
limit of its own: it is held in memory.
-}
maxBytesInMemory :: Integer
maxBytesInMemory = 256 * 1024 * 1024

-- | How much 'luaSearch' gives a script at most.
maxResultBytes :: Int
maxResultBytes = 64 * 1024 * 1024

data Hit = Hit
    { hitPath :: Maybe FilePath
    , hitLine :: Int
    , hitText :: BS.ByteString
    , hitAround :: Maybe BS.ByteString
    }

-- | The lines of a text that contain another, with the lines around when asked.
matchingLines :: BS.ByteString -> Maybe Int -> BS.ByteString -> [Hit]
matchingLines needle around bytes =
    [ Hit Nothing n l (linesAround n <$> around)
    | (n, l) <- zip [1 ..] (BS8.lines bytes)
    , contains l
    ]
  where
    contains = let split = BS.breakSubstring needle in not . BS.null . snd . split
    allLines = Vector.fromList (BS8.lines bytes)
    linesAround n k =
        let from = max 0 (n - 1 - k)
            to = min (Vector.length allLines) (n + k)
         in BS8.intercalate "\n" (Vector.toList (Vector.slice from (to - from) allLines))

-- | Said when nothing was found and the text looks like a Lua pattern or a regex.
patternNote :: BS.ByteString -> Maybe Text
patternNote needle
    | any (`BS.isInfixOf` needle) signs =
        Just "no line contains this exact text: fs.search takes no patterns. Search for a word of the line, then use string.match on each text"
    | otherwise = Nothing
  where
    signs = ["%s", "%d", "%w", "%a", "%S", "%.", "%-", "%[", "\\s", "\\d", "\\w", "\\b", "\\.", ".*", ".+", ".-", "^", "$", "|"]

-- | Whether a file (or a directory) may be read, and why not.
checkRead :: ToolFs -> FileSandboxConfig -> FilePath -> IO (Either PathError ())
checkRead fs config path =
    fsValidateRead fs (createSandbox config) path >>= \case
        AccessGranted -> pure (Right ())
        AccessDenied (Predicate.FileTooLarge _ size limit) -> pure $ Left $ tooLarge path size limit
        AccessDenied _ -> pure $ Left $ PathNotAllowed path

tooLarge :: FilePath -> Integer -> Integer -> PathError
tooLarge path size limit =
    PathIOError path (path <> " is too large to read: " <> show size <> " bytes, the limit is " <> show limit)

{- | A file's content, to look at its lines. Only a regular file: a directory
has none, and a device or a pipe may never end.
-}
readForLines :: ToolFs -> FilePath -> IO (Either PathError BS.ByteString)
readForLines fs path =
    fs.fsStat path >>= \case
        Left err -> failed (fsErrorText err)
        Right Nothing -> failed (fsErrorText (FsNotFound path))
        Right (Just st) -> case st.fstKind of
            KindDirectory -> failed ("a directory, not a file: " <> Text.pack path)
            KindOther -> failed ("not a regular file: " <> Text.pack path)
            KindFile
                | st.fstSize > maxBytesInMemory -> pure $ Left $ tooLarge path st.fstSize maxBytesInMemory
                | otherwise -> fs.fsRead path >>= either (failed . fsErrorText) (pure . Right)
  where
    failed = pure . Left . PathIOError path . Text.unpack

-- | An optional argument that should be a whole number.
data NumberArg
    = -- | @nil@, or not given
      NoNumber
    | WholeNumber Int
    | -- | Something else, as text
      OtherValue Text

argWholeNumber :: Lua.StackIndex -> Lua.LuaE Lua.Exception NumberArg
argWholeNumber idx =
    Lua.ltype idx >>= \case
        Lua.TypeNil -> pure NoNumber
        Lua.TypeNone -> pure NoNumber
        Lua.TypeTable -> pure $ OtherValue "a table"
        _ ->
            Lua.tointeger idx >>= \case
                Just (Lua.Integer n) -> pure $ WholeNumber (fromIntegral n)
                Nothing -> OtherValue . (\t -> "'" <> Text.take 40 t <> "'") <$> argText idx

-- | A failure as a script sees it: @nil@ and the message.
pushFailure :: PathError -> Lua.LuaE Lua.Exception Lua.NumResults
pushFailure err = do
    Lua.pushnil
    Lua.pushstring $ Text.encodeUtf8 $ Text.pack $ case err of
        PathNotAllowed _ -> show err
        PathIOError _ why -> why
    pure 2

tshow :: Int -> Text
tshow = Text.pack . show

-- | Write file contents with enhanced error handling.
luaWrite :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaWrite tracer fs config = do
    top <- Lua.gettop
    let topInt = getStackInt top
    if topInt < 2
        then do
            Lua.pop topInt
            Lua.pushboolean False
            Lua.pushstring "Usage: fs.write(path, content)"
            liftIO $ runTracer tracer (FsWriteTrace "" False (Just "Usage: fs.write(path, content)"))
            pure 2
        else do
            path <- Text.unpack <$> argText (Lua.nthBottom 1)
            content <- argBytes (Lua.nthBottom 2)
            Lua.pop topInt

            let sandbox = createSandbox config

            -- Validate using unified sandbox
            accessResult <- liftIO $ fsValidateWrite fs sandbox path
            case accessResult of
                AccessDenied _ -> do
                    let errMsg = show $ PathNotAllowed path
                    liftIO $ runTracer tracer (FsWriteTrace path False (Just errMsg))
                    Lua.pushboolean False
                    Lua.pushstring (Text.encodeUtf8 $ Text.pack errMsg)
                    pure 2
                AccessGranted -> do
                    let parentDir = takeDirectory path
                    parentResult <- liftIO $ try $ orThrow (fs.fsMkdir parentDir)
                    case parentResult of
                        Left (e :: IOException) -> do
                            liftIO $ runTracer tracer (FsWriteTrace path False (Just $ show e))
                            Lua.pushboolean False
                            Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show e)
                            pure 2
                        Right () -> do
                            result <- liftIO $ try $ orThrow (fs.fsWrite path content)
                            case result of
                                Left (e :: IOException) -> do
                                    liftIO $ runTracer tracer (FsWriteTrace path False (Just $ show e))
                                    Lua.pushboolean False
                                    Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show e)
                                    pure 2
                                Right () -> do
                                    liftIO $ runTracer tracer (FsWriteTrace path True Nothing)
                                    Lua.pushboolean True
                                    pure 1

-- | Check if path exists.
luaExists :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaExists tracer fs config = do
    -- Get path from top of stack
    onlyArgument
    path <- Text.unpack <$> argText (Lua.nthTop 1)
    Lua.pop 1

    let sandbox = createSandbox config

    -- Validate using unified sandbox
    accessResult <- liftIO $ fsValidateAccess fs sandbox path
    case accessResult of
        AccessDenied _ -> do
            liftIO $ runTracer tracer (FsExistsTrace path False)
            Lua.pushboolean False
            pure 1
        AccessGranted -> do
            fileExists <- liftIO $ fsFileExists fs path
            dirExists <- liftIO $ fsDirExists fs path
            let exists = fileExists || dirExists
            liftIO $ runTracer tracer (FsExistsTrace path exists)
            Lua.pushboolean exists
            pure 1

-- | List directory contents.
luaList :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaList tracer fs config = do
    -- Get path from top of stack
    onlyArgument
    path <- Text.unpack <$> argText (Lua.nthTop 1)
    Lua.pop 1

    let sandbox = createSandbox config

    -- Validate using unified sandbox
    accessResult <- liftIO $ fsValidateAccess fs sandbox path
    case accessResult of
        AccessDenied _ -> do
            let err = PathNotAllowed path
            liftIO $ runTracer tracer (FsListTrace path (Left err))
            Lua.pushnil
            Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show err)
            pure 2
        AccessGranted -> do
            isDir <- liftIO $ fsDirExists fs path
            if not isDir
                then do
                    liftIO $ runTracer tracer (FsListTrace path (Left $ PathIOError path "Not a directory"))
                    Lua.pushnil
                    Lua.pushstring "Not a directory"
                    pure 2
                else do
                    result <- liftIO $ try $ orThrow (fs.fsListNames path)
                    case result of
                        Left (e :: IOException) -> do
                            liftIO $ runTracer tracer (FsListTrace path (Left $ PathIOError path (show e)))
                            Lua.pushnil
                            Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show e)
                            pure 2
                        Right entries -> do
                            liftIO $ runTracer tracer (FsListTrace path (Right entries))
                            pushStringList entries
                            pure 1

-- | Create directory.
luaMkdir :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaMkdir tracer fs config = do
    -- Get path from top of stack
    onlyArgument
    path <- Text.unpack <$> argText (Lua.nthTop 1)
    Lua.pop 1

    let sandbox = createSandbox config

    -- Validate using unified sandbox
    accessResult <- liftIO $ fsValidateWrite fs sandbox path
    case accessResult of
        AccessDenied _ -> do
            let errMsg = show $ PathNotAllowed path
            liftIO $ runTracer tracer (FsMkdirTrace path False (Just errMsg))
            Lua.pushboolean False
            Lua.pushstring (Text.encodeUtf8 $ Text.pack errMsg)
            pure 2
        AccessGranted -> do
            result <- liftIO $ try $ orThrow (fs.fsMkdir path)
            case result of
                Left (e :: IOException) -> do
                    liftIO $ runTracer tracer (FsMkdirTrace path False (Just $ show e))
                    Lua.pushboolean False
                    Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show e)
                    pure 2
                Right () -> do
                    liftIO $ runTracer tracer (FsMkdirTrace path True Nothing)
                    Lua.pushboolean True
                    pure 1

-- | Check if path is a directory.
luaIsDir :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaIsDir tracer fs config = do
    -- Get path from top of stack
    onlyArgument
    path <- Text.unpack <$> argText (Lua.nthTop 1)
    Lua.pop 1

    let sandbox = createSandbox config

    -- Validate using unified sandbox
    accessResult <- liftIO $ fsValidateAccess fs sandbox path
    case accessResult of
        AccessDenied _ -> do
            liftIO $ runTracer tracer (FsIsDirTrace path False)
            Lua.pushboolean False
            pure 1
        AccessGranted -> do
            isDir <- liftIO $ fsDirExists fs path
            liftIO $ runTracer tracer (FsIsDirTrace path isDir)
            Lua.pushboolean isDir
            pure 1

-- | Check if path is a file.
luaIsFile :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaIsFile tracer fs config = do
    -- Get path from top of stack
    onlyArgument
    path <- Text.unpack <$> argText (Lua.nthTop 1)
    Lua.pop 1

    let sandbox = createSandbox config

    -- Validate using unified sandbox
    accessResult <- liftIO $ fsValidateAccess fs sandbox path
    case accessResult of
        AccessDenied _ -> do
            liftIO $ runTracer tracer (FsIsFileTrace path False)
            Lua.pushboolean False
            pure 1
        AccessGranted -> do
            isFile <- liftIO $ fsFileExists fs path
            liftIO $ runTracer tracer (FsIsFileTrace path isFile)
            Lua.pushboolean isFile
            pure 1

{- | Patch a file by replacing search pattern with replacement.

fs.patch(path, search, replace) -> success, error, diff

Returns:
* success: boolean indicating if any replacements were made
* error: empty string on success, error message on failure
* diff: unified diff of changes (or nil if no changes)
-}
luaPatch :: Tracer IO FsTrace -> ToolFs -> FileSandboxConfig -> Lua.LuaE Lua.Exception Lua.NumResults
luaPatch tracer fs config = do
    top <- Lua.gettop
    let topInt = getStackInt top

    if topInt < 3
        then do
            Lua.pop topInt
            Lua.pushboolean False
            Lua.pushstring "Usage: fs.patch(path, search, replace)"
            Lua.pushnil
            liftIO $ runTracer tracer (FsPatchTrace "" "" "" False 0 (Just "Usage: fs.patch(path, search, replace)"))
            pure 3
        else do
            path <- Text.unpack <$> argText (Lua.nthBottom 1)
            search <- argText (Lua.nthBottom 2)
            replace <- argText (Lua.nthBottom 3)
            Lua.pop topInt

            let sandbox = createSandbox config
            accessResult <- liftIO $ fsValidateWrite fs sandbox path
            case accessResult of
                AccessDenied _ -> do
                    let errMsg = show $ PathNotAllowed path
                    liftIO $ runTracer tracer (FsPatchTrace path search replace False 0 (Just errMsg))
                    Lua.pushboolean False
                    Lua.pushstring (Text.encodeUtf8 $ Text.pack errMsg)
                    Lua.pushnil
                    pure 3
                AccessGranted -> do
                    result <- liftIO $ try $ do
                        when (Text.null search) $
                            ioError (userError "the text to search for must not be empty")
                        content <-
                            fsReadOrThrow fs path
                                >>= either (const (ioError (userError ("not a UTF-8 text file: " <> path)))) pure . Text.decodeUtf8'
                        let newContent = Text.replace search replace content
                        let count = Text.count search content
                        if count > 0
                            then do
                                orThrow (fs.fsWrite path (Text.encodeUtf8 newContent))
                                let diff = generateDiff search replace content newContent count
                                pure (True, count, diff)
                            else
                                pure (False, 0, Text.empty)
                    case result of
                        Left (e :: IOException) -> do
                            liftIO $ runTracer tracer (FsPatchTrace path search replace False 0 (Just $ show e))
                            Lua.pushboolean False
                            Lua.pushstring (Text.encodeUtf8 $ Text.pack $ show e)
                            Lua.pushnil
                            pure 3
                        Right (success, count, diff) -> do
                            liftIO $ runTracer tracer (FsPatchTrace path search replace success count Nothing)
                            Lua.pushboolean success
                            if success
                                then do
                                    Lua.pushstring ""
                                    Lua.pushstring
                                        ( Text.encodeUtf8 $
                                            Text.pack $
                                                "Replaced " ++ show count ++ " occurrence(s)\n\n" ++ Text.unpack diff
                                        )
                                else do
                                    Lua.pushstring "Pattern not found"
                                    Lua.pushnil
                            pure 3

{- | Generate a simple unified diff for the patch.

This generates a basic unified diff showing the change made.
For more complex diffs, a proper diff library would be needed.
-}
generateDiff :: Text -> Text -> Text -> Text -> Int -> Text
generateDiff search replace oldContent newContent count =
    let oldLines = Text.lines oldContent
        newLines = Text.lines newContent
        -- Find context (simplified: show first few lines around change)
        contextLines = 3
     in Text.unlines
            [ "--- a/original"
            , "+++ b/modified"
            , "@@ -1," <> Text.pack (show (min contextLines (length oldLines))) <> " +1," <> Text.pack (show (min contextLines (length newLines))) <> " @@"
            , "-" <> search
            , "+" <> replace
            , ""
            , "(Changed " <> Text.pack (show count) <> " occurrence(s))"
            ]

-- | Push a list of strings as a Lua table.
pushStringList :: [String] -> Lua.LuaE Lua.Exception ()
pushStringList items = do
    Lua.newtable
    mapM_
        ( \(i, s) -> do
            Lua.pushstring (Text.encodeUtf8 $ Text.pack s)
            Lua.pushinteger (fromIntegral (i :: Int))
            Lua.insert (Lua.nthTop 2)
            Lua.settable (Lua.nthTop 3)
        )
        (zip [1 ..] items)
