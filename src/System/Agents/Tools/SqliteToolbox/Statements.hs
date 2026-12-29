{-# LANGUAGE OverloadedStrings #-}

{- | The statements in the text of one SQL call.

SQLite itself says where a statement ends (a @;@ in a string, a comment or a
trigger's body ends none): 'withNextStatement' prepares the first one and gives
the text after it, which @Database.SQLite3.prepare@ drops. What is read here is
only what comes before a statement, its first words, and whether anything is
left.
-}
module System.Agents.Tools.SqliteToolbox.Statements (
    SqlText,
    withSqlText,
    isBlank,
    hasSeveral,
    excerpt,
    Next (..),
    withNextStatement,
    TransactionStep (..),
    transactionStep,
    writesRows,
    switchesForeignKeysOff,
) where

import Control.Exception (bracket, throwIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (isAlpha, isAscii, isDigit, toUpper)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import qualified Data.Text.Encoding.Error as TextEnc
import qualified Database.SQLite3 as Direct
import qualified Database.SQLite3.Bindings as Bindings
import qualified Database.SQLite3.Direct as Raw
import Foreign (alloca, minusPtr, nullPtr, peek)

-- | What is left of the text of a call, a zero byte at its end.
newtype SqlText = SqlText ByteString

{- | The text of a call. Nothing when it holds a zero character: SQLite would
take it for the end and never see the rest.
-}
withSqlText :: Text -> Maybe SqlText
withSqlText sql
    | Text.any (== '\0') sql = Nothing
    | otherwise = Just (SqlText (TextEnc.encodeUtf8 sql `BS.snoc` 0))

-- | The text without its zero byte.
content :: SqlText -> ByteString
content (SqlText bytes) = BS.dropEnd 1 bytes

-- | Nothing but white space, comments and semicolons.
isBlank :: SqlText -> Bool
isBlank = BS.null . dropBlank True . content

{- | There is something after a semicolon. It may be a semicolon in a string: for
the wording of an error, before SQLite has said where the statement ends.
-}
hasSeveral :: SqlText -> Bool
hasSeveral = not . BS.null . dropBlank True . BC.dropWhile (/= ';') . dropBlank True . content

-- | The beginning of the next statement on one line, to name it in an error.
excerpt :: SqlText -> Text
excerpt text
    | Text.length line > 80 = Text.take 77 line <> "..."
    | otherwise = line
  where
    line = Text.unwords (Text.words (decode (BS.take 400 (dropBlank True (content text)))))

decode :: ByteString -> Text
decode = TextEnc.decodeUtf8With TextEnc.lenientDecode

-- | The next statement, prepared (Nothing: there was none), and the text after it.
data Next = Next (Maybe Direct.Statement) SqlText

-- | Prepares the next statement, and finalizes it whatever happens to it.
withNextStatement :: Direct.Database -> SqlText -> (Next -> IO a) -> IO a
withNextStatement db@(Raw.Database rawDb) (SqlText bytes) =
    bracket prepareNext (\(Next statement _) -> mapM_ Direct.finalize statement)
  where
    prepareNext =
        BSU.unsafeUseAsCString bytes $ \start ->
            alloca $ \statementPtr ->
                alloca $ \restPtr -> do
                    code <- Bindings.c_sqlite3_prepare_v2 rawDb start (-1) statementPtr restPtr
                    if code /= Bindings.CError 0
                        then do
                            err <- Raw.errcode db
                            Raw.Utf8 details <- Raw.errmsg db
                            throwIO (Direct.SQLError err (decode details) "prepare")
                        else do
                            statement <- peek statementPtr
                            rest <- peek restPtr
                            pure $
                                Next
                                    (if statement == nullPtr then Nothing else Just (Raw.Statement statement))
                                    (SqlText (BS.drop (rest `minusPtr` start) bytes))

-- | A statement that opens or ends a transaction.
data TransactionStep = Begin | Commit | Rollback
    deriving (Show, Eq)

-- | Nothing for any other statement, savepoints and @ROLLBACK TO@ included.
transactionStep :: SqlText -> Maybe TransactionStep
transactionStep text =
    case firstWords 3 (dropBlank True (content text)) of
        "BEGIN" : _ -> Just Begin
        "COMMIT" : _ -> Just Commit
        "END" : _ -> Just Commit
        "ROLLBACK" : more
            | "TO" `elem` more -> Nothing
            | otherwise -> Just Rollback
        _ -> Nothing

{- | An @INSERT@, @UPDATE@, @DELETE@ or @REPLACE@: what SQLite counts the changed
rows of. After any other statement its counter still holds the number of an
earlier one. A @WITH@ may also begin a query: the caller knows whether it writes.
-}
writesRows :: SqlText -> Bool
writesRows text = firstWords 1 (dropBlank True (content text)) `elem` map pure ["INSERT", "UPDATE", "DELETE", "REPLACE", "WITH"]

firstWords :: Int -> ByteString -> [ByteString]
firstWords n bytes
    | n <= 0 || BS.null word = []
    | otherwise = word : firstWords (n - 1) (dropBlank False rest)
  where
    (word, rest) = takeWord bytes

takeWord :: ByteString -> (ByteString, ByteString)
takeWord bytes =
    let (word, rest) = BC.span (\c -> isAscii c && (isAlpha c || isDigit c || c == '_')) bytes
     in (BC.map toUpper word, rest)

{- | @PRAGMA foreign_keys = OFF@ in any of its spellings. In a transaction SQLite
ignores it without an error; outside of one it holds for the connection.
-}
switchesForeignKeysOff :: SqlText -> Bool
switchesForeignKeysOff text =
    word == "PRAGMA" && last (BC.split '.' name) == "FOREIGN_KEYS" && maybe False isOff value
  where
    (word, rest) = takeWord (dropBlank True (content text))
    (rawName, setting) = BC.break (`elem` ("=(;" :: String)) (dropBlank False rest)
    name = plain rawName
    value = case BC.uncons setting of
        Just (c, after) | c `elem` ("=(" :: String) -> Just (plain (BC.takeWhile (`notElem` (");" :: String)) (dropBlank False after)))
        _ -> Nothing
    plain = BC.map toUpper . BC.filter (\c -> not (isSpace c) && c `notElem` ("\"'`[]" :: String)) . BC.takeWhile (/= '-') . dropSign
    dropSign bytes = if BC.take 1 bytes `elem` ["+", "-"] then BS.drop 1 bytes else bytes
    -- the values SQLite reads as true are these and any number but 0
    isOff v = not (v `elem` ["ON", "YES", "TRUE"] || maybe False ((/= 0) . fst) (BC.readInteger v))

{- | Without the white space and comments at its start, as SQLite's tokenizer
reads them, and without semicolons when asked to.
-}
dropBlank :: Bool -> ByteString -> ByteString
dropBlank semicolons = go
  where
    go bytes
        | Just (c, rest) <- BC.uncons bytes, isSpace c || (semicolons && c == ';') = go rest
        | "--" `BS.isPrefixOf` bytes = go (BC.dropWhile (/= '\n') bytes)
        | "/*" `BS.isPrefixOf` bytes = go (BS.drop 2 (snd (BS.breakSubstring "*/" (BS.drop 2 bytes))))
        | byteOrderMark `BS.isPrefixOf` bytes = go (BS.drop 3 bytes)
        | otherwise = bytes
    byteOrderMark = BS.pack [0xEF, 0xBB, 0xBF]

isSpace :: Char -> Bool
isSpace c = c `elem` (" \t\n\f\r" :: String)
