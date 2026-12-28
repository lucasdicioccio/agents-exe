{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | How the built-in tools check the arguments of a call, and what they answer
when these are wrong: one plain sentence that names the argument, what the tool
expects there and what it got.

@
missing argument 'what' (a string)
argument 'bindings[0].value': expected an object, but got a string
argument 'limit': expected a whole number, but got a string: send the number without quotes
there is no argument 'max_result', did you mean 'max_results'?
@

It is the style of the script tools ('System.Agents.Tools.ScriptTypes.collectArguments').
A sentence never repeats a value the call gave, which can be long or a secret:
it says what kind of value came. Names the model chose are cut ('quoted').

A tool either describes its arguments ('Arg', 'checkArguments') and reads them
afterwards, or decodes them with their 'Aeson.FromJSON' instance
('decodeArguments'), or both.
-}
module System.Agents.Tools.Arguments (
    -- * Describing arguments
    Arg (..),
    ArgType (..),
    required,
    optional,
    wholeFrom,
    argsOfProperties,

    -- * Checking them
    checkArguments,
    checkArgumentsAmong,
    decodeArguments,
    unreadableArguments,

    -- * Sentences
    invalidArguments,
    missingArgument,
    argumentProblem,
    quoted,
    quotedList,
    nearName,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Char (isControl, isDigit, isSpace)
import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector as Vector
import Text.Read (readMaybe)

import System.Agents.ToolSchema (ParamProperty (..), ParamType (..))

-------------------------------------------------------------------------------
-- Describing arguments
-------------------------------------------------------------------------------

-- | One argument of a tool.
data Arg = Arg
    { argKey :: Text
    , argType :: ArgType
    , argRequired :: Bool
    }
    deriving (Show, Eq)

required, optional :: Text -> ArgType -> Arg
required key ty = Arg key ty True
optional key ty = Arg key ty False

-- | What a tool takes as an argument.
data ArgType
    = AnyValue
    | TextArg
    | -- | A string that is not blank
      FilledText
    | NumberArg
    | -- | A number above 0; the text says of what ("a number of seconds")
      PositiveNumber Text
    | -- | A whole number that fits an 'Int', at least the given one
      WholeNumber (Maybe Int)
    | BoolArg
    | OneOf [Text]
    | ListOf ArgType
    | ObjectWith [Arg]
    | -- | An object whose values are all of one type
      ObjectOf ArgType
    | {- | The tool also reads this as a string: @"true"@, @"12"@, or a single
      string for a list of them
      -}
      OrAsString ArgType
    | -- | A string, a number or a boolean
      Scalar
    deriving (Show, Eq)

-- | A whole number, at least this one.
wholeFrom :: Int -> ArgType
wholeFrom = WholeNumber . Just

{- | The arguments a tool declares to the model. What a declaration leaves open
('OpaqueParamType' of an unknown type, 'MultipleParamType', a verbatim schema)
is not checked.
-}
argsOfProperties :: [ParamProperty] -> [Arg]
argsOfProperties = map (\p -> Arg (propertyKey p) (typeOf (propertyType p)) (propertyRequired p))
  where
    typeOf = \case
        StringParamType -> TextArg
        BoolParamType -> BoolArg
        NumberParamType -> NumberArg
        EnumParamType names -> OneOf names
        ObjectParamType props -> ObjectWith (argsOfProperties props)
        OpaqueParamType "string" -> TextArg
        OpaqueParamType "array" -> ListOf AnyValue
        OpaqueParamType "object" -> ObjectOf AnyValue
        OpaqueParamType _ -> AnyValue
        MultipleParamType _ -> AnyValue
        NullParamType -> AnyValue
        SchemaParamType _ -> AnyValue

-------------------------------------------------------------------------------
-- Checking
-------------------------------------------------------------------------------

-- | 'checkArgumentsAmong' for a tool that takes the same arguments in every call.
checkArguments :: [Arg] -> Aeson.Value -> Either Text Aeson.Object
checkArguments = checkArgumentsAmong []

{- | The arguments of a call when they are right, else the sentence that says
what is wrong.

The names are the tool's other arguments, which mean nothing in this call (they
belong to another capability of the tool): they are neither used nor refused.

@null@ counts as leaving an optional argument out, and so does an empty string
for a number, a boolean, a choice or a list. They are not in the object
returned: models fill in the arguments they don't use.

An argument the tool does not have is refused only when it is a misspelling of
one it has and that the call does not give ('misspelled'). Any other is left
alone, and named only when the call is refused for something else.
-}
checkArgumentsAmong :: [Text] -> [Arg] -> Aeson.Value -> Either Text Aeson.Object
checkArgumentsAmong otherNames args = \case
    Aeson.Object given
        | not (null missing) -> Left (missingSentence missing <> unknownNote given)
        | (sentence : _) <- mapMaybe (typeProblem given) args -> Left sentence
        | ((name, meant) : _) <- [(n, m) | n <- unknown given, Just m <- [misspelled n (absent given)]] ->
            Left ("there is no argument " <> quoted name <> ", did you mean " <> quoted meant <> "?")
        | otherwise -> Right (KeyMap.filterWithKey (\k v -> not (leftOut (Key.toText k) v)) given)
      where
        missing = [a | a <- args, argRequired a, not (KeyMap.member (Key.fromText (argKey a)) given)]
    other -> Left (notAnObject (map argKey args) other)
  where
    known = map argKey args
    unknown given = [k | k <- map Key.toText (KeyMap.keys given), k `notElem` known, k `notElem` otherNames]
    absent given = [k | k <- known, not (KeyMap.member (Key.fromText k) given)]

    leftOut key v = case find ((== key) . argKey) args of
        Just a -> not (argRequired a) && isLeftOut (argType a) v
        Nothing -> False

    typeProblem given a = do
        v <- KeyMap.lookup (Key.fromText (argKey a)) given
        if not (argRequired a) && isLeftOut (argType a) v
            then Nothing
            else mismatch (argKey a) (argType a) v

    -- The unknown arguments of a call that lacks one: one of them is often it.
    unknownNote given = case take 3 (unknown given) of
        [] -> ""
        names ->
            Text.concat ["; there is no argument " <> quoted n <> maybe "" (\m -> ", did you mean " <> quoted m <> "?") (nearName n (absent given)) | n <- names]

missingSentence :: [Arg] -> Text
missingSentence = \case
    [a] -> missingArgument (argKey a) <> kind a
    as -> "missing arguments " <> andList [quoted (argKey a) <> kind a | a <- as]
  where
    kind a = " (" <> expectation (argType a) <> ")"

-- | Whether a value stands for leaving an optional argument out.
isLeftOut :: ArgType -> Aeson.Value -> Bool
isLeftOut ty v = case v of
    Aeson.Null -> True
    Aeson.String "" -> case ty of
        TextArg -> False
        AnyValue -> False
        Scalar -> False
        ObjectWith _ -> False
        ObjectOf _ -> False
        _ -> True
    _ -> False

-- | What is wrong with a value, at this place among the arguments.
mismatch :: Text -> ArgType -> Aeson.Value -> Maybe Text
mismatch place ty v = case (ty, v) of
    (AnyValue, _) -> Nothing
    (TextArg, Aeson.String _) -> Nothing
    (FilledText, Aeson.String t)
        | Text.any (not . isSpace) t -> Nothing
        | otherwise -> wrongAs "an empty string"
    (NumberArg, Aeson.Number _) -> Nothing
    (PositiveNumber _, Aeson.Number n)
        | Scientific.coefficient n > 0 -> Nothing
        | otherwise -> wrongAs (numberKind n)
    (WholeNumber lowest, Aeson.Number n) -> case Scientific.toBoundedInteger n :: Maybe Int of
        Just i | maybe True (<= i) lowest -> Nothing
        _ -> wrongAs (numberKind n)
    (BoolArg, Aeson.Bool _) -> Nothing
    (OneOf names, Aeson.String t)
        | t `elem` names -> Nothing
        | otherwise -> Just (argumentProblem place ("expected " <> expectation ty <> ", but got another string" <> maybe "" (\n -> ": did you mean " <> quoted n <> "?") (nearName t names)))
    (ListOf item, Aeson.Array items) ->
        listToMaybe (mapMaybe (\(i, x) -> mismatch (place <> "[" <> tshow i <> "]") item x) (zip [0 :: Int ..] (toList items)))
    (ObjectWith fields, Aeson.Object o) -> listToMaybe (mapMaybe (field o) fields)
    (ObjectOf item, Aeson.Object o) ->
        listToMaybe (mapMaybe (\(k, x) -> mismatch (place <> "." <> cut 40 (Key.toText k)) item x) (KeyMap.toList o))
    (OrAsString inner, Aeson.String t) -> asString inner t
    (OrAsString inner, _) -> mismatch place inner v
    (Scalar, Aeson.String _) -> Nothing
    (Scalar, Aeson.Number _) -> Nothing
    (Scalar, Aeson.Bool _) -> Nothing
    _ -> wrongAs (valueKind v)
  where
    wrongAs got = Just (argumentProblem place ("expected " <> expectation ty <> ", but got " <> got <> hint ty v))
    field o a = case KeyMap.lookup (Key.fromText (argKey a)) o of
        Nothing
            | argRequired a -> Just (missingSentence [a{argKey = here}])
            | otherwise -> Nothing
        Just x
            | not (argRequired a) && isLeftOut (argType a) x -> Nothing
            | otherwise -> mismatch here (argType a) x
      where
        here = place <> "." <> argKey a
    asString inner t = case inner of
        BoolArg | Text.toLower (Text.strip t) `elem` ["true", "false"] -> Nothing
        WholeNumber _ | Just n <- (readMaybe (Text.unpack (Text.strip t)) :: Maybe Int) -> mismatch place inner (Aeson.Number (fromIntegral n))
        ListOf TextArg -> Nothing
        _ -> mismatch place inner (Aeson.String t)

-- | How to send a value that came in the wrong form, when that is clear.
hint :: ArgType -> Aeson.Value -> Text
hint ty v = case (ty, v) of
    (OrAsString inner, _) -> hint inner v
    (NumberArg, Aeson.String t) | isJust (numberIn t) -> bareNumber
    (PositiveNumber _, Aeson.String t) | isJust (numberIn t) -> bareNumber
    (WholeNumber _, Aeson.String t) | isJust (numberIn t) -> bareNumber
    (BoolArg, Aeson.String t) | Text.toLower (Text.strip t) `elem` ["true", "false"] -> ": send true or false without quotes"
    (ListOf _, Aeson.String t)
        | Just (Aeson.Array _) <- jsonIn t -> ": send the array itself, not a string that holds it"
    (ListOf TextArg, Aeson.String _) -> ": send [\"...\"], an array with the string in it"
    (ObjectWith _, Aeson.String t) | Just (Aeson.Object _) <- jsonIn t -> bareObject
    (ObjectOf _, Aeson.String t) | Just (Aeson.Object _) <- jsonIn t -> bareObject
    (TextArg, _) -> asText
    (FilledText, _) -> asText
    (OneOf _, _) -> asText
    _ -> ""
  where
    bareNumber = ": send the number without quotes"
    bareObject = ": send the object itself, not a string that holds it"
    asText = case v of
        Aeson.Number _ -> ": put it in quotes"
        Aeson.Bool _ -> ": put it in quotes"
        _ -> ""

numberIn :: Text -> Maybe Scientific.Scientific
numberIn t
    | Text.length s < 40, Text.any isDigit s = readMaybe (Text.unpack s)
    | otherwise = Nothing
  where
    s = Text.strip t

jsonIn :: Text -> Maybe Aeson.Value
jsonIn = Aeson.decodeStrict . Text.encodeUtf8

expectation :: ArgType -> Text
expectation = \case
    AnyValue -> "any value"
    TextArg -> "a string"
    FilledText -> "a string that is not empty"
    NumberArg -> "a number"
    PositiveNumber what -> what <> " above 0"
    WholeNumber Nothing -> "a whole number"
    WholeNumber (Just n) -> "a whole number from " <> tshow n
    BoolArg -> "true or false"
    OneOf [name] -> quoted name
    OneOf names -> "one of " <> quotedList names
    ListOf TextArg -> "an array of strings"
    ListOf _ -> "an array"
    ObjectWith _ -> "an object"
    ObjectOf _ -> "an object"
    OrAsString inner -> expectation inner
    Scalar -> "a string, a number or a boolean"

valueKind :: Aeson.Value -> Text
valueKind = \case
    Aeson.Object _ -> "an object"
    Aeson.Array _ -> "an array"
    Aeson.String _ -> "a string"
    Aeson.Number _ -> "a number"
    Aeson.Bool _ -> "a boolean"
    Aeson.Null -> "null"

numberKind :: Scientific.Scientific -> Text
numberKind n
    | Scientific.coefficient n < 0 = "a number below 0"
    | Scientific.coefficient n == 0 = "0"
    -- not 'Scientific.isInteger', which is slow for 1e1000000000
    | Scientific.base10Exponent n > 18 = "a number that is too large"
    | not (Scientific.isInteger n) = "a number with a fraction"
    | isJust (Scientific.toBoundedInteger n :: Maybe Int) = "a smaller one"
    | otherwise = "a number that is too large"

-------------------------------------------------------------------------------
-- Decoding
-------------------------------------------------------------------------------

{- | Decode with a 'Aeson.FromJSON' instance; a failure is a sentence, with the
place written as in @with.what@ and @bindings[0].arg@. The text an instance
gives to 'fail' is taken as it is.
-}
decodeArguments :: (Aeson.FromJSON a) => Aeson.Value -> Either Text a
decodeArguments val = case Aeson.ifromJSON val of
    Aeson.ISuccess a -> Right a
    Aeson.IError path message -> Left (explained path (Text.pack message))
  where
    explained path message
        | Just key <- between "key \"" "\" not found" message =
            missingArgument (joined (path <> [Aeson.Key (Key.fromText key)]))
        | null path, not (isObject val) = notAnObject [] val
        | Just word <- between "expected " ", but encountered " message
        , Just ty <- lookup word jsonWords =
            maybe (at path ("expected " <> expectation ty)) id (mismatch (joined path) ty (valueAt path))
        | "value is either floating or will cause over or underflow" `Text.isInfixOf` message
        , Just sentence <- mismatch (joined path) (WholeNumber Nothing) (valueAt path) =
            sentence
        -- aeson's own words, about a type of this program
        | any (`Text.isInfixOf` message) ["parsing ", "constructor", "encountered"] = at path "this value does not have the form expected here"
        | otherwise = at path message

    at [] sentence = sentence
    at path sentence = argumentProblem (joined path) sentence

    joined = Text.dropWhile (== '.') . Text.concat . map element
    element = \case
        Aeson.Key k -> "." <> cut 40 (Key.toText k)
        Aeson.Index i -> "[" <> tshow i <> "]"

    valueAt = foldl step val
    step v = \case
        Aeson.Key k | Aeson.Object o <- v, Just x <- KeyMap.lookup k o -> x
        Aeson.Index i | Aeson.Array xs <- v, Just x <- xs Vector.!? i -> x
        _ -> Aeson.Null

    isObject = \case
        Aeson.Object _ -> True
        _ -> False

    -- As aeson names the kinds of JSON values, and some of its decoders.
    jsonWords =
        [ ("Object", ObjectOf AnyValue)
        , ("Array", ListOf AnyValue)
        , ("String", TextArg)
        , ("Number", NumberArg)
        , ("Bool", BoolArg)
        , ("Boolean", BoolArg)
        ]

-- | The text between the first of one marker and the next of another.
between :: Text -> Text -> Text -> Maybe Text
between open close t = case Text.breakOn open t of
    (_, rest)
        | not (Text.null rest)
        , (inner, after) <- Text.breakOn close (Text.drop (Text.length open) rest)
        , not (Text.null after) ->
            Just inner
    _ -> Nothing

notAnObject :: [Text] -> Aeson.Value -> Text
notAnObject names v =
    "the arguments must be a JSON object" <> example <> ", but got " <> valueKind v <> holdsOne
  where
    example = case names of
        (n : _) -> " like {\"" <> n <> "\": ...}"
        [] -> ""
    holdsOne = case v of
        Aeson.String t | Just (Aeson.Object _) <- jsonIn t -> ": send the object itself, not a string that holds it"
        _ -> ""

{- | What to answer a call whose arguments are not JSON: the text the model
sent, or 'Nothing' when it is JSON.
-}
unreadableArguments :: Text -> Maybe Text
unreadableArguments raw
    | Text.all isSpace raw = Just "the arguments are empty: send a JSON object, {} when there is nothing to say"
    | otherwise = case Aeson.eitherDecodeStrict bytes :: Either String Aeson.Value of
        Right _ -> Nothing
        Left _
            | cutOff -> Just ("the arguments are not valid JSON: they stop before the end, after " <> tshow (Text.length raw) <> " characters. Send them again, whole; shorter if they were long")
            | otherwise -> Just "the arguments are not valid JSON: send one JSON object, with names and strings in double quotes, and in a string \\\" for a quote, \\\\ for a backslash and \\n for a line break"
  where
    bytes = Text.encodeUtf8 raw
    -- Whether every string, object and list that was opened was closed.
    cutOff = open (Text.unpack raw) (0 :: Int)
    open s depth = case s of
        [] -> depth > 0
        '"' : rest -> inString rest depth
        c : rest
            | c `elem` ("{[" :: String) -> open rest (depth + 1)
            | c `elem` ("}]" :: String) -> open rest (depth - 1)
            | otherwise -> open rest depth
    inString s depth = case s of
        [] -> True
        '\\' : _ : rest -> inString rest depth
        '\\' : [] -> True
        '"' : rest -> open rest depth
        _ : rest -> inString rest depth

-------------------------------------------------------------------------------
-- Sentences
-------------------------------------------------------------------------------

-- | What a refused call is answered, given what is wrong.
invalidArguments :: Text -> Text
invalidArguments = ("invalid arguments: " <>)

missingArgument :: Text -> Text
missingArgument name = "missing argument " <> quoted name

-- | A problem with the argument at this place.
argumentProblem :: Text -> Text -> Text
argumentProblem place problem = "argument '" <> place <> "': " <> problem

{- | A name or an identifier from the call, in quotes: cut when it is long, on
one line.
-}
quoted :: Text -> Text
quoted t = "'" <> cut 60 t <> "'"

cut :: Int -> Text -> Text
cut size t
    | Text.length clean > size = Text.take size clean <> "..."
    | otherwise = clean
  where
    clean = Text.map (\c -> if isControl c then ' ' else c) (Text.take (size + 1) t)

quotedList :: [Text] -> Text
quotedList = Text.intercalate ", " . map quoted

andList :: [Text] -> Text
andList = \case
    [] -> ""
    [a] -> a
    as -> Text.intercalate ", " (init as) <> " and " <> last as

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- Names that are close
-------------------------------------------------------------------------------

{- | The name a misspelled one stands for: the same but for case, @_@ and @-@,
or with a letter or two wrong when it is long enough for that to be no accident.
-}
misspelled :: Text -> [Text] -> Maybe Text
misspelled name names = case sortOn fst [(d, n) | n <- names, Just d <- [distance n]] of
    ((_, n) : _) -> Just n
    [] -> Nothing
  where
    distance n
        | a == b = Just 0
        | shortest >= 4, Text.length a <= 60, d <= min 2 (shortest `div` 3) = Just d
        | otherwise = Nothing
      where
        (a, b) = (plain name, plain n)
        shortest = min (Text.length a) (Text.length b)
        d = editDistance a b

{- | Like 'misspelled', and also a name that holds the other (@file_path@ and
@path@): good enough for a suggestion, not to refuse a call.
-}
nearName :: Text -> [Text] -> Maybe Text
nearName name names = case misspelled name names of
    Just n -> Just n
    Nothing -> find (\n -> holds (plain name) (plain n) || holds (plain n) (plain name)) names
  where
    holds a b = Text.length b >= 4 && Text.length a <= 60 && b `Text.isInfixOf` a

plain :: Text -> Text
plain = Text.toLower . Text.filter (`notElem` ("_- " :: String))

-- | Levenshtein distance between two texts.
editDistance :: Text -> Text -> Int
editDistance a b = last (foldl step [0 .. Text.length b] (Text.unpack a))
  where
    step row x = scanl (next x) (firstOf row + 1) (zip3 (Text.unpack b) row (drop 1 row))
    next x left (y, diagonal, up) = minimum [left + 1, up + 1, diagonal + (if x == y then 0 else 1)]
    firstOf row = case row of
        (p : _) -> p
        [] -> 0
