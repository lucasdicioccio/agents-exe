{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The @givenAddresses@ decorator: a tool that opens an address opens only
one the session was given, not one the model made up.

Opening an address tells its site that address, which can carry text of the
session. So a page that misleads the model could have it send text out by
"reading" an address of its own. This check, done before the tool runs,
leaves only the addresses that already stand in what a person wrote to the
session, or in a result of a tool the rule names.

What it reads is the session, so it depends on who wrote each part of it.
A user turn also carries text no person wrote: late results of background
calls, mail of other sessions, the prompt of a tail call or a compaction,
the first message of a helper. All of these are left out ('userTexts').
In doubt, an address is not given.
-}
module System.Agents.Session.GivenAddresses (
    givenAddressRefusal,
    guardPortal,

    -- * Parts, for tests
    addressGiven,
    addressesOf,
) where

import Control.Monad (guard)
import qualified Data.Aeson as Aeson
import Data.Char (isAlphaNum, isAscii, isAsciiUpper, isControl, isMark, isSpace, toLower)
import Data.Foldable (toList)
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import System.Agents.Base (newConversationId)
import System.Agents.Media.Types (ContentPart (..))
import System.Agents.Session.AgentConfig (argAtPath)
import System.Agents.Session.Base (ToolCallPolicy, flattenDisposition)
import System.Agents.Session.Compat (parseToolCallFromLlmToolCall)
import System.Agents.Session.Types
import System.Agents.Tools.Context (ToolCall (..), ToolExecutionContext (..), ToolPortal, ToolResult (..), mkMinimalContext)

{- | Why a call is refused by the 'WithGivenAddresses' among its decorators,
as the result the model gets; 'Nothing' when it may run. Every such
decorator must accept the call.
-}
givenAddressRefusal :: ToolExecutionContext -> [Decorator] -> LlmToolCall -> Maybe UserToolResponse
givenAddressRefusal ctx decorators call =
    listToMaybe $ mapMaybe refusal [rule | WithGivenAddresses rule <- decorators]
  where
    refusal rule = case parseToolCallFromLlmToolCall call of
        Nothing -> Just $ TextResponse "refused: the arguments of this call could not be read, so it was not made."
        Just (ToolCall toolName args) -> TextResponse <$> refusalOf ctx.ctxSessionSoFar rule toolName args

refusalOf :: Maybe Session -> GivenAddresses -> Text -> Aeson.Value -> Maybe Text
refusalOf mSession rule toolName args = case argAtPath rule.gaArgument args >>= addressArgument of
    Nothing ->
        Just $ "refused: " <> toolName <> " was not called. Its argument \"" <> rule.gaArgument <> "\" must be an address, or a list of addresses."
    Just asked
        | Just sess <- mSession, all (addressGiven rule toolName sess) asked -> Nothing
        | otherwise ->
            Just $
                "refused: "
                    <> toolName
                    <> " was not called, because this session was not given that address. It opens only an address that stands, character for character, in "
                    <> sources
                    <> ". Copy one from there exactly, without shortening it or adding to it. If there is none, say so in your answer and ask for the address."
  where
    addressArgument v = case v of
        Aeson.String t -> Just [t]
        Aeson.Array items | not (null items) -> traverse text (toList items)
        _ -> Nothing
    text v = case v of
        Aeson.String t -> Just t
        _ -> Nothing
    tools = filter (/= toolName) rule.gaFrom
    sources = Text.intercalate " or in " (["a user message" | rule.gaUserMessages] <> ["a result of " <> Text.intercalate ", " tools | not (null tools)] <> ["nothing (no source is allowed here)" | not rule.gaUserMessages, null tools])

{- | A tool portal under the same check: a script (@tools.call@ in Lua) is
as much the model's writing as a call of its own.
-}
guardPortal :: ToolCallPolicy -> ToolPortal -> ToolPortal
guardPortal policy portal mCtx call = do
    -- Without a caller's context there is no session, which gave nothing.
    ctx <- maybe (mkMinimalContext <$> newSessionId <*> newConversationId <*> newTurnId <*> pure portal) pure mCtx
    case refused ctx of
        Just msg -> pure $ ToolResult (Aeson.object [("type", "error"), ("error", Aeson.String msg)]) 0 "refused"
        Nothing -> portal mCtx call
  where
    asLlmCall =
        LlmToolCall $
            Aeson.object
                [ ("id", "portal")
                , ("type", "function")
                , ("function", Aeson.object [("name", Aeson.String (callToolName call)), ("arguments", callArgs call)])
                ]
    -- The arguments are read from the portal's own call: what will run.
    refused ctx =
        listToMaybe $
            mapMaybe
                (\rule -> refusalOf ctx.ctxSessionSoFar rule (callToolName call) (callArgs call))
                [rule | WithGivenAddresses rule <- fst (flattenDisposition (policy ctx asLlmCall))]

-------------------------------------------------------------------------------
-- What a session was given
-------------------------------------------------------------------------------

data Standing = Unknown | WrittenByModel | Given
    deriving (Eq)

{- | Whether an address was given to a session, for a call of the named tool.

Read from the oldest turn on. An address that the model wrote in the
arguments of some call before anything gave it (a note it posts, say) is
not given by a tool's result that shows it afterwards: that would only be
the model's own text coming back. A user message still gives it. The calls
of the checked tool itself do not count as writing: they were refused.
-}
addressGiven :: GivenAddresses -> Text -> Session -> Text -> Bool
addressGiven rule toolName sess asked =
    foldl' standing Unknown (reverse sess.turns) == Given
  where
    standing Given _ = Given
    standing before turn = case turn of
        LlmTurn content _
            | any writes content.llmToolCalls -> WrittenByModel
            | otherwise -> before
        UserTurn c _ -> give before (userTexts c.userQuery c.userMail) (results c.userMail c.userToolResponses)
        PartialUserTurn c _ ->
            give before (userTexts c.pUserQuery c.pUserMail) $
                results c.pUserMail [(tc.tcCall, r) | tc <- c.pTrackedToolCalls, isFinalToolCallState tc.tcState, Just r <- [tc.tcResult]]

    give before fromUser fromTools
        | rule.gaUserMessages && any showsAsked fromUser = Given
        | before /= WrittenByModel && any showsAsked fromTools = Given
        | otherwise = before

    showsAsked txt = asked `elem` addressesOf txt

    writes call =
        llmToolCallName call /= toolName
            && any (asked `Text.isInfixOf`) (maybe [] (leaves . callArgs) (parseToolCallFromLlmToolCall call))

    results mail answered =
        [ txt
        | (call, response) <- answered
        , let source = llmToolCallName call
        , source /= toolName
        , source `elem` rule.gaFrom
        , txt <- responseTexts (hasMail mail) response
        ]

{- | What a person wrote in a user turn: its query up to the first text the
runtime added, and the mail that came from a user.
-}
userTexts :: Maybe UserQuery -> [Envelope] -> [Text]
userTexts query mail =
    maybe [] (\q -> [cutAt (runtimeMarks <> (if hasMail mail then mailMarks else [])) q.queryText]) query
        <> [q.queryText | e <- mail, FromUser _ <- [e.envFrom], UserMessage q <- [e.envBody]]

{- | How the text starts that the runtime puts in a user turn, all of it
possibly the model's: late results
('System.Agents.Session.Step.lateResultsQuery'), the frame of a tail call or
compaction ('System.Agents.Session.Continue.continuationHeader') and the
first message of a detached helper
('System.Agents.Tools.Helpers.detachedHelperHeader').
-}
runtimeMarks :: [Text]
runtimeMarks =
    [ "Background tool calls finished since their placeholder responses:"
    , "[continued from session "
    , "[detached helper session "
    ]

-- | How rendered mail starts ('System.Agents.Session.Step.mailQuery').
mailMarks :: [Text]
mailMarks = ["[mail ", "[helper "]

hasMail :: [Envelope] -> Bool
hasMail = not . null

cutAt :: [Text] -> Text -> Text
cutAt marks txt = foldl' (\t mark -> fst (Text.breakOn mark t)) txt marks

{- | The texts of a tool's result. A turn's mail may have been added to its
last result (@mailInToolResult@), so with mail a result ends where a piece
of mail could start.
-}
responseTexts :: Bool -> UserToolResponse -> [Text]
responseTexts withMail response = case response of
    TextResponse t -> [cut t]
    JsonResponse v -> leaves v
    MediaResponse _ -> []
    MixedResponse parts -> untilMail [t | TextPart t <- parts]
  where
    cut = if withMail then cutAt mailMarks else id
    untilMail ts
        | withMail = case break (\t -> cut t /= t) ts of
            (before, t : _) -> before <> [cut t]
            (before, []) -> before
        | otherwise = ts

-------------------------------------------------------------------------------
-- Addresses in a text
-------------------------------------------------------------------------------

-- | The strings of a JSON value, names of fields included.
leaves :: Aeson.Value -> [Text]
leaves v = case v of
    Aeson.String t -> [t]
    Aeson.Array items -> concatMap leaves (toList items)
    Aeson.Object o -> concat [AesonKey.toText k : leaves x | (k, x) <- KeyMap.toList o]
    _ -> []

{- | The @http@ and @https@ addresses that stand in a text, each as a whole:
neither the start of a longer one, nor one inside the query of another. An
address ends at a space, a quote or another character no address holds; the
punctuation of a sentence after it may or may not be a part of it, so both
readings are given. A text that is JSON is read as what it says, with its
escapes undone.
-}
addressesOf :: Text -> [Text]
addressesOf txt = case json of
    Just v -> concatMap addressesOf (leaves v)
    Nothing -> concatMap readings (runs txt)
  where
    json = do
        (c, _) <- Text.uncons (Text.stripStart txt)
        guard (c `elem` ['{', '[', '"'])
        Aeson.decodeStrict (Text.encodeUtf8 txt)

    -- Runs of characters an address may hold. One that a \u or \/ escape
    -- cuts is dropped: it is only the start of an address.
    runs t = case Text.uncons (Text.dropWhile (not . addressChar) t) of
        Nothing -> []
        Just _ ->
            let (run, rest) = Text.span addressChar (Text.dropWhile (not . addressChar) t)
             in [run | not (any (`Text.isPrefixOf` rest) ["\\u", "\\/"])] <> runs rest

    -- "](" is a Markdown link: [text](address).
    readings run = concatMap (maybe [] endings . fromScheme) (Text.splitOn "](" run)

    fromScheme run = do
        let lower = Text.map (\c -> if isAsciiUpper c then toLower c else c) run
            starts = [Text.length before | s <- ["http://", "https://"], let (before, found) = Text.breakOn s lower, not (Text.null found)]
        guard (not (null starts))
        pure (Text.drop (minimum starts) run)

    endings address =
        address : case Text.unsnoc address of
            Just (shorter, c) | c `elem` (".,;:!?)]'*_~" :: String) -> endings shorter
            _ -> []

    addressChar c
        | isSpace c || isControl c = False
        | isAscii c = c `notElem` ("<>\"`{}|\\^" :: String)
        | otherwise = isAlphaNum c || isMark c
