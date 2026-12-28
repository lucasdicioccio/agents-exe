{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Continuing a session in a new frame (@todos/helper-call-modes.md@ §5 and
§6): a tail call replaces the session's conversation with one user turn and
keeps its id; a compaction is the same operation with a summary as the
prompt. The turns that are replaced go to an archive session.

This module holds what every driver of a session shares, and what is pure:
the archive's id and content, the new frame's first turn, the restrictions
on the call, the rule for parameters, the compaction threshold, and the text
a summariser is given. The swap itself is done by the driver of the loop
("System.Agents.Host.Runner" for server and TUI sessions,
"System.Agents.OneShot" for the root session of @agents-exe run@), where it
handles the other 'Control' mail.
-}
module System.Agents.Session.Continue (
    -- * The archive
    archiveSessionId,
    archiveOf,

    -- * The new frame
    HelperLine (..),
    continuationHeader,
    continuedSession,
    carriedMail,
    headTurnMail,
    tailCallResult,
    markTailCallLost,
    tailCallLostMessage,

    -- * Restrictions (§5.5)
    TailCallCheck (..),
    tailCallRefusal,

    -- * Parameters (§5.3)
    carryOverParams,

    -- * Compaction (§6)
    compactionDue,
    nextCompactionFloor,
    renderConversation,
    summaryRequest,
    compactionPrompt,
    unansweredUserMessage,
    nextIsCompletion,
) where

import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUIDv5

import System.Agents.Media.Types (contentPartText)
import System.Agents.Session.AgentConfig (llmToolCallArguments)
import System.Agents.Session.Types

-------------------------------------------------------------------------------
-- The archive
-------------------------------------------------------------------------------

{- | The id of the archive a request writes: derived from the session's id
and the request's, so that writing it twice (a crash between the archive
write and the session write, then a recovery) is harmless.
-}
archiveSessionId :: SessionId -> Text -> SessionId
archiveSessionId (SessionId uuid) requestId =
    SessionId $ UUIDv5.generateNamed uuid (ByteString.unpack (Text.encodeUtf8 ("archive:" <> requestId)))

{- | The archive of a session: its turns as they were, under the archive's
id, pointing at the live session ('forkedFromSessionId'). Its own
'continuedFrom' is the session's previous archive, which chains them oldest
last.
-}
archiveOf :: SessionId -> Session -> Session
archiveOf archiveId sess =
    sess{sessionId = archiveId, forkedFromSessionId = Just sess.sessionId}

-------------------------------------------------------------------------------
-- The new frame
-------------------------------------------------------------------------------

-- | A live detached helper of the session, as the header lists it.
data HelperLine = HelperLine
    { hlSession :: SessionId
    , hlAgent :: Maybe Text
    , hlStatus :: Text
    }
    deriving (Show, Eq)

{- | The generated header of a new frame's first message (§5.3): where the
earlier conversation is, and which helper sessions are still alive.
-}
continuationHeader :: SessionId -> Maybe Text -> Int -> [HelperLine] -> Text
continuationHeader archiveId fromAgent turnCount helpers =
    "[continued from session "
        <> sessionIdText archiveId
        <> maybe "" (\a -> " (agent \"" <> a <> "\", " <> turnsText <> ")") fromAgent
        <> (if fromAgent == Nothing then " (" <> turnsText <> ")" else "")
        <> ". The earlier conversation is not in your context."
        <> helpersText
        <> "]"
  where
    turnsText = Text.pack (show turnCount) <> (if turnCount == 1 then " turn" else " turns")
    helpersText = case helpers of
        [] -> ""
        _ -> " Live helper sessions: " <> Text.intercalate ", " (map helperText helpers) <> "."
    helperText :: HelperLine -> Text
    helperText h =
        sessionIdText h.hlSession <> " (" <> maybe "" (<> ", ") h.hlAgent <> h.hlStatus <> ")"

sessionIdText :: SessionId -> Text
sessionIdText (SessionId uuid) = UUID.toText uuid

{- | The mail of the old frame that the new one still gets (§5.3: "mail in
flight reaches the new frame"): what a person, another session or a watch
sent. What belonged to the old frame's own tool calls, and 'Control' mail,
is read past.
-}
carriedMail :: [Envelope] -> [Envelope]
carriedMail = filter (keep . (.envBody))
  where
    keep body = case body of
        UserMessage{} -> True
        AgentMessage{} -> True
        HelperReport{} -> True
        WatchedEvent{} -> True
        ToolCallFinished{} -> False
        ToolCallNotice{} -> False
        ContinuationResult{} -> False
        Control{} -> False

{- | The mail folded into the head turn of a session, when that turn answers
tool calls: it was read at the same receive point as the result of the tail
call (or of @compact@), so no model has seen it. It goes to the new frame
with the mail still unread.
-}
headTurnMail :: Session -> [Envelope]
headTurnMail sess = case sess.turns of
    (UserTurn content _ : _) | not (null content.userToolResponses) -> content.userMail
    _ -> []

{- | The session after the swap: one user turn, the archive linked, the same
id, cursor and execution mode. The caller gives the session whose
'mailCursor' is already past the mail it read, and the turn it built.
-}
continuedSession :: SessionId -> TurnId -> Turn -> Session -> Session
continuedSession archiveId tid turn sess =
    sess{turns = [turn], turnId = tid, continuedFrom = Just archiveId}

{- | The result recorded for a tail call (§5.2), so that the archived
conversation ends well-formed. It names the request, which is how a call
whose request was lost is found again ('markTailCallLost').
-}
tailCallResult :: Text -> Text -> Aeson.Value
tailCallResult target requestId =
    Aeson.object
        [ "mode" .= ("tail" :: Text)
        , "continued_as" .= target
        , "request" .= requestId
        ]

-- | What a tail call's result becomes when its request cannot be applied.
tailCallLostMessage :: Text -> Text
tailCallLostMessage why = "tail call not done: " <> why

{- | Replace the recorded result of the tail call that made a request with an
error (§5.2: "the call's result becomes an error ... and the run continues
in the old frame"). Only the head turn is looked at: the request is applied
right after the turn that holds the call's result.
-}
markTailCallLost :: Text -> Text -> Session -> Session
markTailCallLost requestId why sess = case sess.turns of
    (UserTurn content usage : rest) ->
        sess{turns = UserTurn content{userToolResponses = map fix content.userToolResponses} usage : rest}
    _ -> sess
  where
    fix (call, response)
        | mentions response = (call, TextResponse (tailCallLostMessage why))
        | otherwise = (call, response)
    needle = "\"request\":\"" <> requestId <> "\""
    mentions response = case response of
        TextResponse txt -> needle `Text.isInfixOf` Text.filter (/= ' ') txt
        JsonResponse val -> needle `Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict (Aeson.encode val))
        _ -> False

-------------------------------------------------------------------------------
-- Restrictions
-------------------------------------------------------------------------------

-- | What a tail call is checked against (§5.5), as its tool sees it.
data TailCallCheck = TailCallCheck
    { tccTurnToolCalls :: Int
    -- ^ How many tool calls the LLM turn of this call holds.
    , tccRunningCalls :: [Text]
    -- ^ The names of the session's tool calls still running in the background.
    , tccAbandonCalls :: Bool
    -- ^ Whether the call passed @"abandon_calls": true@.
    }
    deriving (Show, Eq)

{- | 'Just' the reason a tail call (or a @compact@) is refused: it must be
the only tool call of its turn, and nothing may be running in the
background unless the call abandons it.
-}
tailCallRefusal :: TailCallCheck -> Maybe Text
tailCallRefusal check
    | check.tccTurnToolCalls > 1 =
        Just $
            "a tail call must be the only tool call of its turn (this turn has "
                <> Text.pack (show check.tccTurnToolCalls)
                <> "): nothing was done, call it again alone"
    | not (null check.tccRunningCalls) && not check.tccAbandonCalls =
        Just $
            "tool calls are still running in the background ("
                <> Text.intercalate ", " check.tccRunningCalls
                <> "): wait for them, or pass \"abandon_calls\": true to cancel them"
    | otherwise = Nothing

-------------------------------------------------------------------------------
-- Parameters
-------------------------------------------------------------------------------

{- | The session's parameters after a tail call (§5.3): the values whose
names the called agent declares, with the call's @with@ on top. The rest is
dropped.
-}
carryOverParams :: (Ord k) => [k] -> Map k v -> Map k v -> Map k v
carryOverParams declared callWith current =
    Map.union callWith (Map.restrictKeys current (Map.keysSet (Map.fromList [(k, ()) | k <- declared])))

-------------------------------------------------------------------------------
-- Compaction
-------------------------------------------------------------------------------

{- | Whether the runner compacts now (§6, trigger 2): the session's bytes
are at or over the threshold, and at or over the floor a failed attempt left
(a tenth more than the size it failed at).
-}
compactionDue :: Int -> Int -> Int -> Bool
compactionDue threshold floorBytes total = threshold > 0 && total >= threshold && total >= floorBytes

-- | The size a session must reach before compaction is tried again after a failure.
nextCompactionFloor :: Int -> Int
nextCompactionFloor total = total + max 1 (total `div` 10)

{- | Whether the next thing a session does is an LLM completion over a
finished user turn: the only place the runner compacts by itself.
-}
nextIsCompletion :: Session -> Bool
nextIsCompletion sess = case sess.turns of
    (UserTurn{} : _ : _) -> True
    _ -> False

{- | The user message at the head of a session that no answer follows yet:
compaction keeps it verbatim (§6).
-}
unansweredUserMessage :: Session -> Maybe Text
unansweredUserMessage sess = case sess.turns of
    (UserTurn content _ : _)
        | null content.userToolResponses
        , Just q <- content.userQuery
        , not (Text.null (Text.strip q.queryText)) ->
            Just q.queryText
    _ -> Nothing

{- | A session's conversation as text, oldest turn first, for a summariser.
Long tool results are cut: a summary needs what they said, not all of it.
-}
renderConversation :: Session -> Text
renderConversation sess = Text.intercalate "\n\n" (concatMap renderTurn (reverse sess.turns))
  where
    renderTurn :: Turn -> [Text]
    renderTurn turn = case turn of
        UserTurn content _ ->
            map (uncurry toolResult) content.userToolResponses
                <> [userText q | Just q <- [content.userQuery]]
        PartialUserTurn partial _ ->
            map (uncurry toolResult) (partialToolMessages partial)
                <> [userText q | Just q <- [partial.pUserQuery]]
        LlmTurn content _ ->
            ["ASSISTANT: " <> txt | Just txt <- [content.llmResponse.responseText], not (Text.null (Text.strip txt))]
                <> map toolCall content.llmToolCalls
    userText :: UserQuery -> Text
    userText q = "USER: " <> q.queryText
    toolCall :: LlmToolCall -> Text
    toolCall call =
        "ASSISTANT called " <> llmToolCallName call <> " " <> cut 2000 (jsonText (llmToolCallArguments call))
    toolResult :: LlmToolCall -> UserToolResponse -> Text
    toolResult call response = "RESULT of " <> llmToolCallName call <> ": " <> cut 4000 (toolResponseText response)
    toolResponseText :: UserToolResponse -> Text
    toolResponseText response = case response of
        TextResponse txt -> txt
        JsonResponse val -> jsonText val
        MediaResponse _ -> "[media]"
        MixedResponse parts -> Text.intercalate "\n" (map contentPartText parts)
    jsonText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode
    cut n txt
        | Text.length txt <= n = txt
        | otherwise = Text.take n txt <> " [... " <> Text.pack (show (Text.length txt - n)) <> " more characters]"

-- | What a summariser is asked: the instructions, then the conversation.
summaryRequest :: Maybe Text -> Session -> Text
summaryRequest instructions sess =
    Text.unlines
        [ "The conversation below is about to be replaced by your summary of it: whoever continues will see the summary and nothing else."
        , "Write that summary. Keep what is needed to go on: the goal, what was decided, what was done and found, what is still open, and exact names (files, identifiers, ids, commands)."
        , fromMaybe "" instructions
        , "Answer with the summary only."
        , ""
        , "--- conversation ---"
        , renderConversation sess
        , "--- end of the conversation ---"
        ]

{- | A compacted frame's first message, after the header: the summary, and
the user message that was still unanswered, verbatim.
-}
compactionPrompt :: Text -> Maybe Text -> Text
compactionPrompt summary unanswered =
    "Summary of the conversation so far:\n"
        <> Text.strip summary
        <> case unanswered of
            Just msg -> "\n\nThe last message, still to answer:\n" <> msg
            Nothing -> "\n\nGo on from this summary. If nothing is left to do, say so in one line."
