{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A new prompt on a stored session, for the root session of @agents-exe
run --session-file@.

The prompt waits in the run's mailbox. The stepper reads its mail only where
it builds a user turn, which a stored session may be past: one whose last
prompt was answered has nothing left to do, and one whose last user turn was
never answered goes straight to the model. 'placeNewPrompt' puts the prompt
into the session for these.
-}
module System.Agents.Session.NewPrompt (
    PromptPlace (..),
    promptPlace,
    placeNewPrompt,
    alreadyAsked,
    placeNotice,
) where

import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.Session.Base
import System.Agents.Session.Step (amendHeadTurnWithMail, calculateUserTurnByteUsage, mailQuery, receiveMailForTurn)

-- | Where a stored session stands, and so where a new prompt goes.
data PromptPlace
    = -- | The session has no turn: the prompt is its first message.
      PlaceFirst
    | -- | The last prompt was answered: the prompt is the next user turn.
      PlaceNext
    | -- | Answered, but tool calls of the last run were still going: the prompt goes with what became of them.
      PlaceWithBackground [Text]
    | -- | The model asked for tool calls that have no result: they run now, and the prompt goes with their results.
      PlaceWithResults [Text]
    | -- | The last user turn (a prompt, or tool results) has no answer: the prompt is added to it.
      PlaceOpenTurn
    | -- | The turn waits for deferred calls: the prompt is added to it, and the model is not asked before their results come.
      PlaceDeferred [Text]
    deriving (Show, Eq)

promptPlace :: Session -> PromptPlace
promptPlace sess = case sess.turns of
    [] -> PlaceFirst
    (LlmTurn llm _ : _)
        | not (null llm.llmToolCalls) -> PlaceWithResults (map llmToolCallName llm.llmToolCalls)
        | hasBackgroundCalls sess -> PlaceWithBackground [llmToolCallName tc.tcCall | tc <- backgroundCalls sess]
        | otherwise -> PlaceNext
    _
        | isBlockedOnDeferredCalls sess -> PlaceDeferred (map (.dcvToolName) (pendingDeferredCalls sess))
        | otherwise -> PlaceOpenTurn

{- | Move the prompt from the agent's mailbox into the session, unless the
stepper reads it there by itself. Without mail the session is unchanged.
-}
placeNewPrompt :: Agent r -> Session -> IO Session
placeNewPrompt agent sess = case promptPlace sess of
    PlaceFirst -> pure sess
    PlaceWithBackground _ -> pure sess
    PlaceWithResults _ -> pure sess
    PlaceOpenTurn -> amended
    PlaceDeferred _ -> amended
    PlaceNext -> do
        (sess1, envelopes) <- receiveMailForTurn agent False sess
        case mailQuery envelopes of
            Nothing -> pure sess1
            Just query -> do
                sPrompt <- agent.sysPrompt
                sTools <- agent.sysTools
                tid <- newTurnId
                let turn =
                        UserTurn
                            (UserTurnContent sPrompt sTools (Just query) [] envelopes)
                            (Just (calculateUserTurnByteUsage sPrompt sTools (Just query) []))
                pure sess1{turns = turn : sess1.turns, turnId = tid}
  where
    amended = do
        (sess1, envelopes) <- receiveMailForTurn agent False sess
        pure (amendHeadTurnWithMail envelopes sess1)

{- | Whether the session's newest message is this very prompt and has no
answer yet, as after a run that failed and is started again with the same
command. Adding it again would ask twice.

With media, only when the open turn has a message for them to go with: the
model gets a run's media with the message of the turn it answers.
-}
alreadyAsked :: UserQuery -> Session -> Bool
alreadyAsked (UserQuery text media) sess =
    not (Text.null wanted)
        && maybe False same newest
        && (null media || openMessage)
  where
    wanted = Text.strip text
    -- a run's prompt may follow a line about its sandbox
    same asked = asked == wanted || ("\n\n" <> wanted) `Text.isSuffixOf` asked
    newest = listToMaybe (concatMap messages (takeWhile (not . answers) sess.turns))
    answers :: Turn -> Bool
    answers = \case
        LlmTurn llm _ -> null llm.llmToolCalls
        _ -> False
    messages = \case
        UserTurn content _ -> fromTurn content.userMail content.userQuery
        PartialUserTurn partial _ -> fromTurn partial.pUserMail partial.pUserQuery
        LlmTurn _ _ -> []
    fromTurn :: [Envelope] -> Maybe UserQuery -> [Text]
    fromTurn mail query = case [Text.strip q.queryText | e <- reverse mail, UserMessage q <- [e.envBody]] of
        [] -> [Text.strip q.queryText | Just q <- [query]]
        sent -> sent
    openMessage = case sess.turns of
        (UserTurn content _ : _) -> isJust content.userQuery
        (PartialUserTurn partial _ : _) -> isJust partial.pUserQuery
        _ -> False

{- | What a run says about a session that its last run left unfinished:
where the prompt goes. The arguments are the place, whether there is a new
prompt, and whether the session already held it ('alreadyAsked').
-}
placeNotice :: PromptPlace -> Bool -> Bool -> Maybe Text
placeNotice place hasPrompt asked = case place of
    PlaceFirst -> Nothing
    PlaceNext -> Nothing
    PlaceOpenTurn
        | asked -> Just "the session already holds this prompt, without an answer: it is not added again, and the model is asked now."
        | hasPrompt -> Just "the last message of the session has no answer yet: your prompt is added to it."
        | otherwise -> Just "the last message of the session has no answer yet: the model is asked now."
    PlaceWithResults names ->
        Just $ "the last run stopped before these tool calls had a result: " <> list names <> ". They run now. " <> prompt "goes to the model with their results." "The model gets their results."
    PlaceWithBackground names ->
        Just $ "the last run stopped while these tool calls were running: " <> list names <> ". " <> prompt "goes to the model with what became of them." "The model is told what became of them."
    PlaceDeferred names ->
        Just $ "the session waits for the results of deferred tool calls: " <> list names <> ". The model is not asked before they come. " <> prompt "goes to it with them." "Nothing was sent."
  where
    list = Text.intercalate ", "
    prompt :: Text -> Text -> Text
    prompt withIt without
        | asked = "Your prompt, which the session already holds and which is not added again, " <> withIt
        | hasPrompt = "Your prompt " <> withIt
        | otherwise = without
