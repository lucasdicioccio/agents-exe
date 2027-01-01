{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | A running script's calls to the tools that a client runs (the tools a
session declares, and those of a 'System.Agents.Base.DeclaredToolbox').

Lua's @tools.call@ on such a tool suspends the script in memory and puts the
call on the OS entity of the LLM's call that runs the script ('ScriptWait').
The step that waits for that call then returns
('System.Agents.Session.Step.waitAttachedCalls'), the call is stored with the
session ('tcScriptCalls'), and only then do clients see it, as one more
pending call. Its answer is stored with the session first; the next step
hands it to the script ('syncScript'), which goes on.

So there are two copies of a script's calls: the one on the entity, which the
script's thread works with, and the stored one, which survives the process.
The script does not: one whose entity is gone is never started again, and the
LLM is told what it had asked for ('closeScript').
-}
module System.Agents.Session.ClientCalls (
    ScriptWait (..),
    maxClientCalls,

    -- * The script's side
    clientPortal,

    -- * The step's side
    scriptAsks,
    scriptOver,
    markPending,
    syncScript,
    storedScript,
    putInBackground,

    -- * Answers, in the stored session
    answerScriptCall,
    scriptTokens,
    keepAnswered,

    -- * The end of a script
    closeScript,
    closeScripts,
    closeLostScripts,
    scriptReport,
) where

import Control.Concurrent.STM (STM, atomically, check, orElse, readTVar, registerDelay, retry)
import Control.Exception (SomeAsyncException (..), SomeException, fromException, throwIO, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID

import qualified System.Agents.Base as Base
import System.Agents.Media.Types (ContentPart (..), MediaAttachment (..), presentedModelText)
import System.Agents.OS.Conversation.Types (ScriptWait (..), isToolCallCompleted)
import qualified System.Agents.OS.Conversation.Types as OSConv
import System.Agents.OS.Core.Types (EntityId)
import System.Agents.OS.Core.World (World, getComponent, getComponentStore, setComponent)
import System.Agents.Session.Types
import System.Agents.Tools.Context (ClientAsk (..), ClientPortal (..), ClientRefusal (..))

-- | The most calls one script can make to the client, against an endless loop.
maxClientCalls :: Int
maxClientCalls = 1000

-- | How many of a script's newest calls are kept whole enough to be told apart.
keptCalls :: Int
keptCalls = 20

-------------------------------------------------------------------------------
-- The script's side
-------------------------------------------------------------------------------

{- | What a script run by the call of this entity hands its calls to the
client through. The first argument records a call before anything else knows
it; the second runs an action without the call's concurrency slot, since a
script that waits for a client does nothing.
-}
clientPortal :: (TrackedToolCall -> IO ()) -> (IO (Either ClientRefusal UserToolResponse) -> IO (Either ClientRefusal UserToolResponse)) -> World -> EntityId -> ClientPortal
clientPortal record withoutSlot world eid = ClientPortal{cpAsk = ask, cpEnded = ended}
  where
    ask :: ClientAsk -> IO (Either ClientRefusal UserToolResponse)
    ask request = do
        callId <- newToolCallId
        token <- newContinuationToken
        now <- getCurrentTime
        let call index =
                ScriptCall
                    { scId = callId
                    , scToken = token
                    , scCall = asLlmCall callId request
                    , scDisposition = Defer (Reason Base.declaredToolDeferReason)
                    , scIndex = index
                    , scState = ScriptAsked
                    , scExpiresAt = addUTCTime request.caMaxWait now
                    , scResult = Nothing
                    }
        atomically admitted >>= \case
            Left why -> pure (Left (ClientRefused why))
            Right index ->
                try (record (recorded (call index))) >>= \case
                    Left (e :: SomeException)
                        | Just (SomeAsyncException _) <- fromException e -> throwIO e
                        | otherwise -> pure $ Left $ ClientRefused $ "the call could not be stored, and was not made: " <> Text.pack (show e)
                    Right () ->
                        atomically (admitted >>= traverse (\n -> modifyWait (add request.caMaxWait (call n)))) >>= \case
                            Left why -> pure (Left (ClientRefused why))
                            Right () -> withoutSlot (await callId)

    -- The index of the next call, or why there can be none.
    admitted :: STM (Either Text Int)
    admitted = do
        w <- currentWait
        let made = sum (scriptCallCounts w.swCalls)
        pure $
            if w.swBackground
                then Left "the script runs in the background by now, and the client is only asked for a script that the conversation waits for"
                else
                    if any isOpen w.swCalls.scsCalls
                        then Left "another call of this script waits for the client"
                        else
                            if made >= maxClientCalls
                                then Left ("a script can call the client's tools " <> Text.pack (show maxClientCalls) <> " times at most")
                                else Right (made + 1)

    add :: NominalDiffTime -> ScriptCall -> ScriptWait -> ScriptWait
    add maxWait call w = w{swCalls = compacted w.swCalls{scsCalls = w.swCalls.scsCalls <> [call]}, swMaxWait = maxWait}

    await :: ToolCallId -> IO (Either ClientRefusal UserToolResponse)
    await callId = do
        expires <- atomically (maybe Nothing (Just . (.scExpiresAt)) . findCall callId <$> currentWait)
        now <- getCurrentTime
        timer <- registerDelay (maybe 0 (\t -> max 0 (ceiling (min 1e12 (realToFrac (diffUTCTime t now) * 1000000 :: Double)))) expires)
        woken <- atomically $ (Just <$> taken callId) `orElse` (Nothing <$ (moved callId expires `orElse` (readTVar timer >>= check)))
        case woken of
            Just answer -> pure (Right answer)
            Nothing -> do
                later <- getCurrentTime
                atomically ((Right <$> taken callId) `orElse` (Left <$> expired callId later)) >>= \case
                    Right answer -> pure (Right answer)
                    Left Nothing -> await callId
                    Left (Just why) -> pure (Left (ClientSilent why))

    -- The answer, once the step has handed it over. It is not kept any longer.
    taken :: ToolCallId -> STM UserToolResponse
    taken callId = do
        w <- currentWait
        case findCall callId w of
            Just call | call.scState == ScriptAnswered, Just answer <- call.scResult -> do
                modifyWait (updateCall callId (\c -> shortened c{scResult = Nothing}))
                pure answer
            _ -> retry

    moved :: ToolCallId -> Maybe UTCTime -> STM ()
    moved callId expires = currentWait >>= \w -> check (fmap (.scExpiresAt) (findCall callId w) /= expires)

    expired :: ToolCallId -> UTCTime -> STM (Maybe Text)
    expired callId now = do
        w <- currentWait
        case findCall callId w of
            Just call
                | now < call.scExpiresAt -> pure Nothing
                | otherwise -> do
                    let sent = call.scState == ScriptPending
                    modifyWait (updateCall callId (\c -> c{scState = if sent then ScriptUnanswered else ScriptNotSent}))
                    pure $ Just $
                        "The script was stopped: "
                            <> if sent
                                then "the client did not answer its call to " <> llmToolCallName call.scCall <> " in time (MaxClientWaitSeconds). The call may have been done all the same."
                                else "its call to " <> llmToolCallName call.scCall <> " could not be handed to the client in time (MaxClientWaitSeconds). The client never saw it."
            Nothing -> pure (Just "The script was stopped: its call to the client is not known any more.")

    ended :: IO (Maybe Text)
    ended = atomically $ do
        mWait <- getComponent @ScriptWait world eid
        case mWait of
            Nothing -> pure Nothing
            Just w -> do
                setWait world eid w{swEnded = True}
                pure $ if noCalls w.swCalls then Nothing else Just (scriptReport w.swCalls)

    currentWait :: STM ScriptWait
    currentWait = maybe freshWait id <$> getComponent @ScriptWait world eid

    modifyWait :: (ScriptWait -> ScriptWait) -> STM ()
    modifyWait f = currentWait >>= setWait world eid . f

    -- What the record of continuations is given: the call, as one of the LLM.
    recorded :: ScriptCall -> TrackedToolCall
    recorded sc =
        TrackedToolCall
            { tcId = sc.scId
            , tcCall = sc.scCall
            , tcState = Deferred
            , tcResult = Nothing
            , tcContinuation = Just sc.scToken
            , tcPolicy = AppliedPolicy sc.scDisposition Nothing
            , tcEntityId = Nothing
            , tcDeliveredLate = False
            , tcAttachDeadline = Nothing
            , tcDetachedReason = Nothing
            , tcChildSessionId = Nothing
            , tcScriptCalls = Nothing
            }

freshWait :: ScriptWait
freshWait = ScriptWait{swCalls = ScriptCalls Map.empty [], swMaxWait = 0, swBackground = False, swEnded = False}

-- | A no-op in a world whose stores were registered without this one.
setWait :: World -> EntityId -> ScriptWait -> STM ()
setWait world eid w = do
    known <- getComponentStore world (Proxy @ScriptWait)
    if isJust known then setComponent world eid w else pure ()

asLlmCall :: ToolCallId -> ClientAsk -> LlmToolCall
asLlmCall (ToolCallId callId) request =
    LlmToolCall $
        Aeson.object
            [ ("id", Aeson.String (UUID.toText callId))
            , ("type", "function")
            , ("function", Aeson.object [("name", Aeson.String request.caTool), ("arguments", Aeson.String (jsonText request.caArguments))])
            ]

isOpen :: ScriptCall -> Bool
isOpen sc = sc.scState `elem` [ScriptAsked, ScriptPending]

noCalls :: ScriptCalls -> Bool
noCalls s = null s.scsCalls && Map.null s.scsEarlier

findCall :: ToolCallId -> ScriptWait -> Maybe ScriptCall
findCall callId w = listToMaybe [sc | sc <- w.swCalls.scsCalls, sc.scId == callId]

updateCall :: ToolCallId -> (ScriptCall -> ScriptCall) -> ScriptWait -> ScriptWait
updateCall callId f w = w{swCalls = w.swCalls{scsCalls = [if sc.scId == callId then f sc else sc | sc <- w.swCalls.scsCalls]}}

-- | Only count the answered calls before the newest 'keptCalls'.
compacted :: ScriptCalls -> ScriptCalls
compacted s = ScriptCalls (Map.unionWith (+) s.scsEarlier (Map.fromListWith (+) [(llmToolCallName sc.scCall, 1) | sc <- old])) new
  where
    (old, new) = splitAt (length s.scsCalls - keptCalls - 1) s.scsCalls

-- | The call with its arguments cut to what a report shows.
shortened :: ScriptCall -> ScriptCall
shortened sc = case sc.scCall of
    LlmToolCall (Aeson.Object o)
        | Just (Aeson.Object f) <- KeyMap.lookup "function" o
        , Just (Aeson.String args) <- KeyMap.lookup "arguments" f ->
            sc{scCall = LlmToolCall (Aeson.Object (KeyMap.insert "function" (Aeson.Object (KeyMap.insert "arguments" (Aeson.String (cut 200 args)) f)) o))}
    _ -> sc

-------------------------------------------------------------------------------
-- The step's side
-------------------------------------------------------------------------------

-- | Whether the call of this entity runs a script that waits for the client.
scriptAsks :: World -> EntityId -> STM Bool
scriptAsks world eid = maybe False (any isOpen . (.scsCalls) . (.swCalls)) <$> getComponent @ScriptWait world eid

{- | Whether the script that made this pending call will not take its answer
any more: it was stopped, or gave up waiting. 'False' for one this process
knows nothing of.
-}
scriptOver :: World -> EntityId -> STM Bool
scriptOver world eid = do
    state <- getComponent @OSConv.ToolCallState world eid
    wait <- getComponent @ScriptWait world eid
    asks <- scriptAsks world eid
    pure $ maybe False isToolCallCompleted state || maybe False (.swEnded) wait || (isJust wait && not asks)

{- | The step is about to return, and the session to be stored with what the
scripts asked: from here on a client can see the calls. The client's time
starts now.
-}
markPending :: World -> UTCTime -> EntityId -> STM ()
markPending world now eid =
    getComponent @ScriptWait world eid >>= \case
        Just w | any ((== ScriptAsked) . (.scState)) w.swCalls.scsCalls -> setWait world eid w{swCalls = w.swCalls{scsCalls = map (mark w) w.swCalls.scsCalls}}
        _ -> pure ()
  where
    mark :: ScriptWait -> ScriptCall -> ScriptCall
    mark w sc
        | sc.scState == ScriptAsked = sc{scState = ScriptPending, scExpiresAt = addUTCTime w.swMaxWait now}
        | otherwise = sc

{- | Hand the answers that the stored call holds to its script, and give the
script's calls as they are now. An answer that came too late is not taken:
'closeScript' tells the LLM.
-}
syncScript :: World -> EntityId -> Maybe ScriptCalls -> STM (Maybe ScriptWait)
syncScript world eid stored =
    getComponent @ScriptWait world eid >>= \case
        Nothing -> pure Nothing
        Just w -> do
            let answers = Map.fromList [(sc.scId, answer) | s <- maybe [] pure stored, sc <- s.scsCalls, Just answer <- [sc.scResult]]
                give sc = case Map.lookup sc.scId answers of
                    Just answer
                        | isOpen sc -> sc{scState = ScriptAnswered, scResult = Just answer}
                        | sc.scState == ScriptUnanswered -> sc{scResult = Just answer}
                    _ -> sc
                calls = map give w.swCalls.scsCalls
                w' = w{swCalls = w.swCalls{scsCalls = calls}}
            if calls == w.swCalls.scsCalls then pure () else setWait world eid w'
            pure (Just w')

-- | A script's calls as its tracked call keeps them; 'Nothing' when it made none.
storedScript :: Maybe ScriptWait -> Maybe ScriptCalls
storedScript mWait = case mWait of
    Just w | not (noCalls w.swCalls) -> Just w.swCalls
    _ -> Nothing

{- | The conversation goes on without waiting for this call: a script it runs
can't ask the client any more. Not done, and 'False', for a script that
waits for the client, which has the turn wait as a deferred call does; with
@evenOnce@, nor for one that asked before.
-}
putInBackground :: World -> Bool -> EntityId -> STM Bool
putInBackground world evenOnce eid = do
    w <- maybe freshWait id <$> getComponent @ScriptWait world eid
    if any isOpen w.swCalls.scsCalls || (evenOnce && not w.swBackground && not (noCalls w.swCalls))
        then pure False
        else True <$ (if w.swBackground then pure () else setWait world eid w{swBackground = True})

-------------------------------------------------------------------------------
-- Answers, in the stored session
-------------------------------------------------------------------------------

{- | Give a stored call its answer, when it is the one the token waits for.
The script gets it at the next step ('syncScript').
-}
answerScriptCall :: ContinuationToken -> UserToolResponse -> TrackedToolCall -> Maybe TrackedToolCall
answerScriptCall token answer tc = case (pendingScriptCall tc, tc.tcScriptCalls) of
    (Just pending, Just s)
        | pending.scToken == token ->
            Just tc{tcScriptCalls = Just s{scsCalls = [if sc.scId == pending.scId then sc{scState = ScriptAnswered, scResult = Just answer} else sc | sc <- s.scsCalls]}}
    _ -> Nothing

{- | The stored calls of this session's head turn that have their answer: their
scripts wait until the next step hands it over, however long that takes (the
session may be paused).
-}
keepAnswered :: World -> Session -> STM ()
keepAnswered world sess =
    sequence_
        [ getComponent @ScriptWait world eid >>= mapM_ (setWait world eid . updateCall sc.scId (\c -> if isOpen c then c{scExpiresAt = addUTCTime (100 * 365 * 86400) c.scExpiresAt} else c))
        | PartialUserTurn partial _ <- take 1 sess.turns
        , tc <- partial.pTrackedToolCalls
        , tc.tcState == Running
        , Just eid <- [tc.tcEntityId]
        , Just s <- [tc.tcScriptCalls]
        , sc <- s.scsCalls
        , isJust sc.scResult
        ]

-- | The tokens of the calls that a tracked call's script made, as far as they are kept.
scriptTokens :: TrackedToolCall -> [ContinuationToken]
scriptTokens tc = [sc.scToken | Just s <- [tc.tcScriptCalls], sc <- s.scsCalls]

-------------------------------------------------------------------------------
-- The end of a script
-------------------------------------------------------------------------------

{- | A call that is over drops its script's calls, and its result says what
they came to where the script did not: when it was stopped from outside, was
lost in a restart, or ended before an answer that the client gave.
-}
closeScript :: Maybe ScriptWait -> TrackedToolCall -> TrackedToolCall
closeScript mWait tc
    | not (isFinalToolCallState tc.tcState) = tc
    | otherwise = case (mWait, tc.tcScriptCalls) of
        (Just w, _) | not (noCalls w.swCalls) -> finish w.swEnded w.swCalls
        (_, Just stored) -> finish (tc.tcState == Completed && not (any isOpen stored.scsCalls)) stored
        _ -> tc
  where
    -- An answer that the script may never have got.
    unread :: ScriptCalls -> Maybe (ScriptCall, UserToolResponse)
    unread calls = listToMaybe [(sc, r) | sc <- calls.scsCalls, Just r <- [sc.scResult]]

    finish :: Bool -> ScriptCalls -> TrackedToolCall
    finish endedItself calls
        | not endedItself = done (Just (scriptReport calls))
        | otherwise = case unread calls of
            Just (sc, r) | sc.scState == ScriptUnanswered -> done (Just ("After the script had ended, the client answered its call to " <> llmToolCallName sc.scCall <> ":\n" <> cut 2000 (answerText r)))
            _ -> done Nothing

    done :: Maybe Text -> TrackedToolCall
    done extra = tc{tcScriptCalls = Nothing, tcResult = maybe id addText extra <$> tc.tcResult}

    addText :: Text -> UserToolResponse -> UserToolResponse
    addText extra = \case
        TextResponse t -> TextResponse (t <> "\n\n" <> extra)
        JsonResponse v -> MixedResponse [TextPart (jsonText v), TextPart extra]
        MediaResponse m -> MixedResponse [MediaPart m, TextPart extra]
        MixedResponse parts -> MixedResponse (parts <> [TextPart extra])

-- | 'closeScript' for the calls of a session that were ended without their scripts.
closeScripts :: Session -> Session
closeScripts sess = sess{turns = map turn sess.turns}
  where
    turn (PartialUserTurn partial usage) = PartialUserTurn partial{pTrackedToolCalls = map (closeScript Nothing) partial.pTrackedToolCalls} usage
    turn t = t

{- | End the running scripts that asked the client for something, in every
turn, with the reason given: for a copy of a session, or a session whose
agent is gone, where nothing can go on with them.
-}
closeLostScripts :: Text -> Session -> Session
closeLostScripts why sess = closeScripts sess{turns = map turn sess.turns}
  where
    turn (PartialUserTurn partial usage) = PartialUserTurn partial{pTrackedToolCalls = map call partial.pTrackedToolCalls} usage
    turn t = t
    call tc
        | tc.tcState == Running && isJust tc.tcScriptCalls = tc{tcState = Failed, tcResult = Just (TextResponse (why <> " " <> lostCallMark tc.tcId))}
        | otherwise = tc

{- | What a script had asked the client for, for the LLM: how many calls and
of which tools, the last ones, and what is not known of them. At most about
8 KB.
-}
scriptReport :: ScriptCalls -> Text
scriptReport s =
    Text.intercalate "\n" $
        [ "The script had made " <> number (sum counts) <> " to the client's tools: " <> Text.intercalate ", " outcomes <> "."
        , "By tool: " <> Text.intercalate ", " [tool <> " " <> Text.pack (show n) | (tool, n) <- take 30 (Map.toList counts)] <> (if Map.size counts > 30 then ", …" else "") <> "."
        , "The last calls:"
        ]
            <> map line shown
            <> concat [["The client's last answer, which the script may not have got:", cut 2000 (answerText r)] | sc <- take 1 (reverse s.scsCalls), Just r <- [sc.scResult]]
            <> ["Nothing of this was undone. Check what exists before you make any of these calls again."]
  where
    counts = scriptCallCounts s
    shown = drop (length s.scsCalls - keptCalls) s.scsCalls
    unknown = length [() | sc <- s.scsCalls, sc.scState `elem` [ScriptPending, ScriptUnanswered], null sc.scResult]
    unsent = length [() | sc <- s.scsCalls, sc.scState `elem` [ScriptAsked, ScriptNotSent]]
    outcomes =
        [Text.pack (show (sum counts - unknown - unsent)) <> " answered"]
            <> [Text.pack (show unknown) <> " whose outcome is unknown" | unknown > 0]
            <> [Text.pack (show unsent) <> " never sent" | unsent > 0]
    number :: Int -> Text
    number n = Text.pack (show n) <> (if n == 1 then " call" else " calls")
    line :: ScriptCall -> Text
    line sc =
        "- " <> Text.pack (show sc.scIndex) <> ". " <> llmToolCallName sc.scCall <> " " <> cut 200 (argumentsText sc.scCall) <> ": " <> case sc.scState of
            ScriptAnswered -> "answered"
            ScriptPending -> "outcome unknown"
            ScriptUnanswered -> if isJust sc.scResult then "answered" else "outcome unknown"
            ScriptAsked -> "never sent"
            ScriptNotSent -> "never sent"

argumentsText :: LlmToolCall -> Text
argumentsText (LlmToolCall v) = case v of
    Aeson.Object o
        | Just (Aeson.Object f) <- KeyMap.lookup "function" o
        , Just (Aeson.String args) <- KeyMap.lookup "arguments" f ->
            args
    _ -> ""

answerText :: UserToolResponse -> Text
answerText = \case
    TextResponse t -> t
    JsonResponse v -> jsonText v
    MediaResponse m -> "[" <> m.mediaMimeType <> "]"
    MixedResponse parts -> Text.intercalate "\n" (map part parts)
  where
    part = \case
        TextPart t -> t
        MediaPart m -> "[" <> m.mediaMimeType <> "]"
        PresentedPart p -> presentedModelText p

jsonText :: Aeson.Value -> Text
jsonText = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

cut :: Int -> Text -> Text
cut n t
    | isNothing (Text.unsnoc (Text.drop n t)) = t
    | otherwise = Text.take n t <> "…"
