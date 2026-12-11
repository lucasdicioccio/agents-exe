{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The sandbox recovery overlay (@todos/session-sandbox.md@ §8): for a
session stuck in @failed@ or @ready@ on its sandbox, what recovering it
would do, then the choice, through 'Client.sandboxRecoveryPlan' and
'Client.recoverSandbox'. The same view and actions as the serve web UI's
recovery panel, embedded or attached.

Keys while it is open: @K@ twice keeps recent edits (the instance is
committed as a snapshot, then restarted from it), @D@ twice discards them
(restart from the last good snapshot), @A@ toggles resuming the session
after, @R@ reloads, Esc (or @q@) closes. No snapshot is ever deleted.
-}
module System.Agents.TUI.Event.Recover (
    handleOpenRecover,
    handleRecoverKey,
    recoverLines,
) where

import Brick
import Brick.BChan (writeBChan)
import Control.Lens (use, (.=), (^.))
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Graphics.Vty as Vty

import qualified System.Agents.Host.Client as Client
import System.Agents.Protocol (RunMode (..), runnerErrorMessage)
import System.Agents.TUI.Event.Conversation (getFocusedConversation, readCore)
import System.Agents.TUI.Types (
    AppEvent (..),
    Conversation (..),
    N,
    RecoverView (..),
    StatusSeverity (..),
    TuiState,
    coreClient,
    eventChan,
    recoverView,
    tuiUI,
 )

showStatus :: StatusSeverity -> Text -> EventM N TuiState ()
showStatus severity text = do
    chan <- use eventChan
    liftIO $ writeBChan chan (AppEvent_ShowStatus severity text)

-- | Open the overlay on the focused conversation's session, loading the plan.
handleOpenRecover :: EventM N TuiState ()
handleOpenRecover =
    getFocusedConversation >>= \case
        Nothing -> showStatus StatusWarning "No conversation selected"
        Just conv -> do
            tuiUI . recoverView .= Just (RecoverView conv.conversationSessionId conv.conversationName Nothing Nothing False)
            reload True

-- | Load the plan again; on the first load, resume defaults to on for a stuck session.
reload :: Bool -> EventM N TuiState ()
reload first =
    use (tuiUI . recoverView) >>= \case
        Nothing -> pure ()
        Just rv -> do
            core <- readCore
            liftIO (Client.sandboxRecoveryPlan (core ^. coreClient) rv.rvSession) >>= \case
                Left err -> do
                    tuiUI . recoverView .= Nothing
                    showStatus StatusError ("Cannot recover this session's sandbox: " <> runnerErrorMessage err)
                Right plan ->
                    let status = textAt ["session_status"] plan
                        resume = if first then status `elem` [Just "failed", Just "ready"] else rv.rvResume
                     in tuiUI . recoverView .= Just rv{rvPlan = Just plan, rvConfirm = Nothing, rvResume = resume}

-- | A key while the overlay is open.
handleRecoverKey :: Vty.Event -> EventM N TuiState ()
handleRecoverKey ev =
    use (tuiUI . recoverView) >>= \case
        Nothing -> pure ()
        Just rv -> case ev of
            Vty.EvKey Vty.KEsc [] -> close
            Vty.EvKey (Vty.KChar 'q') [] -> close
            Vty.EvKey (Vty.KChar c) [] | c `elem` ['r', 'R'] -> reload False
            Vty.EvKey (Vty.KChar c) [] | c `elem` ['a', 'A'] -> tuiUI . recoverView .= Just rv{rvResume = not rv.rvResume, rvConfirm = Nothing}
            Vty.EvKey (Vty.KChar c) [] | c `elem` ['k', 'K'] -> choose rv "keep"
            Vty.EvKey (Vty.KChar c) [] | c `elem` ['d', 'D'] -> choose rv "discard"
            _ -> tuiUI . recoverView .= Just rv{rvConfirm = Nothing}
  where
    close :: EventM N TuiState ()
    close = tuiUI . recoverView .= Nothing

choose :: RecoverView -> Text -> EventM N TuiState ()
choose rv choice = case rv.rvPlan of
    Nothing -> showStatus StatusWarning "The sandbox is not loaded yet"
    Just plan
        | boolAt ["busy"] plan -> showStatus StatusWarning "A run uses this sandbox now: cancel or pause it first"
        | not (boolAt ["choices", choice, "available"] plan) ->
            showStatus StatusWarning ("Cannot " <> choice <> ": " <> fromMaybe "not available" (textAt ["choices", choice, "unavailable_because"] plan))
        | rv.rvConfirm /= Just choice -> do
            tuiUI . recoverView .= Just rv{rvConfirm = Just choice}
            showStatus StatusWarning ("Press " <> Text.toUpper (Text.take 1 choice) <> " again to " <> choice <> " recent edits and restart; any other key cancels")
        | otherwise -> do
            core <- readCore
            result <- liftIO $ Client.recoverSandbox (core ^. coreClient) rv.rvSession choice (if rv.rvResume then Just UntilBlocked else Nothing)
            tuiUI . recoverView .= Nothing
            case result of
                Left err -> showStatus StatusError ("Could not recover: " <> runnerErrorMessage err)
                Right out ->
                    let from = fromMaybe "?" (textAt ["started_from"] out)
                        started = boolAt ["started"] out
                        resumed = case (textAt ["resume_error"] out, valueAt ["resumed"] out) of
                            (Just e, _) -> ". Not resumed: " <> e
                            (_, Just Aeson.Null) -> ""
                            (_, Just _) -> ". Session resumed"
                            _ -> ""
                     in if started
                            then showStatus StatusInfo ("Sandbox recovered (" <> choice <> "), started from " <> from <> resumed)
                            else showStatus StatusError ("Sandbox recovered (" <> choice <> ") but did not start: " <> fromMaybe "" (textAt ["start_error"] out))

{- | The overlay's text: the session's status, the sandbox's state and last
error, the last good snapshot, then each choice and what it keeps or loses.
-}
recoverLines :: RecoverView -> [Text]
recoverLines rv = case rv.rvPlan of
    Nothing -> ["Loading..."]
    Just p ->
        [ "Session: " <> fromMaybe "?" (textAt ["session_status"] p) <> (if boolAt ["stuck"] p then " (stuck)" else "")
        , "Sandbox: " <> fromMaybe "?" (textAt ["sandbox_state"] p) <> ", instance " <> maybe "none" (\n -> n <> " (" <> fromMaybe "?" (textAt ["instance", "status"] p) <> ")") (textAt ["instance", "name"] p)
        , "Last error: " <> clip (fromMaybe "none recorded" (textAt ["last_error"] p <|> textAt ["session_status_detail"] p))
        , "Last good snapshot: "
            <> maybe
                "none (discard starts from the image)"
                (\i -> i <> " (after turn " <> maybe "?" showValue (valueAt ["last_good_snapshot", "turn_count"] p) <> ")")
                (textAt ["last_good_snapshot", "id"] p)
        ]
            <> ["Gone from the backend: " <> Text.intercalate ", " missing | let missing = textsAt ["missing_snapshots"] p, not (null missing)]
            <> ["A run uses this sandbox now: cancel or pause it first." | boolAt ["busy"] p]
            <> [""]
            <> choiceLines p "keep" "K: keep recent edits"
            <> [""]
            <> choiceLines p "discard" "D: discard recent edits"
            <> ["", "A: resume the session after: " <> (if rv.rvResume then "yes" else "no")]
  where
    choiceLines p name title
        | boolAt ["choices", name, "available"] p =
            [title]
                <> ["  restarts from " <> s | Just s <- [textAt ["choices", name, "starts_from"] p]]
                <> ["  keeps " <> k | k <- textsAt ["choices", name, "keeps"] p]
                <> ["  LOSES " <> k | k <- textsAt ["choices", name, "loses"] p]
        | otherwise = [title <> " (not possible)"] <> ["  " <> w | Just w <- [textAt ["choices", name, "unavailable_because"] p]]
    clip t = let one = Text.unwords (Text.words t) in if Text.length one > 300 then Text.take 300 one <> "..." else one
    showValue = \case
        Aeson.Number n -> Text.pack (show (round n :: Int))
        v -> Text.pack (show v)

valueAt :: [Text] -> Aeson.Value -> Maybe Aeson.Value
valueAt [] v = Just v
valueAt (k : ks) (Aeson.Object o) = KeyMap.lookup (Key.fromText k) o >>= valueAt ks
valueAt _ _ = Nothing

textAt :: [Text] -> Aeson.Value -> Maybe Text
textAt path v = case valueAt path v of
    Just (Aeson.String t) -> Just t
    _ -> Nothing

textsAt :: [Text] -> Aeson.Value -> [Text]
textsAt path v = case valueAt path v of
    Just (Aeson.Array xs) -> [t | Aeson.String t <- toList xs]
    _ -> []

boolAt :: [Text] -> Aeson.Value -> Bool
boolAt path v = valueAt path v == Just (Aeson.Bool True)
