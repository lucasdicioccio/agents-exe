{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The mailbox overlay: the focused session's pending mail (what it has
not read yet), to cancel one envelope or purge them all, through
'Client.listMail' and 'Client.dropMail'. The same view and actions as the
serve web UI's mailbox panel, so a session whose full mailbox refuses an
interrupt can be unblocked from the TUI too, embedded or attached.

Keys while it is open: Up\/Down select, Delete (or @d@) cancels the
selected envelope, @P@ twice purges all, @R@ reloads, Esc (or @q@) closes.
-}
module System.Agents.TUI.Event.Mailbox (
    handleOpenMailbox,
    handleMailboxKey,
    mailPreview,
    senderLabel,
) where

import Brick
import Brick.BChan (writeBChan)
import Control.Lens (use, (.=), (^.))
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import qualified Graphics.Vty as Vty

import qualified System.Agents.Host.Client as Client
import System.Agents.Protocol (runnerErrorMessage)
import System.Agents.Session.Base (
    Envelope (..),
    MailBody (..),
    Sender (..),
    SessionId (..),
    ToolCallId (..),
    UserQuery (..),
    sessionStatusText,
 )
import System.Agents.TUI.Event.Conversation (getFocusedConversation, readCore)
import System.Agents.TUI.Types (
    AppEvent (..),
    Conversation (..),
    MailboxView (..),
    N,
    StatusSeverity (..),
    TuiState,
    coreClient,
    eventChan,
    mailboxView,
    tuiUI,
 )

showStatus :: StatusSeverity -> Text -> EventM N TuiState ()
showStatus severity text = do
    chan <- use eventChan
    liftIO $ writeBChan chan (AppEvent_ShowStatus severity text)

-- | Open the overlay on the focused conversation's session, loading its pending mail.
handleOpenMailbox :: EventM N TuiState ()
handleOpenMailbox =
    getFocusedConversation >>= \case
        Nothing -> showStatus StatusWarning "No conversation selected"
        Just conv -> do
            tuiUI . mailboxView .= Just (MailboxView conv.conversationSessionId conv.conversationName [] 0 False)
            reload

-- | Load the session's pending mail again, keeping the selection in range.
reload :: EventM N TuiState ()
reload =
    use (tuiUI . mailboxView) >>= \case
        Nothing -> pure ()
        Just mv -> do
            core <- readCore
            liftIO (Client.listMail (core ^. coreClient) mv.mvSession True) >>= \case
                Left err -> showStatus StatusError ("Could not load the mailbox: " <> runnerErrorMessage err)
                Right mail ->
                    tuiUI . mailboxView
                        .= Just mv{mvMail = mail, mvSelected = max 0 (min mv.mvSelected (length mail - 1)), mvConfirmPurge = False}

-- | A key while the overlay is open.
handleMailboxKey :: Vty.Event -> EventM N TuiState ()
handleMailboxKey ev =
    use (tuiUI . mailboxView) >>= \case
        Nothing -> pure ()
        Just mv -> case ev of
            Vty.EvKey Vty.KEsc [] -> close
            Vty.EvKey (Vty.KChar 'q') [] -> close
            Vty.EvKey Vty.KUp [] -> select mv (mv.mvSelected - 1)
            Vty.EvKey Vty.KDown [] -> select mv (mv.mvSelected + 1)
            Vty.EvKey (Vty.KChar 'k') [] -> select mv (mv.mvSelected - 1)
            Vty.EvKey (Vty.KChar 'j') [] -> select mv (mv.mvSelected + 1)
            Vty.EvKey (Vty.KChar 'r') [] -> reload
            Vty.EvKey (Vty.KChar 'R') [] -> reload
            Vty.EvKey Vty.KDel [] -> cancelSelected mv
            Vty.EvKey (Vty.KChar 'd') [] -> cancelSelected mv
            Vty.EvKey (Vty.KChar 'P') []
                | mv.mvConfirmPurge -> purge mv
                | otherwise -> do
                    tuiUI . mailboxView .= Just mv{mvConfirmPurge = True}
                    showStatus StatusWarning ("Purge all " <> tshow (length mv.mvMail) <> " pending mail? Press P again to confirm")
            _ -> tuiUI . mailboxView .= Just mv{mvConfirmPurge = False}
  where
    close :: EventM N TuiState ()
    close = tuiUI . mailboxView .= Nothing
    select :: MailboxView -> Int -> EventM N TuiState ()
    select mv i = tuiUI . mailboxView .= Just mv{mvSelected = max 0 (min i (length mv.mvMail - 1)), mvConfirmPurge = False}

cancelSelected :: MailboxView -> EventM N TuiState ()
cancelSelected mv = case drop mv.mvSelected mv.mvMail of
    [] -> showStatus StatusWarning "No pending mail to cancel"
    (e : _) -> do
        core <- readCore
        result <- liftIO $ Client.dropMail (core ^. coreClient) mv.mvSession (Just e.envId)
        case result of
            Left err -> showStatus StatusError ("Could not cancel: " <> runnerErrorMessage err)
            Right _ -> showStatus StatusInfo ("Cancelled mail #" <> tshow e.envSeq <> " from " <> senderLabel e.envFrom)
        reload

purge :: MailboxView -> EventM N TuiState ()
purge mv = do
    core <- readCore
    result <- liftIO $ Client.dropMail (core ^. coreClient) mv.mvSession Nothing
    case result of
        Left err -> showStatus StatusError ("Could not purge: " <> runnerErrorMessage err)
        Right dropped -> showStatus StatusInfo ("Purged " <> tshow (length dropped) <> " pending mail of " <> mv.mvTitle)
    reload

-- | Who sent an envelope, in a few words.
senderLabel :: Sender -> Text
senderLabel = \case
    FromUser owner -> "user" <> maybe "" (" " <>) owner
    FromSession (SessionId uuid) agent -> "session " <> Text.take 8 (UUID.toText uuid) <> maybe "" (\a -> " (" <> a <> ")") agent
    FromToolCall (ToolCallId uuid) -> "tool call " <> Text.take 8 (UUID.toText uuid)
    FromSystem source -> "system: " <> source

-- | The kind of an envelope's body and a one-line preview of it.
mailPreview :: MailBody -> (Text, Text)
mailPreview = \case
    UserMessage q -> ("user message", q.queryText)
    AgentMessage text _ _ -> ("agent message", text)
    ToolCallFinished{} -> ("tool call finished", "")
    ContinuationResult{} -> ("continuation result", "")
    WatchedEvent _ name _ -> ("watched event", name)
    ToolCallNotice _ _ tool payload -> ("tool call notice", tool <> ": " <> encode payload)
    HelperReport _ status answer -> ("helper report", sessionStatusText status <> maybe "" (": " <>) answer)
    Control msg -> ("control", encode msg)
  where
    encode :: (Aeson.ToJSON a) => a -> Text
    encode = Text.decodeUtf8Lenient . LByteString.toStrict . Aeson.encode

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
