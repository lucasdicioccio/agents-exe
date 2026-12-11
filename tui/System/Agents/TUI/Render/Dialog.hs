{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Dialog rendering functions for file path and file browser dialogs.
module System.Agents.TUI.Render.Dialog where

import Brick
import Brick.Widgets.Border (borderWithLabel)
import Brick.Widgets.Center (center)
import Brick.Widgets.Edit (renderEditor)
import Brick.Widgets.FileBrowser (renderFileBrowser)
import Control.Lens ((^.))
import qualified Data.Text as Text

import System.Agents.Session.Base (Envelope (..), Priority (..))
import System.Agents.TUI.Event.Mailbox (mailPreview, senderLabel)
import System.Agents.TUI.Event.Recover (recoverLines)
import System.Agents.TUI.FileBrowserNav (browserHint, browserStatusLine)
import System.Agents.TUI.Render.Attributes
import System.Agents.TUI.Types

-- | Render the file path input dialog overlay.
renderFilePathDialog :: TuiState -> Widget N
renderFilePathDialog st =
    center $
        withAttr dialogAttr $
            borderWithLabel (txt " Attach File (Ctrl+F) ") $
                vBox
                    [ txt "Enter file path (or mime/type;path for explicit type):"
                    , txt ""
                    , hLimit 60 $
                        renderEditor
                            (txt . Text.unlines)
                            True
                            (st ^. tuiUI . filePathInput)
                    , txt ""
                    , txt "Enter: confirm  Esc: cancel"
                    ]

-- | Render the file browser dialog overlay.
renderFileBrowserDialog :: TuiState -> Widget N
renderFileBrowserDialog st =
    case st ^. tuiUI . fileBrowser of
        Nothing -> renderFilePathDialog st
        Just fb ->
            center $
                withAttr dialogAttr $
                    borderWithLabel (txt " Attach File (Ctrl+F) ") $
                        vBox
                            [ hLimit 80 $ vLimit 20 $ renderFileBrowser True fb
                            , txt (browserStatusLine fb)
                            , txt ""
                            , txt (browserHint fb)
                            ]

{- | The mailbox overlay ('System.Agents.TUI.Event.Mailbox'): the session's
pending mail, oldest first, the selected one highlighted.
-}
renderMailboxDialog :: MailboxView -> Widget N
renderMailboxDialog mv =
    center $
        withAttr dialogAttr $
            borderWithLabel (txt (" Mailbox: " <> mv.mvTitle <> " (" <> Text.pack (show (length mv.mvMail)) <> " pending) ")) $
                hLimit 100 $
                    vBox
                        [ txt "Mail this session has not read yet. Cancelled mail is never delivered; its sender is told."
                        , txt ""
                        , vLimit 20 $ viewport MailboxViewport Vertical $ vBox rows
                        , txt ""
                        , txt $
                            if mv.mvConfirmPurge
                                then "Press P again to purge all pending mail; any other key keeps it"
                                else "Up/Down: select  Del/d: cancel selected  P: purge all  R: reload  Esc: close"
                        ]
  where
    rows
        | null mv.mvMail = [txt "Nothing pending."]
        | otherwise = zipWith row [0 ..] mv.mvMail
    row :: Int -> Envelope -> Widget N
    row i e =
        let (kind, preview) = mailPreview e.envBody
            line =
                "#" <> Text.pack (show e.envSeq) <> "  " <> senderLabel e.envFrom <> "  " <> kind
                    <> (if e.envPriority == Interrupt then " [interrupt]" else "")
                    <> "  " <> Text.pack (take 19 (show e.envSentAt))
            body = Text.take 160 (Text.unwords (Text.words preview))
            selected = i == mv.mvSelected
            w = vBox [txt ((if selected then "> " else "  ") <> line), padLeft (Pad 4) (txt (if Text.null body then " " else body))]
         in if selected then visible (withAttr draftSelectedAttr w) else w

{- | The sandbox recovery overlay ('System.Agents.TUI.Event.Recover'): the
sandbox's state and last error, and what each choice keeps or loses.
-}
renderRecoverDialog :: RecoverView -> Widget N
renderRecoverDialog rv =
    center $
        withAttr dialogAttr $
            borderWithLabel (txt (" Recover the sandbox: " <> rv.rvTitle <> " ")) $
                hLimit 100 $
                    vBox
                        [ vLimit 24 $ viewport RecoverViewport Vertical $ vBox [txtWrap (if Text.null l then " " else l) | l <- recoverLines rv]
                        , txt ""
                        , txt $ case rv.rvConfirm of
                            Just c -> "Press " <> Text.toUpper (Text.take 1 c) <> " again to " <> c <> " recent edits and restart; any other key cancels"
                            Nothing -> "K: keep edits  D: discard edits  A: resume after  R: reload  Esc: close"
                        ]
