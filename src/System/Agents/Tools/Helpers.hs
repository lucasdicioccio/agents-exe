{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The two tools the @detached@ call mode brings with it
(@todos/helper-call-modes.md@ §4.3). They are added by the runtime, not
listed in an agent file:

* @message_parent@, for a session that is a detached helper: writes to its
  direct parent, with no address to get wrong. Allowed whatever the helper's
  @mailScope@ and @interruptScope@ say, 'Interrupt' included.
* @helpers@, for an agent that can start detached helpers: one tool for all
  of them, with the operations @list@, @send@, @status@, @stop@ and @wait@.

Both are thin wrappers over what @send-message@ and @wait@ already do
("System.Agents.Tools.SystemToolbox.Mail",
"System.Agents.Tools.SystemToolbox.ToolCallStatus") and over the front-end's
'MailRouter', with the address and the permission fixed.
-}
module System.Agents.Tools.Helpers (
    helpersTool,
    helpersToolName,
    messageParentTool,
    messageParentToolName,
    detachedHelperHeader,
    detachedCallResult,
) where

import Control.Concurrent.STM (atomically, orElse)
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as CByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID

import System.Agents.Tools.Arguments (invalidArguments, missingArgument, quoted)
import System.Agents.Session.Mailbox (MailRouter (..), MailboxInfo (..), SessionSummary (..))
import System.Agents.Session.Types (
    Envelope (..),
    MailBody (..),
    SessionId (..),
    SessionRelation (..),
 )
import System.Agents.ToolRegistration (ToolRegistration, registerIOScriptInLLM)
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..))
import System.Agents.Tools.Context (ToolExecutionContext (..))
import qualified System.Agents.Tools.IO as IOTools
import System.Agents.Tools.SystemToolbox.Mail (SendPolicy (..), sendMessageWith)
import System.Agents.Tools.SystemToolbox.ToolCallStatus (waitForCallsOrMail)
import System.Agents.Tools.SystemToolbox.Types (
    queryErrorText,
    SendMessageParams (..),
    WaitParams (..),
 )

helpersToolName :: Text
helpersToolName = "helpers"

messageParentToolName :: Text
messageParentToolName = "message_parent"

sessionText :: SessionId -> Text
sessionText (SessionId uuid) = UUID.toText uuid

encode :: Aeson.Value -> CByteString.ByteString
encode = LByteString.toStrict . Aeson.encode

failure :: Text -> CByteString.ByteString
failure msg = encode $ Aeson.object ["error" .= msg]

{- | The header put before the first message of a detached helper (§4.2): it
tells the helper whose helper it is and how its answers travel.
-}
detachedHelperHeader :: SessionId -> SessionId -> Maybe Text -> Text
detachedHelperHeader child parent parentAgent =
    "[detached helper session "
        <> sessionText child
        <> " of session "
        <> sessionText parent
        <> maybe "" (\slug -> " (agent \"" <> slug <> "\")") parentAgent
        <> ".\n Your final answers are sent to that session as mail: to reply to its mail, just\n"
        <> " answer. To write to it before you are done, or to ask it a question, use\n"
        <> " io_message_parent. It may write to you, and interrupt you, at any time.]\n\n"

-- | What a @detached@ call returns, at once (§4.1).
detachedCallResult :: Text -> SessionId -> Aeson.Value
detachedCallResult slug child =
    Aeson.object
        [ "mode" .= ("detached" :: Text)
        , "session_id" .= sessionText child
        , "agent" .= slug
        , "status" .= ("running" :: Text)
        , "note"
            .= ( "This helper is at work on your request, alongside you. Its answers arrive as mail: wait for them with "
                    <> "io_helpers {\"op\": \"wait\"}. Write to it again with io_helpers {\"op\": \"send\"}." ::
                    Text
               )
        ]

-------------------------------------------------------------------------------
-- message_parent
-------------------------------------------------------------------------------

data MessageParent = MessageParent
    { mpText :: Text
    , mpExpectsReply :: Bool
    , mpInterrupt :: Bool
    }

instance Aeson.FromJSON MessageParent where
    parseJSON = Aeson.withObject "message_parent" $ \v ->
        MessageParent
            <$> v .: "text"
            <*> (fromMaybe False <$> v .:? "expects_reply")
            <*> (fromMaybe False <$> v .:? "interrupt")

{- | @message_parent {"text", "expects_reply"?, "interrupt"?}@: a detached
helper writes to its direct parent.
-}
messageParentTool :: ToolRegistration
messageParentTool = registerIOScriptInLLM script props
  where
    script =
        IOTools.IOScript
            ( IOTools.IOScriptDescription
                messageParentToolName
                ( "writes to the session you are a detached helper of, before you are done: a progress note, a partial result, "
                    <> "or a question. Not for replies to its mail: your final answer of each run reaches it by itself."
                )
            )
            run
    props =
        [ ParamProperty "text" StringParamType "the message" True
        , ParamProperty "expects_reply" BoolParamType "true when you need an answer to go on (default false)" False
        , ParamProperty
            "interrupt"
            BoolParamType
            "true to interrupt the parent in what it is doing; keep it for what blocks you (default false)"
            False
        ]

    run :: ToolExecutionContext -> MessageParent -> IO CByteString.ByteString
    run ctx args = case ctxMailRouter ctx of
        Nothing -> pure $ failure "mail is not available in this context"
        Just router -> do
            mOwn <- router.mrLookup (ctxSessionId ctx)
            case mOwn of
                Just (info, _)
                    | info.miRelation == Just RelationDetached
                    , Just parent <- info.miParent -> do
                        sent <-
                            sendMessageWith
                                ToParentSend
                                ctx
                                SendMessageParams
                                    { smpTo = sessionText parent
                                    , smpText = mpText args
                                    , smpInReplyTo = Nothing
                                    , smpExpectsReply = mpExpectsReply args
                                    , smpInterrupt = mpInterrupt args
                                    }
                        pure $ either (failure . queryErrorText) (encode . Aeson.toJSON) sent
                _ -> pure $ failure "this session is not a detached helper: it has no parent to write to"

-------------------------------------------------------------------------------
-- helpers
-------------------------------------------------------------------------------

data HelpersCall = HelpersCall
    { hcOp :: Text
    , hcSession :: Maybe Text
    , hcText :: Maybe Text
    , hcExpectsReply :: Bool
    , hcInterrupt :: Bool
    , hcTimeoutSeconds :: Maybe Int
    }

instance Aeson.FromJSON HelpersCall where
    parseJSON = Aeson.withObject "helpers" $ \v ->
        HelpersCall
            <$> v .: "op"
            <*> v .:? "session"
            <*> v .:? "text"
            <*> (fromMaybe False <$> v .:? "expects_reply")
            <*> (fromMaybe False <$> v .:? "interrupt")
            <*> v .:? "timeout_seconds"

{- | @helpers {"op": "list" | "send" | "status" | "stop" | "wait", ...}@: a
parent's one tool for all its detached helpers.
-}
helpersTool :: ToolRegistration
helpersTool = registerIOScriptInLLM script props
  where
    script =
        IOTools.IOScript
            ( IOTools.IOScriptDescription
                helpersToolName
                ( "manages the helper sessions you started detached (prompt_agent_<slug> with \"mode\": \"detached\", or spawn-session). "
                    <> "op \"list\": your detached helpers and their status. "
                    <> "op \"send\" (session, text, expects_reply?, interrupt?): writes to one; it is its next message. "
                    <> "op \"status\" (session): its status, turn count and the start of its last answer. "
                    <> "op \"stop\" (session): stops its current run; the session stays. "
                    <> "op \"wait\" (timeout_seconds?): waits for mail, such as a helper's answer, which you get right after the result. "
                    <> "A helper's final answers reach you as mail by themselves."
                )
            )
            run
    props =
        [ ParamProperty "op" (EnumParamType ["list", "send", "status", "stop", "wait"]) "the operation" True
        , ParamProperty "session" StringParamType "for send, status, stop: the helper's session id" False
        , ParamProperty "text" StringParamType "for send: the message" False
        , ParamProperty "expects_reply" BoolParamType "for send: seldom needed, its answers reach you by themselves (default false)" False
        , ParamProperty "interrupt" BoolParamType "for send: true to interrupt the helper in what it is doing (default false)" False
        , ParamProperty "timeout_seconds" NumberParamType "for wait: how long to wait at most (default 30)" False
        ]

    run :: ToolExecutionContext -> HelpersCall -> IO CByteString.ByteString
    run ctx args = case ctxMailRouter ctx of
        Nothing -> pure $ failure "helper sessions are not available in this context"
        Just router -> case hcOp args of
            "list" -> listOp ctx router
            "send" -> withHelper ctx router args $ \sid _ -> case hcText args of
                Nothing -> pure $ failure (invalidArguments (missingArgument "text" <> " (a string)"))
                Just text -> do
                    sent <-
                        sendMessageWith
                            ToHelperSend
                            ctx
                            SendMessageParams
                                { smpTo = sessionText sid
                                , smpText = text
                                , smpInReplyTo = Nothing
                                , smpExpectsReply = hcExpectsReply args
                                , smpInterrupt = hcInterrupt args
                                }
                    pure $ either (failure . queryErrorText) (encode . Aeson.toJSON) sent
            "status" -> withHelper ctx router args $ \sid info -> do
                summary <- router.mrSummary sid
                pure . encode . Aeson.object $
                    [ "session_id" .= sessionText sid
                    , "agent" .= info.miAgentSlug
                    , "status" .= maybe info.miStatus (.ssumStatus) summary
                    ]
                        <> maybe
                            []
                            ( \s ->
                                [ "turns" .= s.ssumTurnCount
                                , "last_answer" .= fmap firstLines s.ssumLastAnswer
                                ]
                            )
                            summary
            "stop" -> withHelper ctx router args $ \sid _ -> do
                stopped <- router.mrStop sid
                pure $ case stopped of
                    Left err -> failure err
                    Right status -> encode $ Aeson.object ["session_id" .= sessionText sid, "status" .= status]
            "wait" -> do
                woken <- waitForCallsOrMail ctx (WaitParams "mail" (fromMaybe 30 (hcTimeoutSeconds args)))
                pure $ either (failure . queryErrorText) (encode . Aeson.toJSON) woken
            other -> pure $ failure ("unknown op: " <> quoted other <> ". Expected one of: list, send, status, stop, wait.")

    listOp :: ToolExecutionContext -> MailRouter -> IO CByteString.ByteString
    listOp ctx router = do
        sessions <- router.mrList
        unread <- case ctxAwaitMail ctx of
            Nothing -> pure []
            Just await -> atomically (await `orElse` pure [])
        let own = ctxSessionId ctx
            mine = [(sid, info) | (sid, info) <- sessions, isOwnDetached own info]
            unreadFrom sid = length [() | e <- unread, HelperReport from _ _ <- [e.envBody], from == sid]
        pure . encode $
            Aeson.object
                [ "helpers"
                    .= [ Aeson.object
                            [ "session_id" .= sessionText sid
                            , "agent" .= info.miAgentSlug
                            , "status" .= info.miStatus
                            , "unread_reports" .= unreadFrom sid
                            ]
                       | (sid, info) <- mine
                       ]
                ]

    -- Run an operation on one of the caller's own detached helpers.
    withHelper ::
        ToolExecutionContext ->
        MailRouter ->
        HelpersCall ->
        (SessionId -> MailboxInfo -> IO CByteString.ByteString) ->
        IO CByteString.ByteString
    withHelper ctx router args action = case hcSession args of
        Nothing -> pure $ failure (invalidArguments (missingArgument "session" <> ": the helper's session id (see op \"list\")"))
        Just txt -> case SessionId <$> UUID.fromText txt of
            Nothing -> pure $ failure ("not a session id: " <> quoted txt)
            Just sid -> do
                found <- router.mrLookup sid
                case found of
                    Just (info, _) | isOwnDetached (ctxSessionId ctx) info -> action sid info
                    _ -> pure $ failure ("session " <> txt <> " is not one of your detached helpers (see op \"list\")")

    isOwnDetached :: SessionId -> MailboxInfo -> Bool
    isOwnDetached own info = info.miParent == Just own && info.miRelation == Just RelationDetached

    -- The start of an answer: enough to know where the helper is.
    firstLines :: Text -> Text
    firstLines answer =
        let cut = Text.take 2000 (Text.unlines (take 12 (Text.lines answer)))
         in if Text.length cut < Text.length answer then cut <> "[...]" else answer
