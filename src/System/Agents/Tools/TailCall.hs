{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a tail call and the @compact@ capability share on the tool side
(@todos/helper-call-modes.md@ §5.2, §5.5, §6): the restrictions are checked
from the call's context, and the request goes through the session's
'ctxContinueAs' hook, which posts the control mail the loop's driver acts
on.
-}
module System.Agents.Tools.TailCall (
    requestContinue,
    noSessionToContinue,
    compactResult,
) where

import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Text (Text)

import System.Agents.Session.Continue (TailCallCheck (..), tailCallRefusal)
import System.Agents.Session.Mailbox (ContinueCall (..))
import System.Agents.Session.Types (ToolCallState (..), TrackedToolCall (..), llmToolCallName)
import System.Agents.Tools.Context (ToolExecutionContext (..))

{- | Ask for the session to continue in a new frame. 'Left' is the reason it
is refused, and then nothing else happened; 'Right' is the request's id.
With @abandon@, the calls still running in the background are cancelled
first.
-}
requestContinue :: ToolExecutionContext -> Bool -> ContinueCall -> IO (Either Text Text)
requestContinue ctx abandon call = case ctx.ctxContinueAs of
    Nothing -> pure (Left noSessionToContinue)
    Just hook -> do
        let running = [tc | tc <- ctx.ctxSessionToolCalls, tc.tcState == Running]
            check =
                TailCallCheck
                    { tccTurnToolCalls = ctx.ctxTurnToolCalls
                    , tccRunningCalls = map (llmToolCallName . (.tcCall)) running
                    , tccAbandonCalls = abandon
                    }
        case tailCallRefusal check of
            Just reason -> pure (Left reason)
            Nothing -> do
                forM_ ctx.ctxCancelToolCall $ \cancel -> mapM_ (cancel . (.tcId)) running
                hook call

{- | The refusal of a tail call made where there is no session to continue:
a helper that runs inside its caller's tool call (@agents-exe run@, the MCP
server), §7.6.
-}
noSessionToContinue :: Text
noSessionToContinue =
    "a tail call or a compaction is not available here: this agent runs inside its caller's tool call, "
        <> "which has no session of its own to continue. Answer the caller instead."

-- | The result recorded for a @compact@ call.
compactResult :: Text -> Aeson.Value
compactResult requestId =
    Aeson.object
        [ "compacted" .= True
        , "request" .= requestId
        , "note" .= ("Your conversation is replaced by your summary at the end of this turn." :: Text)
        ]
