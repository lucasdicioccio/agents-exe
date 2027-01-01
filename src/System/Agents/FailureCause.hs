{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Why a run failed, as a code of a fixed list.

'FailureCode' is the only list: the @cause@ of a session and of its
@session.failed@ event, the @category@ of the log line, the API's description
and the texts of the UIs are all made from it.

A cause holds the code and, when a time limit was reached, that limit. Never
a text, an address or a secret: those may be in the session's
@status_detail@, which stays the place for them.
-}
module System.Agents.FailureCause (
    -- * The list
    FailureCode (..),
    allFailureCodes,
    failureCodeText,
    parseFailureCode,
    failureCodeMeaning,

    -- * A cause
    FailureCause (..),
    failureCause,
    describeLimit,
    failureCausePairs,
    parseFailureCause,

    -- * Finding it
    LlmCallFailed (..),
    causeOfException,
    causeOfText,
) where

import Control.Exception (Exception (..), SomeException)
import Data.Aeson ((.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as Aeson
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

-- | What ended a run. Codes are added, never renamed: clients compare them.
data FailureCode
    = LlmConnection
    | LlmTimeout
    | LlmContextOverflow
    | LlmHttpStatus
    | LlmBadResponse
    | LlmError
    | NarrowingLostCause
    | ModelAddressCause
    | ConflictCause
    | ToolErrorCause
    | BudgetRefusedCause
    | CancelledCause
    | OtherCause
    deriving (Show, Eq, Ord, Enum, Bounded)

allFailureCodes :: [FailureCode]
allFailureCodes = [minBound .. maxBound]

-- | The code as clients and the log see it.
failureCodeText :: FailureCode -> Text
failureCodeText code = case code of
    LlmConnection -> "llm_connection"
    LlmTimeout -> "llm_timeout"
    LlmContextOverflow -> "llm_context_overflow"
    LlmHttpStatus -> "llm_http_status"
    LlmBadResponse -> "llm_bad_response"
    LlmError -> "llm_error"
    NarrowingLostCause -> "narrowing_lost"
    ModelAddressCause -> "model_address_mismatch"
    ConflictCause -> "conflict"
    ToolErrorCause -> "tool_error"
    BudgetRefusedCause -> "budget_refused"
    CancelledCause -> "cancelled"
    OtherCause -> "other"

-- | Read a code. One this program does not know (a newer server's) is 'OtherCause'.
parseFailureCode :: Text -> FailureCode
parseFailureCode t = Map.findWithDefault OtherCause t known
  where
    known = Map.fromList [(failureCodeText c, c) | c <- allFailureCodes]

-- | What a code says, for people.
failureCodeMeaning :: FailureCode -> Text
failureCodeMeaning code = case code of
    LlmConnection -> "the model's server could not be reached"
    LlmTimeout -> "the model did not answer in time"
    LlmContextOverflow -> "the conversation is too long for the model"
    LlmHttpStatus -> "the model's server answered with an error"
    LlmBadResponse -> "the model's server answered something that is not a completion"
    LlmError -> "the call to the model failed"
    NarrowingLostCause -> "the session lost the restrictions it was started with"
    ModelAddressCause -> "the agent would call its model at another address than the session expects"
    ConflictCause -> "something else changed the session during the run"
    ToolErrorCause -> "a tool failed in a way that ended the run"
    BudgetRefusedCause -> "a budget or a limit stopped the run"
    CancelledCause -> "the run was cancelled"
    OtherCause -> "another cause"

-- | A code and, when a time limit was reached, the limit in seconds.
data FailureCause = FailureCause
    { fcCode :: FailureCode
    , fcLimitSeconds :: Maybe Int
    }
    deriving (Show, Eq)

-- | A cause that is no time limit.
failureCause :: FailureCode -> FailureCause
failureCause code = FailureCause code Nothing

-- | The limit that was reached, to put after a text for people; empty without one.
describeLimit :: FailureCause -> Text
describeLimit c = maybe "" (\s -> " (time limit: " <> Text.pack (show s) <> " s)") c.fcLimitSeconds

-- | The fields of a cause, the same in a session and in an event.
failureCausePairs :: Maybe FailureCause -> [Aeson.Pair]
failureCausePairs Nothing = []
failureCausePairs (Just c) =
    ("cause" .= failureCodeText c.fcCode)
        : ["cause_limit_seconds" .= s | Just s <- [c.fcLimitSeconds]]

-- | The cause in an object with 'failureCausePairs'; 'Nothing' without one.
parseFailureCause :: Aeson.Object -> Aeson.Parser (Maybe FailureCause)
parseFailureCause o = do
    code <- o .:? "cause"
    limit <- o .:? "cause_limit_seconds"
    pure $ (\c -> FailureCause (parseFailureCode c) limit) <$> code

{- | A call to a model that failed: why, and the text that goes in the
session's @status_detail@.
-}
data LlmCallFailed = LlmCallFailed
    { lcfCause :: FailureCause
    , lcfText :: Text
    }

instance Show LlmCallFailed where
    show = Text.unpack . lcfText

instance Exception LlmCallFailed where
    displayException = show

-- | Why a run failed, from what it threw.
causeOfException :: SomeException -> FailureCause
causeOfException e = maybe (causeOfText (Text.pack (displayException e))) lcfCause (fromException e)

{- | The cause read off a text, for what has no type of its own. A text that
quotes the provider is recognised first by what agents-exe wrote before the
quote.
-}
causeOfText :: Text -> FailureCause
causeOfText reason = failureCause code
  where
    code
        | reason == "narrowing_lost" = NarrowingLostCause
        | has "LLM API call failed: HTTP error" = if contextOverflow then LlmContextOverflow else LlmHttpStatus
        | has "LLM stream error" = LlmError
        | has "ConnectionFailure" || has "ConnectionTimeout" || has "Connection refused" || has "could not reach " = LlmConnection
        | has "ResponseTimeout" || has " did not answer in time" = LlmTimeout
        | has "StatusCodeException" = LlmHttpStatus
        | has "Failed to parse LLM response" || has "json decode body error" = LlmBadResponse
        | has "LLM API call failed" || has "HttpExceptionRequest" || (has "the request to " && has " failed: ") = LlmError
        | has "ConcurrentModification" = ConflictCause
        | "budget_" `Text.isPrefixOf` reason || has "BudgetRefused" = BudgetRefusedCause
        | has "AsyncCancelled" || has "thread killed" = CancelledCause
        | has "hook tool" || has "tool-invocation hook" || has "Toolbox:" = ToolErrorCause
        | otherwise = OtherCause
    has needle = needle `Text.isInfixOf` reason
    lower = Text.toLower reason
    contextOverflow =
        any
            (`Text.isInfixOf` lower)
            ["context size", "context length", "context window", "maximum context", "too many tokens"]
