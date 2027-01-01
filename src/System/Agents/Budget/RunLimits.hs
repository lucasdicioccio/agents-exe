{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | An agent's @runLimits@: the most one of its runs may ask of the model,
in completions, tokens and calls of a tool, counted in this process. No
buckette is involved; an agent with both has both.

Past a limit the run ends as one that buckette refuses does
("System.Agents.Budget.Run"): 'BudgetRefused' before the next completion, or
under @onLimit: "degrade"@ one last completion without tools. So whatever
handles a refused run (the runner, @run@, a caller's tool call) handles this.

A run goes from a message to its final answer. Its count is kept in memory by
session, over tail calls, compactions and waits for a deferred call. When this
process has no count (it restarted, or the @session@ commands run each step in
a process of their own), the count starts from the session's turns since the
last final answer.
-}
module System.Agents.Budget.RunLimits (
    LimitedAgent (..),
    limitComplete,
    refuseCall,
    limitPortal,

    -- * Runs
    beginRun,
    endRun,
    runRefusal,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (throwIO)
import Control.Monad (when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.IO.Unsafe (unsafePerformIO)

import System.Agents.Budget.Run hiding (endRun, runRefusal)
import System.Agents.Budget.Types
import System.Agents.LLMs.OpenAI (TokenUsage (..))
import System.Agents.Session.Base (LlmCompletion (..))
import System.Agents.Session.Types (LlmResponse (..), LlmToolCall, LlmTurnContent (..), PartialUserTurnContent (..), TrackedToolCall (..), Turn (..), UserTurnContent (..), llmToolCallName, scriptCallCounts)
import System.Agents.Tools.Context (ToolCall (..), ToolPortal, ToolResult (..))

-- | An agent as it runs in one session.
data LimitedAgent = LimitedAgent
    { laSession :: Text
    -- ^ The key of the session's run ('System.Agents.AgentFactory.budgetSessionKey').
    , laSlug :: Text
    , laLimits :: Maybe RunLimits
    }

data Usage = Usage
    { usCompletions :: Int
    , usTokens :: Double
    , usCalls :: Map Text Int
    -- ^ Calls asked for, those refused included: over the limit means one was refused.
    }

{- | The limits of one agent of a run, and what the run used since that agent
came in. A session tail-called to another agent has one per agent: the first
one's limits still hold, for the whole run.
-}
data Frame = Frame RunLimits Usage

data LimitedRun = LimitedRun
    { lrFrames :: Map Text Frame
    -- ^ By agent slug.
    , lrFresh :: Bool
    -- ^ The run began in this process: the session's earlier turns are not its own.
    , lrStopped :: Maybe Refusal
    -- ^ Its last completion was asked for.
    }

-- | Process-wide, by session, as the open runs of a 'BudgetEnv' are.
limitedRuns :: TVar (Map Text LimitedRun)
limitedRuns = unsafePerformIO (newTVarIO Map.empty)
{-# NOINLINE limitedRuns #-}

-- | A new run of a session starts: nothing done before counts.
beginRun :: Text -> IO ()
beginRun key = atomically $ modifyTVar' limitedRuns (Map.insert key (LimitedRun Map.empty True Nothing))

-- | A session's run is over; the limit that ended it, when it had a last completion.
endRun :: Text -> IO (Maybe Refusal)
endRun key = atomically $ stateTVar limitedRuns (\m -> (Map.lookup key m >>= (.lrStopped), Map.delete key m))

-- | The limit that gave the session's run its last completion.
runRefusal :: Text -> IO (Maybe Refusal)
runRefusal key = (>>= (.lrStopped)) . Map.lookup key <$> readTVarIO limitedRuns

{- | The session's run, with this agent's limits in it. 'Nothing' when no
agent of the run has any.
-}
openLimited :: LimitedAgent -> Usage -> STM (Maybe LimitedRun)
openLimited agent before = do
    found <- Map.lookup agent.laSession <$> readTVar limitedRuns
    case agent.laLimits of
        Just limits | countsSomething limits -> do
            let run = maybe (LimitedRun Map.empty False Nothing) id found
                start = if run.lrFresh then noUsage else before
                frames = Map.insertWith (\_ (Frame _ used) -> Frame limits used) agent.laSlug (Frame limits start) run.lrFrames
                run' = run{lrFrames = frames}
            modifyTVar' limitedRuns (Map.insert agent.laSession run')
            pure (Just run')
        _ -> pure (found >>= \run -> if Map.null run.lrFrames then Nothing else Just run)

addUsage :: LimitedAgent -> (Usage -> Usage) -> STM ()
addUsage agent f = modifyTVar' limitedRuns (Map.adjust (\r -> r{lrFrames = Map.map (\(Frame l u) -> Frame l (f u)) r.lrFrames}) agent.laSession)

noUsage :: Usage
noUsage = Usage 0 0 Map.empty

{- | What the run that a session's turns (newest first) end with used so far:
the turns after its last final answer.
-}
usageOf :: [Turn] -> Usage
usageOf turns =
    Usage
        (length answers)
        (sum [maybe 0 (fromIntegral . (.tokenTotalTokens)) a.llmResponse.responseTokenUsage | a <- answers])
        (Map.unionsWith (+) (countCalls (concatMap callsOf current) : concatMap scripted current))
  where
    current = takeWhile (not . isFinalAnswer) turns
    answers = [a | LlmTurn a _ <- current]
    isFinalAnswer = \case
        LlmTurn a _ -> null a.llmToolCalls
        _ -> False
    callsOf = \case
        UserTurn u _ -> map fst u.userToolResponses
        PartialUserTurn p _ -> map (.tcCall) p.pTrackedToolCalls
        LlmTurn _ _ -> []
    -- What a running script asked the client for.
    scripted = \case
        PartialUserTurn p _ -> [scriptCallCounts s | tc <- p.pTrackedToolCalls, Just s <- [tc.tcScriptCalls]]
        _ -> []

countCalls :: [LlmToolCall] -> Map Text Int
countCalls calls = Map.fromListWith (+) [(llmToolCallName c, 1) | c <- calls]

-- | The first limit a run is past, and what its agent wants done.
overLimit :: LimitedRun -> Maybe Refusal
overLimit run = listToMaybe (mapMaybe frameOver (Map.elems run.lrFrames))
  where
    frameOver :: Frame -> Maybe Refusal
    frameOver (Frame limits used) = refusal limits <$> (completions <|> tokens <|> calls)
      where
        completions = case limits.rlCompletions of
            Just n | used.usCompletions >= n -> Just ("completions: " <> showInt n)
            _ -> Nothing
        tokens = case limits.rlTokens of
            Just n | used.usTokens >= fromIntegral n -> Just ("tokens: " <> showInt n <> ", used " <> showAmount used.usTokens)
            _ -> Nothing
        calls = listToMaybe ["toolCalls." <> name <> ": " <> showInt n | (name, n) <- Map.toList limits.rlToolCalls, Map.findWithDefault 0 name used.usCalls > n]
    refusal :: RunLimits -> Text -> Refusal
    refusal limits what =
        Refusal
            { rfReason = ReasonRunLimit
            , rfStage = MidRun
            , rfAction = limits.rlOnLimit
            , rfRequested = Map.empty
            , rfShort = Map.empty
            , rfEta = Nothing
            , rfFloor = Nothing
            , rfDetail = "runLimits." <> what
            }

showInt :: Int -> Text
showInt = Text.pack . show

data Verdict
    = Unlimited
    | Go
    | WrapUp Refusal
    | Refused Refusal

{- | Wrap an agent's @complete@ with the limits of its session's run. An
agent without limits, in a run without any, gets its completion as it is.

A completion that is not the session's own (the summary of a compaction: it
has no session id) counts, and is refused past a limit, but it is never the
run's last one.
-}
limitComplete :: LimitedAgent -> (LlmCompletion -> IO (LlmResponse, [LlmToolCall])) -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
limitComplete agent inner completion = do
    verdict <- atomically $ do
        opened <- if aside then openLimited agent{laLimits = Nothing} noUsage else openLimited agent before
        let v = maybe Unlimited judge opened
        case v of
            Go -> addUsage agent countCompletion
            WrapUp refusal -> do
                addUsage agent countCompletion
                modifyTVar' limitedRuns (Map.adjust (\r -> r{lrStopped = Just refusal}) agent.laSession)
            _ -> pure ()
        pure v
    case verdict of
        Unlimited -> inner completion
        Go -> inner completion >>= counted completion
        Refused refusal -> throwIO (BudgetRefused refusal{rfAction = ActStop})
        WrapUp _ -> do
            let last' = (withNote completion wrapUpNote){completeTools = []}
            (rsp, _) <- inner last' >>= counted last'
            pure (rsp, [])
  where
    aside = isNothing completion.completeSessionId
    -- The turn being answered is not in the history: its calls are the ones answered.
    before =
        let used = usageOf completion.completeConversationHistory
         in used{usCalls = Map.unionWith (+) used.usCalls (countCalls (map fst completion.completeToolResponses))}
    judge :: LimitedRun -> Verdict
    judge run = case (run.lrStopped, overLimit run) of
        (Just refusal, _) -> Refused refusal
        (_, Just refusal)
            | refusal.rfAction == ActDegrade && not aside -> WrapUp refusal
            | otherwise -> Refused refusal
        _ -> Go
    countCompletion :: Usage -> Usage
    countCompletion u = u{usCompletions = u.usCompletions + 1}
    counted asked out = do
        frames <- maybe [] (Map.elems . (.lrFrames)) . Map.lookup agent.laSession <$> readTVarIO limitedRuns
        when (or [isJust l.rlTokens | Frame l _ <- frames]) $ do
            -- As a budget counts them: estimated from bytes when the provider says nothing.
            let (amounts, _) = usageAmounts emptyReport{reportTokens = Map.singleton TokTotal "tokens"} asked out
            atomically $ addUsage agent (\u -> u{usTokens = u.usTokens + sum amounts})
        pure out

wrapUpNote :: Text
wrapUpNote = "[run limit] This run has reached a limit. Do not call any tool: give your final answer now, from what you already know."

{- | Count a tool call the model asked for; the text to answer it with when it
is over its tool's limit, and must not run. The run ends at its next
completion.
-}
refuseCall :: LimitedAgent -> [Turn] -> LlmToolCall -> IO (Maybe Text)
refuseCall agent turns call = refuseNamed agent (usageOf turns) (llmToolCallName call)

refuseNamed :: LimitedAgent -> Usage -> Text -> IO (Maybe Text)
refuseNamed agent before name = atomically $ do
    opened <- openLimited agent before
    case opened of
        Nothing -> pure Nothing
        Just run -> do
            addUsage agent (\u -> u{usCalls = Map.insertWith (+) name 1 u.usCalls})
            pure $
                listToMaybe
                    [ "[run limit] Not run: a run may call " <> name <> " " <> showInt n <> " times at most (runLimits.toolCalls). The run ends here."
                    | Frame limits used <- Map.elems run.lrFrames
                    , Just n <- [Map.lookup name limits.rlToolCalls]
                    , Map.findWithDefault 0 name used.usCalls >= n
                    ]

-- | The same for the calls a tool makes (a Lua script's @tools.call@).
limitPortal :: LimitedAgent -> ToolPortal -> ToolPortal
limitPortal agent portal ctx call =
    refuseNamed agent noUsage call.callToolName >>= \case
        Nothing -> portal ctx call
        Just why ->
            pure
                ToolResult
                    { resultData = Aeson.object ["error" .= why, "toolName" .= call.callToolName]
                    , resultDuration = 0
                    , resultTraceId = "run-limit-refused"
                    }
