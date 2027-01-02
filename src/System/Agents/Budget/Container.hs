{-# LANGUAGE LambdaCase #-}

{- | Who pays for a session's container, and how its use is told to buckette.
What is counted, and when it is sent, is "System.Agents.SessionSandbox.Metering".

A report of a container is a request of its own. So nothing of it, such as a
dimension that the bucket does not have, can make a report of tokens fail.
-}
module System.Agents.Budget.Container (
    -- * The agent of a session
    AgentNote (..),
    noteAgent,
    forgetAgent,
    noteSameAgent,
    Pays (..),
    payerOf,

    -- * The key
    holdBudget,
    releaseBudget,

    -- * Sending
    Way (..),
    wayFor,
    knownDimensions,
    Delivery (..),
    send,
    traceLost,
) where

import Control.Concurrent.STM
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Control.Monad (forM_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.IO.Unsafe (unsafePerformIO)

import System.Agents.Budget.Ledger
import System.Agents.Budget.Run
import System.Agents.Budget.Session
import System.Agents.Budget.Tools (bucketDims, warnOnce)
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.SessionSandbox.Meter (Batch (..), Payer (..))

-------------------------------------------------------------------------------
-- The agent of a session
-------------------------------------------------------------------------------

{- | What is needed of a session's agent to find its budget when its container
starts, which is before its first completion, and with a budget that the
session may have got after its agent was built.
-}
data AgentNote = AgentNote
    { anOwner :: Maybe Text
    , anSlug :: Text
    , anModel :: Text
    , anBudget :: Maybe BudgetConfig
    , anBucket :: Maybe Text
    -- ^ The value of the parameter that names the bucket, if one does.
    , anSession :: Maybe Text
    -- ^ The session its use is reported as, if not the one that has the container.
    }

notesVar :: TVar (Map Text AgentNote)
notesVar = unsafePerformIO (newTVarIO Map.empty)
{-# NOINLINE notesVar #-}

noteAgent :: Text -> AgentNote -> IO ()
noteAgent sid note = atomically $ modifyTVar' notesVar (Map.insert sid note)

forgetAgent :: Text -> IO ()
forgetAgent sid = atomically $ modifyTVar' notesVar (Map.delete sid)

{- | The second session has the container of the first one's agent, and its use
is reported as the first one's: @agents-exe run@ counts the tokens of a session
file under an id of their own.
-}
noteSameAgent :: Text -> Text -> IO ()
noteSameAgent from to = atomically $ modifyTVar' notesVar $ \ns ->
    maybe ns (\note -> Map.insert to note{anSession = Just from} ns) (Map.lookup from ns)

data Pays
    = Pays Payer
    | -- | Its container is not counted.
      PaysNothing
    | -- | The session is not in this server's memory.
      PaysUnknown

-- | Who pays for the container of this session, which has this image.
payerOf :: Text -> Text -> IO Pays
payerOf sid image =
    Map.lookup sid <$> readTVarIO notesVar >>= \case
        Nothing -> pure PaysUnknown
        Just note ->
            getBudgetEnvFor sid >>= \case
                Nothing -> pure PaysNothing
                Just env -> do
                    share <- lookupShare env sid
                    counted <- helperReport sid
                    let payer = payerIn env (fromMaybe sid note.anSession)
                    pure . fromMaybe PaysNothing $ case share of
                        -- a helper's share says where it spends, and how it is counted
                        Just sh -> payer (AgentBudget note.anSlug note.anModel (reporting sh.shReport) sh.shBucket sh.shClass) (KeyMap.singleton "parent" (label sh.shParentSlug))
                        Nothing -> case note.anBudget of
                            Just cfg | Right ab <- resolveAgentBudgetFor env note.anOwner note.anSlug note.anModel (const note.anBucket) cfg -> payer ab KeyMap.empty
                            Just _ -> Nothing
                            Nothing -> counted >>= \r -> payer (AgentBudget note.anSlug note.anModel (reporting r) (fromMaybe "" env.beBucket) Nothing) KeyMap.empty
  where
    reporting r = BudgetConfig ModeReport Nothing (Just r) Nothing Nothing Nothing
    label = Aeson.String . Text.take 96
    payerIn env session ab more = do
        c <- ab.abConfig.budgetReport >>= (.reportContainer)
        pure $
            Pays
                Payer
                    { pyBucket = ab.abBucket
                    , pyClass = ab.abClass
                    , pySeconds = c.crSeconds
                    , pyDisk = c.crDiskGbHours
                    , pyBrought = env.beBrought
                    , pyMetadata = KeyMap.insert "image" (label image) (more <> usageMetadata env ab session "container")
                    }

-------------------------------------------------------------------------------
-- The key
-------------------------------------------------------------------------------

-- | The member that a container is of its session's account.
containerMember :: Text -> Text
containerMember = ("container:" <>)

{- | Keep the session's own budget, with its key, while its container runs: the
session may leave the memory long before that.
-}
holdBudget :: Text -> IO ()
holdBudget sid = shareBudgetWith sid (containerMember sid)

releaseBudget :: Text -> IO ()
releaseBudget = leaveBudget . containerMember

-------------------------------------------------------------------------------
-- Sending
-------------------------------------------------------------------------------

-- | Whether a report can be sent now.
data Way
    = Way BudgetEnv BucketId
    | -- | The session's budget has no key here, or the server has no buckette.
      NoWay

-- | For a budget the session brought ('True'), or the server's own.
wayFor :: Text -> Bool -> Text -> IO Way
wayFor sid brought bucket
    | brought = do
        found <- mapM member [sid, containerMember sid]
        pure $ case catMaybes found of
            (env : _) -> Way env (fromMaybe bucket env.beBucket)
            [] -> NoWay
    | otherwise = maybe NoWay (`Way` bucket) <$> getBudgetEnv
  where
    member who = do
        keyed <- hasBudgetKey who
        env <- getBudgetEnvFor who
        pure $ if keyed then env else Nothing

{- | Which dimensions may be reported. One that the bucket does not have is
told of once, and its use is not counted.
-}
knownDimensions :: BudgetEnv -> BucketId -> Payer -> IO (Text -> Bool)
knownDimensions env bucket p =
    bucketDims env bucket >>= \case
        Nothing -> pure (const True)
        Just dims -> do
            forM_ [(what, d) | (what, Just d) <- [("seconds", p.pySeconds), ("diskGbHours", p.pyDisk)], not (Set.member d dims)] $ \(what, d) ->
                warnOnce env ("unmapped:" <> bucket <> ":container:" <> what <> ":" <> d) (BudgetUnmapped bucket "container" what d)
            pure (`Set.member` dims)

data Delivery
    = Delivered
    | -- | buckette refuses this report, and always will.
      NeverTaken Text
    | -- | It may have been taken: to be sent again as it is.
      NoAnswer
    | -- | It was not taken: the key, or the bucket.
      NotTaken

-- | Send a report once.
send :: BudgetEnv -> Text -> Batch -> IO Delivery
send env sid b =
    env.beLedger.lgConsume b.baBucket request >>= \case
        Right outcome -> Delivered <$ traceOutcome (traceTo env.beTracer) (ReportJob b.baBucket sid request False) outcome
        Left (LedgerRequestError st code msg)
            | st `elem` [400, 409, 413, 422] -> pure (NeverTaken (code <> (if Text.null msg then "" else ": " <> msg)))
        Left (LedgerKeyRefused _ _) -> pure NotTaken
        Left (LedgerConfigError _ _) -> pure NotTaken
        Left _ -> pure NoAnswer
  where
    request = ConsumeRequest b.baAmounts True b.baClass (Just b.baKey) (fitMetadata [] b.baMetadata)

-- | Say that this use is not and will not be reported.
traceLost :: Text -> Text -> Amounts -> Text -> IO ()
traceLost sid bucket amounts why = do
    env <- getBudgetEnvFor sid
    tracer <- maybe defaultBudgetTracer (pure . (.beTracer)) env
    traceTo tracer (BudgetReportLost sid bucket amounts why)
