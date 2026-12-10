{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Budgets, delivery 3 (@todos/buckette-integration.md@ slices 10, 11, 13,
14, 15): helper shares carved from the caller's run, the inherit default
(D7), a helper under a lower class, a split child bucket, a detached helper
held per run, @run.announce@, the session's budget view, @budget status@
and @budget init@, all against the in-memory ledger.
-}
module DelegationTests (delegationTestSuite) where

import Control.Exception (try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (getPermissions, readable)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, groupReadMode, intersectFileModes, nullFileMode, otherReadMode, unionFileModes)
import Test.Tasty
import Test.Tasty.HUnit

import BudgetTests (Fixture (..), baseCfg, bucket, completion, fixture, fixtureWith, model, parseBudget)
import System.Agents.Budget.Delegation
import System.Agents.Budget.Fleet
import System.Agents.Budget.Ledger
import System.Agents.Budget.Memory
import System.Agents.Budget.Run
import System.Agents.Budget.Trace
import System.Agents.Budget.Types
import System.Agents.Session.Base (LlmCompletion (..))

delegationTestSuite :: TestTree
delegationTestSuite =
    testGroup
        "Budget delegation and fleet"
        [ classTests
        , shareTests
        , fleetTests
        ]

-- | The caller: reserve mode, a hold of 1000 tokens, and this @delegation@ block.
callerJson :: LBS8.ByteString -> LBS8.ByteString
callerJson deleg =
    "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \
    \\"run\": {\"hold\": {\"tokens\": 1000}, \"max\": {\"tokens\": 2000}}"
        <> (if LBS8.null deleg then "" else ", \"delegation\": " <> deleg)
        <> "}"

callerBudget :: Fixture -> LBS8.ByteString -> AgentBudget
callerBudget fx raw = case parseBudget raw of
    Left e -> error e
    Right cfg -> either (error . Text.unpack) id (resolveAgentBudget fx.fxEnv "caller" "model" (const Nothing) cfg)

-- | The caller registers its budget and spends one completion: its run is open.
startCaller :: Fixture -> AgentBudget -> IO ()
startCaller fx ab = do
    registerSessionBudget fx.fxEnv "s1" ab
    seen <- newIORef []
    _ <- budgetComplete fx.fxEnv ab "s1" (model seen 100) completion
    pure ()

-- | One completion of a helper without a budget of its own, as AgentFactory builds it.
childStep :: Fixture -> Text -> Int -> IO (Either BudgetRefused ())
childStep fx child n = do
    seen <- newIORef []
    let inner = model seen n
    try (() <$ shareAwareComplete fx.fxEnv child "helper" "model" inner inner completion)

delegate :: Fixture -> Bool -> IO (Either DelegationRefused (Maybe Delegation))
delegate fx detached = beginDelegation fx.fxEnv (HelperCall "s1" "caller" "helper" Nothing detached)

expectDelegation :: Either DelegationRefused (Maybe Delegation) -> IO Delegation
expectDelegation = \case
    Right (Just d) -> pure d
    Right Nothing -> assertFailure "expected a share, got none" >> error "unreachable"
    Left r -> assertFailure ("expected a share, refused: " <> show r.drRefusal) >> error "unreachable"

traces :: Fixture -> IO [BudgetTrace]
traces fx = reverse <$> readIORef fx.fxTraces

classes :: BucketClasses
classes =
    BucketClasses
        (Map.fromList [("high", Map.empty), ("low", Map.fromList [("tokens", ClassFloorInfo 500 "never")]), ("same", Map.empty)])
        (Just "high")

classTests :: TestTree
classTests =
    testGroup
        "lower class (Q15)"
        [ testCase "a higher floor is lower" $ isLowerClass classes (Just "high") "low" ["tokens"] @?= Right ()
        , testCase "equal floors are not lower" $ assertLeft (isLowerClass classes (Just "high") "same" ["tokens"])
        , testCase "going up is refused" $ assertLeft (isLowerClass classes (Just "low") "high" ["tokens"])
        , testCase "an unknown class is refused" $ assertLeft (isLowerClass classes Nothing "nope" ["tokens"])
        , testCase "without a caller class, the default class is compared" $ isLowerClass classes Nothing "low" ["tokens"] @?= Right ()
        , testCase "no entry is inherit (D7)" $ delegationEntry Nothing "x" @?= DelegInherit
        ]
  where
    assertLeft :: Either Text () -> Assertion
    assertLeft = either (const (pure ())) (const (assertFailure "expected a refusal"))

shareTests :: TestTree
shareTests =
    testGroup
        "shares"
        [ testCase "carve: the helper spends from the caller's hold; the rest goes back" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 400}}}}"))
            dl <- delegate fx False >>= expectDelegation
            dl.dlKind @?= ShareCarved
            claimDelegation fx.fxEnv dl.dlToken "c1" >>= (@?= True)
            childStep fx "c1" 150 >>= either (assertFailure . show) pure
            endDelegation fx.fxEnv dl
            ts <- traces fx
            [(u, r) | BudgetReturned _ _ u r <- ts] @?= [(Map.fromList [("tokens", 150)], Map.fromList [("tokens", 250)])]
            -- one hold for the caller's run only: the helper took none
            holds <- activeHolds fx.fxMem bucket
            Map.size holds @?= 1
        , testCase "carve: a helper that would exceed its share is stopped" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 150}}}}"))
            dl <- delegate fx False >>= expectDelegation
            _ <- claimDelegation fx.fxEnv dl.dlToken "c1"
            childStep fx "c1" 100 >>= either (assertFailure . show) pure
            r <- childStep fx "c1" 100
            case r of
                Left (BudgetRefused _) -> pure ()
                Right () -> assertFailure "expected the share to stop the helper"
            stoppedCallText (Refusal ReasonExhausted MidRun ActStop Map.empty Map.empty Nothing Nothing "share used") "partial answer"
                @?= "sub-agent stopped: " <> refusalMessage (Refusal ReasonExhausted MidRun ActStop Map.empty Map.empty Nothing Nothing "share used") <> "\n\npartial answer"
        , testCase "carve: more than the caller's run may still use is refused before the helper starts" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 5000}}}}"))
            r <- delegate fx False
            case r of
                Left refused -> do
                    refused.drAction @?= ToolTell
                    assertBool "tells" ("sub-agent not started" `Text.isPrefixOf` refusedCallText refused.drRefusal)
                Right _ -> assertFailure "expected a refusal"
        , testCase "inherit (no entry): the helper spends from the caller's run" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson ""))
            dl <- delegate fx False >>= expectDelegation
            dl.dlKind @?= ShareInherit
            _ <- claimDelegation fx.fxEnv dl.dlToken "c1"
            childStep fx "c1" 200 >>= either (assertFailure . show) pure
            endDelegation fx.fxEnv dl
            _ <- endRun fx.fxEnv "s1" "idle"
            holds <- activeHolds fx.fxMem bucket
            Map.size holds @?= 0
        , testCase "none: the helper is not held to the caller's budget" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": \"none\"}}"))
            r <- delegate fx False
            case r of
                Right Nothing -> pure ()
                _ -> assertFailure "expected no share"
        , testCase "an unbudgeted caller shares nothing" $ do
            fx <- fixture 10000 baseCfg False
            r <- delegate fx False
            case r of
                Right Nothing -> pure ()
                _ -> assertFailure "expected no share"
        , testCase "a report-mode caller gives a report share" $ do
            fx <- fixture 10000 baseCfg False
            registerSessionBudget fx.fxEnv "s1" (callerBudget fx "{\"mode\": \"report\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}}")
            dl <- delegate fx False >>= expectDelegation
            dl.dlKind @?= ShareReport
        , testCase "a lower class: the helper's own reservation, under its class" $ do
            let mb = (memBucket [("tokens", (10000, True))]){mbFloors = Map.fromList [("high", Map.empty), ("low", Map.fromList [("tokens", 500)])], mbDefaultClass = Just "high"}
            fx <- fixtureWith mb baseCfg{bkClass = Just "high", bkAgentClasses = Map.fromList [("helper", "low")]} False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 300}}}}"))
            dl <- delegate fx False >>= expectDelegation
            dl.dlKind @?= ShareReserved
            ts <- traces fx
            [c | BudgetDelegatedReserved{btClass = c} <- ts] @?= [Just "low"]
            _ <- claimDelegation fx.fxEnv dl.dlToken "c1"
            childStep fx "c1" 100 >>= either (assertFailure . show) pure
            endDelegation fx.fxEnv dl
            Map.size <$> activeHolds fx.fxMem bucket >>= (@?= 1)
        , testCase "a class that is not lower is refused" $ do
            -- the caller spends as "low" (floor 500); "high" (no floor) is not lower
            let mb = (memBucket [("tokens", (10000, True))]){mbFloors = Map.fromList [("high", Map.empty), ("low", Map.fromList [("tokens", 500)])], mbDefaultClass = Just "high"}
            fx <- fixtureWith mb baseCfg{bkClass = Just "low", bkAgentClasses = Map.fromList [("helper", "high")]} False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 300}}}}"))
            r <- delegate fx False
            case r of
                Left refused -> refused.drRefusal.rfReason @?= ReasonConfig
                Right _ -> assertFailure "expected a refusal"
        , testCase "split: a child bucket, a hold on it, reclaimed at the end" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson "{\"agents\": {\"helper\": {\"allocation\": {\"tokens\": 600}, \"carve\": \"split\", \"scopedKey\": true}}}"))
            dl <- delegate fx False >>= expectDelegation
            dl.dlKind @?= ShareSplit
            _ <- claimDelegation fx.fxEnv dl.dlToken "c1"
            childStep fx "c1" 100 >>= either (assertFailure . show) pure
            endDelegation fx.fxEnv dl
            cs <- calls fx.fxMem
            assertBool "split" (not (null [() | CallSplit{} <- cs]))
            assertBool "scoped key" (not (null [() | CallMintKey{} <- cs]))
            assertBool "reclaimed" (not (null [() | CallReclaim{} <- cs]))
            ts <- traces fx
            assertBool "split traced" (not (null [() | BudgetSplit{} <- ts]))
            assertBool "reclaim traced" (not (null [() | BudgetReclaimed{} <- ts]))
        , testCase "a detached helper without an entry is held per run, by the caller's hold (D7)" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson ""))
            dl <- delegate fx True >>= expectDelegation
            dl.dlKind @?= ShareReserved
            _ <- claimDelegation fx.fxEnv dl.dlToken "d1"
            -- the call returns at once (no endDelegation); the helper's runs go on
            childStep fx "d1" 100 >>= either (assertFailure . show) pure
            Map.size <$> activeHolds fx.fxMem bucket >>= (@?= 2)
            _ <- endRun fx.fxEnv "d1" "idle"
            Map.size <$> activeHolds fx.fxMem bucket >>= (@?= 1)
            -- its next run holds again
            childStep fx "d1" 100 >>= either (assertFailure . show) pure
            Map.size <$> activeHolds fx.fxMem bucket >>= (@?= 2)
            isJust <$> lookupShare fx.fxEnv "d1" >>= (@?= True)
        , testCase "announce: the model is told once what is left" $ do
            fx <- fixture 10000 baseCfg False
            let ab = callerBudget fx "{\"mode\": \"reserve\", \"report\": {\"tokens\": {\"total\": \"tokens\"}}, \"run\": {\"hold\": {\"tokens\": 1000}, \"announce\": {\"below\": 0.5}}}"
            seen <- newIORef []
            mapM_ (\_ -> budgetComplete fx.fxEnv ab "s1" (model seen 300) completion) [1 :: Int .. 3]
            prompts <- reverse <$> readIORef seen
            let notes = [i | (i, c) <- zip [1 :: Int ..] prompts, "[budget] about" `Text.isInfixOf` Text.pack (show c.completePrompt)]
            notes @?= [3]
        , testCase "the session's budget view: amounts, and ids only when asked" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson ""))
            full <- sessionBudgetView fx.fxEnv True "s1"
            short <- sessionBudgetView fx.fxEnv False "s1"
            case (full, short) of
                (Just (Aeson.Object f), Just (Aeson.Object s)) -> do
                    assertBool "run" (KeyMap.member "run" f && KeyMap.member "run" s)
                    assertBool "bucket with ids" (KeyMap.member "bucket" f)
                    assertBool "no bucket without" (not (KeyMap.member "bucket" s))
                other -> assertFailure (show other)
            sessionBudgetView fx.fxEnv False "nobody" >>= (@?= Nothing)
        ]

fleetTests :: TestTree
fleetTests =
    testGroup
        "budget status and init"
        [ testCase "status reads the bucket and its open reservations" $ do
            fx <- fixture 10000 baseCfg False
            startCaller fx (callerBudget fx (callerJson ""))
            st <- budgetStatus fx.fxMem.mlLedger bucket
            case st of
                Right v@(Aeson.Object o) -> do
                    assertBool "bucket" (KeyMap.member "bucket" o)
                    case KeyMap.lookup "reservations" o of
                        Just (Aeson.Array a) -> length a @?= 1
                        other -> assertFailure (show other)
                    assertBool "renders" ("open reservations:" `Text.isInfixOf` renderStatus v)
                other -> assertFailure (show other)
        , testCase "status of an unknown bucket fails" $ do
            fx <- fixture 10000 baseCfg False
            st <- budgetStatus fx.fxMem.mlLedger "nope"
            assertBool "fails" (either (const True) (const False) st)
        , testCase "init creates the bucket, its classes and the key; again is the same bucket" $ do
            mem <- newMemoryLedger
            let raw =
                    "{\"title\": \"fleet\", \"idempotencyKey\": \"fleet-1\", \
                    \\"dimensions\": {\"tokens\": {\"amount\": 100000}}, \
                    \\"classes\": {\"interactive\": {}, \"batch\": {\"tokens\": {\"floor\": 20000, \"release\": \"never\"}}}, \
                    \\"defaultClass\": \"interactive\", \"key\": {\"classes\": [\"interactive\", \"batch\"]}}"
            spec <- either (assertFailure . ("spec: " <>)) pure (Aeson.eitherDecode raw)
            r1 <- budgetInit mem.mlLedger spec True >>= either (assertFailure . Text.unpack) pure
            r2 <- budgetInit mem.mlLedger spec False >>= either (assertFailure . Text.unpack) pure
            r1.irBucket @?= r2.irBucket
            r1.irKey @?= Just "bk_memory_minted"
            r2.irKey @?= Nothing
            assertBool "classes" ("batch" `elem` r1.irClasses)
            mb <- readBucket mem r1.irBucket
            fmap (Map.keys . (.mbFloors)) mb @?= Just ["batch", "interactive"]
        , testCase "the minted key is stored under its id, owner-only, beside the other keys" $
            withSystemTempDirectory "budget-init" $ \dir -> do
                let path = dir </> "keys.json"
                writeFile path "{\"keys\": [{\"id\": \"openai\", \"value\": \"sk-x\"}, {\"id\": \"buckette\", \"value\": \"old\"}]}"
                storeApiKey path "buckette" "bk_new" >>= (@?= Right ())
                Just v <- Aeson.decodeFileStrict path :: IO (Maybe Aeson.Value)
                v @?= Aeson.object ["keys" Aeson..= [Aeson.object ["id" Aeson..= ("openai" :: Text), "value" Aeson..= ("sk-x" :: Text)], Aeson.object ["id" Aeson..= ("buckette" :: Text), "value" Aeson..= ("bk_new" :: Text)]]]
                mode <- fileMode <$> getFileStatus path
                (mode `intersectFileModes` (groupReadMode `unionFileModes` otherReadMode)) @?= nullFileMode
                readable <$> getPermissions path >>= (@?= True)
        ]
