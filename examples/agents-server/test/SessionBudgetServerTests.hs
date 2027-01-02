{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Sessions that bring their own budget ("System.Agents.SessionBudget"), on
a real server, with a local HTTP server standing for buckette. It keeps what
was taken, once per idempotency key, as buckette does.

Every key given has the bench's canary in it, so 'withBench' fails when one is
in an answer, an event, a log line, a trace, a tool's environment or a file.
-}
module SessionBudgetServerTests (sessionBudgetServerTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (addUTCTime, getCurrentTime)
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (mkStatus, status200, status307, statusCode)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import Prod.Tracer (Tracer (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hPutStrLn, withFile)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.Server (ServerFlags (..), serverFlags)
import System.Agents.Budget.Session (BudgetDefaults (..), setBudgetDefaults)
import System.Agents.Host
import TypedKeyServerTests

sessionBudgetServerTests :: TestTree
sessionBudgetServerTests =
    -- One after the other: the traces of budgets have one place in a process.
    dependentTestGroup
        "a session brings its own budget (--session-budget-url)"
        AllFinish
        [ testCase "two sessions of one agent are charged apart, helpers included" twoSessionsTest
        , testCase "a key refused during a run, then a new one: everything once" newKeyTest
        , testCase "an answer that is lost is not counted twice" lostAnswerTest
        , testCase "after a restart the next request brings the key" restartTest
        , testCase "another address is refused and gets nothing" addressTest
        , testCase "a redirect is not followed" redirectTest
        , testCase "a session without a budget runs, and says it is not counted" uncountedTest
        , testCase "with limits: a refused key pauses the run, a new one resumes it" limitsTest
        , testCase "a hold whose settling did not get through is counted once" settleTest
        , testCase "the next run does not take up a hold whose settling waits" adoptTest
        , testCase "what still waits when the server stops is lost, and said" stopTest
        , testCase "a detached helper reports to its caller's budget" detachedTest
        , testCase "a fork has the bucket and labels, not the key" forkTest
        , testCase "a session created under another one has its budget, or its own" parentTest
        , testCase "the holder of a session token cannot set it" tokenTest
        , testCase "what is refused, and a key in the wrong field is not repeated" refusalsTest
        , testCase "a budget for a session that had none" laterTest
        , testCase "a server without the option is as before" withoutOptionTest
        , testCase "the command line" flagsTest
        ]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

twoSessionsTest :: Assertion
twoSessionsTest = withBuckette $ \b k -> do
    out <- writeDumpTool b
    budgeted b "lead" [helpers ["other"], "toolDirectory" .= (b.bDir </> "tools"), sync]
    plain b "other" []
    allow k [(key1, "b1"), (key2, "b2")]
    serving b k ["lead"] $ \call -> do
        one <- create call "lead" "say call other" (budget "b1" key1 ["project" .= t "red", "card" .= t "c-1"])
        two <- create call "lead" "say tool" (budget "b2" key2 ["project" .= t "blue"])
        settledAll call [one, two]
        taken1 <- takenIn k "b1"
        taken2 <- takenIn k "b2"
        -- The caller's two completions and the helper's one; the other's two.
        (turns taken1, turns taken2) @?= (3, 2)
        map (.tKey) taken1 @?= replicate 3 key1
        map (.tKey) taken2 @?= replicate 2 key2
        [(textField "project" x.tMeta, textField "card" x.tMeta) | x <- taken1] @?= replicate 3 ("red", "c-1")
        map (textField "project" . (.tMeta)) taken2 @?= replicate 2 "blue"
        assertBool (show (map (.tMeta) taken1)) ("other" `elem` map (textField "agent" . (.tMeta)) taken1)
        (_, view) <- call "GET" ("/v1/sessions/" <> one) Nothing
        let shownBudget = field "budget" view
        [field f shownBudget | f <- ["source", "bucket", "url", "key", "counted", "waiting", "lost"]] @?= ["session", "b1", Aeson.String k.kUrl, "held", Aeson.Bool True, Aeson.Number 0, Aeson.Number 0]
        field "labels" shownBudget @?= Aeson.object ["project" .= t "red", "card" .= t "c-1"]
        (_, listed) <- call "GET" ("/v1/sessions?parent=" <> one) Nothing
        forM_ (arrayField "sessions" listed) $ \child -> do
            (_, c) <- call "GET" ("/v1/sessions/" <> textField "session_id" child) Nothing
            textField "bucket" (field "budget" c) @?= "b1"
    dumped <- readFile out
    assertBool "the tool ran" (not (null dumped))

newKeyTest :: Assertion
newKeyTest = withBuckette $ \b k -> do
    budgeted b "lead" [helpers ["other"], sync]
    plain b "other" []
    allow k [(key1, "b1")]
    serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 [])
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 1)
        -- The key ends; the runs go on, and nothing is counted.
        allow k []
        (status, view) <- call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say call other"]))
        (status, textField "status" view) @?= (200, "idle")
        refused <- waitFor call sid (\x -> textField "key" x == "refused")
        [field f refused | f <- ["key_error", "waiting", "lost", "counted"]] @?= ["invalid_api_key", Aeson.Number 3, Aeson.Number 0, Aeson.Bool True]
        turnsIn k "b1" >>= (@?= 1)
        -- A new one, without a run.
        allow k [(key2, "b1")]
        (put, answer) <- call "PUT" ("/v1/sessions/" <> sid <> "/budget") (Just (Aeson.object ["key" .= key2]))
        (put, textField "key" (field "budget" answer)) @?= (200, "held")
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 4)
        -- And one that comes with a message.
        allow k [(key1, "b1")]
        (again, _) <- call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say hi", "budget" .= Aeson.object ["key" .= key1]]))
        again @?= 200
        settledAll call [sid]
        -- The model reads the first message again, and asks the helper again.
        turnsIn k "b1" >>= (@?= 7)
        taken <- takenIn k "b1"
        map (.tKey) taken @?= [key1] <> replicate 3 key2 <> replicate 3 key1

lostAnswerTest :: Assertion
lostAnswerTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1")]
    serving b k ["lead"] $ \call -> do
        writeIORef k.kLoseAnswers 2
        sid <- create call "lead" "say hello" (budget "b1" key1 [])
        settledAll call [sid]
        asked <- length . filter ((== "consume") . last . Text.splitOn "/" . fst) <$> readIORef k.kAsked
        assertBool ("asked again: " <> show asked) (asked > 2)
        turnsIn k "b1" >>= (@?= 1)

restartTest :: Assertion
restartTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1"), (key2, "b1")]
    sid <- serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 ["robot" .= t "r1"])
        sid <$ settledAll call [sid]
    serving b k ["lead"] $ \call -> do
        (_, view) <- call "GET" ("/v1/sessions/" <> sid) Nothing
        [field f (field "budget" view) | f <- ["bucket", "key", "counted"]] @?= ["b1", "missing", Aeson.Bool True]
        let message more = call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object (["prompt" .= t "say hi"] <> more)))
        (without, err) <- message []
        (without, field "error" err) @?= (409, "budget_key_required")
        (other, err') <- message ["budget" .= budget "b2" key2 []]
        (other, field "error" err') @?= (409, "budget_fixed")
        (with, _) <- message ["budget" .= Aeson.object ["key" .= key2]]
        with @?= 200
        settledAll call [sid]
        taken <- takenIn k "b1"
        (turns taken, map (textField "robot" . (.tMeta)) taken) @?= (2, ["r1", "r1"])

addressTest :: Assertion
addressTest = withBuckette $ \b k -> withBuckette' $ \other -> do
    budgeted b "lead" []
    allow k [(key1, "b1")]
    serving b k ["lead"] $ \call -> do
        (status, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= t "lead", "prompt" .= t "say hello", "budget" .= withField "url" (Aeson.String other.kUrl) (budget "b1" key1 [])]))
        (status, field "error" err) @?= (403, "budget_address_refused")
        assertBool (show err) (k.kUrl `Text.isInfixOf` textField "message" err)
        (_, listed) <- call "GET" "/v1/sessions" Nothing
        arrayField "sessions" listed @?= []
        -- The allowed one may be named, in any way of writing it.
        sid <- create call "lead" "say hello" (withField "url" (Aeson.String (k.kUrl <> "/")) (budget "b1" key1 []))
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 1)
        readIORef other.kAsked >>= (@?= []) . map fst
    -- Started for another address: the session does not run, and nothing is sent.
    serving b other ["lead"] $ \call -> do
        (_, listed) <- call "GET" "/v1/sessions" Nothing
        forM_ (arrayField "sessions" listed) $ \s -> do
            (status, err) <- call "POST" ("/v1/sessions/" <> textField "session_id" s <> "/messages") (Just (Aeson.object ["prompt" .= t "say hi"]))
            (status, field "error" err) @?= (403, "budget_address_refused")
            (keyed, err') <- call "POST" ("/v1/sessions/" <> textField "session_id" s <> "/messages") (Just (Aeson.object ["prompt" .= t "say hi", "budget" .= Aeson.object ["key" .= key1]]))
            (keyed, field "error" err') @?= (422, "invalid_budget")
        readIORef other.kAsked >>= (@?= []) . map fst

redirectTest :: Assertion
redirectTest = withBuckette $ \b k -> withBuckette' $ \other -> do
    budgeted b "lead" []
    allow other [(key1, "b1")]
    writeIORef k.kRedirect (Just other.kUrl)
    serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 [])
        _ <- waitFor call sid (\x -> field "waiting" x == Aeson.Number 1)
        threadDelay 300_000
        readIORef other.kAsked >>= (@?= []) . map fst
        asked <- readIORef k.kAsked
        assertBool "the address was asked" (not (null asked))
        writeIORef k.kRedirect Nothing
        allow k [(key1, "b1")]
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 1)

uncountedTest :: Assertion
uncountedTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    limited b "strict"
    plain b "other" []
    allow k [(key1, "b1")]
    serving b k ["lead", "strict", "other"] $ \call -> do
        forM_ ["lead", "strict"] $ \agent -> do
            (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= t agent, "prompt" .= t "say hello"]))
            (status, textField "status" view) @?= (201, "idle")
            field "budget" view @?= Aeson.object ["counted" .= False, "reason" .= t "no_budget"]
        -- Nothing says what to count of an agent without a budget.
        sid <- create call "other" "say hello" (budget "b1" key1 [])
        (_, view) <- call "GET" ("/v1/sessions/" <> sid) Nothing
        [field f (field "budget" view) | f <- ["counted", "reason", "key"]] @?= [Aeson.Bool False, "agent_without_budget", "held"]
        readIORef k.kAsked >>= (@?= []) . map fst

limitsTest :: Assertion
limitsTest = withBuckette $ \b k -> do
    limited b "strict"
    allow k [(key1, "b1")]
    serving b k ["strict"] $ \call -> do
        sid <- create call "strict" "say hello" (budget "b1" key1 ["card" .= t "c-9"])
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 1)
        allow k []
        (_, paused) <- call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say hi"]))
        (textField "status" paused, textField "cause" paused) @?= ("paused", "budget_refused")
        assertBool (show (field "status_detail" paused)) ("budget_key_refused" `Text.isInfixOf` textField "status_detail" paused)
        allow k [(key2, "b1")]
        (_, resumed) <- call "POST" ("/v1/sessions/" <> sid <> "/resume?wait=true") (Just (Aeson.object ["budget" .= Aeson.object ["key" .= key2]]))
        textField "status" resumed @?= "idle"
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 2)
        holds <- readIORef k.kHolds
        map snd (Map.elems holds) @?= ["committed", "committed"]
        taken <- takenIn k "b1"
        map (textField "card" . (.tMeta)) taken @?= ["c-9", "c-9"]

{- | The key ends while the run holds: its use waits, with the hold active or
over by the time there is a new key. And an answer that is lost.
-}
settleTest :: Assertion
settleTest = withBuckette $ \b k -> do
    limited b "strict"
    serving b k ["strict"] $ \call -> forM_ [(1, "active"), (2, "expired")] $ \(n, later) -> do
        allow k [(key1, "b1")]
        writeIORef k.kEndAfterHold True
        sid <- create call "strict" "say hello" (budget "b1" key1 [])
        _ <- waitFor call sid (\x -> textField "key" x == "refused" && field "waiting" x == Aeson.Number 1)
        turnsIn k "b1" >>= (@?= n - 1)
        modifyIORef' k.kHolds (Map.map (\(a, st) -> (a, if st == "active" then later else st)))
        allow k [(key2, "b1")]
        _ <- call "PUT" ("/v1/sessions/" <> sid <> "/budget") (Just (Aeson.object ["key" .= key2]))
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= n)
    serving b k ["strict"] $ \call -> do
        writeIORef k.kLoseAnswers 1
        sid <- create call "strict" "say hello" (budget "b1" key2 [])
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 3)

-- | Found with a real buckette: the late settling ended the hold of the run that had taken it up.
adoptTest :: Assertion
adoptTest = withBuckette $ \b k -> do
    -- The report of the tokens waits before the settling, and takes its time.
    writeAgent b "strict" ["budget" .= Aeson.object ["mode" .= t "reserve", "report" .= Aeson.object ["turns" .= t "turns", "tokens" .= Aeson.object ["total" .= t "tokens"]], "run" .= Aeson.object ["hold" .= Aeson.object ["turns" .= (5 :: Int)]]]]
    writeIORef k.kSlow 300_000
    allow k [(key1, "b1")]
    writeIORef k.kEndAfterHold True
    serving b k ["strict"] $ \call -> do
        sid <- create call "strict" "say hello" (budget "b1" key1 [])
        _ <- waitFor call sid (\x -> textField "key" x == "refused")
        allow k [(key2, "b1")]
        (_, view) <- call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say hi", "budget" .= Aeson.object ["key" .= key2]]))
        textField "status" view @?= "idle"
        settledAll call [sid]
        -- The second hold is its own, and both are settled.
        holds <- readIORef k.kHolds
        map snd (Map.elems holds) @?= ["committed", "committed"]
        taken <- takenIn k "b1"
        length [() | x <- taken, field "end" x.tMeta == "idle"] @?= 2

stopTest :: Assertion
stopTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    sid <- serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 [])
        sid <$ waitFor call sid (\x -> textField "key" x == "refused")
    logged <- lines <$> readFile (b.bDir </> "budget.log")
    let lost = [l | l <- logged, "budget.report_lost" `Text.isInfixOf` Text.pack l]
    (length lost, all ((sid `Text.isInfixOf`) . Text.pack) lost) @?= (1, True)
    turnsIn k "b1" >>= (@?= 0)

detachedTest :: Assertion
detachedTest = withBuckette $ \b k -> do
    budgeted b "lead" [helpersWith ["call-modes" .= [t "detached"]] ["other"], sync]
    plain b "other" []
    allow k [(key1, "b1"), (key2, "b1")]
    sid <- serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say call other" (budget "b1" key1 ["project" .= t "red"])
        _ <- waitTurns k "b1" 3
        sid <$ settledAll call [sid]
    taken <- takenIn k "b1"
    assertBool (show (map (.tMeta) taken)) ("other" `elem` map (textField "agent" . (.tMeta)) taken)
    assertBool "its labels" (all ((== "red") . textField "project" . (.tMeta)) taken)
    before <- turnsIn k "b1"
    -- The helper's own session, later: the same budget, which needs its key.
    serving b k ["lead"] $ \call -> do
        (_, listed) <- call "GET" ("/v1/sessions?parent=" <> sid) Nothing
        forM_ (take 1 (arrayField "sessions" listed)) $ \child -> do
            let path = "/v1/sessions/" <> textField "session_id" child <> "/messages?wait=true"
            (without, err) <- call "POST" path (Just (Aeson.object ["prompt" .= t "say more"]))
            (without, field "error" err) @?= (409, "budget_key_required")
            (with, view) <- call "POST" path (Just (Aeson.object ["prompt" .= t "say more", "budget" .= Aeson.object ["key" .= key2]]))
            (with, textField "status" view) @?= (200, "idle")
            field "counted" (field "budget" view) @?= Aeson.Bool True
            settledAll call [textField "session_id" child]
        assertBool "there is a helper" (not (null (arrayField "sessions" listed)))
    later <- turnsIn k "b1"
    assertBool (show (before, later)) (later > before)
    final <- takenIn k "b1"
    assertBool "its labels" (all ((== "red") . textField "project" . (.tMeta)) final)

forkTest :: Assertion
forkTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1"), (key2, "b2")]
    serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 ["project" .= t "red"])
        let message s more = call "POST" ("/v1/sessions/" <> s <> "/messages?wait=true") (Just (Aeson.object (["prompt" .= t "say hi"] <> more)))
        (made, fork) <- call "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object []))
        made @?= 201
        [field f (field "budget" fork) | f <- ["bucket", "key"]] @?= ["b1", "missing"]
        (without, err) <- message (textField "session_id" fork) []
        (without, field "error" err) @?= (409, "budget_key_required")
        (_, other) <- call "POST" ("/v1/sessions/" <> sid <> "/fork") (Just (Aeson.object ["budget" .= budget "b2" key2 []]))
        (with, _) <- message (textField "session_id" other) []
        with @?= 200
        settledAll call [sid, textField "session_id" other]
        taken <- takenIn k "b2"
        (turns taken, map (field "project" . (.tMeta)) taken) @?= (1, [Aeson.Null])

parentTest :: Assertion
parentTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1"), (key2, "b2")]
    let under sid more = Aeson.object (["agent" .= t "lead", "prompt" .= t "say hello", "parent" .= sid] <> more)
    sid <- serving b k ["lead"] $ \call -> do
        sid <- create call "lead" "say hello" (budget "b1" key1 ["project" .= t "red"])
        (_, same) <- call "POST" "/v1/sessions?wait=true" (Just (under sid []))
        (_, own) <- call "POST" "/v1/sessions?wait=true" (Just (under sid ["budget" .= budget "b2" key2 []]))
        settledAll call [sid, textField "session_id" same, textField "session_id" own]
        taken <- takenIn k "b1"
        map (textField "project" . (.tMeta)) taken @?= ["red", "red"]
        turnsIn k "b2" >>= (@?= 1)
        pure sid
    serving b k ["lead"] $ \call -> do
        (without, err) <- call "POST" "/v1/sessions" (Just (under sid []))
        (without, field "error" err) @?= (409, "budget_key_required")
        (with, view) <- call "POST" "/v1/sessions?wait=true" (Just (under sid ["budget" .= Aeson.object ["key" .= key1]]))
        with @?= 201
        settledAll call [textField "session_id" view]
        turnsIn k "b1" >>= (@?= 3)

tokenTest :: Assertion
tokenTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1")]
    serving b k ["lead"] $ \call -> do
        (_, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= t "lead", "prompt" .= t "say hello", "session_token" .= True, "budget" .= budget "b1" key1 []]))
        let sid = textField "session_id" view
            held = asToken b (textField "session_token" view)
        (message, err) <- held "POST" ("/v1/sessions/" <> sid <> "/messages") (Just (Aeson.object ["prompt" .= t "say hi", "budget" .= Aeson.object ["key" .= key2]]))
        (message, field "error" err) @?= (403, "forbidden_budget")
        (put, _) <- held "PUT" ("/v1/sessions/" <> sid <> "/budget") (Just (Aeson.object ["key" .= key2]))
        put @?= 403
        (ok, _) <- held "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say hi"]))
        ok @?= 200
        settledAll call [sid]
        turnsIn k "b1" >>= (@?= 2)

refusalsTest :: Assertion
refusalsTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    serving b k ["lead"] $ \call -> do
        forM_
            [ budget key1 "x" []
            , withField "url" (Aeson.String key1) (budget "b1" key1 [])
            , withField key1 (Aeson.String key1) (budget "b1" key1 [])
            , budget "b1" (key1 <> " ") []
            , budget "b1" key1 [Key.fromText key1 .= t "x"]
            , budget "b1" key1 ["session" .= key1]
            , budget "b1" key1 ["long" .= Text.replicate 500 "x"]
            , Aeson.object ["bucket" .= t "b1"]
            , Aeson.object ["key" .= key1]
            , Aeson.String key1
            ]
            $ \bad -> do
                (status, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= t "lead", "budget" .= bad]))
                assertEqual (show err) (422, "invalid_budget") (status, field "error" err)
        (_, listed) <- call "GET" "/v1/sessions" Nothing
        arrayField "sessions" listed @?= []
        readIORef k.kAsked >>= (@?= []) . map fst

laterTest :: Assertion
laterTest = withBuckette $ \b k -> do
    budgeted b "lead" []
    allow k [(key1, "b1")]
    serving b k ["lead"] $ \call -> do
        (_, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= t "lead", "prompt" .= t "say hello"]))
        let sid = textField "session_id" view
        (put, answer) <- call "PUT" ("/v1/sessions/" <> sid <> "/budget") (Just (budget "b1" key1 []))
        (put, field "counted" (field "budget" answer)) @?= (200, Aeson.Bool True)
        (ok, _) <- call "POST" ("/v1/sessions/" <> sid <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= t "say hi"]))
        ok @?= 200
        settledAll call [sid]
        -- Only what came after.
        turnsIn k "b1" >>= (@?= 1)

withoutOptionTest :: Assertion
withoutOptionTest = withBuckette $ \b k -> do
    plain b "other" []
    serveFiles b (agentsOf b ["other"]) $ \call -> do
        (_, server) <- call "GET" "/v1/server" Nothing
        assertBool (show server) (Aeson.String "session_budget" `notElem` arrayField "features" server)
        field "session_budget" server @?= Aeson.Null
        (status, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= t "other", "budget" .= budget "b1" key1 []]))
        (status, field "error" err) @?= (422, "budget_not_accepted")
        (_, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= t "other", "prompt" .= t "say hello"]))
        (textField "status" view, field "budget" view) @?= ("idle", Aeson.Null)
    serving b k ["other"] $ \call -> do
        (_, server) <- call "GET" "/v1/server" Nothing
        assertBool (show server) (Aeson.String "session_budget" `elem` arrayField "features" server)
        field "session_budget" server @?= Aeson.object ["url" .= k.kUrl]

flagsTest :: Assertion
flagsTest = do
    let parsed args = (.sfSessionBudgetUrl) <$> getParseResult (execParserPure defaultPrefs (info (serverFlags "x.db") mempty) args)
    parsed [] @?= Just Nothing
    parsed ["--session-budget-url", "HTTPS://Budget.example.com:443/"] @?= Just (Just "https://budget.example.com")
    parsed ["--session-budget-url", "budget.example.com"] @?= Nothing
    parsed ["--session-budget-url", "https://user:pass@budget.example.com"] @?= Nothing

-------------------------------------------------------------------------------
-- The bench
-------------------------------------------------------------------------------

t :: Text -> Text
t = id

key1, key2 :: Text
key1 = keyA <> "-one"
key2 = keyA <> "-two"

budget :: Text -> Text -> [(Key.Key, Aeson.Value)] -> Aeson.Value
budget bucket key labels = Aeson.object ["bucket" .= bucket, "key" .= key, "labels" .= Aeson.object labels]

withField :: Text -> Aeson.Value -> Aeson.Value -> Aeson.Value
withField name v = \case
    Aeson.Object o -> Aeson.Object (KeyMap.insert (Key.fromText name) v o)
    other -> other

withBuckette :: (Bench -> Buckette -> IO ()) -> Assertion
withBuckette k = withBench $ \b -> withBuckette' (k b)

agentsOf :: Bench -> [Text] -> HostConfig -> HostConfig
agentsOf b slugs c = c{hcAgentFiles = [b.bDir </> (Text.unpack s <> ".json") | s <- slugs]}

serving :: Bench -> Buckette -> [Text] -> (Call -> IO a) -> IO a
serving b k slugs act = withFile (b.bDir </> "budget.log") AppendMode $ \h -> do
    let tracer = Tracer $ \x -> hPutStrLn h (show (Aeson.encode x))
    setBudgetDefaults (BudgetDefaults tracer False Nothing (Just 2000) (Just 0))
    serveFiles b (\c -> (agentsOf b slugs c){hcSessionBudgetUrl = Just k.kUrl}) act

asToken :: Bench -> Text -> Call
asToken b token method path body = do
    port <- readIORef b.bPort
    req <- Http.parseRequest ("http://127.0.0.1:" <> show port <> Text.unpack path)
    rsp <- Http.httpLbs req{Http.method = method, Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body, Http.requestHeaders = [("Content-Type", "application/json"), ("Authorization", "Bearer " <> Text.encodeUtf8 token)]} b.bManager
    pure (statusCode (Http.responseStatus rsp), fromMaybe Aeson.Null (Aeson.decode (Http.responseBody rsp)))

create :: Call -> Text -> Text -> Aeson.Value -> IO Text
create call agent prompt asked = do
    (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= agent, "prompt" .= prompt, "budget" .= asked]))
    assertEqual (show view) 201 status
    pure (textField "session_id" view)

-- | Wait until the session's budget is as asked, and answer it.
waitFor :: Call -> Text -> (Aeson.Value -> Bool) -> IO Aeson.Value
waitFor call sid ok = go (200 :: Int)
  where
    go n = do
        (_, view) <- call "GET" ("/v1/sessions/" <> sid) Nothing
        let found = field "budget" view
        if ok found then pure found else if n == 0 then assertFailure ("the budget stays " <> show found) else threadDelay 50_000 >> go (n - 1)

settledAll :: Call -> [Text] -> IO ()
settledAll call sids = forM_ sids $ \sid -> waitFor call sid (\x -> field "waiting" x == Aeson.Number 0)

waitTurns :: Buckette -> Text -> Double -> IO ()
waitTurns k bucket n = go (200 :: Int)
  where
    go left = do
        now <- turnsIn k bucket
        when (now < n) $ if left == 0 then assertFailure ("only " <> show now <> " turns") else threadDelay 50_000 >> go (left - 1)

writeAgent :: Bench -> Text -> [(Key.Key, Aeson.Value)] -> IO ()
writeAgent b slug extra =
    LByteString.writeFile (b.bDir </> (Text.unpack slug <> ".json")) . Aeson.encode $
        Aeson.object
            [ "tag" .= t "OpenAIAgentDescription"
            , "contents"
                .= Aeson.Object
                    ( KeyMap.fromList extra
                        <> KeyMap.fromList
                            [ "slug" .= slug
                            , "apiKeyId" .= t ""
                            , "flavor" .= t "OpenAIv1"
                            , "modelUrl" .= b.bLlm
                            , "modelName" .= t "mock"
                            , "announce" .= t "an agent"
                            , "systemPrompt" .= ["You are " <> slug]
                            , "mcpServers" .= ([] :: [Text])
                            ]
                    )
            ]

plain, budgeted :: Bench -> Text -> [(Key.Key, Aeson.Value)] -> IO ()
plain = writeAgent
budgeted b slug extra = writeAgent b slug (["budget" .= Aeson.object ["report" .= Aeson.object ["turns" .= t "turns"]]] <> extra)

-- | Reserves what a run may use.
limited :: Bench -> Text -> IO ()
limited b slug = writeAgent b slug ["budget" .= Aeson.object ["mode" .= t "reserve", "report" .= Aeson.object ["turns" .= t "turns"], "run" .= Aeson.object ["hold" .= Aeson.object ["turns" .= (5 :: Int)]]]]

helpers :: [Text] -> (Key.Key, Aeson.Value)
helpers = helpersWith []

helpersWith :: [(Key.Key, Aeson.Value)] -> [Text] -> (Key.Key, Aeson.Value)
helpersWith more slugs = "extraAgents" .= [Aeson.object (["slug" .= s, "path" .= (s <> ".json")] <> more) | s <- slugs]

sync :: (Key.Key, Aeson.Value)
sync = "toolCallPolicyConfig" .= Aeson.object ["default" .= Aeson.object ["tag" .= t "runSync"], "rules" .= ([] :: [Aeson.Value])]

-------------------------------------------------------------------------------
-- A stand-in for buckette
-------------------------------------------------------------------------------

data Taken = Taken {tKey :: Text, tAmount :: Double, tMeta :: Aeson.Value}

-- | Its amounts, and the id the client gave it.
type Hold = (Aeson.Value, Aeson.Value)

data Buckette = Buckette
    { kUrl :: Text
    , kKeys :: IORef (Map.Map Text Text)
    -- ^ The bucket of each key that is accepted.
    , kTaken :: IORef [(Text, Taken)]
    , kSeen :: IORef [Text]
    -- ^ Idempotency keys.
    , kHolds :: IORef (Map.Map Text (Hold, Text))
    , kAsked :: IORef [(Text, Text)]
    , kLoseAnswers :: IORef Int
    , kEndAfterHold :: IORef Bool
    -- ^ No key is accepted any more once the next hold is taken.
    , kSlow :: IORef Int
    -- ^ How long each report takes, in microseconds.
    , kRedirect :: IORef (Maybe Text)
    }

allow :: Buckette -> [(Text, Text)] -> IO ()
allow k = writeIORef k.kKeys . Map.fromList

takenIn :: Buckette -> Text -> IO [Taken]
takenIn k bucket = map snd . filter ((== bucket) . fst) <$> readIORef k.kTaken

turns :: [Taken] -> Double
turns = sum . map (.tAmount)

turnsIn :: Buckette -> Text -> IO Double
turnsIn k = fmap turns . takenIn k

withBuckette' :: (Buckette -> IO a) -> IO a
withBuckette' act = do
    k <- Buckette "" <$> newIORef Map.empty <*> newIORef [] <*> newIORef [] <*> newIORef Map.empty <*> newIORef [] <*> newIORef 0 <*> newIORef False <*> newIORef 0 <*> newIORef Nothing
    testWithApplication (pure (buckette k)) $ \port -> act k{kUrl = "http://127.0.0.1:" <> Text.pack (show port)}

buckette :: Buckette -> Wai.Application
buckette k req respond = do
    raw <- Wai.strictRequestBody req
    let key = maybe "" (Text.drop 7 . Text.decodeUtf8) (lookup "Authorization" (Wai.requestHeaders req))
        path = Text.decodeUtf8 (Wai.rawPathInfo req)
        body = fromMaybe Aeson.Null (Aeson.decode raw)
        answer = respond . Wai.responseLBS status200 [("Content-Type", "application/json")] . Aeson.encode
        refuse code why = respond $ Wai.responseLBS (mkStatus code "No") [("Content-Type", "application/json")] (Aeson.encode (Aeson.object ["errCode" .= t why, "errMessage" .= ("not with " <> key)]))
        amount v = sum [realToFrac n | Aeson.Object o <- [v], Aeson.Number n <- toList o] :: Double
        take' bucket v meta = atomicModifyIORef' k.kTaken (\xs -> (xs <> [(bucket, Taken key (amount v) meta)], ()))
    atomicModifyIORef' k.kAsked (\xs -> (xs <> [(path, key)], ()))
    redirect <- readIORef k.kRedirect
    accepted <- Map.lookup key <$> readIORef k.kKeys
    now <- getCurrentTime
    case (redirect, accepted, Text.splitOn "/" (Text.drop 1 path)) of
        (Just to, _, _) -> respond $ Wai.responseLBS status307 [("Location", Text.encodeUtf8 (to <> path))] ""
        (_, Nothing, _) -> refuse 401 "invalid_api_key"
        (_, Just own, "buckets" : bucket : rest)
            | own /= bucket -> refuse 404 "bucket_not_found"
            | otherwise -> case rest of
                ["consume"] -> do
                    readIORef k.kSlow >>= threadDelay
                    new <- atomicModifyIORef' k.kSeen (\xs -> let i = textField "crIdempotencyKey" body in if i `elem` xs then (xs, False) else (i : xs, True))
                    when new $ take' bucket (field "crAmounts" body) (field "crMetadata" body)
                    lose <- atomicModifyIORef' k.kLoseAnswers (\n -> (max 0 (n - 1), n > 0))
                    if lose then refuse 503 "unavailable" else answer (Aeson.object ["tag" .= t "ConsumeSuccess", "coConsumed" .= field "crAmounts" body, "coRemaining" .= Aeson.object []])
                ["reservations"] | Wai.requestMethod req == "POST" -> do
                    let hold = (field "rrvAmounts" body, field "rrvTransactionId" body)
                    rid <- atomicModifyIORef' k.kHolds (\hs -> let i = "r" <> Text.pack (show (Map.size hs)) in (Map.insert i (hold, "active") hs, i))
                    ends <- atomicModifyIORef' k.kEndAfterHold (\e -> (False, e))
                    when ends $ allow k []
                    answer (Aeson.object ["tag" .= t "ReserveSuccess", "rsReservation" .= reservation rid hold "active" (addUTCTime 600 now)])
                -- All the active ones of a bucket: each test has one session with holds.
                ["reservations"] -> do
                    active <- Map.toList . Map.filter ((== "active") . snd) <$> readIORef k.kHolds
                    answer (Aeson.toJSON [reservation rid a st (addUTCTime 600 now) | (rid, (a, st)) <- active])
                ["reservations", rid, "commit"] -> do
                    done <- atomicModifyIORef' k.kHolds (\hs -> case Map.lookup rid hs of Just (a, "active") -> (Map.insert rid (a, "committed") hs, True); _ -> (hs, False))
                    when done $ take' bucket (field "crqAmounts" body) (field "crqMetadata" body)
                    lose <- atomicModifyIORef' k.kLoseAnswers (\n -> (max 0 (n - 1), n > 0))
                    if lose then refuse 503 "unavailable" else if done then answer (Aeson.object []) else refuse 400 "bad_request"
                ["reservations", rid, "release"] -> atomicModifyIORef' k.kHolds (\hs -> (Map.adjust (\(a, _) -> (a, "released")) rid hs, ())) >> answer (Aeson.object [])
                ["reservations", rid, "refresh"] ->
                    Map.lookup rid <$> readIORef k.kHolds >>= \case
                        Just (a, "active") -> answer (reservation rid a "active" (addUTCTime 600 now))
                        _ -> refuse 400 "invalid_operation"
                ["reservations", rid] ->
                    Map.lookup rid <$> readIORef k.kHolds >>= \case
                        Just (a, st) -> answer (reservation rid a st (addUTCTime 600 now))
                        Nothing -> refuse 404 "not_found"
                [] -> answer (Aeson.object ["bucketId" .= bucket, "bucketStatus" .= t "active", "bucketResources" .= Aeson.object ["turns" .= Aeson.object ["raMode" .= t "Locking", "raAvailable" .= (100 :: Int)]]])
                _ -> refuse 404 "not_found"
        _ -> refuse 404 "not_found"
  where
    reservation rid (amounts, txn) st at = Aeson.object ["rvId" .= t rid, "rvAmounts" .= (amounts :: Aeson.Value), "rvTransactionId" .= (txn :: Aeson.Value), "rvExpiresAt" .= at, "rvStatus" .= t st]
