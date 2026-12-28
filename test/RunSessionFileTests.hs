{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | @agents-exe run --session-file@ on a session that exists: a new prompt
reaches the model whatever state the last run left the session in, and the
file is never lost. The runs go through 'runOneShotWithConfig', against an
OpenAI-compatible endpoint that records its requests.
-}
module RunSessionFileTests (tests) where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Network.HTTP.Types (status200, status400)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Prod.Tracer (silent)
import System.Directory (createFileLink, getPermissions, listDirectory, pathIsSymbolicLink, setOwnerExecutable, setOwnerWritable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.Base as Base
import System.Agents.Media.Types (MediaAttachment (..))
import System.Agents.OneShot
import System.Agents.Session.Base
import System.Agents.Session.NewPrompt
import System.Agents.SessionSandbox.Backend (SandboxHostId (..), singleHost)
import System.Agents.SessionSandbox.Fake
import System.Agents.SessionSandbox.Manager (SandboxConfig (..), defaultSandboxConfig, newSandboxManager)
import System.Agents.SessionSandbox.RunFile (loadSandboxSection, readSandboxSection)
import System.Agents.SessionSandbox.Store (mkMemorySandboxStore)
import System.Agents.SessionStore

tests :: TestTree
tests =
    testGroup
        "Run on an existing session file"
        [ testCase "a new prompt on a finished session is asked, answered and stored" finishedTest
        , testCase "the same prompt twice is asked twice" samePromptTest
        , testCase "no prompt on a finished session: an error, the file as it was" noPromptTest
        , testCase "attached files go with the new prompt" mediaTest
        , testCase "after a failed run, the same prompt is not added twice" retryTest
        , testCase "after a failed run, another prompt is added to the open turn" otherPromptTest
        , testCase "after a failed run, no prompt asks the open turn again" resumeTest
        , testCase "tool calls without a result run, and the prompt goes with them" toolCallsTest
        , testCase "a turn that waits for deferred calls keeps the prompt" deferredTest
        , testCase "a file without the newer fields goes on" oldFileTest
        , testCase "a restored sandbox: the line about it goes with the new prompt" sandboxTest
        , testCase "what was already asked" alreadyAskedTest
        , testCase "a file that holds no session is not a new session" loadTest
        , testCase "a session file is replaced in one go" replaceTest
        ]

-------------------------------------------------------------------------------
-- Runs
-------------------------------------------------------------------------------

data Env = Env
    { envDir :: FilePath
    , envNode :: OSAgentNode
    , envRequests :: IORef [Aeson.Value]
    , envFails :: IORef Bool
    }

withEnv :: (Env -> Assertion) -> Assertion
withEnv check = withSystemTempDirectory "agents-run-file" $ \dir -> do
    requests <- newIORef []
    fails <- newIORef False
    testWithApplication (pure (model requests fails)) $ \port -> do
        node <- testNode ("{\"modelUrl\": \"http://127.0.0.1:" <> show port <> "/v1\", \"apiKeyId\": \"\"}")
        check (Env dir node requests fails)

{- | The model: @answer-N@ to the N-th request, or an error when told to fail.
-}
model :: IORef [Aeson.Value] -> IORef Bool -> Wai.Application
model requests fails req respond = do
    body <- Wai.strictRequestBody req
    modifyIORef' requests (<> [maybe Aeson.Null id (Aeson.decode body)])
    n <- length <$> readIORef requests
    failing <- readIORef fails
    respond $
        if failing
            then Wai.responseLBS status400 [("Content-Type", "application/json")] "{\"error\": {\"message\": \"refused\"}}"
            else
                Wai.responseLBS status200 [("Content-Type", "application/json")] $
                    Aeson.encode $
                        Aeson.object
                            [ "choices"
                                Aeson..= [ Aeson.object
                                            [ "index" Aeson..= (0 :: Int)
                                            , "finish_reason" Aeson..= ("stop" :: Text)
                                            , "message" Aeson..= Aeson.object ["role" Aeson..= ("assistant" :: Text), "content" Aeson..= ("answer-" <> Text.pack (show n))]
                                            ]
                                         ]
                            ]

-- | Read a file and close it: the tests write it again.
readStrict :: FilePath -> IO LByteString.ByteString
readStrict path = LByteString.fromStrict <$> ByteString.readFile path

file :: Env -> FilePath
file env = env.envDir </> "s.json"

-- | One @run --session-file@, reading the file as the command does.
runFile :: Env -> [MediaAttachment] -> Text -> IO Text
runFile env media = runFileWith env (\config -> config{mediaAttachments = media})

runFileWith :: Env -> (OneShotConfig -> OneShotConfig) -> Text -> IO Text
runFileWith env change prompt = do
    let store = mkSessionStore (env.envDir <> "/") [env.envDir <> "/"]
    loaded <- either (assertFailure . Text.unpack) pure =<< loadSessionFile (file env)
    convId <- Base.newConversationId
    OneShotResult txt _ <-
        runOneShotWithConfig store (change (fileStoringConfig store loaded (Just (file env)))) convId silent (ApiKeysFile []) env.envNode prompt
    pure txt

failing :: Env -> IO a -> Assertion
failing env act = do
    writeIORef env.envFails True
    r <- try act
    writeIORef env.envFails False
    case r of
        Left (_ :: SomeException) -> pure ()
        Right _ -> assertFailure "the run should have failed"

stored :: Env -> IO Session
stored env = loadSessionFile (file env) >>= either (assertFailure . Text.unpack) (maybe (assertFailure "no session") pure)

-- | Each message of a request, as its role and the last line of its text.
messagesOf :: Aeson.Value -> [(Text, Text)]
messagesOf request = [(text "role" m, lastLine (content m)) | Aeson.Object m <- array "messages" request]
  where
    array k v = case v of
        Aeson.Object o | Just (Aeson.Array xs) <- KeyMap.lookup k o -> toList xs
        _ -> []
    text k o = case KeyMap.lookup k o of
        Just (Aeson.String t) -> t
        _ -> ""
    content m = case KeyMap.lookup "content" m of
        Just (Aeson.String t) -> t
        Just (Aeson.Array parts) -> Text.unwords [if KeyMap.member "image_url" p then "<image>" else text "text" p | Aeson.Object p <- toList parts]
        _ -> ""
    lastLine t = case reverse (Text.lines (Text.strip t)) of
        (l : _) -> l
        [] -> ""

-- | The conversation of the last request, without its system message.
lastAsked :: Env -> IO [(Text, Text)]
lastAsked env = readIORef env.envRequests >>= \rs -> case reverse rs of
    (r : _) -> pure (drop 1 (messagesOf r))
    [] -> assertFailure "the model was not asked"

asks :: Env -> Int -> Assertion
asks env n = readIORef env.envRequests >>= \rs -> length rs @?= n

finishedTest :: Assertion
finishedTest = withEnv $ \env -> do
    one <- runFile env [] "first"
    two <- runFile env [] "second"
    three <- runFile env [] "third"
    [one, two, three] @?= ["answer-1", "answer-2", "answer-3"]
    asked <- lastAsked env
    asked @?= [("user", "first"), ("assistant", "answer-1"), ("user", "second"), ("assistant", "answer-2"), ("user", "third")]
    sess <- stored env
    length sess.turns @?= 6

samePromptTest :: Assertion
samePromptTest = withEnv $ \env -> do
    _ <- runFile env [] "again"
    two <- runFile env [] "again"
    two @?= "answer-2"
    asked <- lastAsked env
    asked @?= [("user", "again"), ("assistant", "answer-1"), ("user", "again")]

noPromptTest :: Assertion
noPromptTest = withEnv $ \env -> do
    _ <- runFile env [] "first"
    before <- readStrict (file env)
    r <- try (runFile env [] " \n")
    either (@?= NothingToSend) (\txt -> assertFailure ("answered " <> show txt)) r
    after <- readStrict (file env)
    after @?= before
    asks env 1

mediaTest :: Assertion
mediaTest = withEnv $ \env -> do
    _ <- runFile env [] "first"
    _ <- runFile env [MediaAttachment "image/png" "iVBORw0KGgo=" Nothing] "look"
    asked <- lastAsked env
    drop 2 asked @?= [("user", "look <image>")]

retryTest :: Assertion
retryTest = withEnv $ \env -> do
    _ <- runFile env [] "first"
    failing env (runFile env [] "second")
    failing env (runFile env [] "second")
    kept <- stored env
    length kept.turns @?= 3
    _ <- runFile env [] "second"
    asked <- lastAsked env
    asked @?= [("user", "first"), ("assistant", "answer-1"), ("user", "second")]
    sess <- stored env
    texts sess @?= 1
  where
    texts :: Session -> Int
    texts sess = sum [Text.count "second" q.queryText | UserTurn c _ <- sess.turns, Just q <- [c.userQuery]]

otherPromptTest :: Assertion
otherPromptTest = withEnv $ \env -> do
    failing env (runFile env [] "first")
    txt <- runFile env [] "instead"
    txt @?= "answer-2"
    asked <- lastAsked env
    asked @?= [("user", "instead")]
    sess <- stored env
    case [q.queryText | UserTurn c _ <- sess.turns, Just q <- [c.userQuery]] of
        [both] -> assertBool (Text.unpack both) ("first" `Text.isInfixOf` both && "instead" `Text.isInfixOf` both)
        other -> assertFailure (show other)

resumeTest :: Assertion
resumeTest = withEnv $ \env -> do
    failing env (runFile env [] "first")
    txt <- runFile env [] ""
    txt @?= "answer-2"
    asked <- lastAsked env
    asked @?= [("user", "first")]

-- | Put a turn on top of the stored session, as a run that stopped there left it.
stopAt :: Env -> Turn -> Assertion
stopAt env turn = do
    sess <- stored env
    storeSessionToFile sess{turns = turn : sess.turns} (file env)

lookupCall :: LlmToolCall
lookupCall =
    LlmToolCall $
        Aeson.object
            [ "id" Aeson..= ("call_1" :: Text)
            , "type" Aeson..= ("function" :: Text)
            , "function" Aeson..= Aeson.object ["name" Aeson..= ("lookup" :: Text), "arguments" Aeson..= ("{}" :: Text)]
            ]

toolCallsTest :: Assertion
toolCallsTest = withEnv $ \env -> do
    failing env (runFile env [] "first")
    stopAt env (LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Aeson.Null Nothing) [lookupCall]) Nothing)
    _ <- runFile env [] "new"
    asked <- lastAsked env
    map fst asked @?= ["user", "tool", "user"]
    last asked @?= ("user", "new")

deferredTest :: Assertion
deferredTest = withEnv $ \env -> do
    failing env (runFile env [] "first")
    tcid <- newToolCallId
    stopAt env $
        PartialUserTurn
            (PartialUserTurnContent (SystemPrompt "s") [] Nothing [deferred tcid] [] False)
            Nothing
    report <- runFile env [] "meanwhile"
    assertBool (Text.unpack report) ("\"paused\"" `Text.isInfixOf` report)
    asks env 1
    -- once, however often the command is given
    _ <- runFile env [] "meanwhile"
    sess <- stored env
    case sess.turns of
        (PartialUserTurn p _ : _) -> fmap (Text.count "meanwhile" . (.queryText)) p.pUserQuery @?= Just 1
        _ -> assertFailure "the turn is no longer open"
    -- `session complete` puts the result into the copy in the store
    let store = mkSessionStore (env.envDir <> "/") [env.envDir <> "/"]
        done (PartialUserTurn p u : rest) = UserTurn (UserTurnContent p.pUserPrompt p.pUserTools p.pUserQuery [(lookupCall, TextResponse "result")] p.pUserMail) u : rest
        done ts = ts
    storeSession store (sessionIdToConversationId sess.sessionId) sess{turns = done sess.turns}
    txt <- runFile env [] ""
    txt @?= "answer-2"
    asked <- lastAsked env
    asked @?= [("user", "first"), ("tool", "result"), ("user", "meanwhile")]
  where
    deferred tcid = TrackedToolCall tcid lookupCall Deferred Nothing Nothing (AppliedPolicy (Defer (Reason "external")) Nothing) Nothing False Nothing Nothing Nothing

oldFileTest :: Assertion
oldFileTest = withEnv $ \env -> do
    _ <- runFile env [] "first"
    Just (Aeson.Object o) <- Aeson.decode <$> readStrict (file env)
    let old = foldr KeyMap.delete o ["mailCursor", "continuedFrom", "sessionVersion", "forkedFromSessionId"]
    LByteString.writeFile (file env) (Aeson.encode old)
    _ <- runFile env [] "second"
    asked <- lastAsked env
    map snd asked @?= ["first", "answer-1", "second"]

sandboxTest :: Assertion
sandboxTest = withEnv $ \env0 -> do
    node <- testNode ("{\"modelUrl\": \"" <> Text.unpack env0.envNode.osNodeConfig.modelUrl <> "\", \"apiKeyId\": \"\", \"sessionSandbox\": {\"image\": \"img\"}}")
    fs <- fakeSandbox (SandboxHostId "here") "agents-exe-run"
    let env = env0{envNode = node}
        sandboxed prompt = do
            records <- mkMemorySandboxStore
            readSandboxSection (file env) >>= either assertFailure (mapM_ (loadSandboxSection records))
            mgr <- newSandboxManager defaultSandboxConfig{scStoreId = "agents-exe-run"} (singleHost fs.fsBackend) records
            runFileWith env (\config -> config{runSandbox = Just mgr}) prompt
        lastUser = do
            Just (Aeson.Object request) <- (\rs -> if null rs then Nothing else Just (last rs)) <$> readIORef env.envRequests
            Just (Aeson.Array ms) <- pure (KeyMap.lookup "messages" request)
            pure [t | Aeson.Object m <- drop 1 (toList ms), Just (Aeson.String t) <- [KeyMap.lookup "content" m]]
    _ <- sandboxed "first"
    failing env (sandboxed "second")
    txt <- sandboxed "second"
    txt @?= "answer-3"
    asked <- lastUser
    length asked @?= 3
    let newest = last asked
    assertBool (Text.unpack newest) ("[sandbox restored" `Text.isInfixOf` newest)
    Text.count "second" newest @?= 1

alreadyAskedTest :: Assertion
alreadyAskedTest = do
    sess0 <- Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
    let user q = UserTurn (UserTurnContent (SystemPrompt "s") [] (Just (UserQuery q [])) [] []) Nothing
        results = UserTurn (UserTurnContent (SystemPrompt "s") [] Nothing [(lookupCall, TextResponse "r")] []) Nothing
        llm cs = LlmTurn (LlmTurnContent (LlmResponse (Just "a") Nothing Aeson.Null Nothing) cs) Nothing
        is q ts = alreadyAsked (UserQuery q []) sess0{turns = ts}
        image q ts = alreadyAsked (UserQuery q [MediaAttachment "image/png" "" Nothing]) sess0{turns = ts}
    is "q\n" [user "q"] @? "an open prompt"
    is "q" [results, llm [lookupCall], user "q"] @? "an open prompt, tools ran"
    not (is "q" [llm [], user "q"]) @? "an answered prompt"
    not (is "q" [user "r", llm [lookupCall], user "q"]) @? "not the newest message"
    not (is "" [user ""]) @? "no prompt"
    image "q" [user "q"] @? "the image goes with the open message"
    not (image "q" [results, llm [lookupCall], user "q"]) @? "no message the image could go with"

loadTest :: Assertion
loadTest = withEnv $ \env -> do
    let load = loadSessionFile (file env)
        nothing label = load >>= \r -> either (const False) (maybe True (const False)) r @? label
        refused label = load >>= \r -> either (const True) (const False) r @? label
    nothing "a missing file"
    writeFile (file env) "\n"
    nothing "an empty file"
    writeFile (file env) "my notes\n"
    refused "another file"
    writeFile (file env) ""
    _ <- runFile env [] "first"
    whole <- readStrict (file env)
    LByteString.writeFile (file env) (LByteString.take 200 whole)
    refused "half a session"

replaceTest :: Assertion
replaceTest = withSystemTempDirectory "agents-replace" $ \dir -> do
    let target = dir </> "target"
        link = dir </> "link"
    writeFile target "old"
    getPermissions target >>= setPermissions target . setOwnerExecutable True
    before <- getPermissions target
    createFileLink target link
    replaceFile link "new"
    readStrict target >>= (@?= "new")
    pathIsSymbolicLink link >>= (@? "the link stays")
    getPermissions target >>= (@?= before)
    -- A file made read-only is not one to replace.
    setPermissions target (setOwnerWritable False before)
    refused <- try (replaceFile target "newer")
    either (\(_ :: SomeException) -> pure ()) (const (assertFailure "written")) refused
    readStrict target >>= (@?= "new")
    names <- listDirectory dir
    length names @?= 2
