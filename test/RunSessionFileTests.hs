{-# LANGUAGE LambdaCase #-}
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
import System.Agents.CLI.SessionDurable (SessionDurableCommand (..), SessionDurableOptions (..), handleSessionDurable)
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
        , testCase "attached files are kept with their prompt for later questions" mediaKeptTest
        , testCase "attached files are still sent after a tool call" mediaToolTest
        , testCase "after a failed run, the same command does not store its files twice" mediaRetryTest
        , testCase "after a failed run, the same prompt with other files replaces them" mediaReplacedTest
        , testCase "a failed run of an older version gets the files of the same command" mediaOldTest
        , testCase "attached files without a prompt are not stored twice" mediaAloneTest
        , testCase "an image refused in a failed run is left out when a later command attaches none" mediaRefusedTest
        , testCase "a refused PDF is left out the same way" pdfRefusedTest
        , testCase "session resume goes on without a refused image, session step does not" sessionResumeTest
        , testCase "a compaction keeps the files of the run, as before" mediaCompactedTest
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
A last message that ends in @usetool@ is answered with a tool call.
-}
model :: IORef [Aeson.Value] -> IORef Bool -> Wai.Application
model requests fails req respond = do
    body <- Wai.strictRequestBody req
    modifyIORef' requests (<> [maybe Aeson.Null id (Aeson.decode body)])
    n <- length <$> readIORef requests
    failing <- (|| refusesImages body) <$> readIORef fails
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
                                            , "message"
                                                Aeson..= Aeson.object
                                                    ( ["role" Aeson..= ("assistant" :: Text), "content" Aeson..= ("answer-" <> Text.pack (show n))]
                                                        <> ["tool_calls" Aeson..= [call] | wantsTool body, let LlmToolCall call = lookupCall]
                                                    )
                                            ]
                                         ]
                            ]

  where
    refusesImages body = maybe False ((\b -> any (all (`Text.isInfixOf` b)) [["noimages", "<image>"], ["nofiles", "<file>"]]) . Text.unwords . map snd . messagesOf) (Aeson.decode body)
    wantsTool body = case messagesOf <$> Aeson.decode body of
        Just asked@(_ : _) -> "usetool" `Text.isInfixOf` snd (last asked)
        _ -> False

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
        Just (Aeson.Array parts) -> Text.unwords [if KeyMap.member "image_url" p then "<image>" else if KeyMap.member "file" p then "<file>" else text "text" p | Aeson.Object p <- toList parts]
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

png, jpeg :: MediaAttachment
png = MediaAttachment "image/png" "iVBORw0KGgo=" Nothing
jpeg = MediaAttachment "image/jpeg" "/9j/4AAQ" (Just "b.jpg")

-- | The files of each message of the stored session, oldest first, in the query and in the mail it came from.
keptFiles :: Env -> IO [([MediaAttachment], [MediaAttachment])]
keptFiles env = do
    sess <- stored env
    pure
        [ (maybe [] (.queryMedia) query, concat [q.queryMedia | e <- mail, UserMessage q <- [e.envBody]])
        | (query, mail) <- reverse (concatMap message sess.turns)
        , query /= Nothing
        ]
  where
    message = \case
        UserTurn c _ -> [(c.userQuery, c.userMail)]
        PartialUserTurn p _ -> [(p.pUserQuery, p.pUserMail)]
        LlmTurn _ _ -> []

mediaTest :: Assertion
mediaTest = withEnv $ \env -> do
    _ <- runFile env [] "first"
    _ <- runFile env [png] "look"
    asked <- lastAsked env
    drop 2 asked @?= [("user", "look <image>")]

mediaKeptTest :: Assertion
mediaKeptTest = withEnv $ \env -> do
    _ <- runFile env [png, jpeg] "look"
    keptFiles env >>= (@?= [([png, jpeg], [png, jpeg])])
    _ <- runFile env [] "its colour?"
    asked <- lastAsked env
    asked @?= [("user", "look <image> <image>"), ("assistant", "answer-1"), ("user", "its colour?")]
    -- attached to a later question, a file goes with that one
    _ <- runFile env [png] "and this?"
    again <- lastAsked env
    drop 2 again @?= [("user", "its colour?"), ("assistant", "answer-2"), ("user", "and this? <image>")]

mediaToolTest :: Assertion
mediaToolTest = withEnv $ \env -> do
    _ <- runFile env [png] "usetool"
    asks env 2
    asked <- lastAsked env
    map fst asked @?= ["user", "assistant", "tool"]
    take 1 asked @?= [("user", "usetool <image>")]

mediaRetryTest :: Assertion
mediaRetryTest = withEnv $ \env -> do
    failing env (runFile env [png, jpeg] "look")
    failing env (runFile env [png, jpeg] "look")
    keptFiles env >>= (@?= [([png, jpeg], [png, jpeg])])
    -- without a prompt the open message is asked as it is, then without the files
    failing env (runFile env [] "")
    open <- map (drop 1 . messagesOf) . drop 2 <$> readIORef env.envRequests
    map (Text.count "<image>" . snd) (concat open) @?= [2, 0]
    _ <- runFile env [png, jpeg] "look"
    asked <- lastAsked env
    asked @?= [("user", "look <image> <image>")]
    keptFiles env >>= (@?= [([png, jpeg], [png, jpeg])])

-- | A file the provider refuses must not stay in the conversation for good.
mediaReplacedTest :: Assertion
mediaReplacedTest = withEnv $ \env -> do
    failing env (runFile env [png] "first")
    failing env (runFile env [jpeg] "second")
    failing env (runFile env [] "second")
    keptFiles env >>= (@?= [([png], [png])])
    _ <- runFile env [jpeg, jpeg] "second"
    keptFiles env >>= (@?= [([png, jpeg, jpeg], [png, jpeg, jpeg])])
    sess <- stored env
    sum [Text.count "second" q.queryText | UserTurn c _ <- sess.turns, Just q <- [c.userQuery]] @?= 1

mediaOldTest :: Assertion
mediaOldTest = withEnv $ \env -> do
    -- what the older version stored of a run with -m: the text alone
    failing env (runFile env [] "look")
    _ <- runFile env [png] "look"
    asked <- lastAsked env
    asked @?= [("user", "look <image>")]
    keptFiles env >>= (@?= [([png], [png])])

mediaAloneTest :: Assertion
mediaAloneTest = withEnv $ \env -> do
    failing env (runFile env [png] "")
    failing env (runFile env [png] "")
    keptFiles env >>= (@?= [([png], [png])])

mediaRefusedTest :: Assertion
mediaRefusedTest = withEnv $ \env -> do
    let refused = either (\(e :: SomeException) -> Text.pack (show e)) id <$> try (runFile env [png] "noimages")
    -- each time it is attached, the person sees the refusal
    first <- refused
    again <- refused
    map ("HTTP error: 400" `Text.isInfixOf`) [first, again] @?= [True, True]
    asks env 2
    _ <- runFile env [] "noimages never mind"
    asks env 4
    asked <- lastAsked env
    map (Text.count "<image>" . snd) asked @?= [0]
    keptFiles env >>= (@?= [([png], [png])])
    sess <- stored env
    [left.iloImages | LlmTurn c _ <- sess.turns, Just left <- [imagesLeftOut c.llmResponse]] @?= [["image/png, 8 bytes"]]

pdfRefusedTest :: Assertion
pdfRefusedTest = withEnv $ \env -> do
    let report = MediaAttachment "application/pdf" "JVBERi0xLjQ=" (Just "report.pdf")
    first <- try (runFile env [report] "nofiles")
    either (\(e :: SomeException) -> assertBool (show e) ("HTTP error: 400" `Text.isInfixOf` Text.pack (show e))) (const (assertFailure "the PDF should have been refused")) first
    asks env 1
    _ <- runFile env [] "nofiles never mind"
    asks env 3
    map (Text.count "<file>" . snd) <$> lastAsked env >>= (@?= [0])
    keptFiles env >>= (@?= [([report], [report])])
    sess <- stored env
    [left.iloFiles | LlmTurn c _ <- sess.turns, Just left <- [imagesLeftOut c.llmResponse]] @?= [["report.pdf, application/pdf, 8 bytes"]]

sessionResumeTest :: Assertion
sessionResumeTest = withEnv $ \env -> do
    let store = mkSessionStore (env.envDir <> "/") [env.envDir <> "/"]
        keys = env.envDir </> "keys.json"
        agentFile = env.envDir </> "agent.json"
        durable command = handleSessionDurable store keys [agentFile] mempty (SessionDurableOptions command)
    writeFile keys "{\"keys\": []}"
    LByteString.writeFile agentFile . Aeson.encode $
        Aeson.object
            [ "tag" Aeson..= ("OpenAIAgentDescription" :: Text)
            , "contents"
                Aeson..= Aeson.object
                    [ "slug" Aeson..= ("resumed" :: Text)
                    , "apiKeyId" Aeson..= ("" :: Text)
                    , "flavor" Aeson..= ("OpenAIv1" :: Text)
                    , "modelUrl" Aeson..= env.envNode.osNodeConfig.modelUrl
                    , "modelName" Aeson..= ("m" :: Text)
                    , "announce" Aeson..= ("a test agent" :: Text)
                    , "systemPrompt" Aeson..= ["a test" :: Text]
                    ]
            ]
    sid <- newSessionId
    let key = sessionIdToConversationId sid
    storeSession store key =<< newSessionFromPrompt sid (SystemPrompt "a test") [] (UserQuery "noimages" [png])
    step <- try (durable (SessionStep sid))
    either (\(_ :: SomeException) -> pure ()) (const (assertFailure "the step should have failed")) step
    asks env 1
    durable (SessionResume sid)
    asks env 3
    sess <- readSession store key >>= maybe (assertFailure "no session") pure
    [q.queryMedia | UserTurn c _ <- sess.turns, Just q <- [c.userQuery]] @?= [[png]]
    [length left.iloImages | LlmTurn c _ <- sess.turns, Just left <- [imagesLeftOut c.llmResponse]] @?= [1]

mediaCompactedTest :: Assertion
mediaCompactedTest = withEnv $ \env0 -> do
    node <- testNode ("{\"modelUrl\": \"" <> Text.unpack env0.envNode.osNodeConfig.modelUrl <> "\", \"apiKeyId\": \"\", \"compaction\": {\"trigger\": {\"contextBytes\": 1}}}")
    let env = env0{envNode = node}
    _ <- runFile env [] "first"
    _ <- runFile env [png] "look"
    asks env 3
    requests <- map (drop 1 . messagesOf) <$> readIORef env.envRequests
    let images = Text.count "<image>" . Text.concat . map snd
    map length requests @?= [1, 1, 1]
    map images requests @?= [0, 1, 1]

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
    deferred tcid = TrackedToolCall tcid lookupCall Deferred Nothing Nothing (AppliedPolicy (Defer (Reason "external")) Nothing) Nothing False Nothing Nothing Nothing Nothing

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
    failing env (sandboxed "second")
    txt <- sandboxed "second"
    txt @?= "answer-4"
    asked <- lastUser
    length asked @?= 3
    let newest = last asked
    assertBool (Text.unpack newest) ("[sandbox restored" `Text.isInfixOf` newest)
    Text.count "second" newest @?= 1

alreadyAskedTest :: Assertion
alreadyAskedTest = do
    sess0 <- Session [] <$> newSessionId <*> pure Nothing <*> newTurnId <*> pure (Just 1) <*> pure Nothing <*> pure 0 <*> pure Nothing
    let user q = UserTurn (UserTurnContent (SystemPrompt "s") [] (Just (UserQuery q [])) [] []) Nothing
        pictured q = UserTurn (UserTurnContent (SystemPrompt "s") [] (Just (UserQuery q [MediaAttachment "image/png" "" Nothing])) [] []) Nothing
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
    image "q" [results, llm [lookupCall], pictured "q"] @? "the message has the image already"
    is "q" [results, llm [lookupCall], pictured "q"] @? "the model has seen the image"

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
