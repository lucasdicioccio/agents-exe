{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What @list-sessions@, @search-sessions@, @read-session@ and
@get-session-stats@ give access to: the sessions around the one whose call it
is, as far as the scope goes, and only those of its owner.
-}
module SessionIntrospectionTests (tests) where

import Control.Concurrent.STM (atomically, writeTVar)
import Control.Monad (forM_, zipWithM_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types ((.=))
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import Database.SQLite.Simple (open)
import Prod.Tracer (silent)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import AgentFactoryTests (testNode)
import RunnerTests (expectRight, message, responseTexts, testHost)
import System.Agents.AgentFactory
import System.Agents.AgentTree (LoadedApiKeys (..), OSAgentNode (..))
import qualified System.Agents.AgentTree.OneShotTool as OneShotTool
import System.Agents.AgentTree.ToolLoader (buildSessionIntrospectionConfig)
import System.Agents.Base (AgentId (..), ConversationId (..), SessionIntrospectionScope (..), SystemToolCapability (..), SystemToolboxDescription (..))
import qualified System.Agents.Base as Base
import System.Agents.Combinators.StoreSessionProgress (SessionSink (..))
import System.Agents.Host
import System.Agents.Host.Runner
import System.Agents.OneShot (SpawnEnv (..), newSpawnEnv, oneShotSpawnSession)
import System.Agents.Session.Base hiding (Agent (..), SessionProgress (..))
import System.Agents.Session.Loop (run)
import System.Agents.SessionStore hiding (listSessions)
import System.Agents.ToolRegistration (ToolRegistration (..), registerSystemTool)
import qualified System.Agents.Tools.Base as ToolBase
import System.Agents.Tools.Base (CallResult (..))
import System.Agents.Tools.Context (ToolExecutionContext (..), ToolPortal, ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.SystemToolbox as System

tests :: TestTree
tests =
    testGroup
        "Session introspection"
        [ testGroup
            "scopes"
            [ testCase (store <> ", " <> links <> ": " <> Text.unpack (System.showScope scope)) $ withStore $ \s -> do
                familyOf s link
                forM_ [2, 3, 4] $ \asking -> do
                    let expected = visible scope asking
                    listed <- listedIds =<< call s.stCatalog scope (from asking) "list-sessions" []
                    listed @?= expected
                    found <- idsIn "results" =<< call s.stCatalog scope (from asking) "search-sessions" ["query" .= ("common" :: Text)]
                    found @?= filter (/= asking) expected
                    counted <- call s.stCatalog scope (from asking) "get-session-stats" [] >>= fieldOf "totalSessions"
                    counted @?= Aeson.toJSON (length expected)
                    forM_ everyone $ \target -> do
                        r <- call s.stCatalog scope (from asking) "read-session" ["session_id" .= idText target]
                        case r of
                            SystemToolResult{} | target `elem` expected -> pure ()
                            SystemToolError{} | target `notElem` expected -> pure ()
                            other -> assertFailure (show asking <> " reads " <> show target <> ": " <> show other)
            | (store, withStore) <- stores
            , (links, link) <- [("forks", Fork), ("helpers", Helper)]
            , scope <- [ScopeParentsOnly, ScopeChildrenOnly, ScopeSubtree, ScopeAll]
            ]
        , testCase "a helper's fork: below the helper and below the session that called it" $ forStores $ \s -> do
            s.stPut 1 []
            s.stPut 2 [(Helper, 1)]
            s.stPut 3 [(Fork, 2), (Helper, 1)]
            rows <- rowsIn =<< call s.stCatalog ScopeSubtree (from 3) "list-sessions" []
            sort [(field "sessionId" r, flag "isCurrent" r, flag "isParent" r, flag "isChild" r) | r <- rows]
                @?= [(idText 1, False, True, False), (idText 2, False, True, False), (idText 3, True, False, False)]
        , testCase "scope all says which ones are related" $ forStores $ \s -> do
            familyOf s Fork
            rows <- rowsIn =<< call s.stCatalog ScopeAll (from 3) "list-sessions" []
            sort [field "sessionId" r | r <- rows, flag "isParent" r] @?= map idText [1, 2]
            sort [field "sessionId" r | r <- rows, flag "isChild" r] @?= map idText [4, 5]
            [field "sessionId" r | r <- rows, flag "isCurrent" r] @?= [idText 3]
        , testCase "a fork that is not stored yet has its parents from the call's context" $ forStores $ \s -> do
            s.stPut 1 []
            sess <- sessionOf 7 [(Fork, 1)]
            listed <- listedIds =<< call s.stCatalog ScopeParentsOnly (contextOf 7){ctxSessionSoFar = Just sess} "list-sessions" []
            listed @?= [1]
        , testCase "a session file that a later run went on with: its helper still comes from it" filesRenamedTest
        , testCase "cycles end, and so do long and wide families" sizesTest
        , testCase "a call from no session is an error that says so, and scope all goes on" $ forStores $ \s -> do
            familyOf s Fork
            forM_ [ScopeParentsOnly, ScopeChildrenOnly, ScopeSubtree] $ \scope ->
                forM_ [("list-sessions", []), ("search-sessions", ["query" .= ("common" :: Text)]), ("read-session", ["session_id" .= idText 1]), ("get-session-stats", [])] $ \(name, args) -> do
                    why <- errorOf =<< call s.stCatalog scope (contextOf 99) name args
                    assertBool (Text.unpack why) ("not made from a session" `Text.isInfixOf` why)
            listed <- listedIds =<< call s.stCatalog ScopeAll (contextOf 99) "list-sessions" []
            listed @?= everyone
        , testCase "a store that fails is an error, not an empty list" $ do
            let broken = emptyCatalog{catList = fail "disk gone", catFamily = \_ -> fail "disk gone"}
            forM_ [ScopeAll, ScopeSubtree] $ \scope ->
                forM_ ["list-sessions", "get-session-stats"] $ \name -> do
                    why <- errorOf =<< call broken scope (contextOf 1) name []
                    assertBool (Text.unpack why) ("disk gone" `Text.isInfixOf` why)
        , testGroup
            "read-session"
            [ testCase "turns keep their number in the session, and the last one is the next offset" turnNumbersTest
            , testCase "a wrong id is an error of the tool that says what can be read" wrongIdTest
            , testCase "the tools' answers come when asked for, unless the agent file says no" toolOutputsTest
            ]
        , testCase "live sessions: one that is not stored yet is listed, a stored one has its live status, the limit holds" liveTest
        , testGroup
            "two owners"
            [ testCase "a link into another owner's session leads nowhere, either way" foreignLinksTest
            , testCase "scope all reaches every owner, without the tools' answers of another one" allOwnersTest
            , testCase "on a server: one agent, a fork and a helper for each of two owners" serverOwnersTest
            ]
        , testCase "run: a helper, called or detached, knows the session it comes from" runHelpersTest
        ]

-------------------------------------------------------------------------------
-- Scopes
-------------------------------------------------------------------------------

data Link = Fork | Helper
    deriving (Eq)

data Store = Store
    { stCatalog :: SessionCatalog
    , stPut :: Int -> [(Link, Int)] -> IO ()
    }

{- | 1 to 5 each come from the one before; 6 comes from 2 as well, 9 from
nothing.
-}
familyOf :: Store -> Link -> IO ()
familyOf s link = do
    s.stPut 1 []
    zipWithM_ (\child parent -> s.stPut child [(link, parent)]) [2, 3, 4, 5, 6] [1, 2, 3, 4, 2]
    s.stPut 9 []

everyone :: [Int]
everyone = [1, 2, 3, 4, 5, 6, 9]

visible :: SessionIntrospectionScope -> Int -> [Int]
visible scope asking = case scope of
    ScopeParentsOnly -> above
    ScopeChildrenOnly -> below
    ScopeSubtree -> sort (asking : above <> below)
    ScopeAll -> everyone
  where
    above = [1 .. asking - 1]
    below = [asking + 1 .. 5] <> [6 | asking <= 2]

stores :: [(String, (Store -> Assertion) -> Assertion)]
stores =
    [ ("files", \k -> withSystemTempDirectory "introspection" (k . fileStore))
    , ("SQLite", \k -> sqliteBackend >>= k . backendStore)
    , ("file backend", \k -> withSystemTempDirectory "introspection" $ \dir -> mkFileSessionStore dir >>= k . backendStore)
    ]

forStores :: (Store -> Assertion) -> Assertion
forStores k = mapM_ (($ k) . snd) stores

fileStore :: FilePath -> Store
fileStore dir = Store (fileCatalog store) $ \n links -> do
    sess <- sessionOf n links
    case [parent | (Helper, parent) <- links] of
        (parent : _) -> storeSessionBelow store (sid parent) (conv n) sess
        [] -> storeSession store (conv n) sess
  where
    store = mkSimpleSessionStore dir

backendStore :: SessionBackend -> Store
backendStore backend = Store (backendCatalog backend) $ \n links -> do
    sess <- sessionOf n links
    backend.sbStoreLabelled noLabels{slParent = lastOf [sid parent | (Helper, parent) <- links]} (sid n) sess
  where
    lastOf = foldl (\_ x -> Just x) Nothing

sqliteBackend :: IO SessionBackend
sqliteBackend = mkSqliteSessionStore =<< open ":memory:"

filesRenamedTest :: Assertion
filesRenamedTest = withSystemTempDirectory "introspection" $ \dir -> do
    let store = mkSimpleSessionStore dir
        catalog = fileCatalog store
    -- The same session, stored by two runs, each under an id of its own.
    sess <- sessionOf 1 []
    storeSession store (conv 11) sess
    storeSession store (conv 12) sess
    helper <- sessionOf 2 []
    storeSessionBelow store (sid 11) (conv 2) helper
    fork <- sessionOf 3 [(Fork, 1)]
    storeSession store (conv 3) fork
    let asking = (mkMinimalContext (sid 1) (conv 12) (TurnId (uuid 0)) noPortal){ctxSessionSoFar = Just sess}
    listedIds' <- listedIds =<< call catalog ScopeChildrenOnly asking "list-sessions" []
    listedIds' @?= [2, 3]
    above <- listedIds =<< call catalog ScopeParentsOnly (from 3) "list-sessions" []
    above @?= [11, 12]
    _ <- resultOf =<< call catalog ScopeParentsOnly (from 3) "read-session" ["session_id" .= idText 1]
    pure ()

sizesTest :: Assertion
sizesTest = do
    let node n links = SessionNode (conv n) [sid n] (map sid links) Nothing False
        catalogOf nodes =
            emptyCatalog
                { catFamily = \_ -> pure (SessionFamily (pure nodes) (\s -> pure (maybe [] pure (Map.lookup s byId))))
                , catRead = \(ConversationId u) -> mapM (const (sessionOf (numberOf (UUID.toText u)) [])) (Map.lookup (SessionId u) byId)
                }
          where
            byId = Map.fromList [(s, n) | n <- nodes, s <- n.snIds]
        total catalog scope n = call catalog scope (from n) "list-sessions" [] >>= fieldOf "totalAccessible"
        circle = catalogOf [node 1 [3], node 2 [1], node 3 [2, 3]]
    forM_ [ScopeParentsOnly, ScopeChildrenOnly] $ \scope -> total circle scope 1 >>= (@?= Aeson.Number 2)
    total circle ScopeSubtree 1 >>= (@?= Aeson.Number 3)
    let chain = catalogOf (node 1 [] : [node n [n - 1] | n <- [2 .. 1500]])
    total chain ScopeChildrenOnly 1 >>= (@?= Aeson.Number 1000)
    total chain ScopeParentsOnly 1500 >>= (@?= Aeson.Number 1000)
    _ <- resultOf =<< call chain ScopeChildrenOnly (from 1) "read-session" ["session_id" .= idText 1001]
    _ <- errorOf =<< call chain ScopeChildrenOnly (from 1) "read-session" ["session_id" .= idText 1002]
    let wide = catalogOf (node 1 [] : [node n [1] | n <- [2 .. 5001]])
    total wide ScopeChildrenOnly 1 >>= (@?= Aeson.Number 5000)
    listed <- listedIds =<< call wide ScopeChildrenOnly (from 1) "list-sessions" []
    length listed @?= 50

-------------------------------------------------------------------------------
-- read-session
-------------------------------------------------------------------------------

turnNumbersTest :: Assertion
turnNumbersTest = forStores $ \s -> do
    s.stPut 1 []
    let contentOf args = call s.stCatalog ScopeSubtree (from 1) "read-session" (("session_id" .= idText 1) : args) >>= fieldOf "content"
        numbers args = (\c -> [Text.takeWhile (/= ':') l | l <- Text.lines (textOf c), "Turn " `Text.isPrefixOf` l]) <$> contentOf args
    numbers [] >>= (@?= ["Turn 1", "Turn 2", "Turn 3", "Turn 4"])
    numbers ["limit" .= (2 :: Int)] >>= (@?= ["Turn 1", "Turn 2"])
    numbers ["offset" .= (2 :: Int), "limit" .= (1 :: Int)] >>= (@?= ["Turn 3"])
    numbers ["take_n" .= (1 :: Int)] >>= (@?= ["Turn 4"])
    numbers ["drop_n" .= (1 :: Int), "take_n" .= (2 :: Int)] >>= (@?= ["Turn 3", "Turn 4"])

wrongIdTest :: Assertion
wrongIdTest = forStores $ \s -> do
    familyOf s Fork
    let readBy scope wanted = errorOf =<< call s.stCatalog scope (from 3) "read-session" ["session_id" .= (wanted :: Text)]
        hint = ". The capability list-sessions gives their ids"
    notAnId <- readBy ScopeSubtree "staging"
    notAnId @?= "not a session id: 'staging'" <> hint
    unknown <- readBy ScopeAll (idText 77)
    unknown @?= "no session '" <> idText 77 <> "', or it is being written right now" <> hint
    refused <- readBy ScopeSubtree (idText 9)
    refused @?= "no session '" <> idText 9 <> "' that you can read: you can only read this session, those it comes from (its parents) and those that come from it (its children)" <> hint
    -- Whether a session exists that is out of scope, the answer doesn't tell.
    missing <- readBy ScopeSubtree (idText 77)
    missing @?= Text.replace (idText 9) (idText 77) refused

toolOutputsTest :: Assertion
toolOutputsTest = forStores $ \s -> do
    s.stPut 1 []
    let content change args = do
            r <- callWith (\d -> d{systemToolboxSessionIntrospectionIncludeToolOutputs = change}) s.stCatalog ScopeSubtree (from 1) "read-session" (("session_id" .= idText 1) : args)
            textOf <$> fieldOf "content" r
        asked = ["include_tool_responses" .= True]
    forM_ [Nothing, Just True] $ \setting -> do
        content setting [] >>= (`omits` "Tool Response")
        shown <- content setting asked
        shown `says` "[Tool Response: look_up] the port is 5440"
        assertBool "cut" (Text.length shown < 1500)
    named <- content (Just False) asked
    named `says` "[Tool Responses: 1 tools - look_up]"
    named `omits` "5440"

-------------------------------------------------------------------------------
-- Live sessions
-------------------------------------------------------------------------------

liveTest :: Assertion
liveTest = forStores $ \s -> do
    familyOf s Helper
    router <- newMailRouter
    mb <- newInMemoryMailbox
    let live n parent status = router.mrRegister (sid n) (MailboxInfo Nothing (sid <$> parent) status MailScopeSubtree MailScopeChildren Nothing) mb
    _ <- live 3 (Just 2) "running"
    _ <- live 4 (Just 3) "waiting_external"
    _ <- live 9 Nothing "running"
    _ <- live 20 (Just 3) "running"
    _ <- live 21 (Just 9) "running"
    let asking = (from 3){ctxMailRouter = Just router}
        statuses r = (\rows -> sort [(numberOf (field "sessionId" row), field "status" row) | row <- rows]) <$> rowsIn r
    call s.stCatalog ScopeChildrenOnly asking "list-sessions" [] >>= statuses >>= (@?= [(4, "waiting_external"), (5, "idle"), (20, "running")])
    call s.stCatalog ScopeParentsOnly asking "list-sessions" [] >>= statuses >>= (@?= [(1, "idle"), (2, "idle")])
    call s.stCatalog ScopeSubtree asking "list-sessions" [] >>= statuses >>= (@?= [(1, "idle"), (2, "idle"), (3, "running"), (4, "waiting_external"), (5, "idle"), (20, "running")])
    everything <- call s.stCatalog ScopeAll asking "list-sessions" [] >>= statuses
    map fst everything @?= sort (20 : 21 : everyone)
    few <- callWith (\d -> d{systemToolboxSessionIntrospectionMaxResults = Just 2}) s.stCatalog ScopeAll asking "list-sessions" []
    fmap length (rowsIn few) >>= (@?= 2)
    fieldOf "totalAccessible" few >>= (@?= Aeson.Number 9)

-------------------------------------------------------------------------------
-- Owners
-------------------------------------------------------------------------------

-- | Alice's 1 to 3, Bob's 4 whose links name Alice's 3, and Alice's 5 whose links name Bob's 4; 6 has no owner.
twoOwners :: IO SessionCatalog
twoOwners = do
    backend <- sqliteBackend
    let put n owner parent links = do
            sess <- sessionOf n links
            backend.sbStoreLabelled noLabels{slOwner = owner, slParent = sid <$> parent} (sid n) sess
    put 1 (Just "alice") Nothing []
    put 2 (Just "alice") Nothing [(Fork, 1)]
    -- A helper in a tool records no owner: it is its caller's.
    put 3 Nothing (Just 2) []
    put 4 (Just "bob") Nothing [(Fork, 3)]
    put 5 (Just "alice") Nothing [(Fork, 4)]
    put 6 Nothing Nothing [(Fork, 3)]
    pure (backendCatalog backend)

foreignLinksTest :: Assertion
foreignLinksTest = do
    catalog <- twoOwners
    forM_ [(1, [1, 2, 3]), (3, [1, 2, 3]), (4, [4]), (5, [5]), (6, [6])] $ \(asking, expected) -> do
        listed <- listedIds =<< call catalog ScopeSubtree (from asking) "list-sessions" []
        listed @?= expected
        forM_ [1 .. 6] $ \target -> do
            r <- call catalog ScopeSubtree (from asking) "read-session" ["session_id" .= idText target]
            (target, isResult r) @?= (target, target `elem` expected)
    -- Nor does a live session that names one of Alice's as its parent.
    router <- newMailRouter
    mb <- newInMemoryMailbox
    _ <- router.mrRegister (sid 4) (MailboxInfo Nothing (Just (sid 3)) "running" MailScopeSubtree MailScopeChildren Nothing) mb
    listed <- listedIds =<< call catalog ScopeSubtree (from 3){ctxMailRouter = Just router} "list-sessions" []
    listed @?= [1, 2, 3]

-- | Scope @all@ is all of the store: documented, and as it was.
allOwnersTest :: Assertion
allOwnersTest = do
    catalog <- twoOwners
    listed <- listedIds =<< call catalog ScopeAll (from 1) "list-sessions" []
    listed @?= [1 .. 6]
    let content target = textOf <$> (call catalog ScopeAll (from 1) "read-session" ["session_id" .= idText target, "include_tool_responses" .= True] >>= fieldOf "content")
    own <- content 3
    own `says` "5440"
    other <- content 4
    other `says` "common ground"
    other `says` "look_up"
    other `omits` "5440"

{- | A server's agent, loaded once, with the default scope. Each owner has a
session, a fork of it, and a helper that it calls and that asks too.
-}
serverOwnersTest :: Assertion
serverOwnersTest = do
    helper <- testNode "{\"slug\": \"helper\"}"
    lead <- testNode "{\"slug\": \"lead\"}"
    host <- testHost [lead, helper] scripted
    toolbox <- systemToolbox (backendCatalog host.hostBackend) Nothing id
    atomically $ writeTVar helper.osNodeTools [toolbox]
    atomically $ writeTVar lead.osNodeTools [toolbox, OneShotTool.turnAgentRuntimeIntoIOTool silent host.hostSubAgentDeps helper "lead" (AgentId (uuid 1)) (Base.plainHelperRef Nothing True)]
    withSessionRunner host $ \runner -> do
        let settled s = expectRight =<< awaitRun runner s 10
            start owner = do
                root <- expectRight =<< createSessionAs runner (Just owner) "lead" (Just (message "delegate")) (Just UntilBlocked) Map.empty
                _ <- settled root.smSessionId
                [child] <- listSessions runner allSessionsQuery{sqParent = Just root.smSessionId}
                fork <- expectRight =<< forkSession runner (Just owner) root.smSessionId Nothing Nothing
                pure (root.smSessionId, child.smSessionId, fork.smSessionId)
            ask s text = do
                _ <- expectRight =<< postMessage runner s (message text) (Just UntilBlocked) Map.empty
                _ <- settled s
                maybe (fail "gone") (pure . head . responseTexts . fst) =<< getSession runner s
        alice@(root, child, fork) <- start "alice"
        bob <- start "bob"
        let ids (a, b, c) = [a, b, c]
            sees :: Text -> ([Bool], [Bool])
            sees text = ([s `elem` mentioned text | s <- ids alice], [s `elem` mentioned text | s <- ids bob])
            mentioned text = [s | s <- ids alice <> ids bob, shown s `Text.isInfixOf` text]
            shown (SessionId u) = UUID.toText u
        -- What the helper saw while it ran: its caller and itself.
        Just (helperSession, _) <- getSession runner child
        sees (Text.concat (responseTexts helperSession)) @?= ([True, True, False], [False, False, False])
        fromRoot <- ask root "list"
        sees fromRoot @?= ([True, True, True], [False, False, False])
        fromFork <- ask fork "list"
        sees fromFork @?= ([True, False, True], [False, False, False])
        fromBob <- ask ((\(r, _, _) -> r) bob) "list"
        sees fromBob @?= ([False, False, False], [True, True, True])
        readOwn <- ask fork ("read " <> shown root)
        readOwn `says` "Turn 1"
        readOther <- ask ((\(r, _, _) -> r) bob) ("read " <> shown root)
        readOther `says` "that you can read"
  where
    scripted :: OSAgentNode -> Completion
    scripted node completion
        | not (null completion.completeToolResponses) = answer "done"
        | otherwise = case maybe "" (.queryText) completion.completeQuery of
            "delegate" -> pure (calling "io_prompt_agent_helper" ["what" .= ("list" :: Text)])
            "list" -> pure (calling "system_sys_system_info" ["capability" .= ("list-sessions" :: Text)])
            other | Just target <- Text.stripPrefix "read " other -> pure (calling "system_sys_system_info" ["capability" .= ("read-session" :: Text), "session_id" .= target])
            _ | Base.slug node.osNodeConfig == "helper" -> pure (calling "system_sys_system_info" ["capability" .= ("list-sessions" :: Text)])
            _ -> answer "what?"
    answer t = pure (LlmResponse (Just t) Nothing Aeson.Null Nothing, [])
    calling :: Text -> [(Aeson.Key, Aeson.Value)] -> (LlmResponse, [LlmToolCall])
    calling name args =
        ( LlmResponse Nothing Nothing Aeson.Null Nothing
        , [LlmToolCall (Aeson.object ["id" .= ("call_1" :: Text), "type" .= ("function" :: Text), "function" .= Aeson.object ["name" .= name, "arguments" .= Text.decodeUtf8 (LBS.toStrict (Aeson.encode (Aeson.object args)))]])]
        )

-------------------------------------------------------------------------------
-- agents-exe run
-------------------------------------------------------------------------------

-- | Sessions in files: a helper's file names the session that called it.
runHelpersTest :: Assertion
runHelpersTest = withSystemTempDirectory "introspection" $ \dir -> do
    let store = mkSimpleSessionStore dir
        catalog = fileCatalog store
        deps = (defaultAgentDeps NoApiKeysFile){adSessionSink = SinkFiles store, adCompletion = Just (\_ _ -> pure (LlmResponse (Just "common ground") Nothing Aeson.Null Nothing, []))}
    storeSession store (conv 1) =<< sessionOf 1 []
    node <- testNode "{\"slug\": \"helper\"}"
    agent <- buildAgent silent deps (SubAgent (conv 1) []) (conv 2) node
    _ <- run (conv 2) agent =<< newSessionFromPrompt (sid 2) (SystemPrompt "sys") [] (UserQuery "hello" [])
    called <- listedIds =<< call catalog ScopeChildrenOnly (from 1) "list-sessions" []
    called @?= [2]
    caller <- listedIds =<< call catalog ScopeParentsOnly (from 2) "list-sessions" []
    caller @?= [1]
    -- Read as a session, the file is what it was.
    found <- readSession store (conv 2)
    fmap (.sessionId) found @?= Just (sid 2)
    -- A detached helper: listed while it runs, by the id its parent was told.
    env <- newSpawnEnv store silent NoApiKeysFile
    parent <- (\n -> n{osNodeChildren = [node]}) <$> testNode "{}"
    SessionId detached <- either (assertFailure . Text.unpack) pure =<< oneShotSpawnSession env (sid 1) parent "helper" noNarrowing{snMode = CallDetached} "go on"
    rows <- rowsIn =<< call catalog ScopeChildrenOnly (from 1){ctxMailRouter = Just env.seRouter} "list-sessions" []
    sort [field "sessionId" r | r <- rows] @?= sort [idText 2, UUID.toText detached]

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

uuid :: Int -> UUID.UUID
uuid n = UUID.fromWords 0 0 0 (fromIntegral n)

sid :: Int -> SessionId
sid = SessionId . uuid

conv :: Int -> ConversationId
conv = ConversationId . uuid

idText :: Int -> Text
idText = UUID.toText . uuid

numberOf :: Text -> Int
numberOf t = maybe (-1) (\u -> let (_, _, _, n) = UUID.toWords u in fromIntegral n) (UUID.fromText t)

-- | A session of four turns: a question, a tool call, its answer, the last word.
sessionOf :: Int -> [(Link, Int)] -> IO Session
sessionOf n links = do
    sess <- newSessionFromPrompt (sid n) (SystemPrompt "sys") [] (UserQuery "common ground" [])
    let toolCall = LlmToolCall (Aeson.object ["id" .= ("c" :: Text), "function" .= Aeson.object ["name" .= ("look_up" :: Text), "arguments" .= ("{}" :: Text)]])
        answered = UserTurn (UserTurnContent (SystemPrompt "sys") [] Nothing [(toolCall, TextResponse ("the port is 5440 " <> Text.replicate 2000 "."))] []) Nothing
        said t calls = LlmTurn (LlmTurnContent (LlmResponse (Just t) Nothing Aeson.Null Nothing) calls) Nothing
    pure
        sess
            { turns = said "the end" [] : answered : said "let me look" [toolCall] : sess.turns
            , forkedFromSessionId = case [sid parent | (Fork, parent) <- links] of
                (parent : _) -> Just parent
                [] -> Nothing
            }

noPortal :: ToolPortal
noPortal _ _ = pure (ToolResult Aeson.Null 0 "test")

-- | A call with the ids of a session, but from none.
contextOf :: Int -> ToolExecutionContext
contextOf n = mkMinimalContext (sid n) (conv n) (TurnId (uuid 0)) noPortal

-- | A call of a stored session.
from :: Int -> ToolExecutionContext
from = contextOf

systemToolbox :: SessionCatalog -> Maybe SessionIntrospectionScope -> (SystemToolboxDescription -> SystemToolboxDescription) -> IO ToolRegistration
systemToolbox catalog scope change = do
    let desc =
            change
                SystemToolboxDescription
                    { systemToolboxName = "sys"
                    , systemToolboxDescription = "Sessions"
                    , systemToolboxCapabilities = [SystemToolListSessions, SystemToolSearchSessions, SystemToolReadSession, SystemToolGetSessionStats]
                    , systemToolboxEnvVarFilter = Nothing
                    , systemToolboxActivation = Nothing
                    , systemToolboxSessionIntrospectionScope = scope
                    , systemToolboxSessionIntrospectionMaxResults = Nothing
                    , systemToolboxSessionIntrospectionIncludeToolOutputs = Nothing
                    , systemToolboxFileSandbox = Nothing
                    , systemToolboxCommandFilter = Nothing
                    , systemToolboxCommandTimeoutSeconds = Nothing
                    , systemToolboxMaxCommandTimeoutSeconds = Nothing
                    , systemToolboxShowFileToModel = Nothing
                    }
    box <- either fail pure =<< System.initializeToolboxWithSessionIntrospection silent desc (buildSessionIntrospectionConfig catalog desc)
    either fail pure (registerSystemTool box)

callWith :: (SystemToolboxDescription -> SystemToolboxDescription) -> SessionCatalog -> SessionIntrospectionScope -> ToolExecutionContext -> Text -> [(Aeson.Key, Aeson.Value)] -> IO (CallResult ())
callWith change catalog scope ctx name args = do
    reg <- systemToolbox catalog (Just scope) change
    ToolBase.toolRun reg.innerTool silent ctx (Aeson.object ("capability" .= name : args))

call :: SessionCatalog -> SessionIntrospectionScope -> ToolExecutionContext -> Text -> [(Aeson.Key, Aeson.Value)] -> IO (CallResult ())
call = callWith id

resultOf :: CallResult () -> IO Aeson.Object
resultOf r = case r of
    SystemToolResult _ q | Aeson.Object o <- System.resultData q -> pure o
    SystemToolError _ err -> assertFailure (Text.unpack (System.queryErrorText err))
    _ -> assertFailure "not a result of the system toolbox"

isResult :: CallResult () -> Bool
isResult SystemToolResult{} = True
isResult _ = False

errorOf :: CallResult () -> IO Text
errorOf r = case r of
    SystemToolError _ err -> pure (System.queryErrorText err)
    _ -> assertFailure "expected an error"

fieldOf :: Aeson.Key -> CallResult () -> IO Aeson.Value
fieldOf key r = resultOf r >>= maybe (assertFailure (show key <> " is missing")) pure . KeyMap.lookup key

rowsOf :: Aeson.Key -> CallResult () -> IO [Aeson.Object]
rowsOf key r =
    fieldOf key r >>= \v -> case v of
        Aeson.Array rows -> pure [o | Aeson.Object o <- toList rows]
        other -> assertFailure (show other)

rowsIn :: CallResult () -> IO [Aeson.Object]
rowsIn = rowsOf "sessions"

idsIn :: Aeson.Key -> CallResult () -> IO [Int]
idsIn key r = sort . map (numberOf . field "sessionId") <$> rowsOf key r

listedIds :: CallResult () -> IO [Int]
listedIds = idsIn "sessions"

field :: Aeson.Key -> Aeson.Object -> Text
field key = maybe "" textOf . KeyMap.lookup key

flag :: Aeson.Key -> Aeson.Object -> Bool
flag key o = KeyMap.lookup key o == Just (Aeson.Bool True)

textOf :: Aeson.Value -> Text
textOf (Aeson.String t) = t
textOf other = Text.pack (show other)

says, omits :: Text -> Text -> IO ()
says t part = assertBool (Text.unpack part <> "\nis not in\n" <> Text.unpack t) (part `Text.isInfixOf` t)
omits t part = assertBool (Text.unpack part <> "\nis in\n" <> Text.unpack t) (not (part `Text.isInfixOf` t))
