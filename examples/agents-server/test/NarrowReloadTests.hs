{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Sessions narrowed at their creation (@narrow@), agent files read again
while sessions are open ('rereadAgentFiles'), and what the server says about
itself and its agents: over HTTP, with a stand-in for the model that records
what it is given and does what the last user message says ('model').
-}
module NarrowReloadTests (narrowReloadTests) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, void)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (Method, statusCode)
import Network.Wai.Handler.Warp (testWithApplication)
import Prod.Tracer (silent)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, getPermissions, removeFile, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)
import Test.Tasty
import Test.Tasty.HUnit

import AgentsServer.Api (ServerEnv (..), application, newServerEnv)
import AgentsServer.Auth (authTokensFromList)
import qualified System.Agents.Base as Base
import System.Agents.AgentTree (OSAgentNode (..))
import System.Agents.Host
import System.Agents.Host.Runner (SessionRunner, rereadAgentFiles, withSessionRunner)
import System.Agents.Session.Base (LlmCompletion (..), LlmResponse (..), LlmToolCall (..), SystemPrompt (..), SystemTool (..), SystemToolDefinition (..), SystemToolDefinitionV1 (llmName), UserQuery (..))

narrowReloadTests :: TestTree
narrowReloadTests =
    testGroup
        "narrowed sessions, reread agent files, what the server says"
        [ testGroup
            "narrow"
            [ testCase "a removed tool is not in the request and is not run; the instructions follow the prompt" (removedTest [])
            , testCase "the same when calls run in the background" (removedTest ["executionMode" .= ("asynchronous" :: Text), "toolCallPolicyConfig" .= Aeson.object ["default" .= Aeson.object ["tag" .= ("runAsync" :: Text)], "rules" .= ([] :: [Aeson.Value])]])
            , testCase "a session of the same agent without narrow has everything" untouchedTest
            , testCase "a script's tools.call does not reach a removed tool" scriptTest
            , testCase "a helper goes without it, and without the instructions; a removed helper cannot be called" helperTest
            , testCase "kept by a restart and by a fork" restartTest
            , testCase "the next agent goes without it too; the instructions stay with an agent that did not ask" continueTest
            , testCase "an on-demand tool stays away after its activation" activationTest
            , testCase "a tool the client runs can be removed, for the model and for a script" clientToolTest
            , testCase "refusals: no flag, an unknown name, another field, too much text" refusalsTest
            , testCase "a tool of an MCP server that lists none yet can be removed" mcpDownTest
            , testCase "a session token's holder reads it and cannot change it" tokenTest
            , testCase "a narrowing that cannot be read stops the session" unreadableTest
            ]
        , testGroup
            "agent files read again"
            [ testCase "new, changed, broken and deleted files, with a session open" reloadTest
            , testCase "an idle session evicted from memory keeps its version" evictionTest
            , testCase "a template whose values come from the session" templateTest
            , testCase "two files with one slug: the one that has it keeps it" duplicateTest
            , testCase "a changed tool directory counts as a change, an untouched one does not" toolDirectoryTest
            , testCase "the MCP server of a replaced version stops once no session has it" mcpReleaseTest
            , testCase "a list of files that cannot be told changes nothing" noListTest
            , testCase "a limit of the server holds for a file read again" limitTest
            ]
        , testCase "GET /v1/agents: a parameter's type and literal default, a tool's source" agentsTest
        , testCase "/healthz says who answers and no more; /v1/server needs the key" serverTest
        ]

-------------------------------------------------------------------------------
-- Narrowing
-------------------------------------------------------------------------------

removedTest :: [(Key.Key, Aeson.Value)] -> Assertion
removedTest more = withBench $ \b -> do
    writeAgent b "robot" (narrowable <> more)
    serve b ["robot"] $ \call _ -> do
        view <- create call "robot" "call bash_gone" ["narrow" .= narrowed]
        field "narrow" view @?= Aeson.object ["instructions" .= extra, "without_tools" .= ["bash_gone" :: Text], "agent" .= ("robot" :: Text)]
        assertBool ("the call is refused: " <> show view) ("does not have the tool bash_gone" `Text.isInfixOf` shown view)
        (_, now) <- call "GET" (sessionPath view "/tools") Nothing
        map (textField "name") (arrayField "tools" now) @?= ["bash_kept"]
        said <- create call "robot" "call bash_kept" ["narrow" .= narrowed]
        assertBool ("another tool runs: " <> show said) ("ran kept" `Text.isInfixOf` shown said)
        void $ call "POST" (sessionPath view "/continue?wait=true") (Just (Aeson.object ["compact" .= True]))
        settle call view
        void $ message call view "call bash_gone"
    ran b "gone" >>= (@?= False)
    seen <- readIORef b.bSeen
    forM_ seen $ \r -> do
        assertBool ("not offered: " <> show r.rTools) ("bash_gone" `notElem` r.rTools)
        unless ("summar" `Text.isInfixOf` Text.toLower r.rQuery) $ do
            assertBool "the other tool is offered" ("bash_kept" `elem` r.rTools)
            assertBool ("the agent's own prompt comes first: " <> show r.rPrompt) ("You are robot" `Text.isPrefixOf` r.rPrompt)
            assertBool ("the instructions come after it: " <> show r.rPrompt) (extra `Text.isInfixOf` snd (Text.breakOn "You are robot" r.rPrompt))
  where
    narrowed = Aeson.object ["instructions" .= extra, "without_tools" .= ["bash_gone" :: Text]]

extra :: Text
extra = "You only review."

untouchedTest :: Assertion
untouchedTest = withBench $ \b -> do
    writeAgent b "robot" narrowable
    serve b ["robot"] $ \call _ -> do
        view <- create call "robot" "call bash_gone" []
        field "narrow" view @?= Aeson.Null
        nullNarrow <- create call "robot" "hi" ["narrow" .= Aeson.Null]
        field "narrow" nullNarrow @?= Aeson.Null
    ran b "gone" >>= (@?= True)
    readIORef b.bSeen >>= mapM_ (\r -> assertBool "offered" ("bash_gone" `elem` r.rTools && not (extra `Text.isInfixOf` r.rPrompt)))

scriptTest :: Assertion
scriptTest = withBench $ \b -> do
    writeAgent b "robot" (narrowable <> [luaBox ["bash_gone", "bash_kept"]])
    serve b ["robot"] $ \call _ -> do
        kept <- create call "robot" (script "bash_kept") [without ["bash_gone"]]
        assertBool ("the script reaches the other one: " <> show kept) ("ran kept" `Text.isInfixOf` shown kept)
        gone <- create call "robot" (script "bash_gone") [without ["bash_gone"]]
        assertBool ("and not this one: " <> show gone) (not ("ran gone" `Text.isInfixOf` shown gone))
    ran b "gone" >>= (@?= False)

helperTest :: Assertion
helperTest = withBench $ \b -> do
    writeAgent b "helper" []
    writeAgent b "robot" (narrowable <> ["extraAgents" .= [Aeson.object ["slug" .= ("helper" :: Text), "path" .= ("helper.json" :: Text)]]])
    serve b ["robot"] $ \call _ -> do
        let narrowed = ["narrow" .= Aeson.object ["instructions" .= extra, "without_tools" .= ["bash_gone" :: Text]]]
        view <- create call "robot" "ask helper: call bash_gone" narrowed
        (_, below) <- call "GET" ("/v1/sessions?parent=" <> textField "session_id" view) Nothing
        map (field "without_tools" . field "narrow") (arrayField "sessions" below) @?= [Aeson.toJSON ["bash_gone" :: Text]]
        fromHelper <- filter ((== "helper") . (.rSlug)) <$> readIORef b.bSeen
        assertBool "the helper was asked" (not (null fromHelper))
        forM_ fromHelper $ \r -> do
            assertBool ("the helper is not offered it: " <> show r.rTools) ("bash_gone" `notElem` r.rTools && "bash_kept" `elem` r.rTools)
            assertBool "the helper does not read the instructions" (not (extra `Text.isInfixOf` r.rPrompt))
        ran b "gone" >>= (@?= False)
        -- the helper itself
        writeIORef b.bSeen []
        void $ create call "robot" "ask helper: call bash_kept" [without ["io_prompt_agent_helper"]]
        seen <- readIORef b.bSeen
        map (.rSlug) seen @?= ["robot", "robot"]
        assertBool "not offered" (all (("io_prompt_agent_helper" `notElem`) . (.rTools)) seen)

restartTest :: Assertion
restartTest = withBench $ \b -> do
    writeAgent b "robot" narrowable
    view <- serve b ["robot"] $ \call _ -> create call "robot" "hi" ["narrow" .= Aeson.object ["instructions" .= extra, "without_tools" .= ["bash_gone" :: Text]]]
    writeIORef b.bSeen []
    serve b ["robot"] $ \call _ -> do
        again <- message call view "call bash_gone"
        field "narrow" again @?= field "narrow" view
        (forked, fork) <- call "POST" (sessionPath view "/fork") (Just (Aeson.object []))
        forked @?= 201
        field "narrow" fork @?= field "narrow" view
        void $ message call fork "call bash_gone"
    ran b "gone" >>= (@?= False)
    seen <- readIORef b.bSeen
    length seen @?= 4
    assertBool "both go on narrowed" (all (\r -> "bash_gone" `notElem` r.rTools && extra `Text.isInfixOf` r.rPrompt) seen)

continueTest :: Assertion
continueTest = withBench $ \b -> do
    writeAgent b "robot" narrowable
    writeAgent b "plain" []
    writeAgent b "open" narrowable
    serve b ["robot", "plain", "open"] $ \call _ -> do
        view <- create call "robot" "hi" ["narrow" .= Aeson.object ["instructions" .= extra, "without_tools" .= ["bash_gone" :: Text]]]
        forM_ ["plain", "open"] $ \next -> do
            (status, answer) <- call "POST" (sessionPath view "/continue?wait=true") (Just (Aeson.object ["agent" .= (next :: Text), "prompt" .= ("call bash_gone" :: Text)]))
            assertEqual (show answer) 200 status
            settle call view
    ran b "gone" >>= (@?= False)
    seen <- readIORef b.bSeen
    let of' slug = [r | r <- seen, r.rSlug == slug]
    assertBool "both were asked" (not (null (of' "plain")) && not (null (of' "open")))
    assertBool "not offered by any" (all (("bash_gone" `notElem`) . (.rTools)) seen)
    assertBool "an agent without the setting is not told" (all (not . (extra `Text.isInfixOf`) . (.rPrompt)) (of' "plain"))
    assertBool "one with it is" (all ((extra `Text.isInfixOf`) . (.rPrompt)) (of' "open"))

activationTest :: Assertion
activationTest = withBench $ \b -> do
    writeAgent b "robot" $
        narrowable
            <> [ "toolDirectory" .= Aeson.Null
               , "bashToolboxes" .= [Aeson.object ["tag" .= ("FileSystemDirectory" :: Text), "contents" .= Aeson.object ["Path" .= ("tools" :: Text), "Activation" .= Aeson.object ["tag" .= ("on-demand" :: Text), "toolgroup" .= ("box" :: Text)]]]]
               ]
    serve b ["robot"] $ \call _ -> do
        view <- create call "robot" "activate box" [without ["bash_gone"]]
        void $ message call view "call bash_gone"
        void $ message call view "call bash_kept"
    ran b "gone" >>= (@?= False)
    ran b "kept" >>= (@?= True)
    seen <- readIORef b.bSeen
    assertBool "the group was activated" ("bash_kept" `elem` (last seen).rTools)
    assertBool "without the removed tool" (all (("bash_gone" `notElem`) . (.rTools)) seen)

clientToolTest :: Assertion
clientToolTest = withBench $ \b -> do
    writeAgent b "robot" (narrowable <> [luaBox ["look_up"]])
    serve b ["robot"] $ \call _ -> do
        let declared = "tools" .= [Aeson.object ["name" .= ("look_up" :: Text), "description" .= ("looks" :: Text), "inputSchema" .= Aeson.object ["type" .= ("object" :: Text)]]]
        offered <- create call "robot" "call look_up" [declared]
        field "status" offered @?= "waiting_external"
        writeIORef b.bSeen []
        forM_ ["call look_up", script "look_up"] $ \said -> do
            view <- create call "robot" said [declared, without ["look_up"]]
            field "status" view @?= "idle"
            arrayField "pending" view @?= []
        readIORef b.bSeen >>= mapM_ (\r -> assertBool "not offered" ("look_up" `notElem` r.rTools))

refusalsTest :: Assertion
refusalsTest = withBench $ \b -> do
    writeAgent b "robot" narrowable
    writeAgent b "plain" []
    writeAgent b "off" ["sessionNarrowing" .= False]
    serve b ["robot", "plain", "off"] $ \call _ -> do
        let try' agent narrow = do
                (status, answer) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object ["agent" .= (agent :: Text), "prompt" .= ("hi" :: Text), "narrow" .= narrow]))
                pure (status, if status == 201 then "" else textField "error" answer, shown answer)
            code (status, err, _) = (status, err)
            names ns = Aeson.object ["without_tools" .= (ns :: [Text])]
            text t = Aeson.object ["instructions" .= (t :: Text)]
        forM_ ["plain", "off"] $ \agent -> do
            code <$> try' agent (names ["bash_gone"]) >>= (@?= (403, "narrowing_not_allowed"))
            code <$> try' agent (Aeson.object []) >>= (@?= (403, "narrowing_not_allowed"))
        code <$> try' "robot" (Aeson.object []) >>= (@?= (201, ""))
        unknown@(_, _, said) <- try' "robot" (names ["bash_gone", "bash_goen"])
        code unknown @?= (422, "unknown_tools")
        assertBool ("it is named, alone: " <> show said) ("bash_goen" `Text.isInfixOf` said && not ("bash_gone" `Text.isInfixOf` said))
        code <$> try' "robot" (text (Text.replicate 16384 "é")) >>= (@?= (201, ""))
        code <$> try' "robot" (text (Text.replicate 16384 "é" <> "x")) >>= (@?= (422, "invalid_narrow"))
        code <$> try' "robot" (names [Text.pack ("t" <> show n) | n <- [1 .. 1001 :: Int]]) >>= (@?= (422, "invalid_narrow"))
        forM_ ["tools", "model", "modelUrl", "budget", "sandbox", "agent"] $ \key ->
            code <$> try' "robot" (Aeson.object [key .= ("x" :: Text)]) >>= (@?= (400, "bad_request"))
        code <$> try' "robot" (Aeson.toJSON ["bash_gone" :: Text]) >>= (@?= (400, "bad_request"))
        (_, listed) <- call "GET" "/v1/sessions?limit=100" Nothing
        -- a refused one stores nothing
        length (arrayField "sessions" listed) @?= 2

mcpDownTest :: Assertion
mcpDownTest = withBench $ \b -> findExecutable "python3" >>= mapM_ (\_ -> do
    writeMcpServer b
    writeAgent b "robot" (narrowable <> ["mcpServers" .= [mcpServer (b.bDir </> "mcp.py") [Text.pack (b.bDir </> "pid"), "none"]]])
    serve b ["robot"] $ \call _ -> do
        view <- create call "robot" "hi" [without ["mcp_stub_later"]]
        field "without_tools" (field "narrow" view) @?= Aeson.toJSON ["mcp_stub_later" :: Text]
        (status, _) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("robot" :: Text), "narrow" .= Aeson.object ["without_tools" .= ["mcp_other_later" :: Text]]]))
        status @?= 422)

tokenTest :: Assertion
tokenTest = withBench $ \b -> do
    writeAgent b "robot" narrowable
    serve b ["robot"] $ \call _ -> do
        view <- create call "robot" "hi" [without ["bash_gone"], "session_token" .= True]
        let asHolder = callAs b (textField "session_token" view)
            path = sessionPath view ""
        (read', seen) <- asHolder "GET" path Nothing
        (read', field "narrow" seen) @?= (200, field "narrow" view)
        void $ asHolder "POST" (path <> "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("call bash_gone" :: Text), "narrow" .= Aeson.object []]))
        (other, _) <- asHolder "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("robot" :: Text)]))
        assertBool "it makes no session" (other `elem` [401, 403])
        (_, later) <- asHolder "GET" path Nothing
        field "narrow" later @?= field "narrow" view
    ran b "gone" >>= (@?= False)

unreadableTest :: Assertion
unreadableTest = withBench $ \b -> findExecutable "python3" >>= mapM_ (\python -> do
    writeAgent b "robot" narrowable
    view <- serve b ["robot"] $ \call _ -> create call "robot" "hi" [without ["bash_gone"]]
    forM_ [Just "{\"secret_part\": true, \"narrow\": {\"without_tools\": [\"bash_gone\"], \"only_tools\": []}}", Just "not json", Just "{\"narrow\": 1}"] $ \stored -> do
        writeIORef b.bSeen []
        void $ readProcess python ["-c", "import sqlite3,sys; c=sqlite3.connect(sys.argv[1]); c.execute('update sessions set helper_call=?', (sys.argv[2],)); c.commit()", b.bDir </> "agents.db", fromMaybe "" stored] ""
        serve b ["robot"] $ \call _ -> do
            (status, err) <- call "POST" (sessionPath view "/messages?wait=true") (Just (Aeson.object ["prompt" .= ("call bash_gone" :: Text)]))
            if status == 409
                then field "error" err @?= "narrowing_lost"
                else do
                    settle call view
                    (_, now) <- call "GET" (sessionPath view "") Nothing
                    assertBool (show (stored, now)) ("narrowing_lost" `Text.isInfixOf` shown now)
            (_, now) <- call "GET" (sessionPath view "") Nothing
            field "narrow" now @?= Aeson.object ["unreadable" .= True]
            (forked, _) <- call "POST" (sessionPath view "/fork") (Just (Aeson.object []))
            assertBool ("no fork of it runs: " <> show forked) (forked >= 400)
        null <$> readIORef b.bSeen >>= assertBool "the model is not asked"
    ran b "gone" >>= (@?= False))

-------------------------------------------------------------------------------
-- Agent files read again
-------------------------------------------------------------------------------

reloadTest :: Assertion
reloadTest = withBench $ \b -> do
    writeAgent b "one" [prompt "version 1"]
    writeAgent b "two" [prompt "version 1"]
    settled
    serve b ["one", "two"] $ \call runner -> do
        let reread = rereadFiles b runner
            versionOf view = message call view "hi" >> (.rPrompt) . last <$> readIORef b.bSeen
            fresh slug = create call slug "hi" [] >> (.rPrompt) . last <$> readIORef b.bSeen
        open <- create call "one" "hi" []
        nothing <- reread ["one", "two"]
        (nothing.rrUnchanged, nothing.rrChanged) @?= (["one", "two"], [])
        -- new and changed
        writeAgent b "one" [prompt "version 2"]
        writeAgent b "three" [prompt "version 1"]
        slugs call >>= (@?= ["one", "two"])
        fresh "one" >>= (@?= "version 1")
        settled
        first <- reread ["one", "two", "three"]
        (first.rrAdded, first.rrChanged, first.rrUnchanged) @?= (["three"], ["one"], ["two"])
        slugs call >>= (@?= ["one", "three", "two"])
        versionOf open >>= (@?= "version 1")
        fresh "one" >>= (@?= "version 2")
        fresh "three" >>= (@?= "version 1")
        -- broken, next to a change
        writeFile (agentFile b "one") "{ not json"
        writeAgent b "two" [prompt "version 2"]
        second <- reread ["one", "two", "three"]
        [(slug, null why) | (_, why, slug) <- map (\(f, w, s) -> (f, Text.unpack w, s)) second.rrFailed] @?= [(Just "one", False)]
        second.rrChanged @?= ["two"]
        fresh "one" >>= (@?= "version 2")
        fresh "two" >>= (@?= "version 2")
        versionOf open >>= (@?= "version 1")
        -- still broken: still the last good one
        third <- reread ["one", "two", "three"]
        length third.rrFailed @?= 1
        fresh "one" >>= (@?= "version 2")
        -- deleted, and one that is no longer listed
        removeFile (agentFile b "one")
        fourth <- reread ["one", "two"]
        fourth.rrRemoved @?= ["one", "three"]
        slugs call >>= (@?= ["two"])
        (status, err) <- call "POST" "/v1/sessions" (Just (Aeson.object ["agent" .= ("one" :: Text)]))
        (status, field "error" err) @?= (404, "unknown_agent")
        versionOf open >>= (@?= "version 1")
        -- and back
        writeAgent b "one" [prompt "version 3"]
        fifth <- reread ["one", "two"]
        fifth.rrAdded @?= ["one"]
        fresh "one" >>= (@?= "version 3")
        versionOf open >>= (@?= "version 1")
        writeIORef b.bOpen (textField "session_id" open)
    -- after a restart, the version there is
    sid <- readIORef b.bOpen
    serve b ["one", "two"] $ \call _ -> do
        void $ message call (Aeson.object ["session_id" .= sid]) "hi"
        (.rPrompt) . last <$> readIORef b.bSeen >>= (@?= "version 3")

evictionTest :: Assertion
evictionTest = withBench $ \b -> do
    writeAgent b "one" [prompt "version 1"]
    serveWith b (\c -> c{hcLiveSessionTtl = 0.2}) ["one"] $ \call runner -> do
        open <- create call "one" "hi" []
        writeAgent b "one" [prompt "version 2"]
        void $ rereadFiles b runner ["one"]
        waitFor "the session is evicted" $ (== Aeson.Number 0) . field "live_sessions" . snd <$> call "GET" "/healthz" Nothing
        void $ message call open "hi"
        (.rPrompt) . last <$> readIORef b.bSeen >>= (@?= "version 1")
        -- a fork is a new session
        (_, fork) <- call "POST" (sessionPath open "/fork") (Just (Aeson.object []))
        void $ message call fork "hi"
        (.rPrompt) . last <$> readIORef b.bSeen >>= (@?= "version 2")

templateTest :: Assertion
templateTest = withBench $ \b -> do
    let file = b.bDir </> "tmpl.tramaj"
        write version = writeFile file $ unlines
            [ "@a=import(\"agents\", {}).vals"
            , "$a.agent({slug: \"tmpl\", apiKeyId: \"\", flavor: \"OpenAIv1\", modelUrl: \"http://127.0.0.1:1\","
            , "  modelName: \"mock\", announce: \"a template agent\", mcpServers: [], sessionNarrowing: true, toolDirectory: \"tools\","
            , "  parameters: [{name: \"who\"}], systemPrompt: [\"" <> version <> " for `$ctx.who`\"]})"
            ]
        fresh call who = create call "tmpl" "call bash_gone" ["template_params" .= Aeson.object ["who" .= (who :: Text)], without ["bash_gone"]]
        lastPrompt = (.rPrompt) . last <$> readIORef b.bSeen
    write "version 1"
    serveWith b (\c -> c{hcAgentFiles = [file]}) [] $ \call runner -> do
        open <- fresh call "ada"
        lastPrompt >>= (@?= "version 1 for ada")
        write "version 2"
        -- an edit counts from the signal on
        void $ fresh call "bob"
        lastPrompt >>= (@?= "version 1 for bob")
        changed <- rereadPaths runner [file]
        changed.rrChanged @?= ["tmpl"]
        void $ fresh call "ada"
        lastPrompt >>= (@?= "version 2 for ada")
        void $ message call open "hi"
        lastPrompt >>= (@?= "version 1 for ada")
        writeFile file "$a.agent({"
        broken <- rereadPaths runner [file]
        length broken.rrFailed @?= 1
        void $ fresh call "cleo"
        lastPrompt >>= (@?= "version 2 for cleo")
    ran b "gone" >>= (@?= False)

duplicateTest :: Assertion
duplicateTest = withBench $ \b -> do
    writeAgent b "one" [prompt "version 1"]
    settled
    serve b ["one"] $ \call runner -> do
        writeAgentAs b "another" "one" [prompt "the other"]
        report <- rereadFiles b runner ["another", "one"]
        (length report.rrFailed, report.rrAdded, report.rrChanged) @?= (1, [], [])
        void $ create call "one" "hi" []
        (.rPrompt) . last <$> readIORef b.bSeen >>= (@?= "version 1")

toolDirectoryTest :: Assertion
toolDirectoryTest = withBench $ \b -> do
    writeAgent b "one" []
    serve b ["one"] $ \call runner -> do
        open <- create call "one" "hi" []
        writeTool b "added"
        report <- rereadFiles b runner ["one"]
        report.rrChanged @?= ["one"]
        void $ create call "one" "hi" []
        (.rTools) . last <$> readIORef b.bSeen >>= assertBool "a new session has the tool" . ("bash_added" `elem`)
        void $ message call open "hi"
        (.rTools) . last <$> readIORef b.bSeen >>= assertBool "the open one does not" . ("bash_added" `notElem`)
        settled
        void $ rereadFiles b runner ["one"]
        again <- rereadFiles b runner ["one"]
        again.rrUnchanged @?= ["one"]

mcpReleaseTest :: Assertion
mcpReleaseTest = withBench $ \b -> findExecutable "python3" >>= mapM_ (\_ -> do
    let server = b.bDir </> "mcp.py"
        pid version = b.bDir </> ("pid." <> version)
        write version = writeAgent b "one" [prompt (Text.pack version), "mcpServers" .= [mcpServer server [Text.pack (pid version)]]]
        alive version = do
            p <- takeWhile (/= '\n') <$> readFile (pid version)
            doesFileExist ("/proc/" <> p <> "/stat")
    writeMcpServer b
    write "1"
    serve b ["one"] $ \call runner -> do
        open <- create call "one" "call mcp_stub_ping" []
        assertBool ("the tool answers: " <> show open) ("pong" `Text.isInfixOf` shown open)
        write "2"
        void $ rereadFiles b runner ["one"]
        threadDelay 500_000
        alive "1" >>= assertBool "an open session has it: it runs on"
        used <- message call open "call mcp_stub_ping"
        assertBool "and answers" (Text.count "pong" (shown used) >= 2)
        (gone, _) <- call "DELETE" (sessionPath open "") Nothing
        gone @?= 200
        waitFor "it stops when its last session is gone" (not <$> alive "1")
        alive "2" >>= assertBool "the new one runs"
        write "3"
        void $ rereadFiles b runner ["one"]
        waitFor "one that no session had stops at once" (not <$> alive "2"))

noListTest :: Assertion
noListTest = withBench $ \b -> do
    writeAgent b "one" []
    serve b ["one"] $ \call runner -> do
        rereadAgentFiles runner (Left "no configuration") >>= \r -> assertBool "nothing was read" (null r)
        slugs call >>= (@?= ["one"])

limitTest :: Assertion
limitTest = withBench $ \b -> do
    writeAgent b "one" [prompt "version 1"]
    -- This server gives no session sandbox, so an agent that asks for one does not load.
    serve b ["one"] $ \call runner -> do
        writeAgent b "one" [prompt "version 2", "sessionSandbox" .= Aeson.object ["image" .= ("img" :: Text)]]
        report <- rereadFiles b runner ["one"]
        [slug | (_, _, slug) <- report.rrFailed] @?= [Just "one"]
        void $ create call "one" "hi" []
        (.rPrompt) . last <$> readIORef b.bSeen >>= (@?= "version 1")

-------------------------------------------------------------------------------
-- What the server says
-------------------------------------------------------------------------------

agentsTest :: Assertion
agentsTest = withBench $ \b -> do
    writeFile (b.bDir </> "value.txt") "FROM-A-FILE"
    writeAgent b "one" ["parameters" .= [param "literal" (Just (given "acme")) [], param "hidden" (Just (given "CANARY")) ["secret" .= True], param "file" (Just (source "FileSystem" (Aeson.toJSON (b.bDir </> "value.txt")))) [], param "env" (Just (source "EnvVar" "PATH")) [], param "command" (Just (source "Command" (Aeson.toJSON ["echo" :: Text, "FROM-A-COMMAND"]))) [], param "open" Nothing ["required" .= False]]]
    serve b ["one"] $ \call _ -> forM_ ["/v1/agents", "/v1/agents/one"] $ \path -> do
        (_, answer) <- call "GET" path Nothing
        let agent = case answer of
                Aeson.Array v | (a : _) <- toList v -> a
                other -> other
            row p = (textField "name" p, field "type" p, field "default" p)
        map row (arrayField "parameters" agent)
            @?= [("literal", "string", "acme"), ("hidden", "string", Aeson.Null), ("file", "string", Aeson.Null), ("env", "string", Aeson.Null), ("command", "string", Aeson.Null), ("open", "any", Aeson.Null)]
        forM_ ["CANARY", "FROM-A-FILE", "FROM-A-COMMAND", "value.txt"] $ \secret ->
            assertBool (Text.unpack secret <> " is not shown") (not (secret `Text.isInfixOf` shown answer))
        (_, tools) <- call "GET" "/v1/agents/one/tools" Nothing
        let sources v = [(textField "name" t, field "source" t) | t <- arrayField "tools" v]
        sort (sources agent) @?= [("bash_gone", fromBash "gone.sh"), ("bash_kept", fromBash "kept.sh")]
        sort (sources tools) @?= sort (sources agent)
  where
    fromBash file = Aeson.object ["kind" .= ("bash" :: Text), "name" .= (file :: Text)]
    param :: Text -> Maybe Aeson.Value -> [(Key.Key, Aeson.Value)] -> Aeson.Value
    param name def more = Aeson.object (["name" .= (name :: Text)] <> ["default" .= d | Just d <- [def]] <> more)
    given = source "Given" . Aeson.String
    source tag contents = Aeson.object ["tag" .= (tag :: Text), "contents" .= (contents :: Aeson.Value)]

serverTest :: Assertion
serverTest = withBench $ \b -> do
    writeAgent b "one" []
    serve b ["one"] $ \call _ -> do
        (status, health) <- callAs b "" "GET" "/healthz" Nothing
        status @?= 200
        [Key.toText k | k <- toKeys health] @?= ["active_runs", "live_sessions", "ok", "service", "version"]
        field "service" health @?= "agents-server"
        assertBool ("a version and a digest: " <> show health) ("0.1.0.0+" `Text.isPrefixOf` textField "version" health && Text.length (textField "version" health) == 20)
        (closed, _) <- callAs b "" "GET" "/v1/server" Nothing
        closed @?= 401
        (open, server) <- call "GET" "/v1/server" Nothing
        open @?= 200
        field "version" server @?= field "version" health
        field "features" server @?= Aeson.toJSON ["agent_reload", "session_narrowing", "failure_cause", "model_timeout", "sandbox_from", "session_value_rules", "model_address", "expected_model_address", "container_budget", "session_trace", "script_client_calls" :: Text]
  where
    toKeys = \case
        Aeson.Object o -> KeyMap.keys o
        _ -> []

-------------------------------------------------------------------------------
-- The bench
-------------------------------------------------------------------------------

data Bench = Bench
    { bDir :: FilePath
    , bSeen :: IORef [Request]
    , bOpen :: IORef Text
    , bPort :: IORef Int
    , bManager :: Http.Manager
    }

-- | What the model was given.
data Request = Request
    { rSlug :: Text
    , rPrompt :: Text
    , rTools :: [Text]
    , rQuery :: Text
    }
    deriving (Show)

type Call = Method -> Text -> Maybe Aeson.Value -> IO (Int, Aeson.Value)

withBench :: (Bench -> IO ()) -> Assertion
withBench action = withSystemTempDirectory "narrow-reload" $ \dir -> do
    b <- Bench dir <$> newIORef [] <*> newIORef "" <*> newIORef 0 <*> Http.newManager Http.defaultManagerSettings{Http.managerResponseTimeout = Http.responseTimeoutMicro 30_000_000}
    mapM_ (writeTool b) ["gone", "kept"]
    action b

serve :: Bench -> [Text] -> (Call -> SessionRunner -> IO a) -> IO a
serve b = serveWith b id

serveWith :: Bench -> (HostConfig -> HostConfig) -> [Text] -> (Call -> SessionRunner -> IO a) -> IO a
serveWith b adjust names k =
    withHost (adjust (defaultHostConfig (map (agentFile b) names) Nothing (b.bDir </> "agents.db")){hcCompletion = Just model}) silent $ \host ->
        withSessionRunner host $ \runner -> do
            env <- newServerEnv host runner (Just (authTokensFromList [("alice-token", "alice")]))
            testWithApplication (pure (application env{envUI = True})) $ \port -> do
                writeIORef b.bPort port
                k (callAs b "alice-token") runner
  where
    -- Does what the user says: "call TOOL", "ask helper: ...", "activate GROUP", "lua CODE"; else answers.
    model :: OSAgentNode -> LlmCompletion -> IO (LlmResponse, [LlmToolCall])
    model node c = do
        let SystemPrompt said = c.completePrompt
            query = maybe "" (\(UserQuery q _) -> q) c.completeQuery
        modifyIORef' b.bSeen (<> [Request (Base.slug node.osNodeConfig) (Text.strip said) [t.llmName | SystemTool (V1 t) <- c.completeTools] query])
        pure $ case Text.breakOn " " query of
            _ | not (null c.completeToolResponses) -> done
            ("call", name) -> calls (Text.strip name) (Aeson.object [])
            ("ask", rest) -> calls "io_prompt_agent_helper" (Aeson.object ["what" .= Text.strip (Text.drop 1 (snd (Text.breakOn ":" rest)))])
            ("activate", name) -> calls "meta_activate_tool" (Aeson.object ["toolgroup" .= Text.strip name])
            ("lua", code) -> calls "lua_box_execute" (Aeson.object ["script" .= code])
            _ -> done
    done = (LlmResponse (Just "done") Nothing Aeson.Null Nothing, [])
    calls name args =
        ( LlmResponse Nothing Nothing Aeson.Null Nothing
        , [LlmToolCall (Aeson.object ["id" .= ("call_1" :: Text), "type" .= ("function" :: Text), "function" .= Aeson.object ["name" .= (name :: Text), "arguments" .= Text.decodeUtf8 (LByteString.toStrict (Aeson.encode args))]])]
        )

-- | A file written just before a load is not trusted to be unchanged at the next.
settled :: IO ()
settled = threadDelay 200_000

rereadFiles :: Bench -> SessionRunner -> [Text] -> IO ReloadReport
rereadFiles b runner = rereadPaths runner . map (agentFile b)

rereadPaths :: SessionRunner -> [FilePath] -> IO ReloadReport
rereadPaths runner files = rereadAgentFiles runner (Right files) >>= maybe (assertFailure "nothing was read") pure

callAs :: Bench -> Text -> Call
callAs b token method path body = do
    port <- readIORef b.bPort
    req <- Http.parseRequest ("http://127.0.0.1:" <> show port <> Text.unpack path)
    rsp <- Http.httpLbs req{Http.method = method, Http.requestBody = maybe mempty (Http.RequestBodyLBS . Aeson.encode) body, Http.requestHeaders = ("Content-Type", "application/json") : [("Authorization", "Bearer " <> Text.encodeUtf8 token) | not (Text.null token)]} b.bManager
    pure (statusCode (Http.responseStatus rsp), fromMaybe Aeson.Null (Aeson.decode (Http.responseBody rsp)))

-- | Create a session and wait for its first run: its view.
create :: Call -> Text -> Text -> [(Key.Key, Aeson.Value)] -> IO Aeson.Value
create call agent said more = do
    (status, view) <- call "POST" "/v1/sessions?wait=true" (Just (Aeson.object (["agent" .= agent, "prompt" .= said] <> more)))
    assertEqual ("created: " <> show view) 201 status
    pure view

message :: Call -> Aeson.Value -> Text -> IO Aeson.Value
message call view said = do
    (status, answer) <- call "POST" (sessionPath view "/messages?wait=true") (Just (Aeson.object ["prompt" .= said]))
    assertEqual ("accepted: " <> show answer) 200 status
    pure answer

-- | Wait until a session does not run any more.
settle :: Call -> Aeson.Value -> IO ()
settle call view = waitFor "the run ends" $ (`notElem` ["running", ""]) . textField "status" . snd <$> call "GET" (sessionPath view "?wait=true") Nothing

waitFor :: String -> IO Bool -> IO ()
waitFor what ready = go (200 :: Int)
  where
    go n = ready >>= \ok -> unless ok (if n == 0 then assertFailure ("waited for: " <> what) else threadDelay 50_000 >> go (n - 1))

sessionPath :: Aeson.Value -> Text -> Text
sessionPath view rest = "/v1/sessions/" <> textField "session_id" view <> rest

slugs :: Call -> IO [Text]
slugs call = do
    (_, agents) <- call "GET" "/v1/agents" Nothing
    pure $ case agents of
        Aeson.Array v -> map (textField "slug") (toList v)
        _ -> []

field :: Key.Key -> Aeson.Value -> Aeson.Value
field k = \case
    Aeson.Object o -> fromMaybe Aeson.Null (KeyMap.lookup k o)
    _ -> Aeson.Null

textField :: Key.Key -> Aeson.Value -> Text
textField k v = case field k v of
    Aeson.String t -> t
    _ -> ""

arrayField :: Key.Key -> Aeson.Value -> [Aeson.Value]
arrayField k v = case field k v of
    Aeson.Array xs -> toList xs
    _ -> []

shown :: Aeson.Value -> Text
shown = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode

narrowable :: [(Key.Key, Aeson.Value)]
narrowable = ["sessionNarrowing" .= True]

without :: [Text] -> (Key.Key, Aeson.Value)
without names = "narrow" .= Aeson.object ["without_tools" .= names]

prompt :: Text -> (Key.Key, Aeson.Value)
prompt said = "systemPrompt" .= [said]

script :: Text -> Text
script tool = "lua local r = tools.call('" <> tool <> "', {}) return r.output or r.error or 'nothing'"

luaBox :: [Text] -> (Key.Key, Aeson.Value)
luaBox allowed =
    "builtinToolboxes"
        .= [Aeson.object ["tag" .= ("LuaToolbox" :: Text), "contents" .= Aeson.object ["Name" .= ("box" :: Text), "Description" .= ("Lua" :: Text), "MaxMemoryMB" .= (64 :: Int), "MaxExecutionTimeSeconds" .= (20 :: Int), "AllowedTools" .= allowed, "AllowedHosts" .= ([] :: [Text])]]]

mcpServer :: FilePath -> [Text] -> Aeson.Value
mcpServer executable args = Aeson.object ["tag" .= ("McpSimpleBinary" :: Text), "contents" .= Aeson.object ["name" .= ("stub" :: Text), "executable" .= executable, "args" .= args]]

agentFile :: Bench -> Text -> FilePath
agentFile b name = b.bDir </> (Text.unpack name <> ".json")

writeAgent :: Bench -> Text -> [(Key.Key, Aeson.Value)] -> IO ()
writeAgent b slug = writeAgentAs b slug slug

-- | An agent in the file of this name, with the tools @bash_gone@ and @bash_kept@.
writeAgentAs :: Bench -> Text -> Text -> [(Key.Key, Aeson.Value)] -> IO ()
writeAgentAs b name slug fields =
    LByteString.writeFile (agentFile b name) . Aeson.encode $
        Aeson.object ["tag" .= ("OpenAIAgentDescription" :: Text), "contents" .= Aeson.Object (KeyMap.union (KeyMap.fromList fields) base)]
  where
    base =
        KeyMap.fromList
            [ ("slug", Aeson.String slug)
            , ("apiKeyId", "")
            , ("flavor", "OpenAIv1")
            , ("modelUrl", "http://127.0.0.1:1")
            , ("modelName", "mock")
            , ("announce", "a test agent")
            , ("systemPrompt", Aeson.toJSON ["You are " <> slug])
            , ("toolDirectory", "tools")
            , ("mcpServers", Aeson.toJSON ([] :: [Text]))
            , ("toolCallPolicyConfig", Aeson.object ["default" .= Aeson.object ["tag" .= ("runSync" :: Text)], "rules" .= ([] :: [Aeson.Value])])
            ]

-- | A bash tool @bash_NAME@ that leaves a mark when it runs ('ran').
writeTool :: Bench -> String -> IO ()
writeTool b name = do
    createDirectoryIfMissing True (b.bDir </> "tools")
    let tool = b.bDir </> "tools" </> (name <> ".sh")
    writeFile tool $
        unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "  describe) echo '{\"slug\": \"" <> name <> "\", \"description\": \"marks\", \"args\": []}' ;;"
            , "  run) touch '" <> (b.bDir </> ("ran." <> name)) <> "'; echo 'ran " <> name <> "' ;;"
            , "esac"
            ]
    getPermissions tool >>= setPermissions tool . setOwnerExecutable True

ran :: Bench -> String -> IO Bool
ran b name = doesFileExist (b.bDir </> ("ran." <> name))

writeMcpServer :: Bench -> IO ()
writeMcpServer b = do
    let server = b.bDir </> "mcp.py"
    writeFile server mcpScript
    getPermissions server >>= setPermissions server . setOwnerExecutable True

-- | An MCP server with one tool (none, with a second argument), @ping@; it writes its process id to its argument.
mcpScript :: String
mcpScript =
    unlines
        [ "#!/usr/bin/env python3"
        , "import json, os, sys"
        , "open(sys.argv[1], 'w').write(str(os.getpid()))"
        , "def send(rid, result):"
        , "    sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'id': rid, 'result': result}) + '\\n')"
        , "    sys.stdout.flush()"
        , "for line in sys.stdin:"
        , "    if not line.strip(): continue"
        , "    msg = json.loads(line)"
        , "    method, rid = msg.get('method'), msg.get('id')"
        , "    if method == 'initialize':"
        , "        send(rid, {'protocolVersion': '2024-11-05', 'capabilities': {'tools': {}}, 'serverInfo': {'name': 'stub', 'version': '1'}})"
        , "    elif method == 'tools/list':"
        , "        send(rid, {'tools': [{'name': 'ping', 'description': 'pings', 'inputSchema': {'type': 'object'}}][len(sys.argv) - 2:]})"
        , "    elif method == 'tools/call':"
        , "        send(rid, {'content': [{'type': 'text', 'text': 'pong'}]})"
        ]
