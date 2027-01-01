{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What the @system_info@ tool of the system toolbox tells a model is how it
behaves, and it speaks only of what is enabled. When a behaviour changes, its
sentence has to change too.
-}
module SystemToolDescriptionTests (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, withAsync)
import Control.Exception (bracket_)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types ((.=))
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import qualified Data.Time as Time
import qualified Data.UUID as UUID
import Prod.Tracer (silent)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base
import System.Agents.FileSandbox.Predicate (PathPredicate (..))
import System.Agents.Session.Types (SessionId (..), TurnId (..))
import System.Agents.SessionStore (CatalogEntry (..), SessionCatalog (..))
import System.Agents.ToolRegistration (ToolRegistration (..), registerSystemTool)
import System.Agents.ToolSchema (ParamProperty (..), ParamType (..), ToolDescription (..))
import qualified System.Agents.Tools.Base as ToolBase
import System.Agents.Tools.Base (CallResult (..))
import System.Agents.Tools.Context (ToolExecutionContext (..), ToolResult (..), mkMinimalContext)
import qualified System.Agents.Tools.SystemToolbox as System

tests :: TestTree
tests =
    testGroup
        "system_info: description and behaviour agree"
        [ testCase "it starts with the agent file's text and names no capability that is not enabled" $
            forM_ textNeeds $ \cap -> do
                texts <- describedAll =<< box [cap, SystemToolHostname] id
                assertBool (show texts) (any ("About this machine." `Text.isPrefixOf`) (take 1 texts))
                forM_ (filter (/= cap) textNeeds) $ \other ->
                    forM_ texts $ \t -> t `omits` nameOf other
        , testCase "the capability argument lists the enabled ones" $ do
            reg <- registered =<< box [SystemToolUptime, SystemToolDate] id
            [p.propertyType | p <- props reg, p.propertyKey == "capability"] @?= [EnumParamType ["uptime", "date"]]
        , testCase "date has the weekday of the local time" $ do
            b <- box [SystemToolDate] id
            described b >>= (`says` "date has the weekday")
            obj <- resultOf =<< call b "date" []
            local <- text "local" obj
            day <- Time.parseTimeM False Time.defaultTimeLocale "%Y-%m-%d" (Text.unpack (Text.take 10 local)) :: IO Time.Day
            text "weekday" obj >>= (@?= Text.pack (Time.formatTime Time.defaultTimeLocale "%A" day))
        , testCase "env-vars says that variables are left out only when some may be" $ do
            let noteOf r = case r of
                    SystemToolResult _ q -> pure (System.resultNote q)
                    _ -> assertFailure "not a result"
            everything <- box [SystemToolEnvVars] id
            call everything "env-vars" [] >>= noteOf >>= (@?= Nothing)
            some <- box [SystemToolEnvVars] (\d -> d{systemToolboxEnvVarFilter = Just "SYSTEM_TOOL_TEST_A"})
            note <- call some "env-vars" [] >>= noteOf
            maybe "" id note `says` "one that is not in the data can still be set"
            bracket_ (mapM_ (`setEnv` "x") vars) (mapM_ unsetEnv vars) $ do
                obj <- resultOf =<< call some "env-vars" []
                obj @?= KeyMap.fromList ["SYSTEM_TOOL_TEST_A" .= ("x" :: Text)]
        , testCase "attach-file takes the kinds of files it names, and no other" $
            withSystemTempDirectory "attach" $ \dir -> do
                b <- box [SystemToolAttachFile] (\d -> d{systemToolboxFileSandbox = Just (InlineFileSandbox (FileSandboxConfig (DirectoryRecursive dir) Nothing Nothing))})
                described b >>= (`says` "only takes images, audio, video, PDF, and files ending in .json, .xml, .txt, .md or .csv")
                let attach name = do
                        Text.writeFile (dir </> name) "x"
                        call b "attach-file" ["filepath" .= (dir </> name)]
                forM_ ["a.png", "a.mp3", "a.mp4", "a.pdf", "a.json", "a.xml", "a.txt", "a.md", "a.csv"] $ \name ->
                    attach name >>= \r -> case r of
                        BlobToolSuccess{} -> pure ()
                        _ -> assertFailure (name <> " was refused")
                forM_ ["a.yaml", "a.log", "Makefile"] $ \name ->
                    attach name >>= \r -> case r of
                        SystemToolError _ err -> System.queryErrorText err `says` "files of this type cannot be attached"
                        _ -> assertFailure (name <> " was attached")
        , testCase "execute-command tells its limits and how to run what takes longer" $ do
            texts <- Text.unwords <$> (describedAll =<< box [SystemToolExecuteCommand] id)
            mapM_ (texts `says`) ["is stopped after 30 seconds, or after timeout_seconds when you pass it (at most 300)", "from 1 to 300 (default: 30)", System.backgroundExample, "sleep 25; tail build.log"]
            -- the numbers of the agent file
            own <- Text.unwords <$> (describedAll =<< box [SystemToolExecuteCommand] (limits (Just 60) (Just 900)))
            mapM_ (own `says`) ["is stopped after 60 seconds, or after timeout_seconds when you pass it (at most 900)", "from 1 to 900 (default: 60)", "sleep 50; tail build.log"]
            -- nothing to ask for
            fixed <- Text.unwords <$> (describedAll =<< box [SystemToolExecuteCommand] (limits Nothing (Just 30)))
            fixed `says` "is stopped after 30 seconds; start one"
            fixed `omits` "pass more"
        , testCase "timeout_seconds tells what it means for each enabled capability, and for no other" $ do
            let meanings = [(SystemToolExecuteCommand, "For execute-command: how many seconds"), (SystemToolGetToolCallStatus, "For get-tool-call-status: Maximum seconds"), (SystemToolWait, "For wait: maximum seconds")]
                timeoutText caps = do
                    reg <- registered =<< box caps id
                    pure [p.propertyDescription | p <- props reg, p.propertyKey == "timeout_seconds"]
            forM_ meanings $ \(cap, meaning) -> do
                texts <- timeoutText [cap]
                length texts @?= 1
                forM_ texts $ \t -> do
                    t `says` meaning
                    forM_ [other | (c, other) <- meanings, c /= cap] (t `omits`)
            everything <- timeoutText (map fst meanings)
            length everything @?= 1
            forM_ everything $ \t -> mapM_ ((t `says`) . snd) meanings
            timeoutText [SystemToolDate] >>= (@?= [])
        , testCase "the limits an agent file sets, and those it leaves out" $ do
            let limitsOf d m = fmap (both . System.toolboxCommandLimits) <$> System.initializeToolbox silent (limits d m (description [SystemToolExecuteCommand]))
                both (System.CommandLimits d m) = (d, m)
                refused d m part = limitsOf d m >>= either ((`says` part) . Text.pack) (assertFailure . show)
            limitsOf Nothing Nothing >>= (@?= Right (30, 300))
            limitsOf (Just 60) Nothing >>= (@?= Right (60, 300))
            limitsOf (Just 600) Nothing >>= (@?= Right (600, 600))
            limitsOf Nothing (Just 900) >>= (@?= Right (30, 900))
            limitsOf Nothing (Just 10) >>= (@?= Right (10, 10))
            limitsOf (Just 5) (Just 5) >>= (@?= Right (5, 5))
            refused (Just 60) (Just 30) "CommandTimeoutSeconds of the system toolbox (60) must not be more than its MaxCommandTimeoutSeconds (30)"
            refused (Just 0) Nothing "CommandTimeoutSeconds of the system toolbox must be from 1"
            refused Nothing (Just (-1)) "MaxCommandTimeoutSeconds of the system toolbox must be from 1"
            refused Nothing (Just maxBound) "MaxCommandTimeoutSeconds of the system toolbox must be from 1"
        , testCase "an agent file without the limits is read and written as before" $ do
            let old = "{\"Name\":\"s\",\"Description\":\"d\",\"Capabilities\":[\"execute-command\"]}"
                new = "{\"Name\":\"s\",\"Description\":\"d\",\"Capabilities\":[\"execute-command\"],\"CommandTimeoutSeconds\":60,\"MaxCommandTimeoutSeconds\":900}"
                set d = (systemToolboxCommandTimeoutSeconds d, systemToolboxMaxCommandTimeoutSeconds d)
            fmap set (Aeson.eitherDecode old) @?= Right (Nothing, Nothing)
            fmap set (Aeson.eitherDecode new) @?= Right (Just 60, Just 900)
            fmap Aeson.toJSON (Aeson.eitherDecode old :: Either String SystemToolboxDescription) @?= (Aeson.eitherDecode old :: Either String Aeson.Value)
        , testCase "a command runs as long as the call asks for, and the default is the limit without it" $ do
            b <- box [SystemToolExecuteCommand] (limits (Just 1) (Just 20))
            let command = "command" .= ("echo begun; sleep 2; echo ended" :: Text)
            call b "execute-command" [command, "timeout_seconds" .= (15 :: Int)] >>= outputOf >>= (`says` "begun\nended")
            stopped <- call b "execute-command" [command] >>= errorOf
            mapM_ (stopped `says`) ["did not end within 1 second and was stopped", "pass timeout_seconds, at most 20", "takes longer than 20 seconds has to run in the background", "begun"]
            stopped `omits` "ended"
            -- at the most there is, it does not say to ask for more
            fixed <- box [SystemToolExecuteCommand] (limits Nothing (Just 1))
            most <- call fixed "execute-command" [command, "timeout_seconds" .= (1 :: Int)] >>= errorOf
            most `says` "No call can have more time"
            most `omits` "pass timeout_seconds"
        , testCase "a call that asks for too much or too little runs nothing, not even the filter" $
            withSystemTempDirectory "command" $ \dir -> do
                b <- box [SystemToolExecuteCommand] (\d -> (limits Nothing (Just 40) d){systemToolboxCommandFilter = Just ("touch " <> Text.pack dir <> "/asked; echo '{\"acceptance\":\"allowed\"}'")})
                let run :: Aeson.Value -> IO (CallResult ())
                    run n = call b "execute-command" ["command" .= ("touch " <> Text.pack dir <> "/ran"), "timeout_seconds" .= n]
                    nothingRan = mapM (\f -> doesFileExist (dir </> f)) ["asked", "ran"] >>= (@?= [False, False])
                over <- run (Aeson.Number 41) >>= errorOf
                mapM_ (over `says`) ["argument 'timeout_seconds': a command may run for at most 40 seconds here", "was not run", "Ask for 40 or less", System.backgroundExample]
                run (Aeson.Number 0) >>= errorOf >>= (`says` "argument 'timeout_seconds': expected a whole number from 1, but got 0")
                run (Aeson.Number (-5)) >>= errorOf >>= (`says` "expected a whole number from 1, but got a number below 0")
                run (Aeson.String "40") >>= errorOf >>= (`says` "send the number without quotes")
                nothingRan
                -- null is leaving it out
                _ <- run Aeson.Null >>= outputOf
                mapM (\f -> doesFileExist (dir </> f)) ["asked", "ran"] >>= (@?= [True, True])
        , testCase "the filter decides on a call with timeout_seconds too, and its time does not count" $ do
            refusing <- box [SystemToolExecuteCommand] (\d -> d{systemToolboxCommandFilter = Just "echo '{\"acceptance\":\"refused\",\"note\":\"not today\"}'"})
            call refusing "execute-command" ["command" .= ("echo x" :: Text), "timeout_seconds" .= (60 :: Int)] >>= errorOf >>= (`says` "the command was refused: not today")
            slow <- box [SystemToolExecuteCommand] (\d -> (limits (Just 1) Nothing d){systemToolboxCommandFilter = Just "sleep 1.5; echo '{\"acceptance\":\"allowed\"}'"})
            call slow "execute-command" ["command" .= ("echo x" :: Text)] >>= outputOf >>= (`says` "x\n")
        , testCase "a cancelled command is stopped with what it started, in its process group or not" $
            withSystemTempDirectory "command" $ \dir -> do
                b <- box [SystemToolExecuteCommand] id
                let command = "cd " <> Text.pack dir <> "; sleep 47 & echo $! > pid1; timeout 46 sh -c 'echo $$ > pid2; sleep 45; true'; touch end"
                withAsync (call b "execute-command" ["command" .= command, "timeout_seconds" .= (200 :: Int)]) $ \running -> do
                    pids <- eventuallyPids dir ["pid1", "pid2"]
                    cancel running
                    forM_ pids $ \pid -> eventually ("process " <> pid <> " still runs") $ not <$> doesDirectoryExist ("/proc" </> pid)
                doesFileExist (dir </> "end") >>= (@?= False)
        , testCase "what a command runs under timeout(1) is stopped at the limit too" $
            withSystemTempDirectory "command" $ \dir -> do
                r <- System.executeCommandWithin 1 Nothing ("cd " <> Text.pack dir <> "; timeout 46 sh -c 'echo $$ > pid; sleep 45; true'")
                either (\e -> System.queryErrorText e `says` "was stopped") (assertFailure . show) r
                pids <- eventuallyPids dir ["pid"]
                forM_ pids $ \pid -> eventually ("process " <> pid <> " still runs") $ not <$> doesDirectoryExist ("/proc" </> pid)
        , testCase "from a Lua script, a command ends before the script does and says that this is why" $ do
            b <- box [SystemToolExecuteCommand] id
            let within seconds args = do
                    now <- Time.getCurrentTime
                    callIn (\c -> c{ctxDeadline = Just (Time.addUTCTime seconds now)}) b "execute-command" args
                sleeping = "command" .= ("echo begun; sleep 20" :: Text)
            r <- timeout 2000000 (within 2 [sleeping])
            stopped <- maybe (assertFailure "it outlasted the script") errorOf r
            mapM_ (stopped `says`) ["because the Lua script that started it has no time left (its toolbox's MaxExecutionTimeSeconds)", "call it from the model", "begun"]
            tooLong <- within 10.5 [sleeping, "timeout_seconds" .= (60 :: Int)] >>= errorOf
            mapM_ (tooLong `says`) ["is stopped in 10 seconds", "was not run", "Ask for at most 9"]
            within 10.5 ["command" .= ("echo x" :: Text), "timeout_seconds" .= (9 :: Int)] >>= outputOf >>= (`says` "x\n")
            within 0.9 ["command" .= ("echo x" :: Text)] >>= outputOf >>= (`says` "x\n")
        , testCase "a command over the limit is stopped with what it started, and its output is in the error" $
            withSystemTempDirectory "command" $ \dir -> do
                let command = "cd " <> Text.pack dir <> "; echo begun; echo oops >&2; (sleep 30; touch late) & echo $! > pid; sleep 30; touch end"
                r <- timeout 10000000 (System.executeCommandWithin 1 Nothing command)
                case r of
                    Just (Left err) -> do
                        let t = System.queryErrorText err
                        mapM_ (t `says`) ["did not end within 1 second and was stopped", "is not undone", System.backgroundExample, "; tail build.log", "begun", "oops"]
                    other -> assertFailure (show other)
                pid <- Text.strip <$> Text.readFile (dir </> "pid")
                eventually ("process " <> Text.unpack pid <> " still runs") $ not <$> doesDirectoryExist ("/proc" </> Text.unpack pid)
                doesFileExist (dir </> "end") >>= (@?= False)
        , testCase "a command in the background with its output in a file is not waited for and goes on" $
            withSystemTempDirectory "command" $ \dir -> do
                let command = "cd " <> Text.pack dir <> "; (sleep 2; echo end) > build.log 2>&1 &"
                r <- System.executeCommandWithin 1 Nothing command
                fmap System.commandOutputExitCode r @?= Right 0
                eventually "the command did not go on" $ ("end\n" ==) <$> Text.readFile (dir </> "build.log")
        , testCase "a command has nothing to read, and its exit code and outputs are returned" $
            System.executeCommandWithin 10 Nothing "cat; echo out; echo err >&2; exit 3"
                >>= (@?= Right (System.CommandOutput "out\n" "err\n" 3))
        , testCase "search-sessions: most words first, the passage that has them, not the session that asks" $ do
            b <- searching
            texts <- Text.unwords <$> describedAll b
            texts `says` "Finds the other sessions that have at least one of them, those with the most first"
            obj <- resultOf =<< call b "search-sessions" ["query" .= ("Staging, database port?" :: Text)]
            found <- hits obj
            map fst found @?= [sessionId 1, sessionId 2]
            let passage = maybe "" id (lookup (sessionId 1) found)
            passage `says` "the staging database listens on port 5440"
            assertBool (Text.unpack passage) (Text.length passage <= 306)
        , testCase "search-sessions does not find a word of the system prompt" $ do
            b <- searching
            obj <- resultOf =<< call b "search-sessions" ["query" .= ("helpful" :: Text)]
            hits obj >>= (@?= [])
        ]
  where
    textNeeds = [SystemToolDate, SystemToolAttachFile, SystemToolExecuteCommand, SystemToolSearchSessions, SystemToolReadSession, SystemToolListDirectory]
    nameOf cap = case Aeson.toJSON cap of
        Aeson.String name -> name
        other -> error (show other)
    vars = ["SYSTEM_TOOL_TEST_A", "SYSTEM_TOOL_TEST_B"]
    limits d m desc = desc{systemToolboxCommandTimeoutSeconds = d, systemToolboxMaxCommandTimeoutSeconds = m}
    errorOf r = case r of
        SystemToolError _ err -> pure (System.queryErrorText err)
        BlobToolSuccess _ out _ -> assertFailure ("not an error: " <> show out)
        _ -> assertFailure "not an error"
    outputOf r = case r of
        BlobToolSuccess _ out _ -> pure (Text.decodeUtf8 out)
        SystemToolError _ err -> assertFailure (Text.unpack (System.queryErrorText err))
        _ -> assertFailure "not the output of a command"
    eventuallyPids dir names = do
        let readPids = mapM (\n -> doesFileExist (dir </> n) >>= \there -> if there then Text.unpack . Text.strip <$> Text.readFile (dir </> n) else pure "") names
        eventually "the command did not start" (not . any null <$> readPids)
        readPids
    hits obj = case KeyMap.lookup "results" obj of
        Just (Aeson.Array rs) -> sequence [(,) <$> text "sessionId" r <*> text "preview" r | Aeson.Object r <- toList rs]
        other -> assertFailure (show other)

-------------------------------------------------------------------------------

-- | Waits up to 10 seconds.
eventually :: String -> IO Bool -> IO ()
eventually problem check = go (100 :: Int)
  where
    go 0 = assertFailure problem
    go n = check >>= \ok -> unless ok $ threadDelay 100000 >> go (n - 1)

says, omits :: Text -> Text -> IO ()
says t part = assertBool (Text.unpack part <> "\nis not in\n" <> Text.unpack t) (part `Text.isInfixOf` t)
omits t part = assertBool (Text.unpack part <> "\nis in\n" <> Text.unpack t) (not (part `Text.isInfixOf` t))

description :: [SystemToolCapability] -> SystemToolboxDescription
description caps =
    SystemToolboxDescription
        { systemToolboxName = "sys"
        , systemToolboxDescription = "About this machine"
        , systemToolboxCapabilities = caps
        , systemToolboxEnvVarFilter = Nothing
        , systemToolboxActivation = Nothing
        , systemToolboxSessionIntrospectionScope = Nothing
        , systemToolboxSessionIntrospectionMaxResults = Nothing
        , systemToolboxSessionIntrospectionIncludeToolOutputs = Nothing
        , systemToolboxFileSandbox = Nothing
        , systemToolboxCommandFilter = Nothing
        , systemToolboxCommandTimeoutSeconds = Nothing
        , systemToolboxMaxCommandTimeoutSeconds = Nothing
        , systemToolboxShowFileToModel = Nothing
        }

box :: [SystemToolCapability] -> (SystemToolboxDescription -> SystemToolboxDescription) -> IO System.Toolbox
box caps f = either fail pure =<< System.initializeToolbox silent (f (description caps))

registered :: System.Toolbox -> IO ToolRegistration
registered = either fail pure . registerSystemTool

props :: ToolRegistration -> [ParamProperty]
props reg = reg.declareTool.toolDescriptionParamProperties

described :: System.Toolbox -> IO Text
described b = (.declareTool.toolDescriptionText) <$> registered b

-- | The text of the tool, then those of its arguments.
describedAll :: System.Toolbox -> IO [Text]
describedAll b = (\reg -> reg.declareTool.toolDescriptionText : map propertyDescription (props reg)) <$> registered b

call :: System.Toolbox -> Text -> [(Aeson.Key, Aeson.Value)] -> IO (CallResult ())
call = callIn id

callIn :: (ToolExecutionContext -> ToolExecutionContext) -> System.Toolbox -> Text -> [(Aeson.Key, Aeson.Value)] -> IO (CallResult ())
callIn inContext b name args = do
    reg <- registered b
    ToolBase.toolRun reg.innerTool silent (inContext context) (Aeson.object ("capability" .= name : args))
  where
    context = mkMinimalContext (SessionId (uuid 9)) (ConversationId (uuid 9)) (TurnId (uuid 0)) (\_ _ -> pure (ToolResult Aeson.Null 0 "test"))

resultOf :: CallResult () -> IO Aeson.Object
resultOf r = case r of
    SystemToolResult _ q | Aeson.Object o <- System.resultData q -> pure o
    SystemToolError _ err -> assertFailure (Text.unpack (System.queryErrorText err))
    _ -> assertFailure "not a result of the system toolbox"

text :: Aeson.Key -> Aeson.Object -> IO Text
text key obj = case KeyMap.lookup key obj of
    Just (Aeson.String t) -> pure t
    other -> assertFailure (show key <> ": " <> show other)

uuid :: Int -> UUID.UUID
uuid n = UUID.fromWords 0 0 0 (fromIntegral n)

sessionId :: Int -> Text
sessionId = UUID.toText . uuid

-- | A toolbox that searches three sessions, one of them the one that asks.
searching :: IO System.Toolbox
searching = do
    entries <-
        sequence
            [ session 2 ["The staging host is down", "Restart it"]
            , session 1 ["Set up staging", Text.replicate 60 "long talk " <> "settled: the staging database listens on port 5440 " <> Text.replicate 60 "and more ", "Thanks", "You are welcome"]
            , session 9 ["Which port has the staging database?"]
            ]
    let catalog = SessionCatalog{catList = pure entries, catRead = const (pure Nothing)}
        config = (System.defaultSessionIntrospectionConfig catalog){System.introspectionScope = ScopeAll}
    either fail pure =<< System.initializeToolboxWithSessionIntrospection silent (description [SystemToolSearchSessions]) (Just config)
  where
    session n said = do
        decoded <- either fail pure (Aeson.eitherDecode (Aeson.encode (sessionJson n said)))
        pure CatalogEntry{ceConversationId = ConversationId (uuid n), ceUpdatedAt = Nothing, ceSession = Just decoded, ceBusy = False, cePath = Nothing}
    sessionJson n said =
        Aeson.object
            [ "sessionId" .= sessionId n
            , "forkedFromSessionId" .= Aeson.Null
            , "turnId" .= sessionId n
            , "turns" .= reverse (zipWith turn (cycle [True, False]) said)
            ]
    turn user said
        | user = tagged "UserTurn" ["userPrompt" .= ("You are helpful" :: Text), "userTools" .= noValues, "userQuery" .= (said :: Text), "userToolResponses" .= noValues]
        | otherwise = tagged "LlmTurn" ["llmResponse" .= Aeson.object ["responseText" .= said, "responseThinking" .= Aeson.Null, "rawResponse" .= Aeson.object []], "llmToolCalls" .= noValues]
    noValues = [] :: [Aeson.Value]
    tagged :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
    tagged name contents = Aeson.object ["tag" .= name, "contents" .= Aeson.object contents]
