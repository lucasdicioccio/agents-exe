{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The environment a script gets has one entry per name, whatever starts it
(a bash tool in every @process.mode@, with or without a @runtime@, a skill's
script) and whatever reads it: of two entries for one name, a shell reads the
last and Python the first. An @env@-mode argument wins over the inherited
variable, and so do the session's own identifiers.
-}
module ScriptEnvironmentTests (tests) where

import Control.Exception (bracket)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.UUID as UUID
import Prod.Tracer (Tracer (..))
import System.Directory (findExecutable, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import System.Agents.Base (AgentId (..), ConversationId (..))
import System.Agents.Session.Base (SessionId (..), TurnId (..))
import System.Agents.SessionSandbox.Backend (ExecRequest (..), InstanceRef (..), SandboxBackend (..), SandboxHostId (..))
import System.Agents.SessionSandbox.Fake (FakeSandbox (..), fakeSandbox)
import System.Agents.SessionSandbox.Hook (SessionSandboxHook (..))
import System.Agents.SessionSandbox.Manager (insideLaunch)
import System.Agents.ToolRegistration (ToolRegistration (..))
import System.Agents.Tools.Base (CallResult (..), Tool (..))
import qualified System.Agents.Tools.Bash as Bash
import System.Agents.Tools.Context (ToolExecutionContext (..), ToolResult (..), mkMinimalContext)
import System.Agents.Tools.ScriptRuntime (Launch (..), SandboxMechanism (..), ToolRuntimeConfig (..), defaultToolRuntimeConfig, overrideEnvironment)
import System.Agents.Tools.ScriptService (ProcessesCommand (..), defaultServiceOptions, newProcessRegistry, runProcessesCommand, startService)
import System.Agents.Tools.Skills.Toolbox (makeScriptTool)
import System.Agents.Tools.Skills.Types (Skill (..), SkillMetadata (..), SkillName (..))

tests :: TestTree
tests =
    testGroup
        "Script environment"
        $ [ testGroup
            (runner <> ", " <> language)
            [ testCase "an env argument replaces the inherited variable" $
                withScript language describe $ \script -> do
                    out <- run script context (Aeson.object ["home" Aeson..= ("from-the-call" :: Text)])
                    has "home=from-the-call homes=1 " out
            , testCase "an argument the call leaves out keeps the inherited variable" $
                withScript language describe $ \script -> do
                    inherited <- getEnv "HOME"
                    out <- run script context (Aeson.object [])
                    has ("home=" <> Text.pack inherited <> " homes=1 ") out
            , testCase "the session's identifiers replace those of an outer session" $
                withScript language describe $ \script -> withOuterSession $ do
                    out <- run script context{ctxAgentId = Just (AgentId UUID.nil)} (Aeson.object [])
                    has ("session=" <> nil <> " sessions=1 agent=" <> nil <> " ") out
            , testCase "an outer session's identifier is not inherited when this one has none" $
                withScript language describe $ \script -> withOuterSession $ do
                    out <- run script context (Aeson.object [])
                    has ("session=" <> nil <> " sessions=1 agent=unset json=unset") out
            ]
        | language <- ["bash", "python"]
        , (runner, describe, run) <- runners
        ]
        <> [ testCase "under bwrap (skipped without bwrap)" $ do
                    usable <- bwrapUsable
                    if not usable
                        then putStrLn "  (skipped: no usable bwrap)"
                        else mapM_ confined ["bash", "python"]
               , testCase "of two arguments that make one name, the last declared wins" $
                    withScript "bash" (v1 [envArg "HOME", envArg "home"]) $ \script -> do
                        out <- runOneshot defaultToolRuntimeConfig script context (Aeson.object ["home" Aeson..= ("second" :: Text), "HOME" Aeson..= ("first" :: Text)])
                        has "home=second homes=1 " out
               , testCase "a name the inherited environment holds twice is kept once" $
                    overrideEnvironment [("A", "1"), ("B", "2"), ("A", "3")] [("C", Just "4")] @?= [("A", "1"), ("B", "2"), ("C", "4")]
               , testCase "a session sandbox gets what the call sets, also a value equal to the host's" sandboxTest
               , testCase "inside a session sandbox, one entry per name, and the call's variables win" $ do
                    fake <- fakeSandbox (SandboxHostId "here") "default"
                    let backend = fake.fsBackend{sbExec = \_ req -> Launch "exec" req.erArgv req.erEnv req.erWorkdir}
                        l = insideLaunch backend (InstanceRef "fake" fake.fsBackend.sbHost "i") "/work" [("AGENT_SANDBOX", "1"), ("AGENT_SANDBOX_WORKDIR", "/work")] (Launch "/t" ["run"] [("AGENT_SANDBOX", "mine"), ("HOME", "/root")] Nothing)
                    Map.fromList l.launchEnv @?= Map.fromList [("AGENT_SANDBOX", "mine"), ("AGENT_SANDBOX_WORKDIR", "/work"), ("HOME", "/root")]
                    length l.launchEnv @?= 3
               ]
  where
    confined language =
        withScript language (v2 ", \"runtime\": {\"sandbox\": {\"fs\": {\"read\": [], \"write\": []}, \"net\": \"none\"}}") $ \script -> do
            out <- runOneshot defaultToolRuntimeConfig{sandboxMechanism = Just SandboxBwrap} script context (Aeson.object ["home" Aeson..= ("from-the-call" :: Text)])
            has "home=from-the-call homes=1 " out

type Runner = Bash.ScriptDescription -> ToolExecutionContext -> Aeson.Value -> IO Text

-- | Every way a script is started, with the @describe@ document that selects it.
runners :: [(String, String, Runner)]
runners =
    [ ("bash tool", v1 [envArg "home"], runOneshot defaultToolRuntimeConfig)
    , ("bash tool v2", v2 "", runOneshot defaultToolRuntimeConfig)
    , ("bash tool with a runtime", v2 runtime, runOneshot defaultToolRuntimeConfig)
    , ("stream", v2 stream, runOneshot defaultToolRuntimeConfig)
    , ("stream with a runtime", v2 (stream <> runtime), runOneshot defaultToolRuntimeConfig)
    , ("service", v2 service, runService)
    , ("service with a runtime", v2 (service <> runtime), runService)
    , ("script of a skill", v1 [envArg "home"], runSkillScript)
    ]
  where
    runtime = ", \"runtime\": {\"environment\": {\"UNRELATED\": \"x\"}}"
    stream = ", \"process\": {\"mode\": \"stream\", \"output\": {\"framing\": \"lines\"}}"
    service = ", \"process\": {\"mode\": \"service\", \"output\": {\"framing\": \"lines\"}, \"ready\": {\"kind\": \"line\", \"match\": \"homes=\"}}"

runOneshot :: ToolRuntimeConfig -> Runner
runOneshot cfg script ctx args = do
    r <- Bash.runValueWith cfg nullTracer script (Just ctx) args
    either (assertFailure . show) (pure . Text.decodeUtf8) r

runService :: Runner
runService script ctx args = do
    reg <- newProcessRegistry
    started <- startService defaultServiceOptions defaultToolRuntimeConfig reg "bash_t" script ctx args
    pid <- case started of
        Right (Aeson.Object o) | Just (Aeson.String p) <- KeyMap.lookup "process" o -> pure p
        other -> assertFailure ("start failed: " <> show other)
    tailed <- runProcessesCommand reg ctx (ProcessesTail pid 10)
    _ <- runProcessesCommand reg ctx (ProcessesStop pid True)
    either (assertFailure . show) (pure . Text.pack . show) tailed

runSkillScript :: Runner
runSkillScript script ctx args = case makeScriptTool skill script of
    ToolRegistration{innerTool = tool} -> do
        r <- toolRun tool nullTracer ctx args
        case r of
            BlobToolSuccess _ bytes _ -> pure (Text.decodeUtf8 bytes)
            _ -> assertFailure "expected the script's output"
  where
    skill = Skill (SkillMetadata (SkillName "s") "d" Nothing Nothing Map.empty) "" "" [script] []

{- | Nothing of the host's environment goes inside a session sandbox, and what
the call sets does, even when the host holds the same value.
-}
sandboxTest :: Assertion
sandboxTest = do
    inherited <- getEnv "HOME"
    seen <- newIORef Nothing
    let hook =
            SessionSandboxHook
                { sshActive = pure True
                , sshWrap = \l -> do
                    writeIORef seen (Just l.launchEnv)
                    pure (Right (Launch "true" [] [] Nothing))
                , sshExec = \_ -> pure (Left "unused")
                , sshStatus = pure Nothing
                , sshSnapshot = \_ -> pure (Left "unused")
                , sshReadFile = \_ -> pure (Left "unused")
                }
        ctx = context{ctxSessionSandbox = Just hook}
        args = Aeson.object ["home" Aeson..= inherited]
    mapM_
        ( \(runner, describe) -> withScript "bash" describe $ \script -> do
            writeIORef seen Nothing
            _ <- runner script ctx args
            env <- fromMaybe [] <$> readIORef seen
            [v | ("HOME", v) <- env] @?= [inherited]
            [v | ("AGENT_SESSION_ID", v) <- env] @?= [UUID.toString UUID.nil]
            [k | (k, _) <- env, k /= "HOME", k /= "UNRELATED", not ("AGENT_" `isPrefixOf` k)] @?= []
        )
        (map ((,) (runOneshot defaultToolRuntimeConfig)) [v1 [envArg "home"], v2 ", \"runtime\": {\"environment\": {\"UNRELATED\": \"x\"}}", v2 ", \"process\": {\"mode\": \"stream\", \"output\": {\"framing\": \"lines\"}}"] <> [(runSkillScript, v1 [envArg "home"])])

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

envArg :: String -> String
envArg name = "{\"name\": \"" <> name <> "\", \"description\": \"d\", \"type\": \"string\", \"backing_type\": \"string\", \"arity\": \"optional\", \"mode\": \"env\"}"

v1 :: [String] -> String
v1 args = "{\"slug\": \"t\", \"description\": \"d\", \"args\": [" <> foldr1 (\a b -> a <> ", " <> b) args <> "]}"

v2 :: String -> String
v2 more = "{\"protocol\": 2, \"slug\": \"t\", \"description\": \"d\", \"args\": [" <> envArg "home" <> "]" <> more' <> "}"
  where
    more'
        | "\"process\"" `Text.isInfixOf` Text.pack more = more
        | otherwise = ", \"process\": {\"mode\": \"oneshot\", \"output\": {\"framing\": \"lines\"}}" <> more

{- | A script that prints one line: what it reads, and how many entries of each
name it was started with.
-}
withScript :: String -> String -> (Bash.ScriptDescription -> IO ()) -> IO ()
withScript language describe k = do
    python <- findExecutable "python3"
    case (language, python) of
        ("python", Nothing) -> putStrLn "  (skipped: no python3)"
        ("python", Just interpreter) ->
            load
                [ "#!" <> interpreter
                , "import os, sys"
                , "if sys.argv[1] == 'describe':"
                , "    print('''" <> describe <> "''')"
                , "    sys.exit(0)"
                , "entries = open('/proc/self/environ', 'rb').read().split(b'\\0')"
                , "count = lambda name: sum(e.startswith(name + b'=') for e in entries)"
                , "get = lambda name: os.environ.get(name, 'unset')"
                , "print('home=%s homes=%d session=%s sessions=%d agent=%s json=%s' % (get('HOME'), count(b'HOME'), get('AGENT_SESSION_ID'), count(b'AGENT_SESSION_ID'), get('AGENT_AGENT_ID'), get('AGENT_SESSION_JSON')), flush=True)"
                , "sys.stdin.read()"
                ]
        _ ->
            load
                [ "#!/usr/bin/env bash"
                , "if [[ \"$1\" == \"describe\" ]]; then"
                , "  echo '" <> describe <> "'"
                , "  exit 0"
                , "fi"
                , "count() { tr '\\0' '\\n' < /proc/$$/environ | grep -c \"^$1=\"; }"
                , "echo \"home=${HOME-unset} homes=$(count HOME) session=${AGENT_SESSION_ID-unset} sessions=$(count AGENT_SESSION_ID) agent=${AGENT_AGENT_ID-unset} json=${AGENT_SESSION_JSON-unset}\""
                , "cat > /dev/null"
                ]
  where
    load ls = withSystemTempDirectory "script-environment" $ \dir -> do
        let path = dir <> "/t"
        writeFile path (unlines ls)
        perms <- getPermissions path
        setPermissions path (setOwnerExecutable True perms)
        r <- Bash.loadScriptWith defaultToolRuntimeConfig{sandboxMechanism = Just SandboxBwrap} nullTracer path
        either (assertFailure . ("failed to load fixture: " <>) . show) k r

-- | As under a tool of another session that starts agents-exe.
withOuterSession :: IO a -> IO a
withOuterSession act = foldr with act ["AGENT_SESSION_ID", "AGENT_AGENT_ID", "AGENT_SESSION_JSON"]
  where
    with name inner = bracket (lookupEnv name <* setEnv name "outer") (maybe (unsetEnv name) (setEnv name)) (const inner)

has :: Text -> Text -> Assertion
has expected out = assertBool (Text.unpack ("expected " <> expected <> " in: " <> out)) (expected `Text.isInfixOf` out)

nil :: Text
nil = UUID.toText UUID.nil

context :: ToolExecutionContext
context = mkMinimalContext (SessionId UUID.nil) (ConversationId UUID.nil) (TurnId UUID.nil) (\_ _ -> pure (ToolResult Aeson.Null 0 ""))

bwrapUsable :: IO Bool
bwrapUsable =
    findExecutable "bwrap" >>= \found -> case found of
        Nothing -> pure False
        Just _ -> (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "bwrap" ["--ro-bind", "/", "/", "true"] ""

nullTracer :: Tracer IO a
nullTracer = Tracer (\_ -> pure ())
