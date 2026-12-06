{-# LANGUAGE ScopedTypeVariables #-}

{- | agq's projectz task source: a stateless runner over a projectz project's
pinned plan, its tags and @take@.

agq keeps no queue here. Each round it reads the pinned plan, picks the first
unblocked feature tagged @agq:<label>@ (and its @repo:<x>@ tag), mints a
child key for that one take, takes it, runs the usual pipeline (worktree,
hooks, agents-exe, PR) and ends with @finish --pr@ or @release --failed@.
Every projectz call goes through the @projectz@ CLI, with the key in the
CLI's environment only: the agent and the hooks never see it.

Design record: the projectz spec "agq on projectz" (feature 8ec79c35).
-}
module Agq.Projectz (
    cmdProjectzNext,
    cmdProjectzProcess,
) where

import Agq.Commands (ExecEnv (..), ExecOutcome (..), detectBaseBranch, runTaskPipeline)
import Agq.Config (AgqConfig (..), ProjectzConfig (..))
import Agq.DB (Task (..), TaskSource (..), TaskStatus (..))
import Agq.Projectz.Plan

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (
    XdgDirectory (XdgState),
    createDirectoryIfMissing,
    doesFileExist,
    getCurrentDirectory,
    getXdgDirectory,
    removeFile,
 )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..), die, exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.Unistd (getSystemID, nodeName)
import System.Process

-- ---------------------------------------------------------------------------
-- Context
-- ---------------------------------------------------------------------------

data Ctx = Ctx
    { ctxCfg :: AgqConfig
    , ctxPz :: ProjectzConfig
    , ctxCli :: FilePath
    , ctxRootToken :: Text
    , ctxLabels :: [Text]
    , ctxRuntimeDir :: FilePath
    }

loadCtx :: AgqConfig -> IO Ctx
loadCtx cfg = case projectz cfg of
    Nothing -> die "agq: no \"projectz\" block in the config (see README, \"projectz task source\")"
    Just pzc -> do
        exists <- doesFileExist (pzKeyFile pzc)
        unless exists $ die $ "agq: projectz keyFile not found: " <> pzKeyFile pzc
        tok <- Text.strip <$> Text.readFile (pzKeyFile pzc)
        when (Text.null tok) $ die $ "agq: projectz keyFile is empty: " <> pzKeyFile pzc
        rt <- maybe (getXdgDirectory XdgState ("agq" </> "keys")) return (pzRuntimeDir pzc)
        createDirectoryIfMissing True rt
        setFileMode rt 0o700
        pure
            Ctx
                { ctxCfg = cfg
                , ctxPz = pzc
                , ctxCli = maybe "projectz" id (pzCli pzc)
                , ctxRootToken = tok
                , ctxLabels = maybe (filter (/= "default") (Map.keys (projects cfg))) id (pzLabels pzc)
                , ctxRuntimeDir = rt
                }

{- | The environment of a projectz CLI call made with this token: agq's own,
without any PROJECTZ_* it was started with, plus the token, the project and
the base URL, and PROJECTZ_SUBAGENT=1 so the CLI never reads a registry.
-}
pzEnvFor :: Ctx -> Text -> IO [(String, String)]
pzEnvFor ctx tok = do
    base <- getEnvironment
    pure $
        [kv | kv@(k, _) <- base, not ("PROJECTZ_" `isPrefixOf` k)]
            <> [ ("PROJECTZ_SUBAGENT", "1")
               , ("PROJECTZ_TOKEN", Text.unpack tok)
               , ("PROJECTZ_PROJECT", Text.unpack (pzProject (ctxPz ctx)))
               , ("PROJECTZ_BASE_URL", Text.unpack (pzBaseUrl (ctxPz ctx)))
               ]

-- | Run the projectz CLI with a token, feeding @input@ on stdin.
pz :: Ctx -> Text -> [String] -> Text -> IO (ExitCode, Text, Text)
pz ctx tok args input = do
    env' <- pzEnvFor ctx tok
    (ec, out, err) <-
        readCreateProcessWithExitCode
            ((proc (ctxCli ctx) args){env = Just env'})
            (Text.unpack input)
    pure (ec, Text.pack out, Text.pack err)

-- | Like 'pz', but logs a failure.
pzLogged :: Ctx -> Text -> [String] -> Text -> IO (ExitCode, Text, Text)
pzLogged ctx tok args input = do
    r@(ec, _, err) <- pz ctx tok args input
    when (ec /= ExitSuccess) $
        hPutStrLn stderr $ "[agq] projectz " <> unwords (take 2 args) <> " failed (" <> show ec <> "): " <> Text.unpack (Text.strip err)
    pure r

pzJson :: Ctx -> Text -> [String] -> IO (Either String Aeson.Value)
pzJson ctx tok args = do
    (ec, out, err) <- pz ctx tok args ""
    pure $
        if ec /= ExitSuccess
            then Left ("projectz " <> unwords args <> ": " <> Text.unpack (Text.strip err))
            else Aeson.eitherDecode (LBS.fromStrict (TE.encodeUtf8 out))

{- | @GET /projects/:id/features[?tag=<repoTag>]@, with the root key. The CLI
has no listing that carries the features' tags, so this one read goes
through curl; the key is passed in curl's config on stdin, never on argv.
-}
fetchFeatures :: Ctx -> IO (Either String Aeson.Value)
fetchFeatures ctx = do
    let p = ctxPz ctx
        query = maybe "" (\t -> "?tag=" <> urlEncode t) (pzRepoTag p)
        url = Text.dropWhileEnd (== '/') (pzBaseUrl p) <> "/projects/" <> pzProject p <> "/features" <> query
        config =
            Text.unlines
                [ "silent"
                , "show-error"
                , "fail"
                , "header = \"Authorization: Bearer " <> ctxRootToken ctx <> "\""
                , "url = \"" <> url <> "\""
                ]
    (ec, out, err) <- readCreateProcessWithExitCode (proc "curl" ["--config", "-"]) (Text.unpack config)
    pure $
        if ec /= ExitSuccess
            then Left ("GET /features: " <> err)
            else Aeson.eitherDecode (LBS.fromStrict (TE.encodeUtf8 (Text.pack out)))
  where
    urlEncode = Text.concatMap enc
    enc c
        | isAlphaNum c || c `elem` ("-_.~:" :: String) = Text.singleton c
        | otherwise = Text.pack (concatMap (\b -> '%' : hex2 b) (LBS.unpack (LBS.fromStrict (TE.encodeUtf8 (Text.singleton c)))))
    hex2 b = let (h, l) = fromIntegral b `divMod` (16 :: Int) in [digit h, digit l]
    digit d = "0123456789ABCDEF" !! d

-- | Read the plan and the features, and judge every card.
survey :: Ctx -> Set Text -> IO (Either String [(PlanCard, Verdict)])
survey ctx refused = do
    eov <- pzJson ctx (ctxRootToken ctx) ["overview"]
    efs <- fetchFeatures ctx
    pure $ do
        cards <- eov >>= parseOverviewCards
        fs <- efs >>= parseFeatures
        pure (judgeCards (ctxLabels ctx) (pzRepoTag (ctxPz ctx)) refused fs cards)

-- ---------------------------------------------------------------------------
-- agq projectz-next
-- ---------------------------------------------------------------------------

-- | Print what agq would take next, and why the open cards are skipped.
cmdProjectzNext :: AgqConfig -> IO ()
cmdProjectzNext cfg = do
    ctx <- loadCtx cfg
    putStrLn $ "Labels: " <> Text.unpack (Text.intercalate ", " (map labelTag (ctxLabels ctx))) <> maybe "" (\t -> "; repo tag: " <> Text.unpack t) (pzRepoTag (ctxPz ctx))
    r <- survey ctx Set.empty
    case r of
        Left err -> die $ "agq: " <> err
        Right judged -> do
            forM_ judged $ \(c, v) ->
                unless (v `elem` [SkipVirtual, SkipDone]) $
                    putStrLn $
                        Text.unpack (Text.take 8 (cardId c)) <> "  " <> padR 34 (Text.unpack (verdictText v)) <> "  " <> Text.unpack (cardName c)
            putStrLn ""
            case firstEligible judged of
                Nothing -> putStrLn "Next: nothing eligible."
                Just (c, lbl, _) -> putStrLn $ "Next: " <> Text.unpack (cardId c) <> " (" <> Text.unpack lbl <> ") " <> Text.unpack (cardName c)
  where
    padR n s = take n (s <> replicate n ' ')

-- ---------------------------------------------------------------------------
-- agq projectz-process
-- ---------------------------------------------------------------------------

data TakeResult
    = -- | The take was refused (409: raced, a lock resource at its cap, …).
      TakeRefused
    | -- | A 429 on take, or a seconds budget that waiting won't refill: stop.
      TakeBudgetSpent Text
    | -- | The take ran, whatever its outcome.
      TakeRan

{- | Take and run features from the pinned plan, one at a time, until nothing
is eligible (or, with @--loop@, forever, sleeping @pollSeconds@ between
empty rounds). A 429 on take stops the loop.
-}
cmdProjectzProcess :: AgqConfig -> Bool -> IO ()
cmdProjectzProcess cfg loop = do
    ctx <- loadCtx cfg
    go ctx Set.empty
  where
    go ctx seen = do
        r <- survey ctx seen
        case r of
            Left err -> do
                hPutStrLn stderr $ "[agq] cannot read the plan: " <> err
                idle ctx
            Right judged -> case firstEligible judged of
                Nothing -> do
                    putStrLn "[agq] Nothing eligible in the pinned plan."
                    idle ctx
                Just (c, lbl, fi) -> do
                    res <- runTake ctx c lbl fi
                    case res of
                        TakeBudgetSpent why -> do
                            putStrLn $ "[agq] Stopping: " <> Text.unpack why
                            exitWith (ExitFailure 75)
                        -- A feature is tried at most once per round, so a
                        -- failing one doesn't spin; the next round re-reads
                        -- the plan (withheldFromYou stops it for good).
                        _ -> go ctx (Set.insert (cardId c) seen)
    idle ctx
        | loop = do
            threadDelay (pollSeconds cfg * 1000000)
            go ctx Set.empty
        | otherwise = return ()

runTake :: Ctx -> PlanCard -> Text -> FeatureInfo -> IO TakeResult
runTake ctx card lbl fi = do
    let fid = cardId card
        root = ctxRootToken ctx
    pid <- getProcessID
    now <- (round :: Double -> Integer) . realToFrac <$> getPOSIXTime
    let slug = "agq/" <> Text.unpack lbl <> "/" <> Text.unpack (Text.take 8 fid) <> "-" <> show pid <> "-" <> show now
        keyFile = ctxRuntimeDir ctx </> map (\ch -> if ch == '/' then '_' else ch) slug <> ".key"
    putStrLn $ "[agq] Picked " <> Text.unpack fid <> " (" <> Text.unpack lbl <> "): " <> Text.unpack (cardName card)
    (ecMint, _, _) <-
        pzLogged ctx root ["mint-robot", slug, "--read", "--claim", "--mutate", "--expires-in-days", "1", "--key-file", keyFile] ""
    if ecMint /= ExitSuccess
        then pure TakeRefused
        else do
            child <- Text.strip <$> Text.readFile keyFile
            withChild child `finally` do
                void $ pzLogged ctx root ["robots", "revoke", slug] ""
                exists <- doesFileExist keyFile
                when exists $ removeFile keyFile
  where
    withChild child = do
        let fid = cardId card
        (ecTake, _, errTake) <- pz ctx child ["take", Text.unpack fid] ""
        if ecTake /= ExitSuccess
            then
                if "429" `Text.isInfixOf` errTake
                    then pure (TakeBudgetSpent ("take refused: " <> Text.strip errTake))
                    else do
                        putStrLn $ "[agq] Take refused: " <> Text.unpack (Text.strip errTake)
                        pure TakeRefused
            else runTaken child (Text.strip errTake)

    runTaken child briefingFromTake = do
        let fid = cardId card
            cfg = ctxCfg ctx
            name = taskNameFor fid
        repoRoot <- getCurrentDirectory
        host <- nodeName <$> getSystemID
        let agentCfg = maybe "task-agent.json" id (Map.lookup lbl (agents cfg) <> Map.lookup "default" (agents cfg))
            worktree = repoRoot </> Text.unpack name
        void $
            pzLogged
                ctx
                child
                ["notes", "post", "--entity-type", "feature", "--entity-id", Text.unpack fid, "--status", "doing", "--markdown-file", "-"]
                ( "Taken by agq (label `" <> lbl <> "`, agent `" <> agentCfg <> "`), worktree `"
                    <> Text.pack host
                    <> ":"
                    <> Text.pack worktree
                    <> "`."
                )
        result <- try $ do
            eNotes <- pzJson ctx child ["notes", "list", "--entity", Text.unpack fid]
            notes <- either (\e -> hPutStrLn stderr ("[agq] cannot read notes: " <> e) >> pure []) pure (eNotes >>= parseNotes)
            (ecBrief, briefOut, _) <- pz ctx child ["brief", Text.unpack fid] ""
            let briefing
                    | ecBrief == ExitSuccess = Just briefOut
                    | Text.null briefingFromTake = Nothing
                    | otherwise = Just briefingFromTake
                prompt = buildPrompt fid (cardName card) notes briefing
                instr = taskDir cfg </> Text.unpack fid <> ".md"
                failures = length [n | n <- notes, "take-failed" `elem` noteTags n]
            createDirectoryIfMissing True (taskDir cfg)
            Text.writeFile instr prompt
            base <- maybe (detectBaseBranch cfg) pure (fiBaseBranch fi)
            let task =
                    Task
                        { taskId = 0
                        , taskName = name
                        , taskLabel = lbl
                        , taskSource = SourceProjectz fid
                        , taskStatus = Running
                        , taskInstructionFile = instr
                        , taskBaseBranch = base
                        , taskIsFinal = False
                        , -- distinct per attempt, so a retry's branch never collides
                          taskTriesRemaining = failures
                        }
            childEnv <- pzEnvFor ctx child
            runTaskPipeline cfg (meteredEnv ctx fid childEnv) task
        case result of
            Left (e :: SomeException) -> failTake child ("agq raised an exception while running the take:\n\n```\n" <> Text.pack (show e) <> "\n```")
            Right outcome -> settle child host outcome

    settle child host outcome = do
        let fid = cardId card
            where_ = " on `" <> Text.pack host <> "`, worktree `" <> taskNameFor fid <> "`"
        case outcome of
            ExecOpenedPr url branch sha -> do
                putStrLn $ "[agq] PR opened: " <> Text.unpack url
                void $ pzLogged ctx child ["finish", Text.unpack fid, "--pr", Text.unpack url, "--branch", branch, "--commit", Text.unpack sha] ""
                pure TakeRan
            ExecAgentFailed (ExitFailure code) _
                | code == 69 || code == 75 -> do
                    -- projectz run refused the seconds budget: not a failure of the feature
                    void $
                        pzLogged
                            ctx
                            child
                            ["notes", "post", "--entity-type", "feature", "--entity-id", Text.unpack fid, "--markdown-file", "-"]
                            ("agq stopped this take: `projectz run` refused the robot's seconds budget (exit " <> Text.pack (show code) <> ")" <> where_ <> ". Released, not counted as a failed take.")
                    void $ pzLogged ctx child ["release", Text.unpack fid] ""
                    pure $
                        if code == 69
                            then TakeBudgetSpent "projectz run refused the seconds budget (exit 69)"
                            else TakeRan
            ExecAgentFailed ec err ->
                failTake child $
                    "agents-exe failed (" <> Text.pack (show ec) <> ")" <> where_ <> ". Last lines of its stderr:\n\n```\n" <> tailLines 100 err <> "```"
            ExecWorktreeFailed -> failTake child ("agq could not create the worktree" <> where_ <> ".")
            ExecNoChanges -> failTake child ("The agent finished without changing anything" <> where_ <> ".")
            ExecPublishFailed why -> failTake child ("agq could not publish the work" <> where_ <> ":\n\n```\n" <> tailLines 40 why <> "\n```")
            ExecPushedToPr -> failTake child "agq pushed to an existing PR, which a projectz take never does."

    failTake child body = do
        putStrLn $ "[agq] Take failed: " <> Text.unpack (Text.takeWhile (/= '\n') body)
        void $ pzLogged ctx child ["release", Text.unpack (cardId card), "--failed", "--markdown-file", "-"] body
        pure TakeRan

{- | Run hooks and agents-exe through @projectz run --feature <id>@, which
charges their seconds to the take's child key, and strip every PROJECTZ_*
variable before the command itself starts: the agent gets no key.
-}
meteredEnv :: Ctx -> Text -> [(String, String)] -> ExecEnv
meteredEnv ctx fid childEnv =
    ExecEnv
        { envRun = \dir cmd args -> do
            let p = (wrapped cmd args){cwd = Just dir, env = Just childEnv, std_in = NoStream}
            (_, _, _, ph) <- createProcess p
            waitForProcess ph
        , envRunBoth = \dir cmd args -> do
            let p = (wrapped cmd args){cwd = Just dir, env = Just childEnv, std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe}
            (_, mout, merr, ph) <- createProcess p
            -- read both pipes at once, so a chatty stderr can't block stdout
            (out, err) <- concurrently (readAll mout) (readAll merr)
            ec <- waitForProcess ph
            pure (ec, out, err)
        }
  where
    readAll = maybe (pure "") (fmap (TE.decodeUtf8With lenientDecode) . BS.hGetContents)
    wrapped cmd args =
        proc
            (ctxCli ctx)
            ( ["run", "--feature", Text.unpack fid, "--", "env"]
                <> concat [["-u", k] | k <- ["PROJECTZ_TOKEN", "PROJECTZ_SUBAGENT", "PROJECTZ_PROJECT", "PROJECTZ_BASE_URL"]]
                <> (cmd : args)
            )
