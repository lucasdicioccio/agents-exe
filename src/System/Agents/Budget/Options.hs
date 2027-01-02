{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The process's buckette options (@todos/buckette-integration.md@ §2.3),
shared by @agents-exe@ and @agents-server@ so both accept the same names,
and the setup that turns them, with the @buckette@ block of
@agents-exe.cfg.json@, into the process's 'BudgetSetting'.
-}
module System.Agents.Budget.Options (
    parseBudgetFlags,
    parseOwnerBudgets,
    parseOwnerBudget,
    setupBudget,
    shutdownBudget,

    -- * @agents-exe budget@
    BudgetCommand (..),
    parseBudgetCommand,
    runBudgetInit,
    runBudgetStatus,
) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encode.Pretty as AesonPretty
import qualified Data.ByteString.Lazy.Char8 as LByteString
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (stderr)
import Data.Text (Text)
import Options.Applicative
import Prod.Tracer (Tracer, runTracer)

import System.Agents.Budget.Fleet
import System.Agents.Budget.Http (HttpLedgerConfig (..), newHttpLedger)
import System.Agents.Budget.Ledger (ledgerErrorText)
import System.Agents.Budget.Run
import System.Agents.Budget.Session (BudgetDefaults (..), setBudgetDefaults)
import System.Agents.Budget.Trace (BudgetTrace)
import qualified System.Agents.Budget.Trace as Trace
import System.Agents.Budget.Types
import System.Agents.Tools.Secrets (resolveSecretSource)

{- | Nothing is configured by default: without a URL and a key (here or in
the @buckette@ block) no budget code runs, and an agent with a @budget@
does not load unless @--no-budget@ is given.
-}
parseBudgetFlags :: Parser BudgetFlags
parseBudgetFlags =
    BudgetFlags
        <$> optional (strOption (long "buckette-url" <> metavar "URL" <> help "The buckette tenant's URL (overrides buckette.url)"))
        <*> optional (strOption (long "buckette-key" <> metavar "KEY-ID" <> help "The id of the buckette key in the --api-keys file (overrides buckette.key)"))
        <*> optional (strOption (long "budget-bucket" <> metavar "BUCKET" <> help "The default bucket of agents whose budget names none"))
        <*> optional (strOption (long "budget-class" <> metavar "CLASS" <> help "The process's buckette class"))
        <*> optional (option (eitherReader unreachable) (long "budget-on-unreachable" <> metavar "open|closed" <> help "What runs do when buckette cannot be reached"))
        <*> switch (long "budget-dry-run" <> help "Check and report budgets but reserve nothing and refuse nothing; traces what would have been refused")
        <*> switch (long "no-budget" <> help "Run agents with a budget without it (nothing is reported or reserved)")
        <*> many (option (eitherReader agentClass') (long "agent-class" <> metavar "SLUG=CLASS" <> help "The buckette class of one agent; repeatable"))
        <*> pure []
  where
    unreachable :: String -> Either String Unreachable
    unreachable "open" = Right UnreachableOpen
    unreachable "closed" = Right UnreachableClosed
    unreachable other = Left ("expected open or closed, got " <> other)
    agentClass' :: String -> Either String (Text, Text)
    agentClass' s = case break (== '=') s of
        (slug@(_ : _), '=' : cls@(_ : _)) -> Right (Text.pack slug, Text.pack cls)
        _ -> Left "expected SLUG=CLASS"

{- | @--owner-budget OWNER=BUCKET[:CLASS]@ (§2.2, slice 13), repeatable:
@agents-server@ only, and only with @--auth-tokens@ (owners must be told
apart). An owner's sessions spend from that bucket, as that class.
-}
parseOwnerBudgets :: Parser [(Text, OwnerBudget)]
parseOwnerBudgets =
    many
        ( option
            (eitherReader parseOwnerBudget)
            (long "owner-budget" <> metavar "OWNER=BUCKET[:CLASS]" <> help "This owner's sessions spend from BUCKET (as CLASS); repeatable (needs --auth-tokens and buckette)")
        )

parseOwnerBudget :: String -> Either String (Text, OwnerBudget)
parseOwnerBudget s = case break (== '=') s of
    (owner@(_ : _), '=' : rest@(_ : _)) -> case break (== ':') rest of
        (bucket@(_ : _), "") -> Right (Text.pack owner, OwnerBudget (Text.pack bucket) Nothing)
        (bucket@(_ : _), ':' : cls@(_ : _)) -> Right (Text.pack owner, OwnerBudget (Text.pack bucket) (Just (Text.pack cls)))
        _ -> Left "expected OWNER=BUCKET[:CLASS]"
    _ -> Left "expected OWNER=BUCKET[:CLASS]"

{- | Set the process's 'BudgetSetting' from the @buckette@ block and the
flags; the errors if they do not make a configuration. @--no-budget@ wins
(and is traced); a configuration without both a URL and a key is 'BudgetOff'.
Call before any agent is loaded.
-}
setupBudget :: FilePath -> Maybe BucketteConfig -> BudgetFlags -> Tracer IO BudgetTrace -> IO (Either [Text] ())
setupBudget apiKeysFile fileCfg flags tracer = do
  -- What holds for the budgets sessions bring too.
  let asked = mergeBucketteConfig fileCfg flags
  setBudgetDefaults (BudgetDefaults tracer flags.bfDryRun asked.bkOnUnreachable asked.bkTimeoutMs asked.bkRetries)
  setUp
 where
  setUp
    | flags.bfNoBudget = do
        setBudgetSetting BudgetDisabled
        runTracer tracer Trace.BudgetDisabled
        pure (Right ())
    | otherwise = do
        let cfg = mergeBucketteConfig fileCfg flags
        case validateBucketteConfig cfg of
            errs@(_ : _) -> pure (Left errs)
            [] -> case (cfg.bkUrl, cfg.bkKey) of
                (Nothing, Nothing) -> do
                    setBudgetSetting BudgetOff
                    pure (Right ())
                (Nothing, Just _) -> pure (Left ["buckette: a key without a url (buckette.url or --buckette-url)"])
                (Just _, Nothing) -> pure (Left ["buckette: a url without a key (buckette.key or --buckette-key)"])
                (Just url, Just src) ->
                    resolveSecretSource apiKeysFile src >>= \r -> case r of
                        Left _ -> pure (Left ["buckette.key: the key could not be read from its source"])
                        Right key -> do
                            ledger <-
                                newHttpLedger
                                    HttpLedgerConfig
                                        { hlUrl = Text.dropWhileEnd (== '/') url
                                        , hlKey = Text.strip key
                                        , hlTimeoutMs = maybe 5000 id cfg.bkTimeoutMs
                                        , hlRetries = maybe 2 id cfg.bkRetries
                                        }
                            env <- newBudgetEnv ledger cfg flags.bfDryRun tracer
                            setBudgetSetting (BudgetOn env)
                            pure (Right ())

-- | Send what is left to report before the process exits (a few seconds at most).
shutdownBudget :: IO ()
shutdownBudget = getBudgetEnv >>= maybe (pure ()) (\env -> flushReporter env 5)

-------------------------------------------------------------------------------
-- agents-exe budget
-------------------------------------------------------------------------------

{- | @agents-exe budget status|init@ (@todos/buckette-integration.md@ §9 and
§2.4, slices 13 and 15).
-}
data BudgetCommand
    = BudgetStatus Bool
    -- ^ @--json@
    | BudgetInit FilePath String Text Bool
    -- ^ The spec file, the environment variable holding the admin key, the id to store the run-time key under, and whether to mint it.

parseBudgetCommand :: Parser BudgetCommand
parseBudgetCommand =
    hsubparser
        ( command "status" (info (BudgetStatus <$> switch (long "json" <> help "Print the status as JSON")) (progDesc "Show the configured bucket: balances, holds, open reservations, pacing, use by agent and by class (read only)"))
            <> command
                "init"
                ( info
                    ( BudgetInit
                        <$> strOption (long "spec" <> metavar "FILE" <> help "The fleet's bucket, classes and key, as JSON (see documentation/budgets.md)")
                        <*> strOption (long "admin-key-env" <> metavar "VAR" <> help "The environment variable holding a buckette admin key (never printed nor stored)")
                        <*> strOption (long "key-id" <> metavar "ID" <> value "buckette" <> showDefault <> help "The id to store the minted run-time key under, in the --api-keys file")
                        <*> (not <$> switch (long "no-key" <> help "Set up the bucket and its classes only"))
                    )
                    (progDesc "Set up the fleet's bucket, its classes and the run-time key from an admin key")
                )
        )

{- | @budget status@: with the process's buckette configuration, read only.
Exit 2 when buckette is not configured or the bucket cannot be read.
-}
runBudgetStatus :: Bool -> IO ExitCode
runBudgetStatus asJson =
    getBudgetEnv >>= \case
        Nothing -> Text.hPutStrLn stderr "budget status: buckette is not configured (buckette.url and buckette.key, or --buckette-url and --buckette-key)" >> pure (ExitFailure 2)
        Just env -> case env.beBucket of
            Nothing -> Text.hPutStrLn stderr "budget status: no bucket (buckette.bucket or --budget-bucket)" >> pure (ExitFailure 2)
            Just b ->
                budgetStatus env.beLedger b >>= \case
                    Left e -> Text.hPutStrLn stderr ("budget status: " <> ledgerErrorText e) >> pure (ExitFailure 2)
                    Right v -> do
                        if asJson then LByteString.putStrLn (AesonPretty.encodePretty v) else Text.putStr (renderStatus v)
                        pure ExitSuccess

{- | @budget init@: needs the tenant's URL (@buckette.url@ or
@--buckette-url@) and an admin key in the environment; the minted key goes
to the @--api-keys@ file only.
-}
runBudgetInit :: FilePath -> Maybe BucketteConfig -> BudgetFlags -> FilePath -> String -> Text -> Bool -> IO ExitCode
runBudgetInit apiKeysFile fileCfg flags specPath keyVar keyId mint = do
    let cfg = mergeBucketteConfig fileCfg flags
    spec <-
        try (Aeson.eitherDecodeFileStrict specPath) >>= \case
            Left (e :: IOException) -> pure (Left (show e))
            Right r -> pure r
    adminKey <- lookupEnv keyVar
    case (cfg.bkUrl, spec, adminKey) of
        (Nothing, _, _) -> failWith "no buckette url (buckette.url or --buckette-url)"
        (_, Left e, _) -> failWith (Text.pack specPath <> ": " <> Text.pack e)
        (_, _, Nothing) -> failWith ("the environment variable " <> Text.pack keyVar <> " is not set")
        (Just url, Right s, Just key) -> do
            ledger <- newHttpLedger HttpLedgerConfig{hlUrl = Text.dropWhileEnd (== '/') url, hlKey = Text.strip (Text.pack key), hlTimeoutMs = 10000, hlRetries = 1}
            budgetInit ledger s mint >>= \case
                Left e -> failWith e
                Right r -> do
                    stored <- case r.irKey of
                        Nothing -> pure (Right ())
                        Just k -> storeApiKey apiKeysFile keyId k
                    case stored of
                        Left e -> failWith ("the key was minted but could not be stored: " <> e)
                        Right () -> do
                            Text.putStrLn ("bucket " <> r.irBucket <> (if null r.irClasses then "" else ", classes " <> Text.intercalate ", " r.irClasses))
                            case r.irKey of
                                Nothing -> pure ()
                                Just _ -> Text.putStrLn ("run-time key stored in " <> Text.pack apiKeysFile <> " as " <> keyId)
                            Text.putStrLn ("next: \"buckette\": {\"url\": \"" <> url <> "\", \"key\": {\"tag\": \"ApiKey\", \"contents\": \"" <> keyId <> "\"}, \"bucket\": \"" <> r.irBucket <> "\"}")
                            pure ExitSuccess
  where
    failWith e = Text.hPutStrLn stderr ("budget init: " <> e) >> pure (ExitFailure 2)
