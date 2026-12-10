{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (SomeException, displayException, finally, try)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Control.Monad (when)
import Data.Maybe (fromMaybe, isNothing)
import Prod.Tracer (Tracer (..))
import Options.Applicative
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import AgentsServer.Log (logLine, newHandleLogger)
import AgentsServer.Server (ServerOptions (..), agentsServerOptions, runServer)
import System.Agents.Budget.Options (parseBudgetFlags, parseOwnerBudgets, setupBudget, shutdownBudget)
import System.Agents.Budget.Types (BudgetFlags (..))
import System.Agents.Budget.Trace (budgetTraceEvent)
import qualified System.Agents.Tools.Landlock as Landlock
import qualified System.Agents.Tools.ScriptRuntime as ScriptRuntime

main :: IO ()
main = do
    -- Started as the Landlock launcher of a sandboxed bash tool (under
    -- --sandbox landlock the tool is started by re-executing this binary):
    -- confine and exec it, never returning.
    Landlock.landlockLauncherHook
    ((opts, toolRuntime), (budgetFlags0, ownerBudgets)) <-
        execParser $ info (((,) <$> agentsServerOptions <*> ((,) <$> parseBudgetFlags <*> parseOwnerBudgets)) <**> helper) (fullDesc <> progDesc "Serve agents over HTTP, with sessions stored in SQLite")
    -- @todos/buckette-integration.md@ §2.2 (slice 13): owners are told apart
    -- by their bearer tokens only.
    when (not (null ownerBudgets) && isNothing opts.soAuthTokens) $ do
        hPutStrLn stderr "--owner-budget needs --auth-tokens"
        exitFailure
    let budgetFlags = budgetFlags0{bfOwnerBudgets = ownerBudgets}
    -- Before any agent file is loaded: load-time checks and capability
    -- probing see it.
    ScriptRuntime.setToolRuntimeConfig toolRuntime
    logger <- newHandleLogger stderr
    -- @todos/buckette-integration.md@ §2.3: flags only (no config file here).
    let budgetTracer = Tracer $ \t -> case Aeson.toJSON t of
            Aeson.Object o -> logLine logger (budgetTraceEvent t) [(k, v) | (k, v) <- KeyMap.toList o, k /= "event"]
            _ -> pure ()
    setupBudget (fromMaybe "" opts.soApiKeysFile) Nothing budgetFlags budgetTracer >>= \case
        Right () -> pure ()
        Left errs -> mapM_ (\e -> logLine logger "budget.config_invalid" ["message" .= e]) errs >> exitFailure
    try (runServer opts logger `finally` shutdownBudget) >>= \case
        Right () -> pure ()
        Left (e :: SomeException) -> do
            logLine logger "server.failed" ["message" .= displayException e]
            exitFailure
