{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (SomeException, displayException, try)
import Data.Aeson ((.=))
import Options.Applicative
import System.Exit (exitFailure)
import System.IO (stderr)

import AgentsServer.Log (logLine, newHandleLogger)
import AgentsServer.Server (agentsServerOptions, runServer)
import qualified System.Agents.Tools.Landlock as Landlock
import qualified System.Agents.Tools.ScriptRuntime as ScriptRuntime

main :: IO ()
main = do
    -- Started as the Landlock launcher of a sandboxed bash tool (under
    -- --sandbox landlock the tool is started by re-executing this binary):
    -- confine and exec it, never returning.
    Landlock.landlockLauncherHook
    (opts, toolRuntime) <- execParser $ info (agentsServerOptions <**> helper) (fullDesc <> progDesc "Serve agents over HTTP, with sessions stored in SQLite")
    -- Before any agent file is loaded: load-time checks and capability
    -- probing see it.
    ScriptRuntime.setToolRuntimeConfig toolRuntime
    logger <- newHandleLogger stderr
    try (runServer opts logger) >>= \case
        Right () -> pure ()
        Left (e :: SomeException) -> do
            logLine logger "server.failed" ["message" .= displayException e]
            exitFailure
