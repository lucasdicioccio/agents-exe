{- | Command-line options for the operator's side of a bash tool's v2
@runtime@ (@todos/bash-tools-v2.md@ §1.2, §1.4), shared by @agents-exe@ and
@agents-server@ so both accept the same names, meanings and help text.
-}
module System.Agents.Tools.ScriptRuntime.Options (
    parseToolRuntimeOptions,
) where

import Options.Applicative

import qualified System.Agents.Tools.ScriptRuntime as ScriptRuntime

{- | Nothing is configured by default, and a tool that declares @envdir@,
@run_as@ or @sandbox@ fails to load until the matching option is given.
Apply the result with 'ScriptRuntime.setToolRuntimeConfig' before loading
any agent file.
-}
parseToolRuntimeOptions :: Parser ScriptRuntime.ToolRuntimeConfig
parseToolRuntimeOptions =
    ScriptRuntime.ToolRuntimeConfig
        <$> optional
            ( strOption
                ( long "envdir-root"
                    <> metavar "DIR"
                    <> help "Directory holding the envdirs bash tools may declare (runtime.envdir: one subdirectory per tool, one file per variable)"
                )
            )
        <*> optional
            ( option
                (eitherReader ScriptRuntime.parseRunAsMechanism)
                ( long "run-as-mechanism"
                    <> metavar "setpriv|sudo|runuser"
                    <> help "How bash tools declaring runtime.run_as are run as their user"
                )
            )
        <*> optional
            ( option
                (eitherReader ScriptRuntime.parseSandboxMechanism)
                ( long "sandbox"
                    <> metavar "bwrap|landlock|auto"
                    <> help "How bash tools declaring runtime.sandbox are confined (auto: bwrap where it works, else landlock)"
                )
            )
        <*> many
            ( option
                (eitherReader ScriptRuntime.parseBackendOverride)
                ( long "backend"
                    <> metavar "CAPABILITY=BACKEND"
                    <> help "Try this backend of a capability first (its file name, e.g. web_read=read-curl); repeatable; an unknown name is ignored"
                )
            )
