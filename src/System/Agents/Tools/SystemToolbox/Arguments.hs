{-# LANGUAGE OverloadedStrings #-}

{- | The arguments each capability of the @system_info@ tool takes
("System.Agents.Tools.Arguments").
-}
module System.Agents.Tools.SystemToolbox.Arguments (
    checkSystemArguments,
) where

import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)

import System.Agents.Base (SystemToolCapability (..))
import System.Agents.Tools.Arguments
import System.Agents.Tools.DirectoryListing (listingArguments)
import System.Agents.Tools.SystemToolbox.Core (capabilityFromName, capabilityToName)
import System.Agents.Tools.SystemToolbox.Types (QueryError (..), Toolbox (..))

{- | The capability a call asks for and its arguments, when these are right.
A capability that is not enabled is refused before its arguments are looked at.
-}
checkSystemArguments ::
    Toolbox ->
    -- | The names of all the arguments the tool declares
    [Text] ->
    Aeson.Value ->
    Either QueryError (Text, Aeson.Object)
checkSystemArguments box declared val = do
    -- @show-file@ is a tool of its own.
    let enabled = filter (/= SystemToolShowFile) (toolboxCapabilities box)
        capability = required "capability" (OneOf (map capabilityToName enabled))
        refuse = either (Left . SystemInfoError . invalidArguments) Right
    case val of
        Aeson.Object o
            | Just (Aeson.String name) <- KeyMap.lookup "capability" o
            , Just cap <- capabilityFromName name ->
                when (cap `notElem` enabled) $ Left (CapabilityNotEnabledError name)
        _ -> Right ()
    given <- refuse (checkArgumentsAmong declared [capability] val)
    name <- case KeyMap.lookup "capability" given of
        Just (Aeson.String t) -> Right t
        _ -> refuse (Left (missingArgument "capability"))
    args <- refuse (checkArgumentsAmong declared (capability : maybe [] capabilityArguments (capabilityFromName name)) val)
    pure (name, args)

capabilityArguments :: SystemToolCapability -> [Arg]
capabilityArguments cap = case cap of
    SystemToolAttachFile -> [required "filepath" FilledText]
    SystemToolSearchSessions -> [required "query" TextArg]
    SystemToolReadSession ->
        [ required "session_id" FilledText
        , optional "take_n" (wholeFrom 0)
        , optional "drop_n" (wholeFrom 0)
        , optional "offset" (wholeFrom 0)
        , optional "limit" (wholeFrom 0)
        , optional "include_thinking" BoolArg
        , optional "include_tool_responses" BoolArg
        ]
    SystemToolListDirectory -> optional "path" TextArg : listingArguments
    SystemToolExecuteCommand -> [required "command" FilledText, optional "timeout_seconds" (wholeFrom 1)]
    SystemToolGetToolCallStatus ->
        [ required "tool_call_id" TextArg
        , optional "include_progress" BoolArg
        , optional "wait_for_completion" BoolArg
        , optional "timeout_seconds" (wholeFrom 0)
        ]
    SystemToolCancelToolCall -> [required "tool_call_id" TextArg, optional "reason" TextArg]
    SystemToolWait -> [required "for" TextArg, optional "timeout_seconds" (wholeFrom 0)]
    SystemToolSendMessage -> required "to" TextArg : optional "in_reply_to" TextArg : messageArguments
    SystemToolSendToToolCall -> required "tool_call_id" TextArg : messageArguments
    SystemToolSpawnSession -> [required "agent" TextArg, required "message" TextArg]
    SystemToolWatchSession ->
        [ required "session" TextArg
        , optional "events" (ListOf TextArg)
        , optional "tool" TextArg
        , optional "ttl_seconds" (WholeNumber Nothing)
        ]
    SystemToolUnwatchSession -> [required "watch_id" TextArg]
    SystemToolCompact -> [required "summary" FilledText, optional "abandon_calls" BoolArg]
    SystemToolSandbox -> [optional "sandbox_op" (OneOf ["status", "snapshot"]), optional "label" TextArg]
    SystemToolDate -> []
    SystemToolOperatingSystem -> []
    SystemToolEnvVars -> []
    SystemToolRunningUser -> []
    SystemToolHostname -> []
    SystemToolWorkingDirectory -> []
    SystemToolProcessInfo -> []
    SystemToolUptime -> []
    SystemToolListSessions -> []
    SystemToolGetSessionStats -> []
    SystemToolListRunningToolCalls -> []
    SystemToolBudget -> []
    SystemToolShowFile -> []
  where
    messageArguments =
        [ required "text" TextArg
        , optional "expects_reply" BoolArg
        , optional "interrupt" BoolArg
        ]
