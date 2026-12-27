{-# LANGUAGE DeriveGeneric #-}

{- | Shared script types for bash tools and skills.

This module defines types that are shared between System.Agents.Tools.Bash
and System.Agents.Tools.Skills to avoid circular dependencies.
-}
module System.Agents.Tools.ScriptTypes (
    -- * Script Arguments
    ScriptArgArity (..),
    ScriptArgCallingMode (..),
    ScriptArg (..),

    -- * Script Info
    ScriptEmptyResultBehavior (..),
    ScriptInfo (..),

    -- * Subcommands
    ScriptCommand (..),
    validateScriptCommands,
    expandScriptCommands,

    -- * Protocol v2
    scriptProcessOf,
    scriptRuntimeOf,
    scriptBackgroundOf,
    validateScriptV2,

    -- * Script located on disk
    ScriptDescription (..),

    -- * Argument Translation
    collectArguments,
    translateArguments,
    scriptArgumentText,
    argEnvVarName,

    -- * How each value reaches the script, by calling mode
    flattenArguments,
    flattenInput,
    flattenEnv,
) where

import Data.Aeson (FromJSON, ToJSON, (.!=), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List as List
import Data.Scientific (Scientific)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

import System.Agents.Budget.Types (ResourceDecl, validateResources)
import System.Agents.Tools.ScriptProcess (
    OutputFraming (..),
    ProcessBackground (..),
    ProcessMode (..),
    ProcessDigest (..),
    ProcessInput (..),
    ProcessOutput (..),
    ProcessReady (..),
    ScriptProcess (..),
    compileReadyMatch,
    defaultScriptProcess,
 )
import System.Agents.Tools.ScriptRuntime (
    CancelPolicy (..),
    RuntimeTimeout (..),
    ScriptRuntime (..),
    ToolRuntimeConfig,
    validateScriptRuntimeFor,
 )

-------------------------------------------------------------------------------
-- Script Argument Types
-------------------------------------------------------------------------------

data ScriptArgArity
    = Single
    | Optional
    deriving (Show, Eq, Ord)

instance ToJSON ScriptArgArity where
    toJSON s = case s of
        Single -> Aeson.String "single"
        Optional -> Aeson.String "optional"

instance FromJSON ScriptArgArity where
    parseJSON v = case v of
        Aeson.String "single" -> pure Single
        Aeson.String "optional" -> pure Optional
        _ ->
            fail $
                List.unlines
                    [ "Invalid arity: " <> Prelude.show v
                    , "allowed values are:"
                    , "- single"
                    ]

data ScriptArgCallingMode
    = Stdin
    | Positional
    | DashDashSpace
    | DashDashEqual
    | Env
    deriving (Show, Eq, Ord)

instance ToJSON ScriptArgCallingMode where
    toJSON s = case s of
        Stdin -> Aeson.String "stdin"
        Positional -> Aeson.String "positional"
        DashDashSpace -> Aeson.String "dashdashspace"
        DashDashEqual -> Aeson.String "dashdashequal"
        Env -> Aeson.String "env"

instance FromJSON ScriptArgCallingMode where
    parseJSON v = case v of
        Aeson.String "stdin" -> pure Stdin
        Aeson.String "positional" -> pure Positional
        Aeson.String "dashdashspace" -> pure DashDashSpace
        Aeson.String "dashdashequal" -> pure DashDashEqual
        Aeson.String "env" -> pure Env
        _ ->
            fail $
                List.unlines
                    [ "Invalid mode: " <> Prelude.show v
                    , "allowed values are:"
                    , "- positional"
                    , "- stdin"
                    , "- dashdashspace"
                    , "- dashdashequal"
                    , "- env"
                    ]

data ScriptArg
    = ScriptArg
    { argName :: Text
    , argDescription :: Text
    , argTypeString :: Text
    , argBackingTypeString :: Text
    , argTypeArity :: ScriptArgArity
    , argCallingMode :: ScriptArgCallingMode
    }
    deriving (Show, Eq, Ord)

-- | ToJSON instance for ScriptArg (internal format using Haskell field names)
instance ToJSON ScriptArg where
    toJSON s =
        Aeson.object
            [ "name" .= s.argName
            , "description" .= s.argDescription
            , "type" .= s.argTypeString
            , "backing_type" .= s.argBackingTypeString
            , "arity" .= s.argTypeArity
            , "mode" .= s.argCallingMode
            ]

instance Aeson.FromJSON ScriptArg where
    parseJSON = Aeson.withObject "ScriptArg" $ \o ->
        ScriptArg
            <$> o Aeson..: "name"
            <*> o Aeson..: "description"
            <*> o Aeson..: "type"
            <*> o Aeson..: "backing_type"
            <*> o Aeson..: "arity"
            <*> o Aeson..: "mode"

-------------------------------------------------------------------------------
-- Script Info Types
-------------------------------------------------------------------------------

data ScriptEmptyResultBehavior
    = DoNothing
    | AddMessage !Text
    deriving (Generic, Show, Eq, Ord)

instance ToJSON ScriptEmptyResultBehavior

instance FromJSON ScriptEmptyResultBehavior

{- | Script metadata from the describe command.

Contains information about the script's arguments, slug, description,
and optional behaviors like empty result handling and output media type.

The 'scriptOutputMediaType' field allows tools to declare that they output
binary media (e.g., images, audio) rather than text. This enables proper
handling of binary content in LLM interactions.

A script that does several things through subcommands lists them in
'scriptCommands' (the @commands@ field of @describe@). Such a description is
not a tool by itself: 'expandScriptCommands' turns it into one tool per
subcommand, each with 'scriptSubcommand' set, and @run@ is then called as
@run <subcommand> <args...>@. See @todos/bash-tools-subcommands.md@.
-}
data ScriptInfo
    = ScriptInfo
    { scriptArgs :: [ScriptArg]
    , scriptSlug :: Text
    , scriptDescription :: Text
    , scriptEmptyResultBehavior :: Maybe ScriptEmptyResultBehavior
    , scriptOutputMediaType :: Maybe Text
    {- ^ Optional MIME type for binary output (e.g., "image/png", "application/pdf")
    When set, the tool's output is treated as base64-encoded binary data.
    -}
    , scriptCommands :: [ScriptCommand]
    {- ^ Subcommands declared by @describe@ (empty for a single-command tool).
    The top-level 'scriptArgs' are shared by every subcommand.
    -}
    , scriptSubcommand :: Maybe Text
    {- ^ Set by 'expandScriptCommands' only: the subcommand this tool runs,
    passed right after @run@.
    -}
    , scriptProtocol :: Int
    {- ^ The @protocol@ field of @describe@: 1 (absent) or 2. See
    @todos/bash-tools-v2.md@. The v2 fields below are only read when it is 2,
    so a v2 tool can be tried as a v1 tool by ignoring them (D1).
    -}
    , scriptProcess :: Maybe ScriptProcess
    -- ^ The v2 @process@ object; a v2 tool without one is a @oneshot@ with @jsonl@ output ('scriptProcessOf').
    , scriptRuntime :: Maybe ScriptRuntime
    -- ^ The v2 @runtime@ object: how the tool asks to be run (see "System.Agents.Tools.ScriptRuntime").
    , scriptCheck :: Bool
    -- ^ The v2 @check@ flag: the tool answers @./tool check@ ("System.Agents.Tools.ScriptCheck").
    , scriptResources :: [ResourceDecl]
    {- ^ The v2 @resources@ (@todos/buckette-integration.md@ §6.1): what a call
    reports, reserves, consumes or holds, in the tool's own names. Acted on
    only for an agent with a @budget@.
    -}
    }
    deriving (Show, Eq, Ord)

-- | ToJSON instance for ScriptInfo (internal format using Haskell field names)
instance ToJSON ScriptInfo where
    toJSON s =
        Aeson.object $
            [ "args" .= s.scriptArgs
            , "slug" .= s.scriptSlug
            , "description" .= s.scriptDescription
            ]
                <> maybe [] (\seb -> ["empty-result" .= seb]) s.scriptEmptyResultBehavior
                <> maybe [] (\mime -> ["output-media-type" .= mime]) s.scriptOutputMediaType
                <> (if List.null s.scriptCommands then [] else ["commands" .= s.scriptCommands])
                <> maybe [] (\sub -> ["subcommand" .= sub]) s.scriptSubcommand
                <> (if s.scriptProtocol == 1 then [] else ["protocol" .= s.scriptProtocol])
                <> maybe [] (\p -> ["process" .= p]) s.scriptProcess
                <> maybe [] (\r -> ["runtime" .= r]) s.scriptRuntime
                <> (if s.scriptCheck then ["check" .= True] else [])
                <> (if List.null s.scriptResources then [] else ["resources" .= s.scriptResources])

instance Aeson.FromJSON ScriptInfo where
    parseJSON = Aeson.withObject "Script" $ \o -> do
        protocol <- o Aeson..:? "protocol" .!= 1
        case protocol of
            1 -> pure ()
            2 -> pure ()
            _ -> fail ("unsupported protocol " <> Prelude.show protocol <> ", allowed: 1, 2")
        let v2 :: (Aeson.FromJSON a) => Aeson.Key -> Aeson.Parser (Maybe a)
            v2 k = if protocol == (2 :: Int) then o Aeson..:? k else pure Nothing
        ScriptInfo
            <$> o Aeson..: "args"
            <*> o Aeson..: "slug"
            <*> o Aeson..: "description"
            <*> o Aeson..:? "empty-result"
            <*> o Aeson..:? "output-media-type"
            <*> o Aeson..:? "commands" .!= []
            <*> o Aeson..:? "subcommand"
            <*> pure protocol
            <*> v2 "process"
            <*> v2 "runtime"
            <*> (maybe False id <$> v2 "check")
            <*> (maybe [] id <$> v2 "resources")

{- | The process declaration of a tool: 'Nothing' for a v1 tool; the
declared one, or the default (@oneshot@, @jsonl@), for a v2 tool.
-}
scriptProcessOf :: ScriptInfo -> Maybe ScriptProcess
scriptProcessOf info
    | info.scriptProtocol >= 2 = Just (maybe defaultScriptProcess id info.scriptProcess)
    | otherwise = Nothing

{- | The runtime declaration of a tool: only a v2 tool's is honoured (D1).
-}
scriptRuntimeOf :: ScriptInfo -> Maybe ScriptRuntime
scriptRuntimeOf info
    | info.scriptProtocol >= 2 = info.scriptRuntime
    | otherwise = Nothing

{- | Whether a tool asks for its calls to run in the background
(@process.background@): only a v2 tool's declaration is honoured (D1).
-}
scriptBackgroundOf :: ScriptInfo -> Maybe ProcessBackground
scriptBackgroundOf info = scriptProcessOf info >>= (.processBackground)

{- | Checks the v2 declarations of a description against what this runtime
implements (slices 1 to 4 of @todos/bash-tools-v2.md@: @oneshot@ with
framing and validation, its @runtime@, @stream@ and @service@) and what the operator configured
(@--envdir-root@, @--run-as-mechanism@, @--sandbox@). Anything that would
change how the tool runs if honoured, and is not implemented or not
configured, is refused here rather than silently ignored. Returns the list
of problems (empty when valid, and always for a v1 tool).
-}
validateScriptV2 :: ToolRuntimeConfig -> ScriptInfo -> [String]
validateScriptV2 cfg info =
    case scriptProcessOf info of
        Nothing -> []
        Just p ->
            mconcat
                [ [ "process.input only applies to a service (process.mode \"service\"), not to " <> modeName p.processMode
                  | Just _ <- [p.processInput]
                  , not isService
                  ]
                , [ "process.digest only applies to a service (process.mode \"service\"), not to " <> modeName p.processMode
                  | Just _ <- [p.processDigest]
                  , not isService
                  ]
                , [ "process.input.event must be a JSON Schema (an object or a boolean)"
                  | Just i <- [p.processInput]
                  , Just ev <- [i.inputEvent]
                  , not (isSchema ev)
                  ]
                , [ "process.ready {\"kind\": \"exit\"} does not apply to a service (it outlives the call): use \"line\" or \"immediate\""
                  | isService
                  , Just ReadyExit <- [p.processReady]
                  ]
                , [ "runtime.timeout.start on a service bounds reaching process.ready: declare ready {\"kind\": \"line\", ...}"
                  | isService
                  , Just rt <- [info.scriptRuntime]
                  , Just _ <- [rt.runtimeTimeout.timeoutStart]
                  , not (isReadyLine p.processReady)
                  ]
                , [ "runtime.cancel {\"send\": ...} needs process.input (the event is written to the process's standard input)"
                  | isService
                  , Nothing <- [p.processInput]
                  , Just rt <- [info.scriptRuntime]
                  , Just (CancelSend _) <- [rt.runtimeCancel]
                  ]
                , [ "output-media-type does not apply to a service (its output is events, delivered as mail)"
                  | isService
                  , Just _ <- [info.scriptOutputMediaType] <> fmap (.commandOutputMediaType) info.scriptCommands
                  ]
                , [ "process.digest.n must be a positive number"
                  | Just d <- [p.processDigest]
                  , case d of
                        DigestPerEvents n -> n < 1
                        DigestPerSeconds n -> n < 1
                        DigestPerRound -> False
                  ]
                , [ problem
                  | Just (ReadyLine pat) <- [p.processReady]
                  , Left problem <- [compileReadyMatch pat]
                  ]
                , [ "runtime.timeout.start on a stream tool bounds reaching process.ready: declare ready {\"kind\": \"line\", ...} or {\"kind\": \"exit\"}"
                  | p.processMode == ModeStream
                  , Just rt <- [info.scriptRuntime]
                  , Just _ <- [rt.runtimeTimeout.timeoutStart]
                  , not (startBoundable p.processReady)
                  ]
                , [ "process.ready {\"kind\": \"line\"} needs line-based output (framing \"jsonl\" or \"lines\", not \"chunks\")"
                  | Just (ReadyLine _) <- [p.processReady]
                  , p.processOutput.outputFraming == FramingChunks
                  ]
                , [ "output-media-type does not apply to a stream tool (its result is its latest events)"
                  | p.processMode == ModeStream
                  , Just _ <- [info.scriptOutputMediaType] <> fmap (.commandOutputMediaType) info.scriptCommands
                  ]
                , [ "process.ready " <> Prelude.show r <> " does not apply to a oneshot tool (only {\"kind\": \"exit\"} does)"
                  | p.processMode == ModeOneshot
                  , Just r <- [p.processReady]
                  , r /= ReadyExit
                  ]
                , [ "process.background.attachSeconds must be 0 or more, got " <> Prelude.show n
                  | Just bg <- [p.processBackground]
                  , Just n <- [bg.backgroundAttachSeconds]
                  , n < 0
                  ]
                , maybe [] (validateScriptRuntimeFor isService cfg) info.scriptRuntime
                , [ "output-media-type requires process.output.framing \"chunks\" (binary output cannot be cut into events)"
                  | Just _ <- [info.scriptOutputMediaType] <> fmap (.commandOutputMediaType) info.scriptCommands
                  , p.processOutput.outputFraming /= FramingChunks
                  ]
                , [ "process.output.event must be a JSON Schema (an object or a boolean)"
                  | Just ev <- [p.processOutput.outputEvent]
                  , not (isSchema ev)
                  ]
                , [ "resources: " <> Text.unpack problem
                  | problem <- validateResources info.scriptResources
                  ]
                ]
  where
    isService = maybe False (\p -> p.processMode == ModeService) (scriptProcessOf info)
    isReadyLine r = case r of
        Just (ReadyLine _) -> True
        _ -> False
    startBoundable r = case r of
        Just (ReadyLine _) -> True
        Just ReadyExit -> True
        _ -> False
    modeName m = case m of
        ModeOneshot -> "\"oneshot\""
        ModeStream -> "\"stream\""
        ModeService -> "\"service\""
    isSchema v = case v of
        Aeson.Object _ -> True
        Aeson.Bool _ -> True
        _ -> False

-------------------------------------------------------------------------------
-- Subcommands
-------------------------------------------------------------------------------

{- | One subcommand of a script, as listed in the @commands@ field of
@describe@. Its 'commandArgs' come after the script's shared top-level args.
'commandEmptyResultBehavior' and 'commandOutputMediaType' override the
top-level ones when set.
-}
data ScriptCommand
    = ScriptCommand
    { commandName :: Text
    , commandDescription :: Text
    , commandArgs :: [ScriptArg]
    , commandEmptyResultBehavior :: Maybe ScriptEmptyResultBehavior
    , commandOutputMediaType :: Maybe Text
    }
    deriving (Show, Eq, Ord)

instance ToJSON ScriptCommand where
    toJSON c =
        Aeson.object $
            [ "name" .= c.commandName
            , "description" .= c.commandDescription
            , "args" .= c.commandArgs
            ]
                <> maybe [] (\seb -> ["empty-result" .= seb]) c.commandEmptyResultBehavior
                <> maybe [] (\mime -> ["output-media-type" .= mime]) c.commandOutputMediaType

instance Aeson.FromJSON ScriptCommand where
    parseJSON = Aeson.withObject "ScriptCommand" $ \o ->
        ScriptCommand
            <$> o Aeson..: "name"
            <*> o Aeson..: "description"
            <*> o Aeson..:? "args" .!= []
            <*> o Aeson..:? "empty-result"
            <*> o Aeson..:? "output-media-type"

{- | Checks the subcommands of a description: names are non-empty, made of
ASCII letters, digits, @_@ and @-@ (they end up in a tool name), unique, and
no subcommand redeclares a shared top-level argument or one of its own.
Returns the list of problems (empty when valid).
-}
validateScriptCommands :: ScriptInfo -> [String]
validateScriptCommands info =
    mconcat
        [ [ "subcommand name " <> Prelude.show c.commandName <> " must be non-empty and use only ASCII letters, digits, '_' or '-'"
          | c <- info.scriptCommands
          , not (validName c.commandName)
          ]
        , [ "subcommand " <> Prelude.show n <> " is declared more than once"
          | n <- duplicates (fmap (.commandName) info.scriptCommands)
          ]
        , [ "subcommand " <> Prelude.show c.commandName <> " declares argument " <> Prelude.show n <> " more than once (shared top-level args count)"
          | c <- info.scriptCommands
          , n <- duplicates (fmap (.argName) (info.scriptArgs <> c.commandArgs))
          ]
        ]
  where
    validName n = not (Text.null n) && Text.all validChar n
    validChar ch = isAsciiLower ch || isAsciiUpper ch || isDigit ch || ch == '_' || ch == '-'
    duplicates xs = [x | (x : _ : _) <- List.group (List.sort xs)]

{- | Turns a description into the tools it exposes. A description without
subcommands is one tool, unchanged. A description with subcommands is one
tool per subcommand: slug @<slug>_<name>@, the top-level args followed by the
subcommand's own, 'scriptSubcommand' set so that @run@ receives the name.
-}
expandScriptCommands :: ScriptDescription -> [ScriptDescription]
expandScriptCommands desc
    | List.null info.scriptCommands = [desc]
    | otherwise = fmap expand1 info.scriptCommands
  where
    info = desc.scriptInfo
    expand1 :: ScriptCommand -> ScriptDescription
    expand1 cmd =
        desc
            { scriptInfo =
                ScriptInfo
                    { scriptArgs = info.scriptArgs <> cmd.commandArgs
                    , scriptSlug = info.scriptSlug <> "_" <> cmd.commandName
                    , scriptDescription = commandText cmd
                    , scriptEmptyResultBehavior = maybe info.scriptEmptyResultBehavior Just cmd.commandEmptyResultBehavior
                    , scriptOutputMediaType = maybe info.scriptOutputMediaType Just cmd.commandOutputMediaType
                    , scriptCommands = []
                    , scriptSubcommand = Just cmd.commandName
                    , scriptProtocol = info.scriptProtocol
                    , scriptProcess = info.scriptProcess
                    , scriptRuntime = info.scriptRuntime
                    , scriptCheck = info.scriptCheck
                    , scriptResources = info.scriptResources
                    }
            }
    commandText :: ScriptCommand -> Text
    commandText cmd
        | Text.null info.scriptDescription = cmd.commandDescription
        | otherwise =
            cmd.commandDescription
                <> "\n\n(subcommand '"
                <> cmd.commandName
                <> "' of "
                <> info.scriptSlug
                <> ": "
                <> info.scriptDescription
                <> ")"

-------------------------------------------------------------------------------
-- Argument Translation
-------------------------------------------------------------------------------

{- | Pairs each declared argument with its value in a call, as the text the
script receives ('scriptArgumentText'). An absent or @null@ argument is
'Nothing'. The error is meant for the caller of the tool: it names the
argument and what it takes.

This function only uses the 'argName' and 'argTypeString' fields of ScriptArg,
making it usable with any ScriptArg regardless of where it was defined (Bash
tools or Skills).
-}
collectArguments :: ScriptInfo -> Aeson.Value -> Either String [(ScriptArg, Maybe Text)]
collectArguments script val = case val of
    Aeson.Object o -> traverse (collect o) script.scriptArgs
    _ -> Left ("the arguments must be a JSON object, but got " <> jsonKind val)
  where
    collect :: Aeson.Object -> ScriptArg -> Either String (ScriptArg, Maybe Text)
    collect o arg = case KeyMap.lookup (Key.fromText arg.argName) o of
        Nothing -> Right (arg, Nothing)
        Just Aeson.Null -> Right (arg, Nothing)
        Just v -> case scriptArgumentText v of
            Just txt -> Right (arg, Just txt)
            Nothing ->
                Left $
                    mconcat
                        [ "argument '"
                        , Text.unpack arg.argName
                        , "': expected a string, a number or a boolean (declared type: "
                        , Text.unpack arg.argTypeString
                        , "), but got "
                        , jsonKind v
                        ]

    jsonKind :: Aeson.Value -> String
    jsonKind v = case v of
        Aeson.Object _ -> "an object"
        Aeson.Array _ -> "an array"
        Aeson.String _ -> "a string"
        Aeson.Number _ -> "a number"
        Aeson.Bool _ -> "a boolean"
        Aeson.Null -> "null"

-- | 'collectArguments' as an aeson parser.
translateArguments :: ScriptInfo -> Aeson.Value -> Aeson.Parser [(ScriptArg, Maybe Text)]
translateArguments script = either fail pure . collectArguments script

{- | The text a script receives for a JSON value: a string as it is, a number
in plain decimal notation (@3@, also when written @3.0@; @1.5@), a boolean as
@true@ or @false@. 'Nothing' for what has no such text (arrays, objects, null).
-}
scriptArgumentText :: Aeson.Value -> Maybe Text
scriptArgumentText v = case v of
    Aeson.String txt -> Just txt
    Aeson.Bool b -> Just (if b then "true" else "false")
    Aeson.Number n -> Just (Text.pack (numberText n))
    _ -> Nothing
  where
    -- A short JSON number can stand for gigabytes of digits (1e1000000000):
    -- beyond the range of a double, the exponent is kept.
    numberText :: Scientific -> String
    numberText n
        | Scientific.coefficient n == 0 = "0"
        | abs (Scientific.base10Exponent n) > 400 = Scientific.formatScientific Scientific.Exponent Nothing n
        | Scientific.isInteger n = Scientific.formatScientific Scientific.Fixed (Just 0) n
        | otherwise = Scientific.formatScientific Scientific.Fixed Nothing n

{- | Environment variable name for an 'Env'-mode argument: the argument name,
upper-cased, with @-@ turned into @_@.
-}
argEnvVarName :: Text -> Text
argEnvVarName = Text.map dash . Text.toUpper
  where
    dash '-' = '_'
    dash c = c

{- | The command line arguments for the values of a call, in the order the
script declares them. 'Stdin' and 'Env'-mode values are not on the command line.
-}
flattenArguments :: [(ScriptArg, Maybe Text)] -> [Text]
flattenArguments = mconcat . fmap flatten1
  where
    flatten1 :: (ScriptArg, Maybe Text) -> [Text]
    flatten1 (_, Nothing) = []
    flatten1 (arg, Just txt) =
        case arg.argCallingMode of
            Stdin -> []
            Env -> []
            Positional -> [txt]
            DashDashEqual -> [mconcat ["--", arg.argName, "=", txt]]
            DashDashSpace -> [mconcat ["--", arg.argName], txt]

-- | The standard input of the script: the 'Stdin'-mode values, one per line.
flattenInput :: [(ScriptArg, Maybe Text)] -> Text
flattenInput = Text.unlines . mconcat . fmap flatten1
  where
    flatten1 :: (ScriptArg, Maybe Text) -> [Text]
    flatten1 (_, Nothing) = []
    flatten1 (arg, Just txt) =
        case arg.argCallingMode of
            Stdin -> [txt]
            Env -> []
            Positional -> []
            DashDashEqual -> []
            DashDashSpace -> []

{- | Flattens 'Env'-mode arguments into environment variable pairs. The
variable name is the argument name, upper-cased with @-@ turned into @_@
(see 'argEnvVarName').
-}
flattenEnv :: [(ScriptArg, Maybe Text)] -> [(String, String)]
flattenEnv = mconcat . fmap flatten1
  where
    flatten1 :: (ScriptArg, Maybe Text) -> [(String, String)]
    flatten1 (_, Nothing) = []
    flatten1 (arg, Just txt) =
        case arg.argCallingMode of
            Env -> [(Text.unpack (argEnvVarName arg.argName), Text.unpack txt)]
            _ -> []

data ScriptDescription
    = ScriptDescription
    { scriptPath :: FilePath
    , scriptInfo :: ScriptInfo
    }
    deriving (Show, Eq, Ord)

instance ToJSON ScriptDescription where
    toJSON s =
        Aeson.object $
            [ "path" .= s.scriptPath
            , "info" .= s.scriptInfo
            ]

instance Aeson.FromJSON ScriptDescription where
    parseJSON = Aeson.withObject "ScriptDescription" $ \o ->
        ScriptDescription
            <$> o Aeson..: "path"
            <*> o Aeson..: "info"
