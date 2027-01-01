{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Agent files written as tramaj programs.

A @.tramaj@ agent file is a program that evaluates, once, at load, in
concrete mode, to the same JSON value a @.json@ agent file holds. The value
then goes through the ordinary 'AgentDescription' parser, so everything
downstream of loading sees a plain agent.

The program's @$ctx@ is the operator's process parameters (@--set@,
@--set-json@, @--pin@, @--pin-json@, @--params-file@). A template declares
what it reads the same way an agent declares what its bindings read: every
@$ctx.NAME@ must be a process-scope, non-secret entry of the evaluated
agent's @parameters@. A read of anything else is refused at load, as an
undeclared binding is.

Libraries are other tramaj programs a template reaches with
@import("name", {...})@. 'standardLibraries' holds the one agents-exe
ships, named @agents@; 'loadLibraryDirectories' adds the operator's.
-}
module System.Agents.FileLoader.Template (
    -- * Libraries
    TemplateLibraries,
    standardLibraries,
    standardLibraryName,
    standardLibrarySource,
    parseLibrary,
    loadLibraryDirectory,
    loadLibraryDirectories,

    -- * Evaluation
    TemplateEnv (..),
    defaultTemplateEnv,
    TemplateError (..),
    renderTemplateError,
    evalTemplate,
    evalAgentTemplate,
    readTemplateDescriptionFile,

    -- * Parameters a session supplies
    TemplateProbe (..),
    probeTemplate,

    -- * Proposed values
    Proposal (..),
    proposalKindOneOf,
    proposalKindProposed,
    templateProposals,
    annotationSlices,

    -- * File names
    templateExtension,
    isTemplateFile,
) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Aeson.Key
import qualified Data.Aeson.KeyMap as Aeson.KeyMap
import qualified Data.Aeson.Types as Aeson.Types
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))
import Text.Megaparsec (errorBundlePretty)

import qualified Data.Vector as Vector
import qualified Tramaj.Analysis as Tramaj
import Tramaj.Ast (Expr (..), Program (..), Stmt (..))
import qualified Tramaj.Ast as Tramaj.Ast
import qualified Tramaj.Eval as Tramaj
import qualified Tramaj.Parser as Tramaj

import System.Agents.Base (Agent (..), AgentDescription (..))
import System.Agents.Tools.Params.Types (
    ParamName,
    ParamScope (..),
    ParameterDecl (..),
    ProcessParams,
    ProcessValue (..),
    TemplateParam (..),
 )
import System.Agents.Tools.Secrets (SecretSource (..))

-------------------------------------------------------------------------------
-- File names
-------------------------------------------------------------------------------

-- | The extension of an agent template and of a library file: @.tramaj@.
templateExtension :: String
templateExtension = ".tramaj"

isTemplateFile :: FilePath -> Bool
isTemplateFile p = takeExtension p == templateExtension

-------------------------------------------------------------------------------
-- Libraries
-------------------------------------------------------------------------------

-- | Parsed libraries, by the name an @import("name", {...})@ gives.
type TemplateLibraries = Map Text Program

-- | The name of the library agents-exe ships.
standardLibraryName :: Text
standardLibraryName = "agents"

{- | The source of the @agents@ library: constructors for the JSON shapes an
agent file is made of, so that templates share sandboxes and toolboxes by
reference instead of repeating them. Read as
@\@a=import("agents", {}).vals@, then @$a.sandbox({...})@.
-}
standardLibrarySource :: Text
standardLibrarySource =
    Text.unlines
        [ "-- agents-exe standard library for agent templates."
        , "--   @a=import(\"agents\", {}).vals"
        , ""
        , "-- A field the caller may leave out: {} unless spec has key."
        , "@opt=(spec, key, wrap) => branch({}, has($spec, $key), $wrap(lookup($spec, $key, null)))"
        , ""
        , "-- Path predicates."
        , "@dir=(path) => {tag: \"DirectoryRecursive\", contents: $path}"
        , "@dir-shallow=(path) => {tag: \"DirectoryShallow\", contents: $path}"
        , "@dir-exactly=(path) => {tag: \"DirectoryExactly\", contents: $path}"
        , "@file=(path) => {tag: \"FileExactly\", contents: $path}"
        , "@pattern=(glob) => {tag: \"FilePattern\", contents: $glob}"
        , "@extensions=(exts) => {tag: \"FileExtension\", contents: $exts}"
        , "@any-of=(preds) => {tag: \"Any\", contents: $preds}"
        , "@all-of=(preds) => {tag: \"All\", contents: $preds}"
        , "@none-of=(preds) => {tag: \"Not\", contents: {tag: \"Any\", contents: $preds}}"
        , "@allow-all={tag: \"AlwaysAllow\"}"
        , "@deny-all={tag: \"AlwaysDeny\"}"
        , "-- Each path below a root, as recursive directories."
        , "@under=(root, paths) => map($paths, (p) => {tag: \"DirectoryRecursive\", contents: \"`$root`/`$p`\"})"
        , ""
        , "-- sandbox({allow: [predicate], deny: [predicate], name, maxFileSize})"
        , "-- allow is required; a path is allowed when one allow entry matches"
        , "-- and no deny entry does."
        , "@sandbox=(spec) => ("
        , "  {fsbPredicate: branch("
        , "     {tag: \"Any\", contents: $spec.allow},"
        , "     has($spec, \"deny\"),"
        , "     {tag: \"And\", contents: ["
        , "        {tag: \"Any\", contents: $spec.allow},"
        , "        {tag: \"Not\", contents: {tag: \"Any\", contents: lookup($spec, \"deny\", [])}}]})}"
        , "  <> $opt($spec, \"name\", (v) => {fsbName: $v})"
        , "  <> $opt($spec, \"maxFileSize\", (v) => {fsbMaxFileSize: $v}))"
        , "-- sandbox-ref(name): one of the agent's fileSandboxes, by name, where a"
        , "-- toolbox takes a sandbox."
        , "@sandbox-ref=(name) => {ref: $name}"
        , ""
        , "-- Builtin toolboxes. name and capabilities are required."
        , "@developer-toolbox=(spec) => {tag: \"DeveloperToolbox\", contents: ("
        , "  {Name: $spec.name,"
        , "   Description: lookup($spec, \"description\", \"Development tools\"),"
        , "   Capabilities: $spec.capabilities}"
        , "  <> $opt($spec, \"sandbox\", (v) => {FileSandbox: $v})"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v})"
        , "  <> $opt($spec, \"buildCommand\", (v) => {BuildCommand: $v}))}"
        , "@system-toolbox=(spec) => {tag: \"SystemToolbox\", contents: ("
        , "  {Name: $spec.name,"
        , "   Description: lookup($spec, \"description\", \"System context\"),"
        , "   Capabilities: $spec.capabilities}"
        , "  <> $opt($spec, \"sandbox\", (v) => {FileSandbox: $v})"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v})"
        , "  <> $opt($spec, \"envVarFilter\", (v) => {EnvVarFilter: $v})"
        , "  <> $opt($spec, \"commandFilter\", (v) => {CommandFilter: $v})"
        , "  <> $opt($spec, \"commandTimeoutSeconds\", (v) => {CommandTimeoutSeconds: $v})"
        , "  <> $opt($spec, \"maxCommandTimeoutSeconds\", (v) => {MaxCommandTimeoutSeconds: $v})"
        , "  <> $opt($spec, \"showFileToModel\", (v) => {ShowFileToModel: $v}))}"
        , "@lua-toolbox=(spec) => {tag: \"LuaToolbox\", contents: ("
        , "  {Name: $spec.name,"
        , "   Description: lookup($spec, \"description\", \"Lua orchestration\"),"
        , "   MaxMemoryMB: lookup($spec, \"maxMemoryMB\", 256),"
        , "   MaxExecutionTimeSeconds: lookup($spec, \"maxExecutionTimeSeconds\", 300),"
        , "   AllowedTools: lookup($spec, \"allowedTools\", []),"
        , "   AllowedHosts: lookup($spec, \"allowedHosts\", [])}"
        , "  <> $opt($spec, \"maxClientWaitSeconds\", (v) => {MaxClientWaitSeconds: $v})"
        , "  <> $opt($spec, \"httpMode\", (v) => {HttpMode: $v})"
        , "  <> $opt($spec, \"deniedHosts\", (v) => {DeniedHosts: $v})"
        , "  <> $opt($spec, \"sandbox\", (v) => {FileSandbox: $v})"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v}))}"
        , "-- declared-toolbox({name, tools, description}): tools declared by schema"
        , "-- only, each {name, description, inputSchema}; their calls are always deferred."
        , "@declared-toolbox=(spec) => {tag: \"DeclaredToolbox\", contents: {"
        , "  Name: $spec.name,"
        , "  Description: lookup($spec, \"description\", \"Tools the client runs\"),"
        , "  Tools: $spec.tools}}"
        , ""
        , "-- sqlite-toolbox({name, versioning, description, activation})"
        , "-- name and versioning are required; versioning is one of the three below."
        , "@sqlite-toolbox=(spec) => {tag: \"SqliteToolbox\", contents: ("
        , "  {Name: $spec.name,"
        , "   Description: lookup($spec, \"description\", \"SQLite database\"),"
        , "   Versioning: $spec.versioning}"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v}))}"
        , "@sqlite-read-only=(path) => {tag: \"SqliteReadOnly\", path: $path}"
        , "@sqlite-read-write=(path) => {tag: \"SqliteReadWrite\", path: $path}"
        , "-- sqlite-versioned({basePath, shared, storageRoot, retention})"
        , "-- basePath and shared (global, conversation, turn, tool-call) are required."
        , "@sqlite-versioned=(spec) => ("
        , "  {tag: \"SqliteVersioned\", basePath: $spec.basePath, shared: $spec.shared}"
        , "  <> $opt($spec, \"storageRoot\", (v) => {storageRoot: $v})"
        , "  <> $opt($spec, \"retention\", (v) => {retention: $v}))"
        , ""
        , "-- Bash tools: a directory of them, or one."
        , "@tools-dir=(spec) => {tag: \"FileSystemDirectory\", contents: ("
        , "  {Path: $spec.path}"
        , "  <> $opt($spec, \"filter\", (v) => {BasenameFilter: $v})"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v})"
        , "  <> $opt($spec, \"bindings\", (v) => {Bindings: $v}))}"
        , "@tool=(spec) => {tag: \"SingleTool\", contents: ("
        , "  {Path: $spec.path}"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v})"
        , "  <> $opt($spec, \"bindings\", (v) => {Bindings: $v}))}"
        , ""
        , "-- mcp({name, executable, args, env})"
        , "@mcp=(spec) => {tag: \"McpSimpleBinary\", contents: ("
        , "  {name: $spec.name,"
        , "   executable: $spec.executable,"
        , "   args: lookup($spec, \"args\", [])}"
        , "  <> $opt($spec, \"activation\", (v) => {Activation: $v})"
        , "  <> $opt($spec, \"env\", (v) => {env: $v}))}"
        , ""
        , "-- helper({slug, path, with, narrowable}): an extraAgents entry."
        , "@helper=(spec) => ("
        , "  {slug: $spec.slug, path: $spec.path}"
        , "  <> $opt($spec, \"with\", (v) => {with: $v})"
        , "  <> $opt($spec, \"narrowable\", (v) => {narrowable: $v}))"
        , ""
        , "-- The envelope an agent file is: agent({slug, ...})."
        , "@agent=(contents) => {tag: \"OpenAIAgentDescription\", contents: $contents}"
        , ""
        , "null"
        ]

{- | The libraries every template can import: the @agents@ one. A parse
failure here is a bug in agents-exe (the test suite evaluates it).
-}
standardLibraries :: TemplateLibraries
standardLibraries =
    case parseLibrary standardLibrarySource of
        Right prog -> Map.singleton standardLibraryName prog
        Left err -> error ("agents-exe: the built-in tramaj library does not parse: " <> err)

-- | Parse one library's source.
parseLibrary :: Text -> Either String Program
parseLibrary src =
    either (Left . errorBundlePretty) Right (Tramaj.parseProgram src)

{- | Every @.tramaj@ file of a directory as a library named after the file
(@sandboxes.tramaj@ is @import("sandboxes", {...})@). A directory that does
not exist holds no library.
-}
loadLibraryDirectory :: FilePath -> IO (Either String TemplateLibraries)
loadLibraryDirectory path = do
    exists <- doesDirectoryExist path
    if not exists
        then pure (Right Map.empty)
        else do
            entries <- List.sort . filter isTemplateFile <$> listDirectory path
            results <- mapM loadOne entries
            pure (Map.fromList <$> sequence results)
  where
    loadOne entry = do
        let file = path </> entry
        src <- try (Text.IO.readFile file) :: IO (Either IOException Text)
        pure $ case src of
            Left e -> Left (file <> ": " <> show e)
            Right txt -> case parseLibrary txt of
                Left err -> Left (file <> ": " <> err)
                Right prog -> Right (Text.pack (dropExtension entry), prog)

{- | The libraries of several directories, over 'standardLibraries'. On a
name defined twice, the earlier directory wins, and any directory wins over
the standard library.
-}
loadLibraryDirectories :: [FilePath] -> IO (Either String TemplateLibraries)
loadLibraryDirectories paths = do
    results <- mapM loadLibraryDirectory paths
    pure $ case sequence results of
        Left err -> Left err
        Right tables -> Right (Map.unions (tables <> [standardLibraries]))

-------------------------------------------------------------------------------
-- Evaluation
-------------------------------------------------------------------------------

-- | What a template is evaluated with.
data TemplateEnv = TemplateEnv
    { teLibraries :: TemplateLibraries
    , teParams :: ProcessParams
    -- ^ Becomes the program's @$ctx@, one field per parameter.
    }

-- | The standard library and no parameter.
defaultTemplateEnv :: TemplateEnv
defaultTemplateEnv = TemplateEnv standardLibraries mempty

data TemplateError
    = TemplateParseError String
    | -- | The program uses @$ctx@ as a whole; a parameter is read by name.
      TemplateReadsWholeContext
    | -- | @$ctx.NAME@ is read and the operator supplied no value for it.
      TemplateParamNotSupplied ParamName
    | TemplateEvalError Tramaj.EvalError
    | -- | The program evaluated to a document, not a JSON value.
      TemplateNotAValue
    | -- | The value is not an agent description.
      TemplateNotAnAgent String
    | -- | Parameters read and not declared in the agent's @parameters@.
      TemplateUndeclaredParams [ParamName]
    | -- | Parameters read and declared with a scope other than @process@.
      TemplateNonProcessParams [ParamName]
    | -- | Parameters read and declared @secret@.
      TemplateSecretParams [ParamName]
    deriving (Show, Eq)

renderTemplateError :: TemplateError -> String
renderTemplateError = \case
    TemplateParseError err -> "tramaj parse error:\n" <> err
    TemplateReadsWholeContext ->
        "the template uses $ctx as a whole; read each parameter by name ($ctx.NAME) so that it can be checked against the agent's declared parameters"
    TemplateParamNotSupplied name ->
        "the template reads parameter '" <> Text.unpack name <> "', which has no value; supply one with --set " <> Text.unpack name <> "=VALUE (or --set-json, --pin, --params-file)"
    TemplateEvalError err -> "tramaj evaluation error: " <> renderEvalError err
    TemplateNotAValue -> "the template evaluates to a document; an agent template must evaluate to a JSON object"
    TemplateNotAnAgent err -> "the template does not evaluate to an agent: " <> err
    TemplateUndeclaredParams names ->
        "the template reads " <> listed names <> ", not declared in the agent's \"parameters\""
    TemplateNonProcessParams names ->
        "the template reads " <> listed names <> ", declared with a scope other than \"process\"; a template is evaluated once at load and can only read process-scope parameters"
    TemplateSecretParams names ->
        "the template reads " <> listed names <> ", declared secret; a secret value must not be written into an agent's configuration (bind it to a tool argument instead)"
  where
    listed [n] = "parameter '" <> Text.unpack n <> "'"
    listed ns = "parameters " <> List.intercalate ", " ["'" <> Text.unpack n <> "'" | n <- ns]

renderEvalError :: Tramaj.EvalError -> String
renderEvalError = \case
    Tramaj.UnboundName n -> "unbound name '" <> Text.unpack n <> "'"
    Tramaj.PathNotFound path -> "path not found: $" <> Text.unpack (Text.intercalate "." path)
    Tramaj.TypeMismatch msg -> Text.unpack msg
    Tramaj.UnknownLibrary n -> "unknown library '" <> Text.unpack n <> "' (libraries come from the directories listed as tramajLibraries in agents-exe.cfg.json)"
    Tramaj.ImportCycle n -> "import cycle through library '" <> Text.unpack n <> "'"
    Tramaj.InLibrary n e -> "in library '" <> Text.unpack n <> "': " <> renderEvalError e
    Tramaj.SymbolsUnavailable -> "symbols are not available: agent templates are evaluated in concrete mode"
    other -> show other

{- | Evaluate a template's source to the JSON value it denotes, without
looking at what the value is. Parameters are not checked against any
declaration here; 'evalAgentTemplate' does that.
-}
evalTemplate :: TemplateEnv -> Text -> Either TemplateError (Program, Aeson.Value)
evalTemplate env src = do
    prog <- either (Left . TemplateParseError . errorBundlePretty) Right (Tramaj.parseProgram src)
    out <- either (Left . classify) Right (Tramaj.evalProgram Tramaj.Concrete env.teLibraries ctx prog)
    case out of
        Tramaj.OValue v -> Right (prog, v)
        Tramaj.ONode _ -> Left TemplateNotAValue
  where
    ctx =
        Aeson.Object $
            Aeson.KeyMap.fromList
                [(Aeson.Key.fromText k, v.pvRawValue) | (k, v) <- Map.toList env.teParams]
    -- A root-level miss on $ctx.NAME is the operator's to fix, not the author's.
    classify (Tramaj.PathNotFound ("ctx" : name : _))
        | not (Map.member name env.teParams) = TemplateParamNotSupplied name
    classify e = TemplateEvalError e

{- | Evaluate an agent template: the JSON value it denotes and the agent that
value describes, once every parameter the program reads has been checked
against the agent's own @parameters@.
-}
evalAgentTemplate :: TemplateEnv -> Text -> Either TemplateError (Aeson.Value, AgentDescription)
evalAgentTemplate env src = do
    (prog, value) <- evalTemplate env src
    desc@(AgentDescription agent) <-
        either (Left . TemplateNotAnAgent) Right (Aeson.Types.parseEither Aeson.parseJSON value)
    let reads' = Tramaj.contextReads prog
        names = List.nub [name | (name : _) <- Set.toList reads']
        decls = Map.fromList [(d.paramName, d) | d <- fromMaybe [] agent.parameters]
        undeclared = [n | n <- names, not (Map.member n decls)]
        nonProcess = [n | n <- names, Just d <- [Map.lookup n decls], d.paramScope /= ScopeProcess]
        secret = [n | n <- names, Just d <- [Map.lookup n decls], d.paramSecret]
    if Set.member [] reads'
        then Left TemplateReadsWholeContext
        else case (undeclared, nonProcess, secret) of
            ([], [], []) -> Right (value, desc)
            (_ : _, _, _) -> Left (TemplateUndeclaredParams undeclared)
            (_, _ : _, _) -> Left (TemplateNonProcessParams nonProcess)
            (_, _, _) -> Left (TemplateSecretParams secret)

-- | Read and evaluate an agent template file.
readTemplateDescriptionFile :: TemplateEnv -> FilePath -> IO (Either String (Aeson.Value, AgentDescription))
readTemplateDescriptionFile env path = do
    src <- try (Text.IO.readFile path) :: IO (Either IOException Text)
    pure $ case src of
        Left e -> Left (show e)
        Right txt -> either (Left . renderTemplateError) Right (evalAgentTemplate env txt)

-------------------------------------------------------------------------------
-- Parameters a session supplies
-------------------------------------------------------------------------------

{- | A template that reads parameters the operator did not supply: the agent
it describes (evaluated with placeholder values, so only good for showing
its slug, announce and model), and the parameters still to supply.
-}
data TemplateProbe = TemplateProbe
    { tprAgent :: Agent
    , tprParams :: [TemplateParam]
    -- ^ In the order the agent declares them.
    , tprValues :: Map ParamName Aeson.Value
    -- ^ The values 'tprAgent' was evaluated with, for the parameters still to supply.
    }
    deriving (Show)

{- | Check a template's parameters the way loading it would, without
failing on the ones the operator did not supply: 'Nothing' when it reads
none that is missing (load it as usual), else what a caller has to supply.

The parameters are every @$ctx.NAME@ the program reads ('Tramaj.contextReads',
which over-reports a read in a branch that never runs), less those in
'teParams'. Their proposed values come from the template's annotations
('templateProposals'). To learn the agent's slug and the parameters'
declarations, the template is evaluated with a placeholder for each missing
value: its first proposed value when it has one, else an empty string, else
@0@, @false@, @[]@, @{}@, @null@, @"placeholder"@. When none of them evaluates to an agent,
the first one's error is the answer. The declarations that evaluation finds
can give a parameter a literal default (@{tag: "Given", ...}@): the template
is then evaluated again with each such default in place of its proposed
value or placeholder, and that agent is the answer when it evaluates. So a
parameter's value in the probe is its declared default, else its first
proposed value, else a placeholder. The declarations are checked as
'evalAgentTemplate' checks them, so a read of an undeclared, non-process or
secret parameter is refused here too.
-}
probeTemplate :: TemplateEnv -> Text -> Either TemplateError (Maybe TemplateProbe)
probeTemplate env src = do
    prog <- either (Left . TemplateParseError . errorBundlePretty) Right (Tramaj.parseProgram src)
    let reads' = Tramaj.contextReads prog
        names = List.nub [name | (name : _) <- Set.toList reads']
        missing = [n | n <- names, not (Map.member n env.teParams)]
        proposals = templateProposals env prog missing
    if Set.member [] reads'
        then Left TemplateReadsWholeContext
        else
            if null missing
                then Right Nothing
                else Just <$> withDefaults proposals missing
  where
    -- The last one is for a text that may not be empty, such as an image.
    placeholders = [Aeson.String "", Aeson.Number 0, Aeson.Bool False, Aeson.Array mempty, Aeson.Object mempty, Aeson.Null, Aeson.String "placeholder"]
    -- The declarations are only known once the template evaluates, so a
    -- first pass (proposed values, then placeholders) finds them; a second
    -- one puts the literal defaults first, and falls back on the first
    -- pass's agent when it evaluates to nothing.
    withDefaults proposals missing = do
        probe <- withPlaceholders proposals missing Map.empty placeholders Nothing
        let defaults = declaredDefaults probe.tprAgent missing
        if Map.null defaults
            then Right probe
            else either (const (Right probe)) Right (withPlaceholders proposals missing defaults placeholders Nothing)
    declaredDefaults :: Agent -> [ParamName] -> Map ParamName Aeson.Value
    declaredDefaults agent missing =
        Map.fromList
            [ (d.paramName, Aeson.String t)
            | d <- fromMaybe [] agent.parameters
            , d.paramName `elem` missing
            , Just (Given t) <- [d.paramDefault]
            ]
    withPlaceholders _ _ _ [] firstError = Left (fromMaybe (TemplateNotAnAgent "no placeholder value evaluates") firstError)
    withPlaceholders proposals missing defaults (p : ps) firstError =
        let valueFor n = case (Map.lookup n defaults, Map.lookup n proposals) of
                (Just v, _) -> v
                (_, Just (Proposal (v : _) _)) -> v
                _ -> p
            values = Map.fromList [(n, valueFor n) | n <- missing]
            filled = Map.union env.teParams (Map.map (`ProcessValue` False) values)
         in case evalAgentTemplate env{teParams = filled} src of
                Right (_, AgentDescription agent) -> Right (TemplateProbe agent (describe proposals agent missing) values)
                Left err -> withPlaceholders proposals missing defaults ps (maybe (Just err) Just firstError)
    describe :: Map ParamName Proposal -> Agent -> [ParamName] -> [TemplateParam]
    describe proposals agent missing =
        let declared = [d | d <- fromMaybe [] agent.parameters, d.paramName `elem` missing]
            undeclared = [n | n <- missing, n `notElem` map (.paramName) declared]
         in map (withProposal proposals . fromDecl) declared
                <> [withProposal proposals (TemplateParam n Nothing Nothing [] False []) | n <- undeclared]
    withProposal :: Map ParamName Proposal -> TemplateParam -> TemplateParam
    withProposal proposals tp = case Map.lookup tp.tpName proposals of
        Nothing -> tp
        Just pr -> tp{tpProposed = pr.prValues, tpClosed = pr.prClosed}
    fromDecl :: ParameterDecl -> TemplateParam
    fromDecl d =
        TemplateParam
            { tpName = d.paramName
            , tpDescription = d.paramDescription
            , tpDefault = case d.paramDefault of
                Just (Given t) -> Just (Aeson.String t)
                _ -> Nothing
            , tpProposed = []
            , tpClosed = False
            , tpUsedFor = []
            }

-------------------------------------------------------------------------------
-- Proposed values
-------------------------------------------------------------------------------

{- | The values a template proposes for one of its parameters, from its
annotations: tramaj constraints in agents-exe's vocabulary, emitted with
@!@ over the parameter and a list of values.

> !constraint("one-of", $ctx.model, ["gpt-4o-mini", "gpt-4o"])   -- closed
> !constraint("proposed", $ctx.model, ["gpt-4o-mini", "gpt-4o"]) -- open

@one-of@ says the value must be one of the list; @proposed@ only suggests
them, and any other value is accepted. Concrete evaluation (what loading a
template does) discards every @!@ statement, so annotations change nothing
for a template that is given its values.
-}
data Proposal = Proposal
    { prValues :: [Aeson.Value]
    -- ^ In the order the template lists them, without repeats.
    , prClosed :: Bool
    -- ^ Only these values are accepted (@one-of@).
    }
    deriving (Show, Eq)

-- | The constraint names of an annotation: @one-of@ and @proposed@.
proposalKindOneOf, proposalKindProposed :: Text
proposalKindOneOf = "one-of"
proposalKindProposed = "proposed"

{- | The proposed values of the given parameters (the ones nobody supplied),
by name; a parameter without an annotation is not in the map.

The template is evaluated symbolically: each of its 'annotationSlices'
(one @!@ statement and the bindings it needs, not the template's root), in
tramaj's symbolic mode, with 'teParams' as given and each missing parameter seeded as the
symbol @#ctx.NAME@. An annotation is a @one-of@ or @proposed@ constraint
whose first argument is that symbol (read with @$ctx.NAME@ or
@?ctx.NAME@) and whose second is an array. Other constraints are not
agents-exe's and are left alone. An annotation whose slice cannot be
evaluated (one that needs a missing value to be concrete, say) proposes
nothing.

A parameter with several annotations gets the values of all of them; it is
closed when one of them is @one-of@, and then only the @one-of@ values
count. An empty list proposes nothing.
-}
templateProposals :: TemplateEnv -> Program -> [ParamName] -> Map ParamName Proposal
templateProposals env prog missing =
    merge
        [ a
        | Right envelope <- map (Tramaj.runProgram Tramaj.Symbolic env.teLibraries ctx) (annotationSlices prog)
        , a <- annotations envelope
        ]
  where
    ctx =
        Aeson.Object $
            Aeson.KeyMap.fromList $
                [(Aeson.Key.fromText k, v.pvRawValue) | (k, v) <- Map.toList env.teParams, k `notElem` missing]
                    <> [(Aeson.Key.fromText n, symbolFor n) | n <- missing]
    symbolFor n = Aeson.object ["$sym" Aeson..= ("#ctx." <> n), "path" Aeson..= ([] :: [Text])]
    symbols = Map.fromList [("#ctx." <> n, n) | n <- missing]
    annotations :: Aeson.Value -> [(ParamName, Bool, [Aeson.Value])]
    annotations envelope = case envelope of
        Aeson.Object o
            | Just (Aeson.Array cs) <- Aeson.KeyMap.lookup "constraints" o ->
                [a | Just a <- map annotation (Vector.toList cs)]
        _ -> []
    annotation :: Aeson.Value -> Maybe (ParamName, Bool, [Aeson.Value])
    annotation (Aeson.Object c) = do
        Aeson.String kind <- Aeson.KeyMap.lookup "name" c
        closed <-
            if kind == proposalKindOneOf
                then Just True
                else if kind == proposalKindProposed then Just False else Nothing
        Aeson.Array args <- Aeson.KeyMap.lookup "arguments" c
        [Aeson.Object sym, Aeson.Array values] <- Just (Vector.toList args)
        Aeson.String sid <- Aeson.KeyMap.lookup "$sym" sym
        Aeson.Array path <- Aeson.KeyMap.lookup "path" sym
        name <- if null path then Map.lookup sid symbols else Nothing
        pure (name, closed, Vector.toList values)
    annotation _ = Nothing
    merge :: [(ParamName, Bool, [Aeson.Value])] -> Map ParamName Proposal
    merge anns =
        Map.fromList
            [ (n, Proposal (List.nub (concat [vs | (_, _, vs) <- counted])) closed)
            | n <- List.nub [n' | (n', _, vs) <- anns, not (null vs)]
            , let mine = [a | a@(n', _, _) <- anns, n' == n]
                  closed = or [c | (_, c, _) <- mine]
                  counted = if closed then [a | a@(_, True, _) <- mine] else mine
            ]

{- | The parts of a template its annotations need, one per @!@ statement:
the statements up to it, reduced to it and, going backwards from it, the
bindings it reads (a binding read only by the template's root, by another
annotation or by nothing is left out), over a @null@ root. A name counts as
read wherever it appears, under a lambda that rebinds it too, so a slice
may keep a binding it does not need, never drop one it does. Type
declarations are dropped and an annotated binding becomes a plain one.

Evaluating slices instead of the program is what lets the annotations be
read while a missing parameter is a symbol: the agent itself (a
@lookup($models, $ctx.model)@, an interpolation, a @branch@) usually needs a
concrete value, and the annotations do not. One slice per annotation, so
that one that cannot be evaluated symbolically costs only itself.
-}
annotationSlices :: Program -> [Program]
annotationSlices prog =
    [ ExpressionProgram (Tramaj.Ast.stmts (slice (take (i + 1) statements)) NullLit)
    | (i, SEmit _) <- zip [0 ..] statements
    ]
  where
    (statements, _root) = Tramaj.Ast.unlets (Tramaj.Ast.programRoot prog)
    -- The last statement is the annotation. foldr walks from it, so that a
    -- binding is seen after every statement that may read it.
    slice stmts' = fst (foldr step ([], Set.empty) (zip (replicate (length stmts' - 1) False <> [True]) stmts'))
    step (isTarget, stmt) (acc, needed) = case stmt of
        SEmit e | isTarget -> (SEmit e : acc, needed <> namesIn e)
        SLet n e
            | Set.member n needed -> (SLet n e : acc, Set.delete n needed <> namesIn e)
        SAnnotate n _ e
            | Set.member n needed -> (SLet n e : acc, Set.delete n needed <> namesIn e)
        _ -> (acc, needed)
    namesIn :: Expr -> Set.Set Text
    namesIn = Tramaj.everywhere $ \case
        Path n _ -> Set.singleton n
        _ -> Set.empty
