{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a session may type itself and what it may only choose from a list.

A session gives values to an agent's template (@template_params@,
"System.Agents.FileLoader.Template"). Without 'SessionValueRules' they may
end up anywhere in the agent, as they always could. With them, a value that
is not one of a closed list (@one-of@) in the agent's file may not decide
about a host directory, the network, a command or the name of a stored key,
and about a model's address or a container image only where the owner of the
server allows it, within bounds.

Where a value ends up is not read from the template, which can pass it
through functions, libraries and joined text. The template is evaluated
again with stand-ins in place of the typed values, and each part of the
agent that matters is compared ('agentParts'). A part that is the same for
the typed values and for two different stand-ins is one the file gives
whatever is typed. Any other part counts as typed, also where the typed value
only chose between two things written in the file. When a stand-in makes the
evaluation fail, nothing is known of the parts, and the agent is refused.

Every file of the agent's tree is looked at, helpers included, before
anything in it starts ("System.Agents.AgentTree").
-}
module System.Agents.SessionValues (
    -- * The rules
    SessionValueRules (..),
    listedOnly,
    ValueKind (..),
    kindName,
    ruleSummary,

    -- * Model addresses
    UrlBound (..),
    UrlPattern,
    parseUrlBound,
    parseModelAddress,
    addressAllowed,

    -- * Images
    imageReferenceProblem,

    -- * Looking at an agent
    SessionValues (..),
    splitValues,
    Evaluate,
    checkAgentValue,
    valueUses,
) where

import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as Text
import qualified Data.Vector as Vector

import System.Agents.Tools.Params.Types (ParamName, TemplateParam (..))

-------------------------------------------------------------------------------
-- The rules
-------------------------------------------------------------------------------

{- | What the owner of a server lets a session type. Everything that is not
named here is for lists only ('ValueKind').
-}
data SessionValueRules = SessionValueRules
    { svrModelUrls :: Maybe UrlBound
    -- ^ The model addresses a session may type; 'Nothing': none.
    , svrImages :: Bool
    -- ^ Whether a session may type an image, within @--session-sandbox-images@.
    }
    deriving (Show, Eq)

-- | Lists only, for every kind.
listedOnly :: SessionValueRules
listedOnly = SessionValueRules Nothing False

-- | What a part of an agent is, as far as a session's values are concerned.
data ValueKind
    = KindModel
    | KindModelUrl
    | KindImage
    | KindDirectory
    | KindNetwork
    | KindCommand
    | KindKey
    deriving (Show, Eq, Ord, Enum, Bounded)

-- | The name of a kind in the API.
kindName :: ValueKind -> Text
kindName = \case
    KindModel -> "model"
    KindModelUrl -> "model_url"
    KindImage -> "image"
    KindDirectory -> "directory"
    KindNetwork -> "network"
    KindCommand -> "command"
    KindKey -> "key"

kindWords :: ValueKind -> Text
kindWords = \case
    KindModel -> "the model's name"
    KindModelUrl -> "the model's address"
    KindImage -> "the container image"
    KindDirectory -> "a host directory or file"
    KindNetwork -> "the network"
    KindCommand -> "a command or what a tool may do"
    KindKey -> "the name of a stored key"

-- | For each kind, whether a session may type it (@typed@) or not (@list@).
ruleSummary :: SessionValueRules -> Aeson.Value
ruleSummary rules = Aeson.object [Key.fromText (kindName k) .= (if open k then "typed" else "list" :: Text) | k <- [KindModelUrl ..]]
  where
    open = \case
        KindModelUrl -> isJust rules.svrModelUrls
        KindImage -> rules.svrImages
        _ -> False

-------------------------------------------------------------------------------
-- Model addresses
-------------------------------------------------------------------------------

data UrlBound
    = -- | The owner wrote @any@.
      AnyUrl
    | UrlsMatching [UrlPattern]
    deriving (Show, Eq)

-- | An address in its parts. In a pattern, the host and port may be open.
data UrlPattern = UrlPattern
    { upScheme :: Text
    , upHost :: HostPattern
    , upPort :: Maybe Int
    -- ^ 'Nothing': any (@*@).
    , upPath :: [Text]
    -- ^ This path and those below it.
    }
    deriving (Show, Eq)

data HostPattern
    = HostExactly Text
    | -- | @*.example.com@: any name below it, not itself.
      HostBelow Text
    deriving (Show, Eq)

-- | The values of @--session-typed-model-urls@.
parseUrlBound :: [Text] -> Either Text UrlBound
parseUrlBound raws
    | null raws = Left "expected an address pattern, or any"
    | "any" `elem` raws = Right AnyUrl
    | otherwise = UrlsMatching <$> mapM one raws
  where
    one raw = either (\why -> Left (raw <> ": " <> why <> ". Expected https://HOST[:PORT][/PATH], where HOST may start with *. and PORT may be *, or the word any")) Right (parseAddress True raw)

{- | The address of a model that a session typed. Only what every reader of
it understands alike is accepted: no user info, no query, no encoded
characters, no dots that climb or end the host's name.
-}
parseModelAddress :: Text -> Either Text UrlPattern
parseModelAddress = parseAddress False

-- | Whether an address is within the bound; 'Left' says why it is none.
addressAllowed :: UrlBound -> Text -> Either Text Bool
addressAllowed bound raw = do
    address <- parseModelAddress raw
    pure $ case bound of
        AnyUrl -> True
        UrlsMatching patterns -> any (`covers` address) patterns
  where
    covers :: UrlPattern -> UrlPattern -> Bool
    covers p a =
        p.upScheme == a.upScheme
            && maybe True ((== a.upPort) . Just) p.upPort
            && take (length p.upPath) a.upPath == p.upPath
            && case (p.upHost, a.upHost) of
                (HostExactly h, HostExactly h') -> h == h'
                (HostBelow h, HostExactly h') -> ("." <> h) `Text.isSuffixOf` h'
                _ -> False

parseAddress :: Bool -> Text -> Either Text UrlPattern
parseAddress isPattern raw = do
    check (Text.all visible raw) "it has a space or a character that is not plain ASCII"
    (scheme, rest) <- case Text.breakOn "://" raw of
        (s, r)
            | not (Text.null r), Text.toLower s `elem` ["http", "https"] -> Right (Text.toLower s, Text.drop 3 r)
        _ -> Left "it does not start with http:// or https://"
    check (not (Text.any (== '@') rest)) "it has user info or an @"
    check (not (Text.any (`elem` ("?#" :: String)) rest)) "it has a query or a fragment"
    check (not (Text.any (`elem` ("%\\" :: String)) rest)) "it has an encoded character or a backslash"
    let (authority, path) = Text.break (== '/') rest
    (hostText, portText) <- splitPort authority
    host <- parseHost (Text.toLower hostText)
    port <- case portText of
        Nothing -> Right (Just (if scheme == "https" then 443 else 80))
        Just "*" | isPattern -> Right Nothing
        Just t -> case Text.decimal t of
            Right (n, "") | n > (0 :: Integer), n <= 65535, Text.length t <= 5 -> Right (Just (fromInteger n))
            _ -> Left "its port is not a number from 1 to 65535"
    UrlPattern scheme host port <$> parsePath path
  where
    visible c = isAscii c && c > ' ' && c < '\DEL'
    check ok why = if ok then Right () else Left why

    splitPort authority
        | Just inside <- Text.stripPrefix "[" authority
        , (address, after) <- Text.breakOn "]" inside
        , not (Text.null after) = case Text.drop 1 after of
            "" -> Right ("[" <> address <> "]", Nothing)
            more | Just p <- Text.stripPrefix ":" more -> Right ("[" <> address <> "]", Just p)
            _ -> Left "its host cannot be read"
        | otherwise = case Text.breakOn ":" authority of
            (h, "") -> Right (h, Nothing)
            (h, p) -> Right (h, Just (Text.drop 1 p))

    parseHost h
        | Just inside <- Text.stripPrefix "[" h >>= Text.stripSuffix "]" = do
            check (Text.any (== ':') inside && Text.all (\c -> isHexDigit c || c `elem` (":." :: String)) inside) "its host cannot be read"
            Right (HostExactly h)
        | isPattern, Just below <- Text.stripPrefix "*." h = HostBelow <$> name below
        | isPattern, h == "*" = Left "a pattern names a host; write any to allow every address"
        | otherwise = HostExactly <$> name h
    name h = do
        check (not (Text.null h)) "it has no host"
        check (not ("." `Text.isSuffixOf` h)) "its host ends in a dot"
        check (Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("-._" :: String)) h && "" `notElem` Text.splitOn "." h) "its host cannot be read"
        Right h

    parsePath path = do
        let given = if isPattern then fromMaybe path (Text.stripSuffix "/*" path) else path
            segments = case reverse (drop 1 (Text.splitOn "/" given)) of
                ("" : before) -> reverse before
                all' -> reverse all'
        check (Text.all (\c -> isAlphaNum c || c `elem` ("-._~:+,=/" :: String)) given) "its path has a character that is not accepted"
        check (not (any (`elem` ["", ".", ".."]) segments)) "its path has an empty part or dots that climb"
        Right segments

-------------------------------------------------------------------------------
-- Images
-------------------------------------------------------------------------------

{- | Why a typed image is no plain reference to an image,
@[HOST[:PORT]/]NAME[:TAG][\@DIGEST]@. Podman also takes files and other
places (@docker-archive:/path@, @dir:/path@), which are not for a session.
-}
imageReferenceProblem :: Text -> Maybe Text
imageReferenceProblem image
    | plain = Nothing
    | otherwise = Just "it is not a plain image reference, [HOST[:PORT]/]NAME[:TAG][@DIGEST]"
  where
    (reference, digest) = Text.breakOn "@" image
    plain = digestOk && case Text.splitOn "/" reference of
        [] -> False
        [only] -> lastOk only
        (registry : more) -> registryOk registry && all nameOk (init more) && lastOk (last more) && length more >= 1
    digestOk = Text.null digest || maybe False (\h -> Text.length h == 64 && Text.all isHexDigit h) (Text.stripPrefix "@sha256:" digest)
    registryOk r = case Text.breakOn ":" r of
        (h, "") -> nameOk (Text.toLower h)
        (h, p) -> nameOk (Text.toLower h) && Text.length p > 1 && Text.all isDigit (Text.drop 1 p)
    lastOk l = case Text.breakOn ":" l of
        (n, "") -> nameOk n
        (n, t) -> nameOk n && n `notElem` transports && Text.length t > 1 && Text.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-._" :: String))) (Text.drop 1 t)
    nameOk n = case Text.uncons n of
        Just (c, _) -> (isAsciiLower c || isDigit c) && Text.all (\x -> isAsciiLower x || isDigit x || x `elem` ("-._" :: String)) n && not (".." `Text.isInfixOf` n)
        Nothing -> False
    transports = ["atomic", "containers-storage", "dir", "docker", "docker-archive", "docker-daemon", "oci", "oci-archive", "ostree", "sif", "tarball"]

-------------------------------------------------------------------------------
-- Looking at an agent
-------------------------------------------------------------------------------

-- | The values of one session, for the check of its agent's files.
data SessionValues = SessionValues
    { svRules :: SessionValueRules
    , svImageAllowed :: Text -> Bool
    -- ^ @--session-sandbox-images@.
    , svChosen :: Map ParamName Aeson.Value
    -- ^ Those that are in the closed list of their parameter.
    , svTyped :: Map ParamName Aeson.Value
    , svRootSource :: Text
    -- ^ The root's template, as the host read it.
    , svPlaceholders :: Bool
    {- ^ The values are placeholders, to look at a file before any session:
    what they decide counts, not whether they are within the bounds.
    -}
    }

{- | The values chosen from a closed list, and the typed ones. A value kept
with a session from before its parameter had this list counts as typed.
-}
splitValues :: [TemplateParam] -> Map ParamName Aeson.Value -> (Map ParamName Aeson.Value, Map ParamName Aeson.Value)
splitValues params = Map.partitionWithKey (\n v -> or [v `elem` p.tpProposed | p <- params, p.tpName == n, p.tpClosed])

{- | The JSON an agent's file gives for a session's values, next to the
operator's. Constant for a file that is no template.
-}
type Evaluate = Map ParamName Aeson.Value -> Either Text Aeson.Value

{- | Why one agent's file is refused for these values. Otherwise, whether its
model's address is a typed one: no stored key may go there, and no redirect
may be followed from there.
-}
checkAgentValue :: SessionValues -> Evaluate -> Aeson.Value -> Either [Text] Bool
checkAgentValue sv evaluate agent
    | Map.null sv.svTyped = Right False
    | otherwise = case mapM partsWith (standInRounds sv.svTyped) of
        Left why -> Left ["it cannot be told what the typed " <> named (Map.keys sv.svTyped) <> " would decide, as the file does not evaluate with another value (" <> why <> "): with " <> listedOption <> ", " <> giveList (Map.keys sv.svTyped)]
        Right others ->
            let typed = differing actual others
                problems = concatMap problem typed
             in if null problems then Right (any ((== KindModelUrl) . fst) typed) else Left (nub problems)
  where
    allValues = Map.union sv.svTyped sv.svChosen
    actual = agentParts allValues agent
    partsWith typed = let values = Map.union typed sv.svChosen in agentParts values <$> evaluate values

    problem :: Part -> [Text]
    problem part@(kind, place) = case kind of
        KindModel -> []
        KindModelUrl -> case sv.svRules.svrModelUrls of
            Nothing -> [onlyListed part (" (or the server's owner allows typed ones with " <> urlOption <> ")")]
            Just _ | sv.svPlaceholders -> storedKey part
            Just bound -> case Map.lookup part actual of
                Just (Aeson.String url) -> case addressAllowed bound url of
                    Left why -> [uses part <> ", but it is not accepted as a typed address: " <> why <> " (" <> urlOption <> ")"]
                    Right False -> [uses part <> ", but " <> url <> " is not one of the addresses " <> urlOption <> " allows"]
                    Right True -> storedKey part
                _ -> [uses part <> ", which is no text then"]
        KindImage
            | not sv.svRules.svrImages -> [onlyListed part (" (or the server's owner allows typed ones with " <> imageOption <> ")")]
            | sv.svPlaceholders -> []
            | otherwise -> case Map.lookup part actual of
                Just (Aeson.String image)
                    | Just why <- imageReferenceProblem image -> [uses part <> ", but " <> image <> " is not accepted as a typed image: " <> why <> " (" <> imageOption <> ")"]
                    | not (sv.svImageAllowed image) -> [uses part <> ", but the image " <> image <> " is not allowed by --session-sandbox-images"]
                    | otherwise -> []
                _ -> [onlyListed (KindCommand, place) ""]
        _ -> [onlyListed part ""]

    storedKey part = case Map.lookup (KindKey, "apiKeyId") actual of
        Just (Aeson.String keyId)
            | not (Text.null keyId) -> [uses part <> ", and a typed address never gets a key stored on the server, but the agent names one (apiKeyId): set \"apiKeyId\": \"\", and \"apiKeyParam\" for a key that comes with the session (" <> urlOption <> ")"]
        _ -> []

    uses part@(kind, place) = "the typed " <> named (namesOf part) <> " decides " <> kindWords kind <> " (" <> place <> ")"
    onlyListed part more = uses part <> ": with " <> listedOption <> ", " <> giveList (namesOf part) <> more

    -- Which of the typed values it is: those that change the part alone.
    namesOf part = case [n | n <- names, any changes (standInRounds (Map.restrictKeys sv.svTyped (Set.singleton n)))] of
        [] -> names
        some -> some
      where
        names = Map.keys sv.svTyped
        changes changed = either (const True) ((/= Map.lookup part actual) . Map.lookup part) (partsWith (Map.union changed sv.svTyped))

named :: [ParamName] -> Text
named = \case
    [n] -> "value '" <> n <> "'"
    ns -> "values " <> Text.intercalate ", " ["'" <> n <> "'" | n <- ns]

giveList :: [ParamName] -> Text
giveList names = "it may only be chosen from a list in the agent's file, such as !constraint(\"one-of\", $ctx." <> maybe "NAME" fst (Map.minViewWithKey (Map.fromList [(n, ()) | n <- names]) >>= Just . fst) <> ", [...])"

listedOption, urlOption, imageOption :: Text
listedOption = "--session-values-listed"
urlOption = "--session-typed-model-urls"
imageOption = "--session-typed-images"

{- | What kinds of thing a value decides about in an agent's files, each with
the JSON it evaluates to for the given values. A closed parameter is tried
with its choices. Best effort, for showing only: what does not evaluate says
nothing.
-}
valueUses :: [(Evaluate, Aeson.Value)] -> Map ParamName Aeson.Value -> TemplateParam -> [ValueKind]
valueUses files values param =
    Set.toAscList . Set.fromList $
        [ kind
        | (evaluate, agent) <- files
        , let base = agentParts values agent
        , other <- candidates
        , let changed = Map.insert param.tpName other values
        , Right value <- [evaluate changed]
        , (kind, _) <- differing base [agentParts changed value]
        ]
  where
    candidates = [v | param.tpClosed, v <- param.tpProposed] <> maybe [] standIns (Map.lookup param.tpName values)

-------------------------------------------------------------------------------
-- Stand-ins
-------------------------------------------------------------------------------

{- | What to put in place of a typed value, of its own type. Two that share
nothing (true and false for a boolean), so that a part that is equal for both
and for the typed value does not come from it, even when somebody types a
stand-in.
-}
standIns :: Aeson.Value -> [Aeson.Value]
standIns = \case
    Aeson.Number _ -> [Aeson.Number 7, Aeson.Number 1009]
    Aeson.Bool _ -> [Aeson.Bool True, Aeson.Bool False]
    Aeson.Array _ -> [Aeson.toJSON ["stand-in-1" :: Text], Aeson.toJSON ["Xy" :: Text], Aeson.Array mempty]
    Aeson.Object _ -> [Aeson.object ["stand-in-1" .= ("stand-in-1" :: Text)], Aeson.object ["Xy" .= ("Xy" :: Text)], Aeson.object []]
    _ -> ["stand-in-1", "Xy"]

-- | Every typed value replaced, as many times as the longest list of stand-ins asks.
standInRounds :: Map ParamName Aeson.Value -> [Map ParamName Aeson.Value]
standInRounds typed = [Map.map (\v -> let s = standIns v in s !! (i `mod` length s)) typed | i <- [0 .. rounds - 1]]
  where
    rounds = maximum (0 : map (length . standIns) (Map.elems typed))

-------------------------------------------------------------------------------
-- The parts of an agent
-------------------------------------------------------------------------------

-- | A kind, and where in the agent's file.
type Part = (ValueKind, Text)

-- | The parts that are not the same in all of them.
differing :: Map Part Aeson.Value -> [Map Part Aeson.Value] -> [Part]
differing actual others = Set.toList (Set.fromList [p | other <- others, p <- Map.keys (Map.union actual other), Map.lookup p actual /= Map.lookup p other])

{- | The parts of an agent's JSON that matter to 'SessionValueRules'. Each is
compared as a whole, so that an entry that appears, goes or moves counts. What
is not here (prompts, limits, the arguments bound to a tool) may be typed.

A parameter that is read by name where the agent loads (an MCP server's
@env@) is replaced by its value first.
-}
agentParts :: Map ParamName Aeson.Value -> Aeson.Value -> Map Part Aeson.Value
agentParts values description =
    Map.fromList $
        [((kind, key), v) | (kind, key) <- whole, Just v <- [field key agent]]
            <> [((KindDirectory, "extraAgents"), each (dropTop ["with"]) v) | Just v <- [field "extraAgents" agent]]
            <> [((kind, key), eachToolbox (dropTop quiet) v) | (kind, key) <- tools, Just v <- [field key agent]]
            <> [((kind, "builtinToolboxes"), pick v) | Just v <- [field "builtinToolboxes" agent], (kind, pick) <- builtin]
            <> [((KindCommand, "parameters"), v) | Just v <- [readDefaults =<< field "parameters" agent]]
            <> sandboxParts
  where
    agent = bound (fromMaybe Aeson.Null (field "contents" description))
    whole =
        [ (KindModel, "modelName")
        , (KindModelUrl, "modelUrl")
        , (KindKey, "apiKeyId")
        , (KindDirectory, "toolDirectory")
        , (KindDirectory, "fileSandboxes")
        , (KindDirectory, "skillSources")
        , (KindCommand, "toolCallPolicyConfig")
        ]
    tools = [(KindCommand, "bashToolboxes"), (KindCommand, "mcpServers"), (KindNetwork, "openApiToolboxes"), (KindNetwork, "postgrestToolboxes")]

    directoryKeys = ["FileSandbox", "Versioning"]
    networkKeys = ["AllowedHosts", "DeniedHosts", "HttpMode"]
    builtin =
        [ (KindDirectory, eachToolbox (keepKeys directoryKeys))
        , (KindNetwork, eachToolbox (keepKeys networkKeys))
        , (KindCommand, eachToolbox (dropTop (directoryKeys <> networkKeys <> quiet)))
        ]
    -- The words and the time limits of a tool, and the arguments bound to it.
    quiet = ["Description", "description", "Activation", "activation", "Bindings", "bindings", "CommandTimeoutSeconds", "MaxCommandTimeoutSeconds", "MaxMemoryMB", "MaxExecutionTimeSeconds", "MaxClientWaitSeconds"]

    eachToolbox f = each (onContents f)
    each f = \case
        Aeson.Array entries -> Aeson.Array (fmap f entries)
        v -> v
    onContents f = \case
        Aeson.Object o | Just v <- KeyMap.lookup "contents" o -> Aeson.Object (KeyMap.insert "contents" (f v) o)
        v -> v
    keepKeys keys = \case
        Aeson.Object o -> Aeson.Object (KeyMap.filterWithKey (\k _ -> Key.toText k `elem` (keys :: [Text])) o)
        _ -> Aeson.Null
    dropTop keys = \case
        Aeson.Object o -> Aeson.Object (KeyMap.filterWithKey (\k _ -> Key.toText k `notElem` (keys :: [Text])) o)
        v -> v

    -- In a container or on the host: that is about what a command may do.
    sandboxParts = case field "sessionSandbox" agent of
        Nothing -> []
        Just sandbox ->
            ((KindCommand, "sessionSandbox"), Aeson.Bool True)
                : [ ((kind, "sessionSandbox." <> key), v)
                  | (kind, key) <- [(KindImage, "image"), (KindNetwork, "net"), (KindDirectory, "mounts"), (KindCommand, "capAdd")]
                  , Just v <- [field key sandbox]
                  ]

    -- The defaults that are read from a file, a command or a stored key.
    readDefaults = \case
        Aeson.Array decls -> case [d | decl <- toList decls, Just d <- [field "default" decl], field "tag" d /= Just "Given"] of
            [] -> Nothing
            ds -> Just (Aeson.Array (Vector.fromList ds))
        _ -> Nothing

    bound = \case
        Aeson.Object o
            | KeyMap.lookup "tag" o `elem` [Just "Param", Just "ParamSource"]
            , Just (Aeson.String n) <- KeyMap.lookup "contents" o
            , Just v <- Map.lookup n values ->
                Aeson.object ["value" .= v]
            | otherwise -> Aeson.Object (fmap bound o)
        Aeson.Array xs -> Aeson.Array (fmap bound xs)
        v -> v

-- | A field that is there and not null.
field :: Text -> Aeson.Value -> Maybe Aeson.Value
field key = \case
    Aeson.Object o | Just v <- KeyMap.lookup (Key.fromText key) o, v /= Aeson.Null -> Just v
    _ -> Nothing
