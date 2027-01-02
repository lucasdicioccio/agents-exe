{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- | The bodies of the HTTP API, as types.

These carry both the JSON encoding the API has always used and an OpenAPI
schema, so that @\/openapi.json@ describes the real shapes rather than
free-form objects. A client that has never heard of agents-exe can read the
document and drive the server from it.

The conversation itself (the @session@ field of 'SessionBody') stays
opaque: its turn tree is large and belongs to the library, not to the HTTP
protocol. Everything a caller must send or match on has a full schema.
-}
module AgentsServer.Types (
    -- * Requests
    CreateSessionBody (..),
    MessageBody (..),
    ResumeBody (..),
    ContinuationBody (..),
    SetParamsBody (..),
    MediaItem (..),

    -- * Responses
    ErrorBody (..),
    HealthBody (..),
    ServerBody (..),
    NarrowBody (..),
    AgentBody (..),
    ModelAddressRequest (..),
    ModelAddressBody (..),
    HelperAddressBody (..),
    SessionMetaBody (..),
    RenameBody (..),
    SessionBody (..),
    SessionListBody (..),
    PendingBody (..),
    DeletePlanBody (..),
    DeletedBody (..),
    DeferredCallBody (..),
    DeferredScriptBody (..),
    MailPostBody (..),
    MailListBody (..),
    MailDroppedBody (..),
    ForkBody (..),
    ContinueBody (..),
    BudgetDecisionBody (..),
    BudgetBody (..),
    BudgetAnswerBody (..),
    RawJson (..),
    ToolListBody (..),

    -- * Encoding shared by the two
    bodyOptions,
    bodySchemaOptions,
) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isUpper, toLower)
import Data.Map.Strict (Map)
import qualified Data.HashMap.Strict.InsOrd.Compat as InsOrd
import Data.OpenApi (
    NamedSchema (..),
    OpenApiType (..),
    SchemaOptions (..),
    ToSchema (..),
    declareSchemaRef,
    defaultSchemaOptions,
    genericDeclareNamedSchema,
 )
import qualified Data.OpenApi as OpenApi
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Web.HttpApiData (FromHttpApiData (..), ToHttpApiData (..))

import System.Agents.Base (DeclaredToolSpec)
import System.Agents.FailureCause (allFailureCodes, failureCodeMeaning, failureCodeText)
import System.Agents.Session.Base (ContinuationToken (..), SessionId (..))

-------------------------------------------------------------------------------
-- Field naming
-------------------------------------------------------------------------------

{- | Drop a record's prefix and snake_case the rest: @csParentSessionId@
becomes @parent_session_id@.
-}
fieldName :: Int -> String -> String
fieldName n = snake . drop n
  where
    snake [] = []
    snake (c : cs) = toLower c : concatMap sep cs
    sep c
        | isUpper c = ['_', toLower c]
        | otherwise = [c]

-- | Aeson encoding of a body whose fields carry an @n@-character prefix.
bodyOptions :: Int -> Aeson.Options
bodyOptions n = Aeson.defaultOptions{Aeson.fieldLabelModifier = fieldName n}

-- | The matching OpenAPI naming, so schema and encoding cannot disagree.
bodySchemaOptions :: Int -> SchemaOptions
bodySchemaOptions n = defaultSchemaOptions{fieldLabelModifier = fieldName n}

{- | A JSON value this protocol carries but does not model: a stored agent's
configuration, a tool call's arguments. An empty schema accepts any value.
-}
newtype RawJson = RawJson {unRawJson :: Aeson.Value}
    deriving (Show, Eq)

instance Aeson.ToJSON RawJson where
    toJSON = unRawJson

instance Aeson.FromJSON RawJson where
    parseJSON = pure . RawJson

instance ToSchema RawJson where
    declareNamedSchema _ = pure $ NamedSchema Nothing mempty

-- | A free-form JSON object, described rather than modelled.
opaqueObject :: Text -> OpenApi.Schema
opaqueObject description =
    mempty
        { OpenApi._schemaType = Just OpenApiObject
        , OpenApi._schemaDescription = Just description
        }

{- | Describe a generated schema's fields. openapi3 does not read Haddock,
and a document whose fields carry no explanation is only half of one.
-}
withFieldDocs :: [(Text, OpenApi.Schema -> OpenApi.Schema)] -> NamedSchema -> NamedSchema
withFieldDocs edits (NamedSchema n s) =
    NamedSchema n s{OpenApi._schemaProperties = foldl' apply (OpenApi._schemaProperties s) edits}
  where
    apply props (field, f) = InsOrd.adjust (inline f) field props
    inline f (OpenApi.Inline sc) = OpenApi.Inline (f sc)
    inline _ referenced = referenced

-- | Explain a field.
says :: Text -> OpenApi.Schema -> OpenApi.Schema
says d sc = sc{OpenApi._schemaDescription = Just d}

-- | Explain a field and list the values it accepts.
oneOfValues :: Text -> [Text] -> OpenApi.Schema -> OpenApi.Schema
oneOfValues d values sc =
    (says d sc){OpenApi._schemaEnum = Just (map Aeson.String values)}

{- | Session ids travel as UUID strings. Orphan instances: 'SessionId' is a
library type, and only the HTTP layer needs to describe it.
-}
instance ToSchema SessionId where
    declareNamedSchema _ = pure $ NamedSchema (Just "SessionId") uuidSchema

instance OpenApi.ToParamSchema SessionId where
    toParamSchema _ =
        mempty
            { OpenApi._schemaType = Just OpenApiString
            , OpenApi._schemaFormat = Just "uuid"
            }

uuidSchema :: OpenApi.Schema
uuidSchema =
    mempty
        { OpenApi._schemaType = Just OpenApiString
        , OpenApi._schemaFormat = Just "uuid"
        , OpenApi._schemaDescription = Just "A session id."
        }

instance FromHttpApiData SessionId where
    parseUrlPiece = fmap SessionId . parseUrlPiece

instance ToHttpApiData SessionId where
    toUrlPiece (SessionId uuid) = toUrlPiece uuid

instance ToSchema ContinuationToken where
    declareNamedSchema _ =
        pure $
            NamedSchema (Just "ContinuationToken") $
                uuidSchema{OpenApi._schemaDescription = Just "A token naming one deferred tool call."}

instance OpenApi.ToParamSchema ContinuationToken where
    toParamSchema _ =
        mempty
            { OpenApi._schemaType = Just OpenApiString
            , OpenApi._schemaFormat = Just "uuid"
            }

instance FromHttpApiData ContinuationToken where
    parseUrlPiece = fmap ContinuationToken . parseUrlPiece

instance ToHttpApiData ContinuationToken where
    toUrlPiece (ContinuationToken uuid) = toUrlPiece uuid

-------------------------------------------------------------------------------
-- Requests
-------------------------------------------------------------------------------

-- | The @params@ field several request bodies share: parameter name to value.
paramsDoc :: OpenApi.Schema -> OpenApi.Schema
paramsDoc =
    says
        "Parameter values, by name (see the agent's `params` in GET /v1/agents). \
        \A null value clears a session-scope value. Session-scope values are kept \
        \with the session; secret ones only in memory. A session token cannot set them. \
        \The agent's `llm_key`, if it has one, is given here, under the name it says."

{- | A tool declared by schema only, as a session's @tools@ entry: the shape
of a @DeclaredToolbox@ tool (and of an MCP @tools/list@ entry). Orphan
instance: the type belongs to the library.
-}
instance ToSchema DeclaredToolSpec where
    declareNamedSchema _ =
        pure $
            NamedSchema (Just "DeclaredTool") $
                mempty
                    { OpenApi._schemaType = Just OpenApiObject
                    , OpenApi._schemaDescription =
                        Just
                            "A tool declared by its schema only, which the server never runs: \
                            \every call to it is deferred, for the client to run and complete \
                            \with POST /v1/continuations/{token}."
                    , OpenApi._schemaRequired = ["name"]
                    , OpenApi._schemaProperties =
                        [
                            ( "name"
                            , OpenApi.Inline $
                                mempty
                                    { OpenApi._schemaType = Just OpenApiString
                                    , OpenApi._schemaPattern = Just "^[A-Za-z0-9_-]{1,64}$"
                                    , OpenApi._schemaDescription = Just "The name the model calls the tool by."
                                    }
                            )
                        ,
                            ( "description"
                            , OpenApi.Inline $
                                mempty
                                    { OpenApi._schemaType = Just OpenApiString
                                    , OpenApi._schemaDescription = Just "What the model is told the tool does. Default empty."
                                    }
                            )
                        , ("inputSchema", OpenApi.Inline (opaqueObject "A JSON Schema of \"type\": \"object\" for the arguments; each property is passed to the model verbatim. Default: no arguments."))
                        ]
                    }

-- | An image or other attachment sent with a prompt.
data MediaItem = MediaItem
    { miMime :: Text
    , miBase64 :: Text
    , miFilename :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON MediaItem where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON MediaItem where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema MediaItem where
    declareNamedSchema = genericDeclareNamedSchema (bodySchemaOptions 2)

-- | @POST \/v1\/sessions@.
data CreateSessionBody = CreateSessionBody
    { csAgent :: Text
    -- ^ The slug of the agent to run; see @GET \/v1\/agents@.
    , csPrompt :: Maybe Text
    -- ^ Absent (and no 'csMedia'): create an idle session with no turn at
    -- all, ready for a later message or 'resume' (G2).
    , csMedia :: Maybe [MediaItem]
    , csRun :: Maybe Text
    -- ^ @none@, @step@, or @until_blocked@ (the default).
    , csParent :: Maybe SessionId
    {- ^ Record the new session as a child of this one (lineage only:
    the child does not report back to it). The caller must be able to see
    the parent; the child is then listed through it (@?parent=@). This is
    what 'System.Agents.Host.Client.createSessionAsChild' and
    'System.Agents.Host.Client.spawnSession' send over HTTP.
    -}
    , csParams :: Maybe (Map Text RawJson)
    , csSeal :: Maybe Bool
    -- ^ Seal the session: its conversation is no longer readable through the API.
    , csSessionToken :: Maybe Bool
    -- ^ Mint a token scoped to this session; shown once, in the answer's @session_token@.
    , csTools :: Maybe [DeclaredToolSpec]
    {- ^ Tools for this session only, on top of the agent's own: declared by
    schema, every call deferred. Kept with the session and inherited by a fork.
    -}
    , csName :: Maybe Text
    -- ^ A name for the session, as @PUT \/v1\/sessions\/:id\/name@ takes it.
    , csTemplateParams :: Maybe (Map Text RawJson)
    {- ^ Values for the parameters the agent's @.tramaj@ template reads and
    the operator did not supply (the agent's @template_parameters@).
    -}
    , csNarrow :: Maybe NarrowBody
    -- ^ What this session goes without, for an agent whose file says @sessionNarrowing: true@.
    , csSandboxFrom :: Maybe SessionId
    -- ^ An earlier session, whose sandbox's files this one's sandbox starts with.
    , csExpectedModelAddress :: Maybe Text
    -- ^ The only address the session may call its model at.
    , csBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON CreateSessionBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON CreateSessionBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema CreateSessionBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("agent", says "The slug of the agent to run; GET /v1/agents lists them.")
            , ("prompt", says "What to ask the agent. Absent: create an idle session with no turn yet.")
            , ("run", oneOfValues "How far the run should go." ["none", "step", "until_blocked"])
            , ("parent", says "Record the new session as a child of this session (lineage only). The caller must be able to see it.")
            , ("params", paramsDoc)
            , ("seal", says "Default false. Seal the session so its conversation cannot be read back through the API.")
            , ("session_token", says "Default false. Mint a bearer token limited to this session; the answer carries it once, as `session_token`. Needs --auth-tokens.")
            ,
                ( "tools"
                , says
                    "Tools for this session only, added to the agent's own: each declared by its \
                    \schema, like a DeclaredToolbox tool, and every call to one deferred (status \
                    \waiting_external, GET /v1/sessions/{id}/pending, POST /v1/continuations/{token}). \
                    \Kept with the session across restarts and inherited by a fork; a message cannot \
                    \change them. A name the agent's tools already have, or one given twice, answers \
                    \422 tool_name_clash."
                )
            , ("narrow", says "Narrow this session: take tools away, add text after the system prompt. Only for an agent whose file says sessionNarrowing: true (403 narrowing_not_allowed otherwise). It cannot be changed afterwards. A server older than this ignores it: look for session_narrowing in GET /v1/server first.")
            ,
                ( "sandbox_from"
                , says
                    "An earlier session of the same owner: this session's sandbox starts with a copy of \
                    \its files, as they are when the request is handled (its run may go on meanwhile), \
                    \instead of the bare image. Nothing else comes from it: not its conversation, its \
                    \parameters or its secrets; a file it wrote a secret to is copied like any other. \
                    \This agent's own sessionSandbox decides the network, the resources and the mounts. \
                    \The answer's `sandbox_from` says what was copied: session_id, snapshot, taken_at, \
                    \turn_count, changes_lost. 404 unknown_session (also for another owner's), 422 \
                    \agent_without_sandbox, 409 source_without_sandbox (none, or never started), 409 \
                    \source_sandbox_gone, 422 sandbox_mismatch (another image, or more files than this \
                    \agent's sessions may write), 409 sandbox_elsewhere, 503 sandbox_failed. A server \
                    \older than this ignores it: look for sandbox_from in GET /v1/server first."
                )
            , ("expected_model_address", expectedAddressDoc "With an agent that would call another one, nothing is created.")
            , ("budget", budgetDoc "A session created without one reports to the server's own buckette, if it has one. Under a parent that has one, the parent's is used.")
            , ("budget", budgetDoc "A session created without one reports to the server's own buckette, if it has one. Under a parent that has one, the parent's is used.")
            , ("name", says "A name for the session, shown by the UIs instead of its agent: trimmed, at most 120 characters, no control characters (422 invalid_name). Change it with PUT /v1/sessions/{id}/name.")
            ,
                ( "template_params"
                , says
                    "For an agent whose file is a .tramaj template reading parameters the operator did \
                    \not supply (its template_parameters in GET /v1/agents): a value for each, by name. \
                    \The template is evaluated with them as --set-json NAME=VALUE would pass them (a JSON \
                    \string as --set), and they are pinned on the session: kept across restarts and \
                    \inherited by a fork. 422 template_params_required when one is missing, \
                    \unknown_template_params for a name the template does not ask for (or any name for \
                    \another agent), template_failed when the agent does not load with them."
                )
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @POST \/v1\/sessions\/:id\/messages@.
data MessageBody = MessageBody
    { mbPrompt :: Text
    , mbMedia :: Maybe [MediaItem]
    , mbRun :: Maybe Text
    , mbInterrupt :: Maybe Bool
    , mbParams :: Maybe (Map Text RawJson)
    , mbBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON MessageBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON MessageBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema MessageBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("prompt", says "The next message in this conversation.")
            , ("run", oneOfValues "How far the run should go. During a run: until_blocked starts the next run if the one that is going does not read the message, the others do not." ["none", "step", "until_blocked"])
            ,
                ( "interrupt"
                , says
                    "Only against a running session (default false): instead of 409 \
                    \not_accepting_messages, detach its attached tool calls (and, with \
                    \the agent's interruptCompletions on, cancel an in-flight LLM call) \
                    \and ask the model again with this message folded in."
                )
            , ("params", paramsDoc)
            , ("budget", budgetDoc "Refused for the holder of a session token (403 forbidden_budget).")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @POST \/v1\/sessions\/:id\/resume@.
data ResumeBody = ResumeBody
    { rbMode :: Maybe Text
    -- ^ @step@ or @until_blocked@ (the default).
    , rbParams :: Maybe (Map Text RawJson)
    , rbExpectedModelAddress :: Maybe Text
    -- ^ The only address the session may call its model at, from now on.
    , rbBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ResumeBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ResumeBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ResumeBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("mode", oneOfValues "One step, or until the run is blocked (the default)." ["step", "until_blocked"])
            , ("params", paramsDoc)
            , ("budget", budgetDoc "")
            , ("expected_model_address", expectedAddressDoc "It replaces what the session was created or last resumed with, and has to be the address its agent calls now: refused, it changes nothing. Absent: what the session has still holds.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

{- | What the requests say of @budget@. It is the body of
@PUT \/v1\/sessions\/:id\/budget@ too.
-}
budgetDoc :: Text -> OpenApi.Schema -> OpenApi.Schema
budgetDoc more = says $ "The budget the session brings: {bucket, key, labels, url}. " <> budgetHelp <> (if more == "" then "" else " " <> more)

budgetHelp :: Text
budgetHelp =
    "`bucket` (a bucket's id in buckette) and `key` (a key that can spend from it and read it) are needed the first \
    \time. `labels` is an object of texts that go on every report, at most 400 bytes of JSON; the names agent, session, \
    \model, kind, parent, tool, toolCall and end are the server's. `url` is checked against the one address the server \
    \reports to (GET /v1/server `session_budget`), and may be left out. Helpers' sessions report to the same bucket \
    \with the same labels. Later only `key` changes, and {key} is enough. The key is kept in the server's memory only and \
    \is never answered: after a restart or a long idle time the next request that starts a run has to bring it \
    \(409 budget_key_required). 422 budget_not_accepted (the server takes none), 403 budget_address_refused (nothing was \
    \sent there), 422 invalid_budget, 409 budget_fixed (another bucket or other labels). Look for session_budget in \
    \GET /v1/server first: an older server ignores it."

-- | @PUT \/v1\/sessions\/:id\/budget@.
data BudgetBody = BudgetBody
    { bbKey :: Maybe Text
    , bbBucket :: Maybe Text
    , bbLabels :: Maybe (Map Text Text)
    , bbUrl :: Maybe Text
    }
    deriving (Generic)

instance Aeson.ToJSON BudgetBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON BudgetBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema BudgetBody where
    declareNamedSchema p =
        withFieldDocs [("key", says budgetHelp)]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | What @PUT \/v1\/sessions\/:id\/budget@ answers.
newtype BudgetAnswerBody = BudgetAnswerBody
    { baBudget :: RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON BudgetAnswerBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON BudgetAnswerBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema BudgetAnswerBody where
    declareNamedSchema p =
        withFieldDocs [("budget", says sessionBudgetHelp)]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | A session's @budget@, as its view has it.
sessionBudgetHelp :: Text
sessionBudgetHelp =
    "Only with buckette, or on a server that takes the budgets of sessions. On the latter: `counted`, whether the use \
    \of the session's own runs is reported, and if not `reason` (no_budget: it has none; agent_without_budget: its \
    \agent's file has no budget, so nothing says what to count; its helpers may still be counted). `source`: session \
    \(it brought one, or its caller's session did) or server. With session: `url`, `bucket`, `labels`, `key` (held, \
    \refused or missing: never the key), `key_error` (buckette's code when refused), `waiting` (reports not sent yet, \
    \for the whole session with its helpers) and `lost` (reports given up since the server holds the session). \
    \With limits also class, held and used per dimension, the share of its caller and the last refusal."

-- | What both requests say of @expected_model_address@.
expectedAddressDoc :: Text -> OpenApi.Schema -> OpenApi.Schema
expectedAddressDoc more =
    says $
        "The address the client expects the agent to call its model at, as `model_address` in GET /v1/agents and \
        \POST /v1/agents/{slug}/model-address give it. Kept with the session: no run of it, however it starts and on whichever \
        \server, calls another one, nor follows a redirect, and a helper that uses the same key is held to it too. "
            <> more
            <> " 409 model_address_mismatch has `expected` and `actual`; 422 invalid_expected_model_address for a text that is \
               \no http or https address, or has credentials, a query or a fragment. Scheme, host (letter case aside), port (the \
               \scheme's own when absent) and path (one last slash aside) count. A server older than this ignores it: look for \
               \expected_model_address in GET /v1/server first."

{- | @POST \/v1\/continuations\/:token@. A JSON string is a text result;
an object is one of the tagged forms (@text@, @json@, @media@, @mixed@).
-}
data ContinuationBody = ContinuationBody
    { cbResult :: Aeson.Value
    , cbResume :: Maybe Bool
    -- ^ Start a run once the result is stored. Defaults to true.
    , cbParams :: Maybe (Map Text RawJson)
    , cbBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ContinuationBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ContinuationBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ContinuationBody where
    declareNamedSchema _ = do
        boolRef <- declareSchemaRef (Proxy :: Proxy Bool)
        pure $
            NamedSchema (Just "ContinuationBody") $
                mempty
                    { OpenApi._schemaType = Just OpenApiObject
                    , OpenApi._schemaRequired = ["result"]
                    , OpenApi._schemaDescription =
                        Just "The result of a deferred tool call. A JSON string is a text result; an object is one of the tagged forms (text, json, media, mixed)."
                    , OpenApi._schemaProperties =
                        [ ("result", OpenApi.Inline (opaqueObject "The tool's result, as a string or a tagged object."))
                        , ("resume", boolRef)
                        , ("params", OpenApi.Inline (paramsDoc (opaqueObject "")))
                        , ("budget", OpenApi.Inline (budgetDoc "" (opaqueObject "")))
                        ]
                    }

{- | @POST \/v1\/sessions\/:id\/mail@ (G6): generic mail to a session,
generalizing @POST .../messages@'s @interrupt@. @body@ is any
@System.Agents.Session.Base.MailBody@, tagged JSON (@{tag, ...}@); see the
"Mail" section of @docs\/agents-server.md@ for the exact shapes
(@userMessage@, @agentMessage@, @control@, ...). The answer is the mail's
@Receipt@: @{id, seq, duplicate}@.
-}
data MailPostBody = MailPostBody
    { mpBody :: RawJson
    , mpPriority :: Maybe Text
    -- ^ @normal@ (the default) or @interrupt@.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON MailPostBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON MailPostBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema MailPostBody where
    declareNamedSchema p =
        withFieldDocs
            [
                ( "body"
                , says
                    "A MailBody, tagged JSON ({tag, ...}); see the Mail section of \
                    \documentation/agents-server.md for the exact shapes (userMessage, \
                    \agentMessage, control, ...)."
                )
            , ("priority", oneOfValues "Whether this mail may pre-empt a wait." ["normal", "interrupt"])
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

{- | @GET \/v1\/sessions\/:id\/mail@: this session's mail, oldest first,
with how much of it is unread against the mailbox's bounds.
-}
data MailListBody = MailListBody
    { mlMail :: [RawJson]
    -- ^ Each is an Envelope: @{id, seq, from, priority, hops, sentAt, body, startsRun?}@.
    , mlUnread :: Int
    -- ^ How many envelopes are unread (pending), whatever @unread@ asked.
    , mlLanes :: RawJson
    {- ^ @{normal: {unread, limit}, interrupt: {unread, limit}}@: what counts
    against each bound. A lane at its limit refuses mail with 429
    @mailbox_full@.
    -}
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON MailListBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON MailListBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema MailListBody where
    declareNamedSchema p =
        withFieldDocs
            [
                ( "mail"
                , says
                    "Each is an Envelope: {id, seq, from, priority, hops, sentAt, body, startsRun?}. \
                    \startsRun is true on a message that starts the next run if the one that is \
                    \going does not read it. \
                    \See the Mail section of documentation/agents-server.md."
                )
            , ("unread", says "How many envelopes are unread (pending), whatever unread asked.")
            ,
                ( "lanes"
                , says
                    "{normal: {unread, limit}, interrupt: {unread, limit}}: the unread mail counted \
                    \against each bound. Control mail and finished calls count against none. A lane at \
                    \its limit refuses new mail of that lane with 429 mailbox_full."
                )
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

{- | @DELETE \/v1\/sessions\/:id\/mail[\/:mail]@: the pending mail that
was dropped unread.
-}
newtype MailDroppedBody = MailDroppedBody
    { mdDropped :: [RawJson]
    -- ^ Each is an Envelope, as @GET .../mail@ lists them.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON MailDroppedBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON MailDroppedBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema MailDroppedBody where
    declareNamedSchema p =
        withFieldDocs
            [("dropped", says "The envelopes dropped unread, as GET .../mail lists them; each emitted a mail.dropped event.")]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

{- | @POST \/v1\/sessions\/:id\/fork@ (G6). @at_turn@ is a 0-based index into
the source session's turns, newest first (as the TUI counts them); absent,
the whole session is copied. @agent@ rebinds the fork to another agent,
which also covers "continue with another agent" (fork with no @at_turn@,
or @at_turn: 0@, and an @agent@).
-}
data ForkBody = ForkBody
    { fbAtTurn :: Maybe Int
    , fbAgent :: Maybe Text
    , fbParams :: Maybe (Map Text RawJson)
    , fbBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ForkBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ForkBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ForkBody where
    declareNamedSchema p =
        withFieldDocs
            [
                ( "at_turn"
                , says
                    "A 0-based turn index, newest first. Absent copies the whole \
                    \session; 0 forks at the head (e.g. to continue with another agent)."
                )
            , ("agent", says "Rebind the fork to another agent's slug; absent keeps the source's agent.")
            , ("params", paramsDoc)
            , ("budget", budgetDoc "Without it the fork has the source's bucket and labels, but not its key. With another bucket it has nothing of the source's.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @POST \/v1\/sessions\/:id\/continue@ (@todos/helper-call-modes.md@ §5.6, §6).
data ContinueBody = ContinueBody
    { nbAgent :: Maybe Text
    , nbPrompt :: Maybe Text
    , nbParams :: Maybe (Map Text RawJson)
    , nbCompact :: Maybe Bool
    , nbBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ContinueBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ContinueBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ContinueBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("agent", says "The agent the session continues with: one of the host's, or a helper of the session's agent. Absent keeps the session's agent.")
            , ("prompt", says "The first message of the new frame. Required unless compact is set.")
            , ("params", paramsDoc)
            , ("budget", budgetDoc "")
            , ("compact", says "Replace the conversation by a summary of it (agent and prompt are then not used).")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @POST \/v1\/sessions\/:id\/budget-decision@ (@todos/buckette-integration.md@ §4.4).
data BudgetDecisionBody = BudgetDecisionBody
    { bdDecision :: Text
    , bdTurns :: Maybe Int
    , bdBudget :: Maybe RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON BudgetDecisionBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON BudgetDecisionBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema BudgetDecisionBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("decision", says "retry (ask the budget again: a run starts), unreserved (run the next turns completions unreserved, reporting only) or stop (stay paused).")
            , ("turns", says "With unreserved: how many completions run unreserved. Positive.")
            , ("budget", budgetDoc "")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @PUT \/v1\/sessions\/:id\/params@: set session-scope values without starting a run.
newtype SetParamsBody = SetParamsBody
    { spParams :: Map Text RawJson
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON SetParamsBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON SetParamsBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema SetParamsBody where
    declareNamedSchema p =
        withFieldDocs [("params", paramsDoc)]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-------------------------------------------------------------------------------
-- Responses
-------------------------------------------------------------------------------

-- | Every error answer.
data ErrorBody = ErrorBody
    { ebError :: Text
    -- ^ A stable code, such as @unknown_session@.
    , ebMessage :: Text
    , ebSessionId :: Maybe SessionId
    -- ^ The session a @POST \/v1\/sessions@ created although its run was refused.
    , ebExpected :: Maybe Text
    -- ^ With @model_address_mismatch@: the address the session expects.
    , ebActual :: Maybe Text
    -- ^ With @model_address_mismatch@: the one its agent would call.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ErrorBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ErrorBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ErrorBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("session_id", says "Only when POST /v1/sessions created the session and its run could not start, as with 503 sandbox_failed: the session is there with its message. Resume it later (POST /v1/sessions/{id}/resume), or delete it. Otherwise nothing was created.")
            , ("expected", says "Only with 409 model_address_mismatch: the address the session expects its model at.")
            , ("actual", says "Only with 409 model_address_mismatch: the address its agent would call, without credentials.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | The @narrow@ of @POST \/v1\/sessions@, and of a session's metadata.
data NarrowBody = NarrowBody
    { nbInstructions :: Maybe Text
    , nbWithoutTools :: Maybe [Text]
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON NarrowBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2){Aeson.omitNothingFields = True}

instance Aeson.FromJSON NarrowBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema NarrowBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("instructions", says "Text that follows the agent's own system prompt, at most 32768 bytes (422 invalid_narrow). Not a secret: whoever reads the session reads it, and so does the model. It holds for the agent it was given for, not for its helpers.")
            , ("without_tools", says "Tools the session goes without, by the name the model calls them (GET /v1/agents/{slug}/tools): at most 1000. The model is not told of them, and every call to one is refused, also from a script, by a helper, or after the session goes on with another agent. A name the agent does not have is refused (422 unknown_tools).")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @GET \/v1\/server@.
data ServerBody = ServerBody
    { svService :: Text
    , svVersion :: Text
    , svFeatures :: [Text]
    , svSessionValues :: Maybe RawJson
    -- ^ Only when the owner of the server set rules for them.
    , svSessionBudget :: Maybe RawJson
    -- ^ Only when a session may bring a budget.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ServerBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2){Aeson.omitNothingFields = True}

instance Aeson.FromJSON ServerBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ServerBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("service", says "Always agents-server.")
            , ("version", says "As in /healthz.")
            , ("features", says "What this server can do that an older one could not: agent_reload (SIGHUP reads the agent files again), session_narrowing (narrow in POST /v1/sessions), script_client_calls (a Lua script can call the tools the client runs; not on a server that keeps its sessions in Postgres), failure_cause (cause and cause_limit_seconds on a session and its session.failed event), model_timeout (modelTimeoutSeconds in an agent file), sandbox_from (sandbox_from in POST /v1/sessions), session_value_rules (input and used_for in template_parameters, and session_values here), session_budget (budget in POST /v1/sessions and the requests that start a run, and PUT /v1/sessions/{id}/budget; only on a server started with --session-budget-url). Ignore the names you do not know.")
            , ("session_budget", says "Only with the session_budget feature: {url}, the one address of buckette to which a session's own budget is reported.")
            , ("session_values", says "Only when the server was started with rules for the values a session gives to an agent's template (--session-values-listed, --session-typed-model-urls, --session-typed-images): for each of model_url, image, directory, network, command and key, typed when a session may type one, list when it may only choose from a list in the agent's file. Without it, a typed value may be used for anything.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | @GET \/healthz@.
data HealthBody = HealthBody
    { hbOk :: Bool
    , hbService :: Text
    -- ^ Always @agents-server@: who answers.
    , hbVersion :: Text
    -- ^ Differs between two builds; only to be compared for equality.
    , hbLiveSessions :: Int
    , hbActiveRuns :: Int
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON HealthBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON HealthBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema HealthBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("service", says "Always agents-server.")
            , ("version", says "The package's version and a digest of the program, such as 0.1.0.0+1f0c9a7be2d4: two builds differ. It says nothing about which is newer, nor what a server can do: see GET /v1/server.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

{- | One agent, as @GET \/v1\/agents@\/@GET \/v1\/agents\/:slug@ answer it
(@todos/os-as-standalone-server.md@ Phase 3a: an 'AgentDescriptor', model,
system prompt, tool activation and helpers included, not just slug,
description, tool names and source). 'abTools' and 'abParameters' are kept
as 'RawJson' here (each element is a tool\/parameter object -- see
@documentation/agents-server.md@'s API reference) rather than given their own
schema types, since this module only documents the wire shape, not the
library's own 'System.Agents.Protocol.ToolDescriptor'\/'System.Agents.Protocol.AgentParameter'.
-}
data AgentBody = AgentBody
    { abSlug :: Text
    , abDescription :: Text
    , abModel :: Text
    , abSystemPrompt :: [Text]
    , abTools :: [RawJson]
    , abParameters :: [RawJson]
    , abHelpers :: [Text]
    , abSource :: Text
    -- ^ @file@ or @database@.
    , abUpdatedAt :: Maybe UTCTime
    , abUpdatedBy :: Maybe Text
    , abConfig :: Maybe RawJson
    -- ^ The stored configuration, for @database@ agents.
    , abTemplateParameters :: Maybe [RawJson]
    -- ^ What a new session supplies, for an agent file that is a @.tramaj@ template.
    , abLlmKey :: Maybe RawJson
    -- ^ The LLM key a person has to type, when the agent asks for one.
    , abModelAddress :: Maybe ModelAddressBody
    -- ^ Where the agent calls its model.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON AgentBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2){Aeson.omitNothingFields = True}

instance Aeson.FromJSON AgentBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema AgentBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("slug", says "Names this agent in POST /v1/sessions and in the MCP tool ask_<slug>.")
            , ("description", says "What the agent announces about itself.")
            , ("model", says "The model name configured for this agent.")
            , ("system_prompt", says "The agent's system prompt, one string per line.")
            , ("tools", says "The tools it can call, each {name, description, activation, source}. source is {kind, name}, as in GET /v1/agents/{slug}/tools.")
            , ("parameters", says "The agent's declared parameters (name, secret, scope, required, bound, pinned, type, default). type is string for a secret or a parameter with a default, any otherwise: no agent file declares one. default is there only for a parameter whose default is written out in the agent file and that is not a secret.")
            , ("helpers", says "Slugs of this agent's sub-agents (helpers), if any.")
            , ("source", oneOfValues "Where the definition comes from." ["file", "database"])
            , ("config", says "The stored configuration, for database agents only.")
            , ("template_parameters", says "Only for an agent file that is a .tramaj template reading parameters the operator did not supply: what POST /v1/sessions must give in template_params, each {name, required, description, default, proposed, closed, input, used_for}. default is a value to pre-fill a form with; proposed is a list of values to choose from, from the template's one-of / proposed annotations; closed is true when only those values are accepted (one-of). input says how to ask for it: choice (from proposed) or text (any value may be typed). used_for lists what the value decides about, as far as reading the files showed: model, model_url, image, directory, network, command, key; it is empty for anything else, such as a prompt. Such an agent lists no tools or helpers: it is loaded per session.")
            , ("llm_key", says "Only for an agent that calls its model with a key the person types (apiKeyParam): {param, endpoint}. Send the key in `params` under the name `param` when creating a session; it is used with `endpoint` only.")
            , ("model_address", says "Where the agent calls its model: {address, depends_on, determined, helpers, helpers_complete}. address is there only when it is certain whatever values a session gives; depends_on names the template parameters that can change it, the key, or the helpers with the same key (one that is not in it plays no part); determined is false when that could not be worked out, and then depends_on is not to be relied on. helpers lists the agents below, each {agent, address, depends_on, same_key}; helpers_complete is false when there may be others. POST /v1/agents/{slug}/model-address answers it for given values. Never credentials in an address.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | What @POST \/v1\/agents\/:slug\/model-address@ takes.
newtype ModelAddressRequest = ModelAddressRequest
    { mrTemplateParams :: Maybe (Map Text RawJson)
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ModelAddressRequest where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON ModelAddressRequest where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ModelAddressRequest where
    declareNamedSchema p =
        withFieldDocs
            [("template_params", says "The values a session would get, as in POST /v1/sessions: one for each of the agent's template_parameters, under the same rules. Leave it out for an agent that has none.")]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | Where an agent and its helpers call their models ("System.Agents.AgentAddresses").
data ModelAddressBody = ModelAddressBody
    { maAddress :: Maybe Text
    , maDependsOn :: [Text]
    , maDetermined :: Bool
    , maHelpers :: [HelperAddressBody]
    , maHelpersComplete :: Bool
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ModelAddressBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2){Aeson.omitNothingFields = True}

instance Aeson.FromJSON ModelAddressBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema ModelAddressBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("address", says "The base address the model is called at, such as https://api.example.com/v1: scheme, host, port unless it is the scheme's own, path. Never user info, a query or a fragment. Absent when it is not known: it depends on values, or the agent's own cannot be read as an address.")
            , ("depends_on", says "The template_parameters that may change the address, the key that is used, which helpers there are, or the address of a helper with the same key. One that is not named here has no influence on any of them, whatever its value. Empty once the values are given.")
            , ("determined", says "False when the server could not find out what the address depends on: depends_on then names every template parameter.")
            , ("helpers", says "Every agent below this one that it can call, and the helpers of those.")
            , ("helpers_complete", says "False when the agent may call models that are not listed: its helpers are not known without values, or one of its agents has the spawn-session capability.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

data HelperAddressBody = HelperAddressBody
    { hbAgent :: Text
    , hbAddress :: Maybe Text
    , hbDependsOn :: [Text]
    , hbSameKey :: Bool
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON HelperAddressBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2){Aeson.omitNothingFields = True}

instance Aeson.FromJSON HelperAddressBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema HelperAddressBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("address", says "As for the agent; absent when it is not known.")
            , ("depends_on", says "The template_parameters that may change this helper's address.")
            , ("same_key", says "It uses the same key as the agent (the same apiKeyParam or apiKeyId), or may do so.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | A deferred call waiting for a result.
data DeferredCallBody = DeferredCallBody
    { dcToolCallId :: Text
    , dcContinuationToken :: Maybe Text
    -- ^ Post the result to @POST \/v1\/continuations\/{token}@.
    , dcTool :: Text
    , dcDisposition :: RawJson
    , dcCall :: RawJson
    -- ^ The call as the LLM made it, with its arguments.
    , dcScript :: Maybe DeferredScriptBody
    -- ^ The script that made the call; left out for a call of the LLM's own.
    }
    deriving (Show, Eq, Generic)

-- | Which call of which script a deferred call is.
data DeferredScriptBody = DeferredScriptBody
    { dsToolCallId :: Text
    , dsTool :: Text
    , dsIndex :: Int
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON DeferredScriptBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON DeferredScriptBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema DeferredScriptBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("tool_call_id", says "The model's call that runs the script: the same for all of its calls.")
            , ("tool", says "The tool that runs the script.")
            , ("index", says "The script's how-manieth call to the client, from 1.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

instance Aeson.ToJSON DeferredCallBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON DeferredCallBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema DeferredCallBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("continuation_token", says "Post the result to POST /v1/continuations/{token}.")
            , ("tool", says "The tool the agent wanted to call.")
            , ("call", says "The call as the model made it, with its arguments.")
            , ("script", says "Only for a call made by a running Lua script instead of the model itself. Answer it like any other; the script then goes on, and may make its next call.")
            , ("disposition", says "Why the server did not run it itself.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

-- | A session's metadata: what @snapshot@ events and listings carry.
data SessionMetaBody = SessionMetaBody
    { smbSessionId :: SessionId
    , smbAgent :: Maybe Text
    , smbParentSessionId :: Maybe SessionId
    , smbOwner :: Maybe Text
    , smbStatus :: Text
    -- ^ @ready@, @running@, @waiting_external@, @idle@, @paused@, or @failed@.
    , smbStatusDetail :: Maybe Text
    , smbCause :: Maybe Text
    -- ^ Why the last run failed, or was paused by a budget: a code of 'allFailureCodes'.
    , smbCauseLimitSeconds :: Maybe Int
    -- ^ The time limit that was reached, when the cause is one.
    , smbVersion :: Int
    -- ^ Incremented on every stored change.
    , smbCreatedAt :: UTCTime
    , smbUpdatedAt :: UTCTime
    , smbRelation :: Maybe Text
    -- ^ @call@, @detached@ or @archive@, for a session with a parent.
    , smbTools :: Maybe [DeclaredToolSpec]
    -- ^ The session's own declared tools, when it was created with some.
    , smbName :: Maybe Text
    -- ^ The name a person gave the session; absent when unnamed.
    , smbTemplateParams :: Maybe (Map Text RawJson)
    -- ^ The values its agent's template was evaluated with; absent when none.
    , smbNarrow :: Maybe RawJson
    -- ^ How it was narrowed; absent when it was not.
    , smbExpectedModelAddress :: Maybe Text
    -- ^ The only address it may call its model at; absent when it expects none.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON SessionMetaBody where
    toJSON = Aeson.genericToJSON (bodyOptions 3)

instance Aeson.FromJSON SessionMetaBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 3)

instance ToSchema SessionMetaBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("status", oneOfValues statusHelp ["ready", "running", "waiting_external", "idle", "paused", "failed"])
            , ("status_detail", says "Why the last run failed.")
            , ("cause", oneOfValues causeHelp (map failureCodeText allFailureCodes))
            , ("cause_limit_seconds", says "The time limit that was reached, in seconds, when that is the cause (llm_timeout; llm_connection when the connection was not made in time); absent otherwise.")
            , ("version", says "Incremented on every stored change; a conflicting write answers 409.")
            , ("owner", says "Who the session belongs to, when the server authenticates callers.")
            , ("parent_session_id", says "The session this one is a child of: the caller of a helper call, or the session a detached helper works for.")
            , ("relation", oneOfValues "How the session relates to its parent: call (a helper call that returns its answer), detached (a helper session of its own, talking to its parent by mail), archive. Absent for a root session." ["call", "detached", "archive"])
            , ("tools", says "The tools this session declared for itself at creation (POST /v1/sessions `tools`); absent when none.")
            , ("name", says "The name a person gave the session (POST /v1/sessions `name`, PUT /v1/sessions/{id}/name), which UIs show instead of its agent; absent when unnamed.")
            , ("template_params", says "The values the session's agent template was evaluated with (POST /v1/sessions `template_params`), pinned for the session's life; absent when its agent is not such a template.")
            , ("narrow", says "How the session was narrowed when it was created (POST /v1/sessions `narrow`): {without_tools, instructions, agent}, agent being the one the instructions were given for. A helper's session shows the removed tools it has from its caller. {unreadable: true} when this server cannot read it: the session then does not run (409 narrowing_lost). Absent when it was not narrowed.")
            , ("expected_model_address", says "The only address the session may call its model at (POST /v1/sessions and POST /v1/sessions/{id}/resume `expected_model_address`); absent when none was given. A helper's session, held to its caller's, does not show it.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 3) p

-- | @PUT \/v1\/sessions\/:id\/name@.
newtype RenameBody = RenameBody
    { rnName :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON RenameBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON RenameBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema RenameBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("name", says "The new name, trimmed: at most 120 characters, no control characters, not necessarily unique. null or an empty string clears it.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 2) p

causeHelp :: Text
causeHelp =
    "Why the last run failed, as a code: "
        <> Text.intercalate ". " [failureCodeText c <> ": " <> failureCodeMeaning c | c <- allFailureCodes]
        <> ". Also budget_refused on a session that a budget or a limit paused. Absent otherwise, \
           \and for a run that failed under an older server. Codes may be added: take one you do not know for other."

statusHelp :: Text
statusHelp =
    "ready: can progress, call resume. running: a run is active. waiting_external: \
    \blocked on the deferred calls in `pending`. idle: the agent answered. paused: \
    \stopped by pause, call resume. failed: the last run failed."

{- | A session's metadata, its conversation, and its pending deferred calls:
what the session endpoints answer.
-}
data SessionBody = SessionBody
    { sbMeta :: SessionMetaBody
    -- ^ Flattened into the object, not nested.
    , sbSession :: Aeson.Value
    , sbPending :: [DeferredCallBody]
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON SessionBody where
    toJSON b = case Aeson.toJSON b.sbMeta of
        Aeson.Object o ->
            Aeson.Object $
                KeyMap.insert "session" b.sbSession $
                    KeyMap.insert "pending" (Aeson.toJSON b.sbPending) o
        other -> other

instance ToSchema SessionBody where
    declareNamedSchema _ = do
        NamedSchema _ metaSchema <- declareNamedSchema (Proxy :: Proxy SessionMetaBody)
        pendingRef <- declareSchemaRef (Proxy :: Proxy [DeferredCallBody])
        pure $
            NamedSchema (Just "Session") $
                metaSchema
                    { OpenApi._schemaDescription =
                        Just "A session's metadata, its conversation, and the deferred calls it is waiting on."
                    , OpenApi._schemaProperties =
                        OpenApi._schemaProperties metaSchema
                            <> [ ("session", OpenApi.Inline (opaqueObject "The conversation: a turn tree. See documentation/sessions.md."))
                               , ("pending", pendingRef)
                               , ("llm_key", OpenApi.Inline (opaqueObject "Only when the session's agent calls its model with a key the person types (apiKeyParam): {param, endpoint, set}. `set` is false when the server does not have the key (after a restart, an idle time, a fork, or when the endpoint refused it): send it again in `params` under the name `param`. The key itself is never answered."))
                               , ("budget", OpenApi.Inline (opaqueObject sessionBudgetHelp))
                               , ("sandbox_from", OpenApi.Inline (opaqueObject "Only in the answer of a POST /v1/sessions with `sandbox_from`: {session_id, snapshot, taken_at, turn_count, changes_lost}. The files are a copy of that session's as they were at `taken_at`, when it had `turn_count` turns (null when not known); `changes_lost` is true when its container was gone, with what it changed after that. Later it is `startedFrom` in the record of GET /v1/sessions/{id}/sandbox."))
                               ]
                    }

-- | @GET \/v1\/sessions@.
data SessionListBody = SessionListBody
    { slbSessions :: [SessionMetaBody]
    , slbNextBefore :: Maybe UTCTime
    -- ^ Pass as @before@ to get the next page; absent on the last one.
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON SessionListBody where
    toJSON = Aeson.genericToJSON (bodyOptions 3)

instance Aeson.FromJSON SessionListBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 3)

instance ToSchema SessionListBody where
    declareNamedSchema = genericDeclareNamedSchema (bodySchemaOptions 3)

-- | @GET \/v1\/sessions\/:id\/pending@.
newtype PendingBody = PendingBody
    { pbCalls :: [DeferredCallBody]
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON PendingBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON PendingBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema PendingBody where
    declareNamedSchema = genericDeclareNamedSchema (bodySchemaOptions 2)

-- | @DELETE \/v1\/sessions\/:id@: what was removed, or would be.
data DeletePlanBody = DeletePlanBody
    { dpbSessions :: [SessionId]
    , dpbContinuations :: Int
    , dpbDryRun :: Bool
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON DeletePlanBody where
    toJSON = Aeson.genericToJSON (bodyOptions 3)

instance Aeson.FromJSON DeletePlanBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 3)

instance ToSchema DeletePlanBody where
    declareNamedSchema = genericDeclareNamedSchema (bodySchemaOptions 3)

-- | @DELETE \/v1\/agents\/:slug@.
newtype DeletedBody = DeletedBody
    { dbDeleted :: Text
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON DeletedBody where
    toJSON = Aeson.genericToJSON (bodyOptions 2)

instance Aeson.FromJSON DeletedBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 2)

instance ToSchema DeletedBody where
    declareNamedSchema = genericDeclareNamedSchema (bodySchemaOptions 2)

{- | @GET \/v1\/agents\/:slug\/tools@ and @GET \/v1\/sessions\/:id\/tools@:
the tools an agent or a session can call now. The answer is the library's
'System.Agents.Host.ToolList.ToolList'; this type documents it.
-}
data ToolListBody = ToolListBody
    { tlbAgent :: Text
    , tlbSessionId :: Maybe SessionId
    , tlbAt :: UTCTime
    , tlbLive :: Bool
    , tlbSandbox :: Maybe Text
    , tlbTools :: [RawJson]
    , tlbMcpServers :: [RawJson]
    , tlbFingerprint :: Text
    }
    deriving (Show, Eq, Generic)

instance Aeson.ToJSON ToolListBody where
    toJSON = Aeson.genericToJSON (bodyOptions 3)

instance Aeson.FromJSON ToolListBody where
    parseJSON = Aeson.genericParseJSON (bodyOptions 3)

instance ToSchema ToolListBody where
    declareNamedSchema p =
        withFieldDocs
            [ ("agent", says "The agent's slug.")
            , ("session_id", says "The session, for a session's list; null for an agent's.")
            , ("at", says "When the list was read.")
            , ("live", says "Whether this process holds the session's built agent now; otherwise the list is what its next run builds. False for an agent.")
            , ("sandbox", says "The image of the agent's session sandbox, if it has one.")
            , ( "tools"
              , says
                    "Every tool, meta tools first: {name, description, source: {kind, name}, parameters (JSON Schema), \
                    \activation, active, isolated, run_as, budgeted, resources, background, deferred}. `active` is false \
                    \for a tool of an on-demand toolgroup the session has not activated. `source.kind` is one of bash, mcp, \
                    \openapi, postgrest, helper, builtin, lua, skill, declared, session or meta."
              )
            , ( "mcp_servers"
              , says
                    "Each MCP server: {name, runs (host or sandbox), running, listed, not_registered, no_longer_listed}. \
                    \`listed` is the server's tool list as it last gave it (it follows tools/list_changed); the agent keeps \
                    \the tools registered when it was loaded, and the two other lists say how they differ."
              )
            , ("fingerprint", says "Changes when anything but `at` changes: poll and compare to redraw only on a change.")
            ]
            <$> genericDeclareNamedSchema (bodySchemaOptions 3) p
