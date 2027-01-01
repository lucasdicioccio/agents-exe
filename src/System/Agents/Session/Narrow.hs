{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What the creator of a session takes from its agent for that session
only (@narrow@ on @POST \/v1\/sessions@): tools it does not have, and text
after the system prompt. It can only remove tools and add text; it has no
field for a tool, a model, an address, a path, a sandbox, a budget or a
policy, and a request with any other field is refused.

It travels with the narrowing of helper calls
('System.Agents.Session.Mailbox.SubagentNarrowing',
'System.Agents.SessionStore.HelperCallInfo') and is stored with it, so that
one set of rules decides what a rebuilt agent is narrowed by. A removed tool
is removed by name and for good: a tool that appears later under that name
(an MCP server that comes up, a toolgroup that is activated) is removed too.
-}
module System.Agents.Session.Narrow (
    SessionNarrow (..),
    noSessionNarrow,
    isNoNarrow,
    onlyRemovals,
    removedTools,
    instructionsFor,

    -- * Requests
    parseNarrowRequest,
    narrowRequestProblem,
    maxNarrowInstructionsBytes,
    maxNarrowTools,

    -- * Refusals
    removedToolMessage,
) where

import Data.Aeson ((.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import Data.List (nub)
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc

-- | One session's narrowing.
data SessionNarrow = SessionNarrow
    { narrowInstructions :: Maybe Text
    -- ^ Text after the agent's system prompt. Not secret: whoever reads the session reads it.
    , narrowWithoutTools :: [Text]
    -- ^ The names of the tools the session, and every helper below it, does not have.
    , narrowAgent :: Maybe Text
    {- ^ The agent the instructions were given for. Another agent the session
    continues with gets them only when its own file allows it
    (@sessionNarrowing@); see 'instructionsFor'.
    -}
    }
    deriving (Show, Eq)

noSessionNarrow :: SessionNarrow
noSessionNarrow = SessionNarrow Nothing [] Nothing

isNoNarrow :: SessionNarrow -> Bool
isNoNarrow n = isNothing n.narrowInstructions && null n.narrowWithoutTools

-- | The removals of both; the instructions of the left, else of the right.
instance Semigroup SessionNarrow where
    a <> b =
        SessionNarrow
            { narrowInstructions = text.narrowInstructions
            , narrowWithoutTools = nub (a.narrowWithoutTools <> b.narrowWithoutTools)
            , narrowAgent = text.narrowAgent
            }
      where
        text = if isNothing a.narrowInstructions then b else a

instance Monoid SessionNarrow where
    mempty = noSessionNarrow

-- | What a helper of a narrowed session inherits: the removals, not the text.
onlyRemovals :: SessionNarrow -> SessionNarrow
onlyRemovals n = noSessionNarrow{narrowWithoutTools = n.narrowWithoutTools}

removedTools :: SessionNarrow -> Set Text
removedTools = Set.fromList . (.narrowWithoutTools)

{- | The instructions for an agent, by its slug and whether its file allows
narrowing: the agent they were given for keeps them, also when its file
stops allowing it.
-}
instructionsFor :: Text -> Bool -> SessionNarrow -> Maybe Text
instructionsFor slug allowed n
    | allowed || n.narrowAgent == Just slug = n.narrowInstructions
    | otherwise = Nothing

instance Aeson.ToJSON SessionNarrow where
    toJSON n =
        Aeson.object $
            ["without_tools" .= n.narrowWithoutTools]
                <> ["instructions" .= t | Just t <- [n.narrowInstructions]]
                <> ["agent" .= a | Just a <- [n.narrowAgent]]

-- | Strict: a field that is not known is a narrowing that cannot be read.
instance Aeson.FromJSON SessionNarrow where
    parseJSON = Aeson.withObject "narrow" $ \o -> do
        onlyFields ["instructions", "without_tools", "agent"] o
        SessionNarrow
            <$> o .:? "instructions"
            <*> (fromMaybe [] <$> o .:? "without_tools")
            <*> o .:? "agent"

onlyFields :: [Text] -> Aeson.Object -> Aeson.Parser ()
onlyFields known o = case [k | k <- map AesonKey.toText (KeyMap.keys o), k `notElem` known] of
    [] -> pure ()
    unknown -> fail ("narrow takes only " <> Text.unpack (Text.intercalate " and " known) <> ", not: " <> Text.unpack (Text.intercalate ", " unknown))

-- | The @narrow@ object of a request.
parseNarrowRequest :: Aeson.Value -> Aeson.Parser SessionNarrow
parseNarrowRequest = Aeson.withObject "narrow" $ \o -> do
    onlyFields ["instructions", "without_tools"] o
    instructions <- o .:? "instructions"
    names <- fromMaybe [] <$> o .:? "without_tools"
    pure
        SessionNarrow
            { narrowInstructions = if maybe True (Text.null . Text.strip) instructions then Nothing else instructions
            , narrowWithoutTools = nub names
            , narrowAgent = Nothing
            }

-- | The most UTF-8 bytes of @instructions@: 32 KiB.
maxNarrowInstructionsBytes :: Int
maxNarrowInstructionsBytes = 32768

-- | The most names in @without_tools@.
maxNarrowTools :: Int
maxNarrowTools = 1000

-- | Why a request's narrowing is too large, if it is.
narrowRequestProblem :: SessionNarrow -> Maybe Text
narrowRequestProblem n
    | maybe 0 (ByteString.length . TextEnc.encodeUtf8) n.narrowInstructions > maxNarrowInstructionsBytes =
        Just ("narrow.instructions has at most " <> Text.pack (show maxNarrowInstructionsBytes) <> " bytes")
    | length n.narrowWithoutTools > maxNarrowTools =
        Just ("narrow.without_tools has at most " <> Text.pack (show maxNarrowTools) <> " names")
    | otherwise = Nothing

-- | The result of a call to a removed tool.
removedToolMessage :: Text -> Text
removedToolMessage name = "Not run: this session does not have the tool " <> name <> " (it was removed when the session was created)."
