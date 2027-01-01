{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Session introspection capabilities.

This module implements the session introspection functionality:
* list-sessions - List accessible sessions
* search-sessions - Full-text search across sessions
* read-session - Read session content with slicing
* get-session-stats - Get aggregate session statistics
-}
module System.Agents.Tools.SystemToolbox.Session (
    -- * Session introspection capabilities
    getListSessionsInfo,
    getSearchSessionsInfo,
    getReadSessionInfo,
    getSessionStatsInfo,

    -- * Utility functions
    parseSessionId,
    sessionIdToConversationId,
    conversationIdToText,
    showScope,
    applySlicing,
    ToolResponseDetail (..),
    formatSessionAsCondensedText,
    formatTurnCondensed,
    truncateText,
    extractToolCallName,
    isSessionFileLocked,
    isResourceBusyError,
    turnContentText,
    turnMatchesTerm,
    termMatchesSession,
    searchTermsOf,
    sessionTermCount,
    generateSessionPreview,
) where

import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, displayException, fromException, throwIO, try)
import Control.Monad (filterM)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEnc
import Data.Time (UTCTime)
import qualified Data.UUID as UUID
import System.IO (IOMode (..), hClose, openBinaryFile)
import System.IO.Error (ioeGetErrorString)

import System.Agents.Base (
    ConversationId (..),
    SessionIntrospectionScope (..),
 )
import System.Agents.Media.Types (contentPartText)
import System.Agents.Session.Types (
    LlmResponse (..),
    LlmToolCall (..),
    LlmTurnContent (..),
    PartialUserTurnContent (..),
    Session (..),
    SessionId (..),
    Turn (..),
    UserQuery (..),
    UserToolResponse (..),
    UserTurnContent (..),
 )
import System.Agents.SessionStore (
    CatalogEntry (..),
    SessionCatalog (..),
    SessionNode (..),
    conversationIdToSessionId,
    sessionIdToConversationId,
 )
import System.Agents.Tools.SystemToolbox.Lineage (Lineage (..), Relation (..), inScope, lineageOf, unrelated)
import System.Agents.Tools.SystemToolbox.Types (
    AskingSession (..),
    LiveSession (..),
    QueryError (..),
    ReadSessionParams (..),
    SessionIntrospectionConfig (..),
 )

-------------------------------------------------------------------------------
-- The sessions in scope
-------------------------------------------------------------------------------

{- | The surroundings of the session that asks, when there is one. For a scope
that is about them, there has to be.
-}
askingLineage :: SessionIntrospectionConfig -> IO (Either QueryError (Maybe Lineage))
askingLineage config = do
    found <- mapM (\asking -> (,) asking <$> lineageOf (introspectionCatalog config) asking) (introspectionAsking config)
    pure $ case found of
        Just (asking, lineage) | askInSession asking || linStored lineage -> Right (Just lineage)
        _
            | introspectionScope config == ScopeAll -> Right Nothing
            | otherwise -> Left (NoCurrentSessionError (introspectionScope config))

-- | The sessions related to the one that asks, as far as the scope goes.
relatedInScope :: SessionIntrospectionConfig -> Lineage -> IO [(SessionNode, Relation)]
relatedInScope config lineage = filter (inScope (introspectionScope config) . snd) <$> linRelated lineage

-- | The sessions in scope, without (or with) the one that asks.
sessionsInScope :: Bool -> SessionIntrospectionConfig -> IO (Either QueryError [CatalogEntry])
sessionsInScope withCurrent config = readingStore $
    askingLineage config >>= \case
        Left err -> pure (Left err)
        Right (Just lineage) | introspectionScope config /= ScopeAll -> do
            related <- relatedInScope config lineage
            Right <$> mapM (entryOf . fst) [found | found@(_, rel) <- related, withCurrent || not (relCurrent rel)]
        Right _ -> Right . filter (\entry -> withCurrent || not (isAsking entry)) <$> catList catalog
  where
    catalog = introspectionCatalog config
    isAsking entry = any (\asking -> any (`elem` askingIds asking) (entryIds entry)) (introspectionAsking config)
    entryOf node = do
        mSession <- catRead catalog (snConversationId node)
        pure
            CatalogEntry
                { ceConversationId = snConversationId node
                , ceUpdatedAt = snUpdatedAt node
                , ceSession = mSession
                , ceBusy = snBusy node
                , cePath = Nothing
                }

askingIds :: AskingSession -> [SessionId]
askingIds asking = [conversationIdToSessionId (askConversation asking), askSession asking]

-- | The ids a stored session goes by. Only a file can be named otherwise than its session.
entryIds :: CatalogEntry -> [SessionId]
entryIds entry =
    conversationIdToSessionId (ceConversationId entry)
        : [sess.sessionId | isJust (cePath entry), Just sess <- [ceSession entry]]

-- | A store that fails is an error of the tool, and says why.
readingStore :: IO (Either QueryError a) -> IO (Either QueryError a)
readingStore action =
    try action >>= \case
        Right result -> pure result
        Left (e :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise -> pure (Left (SessionStoreUnreadableError (Text.pack (displayException e))))

-------------------------------------------------------------------------------
-- List Sessions
-------------------------------------------------------------------------------

{- | List the sessions in scope, the most recently used first.

Returns session IDs, timestamps, turn counts, and what each one is to the
session that asks. A session that takes mail but is not stored yet
('introspectionLive') is listed too, and a live one shows its live status.
-}
getListSessionsInfo :: Maybe SessionIntrospectionConfig -> IO (Either QueryError (Text, Aeson.Value))
getListSessionsInfo Nothing = pure (Left SessionStoreNotConfiguredError)
getListSessionsInfo (Just config) = readingStore $
    askingLineage config >>= \case
        Left err -> pure (Left err)
        Right (Just lineage) | introspectionScope config /= ScopeAll -> do
            related <- relatedInScope config lineage
            -- A session that started just now is a child when its parent is
            -- this one, or a child of this one.
            let above = concatMap askingIds (introspectionAsking config) <> concat [snIds node | (node, rel) <- related, relCurrent rel || relChild rel]
                started =
                    [ live
                    | introspectionScope config /= ScopeParentsOnly
                    , live <- notAmong (concatMap (snIds . fst) related)
                    , maybe False (`elem` above) (liveParent live)
                    , liveSession live `notElem` concatMap askingIds (introspectionAsking config)
                    ]
            new <- filterM stillRelated started
            answer
                ( [pure (liveJson live (Relation False False True)) | live <- new]
                    <> [ (\mSession -> itemJson (snConversationId node) (snIds node) (snUpdatedAt node) (snBusy node) mSession rel) <$> catRead catalog (snConversationId node)
                       | (node, rel) <- related
                       ]
                )
        Right mLineage -> do
            entries <- catList catalog
            let relationTo node = maybe (pure unrelated) (`linRelation` node) mLineage
                new = if null (introspectionLive config) then [] else notAmong (concatMap entryIds entries)
            answer
                ( [liveJson live <$> relationTo (liveNode live) | live <- new]
                    <> [ do
                        nodes <- maybe (pure []) (\lineage -> linFind lineage (conversationIdToSessionId (ceConversationId entry))) mLineage
                        rel <- maybe (pure unrelated) relationTo (listToMaybe nodes)
                        pure (itemJson (ceConversationId entry) (entryIds entry) (ceUpdatedAt entry) (ceBusy entry) (ceSession entry) rel)
                       | entry <- entries
                       ]
                )
  where
    catalog = introspectionCatalog config

    -- One that is stored after all is another owner's, or was stored since
    -- the sessions were looked at: then it has its parent now.
    stillRelated live =
        catRead catalog (liveConversation live) >>= \case
            Nothing -> pure True
            Just _ -> case introspectionAsking config of
                Nothing -> pure False
                Just asking -> do
                    now <- lineageOf catalog asking
                    any relChild <$> (mapM (linRelation now) =<< linFind now (liveSession live))

    notAmong ids = let known = Set.fromList ids in filter ((`Set.notMember` known) . liveSession) (introspectionLive config)
    liveConversation = sessionIdToConversationId . liveSession
    liveNode live = SessionNode (liveConversation live) [liveSession live] (maybe [] pure (liveParent live)) Nothing False
    liveStatuses = Map.fromList [(liveSession live, liveStatus live) | live <- introspectionLive config]

    -- Only what fits is looked into.
    answer items = do
        sessions <- sequence (take (introspectionMaxResults config) items)
        pure . Right $
            ( "list-sessions"
            , Aeson.object
                [ "sessions" .= sessions
                , "totalAccessible" .= length items
                , "scope" .= showScope (introspectionScope config)
                ]
            )

    liveJson live = itemJson (liveConversation live) [liveSession live] Nothing False Nothing

    itemJson :: ConversationId -> [SessionId] -> Maybe UTCTime -> Bool -> Maybe Session -> Relation -> Aeson.Value
    itemJson convId ids mtime isLocked mSession rel =
        Aeson.object
            [ "sessionId" .= conversationIdToText convId
            , "conversationId" .= conversationIdToText convId
            , "modificationTime" .= maybe "" (Text.pack . show) mtime
            , "turnCount" .= maybe 0 (length . (.turns)) mSession
            , "isCurrent" .= relCurrent rel
            , "isParent" .= relParent rel
            , "isChild" .= relChild rel
            , "isLocked" .= isLocked
            , "status" .= fromMaybe (if isLocked then "active" else "idle") (listToMaybe (mapMaybe (`Map.lookup` liveStatuses) ids))
            ]

-- | Check if a session file is currently locked (being written to)
isSessionFileLocked :: FilePath -> IO Bool
isSessionFileLocked path = do
    result <- try $ bracket (openBinaryFile path ReadMode) hClose (\_ -> pure ())
    case result of
        Left (ioe :: IOException) -> pure $ isResourceBusyError ioe
        Right _ -> pure False

{- | Check if an IOException indicates a "resource busy" (file locked) condition.
This checks the error message for common patterns indicating a locked file.
-}
isResourceBusyError :: IOException -> Bool
isResourceBusyError e =
    let errStr = ioeGetErrorString e
        errTxt = Text.toLower $ Text.pack errStr
     in "resource busy" `Text.isInfixOf` errTxt
            || "file is locked" `Text.isInfixOf` errTxt
            || "locked" `Text.isInfixOf` errTxt

-------------------------------------------------------------------------------
-- Search Sessions
-------------------------------------------------------------------------------

{- | Search sessions using full-text search.

Finds the sessions with at least one of the words of the query in what the
user or the model wrote, those with the most of them first and the most recent
first among equals, each with the passage that has the most. The session that
asks is left out: its own question would always match.
-}
getSearchSessionsInfo :: Maybe SessionIntrospectionConfig -> Maybe Text -> IO (Either QueryError (Text, Aeson.Value))
getSearchSessionsInfo Nothing _ = pure (Left SessionStoreNotConfiguredError)
getSearchSessionsInfo (Just _config) Nothing = pure (Left (MissingParameterError "query"))
getSearchSessionsInfo (Just config) (Just searchQuery) =
    fmap (fmap found) (sessionsInScope False config)
  where
    found :: [CatalogEntry] -> (Text, Aeson.Value)
    found accessibleSessions =
        let searchTerms = searchTermsOf searchQuery
            matchingSessions =
                map snd $
                    sortOn (Down . fst) $
                        [ (n, entry)
                        | entry <- accessibleSessions
                        , let n = sessionTermCount searchTerms entry
                        , n > 0
                        ]
            resultItems = flip map (take (introspectionMaxResults config) matchingSessions) $ \entry ->
                Aeson.object
                    [ "sessionId" .= conversationIdToText entry.ceConversationId
                    , "conversationId" .= conversationIdToText entry.ceConversationId
                    , "turnCount" .= maybe 0 (length . (.turns)) entry.ceSession
                    , "preview" .= generateSessionPreview entry.ceSession searchTerms
                    , "matchType" .= ("content" :: Text)
                    ]
         in ( "search-sessions"
            , Aeson.object
                [ "query" .= searchQuery
                , "results" .= resultItems
                , "totalMatches" .= length matchingSessions
                , "scope" .= showScope (introspectionScope config)
                ]
            )

-- | The words of a query, each once, without the punctuation around them.
searchTermsOf :: Text -> [Text]
searchTermsOf = nub . filter (not . Text.null) . map (Text.dropAround (not . isAlphaNum)) . Text.words . Text.toLower

-- | How many of the search terms a session has.
sessionTermCount :: [Text] -> CatalogEntry -> Int
sessionTermCount searchTerms entry =
    case entry.ceSession of
        Nothing -> 0
        Just session -> length $ filter (termMatchesSession session) searchTerms

-- | Check if a search term matches any content in the session
termMatchesSession :: Session -> Text -> Bool
termMatchesSession sess term =
    any (turnMatchesTerm term) sess.turns

-- | Check if a turn matches the search term
turnMatchesTerm :: Text -> Turn -> Bool
turnMatchesTerm term turn =
    let content = Text.toLower $ turnContentText turn
     in term `Text.isInfixOf` content

{- | The text of a turn that is searched: what the user or the model wrote,
without the system prompt, which every session of an agent has.
-}
turnContentText :: Turn -> Text
turnContentText (UserTurn content _) =
    maybe "" (\(UserQuery t _) -> t) (userQuery content)
turnContentText (LlmTurn content _) =
    fromMaybe "" $ responseText $ llmResponse content
turnContentText (PartialUserTurn content _) =
    maybe "" (\(UserQuery t _) -> t) (pUserQuery content)

{- | The passage of a session that has the most of the search terms: the text of
that turn, the latest of several, cut around the first term when it is long.
-}
generateSessionPreview :: Maybe Session -> [Text] -> Text
generateSessionPreview mSession searchTerms =
    case sortOn (Down . fst) [(found t, t) | t <- maybe [] (map turnContentText . (.turns)) mSession] of
        ((n, best) : _) | n > 0 -> passage best
        _ -> ""
  where
    found t = length $ filter (`Text.isInfixOf` Text.toLower t) searchTerms
    passage t =
        let first = minimum (Text.length t : [Text.length before | term <- searchTerms, (before, rest) <- [Text.breakOn term (Text.toLower t)], not (Text.null rest)])
            start = max 0 (min (first - 100) (Text.length t - previewLength))
            cut = Text.take previewLength (Text.drop start t)
         in (if start > 0 then "..." else "") <> cut <> (if start + previewLength < Text.length t then "..." else "")
    previewLength = 300

-------------------------------------------------------------------------------
-- Read Session
-------------------------------------------------------------------------------

{- | Read session content and return condensed text format.

Parameters:
- take_n: Take last N turns
- drop_n: Drop first N turns
- offset: Starting turn index (alternative to drop_n)
- limit: Max turns to return (alternative to take_n)
- include_thinking: Include LLM thinking content (default: false)
- include_tool_responses: Include what the tools answered, or only their names
  when 'introspectionIncludeToolOutputs' is off (default: false)

Returns condensed text format suitable for LLM consumption. A session out of
scope gets the same answer as one that doesn't exist.
-}
getReadSessionInfo :: Maybe SessionIntrospectionConfig -> Maybe Text -> ReadSessionParams -> IO (Either QueryError (Text, Aeson.Value))
getReadSessionInfo Nothing _ _ = pure (Left SessionStoreNotConfiguredError)
getReadSessionInfo (Just _config) Nothing _ = pure (Left (MissingParameterError "session_id"))
getReadSessionInfo (Just config) (Just sessionIdText) params =
    case parseSessionId (Text.strip sessionIdText) of
        Nothing -> pure (Left (InvalidSessionIdError sessionIdText))
        Just target ->
            readingStore $
                askingLineage config >>= \case
                    Left err -> pure (Left err)
                    Right (Just lineage) | introspectionScope config /= ScopeAll -> do
                        nodes <- linFind lineage target
                        readable <- filterM (fmap (inScope (introspectionScope config)) . linRelation lineage) nodes
                        found <- firstRead (map snConversationId readable)
                        pure $ maybe (Left (SessionAccessDeniedError sessionIdText (introspectionScope config))) (Right . answer True) found
                    Right mLineage -> do
                        -- The nodes are of the same owner. Of another one's
                        -- session, the tools' answers are not given out.
                        nodes <- maybe (pure []) (`linFind` target) mLineage
                        found <- firstRead (sessionIdToConversationId target : map snConversationId nodes)
                        pure $ maybe (Left (SessionNotFoundError sessionIdText)) (Right . answer (not (null nodes))) found
  where
    firstRead [] = pure Nothing
    firstRead (convId : rest) = catRead (introspectionCatalog config) convId >>= maybe (firstRead rest) (pure . Just . (,) convId)

    answer :: Bool -> (ConversationId, Session) -> (Text, Aeson.Value)
    answer sameOwner (convId, sess) =
        let slicedTurns = applySlicing params sess.turns
            outputs
                | not (rspIncludeToolResponses params) = NoToolResponses
                | introspectionIncludeToolOutputs config && sameOwner = ToolResponses
                | otherwise = ToolResponseNames
         in ( "read-session"
            , Aeson.object
                [ "sessionId" .= sessionIdText
                , "conversationId" .= conversationIdToText convId
                , "totalTurns" .= length sess.turns
                , "returnedTurns" .= length slicedTurns
                , "content" .= formatSessionAsCondensedText outputs params slicedTurns
                , "format" .= ("condensed-text" :: Text)
                , "scope" .= showScope (introspectionScope config)
                , "access" .= ("granted" :: Text)
                ]
            )

{- | Apply slicing parameters to a list of turns.
Sessions store turns newest-first (most recent turn is first in the list).
For display purposes, we want chronological order (oldest first). Each turn
comes with its number in the whole session, from 1: after turn n, a reader
goes on with @offset@ n.
-}
applySlicing :: ReadSessionParams -> [Turn] -> [(Int, Turn)]
applySlicing params turnList =
    let
        -- Reverse to get chronological order (oldest first)
        chronological = zip [1 ..] (reverse turnList)

        -- Apply drop_n or offset
        afterDrop = case (rspDropN params, rspOffset params) of
            (Just n, _) -> drop n chronological
            (_, Just off) -> drop off chronological
            _ -> chronological

        -- Apply take_n or limit
        afterTake = case (rspTakeN params, rspLimit params) of
            (Just n, _) -> takeLast n afterDrop
            (_, Just lim) -> take lim afterDrop
            _ -> afterDrop
     in
        afterTake
  where
    -- Take the last n elements from a list
    takeLast :: Int -> [a] -> [a]
    takeLast n xs = drop (max 0 (length xs - n)) xs

-- | What is shown of the tools' answers.
data ToolResponseDetail = NoToolResponses | ToolResponseNames | ToolResponses
    deriving (Show, Eq)

-- | Format numbered turns as condensed text suitable for LLM consumption.
formatSessionAsCondensedText :: ToolResponseDetail -> ReadSessionParams -> [(Int, Turn)] -> Text
formatSessionAsCondensedText detail params =
    Text.intercalate "\n\n" . map (uncurry (formatTurnCondensed detail params))

-- | Format a single turn in condensed format.
formatTurnCondensed :: ToolResponseDetail -> ReadSessionParams -> Int -> Turn -> Text
formatTurnCondensed detail params turnNum turn = case turn of
    UserTurn content _ ->
        let
            -- User query
            queryPart = case userQuery content of
                Just (UserQuery q _) -> "[User] " <> truncateText 500 q
                Nothing -> "[User] (no query)"

            -- Tool calls made by user (responses to LLM tool calls)
            toolRespPart = case (detail, userToolResponses content) of
                (_, []) -> ""
                (NoToolResponses, _) -> ""
                (ToolResponseNames, responses) ->
                    let toolSummary = Text.intercalate ", " (map (extractToolCallName . fst) responses)
                     in "\n  [Tool Responses: " <> Text.pack (show (length responses)) <> " tools - " <> toolSummary <> "]"
                (ToolResponses, responses) ->
                    Text.concat
                        [ "\n  [Tool Response: " <> extractToolCallName call <> "] " <> truncateText 500 (toolResponseText response)
                        | (call, response) <- responses
                        ]
         in
            "Turn " <> Text.pack (show turnNum) <> ": " <> queryPart <> toolRespPart
    LlmTurn content _ ->
        let
            -- LLM response
            respPart = case responseText (llmResponse content) of
                Just txt -> "[LLM] " <> truncateText 500 txt
                Nothing -> "[LLM] (no response)"

            -- Thinking/reasoning content
            thinkingPart =
                if rspIncludeThinking params
                    then case responseThinking (llmResponse content) of
                        Just thinking -> "\n  [Thinking] " <> truncateText 300 thinking
                        Nothing -> ""
                    else ""

            -- Tool calls requested by LLM
            toolCallPart =
                if not (null (llmToolCalls content))
                    then
                        let toolCount = length (llmToolCalls content)
                            toolNames = map extractToolCallName (llmToolCalls content)
                            toolSummary = Text.intercalate ", " toolNames
                         in "\n  [Tool Calls: " <> Text.pack (show toolCount) <> " - " <> toolSummary <> "]"
                    else ""
         in
            "Turn " <> Text.pack (show turnNum) <> ": " <> respPart <> thinkingPart <> toolCallPart
    PartialUserTurn _ _ ->
        "Turn " <> Text.pack (show turnNum) <> ": [Partial/In Progress]"

-- | What a tool answered, without its media.
toolResponseText :: UserToolResponse -> Text
toolResponseText response = case response of
    TextResponse txt -> txt
    JsonResponse val -> TextEnc.decodeUtf8 (LByteString.toStrict (Aeson.encode val))
    MediaResponse _ -> "[media]"
    MixedResponse parts -> Text.intercalate "\n" (map contentPartText parts)

-- | Truncate text to a maximum length with ellipsis.
truncateText :: Int -> Text -> Text
truncateText maxLen txt
    | Text.length txt <= maxLen = txt
    | otherwise = Text.take maxLen txt <> "..."

-- | Extract tool name from a tool call.
extractToolCallName :: LlmToolCall -> Text
extractToolCallName (LlmToolCall val) =
    case val of
        Aeson.Object obj ->
            case KeyMap.lookup "function" obj of
                Just (Aeson.Object funcObj) ->
                    case KeyMap.lookup "name" funcObj of
                        Just (Aeson.String toolName) -> toolName
                        _ -> "(unnamed)"
                _ -> case KeyMap.lookup "name" obj of
                    Just (Aeson.String toolName) -> toolName
                    _ -> "(unnamed)"
        _ -> "(unnamed)"

-------------------------------------------------------------------------------
-- Session Stats
-------------------------------------------------------------------------------

{- | Get session statistics.

Returns: turn counts, token usage, byte counts, trajectory signals
-}
getSessionStatsInfo :: Maybe SessionIntrospectionConfig -> IO (Either QueryError (Text, Aeson.Value))
getSessionStatsInfo Nothing = pure (Left SessionStoreNotConfiguredError)
getSessionStatsInfo (Just config) =
    fmap (fmap stats) (sessionsInScope True config)
  where
    stats :: [CatalogEntry] -> (Text, Aeson.Value)
    stats accessibleSessions =
        ( "get-session-stats"
        , Aeson.object
            [ "totalSessions" .= length accessibleSessions
            , -- A session that can't be read (a locked file) counts none.
              "totalTurnsAcrossAllSessions" .= sum [maybe 0 (length . (.turns)) entry.ceSession | entry <- accessibleSessions]
            , "scope" .= showScope (introspectionScope config)
            ]
        )

-------------------------------------------------------------------------------
-- Utility Functions
-------------------------------------------------------------------------------

-- | Parse a SessionId from text
parseSessionId :: Text -> Maybe SessionId
parseSessionId txt =
    case UUID.fromText txt of
        Just uuid -> Just $ SessionId uuid
        Nothing -> Nothing

-- | Helper to convert scope to text
showScope :: SessionIntrospectionScope -> Text
showScope ScopeParentsOnly = "parents-only"
showScope ScopeChildrenOnly = "children-only"
showScope ScopeSubtree = "subtree"
showScope ScopeAll = "all"

-- | Helper to convert ConversationId to Text
conversationIdToText :: ConversationId -> Text
conversationIdToText (ConversationId uuid) = UUID.toText uuid
