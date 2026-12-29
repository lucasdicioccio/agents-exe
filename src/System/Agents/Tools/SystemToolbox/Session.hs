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
    canAccessSession,
    filterSessionsByScope,
    sessionMatchesScope,
    isParentSession,
    isChildSession,
    isCurrentSession,
    parseSessionId,
    sessionIdToConversationId,
    conversationIdToText,
    showScope,
    applySlicing,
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

import Control.Exception (IOException, SomeException, bracket, try)
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAlphaNum)
import Data.List (nub, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import System.IO (IOMode (..), hClose, openBinaryFile)
import System.IO.Error (ioeGetErrorString)

import System.Agents.Tools.Arguments (quoted)
import System.Agents.Base (
    ConversationId (..),
    SessionIntrospectionScope (..),
 )
import System.Agents.Session.Types (
    LlmResponse (..),
    LlmToolCall (..),
    LlmTurnContent (..),
    PartialUserTurnContent (..),
    Session (..),
    SessionId (..),
    Turn (..),
    UserQuery (..),
    UserTurnContent (..),
 )
import System.Agents.SessionStore (CatalogEntry (..), SessionCatalog (..))
import System.Agents.Tools.SystemToolbox.Types (
    ReadSessionParams (..),
    SessionIntrospectionConfig (..),
 )

-------------------------------------------------------------------------------
-- List Sessions
-------------------------------------------------------------------------------

{- | List accessible sessions based on scope.

Returns session IDs, timestamps, turn counts, and relationship info.
Handles locked files gracefully by marking sessions that are currently
being written to.
-}
getListSessionsInfo :: Maybe SessionIntrospectionConfig -> IO (Text, Aeson.Value)
getListSessionsInfo Nothing = pure ("list-sessions", String "Session store not configured")
getListSessionsInfo (Just config) = do
    -- List all sessions from the catalog with error handling for locked files
    allSessionsResult <- try $ catList (introspectionCatalog config)

    case allSessionsResult of
        Left (e :: SomeException) -> do
            -- If we can't list sessions at all, return an error
            pure ("list-sessions", Aeson.object ["error" .= Text.pack (show e), "sessions" .= ([] :: [Aeson.Value])])
        Right allSessions -> do
            -- Filter sessions based on scope
            let accessibleSessions = filterSessionsByScope config allSessions

            -- Apply limit
            let limitedSessions = take (introspectionMaxResults config) accessibleSessions

            -- Build session info list; locked files have no session
            let sessionInfos = flip map limitedSessions $ \entry ->
                    let convId = entry.ceConversationId
                        mSession = entry.ceSession
                        mtime = entry.ceUpdatedAt
                        isLocked = entry.ceBusy
                        turnCount = maybe 0 (length . (.turns)) mSession
                        isParent = isParentSession config mSession
                        isChild = isChildSession config mSession
                     in Aeson.object
                        [ "sessionId" .= conversationIdToText convId
                        , "conversationId" .= conversationIdToText convId
                        , "modificationTime" .= maybe "" (Text.pack . show) mtime
                        , "turnCount" .= turnCount
                        , "isParent" .= isParent
                        , "isChild" .= isChild
                        , "isLocked" .= isLocked
                        , "status" .= if isLocked then ("active" :: Text) else ("idle" :: Text)
                        ]

            let totalAccessible = length accessibleSessions

            pure $
                ( "list-sessions"
                , Aeson.object
                    [ "sessions" .= sessionInfos
                    , "totalAccessible" .= totalAccessible
                    ]
                )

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
getSearchSessionsInfo :: Maybe SessionIntrospectionConfig -> Maybe Text -> IO (Text, Aeson.Value)
getSearchSessionsInfo Nothing _ = pure ("search-sessions", String "Session store not configured")
getSearchSessionsInfo (Just _config) Nothing =
    pure ("search-sessions", Aeson.object ["error" .= ("Missing 'query' parameter for search-sessions" :: Text)])
getSearchSessionsInfo (Just config) (Just searchQuery) = do
    -- List all sessions from the catalog
    allSessionsResult <- try $ catList (introspectionCatalog config)

    case allSessionsResult of
        Left (e :: SomeException) -> do
            pure ("search-sessions", Aeson.object ["error" .= Text.pack (show e), "results" .= ([] :: [Aeson.Value])])
        Right allSessions -> do
            -- Filter sessions based on scope first
            let accessibleSessions =
                    filter ((/= introspectionAskedFrom config) . Just . ceConversationId) $
                        filterSessionsByScope config allSessions

            let searchTerms = searchTermsOf searchQuery
            let matchingSessions =
                    map snd $
                        sortOn (Down . fst) $
                            [ (n, entry)
                            | entry <- accessibleSessions
                            , let n = sessionTermCount searchTerms entry
                            , n > 0
                            ]

            -- Apply limit
            let limitedResults = take (introspectionMaxResults config) matchingSessions

            -- Build result items
            let resultItems = flip map limitedResults $ \entry ->
                    let convId = entry.ceConversationId
                        mSession = entry.ceSession
                        turnCount = maybe 0 (length . (.turns)) mSession
                        preview = generateSessionPreview mSession searchTerms
                     in Aeson.object
                        [ "sessionId" .= conversationIdToText convId
                        , "conversationId" .= conversationIdToText convId
                        , "turnCount" .= turnCount
                        , "preview" .= preview
                        , "matchType" .= ("content" :: Text)
                        ]

            pure $
                ( "search-sessions"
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
- include_tool_responses: Include tool call responses (default: false)

Returns condensed text format suitable for LLM consumption.
-}
getReadSessionInfo :: Maybe SessionIntrospectionConfig -> Maybe Text -> ReadSessionParams -> IO (Text, Aeson.Value)
getReadSessionInfo Nothing _ _ = pure ("read-session", String "Session store not configured")
getReadSessionInfo (Just _config) Nothing _ =
    pure ("read-session", Aeson.object ["error" .= ("Missing 'session_id' parameter for read-session" :: Text)])
getReadSessionInfo (Just config) (Just sessionIdText) params = do
    -- Parse the session ID from text
    case parseSessionId sessionIdText of
        Nothing ->
            pure ("read-session", Aeson.object ["error" .= ("not a session id: " <> quoted sessionIdText)])
        Just targetSessionId -> do
            -- Convert SessionId to ConversationId for lookup
            let targetConvId = sessionIdToConversationId targetSessionId

            -- Try to read the session
            mSession <- catRead (introspectionCatalog config) targetConvId

            case mSession of
                Nothing ->
                    pure
                        ( "read-session"
                        , Aeson.object
                            [ "error" .= ("Session not found or is currently locked: " <> sessionIdText)
                            , "sessionId" .= sessionIdText
                            ]
                        )
                Just sess -> do
                    -- Check scope access
                    if canAccessSession config sess
                        then do
                            -- Apply slicing to get the desired turns
                            let slicedTurns = applySlicing params sess.turns

                            -- Format turns as condensed text
                            let formattedText = formatSessionAsCondensedText params slicedTurns

                            -- Return as JSON with text content and metadata
                            pure
                                ( "read-session"
                                , Aeson.object
                                    [ "sessionId" .= sessionIdText
                                    , "conversationId" .= conversationIdToText targetConvId
                                    , "totalTurns" .= length sess.turns
                                    , "returnedTurns" .= length slicedTurns
                                    , "content" .= formattedText
                                    , "format" .= ("condensed-text" :: Text)
                                    , "scope" .= showScope (introspectionScope config)
                                    , "access" .= ("granted" :: Text)
                                    ]
                                )
                        else do
                            pure
                                ( "read-session"
                                , Aeson.object
                                    [ "error" .= ("Access denied: session is outside configured scope" :: Text)
                                    , "sessionId" .= sessionIdText
                                    , "scope" .= showScope (introspectionScope config)
                                    , "access" .= ("denied" :: Text)
                                    ]
                                )

{- | Apply slicing parameters to a list of turns.
Sessions store turns newest-first (most recent turn is first in the list).
For display purposes, we want chronological order (oldest first).
-}
applySlicing :: ReadSessionParams -> [Turn] -> [Turn]
applySlicing params turnList =
    let
        -- Reverse to get chronological order (oldest first)
        chronological = reverse turnList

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

-- | Format a list of turns as condensed text suitable for LLM consumption.
formatSessionAsCondensedText :: ReadSessionParams -> [Turn] -> Text
formatSessionAsCondensedText params turnList =
    Text.intercalate "\n\n" $ zipWith (formatTurnCondensed params) [1 ..] turnList

-- | Format a single turn in condensed format.
formatTurnCondensed :: ReadSessionParams -> Int -> Turn -> Text
formatTurnCondensed params turnNum turn = case turn of
    UserTurn content _ ->
        let
            -- User query
            queryPart = case userQuery content of
                Just (UserQuery q _) -> "[User] " <> truncateText 500 q
                Nothing -> "[User] (no query)"

            -- Tool calls made by user (responses to LLM tool calls)
            toolRespPart =
                if rspIncludeToolResponses params && not (null (userToolResponses content))
                    then
                        let toolCount = length (userToolResponses content)
                            toolNames = map (extractToolCallName . fst) (userToolResponses content)
                            toolSummary = Text.intercalate ", " toolNames
                         in "\n  [Tool Responses: " <> Text.pack (show toolCount) <> " tools - " <> toolSummary <> "]"
                    else ""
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
getSessionStatsInfo :: Maybe SessionIntrospectionConfig -> IO (Text, Aeson.Value)
getSessionStatsInfo Nothing = pure ("get-session-stats", String "Session store not configured")
getSessionStatsInfo (Just config) = do
    -- List all accessible sessions with error handling
    allSessionsResult <- try $ catList (introspectionCatalog config)

    case allSessionsResult of
        Left (_ :: SomeException) -> do
            pure $
                ( "get-session-stats"
                , Aeson.object
                    [ "totalSessions" .= (0 :: Int)
                    , "totalTurnsAcrossAllSessions" .= (0 :: Int)
                    , "scope" .= showScope (introspectionScope config)
                    , "note" .= ("Could not access session store" :: Text)
                    ]
                )
        Right allSessions -> do
            let accessibleSessions = filterSessionsByScope config allSessions

            -- Calculate aggregate stats, handling Nothing sessions (locked/unreadable)
            let totalTurns = sum [maybe 0 (length . (.turns)) entry.ceSession | entry <- accessibleSessions]
            let totalSessions = length accessibleSessions

            pure $
                ( "get-session-stats"
                , Aeson.object
                    [ "totalSessions" .= totalSessions
                    , "totalTurnsAcrossAllSessions" .= totalTurns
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

-- | Convert a SessionId to a ConversationId
sessionIdToConversationId :: SessionId -> ConversationId
sessionIdToConversationId (SessionId uuid) = ConversationId uuid

-- | Helper to convert scope to text
showScope :: SessionIntrospectionScope -> Text
showScope ScopeParentsOnly = "parents-only"
showScope ScopeChildrenOnly = "children-only"
showScope ScopeSubtree = "subtree"
showScope ScopeAll = "all"

-- | Filter sessions based on the configured scope
filterSessionsByScope :: SessionIntrospectionConfig -> [CatalogEntry] -> [CatalogEntry]
filterSessionsByScope config sessions =
    case introspectionScope config of
        ScopeAll -> sessions
        _ -> filter (sessionMatchesScope config) sessions

-- | Check if a session matches the configured scope
sessionMatchesScope :: SessionIntrospectionConfig -> CatalogEntry -> Bool
sessionMatchesScope config entry =
    let mSession = entry.ceSession
     in case introspectionScope config of
            ScopeAll -> True
            ScopeParentsOnly -> isParentSession config mSession
            ScopeChildrenOnly -> isChildSession config mSession
            ScopeSubtree -> isParentSession config mSession || isChildSession config mSession || isCurrentSession config mSession

-- | Check if a session is a parent (ancestor) of the current session
isParentSession :: SessionIntrospectionConfig -> Maybe Session -> Bool
isParentSession config mSession =
    case (introspectionCurrentForkedFrom config, mSession) of
        (Just currentForkedFrom, Just sess) ->
            sess.sessionId == currentForkedFrom
        _ -> False

-- | Check if a session is a child (descendant) of the current session
isChildSession :: SessionIntrospectionConfig -> Maybe Session -> Bool
isChildSession config mSession =
    case (introspectionCurrentSessionId config, mSession) of
        (Just currentId, Just sess) ->
            sess.forkedFromSessionId == Just currentId
        _ -> False

-- | Check if a session is the current session
isCurrentSession :: SessionIntrospectionConfig -> Maybe Session -> Bool
isCurrentSession config mSession =
    case (introspectionCurrentSessionId config, mSession) of
        (Just currentId, Just sess) ->
            sess.sessionId == currentId
        _ -> False

-- | Helper to convert ConversationId to Text
conversationIdToText :: ConversationId -> Text
conversationIdToText (ConversationId uuid) = UUID.toText uuid

-- | Check if a session can be accessed based on the configured scope
canAccessSession :: SessionIntrospectionConfig -> Session -> Bool
canAccessSession config sess =
    case introspectionScope config of
        ScopeAll -> True
        ScopeParentsOnly -> isParentSession config (Just sess)
        ScopeChildrenOnly -> isChildSession config (Just sess)
        ScopeSubtree ->
            isParentSession config (Just sess)
                || isChildSession config (Just sess)
                || isCurrentSession config (Just sess)
