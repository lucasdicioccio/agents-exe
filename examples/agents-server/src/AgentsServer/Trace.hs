{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A session with everything below it, as one JSON document
(@GET \/v1\/sessions\/:id\/trace@): its archives and its helpers, at any depth.

It holds what its reader can get from @GET \/v1\/sessions\/:id@ and
@?parent=@, and is written one session at a time, so it takes the memory of the
largest one. How large it gets is known before it starts.
-}
module AgentsServer.Trace (
    TraceLimits (..),
    traceLimits,
    TracePlan (..),
    TraceRefusal (..),
    planTrace,
    writeTrace,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (getCurrentTime)
import qualified Data.UUID as UUID

import System.Agents.Host (Host (..))
import System.Agents.Host.Runner (SessionRunner, listSessions)
import System.Agents.Session.Base
import System.Agents.SessionStore (SessionMeta (..), SessionQuery (..), allSessionsQuery)

data TraceLimits = TraceLimits
    { tlSessions :: Int
    , tlBytes :: Int
    -- ^ Of the sessions as they are stored.
    }

-- | 2000 sessions, 256 MiB.
traceLimits :: TraceLimits
traceLimits = TraceLimits 2000 (256 * 1024 * 1024)

-- | The sessions of a trace, each after the one it comes from, with its depth.
newtype TracePlan = TracePlan {tpSessions :: [(Int, SessionMeta)]}

data TraceRefusal
    = -- | More than this many.
      TraceSessions Int
    | -- | This many bytes, over the limit.
      TraceBytes Int Int
    deriving (Show, Eq)

-- | What is below a session, and whether it fits the limits. Reads no conversation.
planTrace :: Host -> SessionRunner -> TraceLimits -> SessionMeta -> IO (Either TraceRefusal TracePlan)
planTrace host runner limits root =
    below runner limits.tlSessions root >>= \case
        Nothing -> pure (Left (TraceSessions limits.tlSessions))
        Just nodes -> do
            sizes <- forM nodes $ \(_, m) -> fromMaybe 0 <$> host.hostBackend.sbSize m.smSessionId
            let total = sum sizes
            pure (if total > limits.tlBytes then Left (TraceBytes total limits.tlBytes) else Right (TracePlan nodes))

-- | The session and those below it, oldest first under each; 'Nothing' past this many.
below :: SessionRunner -> Int -> SessionMeta -> IO (Maybe [(Int, SessionMeta)])
below runner most root = go (Set.singleton root.smSessionId) [] [(0, root)]
  where
    go _ done [] = pure (Just (reverse done))
    go seen done ((depth, m) : rest)
        | Set.size seen > most = pure Nothing
        | otherwise = do
            found <- listSessions runner allSessionsQuery{sqParent = Just m.smSessionId, sqLimit = Just (most + 1)}
            let children = [c | c <- sortOn (.smCreatedAt) found, not (Set.member c.smSessionId seen)]
            go (foldr (Set.insert . (.smSessionId)) seen children) ((depth, m) : done) (map ((,) (depth + 1)) children <> rest)

{- | Write a plan's document: the sessions, then what can be said only after
them. @complete@ comes last, so a document that was cut short has none.

* the first function reads one session: as stored, and as its reader is shown it
* the second one says whether the reader may see a session at all
-}
writeTrace :: Host -> SessionRunner -> TraceLimits -> Text -> (SessionId -> IO (Maybe (Session, Aeson.Value))) -> (SessionId -> IO Bool) -> TracePlan -> (ByteString.ByteString -> IO ()) -> IO ()
writeTrace host runner limits version view visible (TracePlan nodes) write = do
    now <- getCurrentTime
    text "{\"format\":\"agents-exe.session-trace\",\"format_version\":1"
    field "exported_at" now
    field "server_version" version
    field "session_id" ((.smSessionId) . snd <$> firstOf nodes)
    field "media" ("inline" :: Text)
    field "not_included" (["budget", "llm_key", "mail", "sandbox", "events"] :: [Text])
    text ",\"sessions\":["
    first <- newIORef True
    referred <- newIORef []
    got <- fmap catMaybes . forM nodes $ \(depth, m) ->
        view m.smSessionId >>= \case
            Nothing -> pure Nothing
            Just (sess, shown) -> do
                isFirst <- atomicModifyIORef' first (\f -> (False, f))
                unless isFirst $ text ","
                value $ case shown of
                    Aeson.Object o -> Aeson.Object (KeyMap.insert "depth" (Aeson.toJSON depth) o)
                    other -> other
                -- by their ids alone: the conversation is not kept
                refs <- mapM evaluate (references sess)
                _ <- evaluate (length refs)
                modifyIORef' referred ([(ref, kind, m.smSessionId) | (ref, kind) <- refs] <>)
                let stored = case shown of
                        Aeson.Object o | Just (Aeson.Number n) <- KeyMap.lookup "version" o -> truncate n
                        _ -> m.smVersion :: Int
                pure (Just $! (m.smSessionId, stored))
    text "]"
    let written = Map.fromList got
        planned = Map.fromList [(m.smSessionId, m) | (_, m) <- nodes]
    lost <- forM [m | (_, m) <- nodes, Map.notMember m.smSessionId written] $ \m -> do
        there <- host.hostBackend.sbSize m.smSessionId
        pure (missing m.smSessionId (maybe "deleted" (const "unreadable") there) Nothing m.smParent)
    allRefs <- reverse <$> readIORef referred
    let others = Map.toList (Map.fromListWith (\_ a -> a) [(ref, (kind, by)) | (ref, kind, by) <- allRefs, Map.notMember ref planned])
    gone <- forM others $ \(ref, (kind, by)) -> do
        -- of another owner's: as if it weren't there
        mine <- visible ref
        pure (missing ref (if mine then "elsewhere" else "not_found") (Just kind) (Just by))
    field "missing" (lost <> gone)
    -- what moved while this was written
    after <- maybe (pure Nothing) (below runner limits.tlSessions . snd) (firstOf nodes)
    let later = Map.fromList (maybe [] (map (\(_, m) -> (m.smSessionId, m))) after)
        running = [m.smSessionId | m <- Map.elems planned <> Map.elems later, m.smStatus == StatusRunning]
        changed = [s | (s, m) <- Map.toList later, Map.lookup s written /= Just m.smVersion]
        vanished = [s | s <- Map.keys planned, Map.notMember s later]
        unsettled = Set.toList (Set.fromList (running <> changed <> vanished))
    field "settled" (null unsettled)
    field "unsettled" unsettled
    text ",\"complete\":true}\n"
  where
    firstOf = \case
        (x : _) -> Just x
        [] -> Nothing
    text :: Text -> IO ()
    text = write . Text.encodeUtf8
    value :: Aeson.Value -> IO ()
    value = mapM_ (\c -> when (not (ByteString.null c)) (write c)) . LByteString.toChunks . Aeson.encode
    field :: (Aeson.ToJSON a) => Text -> a -> IO ()
    field key v = text (",\"" <> key <> "\":") >> value (Aeson.toJSON v)
    missing :: SessionId -> Text -> Maybe Text -> Maybe SessionId -> Aeson.Value
    missing sid why kind by = Aeson.object (["session_id" .= sid, "reason" .= why, "referred_by" .= by] <> ["as" .= k | Just k <- [kind]])

{- | The sessions that a conversation names as its archive or its helpers. A
helper called for its answer is named only while the call goes on.
-}
references :: Session -> [(SessionId, Text)]
references sess = [(a, "archive") | Just a <- [sess.continuedFrom]] <> concatMap ofTurn sess.turns
  where
    ofTurn = \case
        UserTurn c _ -> mapMaybe (detached . snd) c.userToolResponses
        PartialUserTurn c _ -> concat [[(s, "helper") | Just s <- [tc.tcChildSessionId]] <> mapMaybe detached (maybe [] pure tc.tcResult) | tc <- c.pTrackedToolCalls]
        _ -> []
    detached = \case
        JsonResponse v -> ofValue v
        TextResponse t | "{" `Text.isPrefixOf` t, Text.length t < 4096 -> ofValue =<< Aeson.decodeStrict' (Text.encodeUtf8 t)
        _ -> Nothing
    ofValue = \case
        Aeson.Object o
            | Just (Aeson.String "detached") <- KeyMap.lookup "mode" o
            , Just (Aeson.String s) <- KeyMap.lookup "session_id" o
            , Just u <- UUID.fromText s ->
                Just (SessionId u, "helper")
        _ -> Nothing
