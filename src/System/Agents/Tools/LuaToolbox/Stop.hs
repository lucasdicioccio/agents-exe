{-# LANGUAGE ScopedTypeVariables #-}

{- | Stopping a script from outside: at its time limit, or when its call is
cancelled.

A 'Stop' is set once, by the thread that waits for the script. From then on
the Lua state raises an error at every instruction, and the C functions that
could loop give up (@cbits/lua_timelimit.c@); the module functions that wait
('bounded') end what they wait for.
-}
module System.Agents.Tools.LuaToolbox.Stop (
    Stop,
    newStop,
    requestStop,
    withStopInstalled,
    hardenState,
    ScriptStopped (..),
    bounded,
    boundedFs,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Exception (Exception (..), SomeException, mask, onException, throwIO, try)
import Control.Monad (void, when)
import Foreign.C.Types (CInt (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr)
import Foreign.Storable (poke)
import qualified HsLua as Lua

import System.Agents.Tools.ToolFs (ToolFs (..))

data Stop = Stop
    { stopFlag :: ForeignPtr CInt
    -- ^ What the Lua state looks at.
    , stopRequested :: TVar Bool
    -- ^ The same, for the Haskell threads.
    }

newStop :: IO Stop
newStop = do
    flag <- mallocForeignPtr
    withForeignPtr flag (`poke` 0)
    Stop flag <$> newTVarIO False

-- | Stop the script. Does not wait for it.
requestStop :: Stop -> IO ()
requestStop stop = do
    withForeignPtr (stopFlag stop) (`poke` 1)
    atomically (writeTVar (stopRequested stop) True)

{- | Make a state obey a 'Stop' while the action runs. The state must be closed
when the action ends.
-}
withStopInstalled :: Stop -> (IO Lua.State -> IO a) -> IO a
withStopInstalled stop use = withForeignPtr (stopFlag stop) $ \flag ->
    use $ do
        lstate <- Lua.newstate
        c_install lstate flag
        pure lstate

{- | Replace the standard functions that could outlast a stop. Needs the
standard libraries.
-}
hardenState :: Lua.State -> IO ()
hardenState = c_harden

foreign import ccall unsafe "agents_timelimit_install"
    c_install :: Lua.State -> Ptr CInt -> IO ()

foreign import ccall unsafe "agents_timelimit_harden"
    c_harden :: Lua.State -> IO ()

-- | The script was stopped while a module function was waiting.
data ScriptStopped = ScriptStopped
    deriving (Show)

instance Exception ScriptStopped where
    displayException _ = "the script was stopped (time limit or cancelled)"

{- | Run an action that may take time, no longer than the script may.

The action runs in its own thread: a stop kills that thread, waits a second
for it to clean up (a tool ends its processes), and goes on without it, since
some waits cannot be interrupted (a DNS lookup). The action must not use the
Lua state.
-}
bounded :: Stop -> IO a -> IO a
bounded stop action = do
    already <- readTVarIO (stopRequested stop)
    when already $ throwIO ScriptStopped
    done <- newEmptyTMVarIO
    mask $ \restore -> do
        worker <- forkIO $ try (restore action) >>= atomically . putTMVar done
        let abandon = void $ forkIO $ killThread worker
        outcome <-
            restore (atomically ((Just <$> readTMVar done) `orElse` (Nothing <$ (readTVar (stopRequested stop) >>= check))))
                `onException` abandon
        case outcome of
            Just (Right a) -> pure a
            Just (Left (e :: SomeException)) -> throwIO e
            Nothing -> do
                abandon
                patience <- newTVarIO False
                _ <- forkIO $ threadDelay 1000000 >> atomically (writeTVar patience True)
                restore $ atomically $ void (readTMVar done) `orElse` (readTVar patience >>= check)
                throwIO ScriptStopped

-- | A file interface whose operations are 'bounded'.
boundedFs :: Stop -> ToolFs -> ToolFs
boundedFs stop fs =
    ToolFs
        { fsName = fsName fs
        , fsRead = b . fsRead fs
        , fsReadMany = b . fsReadMany fs
        , fsWriteAtomic = \p -> b . fsWriteAtomic fs p
        , fsWrite = \p -> b . fsWrite fs p
        , fsMkdir = b . fsMkdir fs
        , fsListNames = b . fsListNames fs
        , fsStat = b . fsStat fs
        , fsCanonical = b . fsCanonical fs
        , fsRemove = b . fsRemove fs
        , fsListTree = b . fsListTree fs
        , fsExec = b . fsExec fs
        }
  where
    b :: IO a -> IO a
    b = bounded stop
