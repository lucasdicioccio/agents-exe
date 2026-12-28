{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

{- |
Benchmarks of the OS model ("System.Agents.OS"): entities and components in a
'World', queries over them, locks, and the resource registry.

See "Benchmarks" in documentation/AI-CONTEXT.md for how to run them.
-}
module Main (main) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Monad (forM_, replicateM_, void)
import Criterion.Main (Benchmark, bench, bgroup, defaultMain, whnfIO)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text

import System.Agents.OS.Concurrent.Locks (newRWLock, withReadLock, withWriteLock)
import System.Agents.OS.Core
import System.Agents.OS.Resources

main :: IO ()
main = do
    -- Worlds are filled here and keep their size: a benchmark that added
    -- entities to a shared one would get slower with every iteration.
    world <- newAgentWorld
    known <- createTestAgent world "known"
    unknown <- createEntity
    populated <- mapM populatedWorld [10, 100, 1000]
    defaultMain
        [ bgroup "Entity Creation" entityCreationBenchmarks
        , bgroup "Component Operations" (componentOperationBenchmarks world known unknown)
        , bgroup "Query Performance" (map queryBenchmark populated)
        , bgroup "Concurrent Access" concurrentAccessBenchmarks
        , bgroup "Resource Management" resourceManagementBenchmarks
        ]

entityCreationBenchmarks :: [Benchmark]
entityCreationBenchmarks =
    [ bench "create single entity" $ whnfIO createEntity
    , bench "create 1000 entities" $ whnfIO $ replicateM_ 1000 createEntity
    , bench "create a world with 100 agents" $ whnfIO $ populatedWorld 100
    ]

componentOperationBenchmarks :: World -> EntityId -> EntityId -> [Benchmark]
componentOperationBenchmarks world known unknown =
    [ bench "set component" $ whnfIO $ atomically $ setComponent world known (testAgentConfig "test")
    , bench "get component (hit)" $ whnfIO $ atomically $ getComponent @AgentConfig world known
    , bench "get component (miss)" $ whnfIO $ atomically $ getComponent @AgentConfig world unknown
    , -- Read back, so that no chain of unevaluated changes builds up.
      bench "modify component, read it" $
        whnfIO $
            atomically $ do
                modifyComponent @AgentConfig world known $ \c -> c{agentName = "modified"}
                getComponent @AgentConfig world known
    ]

queryBenchmark :: (Int, World) -> Benchmark
queryBenchmark (n, world) =
    bench ("query " <> show n <> " entities with component") $
        whnfIO $
            length <$> atomically (allEntitiesWithComponent @AgentConfig world)

concurrentAccessBenchmarks :: [Benchmark]
concurrentAccessBenchmarks =
    [ bench "concurrent entity creation (10 threads)" $
        whnfIO $
            forConcurrently_ [(1 :: Int) .. 10] $
                \_ -> replicateM_ 100 createEntity
    , bench "concurrent reads (RWLock)" $ whnfIO $ lockBenchmark (const False)
    , bench "exclusive writes (RWLock)" $ whnfIO $ lockBenchmark (const True)
    , bench "mixed read/write (RWLock)" $ whnfIO $ lockBenchmark (\i -> i `mod` 10 == 0)
    ]

-- | 100 threads that each take one lock once, for writing where asked.
lockBenchmark :: (Int -> Bool) -> IO ()
lockBenchmark writes = do
    lock <- atomically newRWLock
    counter <- newTVarIO (0 :: Int)
    forConcurrently_ [1 .. 100] $ \i ->
        if writes i
            then withWriteLock lock $ atomically $ modifyTVar' counter (+ 1)
            else withReadLock lock $ void $ readTVarIO counter

resourceManagementBenchmarks :: [Benchmark]
resourceManagementBenchmarks =
    [ bench "create 100 resources" $ whnfIO $ do
        ctx <- newContext
        replicateM_ 100 $ createTestResource ctx
    , bench "create a resource, access it 100 times" $ whnfIO $ do
        ctx <- newContext
        rid <- createTestResource ctx
        replicateM_ 100 $ withResource (contextRegistry ctx) rid pure
    , bench "create and clean up 100 resources" $ whnfIO $ do
        ctx <- newContext
        replicateM_ 100 $ createTestResource ctx
        cleanupScope (contextRegistry ctx) ProgramScope
    ]
  where
    newContext = ResourceContext [ProgramScope] <$> atomically newResourceRegistry

-- | A resource that holds nothing: only the registry's own cost is measured.
createTestResource :: ResourceContext -> IO ResourceId
createTestResource ctx =
    createResource ctx (HttpManagerResource $ HttpManagerConfig 10 30 60) $ \rid ->
        pure
            ResourceHandle
                { handleId = rid
                , handleCleanup = pure ()
                , handleAccess = \f -> f (ResourceAccessor ())
                }

newAgentWorld :: IO World
newAgentWorld = atomically $ do
    world <- newWorld
    registerComponentStore world (Proxy @AgentConfig)

-- | A world of that many agents, and their number.
populatedWorld :: Int -> IO (Int, World)
populatedWorld n = do
    world <- newAgentWorld
    forM_ [1 .. n] $ \i -> createTestAgent world ("agent-" <> Text.pack (show i))
    pure (n, world)

createTestAgent :: World -> Text -> IO EntityId
createTestAgent world name = do
    eid <- createEntity
    atomically $ setComponent world eid (testAgentConfig name)
    pure eid

testAgentConfig :: Text -> AgentConfig
testAgentConfig name =
    AgentConfig
        { agentName = name
        , agentModel = ModelConfig "openai" "https://api.openai.com/v1" "gpt-4" "key1"
        , agentSystemPrompt = "You are a benchmark agent"
        , agentToolboxBindings = []
        }
