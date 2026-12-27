-- | PIN_SOLE_FORCER writes for cross-thread worker queues (CLAUDE.md PIN TAXONOMY).
--
-- A queue held in a 'TVar' as a plain list is read by a worker pool that pattern
-- matches the head (@case q of (j:rest)@). If the writer leaves the spine or the
-- elements as thunks (@q ++ xs@ forced to WHNF only), the worker forces them, and two
-- workers' optimistic STM transactions can force the SAME cell: a two-forcer domain.
--
-- 'writeQueue' forces every cell and every element (to WHNF) on the WRITING thread,
-- before the write enters the transaction log. Thunks built inside a transaction are
-- private to it until commit, so after this nothing a reader can reach is a thunk:
-- readers only match evaluated constructors, and the tail a worker writes back
-- ('rest') is an evaluated tail. Element types must be WHNF-complete (strict fields,
-- or a newtype over one) for the elements to be fully evaluated.
--
-- Cost: one walk of the written list on the writer (the reader no longer walks thunks).
--
-- Users (2026-11-06, lane-HP, Envy [52ff6f] ruling (3)):
--   'MeshCache.mcLodNeededQueue'    writer hs-render ('runEngineLODReconcile'), readers 'meshLodWorker' pool
--   'MeshCache.mcShadowNeededQueue' writer 'shadowDemandWaiter', readers the meshFetchWorker pool
--   'TextureCache.tcEnvironmentQueue' writers 'requestEnvironmentTextures' callers ('wantNow') and 'requeueAfter', readers the texture fetch pool
--   'TextureCache.tcRefitQueue'     writer hs-render ('enqueueRefitJobs'), readers the refitWorker pool
module Viewer.QueueForce
  ( forceList
  , writeQueue
  , appendQueue
  , wantNow
  , requeueAfter
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', readTVar, writeTVar)
import Control.Monad (void, when)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- | Walk the spine and force each element to WHNF.
forceList :: [a] -> ()
forceList = foldr seq ()
{-# INLINE forceList #-}

-- | Write a queue whose cells and elements are all evaluated on the calling thread.
writeQueue :: TVar [a] -> [a] -> STM ()
writeQueue tv xs = forceList xs `seq` writeTVar tv xs
{-# INLINE writeQueue #-}

-- | Append @xs@ behind the queued items, FIFO, through 'writeQueue'.
appendQueue :: TVar [a] -> [a] -> STM ()
appendQueue tv xs = do
  q <- readTVar tv
  writeQueue tv (q ++ xs)
{-# INLINE appendQueue #-}

-- | These are the wanted ones now, and no others: behind the queued items, each once, and with none of their failed tries
-- counted any more. Gives how many were added.
wantNow :: Ord a => TVar [a] -> TVar (Set.Set a) -> TVar (Map.Map a Int) -> [a] -> STM Int
wantNow queue wanted tries xs = do
  queued <- readTVar queue
  let now = Set.fromList xs
      added = Set.toList (now `Set.difference` Set.fromList queued)
  writeQueue queue (queued ++ added)
  writeTVar wanted $! now
  modifyTVar' tries (`Map.withoutKeys` now)
  pure $! length added

-- | Put @x@ back behind the queued items, @wait@ seconds from now, if it is still wanted then.
requeueAfter :: Eq a => TVar [a] -> STM Bool -> Double -> a -> IO ()
requeueAfter tv stillWanted wait x = x `seq` void (forkIO (do
  threadDelay (round (wait * 1000000))
  atomically $ do
    wanted <- stillWanted
    q <- readTVar tv
    when (wanted && x `notElem` q) $ writeQueue tv (q ++ [x])))
