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
--   'TextureCache.tcEnvironmentQueue' writers 'requestEnvironmentTextures' callers, readers the texture fetch pool
--   'TextureCache.tcRefitQueue'     writer hs-render ('enqueueRefitJobs'), readers the refitWorker pool
module Viewer.QueueForce
  ( forceList
  , writeQueue
  , appendQueue
  ) where

import Control.Concurrent.STM (STM, TVar, readTVar, writeTVar)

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
