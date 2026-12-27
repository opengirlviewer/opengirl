{-# LANGUAGE BangPatterns #-}
-- | Spillover buffer for incoming scene data.
-- Decouples UDP receive thread from synchronous FFI scene writes.
-- Network thread enqueues parsed SceneObjects; a dedicated consumer
-- thread drains the queue and calls sceneInsert/sceneUpdateTerse.
-- Buffer absorbs burst traffic — objects flow through ASAP, no batching.
module Viewer.SceneBuffer
  ( SceneBuffer
  , SceneUpdate(..)
  , newSceneBuffer
  , enqueueInsert
  , enqueueTerse
  , enqueueFaceTE
  , enqueueKill
  , flushSceneBuffer
  , startSceneConsumer
  , applySceneInsert
  , applySceneKill
  , sceneBufferStats
  ) where

import Control.Concurrent (forkIO, ThreadId)
import Control.Concurrent.STM
import Control.Exception (SomeException, try, mask_)
import Control.Monad (forever, when)
import Data.IORef
import qualified Data.IntSet as IntSet
import Data.Word (Word32)
import System.IO (hFlush, stdout)

import Viewer.Frame.TerseSettle (writeThenNoteMoved)
import Viewer.SceneTypes (SceneObject)
import Viewer.TextureAnimPublication
import Audio.LoopSoundIndex (publishLoopSoundInsert, publishLoopSoundKill)
import Viewer.ParticlePublication
import Viewer.ReflectionPublication
import Viewer.SceneFFI (sceneInsert, sceneUpdateTerse, sceneUpdateTEByLid, sceneRemoveBatch)
import LLCommon.UUID (LLUUID)
import LLPrimitive.TextureEntry (LLTextureEntry)
import qualified Viewer.NetworkReplay as NetReplay

-- | Non-blocking write: returns False if queue is full.
tryWriteTBQueue :: TBQueue a -> a -> STM Bool
tryWriteTBQueue q x = do
  full <- isFullTBQueue q
  if full then return False
  else writeTBQueue q x >> return True

-- | TP/region-reset ONLY: drain every queued update WITHOUT applying it.
-- At teleport the queue holds a backlog of OLD-region ops (inserts + kills —
-- at a 76-avatar club the churn keeps it non-empty); un-flushed they re-apply
-- AFTER the TP sceneClear: old-region debris re-inserts into the empty mirror
-- (run-25 spaceship TP: 273 TestVenue-lid objects) and old kills can erase
-- NEW-region objects via cross-region lid collision. Per-item transactions so
-- the drain can't starve the consumer's STM. Residual race: the old recv
-- thread may enqueue one final packet's ops after this drain (it exits on its
-- next recv via the socket-swap check) — bounded at one packet, vs the
-- unbounded backlog this fixes.
flushSceneBuffer :: SceneBuffer -> IO Int
flushSceneBuffer sb = resetParticlePublication >> go 0
  where
    go :: Int -> IO Int
    go !n = do
      m <- atomically (tryReadTBQueue (sbQueue sb))
      case m of
        Nothing -> do
          when (n > 0) $ modifyIORef' (sbProcessed sb) (+ n)
          pure n
        Just _  -> go (n + 1)

-- | A scene update to be applied to the C++ scene graph.
data SceneUpdate
  = SUInsert !SceneObject
  | SUTerse  !(IORef IntSet.IntSet)        -- moved-lid set, noted AFTER the store write ([TERSE-SETTLE])
             !Word32
             !Float !Float !Float          -- pos
             !Float !Float !Float          -- vel
             !Float !Float !Float !Float   -- rot (quaternion)
             !Float !Float !Float          -- angvel
    -- | Terse-borne TextureEntry apply (per-face colour/alpha/offset + texIDs)
    -- for an existing lid — the terse HUD-button flip path. Applied on the
    -- consumer thread via 'sceneUpdateTEByLid' (same-content _generation bump).
  | SUFaceTE !Word32 ![LLUUID] ![LLTextureEntry]
  | SUKill   ![Word32]

-- | Concurrent queue between UDP receive thread and scene writer.
data SceneBuffer = SceneBuffer
  { sbQueue      :: !(TBQueue (Integer, SceneUpdate))
  , sbEnqueued   :: !(IORef Int)    -- total items enqueued
  , sbProcessed  :: !(IORef Int)    -- total items consumed
  , sbDropped    :: !(IORef Int)    -- items dropped (queue full)
  }

-- | Create a new scene buffer with the given capacity.
{-# INLINE newSceneBuffer #-}
newSceneBuffer :: Int -> IO SceneBuffer
newSceneBuffer capacity = do
  q <- newTBQueueIO (fromIntegral capacity)
  eq <- newIORef 0
  pr <- newIORef 0
  dr <- newIORef 0
  return (SceneBuffer q eq pr dr)

-- | Enqueue a full object insert. 2026-06-10 FIX: BLOCKING (writeTBQueue).
-- The old non-blocking form silently DROPPED inserts when the 8000-slot queue
-- saturated during a cold-load burst — the sim's reliable packet was already
-- ACKed, so the object was gone for the WHOLE SESSION with no retry and no
-- log (the Mystic Harbor brick-wall panel flapped in/out across sessions this
-- way; [ObjWatch] caught it arriving on the wire and never reaching the scene
-- mirror). An object INSERT is correctness-critical and rare relative to terse
-- traffic; blocking the UDP thread for the consumer's ~µs-per-item FFI drain is
-- bounded backpressure (~10-30ms worst case at full queue), strictly better
-- than losing scene content. Terse updates keep try-drop (disposable, re-sent
-- continuously); kills also block (a dropped kill = ghost object; and blocking
-- both preserves insert/kill ORDERING).
--
-- HC#3.3 synchronous-replay-processing: in replay-mode, bypass the
-- queue + consumer-thread async path and apply the update directly
-- on the calling thread. handlePacket runs inline on the main thread
-- under sync-replay (NetworkReplay registerReplayHandlers), so direct
-- FFI calls keep ALL C++ scene writes on the main thread and eliminate
-- the cross-thread interleave that prevented engine-state byte-identical
-- determinism at HC#3.3 iter-1. The consumer thread continues running
-- but its readTBQueue blocks on an empty queue (cheap idle).
{-# INLINE enqueueInsert #-}
enqueueInsert :: SceneBuffer -> SceneObject -> IO ()
enqueueInsert sb !obj = do
  epoch <- particleEnqueueEpoch
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then do
      withReflectionMutation $ mask_ (sceneInsert obj >> publishParticleInsert epoch obj >> publishTextureAnimInsert epoch obj >> publishLoopSoundInsert epoch obj >> publishReflectionInsert epoch obj)
      modifyIORef' (sbEnqueued sb) (+1)
      modifyIORef' (sbProcessed sb) (+1)
    else do
      atomically $ writeTBQueue (sbQueue sb) (epoch, SUInsert obj)
      modifyIORef' (sbEnqueued sb) (+1)

-- | Enqueue a terse position/rotation update. See enqueueInsert for the
-- HC#3.3 sync-replay bypass rationale.
-- [TERSE-SETTLE] the lid enters the moved set only once its pose IS in the C++ store ('writeThenNoteMoved'). Noted
-- at enqueue, a render frame could drain it before the consumer applied the move, re-read the OLD pose, and forget it.
{-# INLINE enqueueTerse #-}
enqueueTerse :: SceneBuffer -> IORef IntSet.IntSet -> Word32
             -> Float -> Float -> Float
             -> Float -> Float -> Float
             -> Float -> Float -> Float -> Float
             -> Float -> Float -> Float
             -> IO ()
enqueueTerse sb !movedRef !lid !px !py !pz !vx !vy !vz !rx !ry !rz !rw !avx !avy !avz = do
  epoch <- particleEnqueueEpoch
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then do
      writeThenNoteMoved movedRef lid $
        withReflectionMutation (sceneUpdateTerse lid px py pz vx vy vz rx ry rz rw avx avy avz)
      modifyIORef' (sbEnqueued sb) (+1)
      modifyIORef' (sbProcessed sb) (+1)
    else do
      written <- atomically $ tryWriteTBQueue (sbQueue sb) (epoch, SUTerse movedRef lid px py pz vx vy vz rx ry rz rw avx avy avz)
      if written
        then modifyIORef' (sbEnqueued sb) (+1)
        else do
          -- terse drops are tolerable (state re-arrives continuously) but must
          -- not be SILENT — log every 10,000th (2026-06-10).
          n <- atomicModifyIORef' (sbDropped sb) (\x -> (x + 1, x + 1))
          when (n `mod` 10000 == 1) $ do
            putStrLn $ "[SceneBuffer] terse drops=" ++ show n ++ " (queue saturated)"
            hFlush stdout

-- | Enqueue a terse-borne TextureEntry apply (colour/alpha/offset + texIDs) for
-- an existing lid. BLOCKING (writeTBQueue), like insert/kill and UNLIKE the
-- transform-only terse: a HUD button's colour flip is correctness-critical and
-- rare relative to pos/rot terse traffic — dropping it silently would resurrect
-- the exact frozen-button bug this fix closes. Ordered after the same packet's
-- SUTerse (pos), so the TE apply reads the pos-updated object. See enqueueInsert
-- for the HC#3.3 sync-replay bypass rationale.
{-# INLINE enqueueFaceTE #-}
enqueueFaceTE :: SceneBuffer -> Word32 -> [LLUUID] -> [LLTextureEntry] -> IO ()
enqueueFaceTE sb !lid texIDs faces = do
  epoch <- particleEnqueueEpoch
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then do
      withReflectionMutation (sceneUpdateTEByLid lid texIDs faces)
      modifyIORef' (sbEnqueued sb) (+1)
      modifyIORef' (sbProcessed sb) (+1)
    else do
      atomically $ writeTBQueue (sbQueue sb) (epoch, SUFaceTE lid texIDs faces)
      modifyIORef' (sbEnqueued sb) (+1)

-- | Enqueue a batch kill (object removal). See enqueueInsert for the
-- HC#3.3 sync-replay bypass rationale.
{-# INLINE enqueueKill #-}
enqueueKill :: SceneBuffer -> [Word32] -> IO ()
enqueueKill sb !ids = do
  epoch <- particleEnqueueEpoch
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then do
      withReflectionMutation $ mask_ (sceneRemoveBatch ids >> publishParticleKill epoch ids >> publishTextureAnimKill epoch ids >> publishLoopSoundKill epoch ids >> publishReflectionKill epoch ids)
      modifyIORef' (sbEnqueued sb) (+1)
      modifyIORef' (sbProcessed sb) (+1)
    else do
      -- 2026-06-10: BLOCKING (see enqueueInsert) — a dropped kill = ghost
      -- object, and blocking both inserts+kills preserves their ordering.
      atomically $ writeTBQueue (sbQueue sb) (epoch, SUKill ids)
      modifyIORef' (sbEnqueued sb) (+1)

-- | Start the consumer thread that drains the queue and applies updates
-- to the C++ scene graph. Returns the thread ID.
-- Consumer runs in a tight loop — processes items as fast as they arrive.
{-# INLINE startSceneConsumer #-}
startSceneConsumer :: SceneBuffer -> IO ThreadId
startSceneConsumer sb = forkIO $ forever $ do
  (epoch, update) <- atomically $ readTBQueue (sbQueue sb)
  result <- try $ applyUpdate epoch update :: IO (Either SomeException ())
  case result of
    Right () -> modifyIORef' (sbProcessed sb) (+1)
    Left  e  -> do
      putStrLn $ "[SceneBuffer] Consumer error: " ++ take 200 (show e)
      hFlush stdout
      modifyIORef' (sbProcessed sb) (+1)  -- count as processed even on error

-- | Apply a single scene update to the C++ scene graph.
{-# INLINE applyUpdate #-}
applyUpdate :: Integer -> SceneUpdate -> IO ()
applyUpdate epoch (SUInsert obj) = withReflectionMutation $ mask_ (sceneInsert obj >> publishParticleInsert epoch obj >> publishTextureAnimInsert epoch obj >> publishLoopSoundInsert epoch obj >> publishReflectionInsert epoch obj)
applyUpdate _ (SUTerse movedRef lid px py pz vx vy vz rx ry rz rw avx avy avz) =
  writeThenNoteMoved movedRef lid $ withReflectionMutation (sceneUpdateTerse lid px py pz vx vy vz rx ry rz rw avx avy avz)
applyUpdate _ (SUFaceTE lid texIDs faces) = withReflectionMutation (sceneUpdateTEByLid lid texIDs faces)
applyUpdate epoch (SUKill ids) = withReflectionMutation $ mask_ (sceneRemoveBatch ids >> publishParticleKill epoch ids >> publishTextureAnimKill epoch ids >> publishLoopSoundKill epoch ids >> publishReflectionKill epoch ids)

-- | Get buffer stats: (enqueued, processed, dropped).
-- Pending = enqueued - processed.
{-# INLINE sceneBufferStats #-}
sceneBufferStats :: SceneBuffer -> IO (Int, Int, Int)
sceneBufferStats sb = do
  eq <- readIORef (sbEnqueued sb)
  pr <- readIORef (sbProcessed sb)
  dr <- readIORef (sbDropped sb)
  return (eq, pr, dr)

-- Unbuffered fallback follows the same successful application boundary.
applySceneInsert :: SceneObject -> IO ()
applySceneInsert obj = do
  epoch <- particleEnqueueEpoch
  withReflectionMutation $ mask_ (sceneInsert obj >> publishParticleInsert epoch obj >> publishTextureAnimInsert epoch obj >> publishLoopSoundInsert epoch obj >> publishReflectionInsert epoch obj)
applySceneKill :: [Word32] -> IO ()
applySceneKill ids = do
  epoch <- particleEnqueueEpoch
  withReflectionMutation $ mask_ (sceneRemoveBatch ids >> publishParticleKill epoch ids >> publishTextureAnimKill epoch ids >> publishLoopSoundKill epoch ids >> publishReflectionKill epoch ids)
