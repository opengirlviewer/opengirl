{-# LANGUAGE BangPatterns #-}
-- | [TERSE-SETTLE] (lane-LIGHT 2026-12-21/22, Nightfall projector cones): WHEN a terse-moved object is poked.
--
-- The draw body of frame n reads the scene bundle, which is normally one frame old (SceneDoubleBuffer, lag-1).
-- A poke on the arrival frame therefore writes the OLD pose, and on cache-hit frames nothing else rewrites it, so
-- the prim stays stale until the next draw-cache miss while its light (rebuilt every frame) has already turned.
-- So each move batch waits here, tagged with its arrival frame, until the map that drives the frame contains it.
--
-- That needs "moved" to mean "the new pose is IN the C++ store": 'writeThenNoteMoved' is the only way a lid enters
-- the moved set. A bundle stamped n is built from a snapshot taken after frame n drained that set (the old small-delta
-- arm, OPENGIRL_SCSNAP=0, does not refresh movers). A write between drain and snapshot is poked one frame late, once.
--
-- 'terseSettleStep' is pure; pin class of its caller: PIN_RENDER (the poke's own node). 'writeThenNoteMoved' runs on
-- the thread that writes the store (the scene-buffer consumer live, the main thread in replay).
-- Test: app/TerseSettleSelftest.hs.
module Viewer.Frame.TerseSettle
  ( TersePending
  , emptyTersePending
  , tersePendingMax
  , terseSettleStep
  , writeThenNoteMoved
  ) where

import Data.IORef (IORef)
import qualified Data.IntSet as IntSet
import Data.Word (Word32)

import Viewer.StrictPublish (atomicModifyIORefForced_)

-- | Move batches (arrival frame, lids) that no driving map has contained yet, newest first.
type TersePending = [(Int, IntSet.IntSet)]

emptyTersePending :: TersePending
emptyTersePending = []

-- | Most batches kept. Past it (the scene worker is far behind) the two NEWEST merge under the newer frame: nothing
-- is forgotten, nothing is poked early, and the older batches keep their frames, so they still come due.
tersePendingMax :: Int
tersePendingMax = 64

-- | One frame. Batches, not one frame per lid: a prim that moves every frame is poked every
-- frame, as long as the bundle is at most 'tersePendingMax' frames behind (further behind, merged batches come late).
terseSettleStep
  :: Bool             -- ^ False = the old rule: poke on the arrival frame
  -> Int              -- ^ this frame
  -> Maybe Int        -- ^ frame stamp of the bundle that drives this frame; Nothing = the live maps drive it
  -> IntSet.IntSet    -- ^ lids that moved this frame
  -> TersePending
  -> (IntSet.IntSet, TersePending)   -- ^ (lids to poke now, still waiting)
terseSettleStep False _ _ moved _ = (moved, [])
terseSettleStep True now mStamp moved pend0 =
  let stamp  = maybe now id mStamp
      pend1  = if IntSet.null moved then pend0 else (now, moved) : pend0
      wait   = [ b | b@(f, _) <- pend1, f > stamp ]
      !due   = IntSet.unions [ l | (f, l) <- pend1, f <= stamp ]
      !n     = length wait
  in case wait of
       (f, a) : (_, b) : older | n > tersePendingMax -> let !ab = IntSet.union a b in (due, (f, ab) : older)
       _                                             -> (due, wait)

-- | Write an object's new pose into the store, THEN list it as moved. If the write throws, it is not listed.
{-# INLINE writeThenNoteMoved #-}
writeThenNoteMoved :: IORef IntSet.IntSet -> Word32 -> IO () -> IO ()
writeThenNoteMoved movedRef !lid write = do
  write
  atomicModifyIORefForced_ movedRef (IntSet.insert (fromIntegral lid))
