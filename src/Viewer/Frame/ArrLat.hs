{-# LANGUAGE BangPatterns #-}
-- | [ARRLAT] avatar-arrival latency witness (lane B, VISPHASE gate 2026-09-28) -- LEG-ONLY DIAGNOSTIC, DEFAULT OFF
-- (@OPENGIRL_ARRLAT=1@); delete with the VISPHASE gate instruments.
--
-- The pre-registered R2/VISPHASE question (P/_SCOPE_CPU_NEXT_CHUNK_2026-09-27.md sec 3 "Open R2 item"; Envy ruling 3):
-- does the chunk delay the commit of an ARRIVING avatar? Per avatar root lid: the first frame its root is in the
-- frame's visible avatar rows (the worker's rbVisAvatars + the held rows -- the SAME rows in every arm) and the first
-- frame at or after that on which the engine's committed skinned-avatar set contains it. latency = commit - visible,
-- in frames; with the frame-locked camera (FRAMECLOCK) the poses match per frame index across arms.
-- Cost: O(visible avatars + committed avatars) per bundle frame; enabled identically in every arm of a gate.
--   per resolution with latency > 30 f: [ARRLAT] f= lid= vis= lat=
--   every 300 frames:                  [ARRLAT-SUM] f= resolved= p50= p90= max= pending= pendingMaxAge=
module Viewer.Frame.ArrLat
  ( arrLatOn
  , arrLatStep
  ) where

import Control.Monad (forM_, when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (sort)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE arrLatOn #-}
arrLatOn :: Bool
arrLatOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_ARRLAT")

data ArrSt = ArrSt
  { asPending :: !(IntMap.IntMap Int)   -- lid -> first visible frame, not yet committed
  , asDone    :: !IntSet.IntSet         -- lids already resolved (first arrival only)
  , asLats    :: ![Int]                 -- resolved latencies (frames)
  }

{-# NOINLINE arrRef #-}
arrRef :: IORef ArrSt
arrRef = unsafePerformIO (newIORef (ArrSt IntMap.empty IntSet.empty []))

pct :: [Int] -> Double -> Int
pct [] _ = -1
pct xs q = let s = sort xs; k = min (length s - 1) (max 0 (round (q * fromIntegral (length s - 1)))) in s !! k

-- | One bundle frame: the visible avatar root lids and the engine's committed skinned-avatar ids.
{-# INLINE arrLatStep #-}
arrLatStep :: Int -> [Word32] -> [Word32] -> IO ()
arrLatStep !frame visLids commIds = do
  st <- readIORef arrRef
  let comm = IntSet.fromList (map fromIntegral commIds)
      newVis = [ l | l0 <- visLids, let l = fromIntegral l0
                   , not (IntMap.member l (asPending st)), not (IntSet.member l (asDone st)) ]
      pend1 = foldr (\l m -> IntMap.insert l frame m) (asPending st) newVis
      (resolved, pend2) = IntMap.partitionWithKey (\l _ -> IntSet.member l comm) pend1
      lats = [ (l, v, frame - v) | (l, v) <- IntMap.toList resolved ]
  forM_ lats $ \(l, v, lat) -> when (lat > 30) $
    putStrLn $ "[ARRLAT] f=" ++ show frame ++ " lid=" ++ show l ++ " vis=" ++ show v ++ " lat=" ++ show lat
  let st' = st { asPending = pend2
               , asDone = IntSet.union (asDone st) (IntMap.keysSet resolved)
               , asLats = [ lat | (_, _, lat) <- lats ] ++ asLats st }
  writeIORef arrRef st'
  when (frame > 0 && frame `mod` 300 == 0) $ do
    let ls = asLats st'
        ages = [ frame - v | v <- IntMap.elems pend2 ]
    putStrLn $ "[ARRLAT-SUM] f=" ++ show frame ++ " resolved=" ++ show (length ls)
      ++ " p50=" ++ show (pct ls 0.5) ++ " p90=" ++ show (pct ls 0.9) ++ " max=" ++ show (if null ls then -1 else maximum ls)
      ++ " pending=" ++ show (IntMap.size pend2) ++ " pendingMaxAge=" ++ show (if null ages then 0 else maximum ages)
    hFlush stdout
