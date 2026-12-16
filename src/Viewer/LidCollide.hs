-- | [LIDCOLLIDE] oracle (lane A, 2026-09-29, F1 replay-TP fix): counts home-scene inserts and KillObjects that hit a
-- localID which is RESIDENT in the scene from a DIFFERENT region handle. The home scene is keyed by bare localID, and
-- simulators reuse localIDs across regions, so such a hit silently overwrites or removes another region's object
-- (the tpsoak "pizza floor", P/_PIZZA_FLOOR_DROPOUT_TRIAGE_2026-09-29.md).
--
-- The residency mirror is lid -> region at insert time. Kills remove, and 'lidCollideSceneClear' empties it exactly
-- where the viewer clears the home scene for a new region ('resetSceneStateForTeleport'). So after a correct teleport
-- the count stays 0; a replay that skips the teardown (OPENGIRL_REPLAY_TP_TEARDOWN=0, the NEGCTL) counts every
-- cross-region reuse. Leg-only diagnostic, armed by OPENGIRL_LIDCOLLIDE=1 (default off, one Bool test per insert).
-- Zero-import leaf so SceneFFI and UdpCircuit can both call it. PIN class: FREE (IORef bookkeeping, any thread).
module Viewer.LidCollide
  ( lidCollideEnabled
  , lidCollideSetRegion
  , lidCollideNoteInsert
  , lidCollideNoteKill
  , lidCollideSceneClear
  ) where

import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.Word (Word32, Word64)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad (when)
import Numeric (showHex)

{-# NOINLINE lidCollideEnabled #-}
lidCollideEnabled :: Bool
lidCollideEnabled = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_LIDCOLLIDE")

-- (current region, lid -> region, insert hits, kill hits, clears)
data St = St !Word64 !(IM.IntMap Word64) !Int !Int !Int

{-# NOINLINE stRef #-}
stRef :: IORef St
stRef = unsafePerformIO (newIORef (St 0 IM.empty 0 0 0))

-- | The region the home circuit is receiving from (the RegionData handle of the latest ObjectUpdate).
{-# INLINE lidCollideSetRegion #-}
lidCollideSetRegion :: Word64 -> IO ()
lidCollideSetRegion rh = when (lidCollideEnabled && rh /= 0) $
  atomicModifyIORef' stRef (\(St _ m u k c) -> (St rh m u k c, ()))

-- | A home-scene insert of this lid. A resident entry from another region = a collision.
{-# INLINE lidCollideNoteInsert #-}
lidCollideNoteInsert :: Word32 -> IO ()
lidCollideNoteInsert lid = when lidCollideEnabled $ do
  hit <- atomicModifyIORef' stRef $ \(St rh m u k c) ->
    let i = fromIntegral lid
        h = case IM.lookup i m of { Just r | r /= rh && rh /= 0 -> True; _ -> False }
    in (St rh (IM.insert i rh m) (if h then u + 1 else u) k c, if h then Just (u + 1, rh) else Nothing)
  case hit of
    Just (n, rh) | n == 1 || n `mod` 200 == 0 -> do
      putStrLn ("[LIDCOLLIDE] insert hit #" ++ show n ++ " lid=" ++ show lid ++ " resident from another region; current=0x" ++ showHex rh "")
      hFlush stdout
    _ -> pure ()

-- | KillObject ids from the current region. A resident entry from another region = a collision.
{-# INLINE lidCollideNoteKill #-}
lidCollideNoteKill :: [Word32] -> IO ()
lidCollideNoteKill ids = when lidCollideEnabled $ do
  (n, n0) <- atomicModifyIORef' stRef $ \(St rh m u k c) ->
    let step (mm, kk) lid = let i = fromIntegral lid in case IM.lookup i mm of
          Just r | r /= rh && rh /= 0 -> (IM.delete i mm, kk + 1)
          Just _                      -> (IM.delete i mm, kk)
          Nothing                     -> (mm, kk)
        (m', k') = foldl step (m, k) ids
    in (St rh m' u k' c, (k', k))
  when (n > n0 && (n0 == 0 || n `div` 200 /= n0 `div` 200)) $ do
    putStrLn ("[LIDCOLLIDE] kill hit total=" ++ show n ++ " (KillObject lid resident from another region)")
    hFlush stdout

-- | The home scene was cleared for a new region: the mirror empties with it. Prints the running totals.
{-# INLINE lidCollideSceneClear #-}
lidCollideSceneClear :: String -> IO ()
lidCollideSceneClear site = when lidCollideEnabled $ do
  (u, k, c, n) <- atomicModifyIORef' stRef $ \(St rh m u k c) -> (St rh IM.empty u k (c + 1), (u, k, c + 1, IM.size m))
  putStrLn ("[LIDCOLLIDE] scene clear #" ++ show c ++ " site=" ++ site ++ " residentDropped=" ++ show n
            ++ " | totals insertHits=" ++ show u ++ " killHits=" ++ show k)
  hFlush stdout
