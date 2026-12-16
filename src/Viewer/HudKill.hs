{-# LANGUAGE BangPatterns #-}
-- | HUD-KILL TOMBSTONE (lane B 2026-10-01, memo P/_LANEB_SELFATT_HUDGHOST_2026-10-01.md; Envy [96e2e2] GO).
--
-- THE DEFECT. A sim KillObject on one of OUR HUD roots right after a teleport (the HUD detached server-side: a
-- region-bound HUD whose script detaches it on leaving; the inventory update follows within a second) was only
-- logged ([HUDKILL] in "Viewer.UdpCircuit"). "Viewer.HudCache" never heard of it, and the kill lands inside its
-- post-TP settle window, so its absence-count tombstone never ran. ~20 s later its grace scan found the content-keyed
-- file un-tombstoned and re-injected the whole linkset as synthetics ("sim never delivered") on every stay of the
-- session: a detached HUD drawn back on screen, dead to clicks, its textures pinned at full resolution. [SELFCHECK]
-- also read it as a missing self attachment (att 1/2) because its high-waters never drop.
--
-- THE FIX, in three parts that meet here:
--   * the UDP thread APPENDS killed HUD prims (fullID, monotonic kill time) to 'hudKillQueueRef' and does nothing
--     else ('hudKillEnqueue': one atomic cons, the paletteInvalidQueueRef pattern);
--   * the render thread (PIN_RENDER, "Viewer.HudCache" slow tick) drains it and runs 'hudKillStep', the pure state
--     transition below, then tombstones the content keys it returns;
--   * the tombstone path adds the detached linkset to 'hudKillSelfDetachRef', which [SELFCHECK] folds into its
--     high-waters so a detach is not reported as a missing attachment.
--
-- THE RULE ('hudKillStep'). A kill becomes a tombstone only if (a) its fullID is a HUD ROOT this session has seen
-- parented to the SELF avatar (child prims and anything unknown are ignored), and (b) it is NOT re-delivered: after
-- 'hudKillWindowS' seconds it is absent from the scene, and it was never seen live again after it was first seen
-- gone. A root that is live again after having been gone (kill-then-re-deliver) is cancelled, and so is one that is
-- still live when the window closes (a kill that removed nothing is not evidence of a detach). One stale snapshot
-- that still shows the killed root right after the kill neither cancels nor tombstones.
--
-- QuickChecked by the @hudkill-selftest@ executable (app/HudKillSelftest.hs), with a naive kill-means-detach rule as
-- the negative control. Default ON; @OPENGIRL_HUDKILL_TOMBSTONE=0@ is the opt-out (no enqueue, no drain).
module Viewer.HudKill
  ( -- * Pure state transition
    HudKillState
  , emptyHudKill
  , hudKillPendingCount
  , hudKillPendingKeys
  , HudKillStep(..)
  , hudKillStep
  , hudKillWindowS
  , hudTombstoneNext
    -- * Cross-thread queue (UDP appends, render drains)
  , hudKillEnabled
  , hudKillEnqueue
  , hudKillDrain
    -- * [SELFCHECK] high-water debt
  , hudKillNoteSelfDetach
  , hudKillTakeSelfDetach
  ) where

import Data.ByteString (ByteString)
import Data.IORef
import Data.List (foldl', partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | Seconds a killed root must stay gone before the kill counts as a detach. The grace scan it races runs ~20 s
-- after an era starts and the observed kills land 1-3 s after arrival, so 5 s decides well before the scan.
hudKillWindowS :: Double
hudKillWindowS = 5.0

-- | Pending kills: fullID -> (kill time, seen gone since the kill).
newtype HudKillState k = HudKillState (Map k (Double, Bool))

{-# INLINE emptyHudKill #-}
emptyHudKill :: HudKillState k
emptyHudKill = HudKillState Map.empty

{-# INLINE hudKillPendingCount #-}
hudKillPendingCount :: HudKillState k -> Int
hudKillPendingCount (HudKillState m) = Map.size m

-- | The fullIDs currently pending (the caller probes only these for real, non-synthetic residency).
{-# INLINE hudKillPendingKeys #-}
hudKillPendingKeys :: HudKillState k -> [k]
hudKillPendingKeys (HudKillState m) = Map.keys m

data HudKillStep k = HudKillStep
  { hksState     :: !(HudKillState k)
  , hksTombstone :: ![k]   -- ^ confirmed detaches: tombstone these now
  , hksCancelled :: ![k]   -- ^ re-delivered (or never removed): never tombstone for this kill
  , hksIgnored   :: ![k]   -- ^ kills that are not a known SELF HUD root (children, unknown)
  }

-- | One drain step. @known@ = SELF HUD root fullIDs seen this session; @live@ = fullIDs resident in the scene as
-- REAL (sim-delivered, non-synthetic) objects at this tick; @new@ = kills drained since the last step. A repeated
-- kill of a pending root restarts its window.
{-# INLINE hudKillStep #-}
hudKillStep :: Ord k => Double -> Set k -> Set k -> [(k, Double)] -> HudKillState k -> HudKillStep k
hudKillStep now known live new (HudKillState pend0) =
  let (selfNew, ignored) = partition ((`Set.member` known) . fst) new
      pend1 = foldl' (\m (k, t) -> Map.insert k (t, False) m) pend0 selfNew
      classify k (t, gone)
        | isLive && (gone || expired) = Left k                      -- re-delivered / never removed: cancel
        | not isLive && expired       = Right (Left k)              -- gone through the window: tombstone
        | otherwise                   = Right (Right (t, gone || not isLive))
        where isLive  = Set.member k live
              expired = now - t >= hudKillWindowS
      step (!keep, !tomb, !canc) (k, v) = case classify k v of
        Left c                 -> (keep, tomb, c : canc)
        Right (Left d)         -> (keep, d : tomb, canc)
        Right (Right v')       -> (Map.insert k v' keep, tomb, canc)
      (pend2, tombs, cancs) = foldl' step (Map.empty, [], []) (Map.toList pend1)
  in HudKillStep (HudKillState pend2) (reverse tombs) (reverse cancs) (map fst ignored)

-- | The on-disk tombstone flag of one HUD content key after one slow tick. @live@ = a REAL (sim-delivered) self HUD
-- root with that key is in the scene now; @confirmed@ = 'hudKillStep' confirmed a detach of it this tick. LIVE WINS:
-- a HUD the user wears again (a server re-send / re-attach) always clears the tombstone, so a persisted tombstone can
-- never hide a worn HUD; it only ever gates the grace-inject (the cache restore of a HUD the sim did not deliver).
-- 'hudKillStep' never confirms a live root, so the two inputs never conflict in practice.
{-# INLINE hudTombstoneNext #-}
hudTombstoneNext :: Bool -> Bool -> Bool -> Bool
hudTombstoneNext cur live confirmed
  | live      = False
  | confirmed = True
  | otherwise = cur

-- ---------------------------------------------------------------------------
-- Cross-thread queue
-- ---------------------------------------------------------------------------

{-# NOINLINE hudKillEnabled #-}
hudKillEnabled :: Bool
hudKillEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_HUDKILL_TOMBSTONE"

{-# NOINLINE hudKillQueueRef #-}
hudKillQueueRef :: IORef [(ByteString, Double)]
hudKillQueueRef = unsafePerformIO (newIORef [])

-- | UDP thread: append killed HUD prims (raw 16-byte fullIDs) with the kill time. Nothing else happens off the
-- render thread.
{-# INLINE hudKillEnqueue #-}
hudKillEnqueue :: [ByteString] -> Double -> IO ()
hudKillEnqueue fids t
  | not hudKillEnabled || null fids = pure ()
  | otherwise = atomicModifyIORef' hudKillQueueRef (\q -> (map (\f -> (f, t)) fids ++ q, ()))

-- | Render thread: take everything queued, oldest first.
{-# INLINE hudKillDrain #-}
hudKillDrain :: IO [(ByteString, Double)]
hudKillDrain = reverse <$> atomicModifyIORef' hudKillQueueRef (\q -> ([], q))

-- ---------------------------------------------------------------------------
-- [SELFCHECK] high-water debt (render thread only: HudCache writes, SelfCheck reads)
-- ---------------------------------------------------------------------------

{-# NOINLINE hudKillSelfDetachRef #-}
hudKillSelfDetachRef :: IORef (Int, Int)
hudKillSelfDetachRef = unsafePerformIO (newIORef (0, 0))

-- | Record a confirmed self detach of @att@ attachment roots carrying @prims@ prims.
{-# INLINE hudKillNoteSelfDetach #-}
hudKillNoteSelfDetach :: Int -> Int -> IO ()
hudKillNoteSelfDetach att prims = modifyIORef' hudKillSelfDetachRef (\(a, p) -> (a + att, p + prims))

-- | Take (and clear) the accumulated detach debt: @(attachments, prims)@.
{-# INLINE hudKillTakeSelfDetach #-}
hudKillTakeSelfDetach :: IO (Int, Int)
hudKillTakeSelfDetach = atomicModifyIORef' hudKillSelfDetachRef (\d -> ((0, 0), d))
