{-# LANGUAGE BangPatterns #-}
-- | TP_SHED (lane B 2026-09-29; memo P/_LANEB_OWNER_BUGS_RESULT_2026-09-29.md §8b): the DEPARTED-REGION SHED.
--
-- THE DEFECT. After a teleport out of a heavy region the mesh atlas arrives 80-88 % full of the region we just
-- left. The off-frustum avatar admission (AVLOAD, "Viewer.Frame.AvatarResidency") is banded on that pressure:
-- < 0.80 fills by rank, [0.80, 0.92) HOLDs the previous admits and adds none, and the TP reset has just emptied
-- the previous admits -- so NOTHING is admitted. Tier-1 eviction only fires above 0.85, and the departed meshes
-- read as young (the Haskell frame counter barely moves during the loading screen, so the 120-frame min-age holds
-- them). Measured on the avtp_soap_fsi_20260929 capture: after the login TP 1,467 avatar parts were admitted
-- (p90 resolved 16 s); after a busy region -> FSI, zero in 100 s, nRes=0 from +9 s to +62 s. Avatars behind the camera
-- stayed clouds for 60-90 s.
--
-- THE SHED. Armed by the TP reset; runs on the render thread in the main frame loop (so after the first drawn
-- world frame, never under the loading screen), and only while no teleport is active. Each frame while the
-- atlas pressure is >= 'shedTarget' it demotes (HOT -> WARM) up to 'shedBatchMax' meshes that NO object of the
-- current scene references -- the departed region's garbage. The protect set is every mesh any current scene
-- object names (own avatar + attachments, avatars that travelled with us, shared hair, HUDs, the admit set):
-- a new-region mesh that is off-frustum but referenced is never a candidate, and on-frustum-within-DD content
-- is referenced by construction (owner rule 09-28). Demotes go through the normal deferred-destroy path at
-- @frameCount + engineFramesInFlight@ (PIN_RENDER); after each batch the shed waits for those frames so the
-- pressure it reads next includes its own frees. A WARM mesh keeps its bytes: a wrong guess costs a bounded
-- WARM -> HOT re-upload, never a re-download.
--
-- It first waits for the arriving region's object count to settle (see 'settleMinS'), then, for 'windowS', acts
-- whenever the pressure is >= target. It stops at the end of the window, or when no unreferenced HOT mesh is left
-- (the ordinary LRU tiers then carry on exactly as before -- the fallback). One [TPSHED] line per TP.
--
-- The 120-frame min-age is bypassed for these candidates only (minAge = 1: nothing used this frame). The shed
-- makes the loading-screen min-age stall moot for departed meshes; the stall itself is not changed here.
--
-- DEFAULT ON. @OPENGIRL_TP_SHED=0@ is the opt-out (the NEGCTL arm: exactly today's behaviour).
--
-- HOST ROOM ([TPFIX B], lane B 2026-09-30, owner bug P/_LANEB_WED_TP_TEXLOSS_2026-09-30.md). A demote's bytes go
-- to the WARM store, the host atlas. On the owner's Wed run that atlas was FULL from TP3 on; every demote the shed
-- queued was refused there and reverted to HOT, the mesh was still unreferenced, and the shed picked it again:
-- 16,360 "evicted" at Blue Moon Bay were mostly the same refused demotes, all into a full atlas. Now, before each
-- batch, the shed checks host room: when the atlas refused anything since the last batch, or its summed usage is
-- >= 'hostRoomFrac', it first drops the oldest WARM meshes (WARM -> released; a later need re-fetches from the
-- disk cache) and waits for those frees -- the oldest WARM older than 600 frames first, then ANY WARM, oldest
-- first (the departed region's own demotes are garbage by construction). Only when the WARM store is EMPTY, i.e.
-- the host atlas is full of live spill allocations, does it skip demoting ('hostSkipFrames'). It never demotes into
-- a full WARM store. VRAM: a demote frees device-atlas SPACE, not VRAM pages -- the device mesh atlas is a resident
-- allocation counted in the governor's nonTex, so a skipped batch cannot take VRAM over budget; the governor keeps
-- the budget on textures as always. Opt-out @OPENGIRL_TPSHED_HOSTROOM=0@ (the 09-29 behaviour).
module Viewer.Frame.TpShed
  ( tpShedOn
  , armTpShed
  , runTpShed
  ) where

import Control.Monad (when)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Renderer.FFI (rendererGetAtlasUsageStats, AtlasUsageStats(..), engineFramesInFlight,
                     rendererGetHostAtlasUsage, rendererGetHostAtlasFullCount)
import Viewer.MeshCache (MeshCache, evictOldest, evictWarmOldest, getAvatarAdmitSet)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.TeleportFFI (teleportIsActive)

{-# NOINLINE tpShedOn #-}
tpShedOn :: Bool
tpShedOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TP_SHED"

-- | Shed down to here: a margin under AVLOAD's 0.80 admission band.
shedTarget :: Double
shedTarget = 0.76

shedBatchMax, shedBatchMin :: Int
shedBatchMax  = 256
shedBatchMin  = 32

{-# NOINLINE hostRoomOn #-}
hostRoomOn :: Bool
hostRoomOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TPSHED_HOSTROOM"

-- | [TPFIX B] host (WARM) atlas: make room above this summed fill; on no droppable WARM, wait this many frames.
hostRoomFrac :: Double
hostRoomFrac = 0.90

hostSkipFrames, hostWarmDropN :: Int
hostSkipFrames = 240
hostWarmDropN  = 256

-- | r2 (live FNNF 09-29 13:5x: at the first world frame the pressure was 0.74, the r1 shed disarmed "below-target",
-- and the pressure then climbed to 0.83-0.91 as the new region loaded on top of the departed one). The shed now
-- (1) waits until the arriving region's object count has SETTLED -- growth under 1 % for 'settleQuietS', at least
-- 'settleMinS' after the first world frame, at most 'settleMaxS' -- so "unreferenced" really means garbage for this
-- region (the new region's own meshes from an earlier visit are older than the departed region's, and LRU order
-- would otherwise take them first); then (2) stays armed for 'windowS', acting whenever the pressure is >= target.
settleMinS, settleQuietS, settleMaxS, windowS :: Double
settleMinS   = 3
settleQuietS = 2
settleMaxS   = 20
windowS      = 90

data Shed = Shed
  { shT0       :: !Double   -- wall time of the first main-loop frame after the TP (-1 = not started)
  , shNextF    :: !Int      -- next frame allowed to act (deferred-destroy cooldown)
  , shP0       :: !Double   -- pressure at the first frame
  , shPmax     :: !Double
  , shCnt      :: !Int      -- scene object count at the last >= 1 % growth
  , shCntT     :: !Double   -- ... and when
  , shActT     :: !Double   -- when the first batch ran (-1 = never)
  , shEvicted  :: !Int
  , shBatches  :: !Int
  , shMs       :: !Double   -- render-thread time spent inside the shed
  , shMaxMs    :: !Double
  , shFull0    :: !Word64   -- [TPFIX B] host-atlas refusals at the first frame
  , shFullSeen :: !Word64   -- ... at the previous batch
  , shHostDrop :: !Int      -- WARM meshes dropped to make host room
  , shHostSkip :: !Int      -- batches skipped: host full and nothing droppable
  , shHostU0   :: !Word32   -- host used MB at the first frame
  , shHostUMax :: !Word32
  }

{-# NOINLINE shedRef #-}
shedRef :: IORef (Maybe Shed)
shedRef = unsafePerformIO (newIORef Nothing)

-- | Called from the TP reset ('Viewer.TeleportHandler', next to 'resetAvatarResidency'). Render thread.
armTpShed :: IO ()
armTpShed = when tpShedOn $ writeIORef shedRef (Just (Shed (-1) 0 0 0 0 0 (-1) 0 0 0 0 0 0 0 0 0 0))
{-# INLINE armTpShed #-}

-- | One main-loop frame. PIN_RENDER (atlas FFI + deferred-destroy append). A single IORef read when disarmed.
{-# INLINE runTpShed #-}
runTpShed :: MeshCache -> IORef [(Int, IO ())] -> Int -> Map.Map Word32 SceneObject -> IO ()
runTpShed mc deferredRef frameCount objectsRaw = do
  st <- readIORef shedRef
  case st of
    Nothing -> pure ()
    Just s0 -> do
      tpActive <- teleportIsActive
      when (not tpActive && frameCount >= shNextF s0) $ do
        t0 <- getMonotonicTime
        ats <- rendererGetAtlasUsageStats
        (hUsed, hCap) <- if hostRoomOn then rendererGetHostAtlasUsage else pure (0, 0)
        hFull <- if hostRoomOn then rendererGetHostAtlasFullCount else pure 0
        let ratio u c = if c > 0 then fromIntegral u / fromIntegral c else 0 :: Double
            vR = ratio (ausVertexUsedBytes ats) (ausVertexCapacity ats)
            iR = ratio (ausIndexUsedBytes ats) (ausIndexCapacity ats)
            p  = max vR iR
            cnt = Map.size objectsRaw
            hUsedMB = hUsed `div` 1048576
            s1 = if shT0 s0 < 0 then s0 { shT0 = t0, shP0 = p, shCnt = cnt, shCntT = t0
                                        , shFull0 = hFull, shFullSeen = hFull, shHostU0 = hUsedMB } else s0
            s2 = if fromIntegral cnt > 1.01 * fromIntegral (shCnt s1) then s1 { shCnt = cnt, shCntT = t0 } else s1
            s  = s2 { shPmax = max (shPmax s2) p, shHostUMax = max (shHostUMax s2) hUsedMB }
            -- [TPFIX B] host room: refused anything since the last batch, or summed fill at/over hostRoomFrac
            -- (Integer: the Word32 product wraps above 1 GB)
            hostTight = hostRoomOn && hCap > 0
                        && (hFull > shFullSeen s
                            || toInteger hUsed * 100 >= toInteger hCap * round (hostRoomFrac * 100))
            age = t0 - shT0 s
            settled = (age >= settleMinS && t0 - shCntT s >= settleQuietS) || age >= settleMaxS
            finish why = do
              t1 <- getMonotonicTime
              let ms = shMs s + (t1 - t0) * 1000
              writeIORef shedRef Nothing
              putStrLn $ "[TPSHED] done reason=" ++ why ++ " windowS=" ++ f2 age
                      ++ " actAtS=" ++ (if shActT s < 0 then "-" else f2 (shActT s - shT0 s))
                      ++ " pressure=" ++ f2 (shP0 s) ++ "->" ++ f2 p ++ " max=" ++ f2 (shPmax s)
                      ++ " objects=" ++ show cnt
                      ++ " evicted=" ++ show (shEvicted s) ++ " batches=" ++ show (shBatches s)
                      ++ " shedMs=" ++ f2 ms ++ " maxBatchMs=" ++ f2 (max (shMaxMs s) ((t1 - t0) * 1000))
                      ++ " hostMB=" ++ show (shHostU0 s) ++ "->" ++ show hUsedMB ++ "/" ++ show (hCap `div` 1048576)
                      ++ " hostMaxMB=" ++ show (shHostUMax s)
                      ++ " hostRefused=" ++ show (hFull - shFull0 s)
                      ++ " hostWarmDropped=" ++ show (shHostDrop s) ++ " hostSkips=" ++ show (shHostSkip s)
              hFlush stdout
        if age > windowS then finish (if shBatches s == 0 then "window-no-shed" else "window")
        else if not settled || p < shedTarget then writeIORef shedRef (Just s)
        else if hostTight then do
          -- [TPFIX B] never demote into a full WARM store: drop the oldest WARM first (released through the
          -- engine's deferred destroy), then wait for those frees before the next batch: WARM older than 600
          -- frames first, else ANY WARM (a later need re-fetches from the disk cache). WARM empty (the host atlas
          -- holds only live spill allocations) => skip demoting for hostSkipFrames.
          nOld  <- evictWarmOldest mc hostWarmDropN 600 Set.empty
          nDrop <- if nOld > 0 then pure nOld else evictWarmOldest mc hostWarmDropN 1 Set.empty
          t1 <- getMonotonicTime
          let dt = (t1 - t0) * 1000
              s' = s { shFullSeen = hFull, shHostDrop = shHostDrop s + nDrop
                     , shHostSkip = shHostSkip s + (if nDrop == 0 then 1 else 0)
                     , shMs = shMs s + dt, shMaxMs = max (shMaxMs s) dt
                     , shNextF = frameCount + (if nDrop == 0 then hostSkipFrames else engineFramesInFlight + 1) }
          writeIORef shedRef (Just s')
        else do
          -- Every mesh a current scene object names. Superset of every protect set the eviction tiers build
          -- (visible, distance, self-attach, hover, admit): all of those are meshes of current scene objects.
          admit <- getAvatarAdmitSet
          let !referenced = Set.union admit $ Set.fromList
                [ m | so <- Map.elems objectsRaw, Just m <- [soMeshID so] ]
              usedB = fromIntegral (ausVertexUsedBytes ats) + fromIntegral (ausIndexUsedBytes ats) :: Double
              capB  = fromIntegral (ausVertexCapacity ats) + fromIntegral (ausIndexCapacity ats) :: Double
              wantB = max 0 (usedB - shedTarget * capB)
              -- a rough per-mesh size from the atlas: enough to size one batch, never to decide correctness
              perB  = max (64 * 1024) (usedB / fromIntegral (max 1 (Set.size referenced)))
              n     = max shedBatchMin (min shedBatchMax (ceiling (wantB / perB)))
          (releases, evicted) <- evictOldest mc n 1 referenced
          t1 <- getMonotonicTime
          let dt = (t1 - t0) * 1000
              s' = s { shEvicted = shEvicted s + length evicted, shBatches = shBatches s + 1
                     , shFullSeen = hFull
                     , shMs = shMs s + dt, shMaxMs = max (shMaxMs s) dt
                     , shActT = if shActT s < 0 then t0 else shActT s
                     , shNextF = frameCount + engineFramesInFlight + 1 }
          if null evicted
            then finish "no-unreferenced-left"   -- fallback: the ordinary LRU tiers carry on unchanged
            else do
              modifyIORef' deferredRef ((frameCount + engineFramesInFlight, sequence_ releases) :)
              writeIORef shedRef (Just s')
  where
    f2 x = showFFloat (Just 2) x ""
