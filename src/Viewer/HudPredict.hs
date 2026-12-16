{-# LANGUAGE BangPatterns #-}
-- | Viewer.HudPredict — client-authoritative HUD click-flip prediction
-- (yeuph design directive 2026-07-10, _HANDOFF_HUD_2026-07-11.md §7.4:
-- "Why would the color be linked to the server? We decide the color.").
--
-- The wire truth (packet capture 2026-07-11, _hudcache_test4.nrpcap): when a HUD
-- button is clicked the sim re-broadcasts the changed prim's TE — but only for
-- SOME prims (one button got 15 updates, three sibling prims got zero), and
-- round-trip latency reads as broken against the UX bar (click → visual change
-- NEXT frame, like Firestorm).  So the viewer learns each face's observed visual
-- states and, on a tap, flips the face to its previous distinct state LOCALLY the
-- same frame.  The server's eventual update is AUTHORITATIVE: any fresh server TE
-- for a predicted face (match or mismatch) clears the override and is learned.
--
-- == Mechanism
--   * LEARN  ('hudPredictLearn', render thread, every frame over hudResolved):
--     per (lid, face), keep the last 4 DISTINCT quantized TE states, newest first.
--     While an override is live, a server TE that differs from the prediction-time
--     baseline means the server spoke → drop the override (server wins even when
--     it disagrees) and learn the new state.
--   * PREDICT ('hudPredictOnTap', tap seam in HUDInteraction): for the hit
--     (lid, face), if ≥2 distinct states are known and the CURRENT state is the
--     newest, flip to the previous distinct state (two-state toggle inference).
--   * RENDER ('hudPredictOverlay', consumed by Viewer.Frame.HudRender): the
--     overlay patches soFaceData/soTextureIDs on the frame's HUD list ABOVE the
--     hudFP/teSig fold, so a prediction busts the HUD draw cache and renders the
--     SAME frame the tap happened.
--
-- == Threading
--   All three entry points run on the RENDER thread (tap handling, hudCacheTick,
--   runHudRender are all render-thread).  Module-level NOINLINE IORefs (the
--   'hudPendingRef' pattern) — no cross-thread access, no forkIO.
--
-- Lids are per-session (attachment fullIDs/lids churn on relog) so the maps are
-- in-memory only; cross-session persistence of learned states rides the hudcache
-- BGHC container (v3, next session).  ON by default; OPENGIRL_HUD_PREDICT=0 is
-- the only opt-out.
module Viewer.HudPredict
  ( hudPredictLearn
  , hudPredictOnTap
  , hudPredictOverlay
  , hudPredictClear
  ) where

import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import Control.Monad (when, unless)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)

import LLCommon.UUID (uuidBytes)
import qualified Data.ByteString as BS
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.SceneTypes (SceneObject(..))

-- | OPENGIRL_HUD_PREDICT=0 disables prediction (learning still runs — it is
-- cheap and keeps the state history warm for a mid-session re-enable).
{-# NOINLINE hudPredictEnabled #-}
hudPredictEnabled :: Bool
hudPredictEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_HUD_PREDICT"

-- | Quantized TE identity — the state key.  Colors at 1/255 (wire precision),
-- UV at 1/1000 (getHudMat key precision), texture identity via raw UUID bytes.
type QTE = (Int, Int, Int, Int, BS.ByteString, Int, Int, Int, Int, Int)

qte :: LLTextureEntry -> QTE
qte te =
  let q8 x   = round (x * 255)  :: Int
      q1k x  = round (x * 1000) :: Int
  in ( q8 (teColorR te), q8 (teColorG te), q8 (teColorB te), q8 (teColorA te)
     , uuidBytes (teID te)
     , q1k (teScaleS te), q1k (teScaleT te)
     , q1k (teOffsetS te), q1k (teOffsetT te)
     , q1k (teGlow te) )

-- | (lid, face) → distinct observed states, NEWEST FIRST, capped.  The full
-- LLTextureEntry rides along for rendering the flip.
{-# NOINLINE observedRef #-}
observedRef :: IORef (Map (Word32, Int) [(QTE, LLTextureEntry)])
observedRef = unsafePerformIO (newIORef Map.empty)

-- | Live overrides: (lid, face) → (predicted TE to render, baseline = the REAL
-- state at prediction time; any server TE ≠ baseline clears the override).
{-# NOINLINE overrideRef #-}
overrideRef :: IORef (Map (Word32, Int) (LLTextureEntry, QTE))
overrideRef = unsafePerformIO (newIORef Map.empty)

historyCap :: Int
historyCap = 4

-- | Per-frame learning + server reconciliation over the frame's HUD prims.
-- Cheap: HUD lists are 2-10 prims × ≤4 tracked faces; Map ops on tiny maps.
{-# INLINABLE hudPredictLearn #-}
hudPredictLearn :: [SceneObject] -> IO ()
hudPredictLearn prims = do
  ovr0 <- readIORef overrideRef
  obs0 <- readIORef observedRef
  let step (!obs, !ovr) (lid, fi, te) =
        let k = (lid, fi)
            q = qte te
        in case Map.lookup k ovr of
             Just (_predTE, baseline)
               | q /= baseline ->
                   -- Server spoke (match or mismatch vs prediction): authoritative.
                   (learn k q te obs, Map.delete k ovr)
               | otherwise -> (obs, ovr)   -- server silent: keep the override
             Nothing -> (learn k q te obs, ovr)
      learn k q te obs =
        let hist = Map.findWithDefault [] k obs
        in case hist of
             ((q0, _) : _) | q0 == q -> obs           -- unchanged: no churn
             _ -> Map.insert k (take historyCap ((q, te) : filter ((/= q) . fst) hist)) obs
      faces so = [ (soLocalID so, fi, te)
                 | (fi, te) <- zip [0 :: Int ..] (soFaceData so) ]
      (obs1, ovr1) = foldl' step (obs0, ovr0) (concatMap faces prims)
  when (Map.size obs1 /= Map.size obs0 || obs1 /= obs0) $ writeIORef observedRef obs1
  unless (ovr1 == ovr0 && Map.size ovr1 == Map.size ovr0) $ writeIORef overrideRef ovr1

-- | Tap seam: predict the flip for the hit face.  Returns True when a
-- prediction was applied (≥2 distinct states known and the current state is
-- the newest — the two-state-toggle inference).
{-# INLINABLE hudPredictOnTap #-}
hudPredictOnTap :: Word32 -> Int -> IO Bool
hudPredictOnTap lid fi
  | not hudPredictEnabled = pure False
  | otherwise = do
      obs <- readIORef observedRef
      case Map.lookup (lid, fi) obs of
        Just ((qCur, _teCur) : (qPrev, tePrev) : _) | qCur /= qPrev -> do
          modifyIORef' overrideRef (Map.insert (lid, fi) (tePrev, qCur))
          putStrLn $ "[HUD-PREDICT] flip lid=" ++ show lid ++ " f" ++ show fi
                   ++ " -> previous state (same-frame)"
          hFlush stdout
          pure True
        _ -> pure False

-- | Overlay for the renderer: (lid, face) → TE to render instead of the real one.
{-# INLINE hudPredictOverlay #-}
hudPredictOverlay :: IO (Map (Word32, Int) LLTextureEntry)
hudPredictOverlay
  | not hudPredictEnabled = pure Map.empty
  | otherwise             = Map.map fst <$> readIORef overrideRef

-- | Session-boundary reset (TP scene clear / logout): lids are per-session.
{-# INLINE hudPredictClear #-}
hudPredictClear :: IO ()
hudPredictClear = do
  writeIORef observedRef Map.empty
  writeIORef overrideRef Map.empty
