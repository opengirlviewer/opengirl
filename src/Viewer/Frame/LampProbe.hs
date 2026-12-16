{-# LANGUAGE BangPatterns #-}

-- | [LAMPPROBE 2026-08-18] Diagnostic-only probe for the Blue Moon lampshade
-- rendering bug (retained/cached vs fresh-dispatch divergence + the owner's
-- per-step frame-discontinuity hypothesis).
--
-- Default OFF. Armed with OPENGIRL_LAMPPROBE=1. Delete with the specimen.
--
-- All logic lives here (NOINLINE), called once from the ensureVolumeCached call
-- site in DrawLoopBody — per memory/feedback_mesheviction_simplifier_cliff: new
-- code near dispatchPrim goes in a sibling module and is CALLED, so the huge
-- do-block's Core is unchanged.
--
-- It answers three questions with one leg:
--   1. Does a lampshade prim's VolumeParams (vp) CHANGE after first sight?
--      (logs on first-sight AND on any per-lid vp change; a change => the
--      un-journaled-volume-drift class the mod-31 walk was healing.)
--   2. Is the volume a cache HIT or MISS at each dispatch? (hit=False after
--      first gen => a re-generation; the walk's only load-bearing prim product.)
--   3. Is the per-step path FRAME discontinuous over a ~90 deg arc? (dumps
--      ppQuat + pathLocalZ for every generated path step; the owner's
--      hypothesis predicts a contiguous block of steps with a jumped frame.)
module Viewer.Frame.LampProbe
  ( lampProbeGen
  ) where

import Data.Word (Word32)
import Data.IORef
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import qualified Data.IntMap.Strict as IM

import Viewer.SceneTypes (VolumeParams(..))
import Viewer.Volume
  ( dequantizeParams, DequantizedParams(..)
  , generateCirclePath, PathPt(..), pathLocalZ
  )

{-# NOINLINE probeEnabled #-}
probeEnabled :: Bool
probeEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_LAMPPROBE"
  pure $! mv == Just "1"

-- per localID state: (last vp seen, number of times dispatched). Lets us emit on
-- first-sight, on vp change, on a REPEAT cache-MISS (deferral/stranding), and a
-- sparse heartbeat that proves the prim is actually being re-dispatched.
{-# NOINLINE lastVpRef #-}
lastVpRef :: IORef (IM.IntMap (VolumeParams, Int))
lastVpRef = unsafePerformIO (newIORef IM.empty)

{-# NOINLINE lineCountRef #-}
lineCountRef :: IORef Int
lineCountRef = unsafePerformIO (newIORef 0)

maxRecords :: Int
maxRecords = 3000

-- Lampshade family signature: a CIRCLE path (sphere/torus/tube/ring) with a
-- hollow. The cap-normal / frame issue lives in the PATH_CIRCLE family; hollow
-- gives the two-skin shell the owner describes. (We do NOT require a cut here so
-- a non-cut hollow sphere is also captured for completeness.)
isLampSig :: DequantizedParams -> Bool
isLampSig dp = dpPathCurve dp == 0x20 && dpProfileHollow dp > 0.001

-- | Probe one prim's volume dispatch. lid/wc from the dispatchPrim entry; isHit
-- is whether the vp was already in dlbVolCacheRef at call time.
{-# NOINLINE lampProbeGen #-}
lampProbeGen :: Word32 -> (Float, Float, Float) -> VolumeParams -> Bool -> IO ()
lampProbeGen lid (wx, wy, wz) vp isHit
  | not probeEnabled = pure ()
  | otherwise = do
      let dp = dequantizeParams vp
      if not (isLampSig dp)
        then pure ()
        else do
          n <- readIORef lineCountRef
          if n >= maxRecords
            then pure ()
            else do
              m <- readIORef lastVpRef
              let li = fromIntegral lid :: Int
                  prev = IM.lookup li m
                  (prevVp, prevCount) = case prev of
                                          Just (v, c) -> (Just v, c)
                                          Nothing     -> (Nothing, 0)
                  firstSight = prev == Nothing
                  changed = prevVp /= Nothing && prevVp /= Just vp
                  cnt = prevCount + 1
                  -- full dump on first-sight or a genuine vp change; a compact
                  -- line on a REPEAT cache-MISS (the deferral/stranding signal)
                  -- and a sparse heartbeat that proves re-dispatch is happening.
                  wantFull = firstSight || changed
                  wantRepeatMiss = not wantFull && not isHit
                  wantHeartbeat = not wantFull && isHit && (cnt `mod` 120 == 0)
                  wantLog = wantFull || wantRepeatMiss || wantHeartbeat
              writeIORef lastVpRef (IM.insert li (vp, cnt) m)
              if not wantLog
                then pure ()
                else do
                  modifyIORef' lineCountRef (+ 1)
                  let kind | firstSight    = "FIRST"
                           | changed       = "VP-CHANGE"
                           | wantRepeatMiss = "REPEAT-MISS"
                           | otherwise     = "HEARTBEAT"
                  putStrLn $ "[LAMPPROBE] " ++ kind ++ " lid=" ++ show lid
                    ++ " wc=(" ++ show wx ++ "," ++ show wy ++ "," ++ show wz ++ ")"
                    ++ " hit=" ++ show isHit
                    ++ " calls=" ++ show cnt
                  if not wantFull
                    then hFlush stdout
                    else do
                      let (pts, pathOpen) = generateCirclePath dp 3
                          nSteps = length pts
                      putStrLn $ "    nSteps=" ++ show nSteps
                        ++ " pathOpen=" ++ show pathOpen ++ " vp=" ++ show vp
                      putStrLn $ "    deq pathCurve=" ++ show (dpPathCurve dp)
                        ++ " begin=" ++ show (dpPathBegin dp)
                        ++ " end=" ++ show (dpPathEnd dp)
                        ++ " revs=" ++ show (dpPathRevolutions dp)
                        ++ " twist=" ++ show (dpPathTwist dp)
                        ++ " twistBegin=" ++ show (dpPathTwistBegin dp)
                        ++ " hollow=" ++ show (dpProfileHollow dp)
                        ++ " profBegin=" ++ show (dpProfileBegin dp)
                        ++ " profEnd=" ++ show (dpProfileEnd dp)
                        ++ " skew=" ++ show (dpPathSkew dp)
                        ++ " taperX=" ++ show (dpPathTaperX dp)
                        ++ " taperY=" ++ show (dpPathTaperY dp)
                        ++ " radiusOffset=" ++ show (dpPathRadiusOffset dp)
                      mapM_ (\(i, pp) ->
                               putStrLn $ "    step" ++ show (i :: Int)
                                 ++ " t=" ++ show (ppTexT pp)
                                 ++ " q=" ++ show (ppQuat pp)
                                 ++ " lZ=" ++ show (pathLocalZ pp))
                            (zip [0 ..] pts)
                      hFlush stdout
