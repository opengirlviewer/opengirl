{-# LANGUAGE BangPatterns #-}
-- | Item 141 (WAVE 12-18): the DECISION half of the mesh-eviction policy, as pure
-- functions over plain data. No FFI, no IORef, no engine call.
--
-- PIN class: the whole module is @FREE@ (POD in, POD out, any lane). The ACT half
-- (releases, deferred-destroy arming, the engine pick calls, the log lines) stays in
-- "Viewer.Frame.MeshEviction" and keeps its classes: act = PIN_RENDER, deferred-destroy
-- arming = PIN_SEQ.
--
-- 'pressureOf', 'gatesOf' and 'tier1BatchN' are the pure let-chains that
-- 'runMeshEvictionPolicy' used to hold inline (behaviour-identical). The pass now calls
-- these. @evictdecide-selftest@ checks them against verbatim copies of the old expressions.
--
-- Not landed (lane-HPSCENE review F77C1131, Envy 2026-12-18): the whole-pass kernel
-- 'decide' and its C++ port stay on branch duet/mesh-evict-cpp-2026-12-18. Nothing tied
-- that model to the live act code, so it could drift silently.
module Viewer.Frame.EvictDecide
  ( -- * Step 0: the scalar decision
    PressIn(..), Pressure(..), pressureOf
  , GateIn(..), Gates(..), gatesOf
  , tier1BatchN
    -- * Constants (verbatim from runMeshEvictionPolicy)
  , highWater, targetWater, severeWater, tier1MinAge, evictMinAge
  , lodFitTarget, buildingMeshBytes
  ) where

import Data.Word (Word32, Word64)

-- ===================================================================================
-- Step 0: pressure, gates, Tier-1 batch size
-- ===================================================================================

highWater, targetWater, severeWater :: Double
highWater   = 0.85
targetWater = 0.75
severeWater = 0.95

tier1MinAge, evictMinAge :: Word64
tier1MinAge = 120
evictMinAge = 60

lodFitTarget :: Float
lodFitTarget = 2000.0

buildingMeshBytes :: Word32
buildingMeshBytes = 1024 * 1024

-- | The engine snapshot the pressure chain reads: AtlasUsageStats + the two device-VRAM
-- fields of FrameStats + the frustum-protect size + the force-max-LOD debug switch.
data PressIn = PressIn
  { piVUsed, piVCap, piIUsed, piICap   :: !Word32
  , piVLargest, piILargest             :: !Word32
  , piVSmall, piISmall                 :: !Word32
  , piVramUseMB, piVramBudMB           :: !Word32
  , piFrustumN                         :: !Int
  , piForceMaxLod                      :: !Bool
  } deriving (Eq, Show)

data Pressure = Pressure
  { prVRatio, prIRatio, prAtlas, prVramRatio, prCombined :: !Double
  , prSmallStarved, prContigStarved, prSevere            :: !Bool
  , prPressureBias, prPredictiveBias, prLodBias           :: !Float
  , prT1MinAge, prT2MinAge                                :: !Word64
  } deriving (Eq, Show)

{-# INLINE pressureOf #-}
pressureOf :: PressIn -> Pressure
pressureOf p =
  let vCap = piVCap p
      iCap = piICap p
      vRatio = if vCap > 0 then fromIntegral (piVUsed p) / fromIntegral vCap :: Double else 0.0
      iRatio = if iCap > 0 then fromIntegral (piIUsed p) / fromIntegral iCap :: Double else 0.0
      smallZoneStarved = piVSmall p /= 0 || piISmall p /= 0
      contiguityStarved = piVLargest p < buildingMeshBytes
                       || piILargest p < buildingMeshBytes
                       || smallZoneStarved
      atlasPressure = max vRatio iRatio
      vramUseMB = fromIntegral (piVramUseMB p) :: Double
      vramBudMB = fromIntegral (piVramBudMB p) :: Double
      vramRatio = if vramBudMB > 0 then vramUseMB / vramBudMB else 0.0
      combinedPressure = max atlasPressure vramRatio
      pressureBias = (if combinedPressure < 0.75 then 0.0
                 else if combinedPressure < 0.85 then 0.25
                 else if combinedPressure < 0.95 then 0.75
                 else 1.0) :: Float
      frustumCount = fromIntegral (piFrustumN p) :: Float
      predictiveBias = max 0.0 (min 1.0 ((frustumCount - lodFitTarget) / lodFitTarget))
      lodBias = if piForceMaxLod p then 1.0 else max pressureBias predictiveBias
      severePressure = vRatio > severeWater || iRatio > severeWater
  in Pressure
       { prVRatio = vRatio, prIRatio = iRatio, prAtlas = atlasPressure
       , prVramRatio = vramRatio, prCombined = combinedPressure
       , prSmallStarved = smallZoneStarved, prContigStarved = contiguityStarved
       , prSevere = severePressure
       , prPressureBias = pressureBias, prPredictiveBias = predictiveBias, prLodBias = lodBias
       , prT1MinAge = if severePressure then 1 else tier1MinAge
       , prT2MinAge = if severePressure then 1 else evictMinAge }

-- | The fire-gate inputs: frame clock, last-evict stamp, the atlas-full counter pair and
-- the four headroom knobs (all env CAFs in MeshEviction, passed in as plain values).
data GateIn = GateIn
  { giFrame          :: !Int
  , giLastEvict      :: !Word64
  , giCurAtlasFull   :: !Word64
  , giPrevAtlasFull  :: !Word64
  , giHeadroomOn     :: !Bool
  , giHeadroomFrac   :: !Double
  , giPauseYieldOn   :: !Bool
  , giPumpStopWater  :: !Double
  } deriving (Eq, Show)

data Gates = Gates
  { gCooldownOK, gPumpPaused, gHeadroomRaw, gHeadroom, gYield :: !Bool
  , gT1Due, gT2Due, gTBDue, gWillEvict                        :: !Bool
  } deriving (Eq, Show)

{-# INLINE gatesOf #-}
gatesOf :: GateIn -> Pressure -> Gates
gatesOf g pr =
  let frameW = fromIntegral (giFrame g) :: Word64
      lastEvict = giLastEvict g
      frameDelta = if frameW > lastEvict then frameW - lastEvict else 0
      cooldownOK = frameDelta >= 30
      vRatio = prVRatio pr
      iRatio = prIRatio pr
      vramRatio = prVramRatio pr
      pumpPaused = prAtlas pr >= giPumpStopWater g
      headroomRaw = giHeadroomOn g
                 && vramRatio > 0.0
                 && vramRatio < giHeadroomFrac g
      evictVramHeadroom = headroomRaw && not (giPauseYieldOn g && pumpPaused)
      yieldActive = headroomRaw && not evictVramHeadroom
      tier1Due = cooldownOK
              && (prContigStarved pr
                  || (not evictVramHeadroom && (vRatio > highWater || iRatio > highWater)))
      tier2Due = giCurAtlasFull g > giPrevAtlasFull g
      tierBDue = (giFrame g `mod` 60 == 26) && not evictVramHeadroom
  in Gates
       { gCooldownOK = cooldownOK, gPumpPaused = pumpPaused, gHeadroomRaw = headroomRaw
       , gHeadroom = evictVramHeadroom, gYield = yieldActive
       , gT1Due = tier1Due, gT2Due = tier2Due, gTBDue = tierBDue
       , gWillEvict = tier1Due || tier2Due || tierBDue }

-- | Tier-1 batch size from the atlas bytes and the HOT count. Returns (n, bytesToFree).
{-# INLINE tier1BatchN #-}
tier1BatchN :: PressIn -> Int -> (Int, Word64)
tier1BatchN p cacheSz =
  let totalUsed = fromIntegral (piVUsed p) + fromIntegral (piIUsed p) :: Word64
      totalCap  = fromIntegral (piVCap p) + fromIntegral (piICap p) :: Word64
      targetBytes = floor (fromIntegral totalCap * targetWater :: Double) :: Word64
      bytesToFree = if totalUsed > targetBytes then totalUsed - targetBytes else 0
      avgBytesPerMesh = if cacheSz > 0
                        then totalUsed `div` fromIntegral cacheSz
                        else (256 * 1024 :: Word64)
      n0 = if avgBytesPerMesh > 0
           then fromIntegral (bytesToFree `div` avgBytesPerMesh) :: Int
           else 64
  in (max 64 (min 1024 n0), bytesToFree)
