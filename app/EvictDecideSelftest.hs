{-# LANGUAGE BangPatterns #-}
-- | evictdecide-selftest (item 141, WAVE 12-18).
--
-- Step 0 (extraction identity): 'ED.pressureOf', 'ED.gatesOf' and 'ED.tier1BatchN' must
-- equal VERBATIM copies of the expressions runMeshEvictionPolicy held inline before the
-- extraction (master e3a2894, src/Viewer/Frame/MeshEviction.hs :5363-5462, :5506-5521,
-- :6619-6628). Doubles and Floats are compared bit for bit.
--
-- Zero compared cases = no pass: every property counts its cases and the run fails if a
-- property saw fewer than 10,000, or if any coverage class (pressure frame, act frame,
-- each gate, severe, contiguity, headroom hold, headroom yield) was never hit.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.IORef
import Data.Word (Word32, Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import System.Exit (exitFailure)
import Test.QuickCheck

import qualified Viewer.Frame.EvictDecide as ED

-- ===================================================================================
-- The old expressions, verbatim (only the record reads changed to PressIn fields)
-- ===================================================================================

data OldP = OldP
  { oVRatio, oIRatio, oAtlas, oVram, oComb :: Double
  , oContig, oSevere :: Bool
  , oPBias, oPred, oLod :: Float
  , oT1Age, oT2Age :: Word64 }

oldPressure :: ED.PressIn -> OldP
oldPressure p =
  let forceMaxLodBias = ED.piForceMaxLod p
      fpSizeN = ED.piFrustumN p
      evictMinAge = 60 :: Word64
      vCap = ED.piVCap p
      iCap = ED.piICap p
      vRatio = if vCap > 0
               then fromIntegral (ED.piVUsed p) / fromIntegral vCap :: Double
               else 0.0
      iRatio = if iCap > 0
               then fromIntegral (ED.piIUsed p) / fromIntegral iCap :: Double
               else 0.0
      buildingMeshBytes = 1024 * 1024 :: Word32  -- a contiguous building-mesh slot
      vLargestFree = ED.piVLargest p
      iLargestFree = ED.piILargest p
      smallZoneStarved = ED.piVSmall p /= 0
                      || ED.piISmall p /= 0
      contiguityStarved = vLargestFree < buildingMeshBytes
                       || iLargestFree < buildingMeshBytes
                       || smallZoneStarved
      atlasPressure = max vRatio iRatio
      vramUseMB = fromIntegral (ED.piVramUseMB p) :: Double
      vramBudMB = fromIntegral (ED.piVramBudMB p) :: Double
      vramRatio = if vramBudMB > 0 then vramUseMB / vramBudMB else 0.0
      combinedPressure = max atlasPressure vramRatio
      pressureBias = (if combinedPressure < 0.75 then 0.0
                 else if combinedPressure < 0.85 then 0.25
                 else if combinedPressure < 0.95 then 0.75
                 else 1.0) :: Float
      lodFitTarget = 2000.0 :: Float
      frustumCount = fromIntegral fpSizeN :: Float
      predictiveBias = max 0.0 (min 1.0 ((frustumCount - lodFitTarget) / lodFitTarget))
      lodBias = if forceMaxLodBias then 1.0 else max pressureBias predictiveBias
      severeWater = 0.95 :: Double
      tier1MinAge = 120 :: Word64
      tier1MinAgeEff = if severePressure then 1 else tier1MinAge
      tier2MinAgeEff = if severePressure then 1 else evictMinAge
      severePressure = vRatio > severeWater || iRatio > severeWater
  in OldP vRatio iRatio atlasPressure vramRatio combinedPressure contiguityStarved severePressure
          pressureBias predictiveBias lodBias tier1MinAgeEff tier2MinAgeEff

data OldG = OldG { gCool, gPaused, gRaw, gHold, gYield, gT1, gT2, gTB, gWill :: Bool }

oldGates :: ED.GateIn -> OldP -> OldG
oldGates g o =
  let frameCount = ED.giFrame g
      lastEvict = ED.giLastEvict g
      curAtlasFull = ED.giCurAtlasFull g
      prevAtlasFull = ED.giPrevAtlasFull g
      evictVramHeadroomEnabled = ED.giHeadroomOn g
      evictVramHeadroomFrac = ED.giHeadroomFrac g
      evictHeadroomPauseYieldOn = ED.giPauseYieldOn g
      meshPumpStopWater = ED.giPumpStopWater g
      atlasPressure = oAtlas o; vramRatio = oVram o; vRatio = oVRatio o; iRatio = oIRatio o
      contiguityStarved = oContig o
      highWater = 0.85 :: Double
      frameW = fromIntegral frameCount :: Word64
      frameDelta = if frameW > lastEvict then frameW - lastEvict else 0
      cooldownOK = frameDelta >= 30
      pumpPaused = atlasPressure >= meshPumpStopWater
      headroomRaw = evictVramHeadroomEnabled
                 && vramRatio > 0.0
                 && vramRatio < evictVramHeadroomFrac
      evictVramHeadroom = headroomRaw && not (evictHeadroomPauseYieldOn && pumpPaused)
      yieldActive = headroomRaw && not evictVramHeadroom
      tier1Due = cooldownOK
              && (contiguityStarved
                  || (not evictVramHeadroom && (vRatio > highWater || iRatio > highWater)))
      tier2Due = curAtlasFull > prevAtlasFull
      tierBDue = (frameCount `mod` 60 == 26) && not evictVramHeadroom
      willEvict = tier1Due || tier2Due || tierBDue
  in OldG cooldownOK pumpPaused headroomRaw evictVramHeadroom yieldActive tier1Due tier2Due tierBDue willEvict

oldBatch :: ED.PressIn -> Int -> (Int, Word64)
oldBatch p cacheSz =
  let vCap = ED.piVCap p
      iCap = ED.piICap p
      targetWater = 0.75 :: Double
      totalUsed = fromIntegral (ED.piVUsed p) + fromIntegral (ED.piIUsed p) :: Word64
      totalCap  = fromIntegral vCap + fromIntegral iCap :: Word64
      targetBytes = floor (fromIntegral totalCap * targetWater :: Double) :: Word64
      bytesToFree = if totalUsed > targetBytes then totalUsed - targetBytes else 0
      avgBytesPerMesh = if cacheSz > 0
                        then totalUsed `div` fromIntegral cacheSz
                        else (256 * 1024 :: Word64)
      n0 = if avgBytesPerMesh > 0
           then fromIntegral (bytesToFree `div` avgBytesPerMesh) :: Int
           else 64
      n  = max 64 (min 1024 n0)
  in (n, bytesToFree)

-- ===================================================================================
-- Generators: biased onto the thresholds (0.75 / 0.85 / 0.92 / 0.93 / 0.95, 1 MiB free,
-- frame mod 60 == 26, cooldown 30, frustum 2000..4000)
-- ===================================================================================

ratioNear :: Gen Double
ratioNear = frequency
  [ (4, elements [0.0, 0.5, 0.7499, 0.75, 0.7501, 0.8, 0.8499, 0.85, 0.8501, 0.92, 0.9201
                 , 0.93, 0.9301, 0.9499, 0.95, 0.9501, 0.99, 1.0])
  , (3, choose (0.6, 1.0))
  , (1, choose (0.0, 1.0)) ]

usedOf :: Word32 -> Gen Word32
usedOf cap = do
  r <- ratioNear
  pure (floor (fromIntegral cap * r :: Double))

genCap :: Gen Word32
genCap = frequency [ (1, pure 0), (6, elements [256 * 1048576, 512 * 1048576, 1024 * 1048576, 2048 * 1048576])
                   , (2, choose (1, maxBound)) ]

genPress :: Gen ED.PressIn
genPress = do
  vCap <- genCap; iCap <- genCap
  vUsed <- usedOf vCap; iUsed <- usedOf iCap
  let freeG = frequency [ (2, elements [0, 1048575, 1048576, 1048577]), (3, choose (0, 64 * 1048576)) ]
  vL <- freeG; iL <- freeG
  vS <- frequency [ (8, pure 0), (1, pure 1), (1, choose (2, maxBound)) ]
  iS <- frequency [ (8, pure 0), (1, pure 1) ]
  bud <- frequency [ (1, pure 0), (5, elements [4096, 6144, 8192, 12288]), (1, choose (1, 65535)) ]
  use <- if bud == 0 then choose (0, 9000) else usedOf bud
  fr <- frequency [ (3, choose (0, 6000)), (1, elements [0, 1999, 2000, 2001, 3999, 4000, 4001]) ]
  fm <- frequency [ (9, pure False), (1, pure True) ]
  pure ED.PressIn { ED.piVUsed = vUsed, ED.piVCap = vCap, ED.piIUsed = iUsed, ED.piICap = iCap
                  , ED.piVLargest = vL, ED.piILargest = iL, ED.piVSmall = vS, ED.piISmall = iS
                  , ED.piVramUseMB = use, ED.piVramBudMB = bud, ED.piFrustumN = fr
                  , ED.piForceMaxLod = fm }

genGate :: Gen ED.GateIn
genGate = do
  base <- choose (0, 200000 :: Int)
  frame <- frequency [ (2, pure (base - base `mod` 60 + 26)), (3, pure base) ]
  let fW = fromIntegral frame :: Word64
  le <- frequency [ (4, (\d -> if d > fW then 0 else fW - d) <$> choose (0, 60))
                  , (1, (fW +) <$> choose (0, 5)), (1, arbitrary) ]
  prev <- choose (0, 1000)
  cur <- frequency [ (2, pure prev), (1, (prev +) <$> choose (1, 3)), (1, (\d -> if d > prev then 0 else prev - d) <$> choose (1, 3)) ]
  hOn <- frequency [ (4, pure True), (1, pure False) ]
  hFrac <- frequency [ (4, pure 0.80), (1, choose (0.01, 1.0)) ]
  py <- arbitrary
  pure ED.GateIn { ED.giFrame = frame, ED.giLastEvict = le, ED.giCurAtlasFull = cur
                 , ED.giPrevAtlasFull = prev, ED.giHeadroomOn = hOn, ED.giHeadroomFrac = hFrac
                 , ED.giPauseYieldOn = py, ED.giPumpStopWater = 0.93 }

-- ===================================================================================
-- Properties
-- ===================================================================================

bitsD :: Double -> Word64
bitsD = castDoubleToWord64
bitsF :: Float -> Word32
bitsF = castFloatToWord32

sameP :: ED.Pressure -> OldP -> Bool
sameP n o =
  and [ bitsD (ED.prVRatio n) == bitsD (oVRatio o), bitsD (ED.prIRatio n) == bitsD (oIRatio o)
      , bitsD (ED.prAtlas n) == bitsD (oAtlas o), bitsD (ED.prVramRatio n) == bitsD (oVram o)
      , bitsD (ED.prCombined n) == bitsD (oComb o)
      , ED.prContigStarved n == oContig o, ED.prSevere n == oSevere o
      , bitsF (ED.prPressureBias n) == bitsF (oPBias o)
      , bitsF (ED.prPredictiveBias n) == bitsF (oPred o)
      , bitsF (ED.prLodBias n) == bitsF (oLod o)
      , ED.prT1MinAge n == oT1Age o, ED.prT2MinAge n == oT2Age o ]

sameG :: ED.Gates -> OldG -> Bool
sameG n o =
  and [ ED.gCooldownOK n == gCool o, ED.gPumpPaused n == gPaused o, ED.gHeadroomRaw n == gRaw o
      , ED.gHeadroom n == gHold o, ED.gYield n == gYield o, ED.gT1Due n == gT1 o
      , ED.gT2Due n == gT2 o, ED.gTBDue n == gTB o, ED.gWillEvict n == gWill o ]

-- Coverage counters (a class never hit = the property proved nothing about it).
data Cov = Cov { cCases, cSevere, cContig, cT1, cT2, cTB, cHold, cYield, cBias1, cBatch :: !Int }

noCov :: Cov
noCov = Cov 0 0 0 0 0 0 0 0 0 0

prop_step0 :: IORef Cov -> Property
prop_step0 ref =
  forAll genPress $ \p -> forAll genGate $ \g -> forAll (choose (0, 50000)) $ \cacheSz ->
    ioProperty $ do
      let n  = ED.pressureOf p
          o  = oldPressure p
          gn = ED.gatesOf g n
          go = oldGates g o
          bn = ED.tier1BatchN p cacheSz
          bo = oldBatch p cacheSz
          b x = if x then 1 else 0
      modifyIORef' ref $ \c -> c
        { cCases = cCases c + 1, cSevere = cSevere c + b (oSevere o), cContig = cContig c + b (oContig o)
        , cT1 = cT1 c + b (gT1 go), cT2 = cT2 c + b (gT2 go), cTB = cTB c + b (gTB go)
        , cHold = cHold c + b (gHold go), cYield = cYield c + b (gYield go)
        , cBias1 = cBias1 c + b (oLod o == 1.0), cBatch = cBatch c + b (fst bo > 64 && fst bo < 1024) }
      pure $ counterexample (show (p, g, cacheSz)) (sameP n o && sameG gn go && bn == bo)

runProp :: String -> Int -> Property -> IO Bool
runProp name n prop = do
  r <- quickCheckWithResult stdArgs { maxSuccess = n, chatty = False } prop
  let ok = isSuccess r && numTests r >= n
  putStrLn $ (if ok then "PASS " else "FAIL ") ++ name ++ " cases=" ++ show (numTests r)
  unless (isSuccess r) $ putStrLn (output r)
  pure ok

main :: IO ()
main = do
  ref <- newIORef noCov
  ok0 <- runProp "step0 pressureOf/gatesOf/tier1BatchN == old let-chain" 10000 (prop_step0 ref)
  c <- readIORef ref
  let classes = [ ("cases", cCases c), ("severe", cSevere c), ("contiguityStarved", cContig c)
                , ("tier1Due", cT1 c), ("tier2Due", cT2 c), ("tierBDue", cTB c)
                , ("headroomHold", cHold c), ("headroomYield", cYield c), ("lodBias=1", cBias1 c)
                , ("batch 64<n<1024", cBatch c) ]
  forM_ classes $ \(k, v) -> putStrLn ("  cover " ++ k ++ "=" ++ show v)
  let covOk = all ((> 0) . snd) classes && cCases c >= 10000
  unless covOk $ putStrLn "FAIL coverage: a class was never hit (zero compared cases = no pass)"
  when (not ok0 || not covOk) exitFailure
  putStrLn "ALL PASS"
