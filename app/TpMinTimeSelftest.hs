-- | TPMIN (lane-ALPHA, 2026-11-08): the teleport screen's pure policy (Viewer.TeleportSplashPolicy).
--   1. nothing closes the screen before the 5 s floor; skip closes from the floor on;
--   2. with objects it always closes by the 20 s cap, with none by the 30 s TOTAL ceiling (NEGCTL too);
--   3. the NEGCTL masks the ready trigger only; ready is latched, so a ready TP closes at every later time;
--   4. a cached arrival (objects steady 1.5 s, nothing outstanding) is ready without the engine's static term,
--      and objects still streaming in never are;
--   5. the fill stays in 0.55..0.97 and follows the resolved meshes; the stage rescale is monotone, 0.90 -> 0.55;
--   6. COVER covers the screen centred, FIT lies inside it over a covering back copy; 6 % is the switch;
--   7. the picker shows every picture once per round and never the same one twice in a row;
--   8. the overlay keeps to the bottom edge and the lower-right corner.
--   NEG: a property claiming the screen closes inside the floor must FAIL (proves the harness can fail).
module Main (main) where

import qualified OpenGirl.Env
import Data.List (sort)
import Data.Word (Word32)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Viewer.TeleportSplashPolicy

genTime :: Gen Float
genTime = choose (0, 60)

-- | Word32 in [lo, hi], drawn as Int (no Random Word32 instance assumed).
genW :: Int -> Int -> Gen Word32
genW lo hi = fromIntegral <$> choose (lo, hi)

prop_floorHolds :: Bool -> Word32 -> Bool -> Bool -> Property
prop_floorHolds negctl objs ready skip = forAll (choose (0, 4.999)) $ \t ->
  tpScreenDecision negctl objs ready skip t == TpHold

prop_skipAfterFloor :: Bool -> Word32 -> Bool -> Property
prop_skipAfterFloor negctl objs ready = forAll (choose (tpFloorS, 60)) $ \t ->
  tpScreenDecision negctl objs ready True t == TpClose WhySkip

prop_capWithObjects :: Bool -> Bool -> Property
prop_capWithObjects negctl ready = forAll (genW 1 1000000) $ \objs -> forAll (choose (tpCapS, 60)) $ \t ->
  tpScreenDecision negctl objs ready False t /= TpHold

prop_ceilingAlways :: Bool -> Word32 -> Bool -> Bool -> Property
prop_ceilingAlways negctl objs ready skip = forAll (choose (tpObjCeilS, 600)) $ \t ->
  tpScreenDecision negctl objs ready skip t /= TpHold

prop_zeroObjectsNoEarlyClose :: Bool -> Bool -> Property
prop_zeroObjectsNoEarlyClose negctl ready = forAll (choose (0, 29.999)) $ \t ->
  tpScreenDecision negctl 0 ready False t == TpHold

prop_negctlNeverReady :: Word32 -> Bool -> Bool -> Property
prop_negctlNeverReady objs ready skip = forAll genTime $ \t ->
  tpScreenDecision True objs ready skip t /= TpClose WhyReady

prop_readyClosesFromFloor :: Property
prop_readyClosesFromFloor = forAll (genW 1 1000000) $ \objs -> forAll (choose (tpFloorS, 60)) $ \t ->
  tpScreenDecision False objs True False t == TpClose WhyReady

-- | Inputs of one evaluation: time step, objects, engine static term, outstanding.
genSteps :: Gen [(Float, Word32, Bool, Word32)]
genSteps = listOf ((,,,) <$> choose (0, 2) <*> genW 0 50 <*> arbitrary <*> genW 0 5)

runSteps :: [(Float, Word32, Bool, Word32)] -> [TpReadyState]
runSteps = go 0 tpReadyInit
  where
    go _ _ [] = []
    go t st ((dt, o, s, out) : xs) = let t' = t + dt
                                         st' = tpReadyStep t' o s out st
                                     in st' : go t' st' xs

prop_readyLatched :: Property
prop_readyLatched = forAll genSteps $ \xs ->
  let rs = map trsReady (runSteps xs)
  in and (zipWith (\a b -> not a || b) rs (drop 1 rs))

prop_cachedArrivalReady :: Property
prop_cachedArrivalReady = forAll (genW 1 5000) $ \objs -> forAll (choose (0.1, 0.5)) $ \dt ->
  let n = ceiling (tpStableS / dt) + 2 :: Int
      st = foldl (\s k -> tpReadyStep (fromIntegral k * dt) objs False 0 s) tpReadyInit [1 .. n]
  in trsReady st

prop_streamingNotReady :: Property
prop_streamingNotReady = forAll (choose (1, 400)) $ \n -> forAll (choose (0.1, 0.5)) $ \dt ->
  let st = foldl (\s k -> tpReadyStep (fromIntegral k * dt) (fromIntegral k) False 0 s) tpReadyInit [1 .. n :: Int]
  in not (trsReady st)

prop_outstandingNotReady :: Property
prop_outstandingNotReady = forAll (choose (1, 400)) $ \n -> forAll (genW 1 50) $ \out ->
  let st = foldl (\s k -> tpReadyStep (fromIntegral k * 0.5) 10 False out s) tpReadyInit [1 .. n :: Int]
  in not (trsReady st)

prop_fillBounds :: Word32 -> Word32 -> Property
prop_fillBounds fetched resolved = forAll genTime $ \t ->
  let f = tpFill t fetched resolved in f >= tpFillFirstObjects && f <= tpFillMax

prop_fillFollowsResolved :: Property
prop_fillFollowsResolved = forAll (choose (1, 10000)) $ \fetched -> forAll (choose (0, fetched)) $ \a ->
  forAll (choose (a, fetched)) $ \b -> forAll genTime $ \t ->
  tpFill t (w32 fetched) (w32 a) <= tpFill t (w32 fetched) (w32 b)
  where w32 = fromIntegral :: Int -> Word32

prop_fillTimeEase :: Property
prop_fillTimeEase = forAll genTime $ \a -> forAll genTime $ \b ->
  let (lo, hi) = (min a b, max a b) in tpFill lo 0 0 <= tpFill hi 0 0

prop_rescale :: Property
prop_rescale = forAll (choose (-0.5, 1.5)) $ \a -> forAll (choose (-0.5, 1.5)) $ \b ->
  let (lo, hi) = (min a b, max a b)
  in tpStageRescale lo <= tpStageRescale hi
     && (hi >= 1 || tpStageRescale hi <= tpFillFirstObjects)
     && abs (tpStageRescale 0.90 - tpFillFirstObjects) < 1e-6 && tpStageRescale 1 == 1

genDim :: Gen Int
genDim = choose (16, 4096)

prop_fitShape :: Property
prop_fitShape = forAll genDim $ \sw -> forAll genDim $ \sh -> forAll genDim $ \iw -> forAll genDim $ \ih ->
  let TpFit cover (x, y, w, h) (bx, by, bw, bh) = tpPictureFit sw sh iw ih
      covers (cx, cy, cw, ch) = cx <= 0 && cy <= 0 && cx + cw >= sw && cy + ch >= sh
                                && abs (cx + (cx + cw - sw)) <= 1 && abs (cy + (cy + ch - sh)) <= 1
      inside = x >= 0 && y >= 0 && x + w <= sw && y + h <= sh && w >= 1 && h >= 1
  in covers (bx, by, bw, bh) && (if cover then covers (x, y, w, h) else inside)

prop_fitSwitch :: Bool
prop_fitSwitch = fitCover (tpPictureFit 1920 1080 1344 768)        -- 16:9: ~1.6 % crop -> COVER
              && fitCover (tpPictureFit 2560 1440 1344 768)
              && not (fitCover (tpPictureFit 1024 768 1344 768))   -- 4:3: ~24 % crop -> FIT
              && not (fitCover (tpPictureFit 1080 1920 1344 768))  -- portrait

prop_pickerRound :: Property
prop_pickerRound = forAll (choose (1, 60)) $ \n -> forAll (vectorOf n arbitrary) $ \rs ->
  sort (take n (picks n rs)) == [0 .. n - 1]

prop_pickerNoRepeat :: Property
prop_pickerNoRepeat = forAll (choose (2, 60)) $ \n -> forAll (vectorOf (3 * n) arbitrary) $ \rs ->
  let ps = picks n rs in and (zipWith (/=) ps (drop 1 ps)) && all (\p -> p >= 0 && p < n) ps

picks :: Int -> [Int] -> [Int]
picks n = go Nothing []
  where
    go _ _ [] = []
    go lastP bag (r : rs) = let (p, bag') = tpPickNext n lastP bag r in p : go (Just p) bag' rs

prop_overlayCorner :: Property
prop_overlayCorner = forAll (choose (320, 7680)) $ \w -> forAll (choose (360, 4320)) $ \h -> forAll (choose (-1, 2)) $ \f ->
  let o = tpOverlayLayout w h f
      (lx, ly, lw, lh) = ovLine o
  in lx == 0 && lw == w && ly + lh == h && lh >= 2
     && ovFillW o >= 0 && ovFillW o <= w
     && ovRight o > w `div` 2 && ovRight o < w
     && fromIntegral (ovNameY o) >= (0.7 :: Double) * fromIntegral h
     && ovNameY o < ovSubY o && ovSubY o < ovHintY o && ovHintY o + ovSubPx o <= ly

prop_line1080 :: Bool
prop_line1080 = let (_, _, _, lh) = ovLine (tpOverlayLayout 1920 1080 0.5) in lh == 5

prop_witness :: Bool
prop_witness = tpWitness WhyReady 7.5 3 0.6 == "[TP-MIN] why=ready total=7.50 objs=3 fill=0.60"
            && tpWitness WhyObjCeil 30 0 1 == "[TP-MIN] why=objceil total=30.00 objs=0 fill=1.00"

-- NEG control: claims a ready, skipped TP with objects closes inside the floor. Must FAIL.
prop_negInsideFloor :: Property
prop_negInsideFloor = forAll (choose (0, 4.999)) $ \t -> tpScreenDecision False 1 True True t /= TpHold

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  rs <- sequence
    [ quickCheckResult prop_floorHolds
    , quickCheckResult prop_skipAfterFloor
    , quickCheckResult prop_capWithObjects
    , quickCheckResult prop_ceilingAlways
    , quickCheckResult prop_zeroObjectsNoEarlyClose
    , quickCheckResult prop_negctlNeverReady
    , quickCheckResult prop_readyClosesFromFloor
    , quickCheckResult prop_readyLatched
    , quickCheckResult prop_cachedArrivalReady
    , quickCheckResult prop_streamingNotReady
    , quickCheckResult prop_outstandingNotReady
    , quickCheckResult prop_fillBounds
    , quickCheckResult prop_fillFollowsResolved
    , quickCheckResult prop_fillTimeEase
    , quickCheckResult prop_rescale
    , quickCheckResult prop_fitShape
    , quickCheckResult prop_fitSwitch
    , quickCheckResult prop_pickerRound
    , quickCheckResult prop_pickerNoRepeat
    , quickCheckResult prop_overlayCorner
    , quickCheckResult prop_line1080
    , quickCheckResult prop_witness
    ]
  neg <- quickCheckResult (expectFailure prop_negInsideFloor)
  putStrLn (if isSuccess neg then "tp-mintime-selftest: NEG FIRED" else "tp-mintime-selftest: NEG DID NOT FIRE")
  if all isSuccess rs && isSuccess neg then putStrLn "tp-mintime-selftest: PASS" >> exitSuccess
                                       else putStrLn "tp-mintime-selftest: FAIL" >> exitFailure
