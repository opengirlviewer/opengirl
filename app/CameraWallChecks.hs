{-# LANGUAGE OverloadedStrings #-}
-- COLLISION CAMERA behaviour checks (2026-09-13 rework).
--
-- Windows, repo root, with runtime DLLs on PATH (one command):
-- cabal exec -- ghc -threaded -rtsopts -with-rtsopts=-xn
--   -package=opengirlH
--   -Lengine/build_baseline/Release -lsl-engine-dll -lopenjp2
--   -luser32 -lkernel32 -lcomdlg32 -lgdi32 app/CameraWallChecks.hs cbits/imgui_stubs.c
-- Then run app/CameraWallChecks.exe (or supply -o / -outputdir for a scratch dir).
--
-- These are PURE checks of the solver: 'resolveBoom' and 'wheelBreakStep' take
-- the probe answer as POD, so the whole behaviour model is exercisable with no
-- live scene.  They encode the owner's 2026-09-13 spec point by point; if one of
-- them fails, the camera no longer behaves the way he asked for.
module Main where

import Control.Monad (unless)
import Data.Aeson (encode, eitherDecode)
import Data.List (foldl')
import System.Exit (exitFailure)
import Viewer.CameraWall
import Viewer.Config
import Viewer.UITypes

dt :: Float
dt = 1/60

k :: CameraWallKnobs
k = defaultCameraWallKnobs

-- | One frame with a fixed probe answer.
step :: Float -> Float -> Bool -> CamWallState -> CamWallState
step len allowed inside = resolveBoom k dt len (CamProbe allowed (0,0,0) (0,0,0) 0 (allowed < len) inside)

runN :: Int -> Float -> Float -> Bool -> CamWallState -> CamWallState
runN n len allowed inside s0 = foldl' (\s _ -> step len allowed inside s) s0 [1..n]

start :: Float -> CamWallState
start b = initialCamWallState { cwsBoom = b }

checks :: [(String, Bool)]
checks =
  [ -- The feature ships ON (ship-default-on rule).
    ("default on", cwEnabled k)
    -- A wall that appears suddenly is cleared in ONE frame, never seen through.
  , ("snap in", abs (cwsBoom (step 3 1.2 False (start 3)) - 1.2) < 1e-4)
  , ("snap in pins", cwsPinned (step 3 1.2 False (start 3)))
    -- A small correction eases instead of snapping.
  , ("small correction eases"
    , let b = cwsBoom (step 3 2.7 False (start 3)) in b > 2.7 && b < 3)
    -- Outward motion is gated: nothing moves within the first releaseHold.
  , ("no instant release"
    , abs (cwsBoom (runN 4 3 3 False (step 3 1.2 False (start 3))) - 1.2) < 1e-4)
    -- ...and then it eases back out and converges on the requested boom.
  , ("releases after hold"
    , cwsBoom (runN 12 3 3 False (step 3 1.2 False (start 3))) > 1.5)
  , ("ease out converges"
    , cwsBoom (runN 240 3 3 False (step 3 1.2 False (start 3))) > 2.99)
    -- HYSTERESIS: a probe alternating between two answers must not oscillate.
  , ("flicker does not breathe"
    , let go s i = step 3 (if odd (i::Int) then 1.2 else 3) False s
          ss = scanl go (start 3) [1..60]
          bs = map cwsBoom (drop 6 ss)
      in maximum bs - minimum bs < 1e-4)
    -- NO first-person flip, even wedged inside a solid.
  , ("inside solid keeps min distance"
    , abs (cwsBoom (step 3 0 True (start 3)) - cwMinDistance k) < 1e-4)
  , ("min distance never exceeds the requested boom"
    , cwsBoom (step 0.4 0 True (start 0.4)) <= 0.4 + 1e-4)
    -- BREAK-THROUGH: small scrolls while pinned do nothing...
  , ("two notches do not break"
    , not (cwsBroken (foldl' (\s _ -> wheelBreakStep k dt (-120) (s { cwsPinned = True }))
                             (start 3) [1::Int ..2])))
    -- ...N of them do...
  , ("N notches break"
    , cwsBroken (foldl' (\s _ -> wheelBreakStep k dt (-120) (s { cwsPinned = True }))
                        (start 3) [1..cwBreakNotches k]))
    -- ...but only while pinned (ordinary zoom in the clear must not prime it).
  , ("clear zoom does not break"
    , not (cwsBroken (foldl' (\s _ -> wheelBreakStep k dt (-120) (s { cwsPinned = False }))
                             (start 3) [1..cwBreakNotches k * 3])))
    -- ...and a lapsed window resets the count.
  , ("stale notches lapse"
    , not (cwsBroken (foldl' (\s _ -> wheelBreakStep k (breakWindow + 0.1) (-120)
                                        (s { cwsPinned = True }))
                             (start 3) [1..cwBreakNotches k])))
    -- Scrolling IN cancels the break-through immediately.
  , ("scroll in re-engages"
    , not (cwsBroken (wheelBreakStep k dt 120 ((start 3) { cwsBroken = True }))))
    -- While broken the boom heads for the requested distance, smoothly not in
    -- one pop, and the constraint stays off while the boom still crosses.
  , ("break-through eases outward"
    , let s = step 6 1.2 False ((start 1.2) { cwsBroken = True })
      in cwsBroken s && cwsBoom s > 1.2 && cwsBoom s < 3)
  , ("break-through reaches the requested boom"
    , cwsBoom (runN 240 6 1.2 False ((start 1.2) { cwsBroken = True })) > 5.9)
    -- ...and re-engages once the requested boom is clear again.
  , ("break-through releases when clear"
    , not (cwsBroken (runN 12 6 6 False ((start 6) { cwsBroken = True }))))
    -- Lag is a convex combination: no overshoot, ever.
  , ("lag never overshoots"
    , and [ let v = lagStep tau d 1 5 in v >= 1 && v <= 5
          | tau <- [0,0.01,0.05,0.35,1.5], d <- [0,1/240,1/60,0.1] ])
  , ("zero tau is exact", lagStep 0 dt 1 5 == 5)
    -- Clamps and persistence round-trip.
  , ("knobs clamp", clampKnobs (k { cwProbeRadius = 99, cwBreakNotches = 999 })
                      == k { cwProbeRadius = 1.0, cwBreakNotches = 20 })
  , ("nan clamps to default"
    , cwProbeRadius (clampKnobs (k { cwProbeRadius = 0/0 })) == cwProbeRadius k)
  , ("empty json is the default"
    , case eitherDecode "{}" of
        Right cfg -> knobsFromConfig (vcCamera cfg) == k
        Left _ -> False)
  , ("config round-trips"
    , let k' = k { cwProbeRadius = 0.4, cwBreakNotches = 11, cwAdvanced = True }
      in case eitherDecode (encode (defaultConfig { vcCamera = configFromKnobs k' })) of
           Right cfg -> knobsFromConfig (vcCamera cfg) == k'
           Left _ -> False)
    -- Panel shape: the simple view is five controls + the Advanced toggle +
    -- reset; Advanced adds three more.
  , ("panel is small", length [() | Checkbox _ _ _ <- collisionCameraPanelBody k]
                       + length [() | SliderFloat{} <- collisionCameraPanelBody k] == 6)
  , ("advanced adds three"
    , let adv = k { cwAdvanced = True }
      in length [() | SliderFloat{} <- collisionCameraPanelBody adv]
         - length [() | SliderFloat{} <- collisionCameraPanelBody k] == 3)
  , ("events fold", cwProbeRadius (handleCameraWallEvent (SliderChanged widRadius 0.33) k) == 0.33)
  , ("reset keeps the disclosure"
    , let tuned = k { cwProbeRadius = 0.9, cwAdvanced = True }
      in handleCameraWallEvent (ButtonClicked widReset) tuned == k { cwAdvanced = True })
  ]

main :: IO ()
main = do
  let bad = [name | (name, ok) <- checks, not ok]
  unless (null bad) $ do
    mapM_ (putStrLn . ("COLLISION-CAMERA FAIL: " ++)) bad
    exitFailure
  putStrLn $ "COLLISION-CAMERA: " ++ show (length checks) ++ " checks PASS"
