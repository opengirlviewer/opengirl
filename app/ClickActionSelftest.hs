{-# LANGUAGE PatternSynonyms #-}
-- | clickaction-selftest (lane-VIDEO, 2026-12-13): QuickCheck of Viewer.WorldClick, the pure half of
-- WORLD CLICK (left-click = the object's click action; both clicks can name an invisible prim).
--
--   a. TARGET: an ACTIONABLE invisible box nearer than the drawn pixel is the target; one behind the pixel
--      loses; a non-actionable invisible prim is never a candidate. PEAK fixture = the owner's 12-13 capture
--      census (RESULT_PEAK_TELEPORT_2026-12-13.md): alpha-0 sit box 0.69 x 4.73 x 2.83 m in front of the opaque
--      sign panel, three camera rays from the capture -> the box -> SIT.
--      NEGATIVE CONTROLS: the pixel-only rule (master before this branch) must FAIL the front-box property and
--      the PEAK fixture.
--   a2. PEAK REAL BOARD on SLIM rows (r2): the exact wire rows of his capture with EMPTY row face lists (as
--      objectsRaw carries them) + the scene store's alphas, rays = all 26 clicks of his live log: the 15 inside
--      the box's footprint pick the box; box removed keeps the pixel; NEGCTRL: no store read = his live failure.
--   b. RAY vs ORIENTED BOX: aim-at-centre from outside always enters before the centre; pointing away never
--      hits; a ray starting inside never counts; rigid-motion invariance.
--   c. DISPATCH: public LSL numbering, and LLCommon.Types agrees with it. Action 0 (NONE == TOUCH) = touch
--      only with a touch handler (prim, else root), 1 sit, 2-7 menu, 8 / 9 nothing; prim 0 + root SIT = sit.
--   d. FACE + ST on our own Volume box (defaultVolumeParams): a ray down onto the top lands on TE face 0 at
--      ST = (x + 0.5, y + 0.5) (V-up).
--   e. DEPTH: viewDepthFromNdc inverts Viewer.Camera.ndcDepthOfViewDepth.
--   f. CAMERA F1: a sim carry (> 20 m in one update) frees a set orbit focus; vehicle rides, user motion, no
--      focus and region crossings (NEG-5) keep it.
--   g. HIS ORBIT LOG (12-13 22:35Z, F2 DROPPED): the first clicks the first camera kit's F2 refused to orbit
--      after fired real click actions (touch box, couch sit); the double-click orbit itself reads no click state
--      (the QC gate's camera.dblclick.no-click-action-gate guards WndProc). NEGCTRL: the dropped F2 rule blocks
--      his rows = his live complaint.
module Main (main) where

import qualified OpenGirl.Env
import Data.Bits (testBit)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import LLCommon.Types
  ( pattern CLICK_ACTION_NONE, pattern CLICK_ACTION_TOUCH, pattern CLICK_ACTION_SIT
  , pattern CLICK_ACTION_BUY, pattern CLICK_ACTION_PAY, pattern CLICK_ACTION_OPEN
  , pattern CLICK_ACTION_PLAY, pattern CLICK_ACTION_OPEN_MEDIA, pattern CLICK_ACTION_ZOOM
  , pattern CLICK_ACTION_DISABLED, pattern CLICK_ACTION_IGNORE )
import Viewer.Camera (mat4Perspective, ndcDepthOfViewDepth)
import Viewer.SceneTypes (defaultVolumeParams)
import Viewer.Volume (generateVolume, VolumeMesh(..))
import Viewer.WorldClick

-- ---------------------------------------------------------------------------------------------------------------
-- vectors / quaternions (test-local)

vsub, vadd :: V3f -> V3f -> V3f
vsub (a, b, c) (x, y, z) = (a - x, b - y, c - z)
vadd (a, b, c) (x, y, z) = (a + x, b + y, c + z)

vscale :: Float -> V3f -> V3f
vscale k (a, b, c) = (k * a, k * b, k * c)

vlen :: V3f -> Float
vlen (a, b, c) = sqrt (a * a + b * b + c * c)

vnorm :: V3f -> V3f
vnorm v = let l = vlen v in if l < 1.0e-9 then (1, 0, 0) else vscale (1 / l) v

qmul :: Quatf -> Quatf -> Quatf
qmul (x1, y1, z1, w1) (x2, y2, z2, w2) =
  ( w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2
  , w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2
  , w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2
  , w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2 )

newtype Q = Q Quatf deriving Show
instance Arbitrary Q where
  arbitrary = do
    (x, y, z, w) <- (,,,) <$> c <*> c <*> c <*> c
    let n = sqrt (x * x + y * y + z * z + w * w)
    pure (Q (if n < 1.0e-3 then (0, 0, 0, 1) else (x / n, y / n, z / n, w / n)))
    where c = choose (-1, 1)

newtype P = P V3f deriving Show
instance Arbitrary P where
  arbitrary = P <$> ((,,) <$> c <*> c <*> c) where c = choose (-100, 100)

newtype Dir = Dir V3f deriving Show
instance Arbitrary Dir where
  arbitrary = Dir . vnorm <$> ((,,) <$> c <*> c <*> c) where c = choose (-1, 1)

newtype Sz = Sz V3f deriving Show
instance Arbitrary Sz where
  arbitrary = Sz <$> ((,,) <$> c <*> c <*> c) where c = choose (0.05, 6)

halfDiag :: V3f -> Float
halfDiag s = 0.5 * vlen s

approx :: Float -> Float -> Float -> Bool
approx eps a b = abs (a - b) <= eps * max 1 (abs a)

-- ---------------------------------------------------------------------------------------------------------------
-- a. TARGET

data Obj = Panel | Box deriving (Show, Eq)

-- | The front-box scene: camera ray, an invisible actionable box centred db along the ray, the drawn panel at dp.
frontBoxWins :: (Maybe Float -> Maybe Obj -> [(Float, Obj)] -> Maybe (Bool, Obj))
             -> P -> Dir -> Q -> Sz -> Float -> Property
frontBoxWins chooser (P o) (Dir d) (Q q) (Sz s) extra =
  let db = halfDiag s + 0.1 + abs extra           -- origin outside the box
      dp = db + halfDiag s + 0.05                 -- the panel lies behind the whole box
      box = BoxPose (o `vadd` vscale db d) q s
  in case rayBoxEnter (o, d) box of
       Nothing -> counterexample "aimed-at-centre ray missed the box" False
       Just t  -> counterexample ("t=" ++ show t ++ " dp=" ++ show dp)
                    (chooser (Just dp) (Just Panel) [(t, Box)] == Just (True, Box))

prop_frontBoxWins :: P -> Dir -> Q -> Sz -> Float -> Property
prop_frontBoxWins = frontBoxWins chooseClickTarget

prop_boxBehindLoses :: P -> Dir -> Q -> Sz -> Float -> Property
prop_boxBehindLoses (P o) (Dir d) (Q q) (Sz s) extra =
  let dp = 0.5 + abs extra
      db = dp + halfDiag s + 0.05                 -- the whole box behind the drawn surface
      box = BoxPose (o `vadd` vscale db d) q s
      invs = [ (t, Box) | Just t <- [rayBoxEnter (o, d) box] ]
  in chooseClickTarget (Just dp) (Just Panel) invs === Just (False, Panel)

prop_skyClickTakesTheBox :: P -> Dir -> Q -> Sz -> Property
prop_skyClickTakesTheBox (P o) (Dir d) (Q q) (Sz s) =
  let box = BoxPose (o `vadd` vscale (halfDiag s + 1) d) q s
      invs = [ (t, Box) | Just t <- [rayBoxEnter (o, d) box] ]
  in chooseClickTarget Nothing (Nothing :: Maybe Obj) invs === Just (True, Box)

newtype Alphas = Alphas [Float] deriving Show
instance Arbitrary Alphas where
  arbitrary = Alphas <$> listOf1 (elements [0, 0, 0.005, 0.2, 1])

-- A non-actionable invisible prim is never a candidate; a visible prim never is; IGNORE never is.
prop_candidateRule :: Alphas -> Word8 -> Word32 -> Maybe (Word8, Word32) -> Property
prop_candidateRule (Alphas as) ca0 fl mRoot =
  let ca = ca0 `mod` 11
      cand = invisibleCandidate as ca fl mRoot
  in counterexample (show (as, ca, fl, mRoot, cand)) $
       cand === (all (< 0.01) as && ca /= 9 && clickDispatch ca fl mRoot /= ActNone)

prop_candidateCases :: Property
prop_candidateCases = conjoin
  [ counterexample "alpha-0 SIT box (PEAK) is a candidate" (invisibleCandidate [0, 0, 0, 0, 0, 0] 1 0x10000050 Nothing)
  , counterexample "alpha-0, action 0, no handler = not a candidate"
      (not (invisibleCandidate [0, 0, 0] 0 0x10000050 Nothing))
  , counterexample "alpha-0, action 0, touch handler = candidate" (invisibleCandidate [0, 0] 0 0x80 Nothing)
  , counterexample "alpha-0 IGNORE = never" (not (invisibleCandidate [0] 9 0x80 (Just (1, 0x80))))
  , counterexample "opaque SIT = never (it draws, the pixel names it)" (not (invisibleCandidate [1, 0] 1 0 Nothing))
  , counterexample "no faces = never" (not (invisibleCandidate [] 1 0 Nothing))
  ]

-- PEAK fixture (census of peak_20261213_1040; region coordinates, metres).
peakBox :: BoxPose
peakBox = BoxPose (33.56, 122.61, 3002.88) (0, 0, 0, 1) (0.69, 4.73, 2.83)

peakPanelX :: Float
peakPanelX = 33.45 + 0.005          -- front face of the 0.01 m picture panel (normal +X)

peakRays :: [(V3f, V3f)]
peakRays =
  [ ((39.14, 122.03, 3001.62), vnorm (-1.00, 0.08, 0.00))
  , ((38.91, 123.60, 3002.88), vnorm (-0.96, -0.20, -0.22))
  , ((44.68, 124.78, 3004.20), vnorm (-0.96, -0.20, -0.22)) ]

peakFixture :: (Maybe Float -> Maybe Obj -> [(Float, Obj)] -> Maybe (Bool, Obj)) -> Property
peakFixture chooser = conjoin
  [ let (ox, _, _) = o
        (dx, _, _) = d
        pixT = (ox - peakPanelX) / negate dx        -- the drawn panel along this ray
        invs = [ (t, Box) | invisibleCandidate (replicate 6 0) 1 0x10000050 Nothing
                          , Just t <- [rayBoxEnter (o, d) peakBox] ]
    in counterexample ("ray " ++ show (o, d) ++ " invs=" ++ show invs ++ " pixT=" ++ show pixT) $
         chooser (Just pixT) (Just Panel) invs == Just (True, Box)
         && clickDispatch 1 0x10000050 Nothing == ActSit
  | (o, d) <- peakRays ]

prop_peakFixture :: Property
prop_peakFixture = once (peakFixture chooseClickTarget)

-- ---------------------------------------------------------------------------------------------------------------
-- a2. PEAK REAL BOARD, SLIM ROWS (r2, after the first kit failed Yeuph's live click 12-13 17:01Z).
-- objectsRaw's non-avatar rows are SLIM: their face list is EMPTY (peekSceneObjectSlim), so the first kit's
-- invisible test saw "no faces" on every world prim and never found the box (his log: 26 clicks, all path=pixel).
-- Rows = the exact wire rows of his 10:40 capture (census_r4v_peak1213, BoxName): the sit box, the sign panel, its
-- backing and two trims, every one SLIM (crAlphas = []); the scene store's face alphas come from 'peakStore'.
-- Rays = every [CLICK] of his 12:00 live log: camera = the nearest earlier [ProtectDiag] camPos (1 m rounding),
-- end = the logged hit (exact, on the drawn surface), so the drawn pixel is at the ray's full length.
--   POS  every click inside the box's footprint picks the box (15 of 26), the box's click = SIT.
--   NEG  the box removed: every click keeps the pixel.
--   NEGCTRL  the pre-fix rule (row alphas only, no store read) must FAIL the POS: it IS his live failure.

data Peak = PBox | PPanel | PBacking | PTrimA | PTrimB | PPixel deriving (Show, Eq)

slimRow :: Peak -> Word8 -> Word32 -> BoxPose -> ClickRow Peak
slimRow o ca fl bp = ClickRow { crObj = o, crAlphas = [], crAction = ca, crFlags = fl, crRoot = Nothing, crBox = Just bp }

peakBoxReal :: BoxPose
peakBoxReal = BoxPose (33.5595, 122.6133, 3002.8762) (0, 0, 0, 1) (0.6917, 4.7313, 2.8289)

peakRows :: [ClickRow Peak]
peakRows =
  [ slimRow PBox     1 0x10000050 peakBoxReal
  , slimRow PPanel   0 0x10000810 (BoxPose (33.4528, 122.4637, 3003.6606) (0, 0, 0.00001, 1) (0.0100, 5.1042, 5.3891))
  , slimRow PBacking 0 0x10000C10 (BoxPose (33.3459, 122.4782, 3003.6365) (0.5, 0.5, 0.5, 0.5) (5.1588, 5.4377, 0.2226))
  , slimRow PTrimA   0 0x10000810 (BoxPose (33.4844, 120.3065, 3003.5229) (0, 0, 0.70711, 0.70711) (0.5663, 0.0637, 0.7915))
  , slimRow PTrimB   0 0x10000810 (BoxPose (33.4844, 120.3065, 3002.0164) (0, 0, 0.70711, 0.70711) (0.5663, 0.0637, 0.7915))
  ]

-- | The scene store's face alphas (the full rows): the box is alpha 0 on every face, the rest opaque.
peakStore :: Peak -> Maybe [Float]
peakStore PBox = Just (replicate 6 0)
peakStore _    = Just (replicate 6 1)

-- | Exactly the glue's invisibleHits: phase 1 on the rows, the store read only for an EMPTY row list.
realBoardClick :: (Peak -> Maybe [Float]) -> [ClickRow Peak] -> (V3f, V3f) -> Float -> Maybe (Bool, Peak)
realBoardClick store rows ray pixT =
  let hits = [ (t, r, if null (crAlphas r) then store (crObj r) else Nothing) | (t, r) <- rayCandidates ray rows ]
  in chooseClickTarget (Just pixT) (Just PPixel) (invisibleOf hits)

-- (log line, logged hit, camera) for all 26 [CLICK] lines of opengirl_20261213_120020.log.
peakLogClicks :: [(Int, V3f, V3f)]
peakLogClicks =
  [ (2920, (33.4423, 122.2270, 3000.9822), cA), (3047, (33.4544, 122.1141, 3001.8247), cA)
  , (3288, (33.4553, 120.8065, 3002.1816), cA), (3388, (33.5161, 120.4443, 3002.1973), cA)
  , (4934, (33.4544, 121.2990, 3001.1610), cB), (5168, (33.4619, 121.4865, 3000.3564), cB)
  , (5808, (33.4206, 122.2268, 3003.5913), cB), (6041, (33.4556, 122.0126, 3005.2527), cB)
  , (6129, (33.4564, 121.3731, 3003.8066), cB), (6236, (33.5163, 120.4053, 3003.3728), cB)
  , (6511, (33.3181, 125.9640, 3001.8823), cC), (6631, (33.7043, 125.3516, 3001.4446), cC)
  , (6785, (33.5441, 123.1521, 3002.3354), cC), (7037, (33.5163, 120.3469, 3002.0680), cC)
  , (7228, (33.4311, 121.2710, 3000.3884), cC), (7372, (33.4795, 122.0402, 3000.3599), cC)
  , (7493, (33.4544, 121.3420, 3002.1196), cC), (7723, (33.4554, 120.9222, 3003.2385), cC)
  , (8047, (33.4550, 121.4206, 3001.5290), cD), (8220, (33.4572, 121.2283, 3000.9648), cD)
  , (8420, (33.4549, 121.0708, 3002.2463), cD), (8490, (33.4572, 121.7180, 3003.0813), cD)
  , (8613, (33.4564, 122.3349, 3005.4614), cD), (9392, (33.4560, 120.6257, 3002.8032), cD)
  , (9867, (33.4310, 121.4743, 3000.4760), cE), (11188, (33.4500, 123.4395, 3002.0896), cF) ]
  where cA = (38, 124, 3002); cB = (42, 122, 3002); cC = (42, 121, 3004)
        cD = (42, 121, 3002); cE = (44, 122, 3005); cF = (43, 121, 3003)

-- | The hit lies inside the box's Y/Z extent (1 cm in): a ray from the camera side must cross the box first.
inBoxFootprint :: V3f -> Bool
inBoxFootprint (_, y, z) =
  let BoxPose (_, cy, cz) _ (_, sy, sz) = peakBoxReal
  in abs (y - cy) < sy / 2 - 0.01 && abs (z - cz) < sz / 2 - 0.01

logRay :: V3f -> V3f -> ((V3f, V3f), Float)
logRay hit cam = let v = hit `vsub` cam in ((cam, vnorm v), vlen v)

peakRealBoard :: (Peak -> Maybe [Float]) -> Property
peakRealBoard store = conjoin $
  [ counterexample "15 of his 26 clicks land inside the box's footprint"
      (length [ () | (_, h, _) <- peakLogClicks, inBoxFootprint h ] == 15)
  , counterexample "the box's click = SIT" (clickDispatch 1 0x10000050 Nothing == ActSit) ]
  ++ [ counterexample ("log line " ++ show n ++ " hit " ++ show hit ++ " -> " ++ show got) (got == Just (True, PBox))
     | (n, hit, cam) <- peakLogClicks, inBoxFootprint hit
     , let (ray, pixT) = logRay hit cam
           got = realBoardClick store peakRows ray pixT ]

prop_peakRealBoardSlimRows :: Property
prop_peakRealBoardSlimRows = once (peakRealBoard peakStore)

prop_peakBoxRemovedKeepsPixel :: Property
prop_peakBoxRemovedKeepsPixel = once $ conjoin
  [ counterexample ("log line " ++ show n) (realBoardClick peakStore noBox ray pixT == Just (False, PPixel))
  | (n, hit, cam) <- peakLogClicks, let (ray, pixT) = logRay hit cam ]
  where noBox = filter ((/= PBox) . crObj) peakRows

-- An EMPTY row list means "not marshalled": the store's list is used; a full row keeps its own.
prop_candidateAlphas :: Alphas -> Alphas -> Property
prop_candidateAlphas (Alphas row) (Alphas store) =
  candidateAlphas [] (Just store) === store .&&. candidateAlphas row (Just store) === row
    .&&. candidateAlphas [] Nothing === []

-- ---------------------------------------------------------------------------------------------------------------
-- b. RAY vs ORIENTED BOX

prop_aimAtCentreHits :: P -> Q -> Sz -> Dir -> Float -> Property
prop_aimAtCentreHits (P c) (Q q) (Sz s) (Dir away) extra =
  let dist = halfDiag s + 0.01 + abs extra
      o = c `vadd` vscale dist away
      d = vnorm (c `vsub` o)
  in case rayBoxEnter (o, d) (BoxPose c q s) of
       Just t  -> counterexample ("t=" ++ show t ++ " dist=" ++ show dist) (t > 0 && t <= dist + 1.0e-3)
       Nothing -> counterexample "missed" False

prop_pointingAwayMisses :: P -> Q -> Sz -> Dir -> Float -> Property
prop_pointingAwayMisses (P c) (Q q) (Sz s) (Dir away) extra =
  let o = c `vadd` vscale (halfDiag s + 0.01 + abs extra) away
  in rayBoxEnter (o, away) (BoxPose c q s) === Nothing

prop_insideNeverCounts :: P -> Q -> Sz -> Dir -> Property
prop_insideNeverCounts (P c) (Q q) (Sz s) (Dir d) =
  rayBoxEnter (c, d) (BoxPose c q s) === Nothing

prop_rigidInvariance :: P -> P -> P -> Q -> Sz -> Q -> P -> Property
prop_rigidInvariance (P o) (P jit) (P c) (Q q) (Sz s) (Q r) (P tr) =
  let d = vnorm ((c `vadd` vscale 0.05 jit) `vsub` o)   -- aim within ~5 m of the box: hits AND misses
      move v = qRotate r v `vadd` tr
      a = rayBoxEnter (o, d) (BoxPose c q s)
      b = rayBoxEnter (move o, qRotate r d) (BoxPose (move c) (qmul r q) s)
  in counterexample (show (a, b)) $ case (a, b) of
       (Nothing, Nothing) -> property True
       (Just x, Just y)   -> property (approx 2.0e-3 x y)
       -- a graze exactly on an edge may flip under float error: allow it only at the boundary
       (Just x, Nothing)  -> property (grazing o d c q s x)
       (Nothing, Just y)  -> property (grazing (move o) (qRotate r d) (move c) (qmul r q) s y)
  where
    grazing o' d' c' q' s' t =
      let (px, py, pz) = qRotateInv q' ((o' `vadd` vscale t d') `vsub` c')
          (sx, sy, sz) = s'
          near u h = abs (abs u - 0.5 * h) < 2.0e-3 * max 1 h
      in length (filter id [near px sx, near py sy, near pz sz]) >= 2

-- ---------------------------------------------------------------------------------------------------------------
-- c. DISPATCH

prop_typesAgreeWithPublicNumbering :: Property
prop_typesAgreeWithPublicNumbering = once $
  [ CLICK_ACTION_NONE, CLICK_ACTION_TOUCH, CLICK_ACTION_SIT, CLICK_ACTION_BUY, CLICK_ACTION_PAY
  , CLICK_ACTION_OPEN, CLICK_ACTION_PLAY, CLICK_ACTION_OPEN_MEDIA, CLICK_ACTION_ZOOM
  , CLICK_ACTION_DISABLED, CLICK_ACTION_IGNORE ] === [0, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9]

prop_dispatchCases :: Property
prop_dispatchCases = once $ conjoin
  [ c "action 0 + handler = touch"                (clickDispatch CLICK_ACTION_TOUCH 0x80 Nothing == ActTouch)
  , c "action 0 + no handler = nothing"           (clickDispatch CLICK_ACTION_NONE 0 Nothing == ActNone)
  , c "action 0 + SCRIPTED only = nothing"        (clickDispatch 0 0x40 Nothing == ActNone)
  , c "action 0 + root handler = touch"           (clickDispatch 0 0 (Just (0, 0x80)) == ActTouch)
  , c "prim 0 + root SIT = sit"                   (clickDispatch 0 0 (Just (CLICK_ACTION_SIT, 0)) == ActSit)
  , c "prim 0 with its own handler beats root SIT" (clickDispatch 0 0x80 (Just (CLICK_ACTION_SIT, 0)) == ActTouch)
  , c "prim 0 + root DISABLED = nothing"          (clickDispatch 0 0 (Just (CLICK_ACTION_DISABLED, 0x80)) == ActNone)
  , c "PEAK box: SIT, SCRIPTED, no handler = sit" (clickDispatch CLICK_ACTION_SIT 0x10000050 Nothing == ActSit)
  , c "buy/open/play/open media/zoom = menu"
      (all (\a -> clickDispatch a 0 Nothing == ActMenu)
           [CLICK_ACTION_BUY, CLICK_ACTION_OPEN, CLICK_ACTION_PLAY, CLICK_ACTION_OPEN_MEDIA, CLICK_ACTION_ZOOM])
    -- Duet 81 (tip jar): PAY opens our Pay window, never the menu, with or without a script handler
  , c "pay = Pay window"                          (clickDispatch CLICK_ACTION_PAY 0 Nothing == ActPay)
  , c "pay + touch handler = still the Pay window" (clickDispatch CLICK_ACTION_PAY 0x80 Nothing == ActPay)
  , c "prim 0 + root PAY = Pay window"            (clickDispatch 0 0 (Just (CLICK_ACTION_PAY, 0x10000000)) == ActPay)
  , c "prim 0 with its own touch handler beats root PAY" (clickDispatch 0 0x80 (Just (CLICK_ACTION_PAY, 0)) == ActTouch)
  , c "a PAY prim pays itself; an inheriting child pays the root"
      (payTargetIsPrim CLICK_ACTION_PAY && not (payTargetIsPrim 0))
  , c "disabled / ignore = nothing, even with a handler"
      (all (\a -> clickDispatch a 0x80 Nothing == ActNone) [CLICK_ACTION_DISABLED, CLICK_ACTION_IGNORE])
  ]
  where c = counterexample

prop_sitIsAlwaysSit :: Word32 -> Maybe (Word8, Word32) -> Property
prop_sitIsAlwaysSit fl mRoot = clickDispatch 1 fl mRoot === ActSit

prop_touchNeedsAHandler :: Word32 -> Maybe (Word8, Word32) -> Property
prop_touchNeedsAHandler fl0 mRoot0 =
  let fl = fl0 `div` 256 * 256 + fl0 `mod` 128          -- clear bit 0x80 on the prim
      mRoot = fmap (\(_, rf) -> (0, rf `div` 256 * 256 + rf `mod` 128)) mRoot0
  in clickDispatch 0 fl mRoot =/= ActTouch

-- ---------------------------------------------------------------------------------------------------------------
-- d. FACE + ST on our Volume box

prop_topFaceST :: Property
prop_topFaceST =
  forAll ((,) <$> choose (-0.45, 0.45) <*> choose (-0.45, 0.45)) $ \(x, y) ->
    let mesh = generateVolume defaultVolumeParams 1
        r = rayTrianglesFaceST ((x, y, 2), (0, 0, -1)) (vmVertices mesh)
              (map fromIntegral (vmIndices mesh)) (vmFaceRanges mesh)
    in counterexample (show r) $ case r of
         Just (t, face, s, tt, _) -> face === 0 .&&. property (approx 1.0e-3 t 1.5)
                                     .&&. property (abs (s - (x + 0.5)) < 0.02)
                                     .&&. property (abs (tt - (y + 0.5)) < 0.02)
         Nothing -> property False

prop_unitMapKeepsDistance :: P -> Q -> Sz -> Dir -> Float -> Property
prop_unitMapKeepsDistance (P c) (Q q) (Sz s) (Dir away) extra =
  -- entry distance from the box test == hit distance of the same ray on the Volume box in unit space
  let dist = halfDiag s + 0.05 + abs extra
      o = c `vadd` vscale dist away
      d = vnorm (c `vsub` o)
      bp = BoxPose c q s
      mesh = generateVolume defaultVolumeParams 1
      tri = rayTrianglesFaceST (worldRayToUnit bp (o, d)) (vmVertices mesh)
              (map fromIntegral (vmIndices mesh)) (vmFaceRanges mesh)
  in case (rayBoxEnter (o, d) bp, tri) of
       (Just tb, Just (tt, _, _, _, _)) -> counterexample (show (tb, tt)) (approx 2.0e-3 tb tt)
       other -> counterexample (show other) False

-- ---------------------------------------------------------------------------------------------------------------
-- e. DEPTH

prop_depthInverse :: Property
prop_depthInverse =
  forAll (choose (0.2, 900)) $ \dv ->
    let proj = mat4Perspective (pi / 3) 1.6 0.1 1000
        ndc = ndcDepthOfViewDepth proj dv
    in case viewDepthFromNdc 0.1 1000 ndc of
         Just d  -> counterexample (show (dv, ndc, d)) (approx 1.0e-2 d dv)
         Nothing -> counterexample "Nothing" False

-- ---------------------------------------------------------------------------------------------------------------
-- f. CAMERA F1 (PEAK live 12-13 19:21Z): the sim carrying the avatar away frees a set orbit focus.
--    A rule takes (focus set?, squared one-update step) -> release?

type CarryRule = Bool -> Float -> Bool

d2 :: V3f -> V3f -> Float
d2 a b = let (x, y, z) = vsub b a in x * x + y * y + z * z

-- | POS = his case (log F99B2719): seated on the board at (33.559, 122.613, ~3001.7) (:2766), one update later
-- standing on the party floor at (71.134, 116.156, ~27.3) (:2953, :2966), orbit focus on the sky board (:2784).
carryHisCase :: CarryRule -> Property
carryHisCase rule = once $
  let o = (256000, 256000)   -- one region: his carry never left PEAK Lounge
  in counterexample "his 2,975 m carry with the focus on the board must release it"
       (rule True (carryStep2 o (33.55948, 122.61335, 3001.728) o (71.13438, 116.15625, 27.3176)))

-- | Inside one region the global step IS the local step.
prop_sameRegionStepIsLocal :: P -> P -> Property
prop_sameRegionStepIsLocal (P a) (P b) =
  forAll (choose (0, 4000 :: Int)) $ \g ->
    let o = (fromIntegral (g * 256), fromIntegral (g * 256)) :: (Word32, Word32)
    in counterexample (show (a, b, o)) (approx 1.0e-3 (carryStep2 o a o b) (d2 a b))

type CarryMeasure = (Word32, Word32) -> V3f -> (Word32, Word32) -> V3f -> Float

-- | NEG-5: a region border crossing during orbit-follow (sailor / flyer on a friend's vehicle): the local x or y
-- re-bases by 256 m while the global move is an ordinary sub-bound step -> the focus stays.
carryRegionCross :: CarryMeasure -> Property
carryRegionCross measure =
  forAll (choose (900, 1100 :: Int)) $ \gx -> forAll (choose (900, 1100 :: Int)) $ \gy ->
  forAll (elements [(1, 0), (-1, 0), (0, 1), (0, -1 :: Int)]) $ \(sx, sy) ->
  forAll (choose (0.05, carryReleaseM - 0.5)) $ \mv ->
  forAll (choose (5, 250)) $ \other -> forAll (choose (0, 4000)) $ \z ->
    let o0 = (fromIntegral (gx * 256), fromIntegral (gy * 256)) :: (Word32, Word32)
        o1 = (fromIntegral ((gx + sx) * 256), fromIntegral ((gy + sy) * 256)) :: (Word32, Word32)
        b = mv / 2                -- start b metres inside the old region, move mv across the border
        (lx0, ly0)
          | sx == 1   = (256 - b, other)
          | sx == -1  = (b, other)
          | sy == 1   = (other, 256 - b)
          | otherwise = (other, b)
        lx1 = lx0 + fromIntegral sx * mv - fromIntegral sx * 256
        ly1 = ly0 + fromIntegral sy * mv - fromIntegral sy * 256
        s2 = measure o0 (lx0, ly0, z) o1 (lx1, ly1, z)
    in counterexample (show (o0, (lx0, ly0), o1, (lx1, ly1), sqrt s2))
         (not (carryReleasesFocus True s2))

prop_carryPastBoundReleases :: Dir -> NonNegative Float -> Property
prop_carryPastBoundReleases (Dir d) (NonNegative extra) =
  let step = vscale (carryReleaseM + 0.01 + extra) d
  in counterexample (show step) (carryReleasesFocus True (d2 (0, 0, 0) step))

-- | The bound itself is not a carry (a step of exactly carryReleaseM keeps the focus).
prop_carryBoundaryKeeps :: Property
prop_carryBoundaryKeeps = once (carryReleasesFocus True (carryReleaseM * carryReleaseM) === False)

-- | NEG-1: a continuous vehicle ride, no keys: many updates each under the bound, kilometres in total (more
-- than his carry) -> no update releases the focus.
carryVehicleRide :: CarryRule -> Property
carryVehicleRide rule =
  forAll (choose (150, 400 :: Int)) $ \n ->
  forAll (vectorOf n ((,) <$> arbitrary <*> choose (0.5, carryReleaseM - 0.01))) $ \steps ->
    let s2s = [ d2 (0, 0, 0) (vscale len d) | (Dir d, len) <- steps ]
    in counterexample ("travelled " ++ show (sum (map sqrt s2s)) ++ " m")
         (not (any (rule True) s2s))

-- | NEG-2: user-driven motion (walk / run / fly, keys held) at up to 30 m/s with up to 0.6 s between updates
-- (Viewer.Camera.selfMeasVelMaxDt) steps at most 18 m: never a carry. The WASD focus-clear in OpenGirl.hs is
-- a separate path and is not touched by F1.
prop_userMotionNeverCarries :: Dir -> Property
prop_userMotionNeverCarries (Dir d) =
  forAll (choose (0, 30)) $ \speed -> forAll (choose (0.01, 0.6)) $ \gap ->
    carryReleasesFocus True (d2 (0, 0, 0) (vscale (speed * gap) d)) === False

-- | NEG-4: no orbit focus set -> F1 changes nothing, whatever the step (his 2,975 m included).
carryNoFocus :: CarryRule -> Property
carryNoFocus rule = forAll (choose (0, 9000)) $ \step ->
  counterexample (show step) (not (rule False (step * step)))

-- ---------------------------------------------------------------------------------------------------------------
-- g. HIS ORBIT LOG (12-13 22:35Z, the first camera kit; log opengirl_20261213_173524 = 7A5BD361): "unable to set
--    the orbit position, just dialogue boxes". That kit's F2 refused the orbit after ANY first click that fired a
--    click action: 16 of his 19 double-clicks. F2 is DROPPED (Envy 12-13 23:2xZ): the double-click orbits
--    whatever its first click did; F1 alone frees the camera when a seat really carries him (section f).
--    A rule takes what the pair's FIRST click did -> does the second click set the orbit?

type OrbitRule = ClickAct -> Bool

-- | What ships: WndProc's double-click (master since 09-30) sets the orbit from the pair's first-click pixel and
-- Ctrl alone; no click state is read. That the SOURCE reads nothing else is proved where the source is: the QC
-- gate's camera.dblclick.no-click-action-gate (test/Gate/Main.hs), with its own NEGCTRL on the F2 block.
shippedOrbitRule :: OrbitRule
shippedOrbitRule _ = True

-- | The dropped F2 (1f542d389): orbit only when the first click fired nothing.
droppedF2OrbitRule :: OrbitRule
droppedF2OrbitRule act = act == ActNone

-- | His log's first clicks, exact wire values from their [CLICK] lines: (what, a [CLICK] line, prim click action,
-- prim flags, root (click action, flags) for a child, the act the log printed, double-clicks the F2 kit refused).
hisOrbitRows :: [(String, Int, Word8, Word32, Maybe (Word8, Word32), ClickAct, Int)]
hisOrbitRows =
  [ ("invisible touch box lid 563049146 (POS touch)",          19862, 0, 0x100004d0, Nothing,               ActTouch, 8)
  , ("couch touch prim 567937529, root SIT 567940840",          18697, 0, 0x100008d0, Just (1, 0x50),        ActTouch, 1)
  , ("couch prim 567937582 -> root SIT (POS ordinary sit)",     18897, 0, 0x850,      Just (1, 0x50),        ActSit,   1)
  , ("couch prim 567938020 -> root SIT (POS ordinary sit)",     19339, 0, 0x50,       Just (1, 0x50),        ActSit,   1)
  , ("couch prim 567938009 -> root SIT (POS ordinary sit)",     19455, 0, 0x50,       Just (1, 0x50),        ActSit,   1)
  , ("touch linkset 565872355 / root 565872357",                20876, 0, 0x100208d0, Just (0, 0x100200d0),  ActTouch, 2)
  , ("touch prim 326004028",                                    22547, 0, 0x100004d0, Nothing,               ActTouch, 2)
    -- POS attachment: SCRIPTED (0x40), no touch, worn on avatar 567953881; his double-click orbited and
    -- orbit-follow took the avatar (:19111 / :19113) under both kits
  , ("scripted attachment 567953953 on avatar 567953881",       19077, 0, 0x50,       Just (0, 0x10020811),  ActNone,  0)
  ]

-- | The rows ARE what his log says: the real dispatch rule gives the logged act, and the refused double-clicks
-- add up to the log's 16 "[DBLCLICK] no orbit" lines.
prop_hisRowsDispatchAsLogged :: Property
prop_hisRowsDispatchAsLogged = once $
  conjoin [ counterexample (w ++ " :" ++ show ln ++ " dispatch=" ++ show (clickDispatch a fl r))
              (clickDispatch a fl r == act)
          | (w, ln, a, fl, r, act, _) <- hisOrbitRows ]
  .&&. counterexample "refused double-clicks /= 16" (sum [ n | (_, _, _, _, _, _, n) <- hisOrbitRows ] === 16)

-- | POS (touch box, ordinary sit, scripted attachment): a double-click after ANY of his first clicks sets the orbit.
hisDblClicksOrbit :: OrbitRule -> Property
hisDblClicksOrbit rule = once $
  conjoin [ counterexample (w ++ " :" ++ show ln ++ " act=" ++ show act) (rule act)
          | (w, ln, _, _, _, act, _) <- hisOrbitRows ]
  .&&. property (\a -> rule (clickDispatch a 0x80 Nothing))   -- any touch-scripted prim, any action

-- | Duet 81: every PAY click (own action, or a child inheriting a root's PAY with no handler of its own) opens the
-- Pay window, whatever the flags. Parameterised so the pre-81 table is the negative control.
payOpensPay :: (Word8 -> Word32 -> Maybe (Word8, Word32) -> ClickAct) -> Property
payOpensPay dispatch = property $ \fl rfl ->
  dispatch CLICK_ACTION_PAY fl Nothing === ActPay
  .&&. dispatch CLICK_ACTION_PAY fl (Just (0, rfl)) === ActPay
  .&&. (if testBit fl 7 then property True else dispatch 0 fl (Just (CLICK_ACTION_PAY, rfl)) === ActPay)

-- ---------------------------------------------------------------------------------------------------------------

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let args = stdArgs { maxSuccess = 2000 }
      run name p = do
        r <- quickCheckWithResult args p
        putStrLn ((if isSuccess r then "PASS " else "FAIL ") ++ name)
        pure (isSuccess r)
      mustFail name p = do
        failed <- not . isSuccess <$> quickCheckWithResult args { chatty = False } p
        putStrLn ((if failed then "PASS " else "FAIL ") ++ name)
        pure failed
  rs <- sequence
    [ run "a.invisible-front-box-wins" prop_frontBoxWins
    , run "a.box-behind-the-pixel-loses" prop_boxBehindLoses
    , run "a.sky-click-takes-the-box" prop_skyClickTakesTheBox
    , run "a.candidate-rule" prop_candidateRule
    , run "a.candidate-cases" prop_candidateCases
    , run "a.PEAK-fixture-box-then-sit" prop_peakFixture
    , run "a2.PEAK-real-board-slim-rows-picks-box" prop_peakRealBoardSlimRows
    , run "a2.PEAK-box-removed-keeps-pixel" prop_peakBoxRemovedKeepsPixel
    , run "a2.empty-row-alphas-read-the-store" prop_candidateAlphas
    , run "b.aim-at-centre-hits" prop_aimAtCentreHits
    , run "b.pointing-away-misses" prop_pointingAwayMisses
    , run "b.inside-never-counts" prop_insideNeverCounts
    , run "b.rigid-motion-invariance" prop_rigidInvariance
    , run "c.types-agree-with-public-numbering" prop_typesAgreeWithPublicNumbering
    , run "c.dispatch-cases" prop_dispatchCases
    , run "c.sit-is-always-sit" prop_sitIsAlwaysSit
    , run "c.touch-needs-a-handler" prop_touchNeedsAHandler
    , run "d.top-face-0-and-st" prop_topFaceST
    , run "d.unit-map-keeps-distance" prop_unitMapKeepsDistance
    , run "e.depth-inverse" prop_depthInverse
    , run "f.POS-his-carry-releases-the-focus" (carryHisCase carryReleasesFocus)
    , run "f.POS-any-step-past-20m-releases" prop_carryPastBoundReleases
    , run "f.boundary-20m-keeps" prop_carryBoundaryKeeps
    , run "f.NEG1-vehicle-ride-keeps-orbit-follow" (carryVehicleRide carryReleasesFocus)
    , run "f.NEG2-user-motion-never-carries" prop_userMotionNeverCarries
    , run "f.NEG4-no-focus-no-change" (carryNoFocus carryReleasesFocus)
    , run "f.same-region-global-step-is-local" prop_sameRegionStepIsLocal
    , run "f.NEG5-region-crossing-keeps-the-focus" (carryRegionCross carryStep2)
    , run "g.his-orbit-log-rows-dispatch-as-logged" prop_hisRowsDispatchAsLogged
    , run "g.POS-touch-box-sit-attachment-dblclick-orbits" (hisDblClicksOrbit shippedOrbitRule)
    , run "h.POS-pay-opens-the-pay-window" (payOpensPay clickDispatch)
    ]
  -- NEGATIVE CONTROLS: the pre-fix pixel-only rule must FAIL, or the properties do not discriminate
  negs <- sequence
    [ mustFail "a.NEGCTRL-pixel-only-fails-front-box" (frontBoxWins chooseClickTargetPixelOnly)
    , mustFail "a.NEGCTRL-pixel-only-fails-PEAK-fixture" (once (peakFixture chooseClickTargetPixelOnly))
      -- his live failure: SLIM rows read without the store -> every click keeps the panel
    , mustFail "a2.NEGCTRL-no-store-read-fails-real-board" (once (peakRealBoard (const Nothing)))
      -- F1: the pre-fix rule (a focus never lets go) IS his PEAK first try
    , mustFail "f.NEGCTRL-never-release-fails-his-carry" (carryHisCase (\_ _ -> False))
    , mustFail "f.NEGCTRL-release-on-any-move-fails-NEG1" (carryVehicleRide (\f s -> f && s > 0))
    , mustFail "f.NEGCTRL-ignore-focus-fails-NEG4" (carryNoFocus (\_ s -> s > carryReleaseM * carryReleaseM))
    , mustFail "f.NEGCTRL-local-only-step-fails-NEG5" (carryRegionCross (\_ a _ b -> d2 a b))
      -- the dropped F2 IS his orbit complaint
    , mustFail "g.NEGCTRL-dropped-F2-fails-his-orbit-log" (hisDblClicksOrbit droppedF2OrbitRule)
      -- Duet 81: the old table (PAY -> menu) IS the tip-jar bug
    , mustFail "h.NEGCTRL-pay-as-menu-fails" (payOpensPay clickDispatchPayAsMenu)
    ]
  if and rs && and negs
    then putStrLn "CLICKACTION_SELFTEST PASS (a) invisible actionable box in front wins, behind loses, PEAK fixture -> SIT; pixel-only rule fails both (a2) real board on SLIM rows: 15/15 footprint clicks of his log pick the box, box removed keeps the pixel, no-store-read rule fails (b) ray-box (c) dispatch + LSL numbering (d) Volume face/ST (e) depth inverse (f) F1: his 2,975 m carry frees the focus, vehicle ride / user motion / no focus / region crossing keep it (g) his orbit log: touch box / couch sit / scripted attachment double-clicks orbit (16/16 rows dispatch as logged), the dropped F2 fails them" >> exitSuccess
    else putStrLn "CLICKACTION_SELFTEST FAIL" >> exitFailure
