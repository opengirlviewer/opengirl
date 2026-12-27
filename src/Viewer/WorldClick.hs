{-# LANGUAGE BangPatterns #-}
-- | Viewer.WorldClick — what a left-click on an in-world object DOES (lane-VIDEO, 2026-12-13).
--
-- WHY: until this module a left-click on a world object sent nothing at all
-- ('Viewer.ObjectPicking.handleLeftPick' only printed a debug dump), and the
-- right-click menu could not name an INVISIBLE prim: it resolves the target
-- from the G-buffer pixel, and a prim whose every face has alpha 0 draws no
-- pixel. PEAK Lounge's "party venue teleport" board is exactly that build: a
-- fully transparent box with click action SIT standing ~0.45 m in front of the
-- opaque, unscripted picture of the sign (census of the owner's 12-13 capture:
-- RESULT_PEAK_TELEPORT_2026-12-13.md). Clicking the picture did nothing.
--
-- This module is the PURE half (PIN class FREE: POD in, POD out, any lane):
--
--   * 'rayBoxEnter'      ray vs an oriented box (a prim's scale box), entry distance;
--   * 'rayCandidates' / 'invisibleOf' the invisible-box test in two phases: row
--                        scalars + ray-box first (valid on objectsRaw's SLIM rows,
--                        whose face list is empty), then the face alphas the
--                        caller read from the scene store for those few boxes
--                        ('candidateAlphas': an empty row list is "not marshalled");
--   * 'chooseClickTarget' an ACTIONABLE invisible box strictly in front of the
--                        drawn pixel wins, otherwise the pixel's object
--                        ('chooseClickTargetPixelOnly' = the pre-fix rule, kept
--                        as the selftest's negative control);
--   * 'clickDispatch'    the click-action table (public LSL numbering, which
--                        'LLCommon.Types' CLICK_ACTION_* already follow);
--                        PAY opens our Pay window straight away (Duet 81);
--                        'clickDispatchPayAsMenu' = the pre-81 table, kept as
--                        the selftest's negative control;
--   * 'payTargetIsPrim'  which prim a PAY click pays: the clicked prim when the
--                        action is its own, the root when it inherits the root's;
--   * 'rayTrianglesFaceST' the hit's TE face + surface ST on our own Volume
--                        tessellation, so a touch reports where it landed;
--   * 'viewDepthFromNdc' reversed-Z depth -> view depth (inverse of
--                        'Viewer.Camera.ndcDepthOfViewDepth');
--   * 'carryReleasesFocus' the camera after a click action: a sim-carried
--                        avatar frees an orbit focus (F1).
--
-- The render-thread glue (PIN_RENDER: hs-render, once per click, forcing
-- objectsRaw exactly where the old pick did) lives in 'Viewer.ObjectPicking'.
-- The visibility classifier is NOT involved: invisible prims are picked by
-- their boxes, never drawn.
module Viewer.WorldClick
  ( V3f
  , Quatf
  , BoxPose(..)
  , rayBoxEnter
  , qRotate
  , qRotateInv
  , ClickAct(..)
  , clickDispatch
  , clickDispatchPayAsMenu
  , payTargetIsPrim
  , facesInvisible
  , invisibleCandidate
  , actionable
  , candidateAlphas
  , ClickRow(..)
  , rayCandidates
  , invisibleOf
  , chooseClickTarget
  , chooseClickTargetPixelOnly
  , rayTrianglesFaceST
  , worldRayToUnit
  , viewDepthFromNdc
  , carryReleaseM
  , carryStep2
  , carryReleasesFocus
  ) where

import Data.Bits ((.&.))
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Word (Word8, Word32)
import qualified Data.Vector as V

import Renderer.Types (PBRVertex(..))

type V3f = (Float, Float, Float)

-- | Quaternion as (x, y, z, w), the wire / SceneObject order.
type Quatf = (Float, Float, Float, Float)

-- | A prim's box in region (SL) coordinates: centre, rotation, full scale.
data BoxPose = BoxPose
  { bpPos   :: !V3f
  , bpRot   :: !Quatf
  , bpScale :: !V3f
  } deriving (Show, Eq)

vsub, vadd :: V3f -> V3f -> V3f
vsub (a, b, c) (x, y, z) = (a - x, b - y, c - z)
vadd (a, b, c) (x, y, z) = (a + x, b + y, c + z)

vscale :: Float -> V3f -> V3f
vscale k (a, b, c) = (k * a, k * b, k * c)

vcross :: V3f -> V3f -> V3f
vcross (a, b, c) (x, y, z) = (b * z - c * y, c * x - a * z, a * y - b * x)

vdot :: V3f -> V3f -> Float
vdot (a, b, c) (x, y, z) = a * x + b * y + c * z

qNorm :: Quatf -> Quatf
qNorm q@(x, y, z, w) =
  let n = sqrt (x * x + y * y + z * z + w * w)
  in if n < 1.0e-12 then (0, 0, 0, 1) else if abs (n - 1) < 1.0e-6 then q else (x / n, y / n, z / n, w / n)

{-# INLINE qRotate #-}
-- | Rotate a vector by a (normalised here) quaternion.
qRotate :: Quatf -> V3f -> V3f
qRotate q v =
  let (x, y, z, w) = qNorm q
      u = (x, y, z)
      t = vscale 2 (vcross u v)
  in v `vadd` vscale w t `vadd` vcross u t

{-# INLINE qRotateInv #-}
-- | Rotate by the inverse (conjugate) of the quaternion.
qRotateInv :: Quatf -> V3f -> V3f
qRotateInv q v = let (x, y, z, w) = qNorm q in qRotate (-x, -y, -z, w) v

{-# INLINE worldRayToUnit #-}
-- | A region-space ray expressed in the prim's UNIT space (its box = [-0.5, 0.5]^3).
-- The map is linear, so the ray parameter is preserved: a hit at parameter @t@ in
-- unit space is @t@ region metres along a unit-length region ray.
worldRayToUnit :: BoxPose -> (V3f, V3f) -> (V3f, V3f)
worldRayToUnit (BoxPose p q (sx, sy, sz)) (o, d) =
  let safe s = if abs s < 1.0e-6 then 1.0e-6 else s
      unscale (a, b, c) = (a / safe sx, b / safe sy, c / safe sz)
  in (unscale (qRotateInv q (o `vsub` p)), unscale (qRotateInv q d))

{-# INLINE rayBoxEnter #-}
-- | Distance at which a ray (unit-length direction) ENTERS an oriented box, if it
-- does in front of the origin. A ray that starts INSIDE the box returns Nothing on
-- purpose: an invisible volume the camera sits in (a region-sized phantom, a sit
-- zone) must never swallow every click.
rayBoxEnter :: (V3f, V3f) -> BoxPose -> Maybe Float
rayBoxEnter ray box =
  let ((ox, oy, oz), (dx, dy, dz)) = worldRayToUnit box ray
      slab o d (lo, hi)
        | abs d < 1.0e-9 = if o < -0.5 || o > 0.5 then Nothing else Just (lo, hi)
        | otherwise =
            let t1 = (-0.5 - o) / d
                t2 = ( 0.5 - o) / d
            in Just (max lo (min t1 t2), min hi (max t1 t2))
  in do
    r1 <- slab ox dx (-1 / 0, 1 / 0)
    r2 <- slab oy dy r1
    (tmin, tmax) <- slab oz dz r2
    if tmax >= tmin && tmin > 0 then Just tmin else Nothing

-- | What a click does.
data ClickAct = ActSit | ActTouch | ActPay | ActMenu | ActNone
  deriving (Show, Eq)

{-# INLINE clickDispatch #-}
-- | The click-action table. Numbers are the public LSL CLICK_ACTION_* values
-- ('LLCommon.Types': 0 none = touch, 1 sit, 2 buy, 3 pay, 4 open, 5 play,
-- 6 open media, 7 zoom, 8 disabled, 9 ignore). Flag 0x80 is the sim's
-- "has a touch handler" bit in UpdateFlags.
--
-- Action 0 (NONE and TOUCH are the same value): touch if the prim has a touch
-- handler; otherwise a non-zero ROOT action covers the linkset; otherwise touch
-- if the root has a handler (the sim passes the touch to it); else nothing.
clickDispatch :: Word8 -> Word32 -> Maybe (Word8, Word32) -> ClickAct
clickDispatch = clickDispatchWith True

{-# INLINE clickDispatchPayAsMenu #-}
-- | The table before Duet 81: PAY opened the object's menu (the owner had to pick Pay from
-- it). Kept only as the selftest's negative control.
clickDispatchPayAsMenu :: Word8 -> Word32 -> Maybe (Word8, Word32) -> ClickAct
clickDispatchPayAsMenu = clickDispatchWith False

{-# INLINE clickDispatchWith #-}
clickDispatchWith :: Bool -> Word8 -> Word32 -> Maybe (Word8, Word32) -> ClickAct
clickDispatchWith payOpensPay primCA primFlags mRoot = case primCA of
  0 | handler primFlags -> ActTouch
    | Just (rca, rfl) <- mRoot, rca /= 0 -> byAction rca (handler rfl)
    | Just (_, rfl) <- mRoot, handler rfl -> ActTouch
    | otherwise -> ActNone
  ca -> byAction ca (handler primFlags || maybe False (handler . snd) mRoot)
  where
    handler f = f .&. 0x80 /= 0
    byAction a h = case a of
      0 -> if h then ActTouch else ActNone
      1 -> ActSit
      2 -> ActMenu   -- buy
      3 | payOpensPay -> ActPay    -- pay: one click opens the Pay window (Duet 81, public contract)
        | otherwise   -> ActMenu   -- pay, pre-81 (negative control only)
      4 -> ActMenu   -- open
      5 -> ActMenu   -- play (parcel media)
      6 -> ActMenu   -- open media
      7 -> ActMenu   -- zoom
      _ -> ActNone   -- 8 disabled, 9 ignore, anything unknown

{-# INLINE payTargetIsPrim #-}
-- | Which object a PAY click pays (Duet 81). True = the clicked prim, because PAY is its own
-- click action; False = its root, because the prim has action 0 and inherits the root's PAY
-- ('clickDispatch', action-0 branch). A root prim (no parent) is both, so either answer names it.
-- Args: the clicked prim's own click action.
payTargetIsPrim :: Word8 -> Bool
payTargetIsPrim primCA = primCA == 3

{-# INLINE facesInvisible #-}
-- | A prim is invisible when it has faces and every face's alpha is < 0.01 (the
-- same test the draw loop and the avatar caches use).
facesInvisible :: [Float] -> Bool
facesInvisible as = not (null as) && all (< 0.01) as

{-# INLINE invisibleCandidate #-}
-- | May this prim win a click as an INVISIBLE box? Every face invisible, click
-- action not IGNORE (9), and the click would actually do something. A prim that
-- does nothing never hides the visible object behind it.
-- Args: face alphas, the prim's click action + UpdateFlags, its root's (if a child).
invisibleCandidate :: [Float] -> Word8 -> Word32 -> Maybe (Word8, Word32) -> Bool
invisibleCandidate alphas ca flags mRoot =
  facesInvisible alphas && actionable ca flags mRoot

{-# INLINE actionable #-}
-- | The scalar half of 'invisibleCandidate': not IGNORE, and the click would do
-- something. Needs only a row's scalars, so it is valid on a SLIM row.
actionable :: Word8 -> Word32 -> Maybe (Word8, Word32) -> Bool
actionable ca flags mRoot = ca /= 9 && clickDispatch ca flags mRoot /= ActNone

{-# INLINE candidateAlphas #-}
-- | The face alphas the invisible test must use. objectsRaw rows of non-avatar
-- prims are SLIM ('Viewer.SceneFFI.peekSceneObjectSlim' leaves the face list
-- empty by design), so an EMPTY row list means "not marshalled", never "no faces": the
-- scene store's list (the caller hydrates it) is used instead. The first PEAK kit
-- (6d2e6fd95) read the row's list, got [] for every world prim, and so never
-- found the sit box (Yeuph's live test, 12-13 17:01Z).
candidateAlphas :: [Float] -> Maybe [Float] -> [Float]
candidateAlphas row hydrated
  | null row  = maybe [] id hydrated
  | otherwise = row

-- | One world prim as the invisible-box test sees it: the object, its ROW's face
-- alphas ([] on a SLIM row), click action, UpdateFlags, its root's (action, flags)
-- if it is a child, and its region box (lazy: built only for actionable rows).
data ClickRow a = ClickRow
  { crObj    :: a
  , crAlphas :: [Float]
  , crAction :: !Word8
  , crFlags  :: !Word32
  , crRoot   :: Maybe (Word8, Word32)
  , crBox    :: Maybe BoxPose
  }

{-# INLINE rayCandidates #-}
-- | Phase 1, row scalars only (SLIM-safe): the ACTIONABLE prims whose box the ray
-- enters, with the entry distance. Few survive, so phase 2 may read the scene
-- store for each.
rayCandidates :: (V3f, V3f) -> [ClickRow a] -> [(Float, ClickRow a)]
rayCandidates ray rows =
  [ (t, r)
  | r <- rows
  , actionable (crAction r) (crFlags r) (crRoot r)
  , Just bp <- [crBox r]
  , Just t <- [rayBoxEnter ray bp]
  ]

{-# INLINE invisibleOf #-}
-- | Phase 2: of the phase-1 hits, each with the scene store's face alphas
-- (Nothing = not read / not found), keep the invisible ones.
invisibleOf :: [(Float, ClickRow a, Maybe [Float])] -> [(Float, a)]
invisibleOf hits =
  [ (t, crObj r)
  | (t, r, hyd) <- hits
  , invisibleCandidate (candidateAlphas (crAlphas r) hyd) (crAction r) (crFlags r) (crRoot r)
  ]

{-# INLINE chooseClickTarget #-}
-- | The click target. @pixT@ = ray distance to the drawn surface under the cursor
-- (Nothing = sky / unreadable depth = unbounded); @pixObj@ = the object that pixel
-- names; @invs@ = (entry distance, object) of the ACTIONABLE invisible boxes the
-- ray enters. The nearest one strictly in front of the pixel wins (True =
-- an invisible box won); otherwise the pixel's object.
chooseClickTarget :: Maybe Float -> Maybe a -> [(Float, a)] -> Maybe (Bool, a)
chooseClickTarget pixT pixObj invs =
  let limit = maybe (1 / 0) id pixT
      front = sortOn fst [ h | h@(t, _) <- invs, t > 0, t < limit ]
  in case front of
       ((_, o) : _) -> Just (True, o)
       []           -> fmap ((,) False) pixObj

{-# INLINE chooseClickTargetPixelOnly #-}
-- | The pre-fix rule (pixel only). Kept for the selftest's negative control.
chooseClickTargetPixelOnly :: Maybe Float -> Maybe a -> [(Float, a)] -> Maybe (Bool, a)
chooseClickTargetPixelOnly _ pixObj _ = fmap ((,) False) pixObj

{-# INLINE rayTrianglesFaceST #-}
-- | Nearest hit of a UNIT-space ray on a prim tessellation ('Viewer.Volume'
-- output: unit space, TE face order, texcoords V-down). Returns
-- (t, TE face, s, t-surface (V-up, as llDetectedTouchST), unit-space normal).
-- Double-sided Moller-Trumbore, like 'Viewer.HUDRaycast.raycastHudMesh'.
rayTrianglesFaceST
  :: (V3f, V3f) -> [PBRVertex] -> [Int] -> [(Int, Int)]
  -> Maybe (Float, Int, Float, Float, V3f)
rayTrianglesFaceST (o, d) verts idxList ranges =
  let vs = V.fromList verts
      ix = V.fromList idxList
      nV = V.length vs
      nI = V.length ix
      pos i = pvPos (vs V.! i)
      hitTri !i0 !i1 !i2 =
        let p0 = pos i0
            e1 = pos i1 `vsub` p0
            e2 = pos i2 `vsub` p0
            pv = d `vcross` e2
            det = e1 `vdot` pv
        in if abs det < 1.0e-12 then Nothing else
           let invDet = 1 / det
               tv = o `vsub` p0
               u = (tv `vdot` pv) * invDet
           in if u < -1.0e-4 || u > 1.0001 then Nothing else
              let qv = tv `vcross` e1
                  v = (d `vdot` qv) * invDet
              in if v < -1.0e-4 || u + v > 1.0001 then Nothing else
                 let tRay = (e2 `vdot` qv) * invDet
                 in if tRay <= 0 then Nothing else Just (tRay, u, v, e1 `vcross` e2)
      clamp01 x = max 0 (min 1 x)
      hits =
        [ (tRay, fi, s, tt, n)
        | (fi, (start, count)) <- zip [0 ..] ranges
        , tb <- [0, 3 .. count - 3]
        , let j = start + tb
        , j >= 0 && j + 2 < nI
        , let i0 = ix V.! j
              i1 = ix V.! (j + 1)
              i2 = ix V.! (j + 2)
        , i0 >= 0 && i1 >= 0 && i2 >= 0 && i0 < nV && i1 < nV && i2 < nV
        , Just (tRay, u, v, n) <- [hitTri i0 i1 i2]
        , let w = 1 - u - v
              (u0, v0) = pvTexCoord (vs V.! i0)
              (u1, v1) = pvTexCoord (vs V.! i1)
              (u2, v2) = pvTexCoord (vs V.! i2)
              s = clamp01 (w * u0 + u * u1 + v * u2)
              tt = clamp01 (1 - (w * v0 + u * v1 + v * v2))
        ]
  in case sortOn (\(t, _, _, _, _) -> t) hits of
       (h : _) -> Just h
       []      -> Nothing

{-# INLINE viewDepthFromNdc #-}
-- | Reversed-Z depth-buffer value -> view depth (metres along the camera forward
-- axis) for 'Viewer.Camera.mat4Perspective' with the given near/far. Inverse of
-- 'Viewer.Camera.ndcDepthOfViewDepth': ndc = p14/d - p10. Nothing for the far
-- plane / sky (ndc ~ 0) or a non-finite answer.
viewDepthFromNdc :: Float -> Float -> Float -> Maybe Float
viewDepthFromNdc zNear zFar ndc
  | ndc <= 1.0e-6 || zFar <= zNear = Nothing
  | otherwise =
      let p10 = zNear / (zFar - zNear)
          p14 = (zFar * zNear) / (zFar - zNear)
          d = p14 / (ndc + p10)
      in if isNaN d || isInfinite d || d <= 0 then Nothing else Just d

-- ---------------------------------------------------------------------------
-- CAMERA after a click action (lane-VIDEO, PEAK live 2026-12-13 19:21Z).
--
-- His first try: the sit click worked, the board's seat carried him ~2,975 m
-- down to the party and the sim stood him up there, but a double-click ~0.2 s
-- after the sit click had started orbit-follow on the sky board, and an orbit
-- focus only lets go on WASD / F3 / Esc / a new alt-click / a derendered
-- target. The camera stayed on the board until logout. F1 lets a focus go when
-- the SIM moves the avatar out from under it.
--
-- NO click-time F2 (DROPPED 12-13 after his orbit log 22:35Z): the first kit
-- also refused the double-click orbit when its first click fired an action;
-- that blocked 16 of his 19 double-clicks (touch boxes, an ordinary couch
-- sit). A click cannot tell a seat that carries from one that does not, and a
-- wrong guess costs the orbit every time on that object, while a miss costs
-- ~1 s of camera on the board before F1 frees it. The QC gate's
-- camera.dblclick.no-click-action-gate keeps WndProc's double-click free of
-- click state.

-- | F1 bound: metres the self avatar may move in ONE authoritative position
-- update before a set orbit focus lets go. Why 20: our own predictor assumes
-- the sim sends a moving avatar's position at ~10-20 Hz ('Viewer.Camera'
-- selfMeasVelBlend), so 20 m in one update is >= 200 m/s, beyond the +-128 m/s
-- per-axis velocity range the terse update can even carry; walk / run / fly /
-- vehicles step far less. A carrier, llSetRegionPos-style warp or stand-up far
-- away is one update of the full distance. A false positive costs only the
-- default camera (behind the avatar); a false negative strands the camera,
-- which is the bug.
carryReleaseM :: Float
carryReleaseM = 20

{-# INLINE carryStep2 #-}
-- | F1's measure: the squared one-update step of the self avatar in GLOBAL
-- metres = region origin (from the region handle) + region-local position,
-- before and after. A border crossing re-bases the local x/y by ~256 m but
-- not the global position, so a sailor or flyer crossing regions steps ~0 m
-- here and keeps the focus (NEG-5). The origin difference is taken exactly
-- (integers) before it meets the Float local positions.
carryStep2 :: (Word32, Word32) -> V3f -> (Word32, Word32) -> V3f -> Float
carryStep2 (ox0, oy0) (x0, y0, z0) (ox1, oy1) (x1, y1, z1) =
  let dOx = fromIntegral (fromIntegral ox1 - fromIntegral ox0 :: Int64) :: Float
      dOy = fromIntegral (fromIntegral oy1 - fromIntegral oy0 :: Int64) :: Float
      dx = dOx + (x1 - x0)
      dy = dOy + (y1 - y0)
      dz = z1 - z0
  in dx * dx + dy * dy + dz * dz

{-# INLINE carryReleasesFocus #-}
-- | F1: True when a set orbit focus (follow or static) must let go because the
-- sim moved the self avatar more than 'carryReleaseM' in one update. Takes the
-- SQUARED global step ('carryStep2'; no sqrt on the hot path). No focus set =
-- nothing to release.
carryReleasesFocus :: Bool -> Float -> Bool
carryReleasesFocus focusSet step2 = focusSet && step2 > carryReleaseM * carryReleaseM
