{-# LANGUAGE BangPatterns #-}
-- | Screen-space HUD hit testing — the ONE place that says where a HUD prim
-- actually sits on screen.
--
-- == Why this module exists
--
-- Worn HUD attachments are screen-space prims drawn through an orthographic
-- camera (@Viewer.Frame.HudRender@ sets it: left\/right @±0.5*aspect@, bottom\/top
-- @±0.5@). Until 2026-09-13 the click test was a CIRCLE around each prim's
-- projected centre with radius @wr@ — and @wr@ comes from
-- @Viewer.PrimGeom.buildHUDObjectDraw@ as @max(sx,sy,sz) * 0.87@, i.e. the
-- bounding-sphere radius of the prim's whole scale box, including the DEPTH
-- axis the screen never shows.
--
-- For a typical AO HUD root — a thin wide plate, scale ~(0.02, 0.5, 0.3) — that
-- radius is @0.435@ HUD units, which is @0.435 * winH@ pixels: at 2160p a disc
-- of radius ~940 px centred on a plate that is only ~1080x648 px. Every click
-- inside that disc but outside the plate toggled the HUD's script. yeuph, voice,
-- 2026-09-13: /"my HUD buttons are working way way outside of the HUD. The whole
-- top right of the screen can trigger the AO being on or off."/
--
-- The replacement is the prim's actual projected RECTANGLE, derived from the
-- SAME model matrix the renderer draws with, so the geometry that decides the
-- hit is the geometry on screen.
--
-- == The pixel space
--
-- The HUD ortho projection maps HUD-x @[-0.5*aspect, 0.5*aspect]@ and HUD-y
-- @[-0.5, 0.5]@ across the client rect, so BOTH axes convert to pixels with the
-- same factor: @winW \/ aspect == winH@. 'hlUnitPx' is that factor. Everything
-- here is in physical client pixels — the same space @WM_LBUTTONDOWN@ delivers
-- and the same space the renderer's bar-snap boundaries live in — so UI scale
-- and DPI need no separate correction beyond reading the engine's current UI
-- scale for the bar strips (which 'hudLayoutIO' does).
--
-- == Rotated prims
--
-- The rectangle is the screen-space axis-aligned bounding box of the prim's
-- ORIENTED scale box: half-extents are @0.5 * (|m00| + |m01| + |m02|)@ and
-- @0.5 * (|m10| + |m11| + |m12|)@ of the row-major HUD model matrix. For an
-- unrotated prim that reduces exactly to the renderer's @soScaleY * 0.5@ /
-- @soScaleZ * 0.5@ half-extents (the HUD remap sends local Y to screen X and
-- local Z to screen Y). For a rotated prim it is the tight AABB of the rotated
-- box — correct, and never larger than the box itself. It is NOT a rotated
-- (oriented) rectangle test: a prim rotated 45 degrees has four corner regions
-- inside its AABB but outside its own quad. That is a far smaller error than
-- the circle it replaces, and the smallest-rectangle rule still prefers a real
-- child button over the root plate.
module Viewer.HudHit
  ( -- * Layout
    HudLayout(..)
  , hudLayout
  , hudLayoutIO
    -- * Rectangles
  , HudRect(..)
  , hudRectContains
  , hudRectArea
  , hudRectDist
  , showHudRect
    -- * Placement (shared with the renderer)
  , hudIsRootPrim
  , hudFindRoot
  , hudFindRootAP
  , hudSnapScreen
  , hudRootDeltas
  , hudPrimRect
    -- * Picking
  , HudCandidate(..)
  , hudPickAt
  ) where

import Data.List (sortOn)
import Data.Word (Word8, Word32)
import qualified Data.Map.Strict as Map
import Linear (V4(..), M44)
import Numeric (showFFloat)

import Viewer.Camera (Vec3)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.PrimGeom (llPcodeAvatar)
import Viewer.Skeleton (isHUDAttachment)
import Renderer.FFI (rendererGetUiScale)
import Viewer.UIFFI (getWorkAreaTop)

-- | Everything the HUD placement math needs about the current frame's window
-- and UI scale. Built once per pick (or once per frame by the renderer) and
-- shared, so the hit test can never drift from the draw.
data HudLayout = HudLayout
  { hlWinW      :: !Float  -- ^ client width, px (>= 1)
  , hlWinH      :: !Float  -- ^ client height, px (>= 1)
  , hlAspect    :: !Float  -- ^ @hlWinW \/ hlWinH@; the HUD ortho half-width is @0.5 * hlAspect@
  , hlUnitPx    :: !Float  -- ^ HUD units -> pixels, BOTH axes (== 'hlWinH')
  , hlTopBarBot :: !Float  -- ^ px y of the bottom of the menu bar + stats strip
  , hlBotBarTop :: !Float  -- ^ px y of the top of the toolbar strip
  , hlGap       :: !Float  -- ^ visual gap left when a HUD snaps to a boundary, px
  , hlSnapPx    :: !Float  -- ^ how close to an edge a HUD root must be to snap, px
  } deriving (Eq, Show)

-- | Pure layout. Mirrors @Viewer.Frame.HudRender@'s bar-strip arithmetic exactly
-- (@Panels.stripHeight@: stats bar 24, toolbar 23, both at @1.5 * uiScale@).
{-# INLINE hudLayout #-}
hudLayout :: Int    -- ^ client width px
          -> Int    -- ^ client height px
          -> Float  -- ^ engine UI scale (@rendererGetUiScale@)
          -> Float  -- ^ work-area top px (@getWorkAreaTop@; menu-bar bottom)
          -> HudLayout
hudLayout winW winH uiScaleRaw workTop =
  let uiScaleEff = 1.5 * uiScaleRaw :: Float
      stripPx b  = fromIntegral (ceiling (b * uiScaleEff) :: Int) :: Float
      winWf      = max 1.0 (fromIntegral winW :: Float)
      winHf      = max 1.0 (fromIntegral winH :: Float)
  in HudLayout
       { hlWinW      = winWf
       , hlWinH      = winHf
       , hlAspect    = winWf / winHf
       , hlUnitPx    = winHf
       , hlTopBarBot = workTop + stripPx 24
       , hlBotBarTop = winHf - stripPx 23
       , hlGap       = 5 * uiScaleEff / 1.5
       , hlSnapPx    = 300
       }

-- | 'hudLayout' with the two engine-side reads done for you. The pick paths use
-- this so their boundaries track the live UI scale instead of the hardcoded 1.5x
-- they carried before (which is exactly why the test drifted from the draw on
-- yeuph's 4K + UI-scaling setup).
{-# INLINE hudLayoutIO #-}
hudLayoutIO :: Int -> Int -> IO HudLayout
hudLayoutIO winW winH = do
  uiScaleRaw <- rendererGetUiScale
  workTop    <- getWorkAreaTop
  pure (hudLayout winW winH (realToFrac uiScaleRaw) workTop)

-- | An axis-aligned screen rectangle in client pixels; @y0@ is the TOP edge
-- (Windows client coordinates grow downward).
data HudRect = HudRect
  { hrX0 :: !Float
  , hrY0 :: !Float
  , hrX1 :: !Float
  , hrY1 :: !Float
  } deriving (Eq, Show)

{-# INLINE hudRectContains #-}
hudRectContains :: HudRect -> (Float, Float) -> Bool
hudRectContains (HudRect x0 y0 x1 y1) (px, py) =
  px >= x0 && px <= x1 && py >= y0 && py <= y1

{-# INLINE hudRectArea #-}
hudRectArea :: HudRect -> Float
hudRectArea (HudRect x0 y0 x1 y1) = max 0 (x1 - x0) * max 0 (y1 - y0)

-- | Distance in px from a point to the rectangle; @0@ when inside.
{-# INLINE hudRectDist #-}
hudRectDist :: HudRect -> (Float, Float) -> Float
hudRectDist (HudRect x0 y0 x1 y1) (px, py) =
  let dx = max 0 (max (x0 - px) (px - x1))
      dy = max 0 (max (y0 - py) (py - y1))
  in sqrt (dx * dx + dy * dy)

-- | @(x0,y0,x1,y1)@ rounded to whole px, for the pick log lines.
{-# INLINE showHudRect #-}
showHudRect :: HudRect -> String
showHudRect (HudRect x0 y0 x1 y1) =
  "(" ++ px x0 ++ "," ++ px y0 ++ "," ++ px x1 ++ "," ++ px y1 ++ ")"
  where px v = showFFloat (Just 0) v ""

-- | A HUD linkset ROOT: HUD attach state AND parented directly to the avatar.
-- State alone does not identify a root — every child of the linkset carries the
-- same attach byte (2026-07-10 HUD-child collapse fix).
{-# INLINE hudIsRootPrim #-}
hudIsRootPrim :: Map.Map Word32 SceneObject -> SceneObject -> Bool
hudIsRootPrim objectsRaw so =
  isHUDAttachment (soState so) &&
    (case Map.lookup (soParentID so) objectsRaw of
       Just p  -> soPCode p == llPcodeAvatar
       Nothing -> True)

-- | The linkset ROOT prim a HUD prim belongs to (depth-capped at 64 against
-- cyclic parent chains from untrusted UDP; returns the prim itself if the walk
-- runs out).
{-# INLINE hudFindRoot #-}
hudFindRoot :: Map.Map Word32 SceneObject -> SceneObject -> SceneObject
hudFindRoot objectsRaw = go (64 :: Int)
  where
    go d so'
      | d <= 0 = so'
      | hudIsRootPrim objectsRaw so' = so'
      | otherwise = case Map.lookup (soParentID so') objectsRaw of
          Just p  -> go (d - 1) p
          Nothing -> so'

-- | Attach-point byte of the linkset root a prim belongs to. This is the key
-- the drag offsets, the lock state and 'hudRootDeltas' are all keyed by.
{-# INLINE hudFindRootAP #-}
hudFindRootAP :: Map.Map Word32 SceneObject -> SceneObject -> Word8
hudFindRootAP objectsRaw so = soState (hudFindRoot objectsRaw so)

-- | Edge-snap for a HUD ROOT: a root sitting within 'hlSnapPx' of a screen edge
-- is pushed flush against that edge (or against the menu\/stats bar at the top
-- and the toolbar at the bottom), leaving 'hlGap' px of air.
{-# INLINE hudSnapScreen #-}
hudSnapScreen :: HudLayout
              -> Float -> Float   -- ^ raw centre px (x, y)
              -> Float -> Float   -- ^ half extents px (w, h)
              -> (Float, Float)
hudSnapScreen hl sx sy halfW halfH =
  let snapPx = hlSnapPx hl
      winWf  = hlWinW hl
      gap    = hlGap hl
      sx' | sx < snapPx                       = halfW + gap
          | sx > winWf - snapPx               = winWf - halfW - gap
          | otherwise                         = sx
      sy' | sy < hlTopBarBot hl + snapPx      = hlTopBarBot hl + halfH + gap
          | sy > hlBotBarTop hl - snapPx      = hlBotBarTop hl - halfH - gap
          | otherwise                         = sy
  in (sx', sy')

-- | Total HUD-space screen delta (user drag offset + edge snap) for every
-- linkset root, keyed by attach point.
--
-- Edge-snap is a LINKSET-level decision, never per-prim: a child that snapped on
-- its own position detached from its parent and landed in the corner behind it
-- (yeuph, 2026-07-10). Compute the delta ONCE per root, then every prim of the
-- linkset rides that same delta.
{-# INLINE hudRootDeltas #-}
hudRootDeltas :: HudLayout
              -> Map.Map Word8 (Float, Float)              -- ^ hudPosOffsets (drag)
              -> Map.Map Word32 SceneObject                -- ^ objectsRaw
              -> [(SceneObject, M44 Float, Vec3, Float)]   -- ^ hudResolved
              -> Map.Map Word8 (Float, Float)
hudRootDeltas hl hudOffsets objectsRaw hudRes = Map.fromList
  [ (soState so, (ddx, ddy))
  | (so, _mm, (wcx, wcy, _), _wr) <- hudRes
  , hudIsRootPrim objectsRaw so
  , let (dpy, dpz) = Map.findWithDefault (0, 0) (soState so) hudOffsets
        rawWcx = wcx + (-dpy); rawWcy = wcy + dpz
        rawSx  = (rawWcx / hlAspect hl + 0.5) * hlWinW hl
        rawSy  = (-rawWcy + 0.5) * hlWinH hl
        halfW  = soScaleY so * 0.5 * hlWinH hl
        halfH  = soScaleZ so * 0.5 * hlWinH hl
        (snSx, snSy) = hudSnapScreen hl rawSx rawSy halfW halfH
        snWcx  = (snSx / hlWinW hl - 0.5) * hlAspect hl
        snWcy  = -(snSy / hlWinH hl - 0.5)
        ddx    = snWcx - wcx
        ddy    = snWcy - wcy ]

-- | The rectangle a HUD prim actually covers on screen, in client px.
--
-- Centre comes from the prim's resolved HUD-space centre plus its linkset's
-- delta (identical to what @translateHudMatrix@ does to the drawn matrix);
-- half-extents come from the model matrix's first two ROWS, which are the
-- screen-x and screen-y components of the three scaled basis vectors. The prim
-- geometry occupies the unit box @[-0.5, 0.5]^3@ scaled by that matrix, so the
-- projected AABB half-extent on each axis is half the sum of the absolute row
-- entries.
{-# INLINE hudPrimRect #-}
hudPrimRect :: HudLayout
            -> (Float, Float)  -- ^ linkset delta (ddx, ddy) in HUD units
            -> M44 Float       -- ^ prim HUD model matrix (pre-delta, row-major)
            -> Vec3            -- ^ prim HUD centre (pre-delta)
            -> HudRect
hudPrimRect hl (ddx, ddy) mm (wcx, wcy, _) =
  let V4 (V4 m00 m01 m02 _) (V4 m10 m11 m12 _) _ _ = mm
      cx    = wcx + ddx
      cy    = wcy + ddy
      sx    = (cx / hlAspect hl + 0.5) * hlWinW hl
      sy    = (-cy + 0.5) * hlWinH hl
      halfW = 0.5 * (abs m00 + abs m01 + abs m02) * hlUnitPx hl
      halfH = 0.5 * (abs m10 + abs m11 + abs m12) * hlUnitPx hl
  in HudRect (sx - halfW) (sy - halfH) (sx + halfW) (sy + halfH)

-- | One HUD prim whose rectangle contains the click.
data HudCandidate = HudCandidate
  { hcObject :: !SceneObject
  , hcMatrix :: !(M44 Float)  -- ^ pre-delta HUD model matrix (what the raycaster wants)
  , hcCenter :: !Vec3         -- ^ pre-delta HUD centre
  , hcRadius :: !Float
  , hcDelta  :: !(Float, Float)  -- ^ linkset delta applied to this prim
  , hcRect   :: !HudRect         -- ^ post-delta screen rectangle, px
  }

-- | The whole HUD pick, one traversal.
--
-- Returns
--
--   1. every prim whose rectangle CONTAINS the click, ordered SMALLEST
--      rectangle first (a child button wins over the root plate it sits on),
--      then nearest in HUD depth, then by LocalID so the order is total; and
--   2. the nearest HUD prim to the click with its distance in px — @Nothing@
--      only when there are no HUD prims at all — for the fall-through log line.
--
-- An empty candidate list is NOT a HUD click: the caller must leave every pick
-- ref alone so the world picker runs exactly as it did before.
{-# INLINE hudPickAt #-}
hudPickAt :: HudLayout
          -> Map.Map Word8 (Float, Float)             -- ^ hudPosOffsets
          -> Map.Map Word32 SceneObject               -- ^ objectsRaw
          -> [(SceneObject, M44 Float, Vec3, Float)]  -- ^ hudResolved
          -> (Float, Float)                           -- ^ click, client px
          -> ([HudCandidate], Maybe (Word32, Float))
hudPickAt hl hudOffsets objectsRaw hudRes click =
  let deltas = hudRootDeltas hl hudOffsets objectsRaw hudRes
      prims  = [ HudCandidate so mm wc wr dd rect
               | (so, mm, wc, wr) <- hudRes
               , soPCode so /= llPcodeAvatar
               , let dd   = Map.findWithDefault (0, 0)
                              (hudFindRootAP objectsRaw so) deltas
                     rect = hudPrimRect hl dd mm wc ]
      hits   = sortOn ordKey [ c | c <- prims, hudRectContains (hcRect c) click ]
      ordKey c = ( hudRectArea (hcRect c)
                 , case hcCenter c of (_, _, z) -> z  -- smaller HUD z = nearer the camera
                 , soLocalID (hcObject c) )
      nearest = case prims of
        [] -> Nothing
        _  -> let scored = [ (hudRectDist (hcRect c) click, soLocalID (hcObject c))
                           | c <- prims ]
                  (d, lid) = minimum scored
              in Just (lid, d)
  in (hits, nearest)
