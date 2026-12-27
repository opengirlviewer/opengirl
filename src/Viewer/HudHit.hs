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
  , hudCorner
  , hudRoots
  , hudPlacesFromMiddle
  , hudRootDeltas
  , hudWayOf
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
import Viewer.Skeleton (attachmentIDFromState, isHUDAttachment)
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
  , hlSnapPx    :: !Float  -- ^ how close the edge of a dragged HUD must come to a boundary to snap, px
  , hlSeenPx    :: !Float  -- ^ a HUD is in the picture when more than this of it shows on every side, px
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
       , hlSnapPx    = 20 * uiScaleEff / 1.5
       , hlSeenPx    = 5 * uiScaleEff / 1.5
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
-- the drag offsets and the lock state are keyed by.
{-# INLINE hudFindRootAP #-}
hudFindRootAP :: Map.Map Word32 SceneObject -> SceneObject -> Word8
hudFindRootAP objectsRaw so = soState (hudFindRoot objectsRaw so)

-- | Where the corner of an attachment point lies, in HUD units from the middle of the window: SL y (to the
-- LEFT) and SL z (up). A HUD's own position counts from there. Argument: the raw State byte.
--
-- Linden's numbers and units (Second Life Viewer, Copyright Linden Research, Inc., LGPL-2.1; commit 7cf7086a):
--
--   * @indra\/newview\/character\/avatar_lad.xml@, the position of the points 31-38 on the joint @mScreen@:
--     31 Center 2 (line 344) and 35 Center (392) @0 0 0@; 32 Top Right (356) @0 -0.5 0.5@; 33 Top (368)
--     @0 0 0.5@; 34 Top Left (380) @0 0.5 0.5@; 36 Bottom Left (404) @0 0.5 -0.5@; 37 Bottom (416) @0 0 -0.5@;
--     38 Bottom Right (428) @0 -0.5 -0.5@. Every rotation is 0.
--   * @indra\/newview\/llvoavatarself.cpp:668-677@: @mScreen@ gets the scale (1, aspect, 1) in every frame, so y
--     counts in halves of the picture's WIDTH and moves with the shape of the window.
--   * @indra\/newview\/llviewerdisplay.cpp:1407@: the HUD camera shows x from -0.5 to 0.5 times the aspect and
--     -0.5 to 0.5 upward: the same box as ours ("Viewer.Frame.HudRender").
--   * That box is the world picture only, and it starts under the menu bar
--     (@skins\/default\/xui\/en\/main_view.xml:19-60@). So a top corner is the lower edge of OUR menu bar + stats
--     strip.
--
-- One difference: a bottom corner is the upper edge of our toolbar. Linden's toolbars lie over the picture and let
-- it through beside their buttons (@main_view.xml:95-103@); ours is a closed strip, and nobody could click a HUD
-- behind it.
{-# INLINE hudCorner #-}
hudCorner :: HudLayout -> Word8 -> (Float, Float)
hudCorner hl st = case attachmentIDFromState st of
  32 -> (right, top)
  33 -> (0, top)
  34 -> (left, top)
  36 -> (left, bottom)
  37 -> (0, bottom)
  38 -> (right, bottom)
  _  -> (0, 0)
  where
    left   = 0.5 * hlAspect hl
    right  = negate left
    top    = 0.5 - hlTopBarBot hl / hlWinH hl
    bottom = 0.5 - hlBotBarTop hl / hlWinH hl

-- | A HUD linkset's root as the scene has it: local id and, in HUD units, centre x, centre y, half width, half height.
type HudRoot = (Word32, (Float, Float, Float, Float))

-- | The roots by the State byte of their attachment point. The last one of the list comes first.
{-# INLINE hudRoots #-}
hudRoots :: Map.Map Word32 SceneObject -> [(SceneObject, M44 Float, Vec3, Float)] -> Map.Map Word8 [HudRoot]
hudRoots objectsRaw hudRes = Map.fromListWith (++)
  [ (soState so, [(soLocalID so, (wcx, wcy, soScaleY so * 0.5, soScaleZ so * 0.5))])
  | (so, _mm, (wcx, wcy, _), _wr) <- hudRes
  , hudIsRootPrim objectsRaw so ]

-- | A HUD root on the screen, px: centre x, centre y, half width, half height.
data HudBox = HudBox !Float !Float !Float !Float

-- | The root on the screen after a way (HUD units, right and up).
hudBoxAt :: HudLayout -> (Float, Float) -> HudRoot -> HudBox
hudBoxAt hl (dx, dy) (_, (wcx, wcy, halfW, halfH)) =
  HudBox (((wcx + dx) / hlAspect hl + 0.5) * hlWinW hl) ((0.5 - (wcy + dy)) * hlWinH hl)
         (halfW * hlUnitPx hl) (halfH * hlUnitPx hl)

-- | Places saved before 2026-12-23 count from the MIDDLE of the window, because every HUD was drawn around it. The
-- same places counted from the corners, for this window: a dragged HUD stays on the pixel where the old program
-- showed it. The old program showed a HUD flush to an edge once its middle was within 300 px of it, so the place that
-- was SHOWN is what counts, not the raw number. (Of several HUDs on one point the last of the list decided.)
-- Points without a HUD on the screen are left out: the size of their HUD is not known.
{-# INLINE hudPlacesFromMiddle #-}
hudPlacesFromMiddle :: HudLayout
                    -> Map.Map Word32 SceneObject                -- ^ objectsRaw
                    -> [(SceneObject, M44 Float, Vec3, Float)]   -- ^ hudResolved
                    -> Map.Map Word8 (Float, Float)              -- ^ counted from the middle
                    -> Map.Map Word8 (Float, Float)
hudPlacesFromMiddle hl objectsRaw hudRes old = Map.intersectionWithKey change old (hudRoots objectsRaw hudRes)
  where
    change st (y, z) rs =
      let (cornerY, cornerZ) = hudCorner hl st
          (pushX, pushY) = case rs of
            []    -> (0, 0)
            r : _ -> let HudBox sx sy halfW halfH = hudBoxAt hl (negate y, z) r
                     in (flush sx halfW 0 (hlWinW hl), flush sy halfH (hlTopBarBot hl) (hlBotBarTop hl))
      in (y - pushX / hlUnitPx hl - cornerY, z - pushY / hlUnitPx hl - cornerZ)
    flush at half lo hi
      | at < lo + 300 = lo + hlGap hl + half - at
      | at > hi - 300 = hi - hlGap hl - half - at
      | otherwise     = 0

-- | Edge-snap of a DRAGGED attachment point. A HUD whose own edge comes within 'hlSnapPx' of a screen edge (at the top
-- the menu\/stats bar, at the bottom the toolbar), or lies beyond it, is pushed flush, leaving 'hlGap' px of air.
-- Answer: the push in px, to the right and down. All HUDs of the point take the same push, so they keep their places
-- beside each other; what is wider or higher than the picture is only kept from leaving it, 'hlSnapPx' of it stay.
--
-- Until 2026-12-23 the MIDDLE of the HUD counted, within 300 px. That was made for HUDs that all began in the middle
-- of the window. From a corner it would take hold at the first pull and throw the HUD against the edge.
hudSnapPush :: HudLayout -> [HudBox] -> (Float, Float)
hudSnapPush hl boxes = ( push 0 (hlWinW hl) [ (x - w, x + w) | HudBox x _ w _ <- boxes ]
                       , push (hlTopBarBot hl) (hlBotBarTop hl) [ (y - h, y + h) | HudBox _ y _ h <- boxes ] )
  where
    push _ _ [] = 0
    push lo hi spans
      | end - begin > hi - lo - 2 * hlGap hl = max (lo + hlSnapPx hl - end) (min 0 (hi - hlSnapPx hl - begin))
      | begin < lo + hlSnapPx hl             = lo + hlGap hl - begin
      | end > hi - hlSnapPx hl               = hi - hlGap hl - end
      | otherwise                            = 0
      where begin = minimum (map fst spans)
            end   = maximum (map snd spans)

-- | Our picture is lower than Linden's, because our bars are closed strips: on the middle points they cut off both
-- ends of it, on a corner point the end away from the corner. A HUD that would lie under a bar there moves just clear
-- of it, but never further than the bar cuts. So what shows in Linden's picture shows in ours, what is cut by the edge
-- there is cut by our bar as much, and what was parked outside the picture stays outside. Px, down.
hudClearOfBars :: HudLayout -> Float -> HudBox -> Float
hudClearOfBars hl cornerZ (HudBox _ y _ h)
  | 2 * h > hlBotBarTop hl - hlTopBarBot hl = 0   -- higher than the picture: there is no place clear of the bars
  | down > 0  = down
  | otherwise = negate up
  where
    -- The upper edge of Linden's picture, px, as seen from the HUD's corner.
    top | cornerZ > 0 = hlTopBarBot hl
        | cornerZ < 0 = hlBotBarTop hl - hlWinH hl
        | otherwise   = 0
    down = min (hlTopBarBot hl - top)               (max 0 (hlTopBarBot hl - (y - h)))
    up   = min (top + hlWinH hl - hlBotBarTop hl)   (max 0 (y + h - hlBotBarTop hl))

-- | The way every HUD goes on the screen (HUD units, right and up), keyed by the local id of its ROOT: the corner of
-- its attachment point, the user's drag of that point, clear of our bars, and the edge snap when the point has a drag.
--
-- * A HUD nobody dragged stands where its maker put it: corner + own position, no snap. The snap would pile up HUDs
--   that sit beside each other in one corner, and pull in what was parked outside the picture on purpose (some HUDs
--   without a face do that).
-- * One answer per linkset, never per prim: a child that snapped on its own position detached from its parent and
--   landed in the corner behind it (yeuph, 2026-07-10). Every prim rides its root's way, once ('hudWayOf').
-- * On a point with several HUDs those a user can see decide about the snap, the parked ones ride along.
{-# INLINE hudRootDeltas #-}
hudRootDeltas :: HudLayout
              -> Map.Map Word8 (Float, Float)              -- ^ hudPosOffsets (drags, counted from the corner)
              -> Map.Map Word32 SceneObject                -- ^ objectsRaw
              -> [(SceneObject, M44 Float, Vec3, Float)]   -- ^ hudResolved
              -> Map.Map Word32 (Float, Float)
hudRootDeltas hl hudOffsets objectsRaw hudRes =
  Map.fromList (concatMap (uncurry ways) (Map.toList (hudRoots objectsRaw hudRes)))
  where
    unit = hlUnitPx hl
    ways st rs =
      let (cornerY, cornerZ) = hudCorner hl st
          standing (dragY, dragZ) =
            [ (lid, (right, up - clear / unit), HudBox x (y + clear) w h)
            | r@(lid, _) <- rs
            , let right = negate (cornerY + dragY)
                  up    = cornerZ + dragZ
                  box@(HudBox x y w h) = hudBoxAt hl (right, up) r
                  clear = hudClearOfBars hl cornerZ box ]
          atRest = standing (0, 0)
          -- More than a touch: the edge of a HUD parked exactly on the border lands on either side of it by rounding.
          px = hlSeenPx hl
          inPicture (HudBox x y w h) =
            x + w > px && x - w < hlWinW hl - px && y + h > hlTopBarBot hl + px && y - h < hlBotBarTop hl - px
      in case Map.lookup st hudOffsets of
           Nothing   -> [ (lid, way) | (lid, way, _) <- atRest ]
           Just drag ->
             let now  = standing drag
                 seen = [ box | ((_, _, rest), (_, _, box)) <- zip atRest now, inPicture rest ]
                 (pushX, pushY) = hudSnapPush hl (if null seen then [ box | (_, _, box) <- now ] else seen)
             in [ (lid, (right + pushX / unit, up - pushY / unit)) | (lid, (right, up), _) <- now ]

-- | The way of a prim: its root's.
{-# INLINE hudWayOf #-}
hudWayOf :: Map.Map Word32 (Float, Float) -> Map.Map Word32 SceneObject -> SceneObject -> (Float, Float)
hudWayOf ways objectsRaw so = Map.findWithDefault (0, 0) (soLocalID (hudFindRoot objectsRaw so)) ways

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
               , let dd   = hudWayOf deltas objectsRaw so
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
