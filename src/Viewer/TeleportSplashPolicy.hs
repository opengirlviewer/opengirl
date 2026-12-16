-- | Pure close decision for the post-present teleport splash handover.
--
-- TPMIN (ledger 11-07 19:02 + 20:57, Envy rulings 1-4 in memory/lanes/lane-ALPHA_TPMIN_DESIGN_2026-11-07.md):
-- the teleport screen now holds for a minimum time and until the arrival area is mostly loaded, then
-- reveals the world. Everything that decides WHEN and WHAT is here, pure and QuickChecked
-- (app/TpMinTimeSelftest.hs); OpenGirl.hs and Splash.hs only feed it clocks, counts and pixels.
-- DEFAULT-ON. @OPENGIRL_TP_MINTIME=0@ = 'teleportSplashDecision' + the old stage table, exactly as before.
module Viewer.TeleportSplashPolicy
  ( TeleportSplashDecision(..)
  , teleportSplashDecision
    -- * TPMIN close rule
  , TpCloseWhy(..)
  , TpScreenDecision(..)
  , tpFloorS, tpCapS, tpObjCeilS
  , tpScreenDecision
  , tpWitness
    -- * Readiness (engine static term, or the cached-arrival route)
  , TpReadyState(..)
  , tpReadyInit
  , tpReadyStep
  , tpStableS
    -- * The loading line's fill
  , tpFillFirstObjects, tpFillMax
  , tpStageRescale
  , tpFill
    -- * Pictures
  , TpFit(..)
  , tpMaxCropF
  , tpPictureFit
  , tpPickNext
    -- * Overlay layout (one function, both draw paths)
  , TpOverlay(..)
  , tpOverlayLayout
  ) where

import Data.Word (Word32)

data TeleportSplashDecision
  = HoldTeleportSplash
  | CloseForPresentedObjects
  | CloseForBoundedFallback
  deriving (Eq, Show)

-- | In production, any presented object closes the splash. The NEGCTL masks
-- only that trigger, proving the same 12-second fallback still bounds handover.
{-# INLINE teleportSplashDecision #-}
teleportSplashDecision :: Bool -> Word32 -> Float -> TeleportSplashDecision
teleportSplashDecision objectTriggerNegctl objectCount waitedSeconds
  | objectCount > 0 && not objectTriggerNegctl = CloseForPresentedObjects
  | waitedSeconds > 12.0                       = CloseForBoundedFallback
  | otherwise                                  = HoldTeleportSplash

-- ================================================================
-- TPMIN close rule
-- ================================================================

data TpCloseWhy = WhySkip | WhyReady | WhyCap | WhyObjCeil
  deriving (Eq, Show)

data TpScreenDecision = TpHold | TpClose !TpCloseWhy
  deriving (Eq, Show)

-- | Seconds from TP START (not from the handover arm). Floor: nothing closes it earlier, the skip hint
-- is not even shown. Cap: with anything to show, the world is revealed by then. Object ceiling (ruling 2):
-- nothing arrived at all = today's 30 s, as a TOTAL, with no extra fallback after it.
tpFloorS, tpCapS, tpObjCeilS :: Float
tpFloorS   = 5
tpCapS     = 20
tpObjCeilS = 30

-- | @tpScreenDecision negctl objs ready skip total@. The NEGCTL masks the ready trigger only, proving the
-- cap and the ceiling still bound the screen. Skip = a key-down after the hint showed (the caller counts
-- only those), honoured from the floor on whether or not anything arrived.
{-# INLINE tpScreenDecision #-}
tpScreenDecision :: Bool -> Word32 -> Bool -> Bool -> Float -> TpScreenDecision
tpScreenDecision negctl objs ready skip total
  | total < tpFloorS                = TpHold
  | skip                            = TpClose WhySkip
  | ready && objs > 0 && not negctl = TpClose WhyReady
  | objs > 0 && total >= tpCapS     = TpClose WhyCap
  | total >= tpObjCeilS             = TpClose WhyObjCeil
  | otherwise                       = TpHold

-- | The one witness line per TP close.
tpWitness :: TpCloseWhy -> Float -> Word32 -> Float -> String
tpWitness why total objs fill =
  "[TP-MIN] why=" ++ whyTag ++ " total=" ++ fixed2 total ++ " objs=" ++ show objs ++ " fill=" ++ fixed2 fill
  where
    whyTag = case why of
      WhySkip    -> "skip"
      WhyReady   -> "ready"
      WhyCap     -> "cap"
      WhyObjCeil -> "objceil"
    fixed2 x = let c = round (x * 100) :: Int
                   (q, r) = abs c `quotRem` 100
               in (if c < 0 then "-" else "") ++ show q ++ "." ++ (if r < 10 then "0" else "") ++ show r

-- ================================================================
-- Readiness: "the arrival area is mostly loaded"
-- ================================================================

-- | Latched readiness for one TP. @trsObjs@ / @trsSince@ = the object count last seen and the TP time it
-- last changed.
data TpReadyState = TpReadyState
  { trsObjs  :: !Word32
  , trsSince :: !Float
  , trsReady :: !Bool
  } deriving (Eq, Show)

tpReadyInit :: TpReadyState
tpReadyInit = TpReadyState 0 0 False

-- | Object count unchanged this long, with no mesh outstanding, counts as ready.
tpStableS :: Float
tpStableS = 1.5

-- | One evaluation: @tpReadyStep total objs static outstanding@. Ready = the engine load window's static
-- term since this TP opened (mesh outstanding 0 twice, fetches not growing, after work was seen), OR the
-- cached-arrival route (ruling 1: a fully cached arrival may never show the window work, so it must not
-- sit the cap): objects present, unchanged for 'tpStableS', nothing outstanding. Latched until the next
-- TP's 'tpReadyInit', so a ready TP stays ready.
{-# INLINE tpReadyStep #-}
tpReadyStep :: Float -> Word32 -> Bool -> Word32 -> TpReadyState -> TpReadyState
tpReadyStep total objs static outstanding st =
  let since' = if objs /= trsObjs st then total else trsSince st
      stable = objs > 0 && outstanding == 0 && total - since' >= tpStableS
  in TpReadyState objs since' (trsReady st || static || stable)

-- ================================================================
-- The loading line's fill
-- ================================================================

-- | The old stage table reached 0.90 at first objects (~5 s), so a hold of up to 20 s would sit near 90 %
-- (Yeuph 09-26: "the bar sits at 47 % for ~90 % of the load"). The stages now end at 0.55; the meshes
-- resolved since the TP fill 0.55 -> 0.97; the close paints 1.00.
tpFillFirstObjects, tpFillMax :: Float
tpFillFirstObjects = 0.55
tpFillMax          = 0.97

-- | Maps a value of the old teleport stage table (first objects = 0.90, settled = 1.00) onto the new
-- one. Monotone, and 1.00 stays 1.00.
tpStageRescale :: Float -> Float
tpStageRescale p
  | p >= 1    = 1
  | p <= 0    = 0
  | otherwise = min tpFillFirstObjects (p * (tpFillFirstObjects / 0.90))

-- | @tpFill total fetched resolved@: the fill once the first objects are in. Resolved fraction of the
-- meshes fetched since the TP; with no fetch at all (a cached arrival) it eases by time from the floor
-- to the cap instead. Never 1.00 (only the close paints that). The caller keeps it monotone (the bar's
-- target only ever takes the max).
tpFill :: Float -> Word32 -> Word32 -> Float
tpFill total fetched resolved =
  tpFillFirstObjects + (tpFillMax - tpFillFirstObjects) * clamp01 frac
  where
    frac | fetched == 0 = (total - tpFloorS) / (tpCapS - tpFloorS)
         | otherwise    = fromIntegral resolved / fromIntegral fetched
    clamp01 x | isNaN x   = 0
              | otherwise = max 0 (min 1 x)

-- ================================================================
-- Pictures (ruling 3)
-- ================================================================

-- | Where the picture goes. COVER: @fitRect@ covers the whole screen, centred (the overhang is cropped).
-- FIT: @fitRect@ lies inside the screen, centred, and @fitBack@ (a cover rect) takes a blurred,
-- darkened copy of the same picture so the bars are never black.
data TpFit = TpFit
  { fitCover :: !Bool
  , fitRect  :: !(Int, Int, Int, Int)
  , fitBack  :: !(Int, Int, Int, Int)
  } deriving (Eq, Show)

-- | COVER crops at most this much of the picture on either axis; more = FIT. (The 1344x768 set crops
-- ~1.6 % on 16:9.)
tpMaxCropF :: Float
tpMaxCropF = 0.06

-- | @tpPictureFit sw sh iw ih@ for a screen of @sw@ x @sh@ and a picture of @iw@ x @ih@.
tpPictureFit :: Int -> Int -> Int -> Int -> TpFit
tpPictureFit sw sh iw ih
  | sw <= 0 || sh <= 0 || iw <= 0 || ih <= 0 = TpFit True screen screen
  | crop <= tpMaxCropF                       = TpFit True cover cover
  | otherwise                                = TpFit False fit cover
  where
    screen = (0, 0, max 0 sw, max 0 sh)
    fsw = fromIntegral sw :: Float
    fsh = fromIntegral sh :: Float
    fiw = fromIntegral iw :: Float
    fih = fromIntegral ih :: Float
    sCover = max (fsw / fiw) (fsh / fih)
    sFit   = min (fsw / fiw) (fsh / fih)
    crop = max (1 - fsw / (fiw * sCover)) (1 - fsh / (fih * sCover))
    cover = centred (max sw (round (fiw * sCover))) (max sh (round (fih * sCover)))
    fit   = centred (max 1 (min sw (round (fiw * sFit)))) (max 1 (min sh (round (fih * sFit))))
    centred w h = ((sw - w) `div` 2, (sh - h) `div` 2, w, h)

-- | Random, no repeat until all @n@ pictures were shown. @bag@ = the indices not yet shown this round
-- (empty = a new round of all @n@), @lastPick@ = the previous TP's picture, @r@ = any random Int.
-- Returns the pick and the bag left. A new round never opens on the picture just shown (n > 1).
tpPickNext :: Int -> Maybe Int -> [Int] -> Int -> (Int, [Int])
tpPickNext n lastPick bag r
  | n <= 0    = (0, [])
  | otherwise = (pick, filter (/= pick) bag0)
  where
    valid = filter (\i -> i >= 0 && i < n) bag
    bag0  = if null valid then [0 .. n - 1] else valid
    cands = case filter (\i -> Just i /= lastPick) bag0 of
              [] -> bag0
              cs -> cs
    pick  = cands !! (r `mod` length cands)

-- ================================================================
-- Overlay layout (Yeuph's approved mock-up, 11-07 20:57)
-- ================================================================

-- | The overlay over the full-screen picture, in client pixels. Corner + bottom edge only: nothing
-- over faces. @ovLine@ = the line's track on the very bottom edge (x, y, w, h); @ovFillW@ = its fill.
-- The text block is right-aligned to @ovRight@: destination name at @ovNameY@ (@ovNamePx@ tall),
-- "teleporting" at @ovSubY@, the skip hint at @ovHintY@ (both @ovSubPx@ tall); @ovShadow@ = the soft
-- shadow's offset. Tops, not baselines; each draw path measures its own text widths.
data TpOverlay = TpOverlay
  { ovLine   :: !(Int, Int, Int, Int)
  , ovFillW  :: !Int
  , ovRight  :: !Int
  , ovNamePx :: !Int
  , ovSubPx  :: !Int
  , ovNameY  :: !Int
  , ovSubY   :: !Int
  , ovHintY  :: !Int
  , ovShadow :: !Int
  } deriving (Eq, Show)

-- | @tpOverlayLayout w h fill@. The line is 5 px at 1080 and scales with the height.
tpOverlayLayout :: Int -> Int -> Float -> TpOverlay
tpOverlayLayout w0 h0 fill =
  TpOverlay
    { ovLine   = (0, h - lineH, w, lineH)
    , ovFillW  = round (fromIntegral w * f)
    , ovRight  = w - margin
    , ovNamePx = namePx
    , ovSubPx  = subPx
    , ovNameY  = nameY
    , ovSubY   = subY
    , ovHintY  = hintY
    , ovShadow = max 1 (round (fh / 540))
    }
  where
    w = max 1 w0
    h = max 1 h0
    fh = fromIntegral h :: Float
    f | isNaN fill = 0
      | otherwise  = max 0 (min 1 fill)
    lineH  = max 2 (round (5 * fh / 1080))
    margin = max 8 (round (fh * 0.035))
    namePx = max 12 (round (fh * 0.030))
    subPx  = max 10 (round (fh * 0.019))
    gap    = max 2 (round (fromIntegral subPx * (0.35 :: Float)))
    hintY  = h - lineH - margin - subPx
    subY   = hintY - gap - subPx
    nameY  = subY - gap `div` 2 - namePx
