-- | Pure invariants shared by HUD dragging, persistence, and rendering.
--
-- Keeping these operations in a dependency-light module makes the move contract
-- directly property-testable: a drag changes only the selected attachment-point
-- offset, a render-space move changes only matrix translation, and every
-- material-relevant TE field participates in the cache key.
module Viewer.HudMove
  ( HudMaterialKey(..)
  , hudMaterialKey
  , hudMatSweep
  , applyHudOffsetDelta
  , translateHudMatrix
  , encodeHudPositions
  , decodeHudPositions
  , hudMoveTargetState
  , hudMoveControlState
  ) where

import Data.Word (Word8)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Linear (M44, V4(..))

import LLPrimitive.TextureEntry (LLTextureEntry(..), teGetFullbright)
import Renderer.Types (MaterialHandle, TextureHandle)

-- Raw State bytes: nibble-swap to HUD attachment points 32 and 33. Shared by
-- the replay fixture and pure moved/unmoved properties.
hudMoveTargetState, hudMoveControlState :: Word8
hudMoveTargetState = 0x02
hudMoveControlState = 0x12

-- | [HUDMATS] The clean-up of the HUD's list of materials (key -> number), asked after every rebuild with the numbers that
-- rebuild draws with. The list only grew until the next teleport: a HUD part whose script keeps changing its colour, or
-- keeps moving its picture (a map that follows you), adds one material per new value, out of the card's one pool.
--
-- Nothing = leave it alone: up to 1,024 materials, or up to twice what is in use. Otherwise (what stays: the ones in use,
-- with their numbers; what is to be freed: all others). So the next clean-up needs at least as many new ones as are in use.
hudMatSweep :: [MaterialHandle] -> Map.Map k MaterialHandle -> Maybe (Map.Map k MaterialHandle, [MaterialHandle])
hudMatSweep used list
  | Map.size list <= 1024 = Nothing
  | Map.size list <= 2 * Set.size inUse = Nothing
  | otherwise = Just (keep, Map.elems loose)
  where
    inUse = Set.fromList used
    (keep, loose) = Map.partition (`Set.member` inUse) list
{-# INLINE hudMatSweep #-}

-- | Complete key for the material state consumed by the HUD shader.
--
-- @teRotation@ is deliberately present. The old tuple omitted it even though
-- the HUD fingerprint tracked it, so two atlas faces that differed only by
-- rotation shared one material/UV transform.
data HudMaterialKey = HudMaterialKey
  !TextureHandle
  !Int !Int !Int !Int
  !Int !Int !Int !Int !Int
  !Int !Int
  deriving (Eq, Ord, Show)

hudMaterialKey :: TextureHandle -> LLTextureEntry -> HudMaterialKey
hudMaterialKey texH te =
  let q x = round (x * 1000) :: Int
      fb = if teGetFullbright te then 1 else 0
  in HudMaterialKey texH
       (q (teColorR te)) (q (teColorG te)) (q (teColorB te)) (q (teColorA te))
       (q (teScaleS te)) (q (teScaleT te))
       (q (teOffsetS te)) (q (teOffsetT te)) (q (teRotation te))
       fb (q (teGlow te))

-- | Apply one mouse-derived delta to exactly one raw attachment-state key.
applyHudOffsetDelta
  :: Word8 -> (Float, Float) -> Map.Map Word8 (Float, Float)
  -> Map.Map Word8 (Float, Float)
applyHudOffsetDelta ap (dpy, dpz) offsets =
  let (opy, opz) = Map.findWithDefault (0, 0) ap offsets
  in Map.insert ap (opy + dpy, opz + dpz) offsets

-- | Add a screen-space translation to a row-major 'M44'. The 3x3 basis,
-- depth translation, and affine row are copied bit-for-bit.
translateHudMatrix :: (Float, Float) -> M44 Float -> M44 Float
translateHudMatrix (ddx, ddy)
  (V4 (V4 a0 b0 c0 tx) (V4 a1 b1 c1 ty)
      (V4 a2 b2 c2 tz) (V4 a3 b3 c3 a33)) =
  V4 (V4 a0 b0 c0 (tx + ddx))
     (V4 a1 b1 c1 (ty + ddy))
     (V4 a2 b2 c2 tz)
     (V4 a3 b3 c3 a33)

-- | Canonical on-disk form used by @hud_positions.json@ (historic name; the
-- file is line-oriented text). 'show'/'reads' round-trips finite Float values.
encodeHudPositions :: Map.Map Word8 (Float, Float) -> String
encodeHudPositions = unlines . map one . Map.toList
  where
    one (ap, (y, z)) =
      show (fromIntegral ap :: Int) ++ " " ++ show y ++ " " ++ show z

-- | Total, fail-closed parser for persisted HUD positions. Malformed or
-- non-finite rows are ignored instead of throwing from a partial 'read' or
-- introducing NaN/Infinity into model matrices.
decodeHudPositions :: String -> Map.Map Word8 (Float, Float)
decodeHudPositions = Map.fromList . foldr step [] . lines
  where
    step ln acc = maybe acc (: acc) (parseLine ln)
    parseLine ln = case words ln of
      [apStr, yStr, zStr] -> do
        ap <- readExact apStr :: Maybe Int
        y  <- readExact yStr  :: Maybe Float
        z  <- readExact zStr  :: Maybe Float
        if ap >= 0 && ap <= 255 && finite y && finite z
          then Just (fromIntegral ap, (y, z))
          else Nothing
      _ -> Nothing
    readExact s = case reads s of
      [(v, "")] -> Just v
      _          -> Nothing
    finite x = not (isNaN x || isInfinite x)
