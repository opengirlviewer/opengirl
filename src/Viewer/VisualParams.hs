-- | Visual parameter decoding, driver cascade, and distortion accumulation.
-- Converts the 254-byte U8 array from AvatarAppearance messages into
-- skeleton bone distortions and collision volume morphs.
--
-- The byte decode and the rule for params of one sex are ported from the Second Life viewer
-- (https://github.com/secondlife/viewer, commit 6ecec638): llmath/llquantize.h (U8_to_F32),
-- llappearance/llpolymorph.cpp and llappearance/llpolyskeletaldistortion.cpp (apply),
-- newview/llvoavatar.cpp (updateVisualParams). Copyright (C) 2010, Linden Research, Inc., LGPL 2.1.
module Viewer.VisualParams
  ( AvatarDistortions(..)
  , decodeVisualParams
  , emptyDistortions
  ) where

import Data.Word (Word8)
import Data.List (sortOn)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Vector (Vector)
import qualified Data.Vector as V
import Linear (V3(..))

import Viewer.VisualParamData
import Viewer.Skeleton (defaultSkeleton, JointDef(..), skeletonBoneCount)

-- | Accumulated distortions for one avatar.
-- Indexed by joint index [0..158] for O(1) lookup during per-frame matrix computation.
data AvatarDistortions = AvatarDistortions
  { adScales  :: !(Vector (V3 Float))
    -- ^ Joint index → additive scale delta (add to V3 1 1 1)
  , adOffsets :: !(Vector (V3 Float))
    -- ^ Joint index → additive position offset
  , adHoverSlider :: !Float
    -- ^ Weight of the shape's hover slider (visual param 11001), metres, up is positive. No bone moves with it.
  , adAppearanceHover :: !Float
    -- ^ z of the AppearanceHover block of the same AvatarAppearance, metres. 0 from 'decodeVisualParams' (it is not
    -- a slider); the AvatarAppearance callback fills it in.
  } deriving (Show)

emptyDistortions :: AvatarDistortions
emptyDistortions = AvatarDistortions
  (V.replicate skeletonBoneCount (V3 0 0 0))
  (V.replicate skeletonBoneCount (V3 0 0 0))
  0
  0

-- | Intermediate Map-based accumulation (used only during decodeVisualParams)
data MapDistortions = MapDistortions
  { mdBoneScales  :: !(Map.Map String (V3 Float))
  , mdBoneOffsets :: !(Map.Map String (V3 Float))
  , mdCVScales   :: !(Map.Map String (V3 Float))
  , mdCVOffsets  :: !(Map.Map String (V3 Float))
  }

emptyMapDistortions :: MapDistortions
emptyMapDistortions = MapDistortions Map.empty Map.empty Map.empty Map.empty

-- | Decode a VisualParam U8 array into accumulated distortions.
-- Steps: (1) decode U8→float weight per wire param, (2) apply driver cascade and leave out
-- the params of the other sex, (3) accumulate skeleton + volume morph distortions.
decodeVisualParams :: [Word8] -> AvatarDistortions
decodeVisualParams bytes =
  let wireParams = sortOn vpId wireVisualParams
      -- Pair each wire param with its U8 byte (or default weight if bytes are short)
      paired = zip wireParams (map Just bytes ++ repeat Nothing)
      -- Decode U8 → float weight
      wireWeights = [(vpd, decodeWeight vpd mu8) | (vpd, mu8) <- paired]
      -- If the bytes end before the sex param, its default counts: 0, female
      isMale = or [w > 0.5 | (vpd, w) <- wireWeights, vpId vpd == sexParamId]
      -- Resolve drivers: expand driver params into driven param weights. The sex that counts
      -- is the driven param's own, so the other sex's params are left out after this step.
      allWeights = [ r | r@(vpd, _) <- concatMap resolveParam wireWeights
                       , vpId vpd `notElem` otherSexParams isMale ]
      -- Accumulate into Map-based intermediate form
      mapDist = foldl accumulate emptyMapDistortions allWeights
      hover = case [ w | (vpd, w) <- wireWeights, vpId vpd == hoverParamId ] of
        (w : _) -> w
        []      -> 0
      -- Convert Maps → Vectors indexed by joint index (O(1) lookup during rendering)
  in toVectorDistortions hover mapDist

-- | The shape's hover slider: "Hover", -2 .. 2 m, no bones.
hoverParamId :: Int
hoverParamId = 11001

-- | Decode a U8 byte to a float weight using the param's min/max range.
-- Formula: weight = u8 * (1 / 255) * (max - min) + min, and a weight closer to 0 than one byte
-- step is 0: a slider at 0 is sent as the byte below it. The order of the arithmetic is the
-- reference's, because a weight of exactly one step has to stay.
decodeWeight :: VisualParamDef -> Maybe Word8 -> Float
decodeWeight vpd Nothing  = vpDefW vpd
decodeWeight vpd (Just u)
  | abs w < range * perByte = 0
  | otherwise               = w
  where
    perByte = 1 / 255
    range   = vpMaxW vpd - vpMinW vpd
    w       = fromIntegral u * perByte * range + vpMinW vpd

-- | The param that says the sex: male above 0.5.
sexParamId :: Int
sexParamId = 80

-- | The params with bones or volumes that belong to the other sex (attribute @sex@ in
-- avatar_lad.xml, which the generated table does not carry). For an avatar they count with
-- their default weight. That is 0 for each of them, so leaving them out is the same.
otherSexParams :: Bool -> [Int]
otherSexParams isMale
  | isMale    = [107, 507, 626, 627, 648, 684, 843, 1200, 1201]
  | otherwise = [106, 677, 685, 30879]

-- | Resolve a param into (VisualParamDef, weight) pairs.
-- Non-driver params pass through. Drivers cascade to their driven targets.
resolveParam :: (VisualParamDef, Float) -> [(VisualParamDef, Float)]
resolveParam (vpd, w) = case vpType vpd of
  PTDriver drivens ->
    concatMap (resolveDriven vpd w) drivens
  PTSkeleton _     -> [(vpd, w)]
  PTVolumeMorph _  -> [(vpd, w)]
  _                -> []  -- color, alpha, morph-only don't affect skeleton

-- | Resolve one driven entry from a driver param.
-- Maps driver weight through piecewise linear curve, then looks up the
-- driven param definition to get its skeleton/volume_morph data.
resolveDriven :: VisualParamDef -> Float -> DrivenEntry -> [(VisualParamDef, Float)]
resolveDriven driverDef driverWeight de =
  let drivenId = deParamId de
      mappedWeight = mapDriverWeight driverDef driverWeight de
  in case IM.lookup drivenId drivenParamDefs of
       Just targetDef -> [(targetDef, mappedWeight)]
       Nothing        -> []  -- driven param not skeleton/volume_morph, skip

-- | Map a driver weight to a driven weight using piecewise linear curve.
-- Matches Firestorm's LLDriverParam::getDrivenWeight() exactly.
-- Uses RAW driver weight (not normalized). 5 regions:
--   Region 1: w <= min1        → driven_min (or max if degenerate)
--   Region 2: min1 < w <= max1 → UP slope from driven_min to driven_max
--   Region 3: max1 < w <= max2 → PLATEAU at driven_max
--   Region 4: max2 < w <= min2 → DOWN slope from driven_max to driven_min
--   Region 5: w > min2         → driven_min (or max if degenerate)
-- Note: XML attr min2 → Firestorm mMin2 (down-slope upper bound),
--       XML attr max2 → Firestorm mMax2 (plateau upper bound).
--       Our fields: deMin2 = mMin2, deMax2 = mMax2.
mapDriverWeight :: VisualParamDef -> Float -> DrivenEntry -> Float
mapDriverWeight driverDef w de =
  let drvMin = vpMinW driverDef
      drvMax = vpMaxW driverDef
      -- Driven param's range
      (drivenMin, drivenMax) = case IM.lookup (deParamId de) drivenParamDefs of
        Just d  -> (vpMinW d, vpMaxW d)
        Nothing -> (0, 1)
      -- Firestorm field mapping: mMin1=deMin1, mMax1=deMax1, mMax2=deMax2, mMin2=deMin2
      -- Regions ordered: min1 <= max1 <= max2(deMax2) <= min2(deMin2)
  in case (deMin1 de, deMax1 de, deMin2 de, deMax2 de) of
    (Nothing, Nothing, Nothing, Nothing) ->
      -- No explicit curve — Firestorm defaults: min1=drvMin, max1=drvMax, max2=max1, min2=max1.
      -- This makes Region 2 span the full driver range: a linear remap from
      -- driver [min,max] to driven [min,max]. Equivalent to:
      let t = if drvMax /= drvMin
              then clamp 0 1 ((w - drvMin) / (drvMax - drvMin))
              else 0
      in drivenMin + t * (drivenMax - drivenMin)
    (Just mn1, Just mx1, Just mn2, Just mx2) ->
      -- mn1=mMin1, mx1=mMax1, mn2=mMin2 (down-slope top), mx2=mMax2 (plateau top)
      if w <= mn1
         -- Region 1: below min1. Special case: if min1==max1 AND min1<=driver_min
         -- then driven goes to max (degenerate lower edge = "always on").
         then if mn1 == mx1 && mn1 <= drvMin then drivenMax else drivenMin
         else if w <= mx1
              -- Region 2: UP slope from min1 to max1
              then let t = (w - mn1) / (mx1 - mn1)
                   in drivenMin + t * (drivenMax - drivenMin)
              else if w <= mx2
                   -- Region 3: PLATEAU at driven_max (max1 to max2)
                   then drivenMax
                   else if w <= mn2
                        -- Region 4: DOWN slope from max2 to min2
                        then let t = (w - mx2) / (mn2 - mx2)
                             in drivenMax + t * (drivenMin - drivenMax)
                        -- Region 5: above min2. Special case: if max2>=driver_max
                        -- then driven goes to max.
                        else if mx2 >= drvMax then drivenMax else drivenMin
    _ ->
      -- Partial curve — linear remap fallback
      let t = if drvMax /= drvMin
              then clamp 0 1 ((w - drvMin) / (drvMax - drvMin))
              else 0
      in drivenMin + t * (drivenMax - drivenMin)

clamp :: Float -> Float -> Float -> Float
clamp lo hi x = max lo (min hi x)

-- | Accumulate a param's distortions into the running totals (Map-based intermediate).
accumulate :: MapDistortions -> (VisualParamDef, Float) -> MapDistortions
accumulate ad (vpd, w) = case vpType vpd of
  PTSkeleton bones ->
    let addBone acc bd =
          let s = v3scale w (bdScale bd)
              o = v3scale w (bdOffset bd)
              name = bdBoneName bd
          in acc { mdBoneScales  = Map.insertWith v3add name s (mdBoneScales acc)
                 , mdBoneOffsets = Map.insertWith v3add name o (mdBoneOffsets acc)
                 }
    in foldl addBone ad bones
  PTVolumeMorph morphs ->
    let addMorph acc vm =
          let s = v3scale w (vmScale vm)
              o = v3scale w (vmPos vm)
              name = vmCVName vm
          in acc { mdCVScales  = Map.insertWith v3add name s (mdCVScales acc)
                 , mdCVOffsets = Map.insertWith v3add name o (mdCVOffsets acc)
                 }
    in foldl addMorph ad morphs
  _ -> ad

-- | Convert Map-based distortions → Vector-indexed distortions; the hover slider's weight goes along as it is.
-- Runs once per appearance change (not per frame).
toVectorDistortions :: Float -> MapDistortions -> AvatarDistortions
toVectorDistortions hover md = AvatarDistortions scales offsets hover 0
  where
    zero = V3 0 0 0
    scales = V.generate skeletonBoneCount $ \i ->
      let nm = jdName (defaultSkeleton V.! i)
      in if i >= 133
         then Map.findWithDefault zero nm (mdCVScales md)
         else Map.findWithDefault zero nm (mdBoneScales md)
    offsets = V.generate skeletonBoneCount $ \i ->
      let nm = jdName (defaultSkeleton V.! i)
      in if i >= 133
         then Map.findWithDefault zero nm (mdCVOffsets md)
         else Map.findWithDefault zero nm (mdBoneOffsets md)

v3scale :: Float -> V3 Float -> V3 Float
v3scale s (V3 x y z) = V3 (s*x) (s*y) (s*z)

v3add :: V3 Float -> V3 Float -> V3 Float
v3add (V3 a b c) (V3 x y z) = V3 (a+x) (b+y) (c+z)
