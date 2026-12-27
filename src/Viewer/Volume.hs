-- | Volume tessellation — Haskell replacement of llvolume.cpp core.
-- Generates parametric prim geometry from VolumeParams using the
-- profile × path sweep algorithm.
--
-- Face ordering matches SL's TE numbering:
--   LINE path: [PATH_BEGIN cap, side0, side1, ..., sideN, PATH_END cap]
--   SQUARE profile (box):  6 faces = top cap + 4 sides + bottom cap
--   EQUILATERAL (prism):   5 faces = top cap + 3 sides + bottom cap
--   CIRCLE (cylinder):     3 faces = top cap + 1 side  + bottom cap
--   HALF_CIRCLE:           3 faces = top cap + 1 side  + bottom cap
module Viewer.Volume
  ( VolumeMesh(..)
  , generateVolume
  , primDetail
  , generatePrim
  , primTangentsEnabled
  , withSweepTangents   -- [PRIMTAN-CPP] the Haskell reference, kept ONLY for Materials.hs's oracle
  , dequantizeParams
  , DequantizedParams(..)
  -- [LAMPPROBE 2026-08-18] diagnostic exports — the per-step path frame, so a
  -- probe can dump ppQuat / pathLocalZ around the sweep and test the owner's
  -- "one quadrant's frame is discontinuous" hypothesis directly.
  , PathPt(..)
  , generateCirclePath
  , generateLinePath
  , pathLocalZ
  ) where

import Data.Bits ((.&.))
import Data.Word (Word8, Word16)
import Data.List (foldl')
import qualified Data.Vector as V   -- VOLGEN-FAST (rung 14): O(1) indexing in 'sweep'
import qualified Data.Vector.Storable as VS
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Renderer.Types (PBRVertex(..))
import Viewer.MeshDecode (computeTangents)
import Viewer.SceneTypes (VolumeParams(..))

-- | Prim UV stretch fix, stages 1+2 (DEFAULT ON; OPENGIRL_PRIM_UV_SCALE=0
-- opts out to the legacy wrap-around behavior). Stage 1 = the LL ×4/×3
-- profile tex-coord scale so each flat side spans a full 0..1. Stage 2
-- (2026-06-11, yeuph's flag-prim annotations) = per-side outer vertex
-- doubling + per-face begin_stex rebase, so every side samples the SAME
-- 0..1 window and TE offsets / fractional repeats / rotation behave
-- identically on every side — the missing piece that regressed a picture
-- face when stage 1 shipped alone (parked 2026-06-10, now complete).
{-# NOINLINE primUvScaleEnabled #-}
primUvScaleEnabled :: Bool
primUvScaleEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PRIM_UV_SCALE"
  pure $! mv /= Just "0"

-- | Real per-vertex prim tangents (lane-MAT PRIMTAN, 2026-10-17; DEFAULT ON;
-- OPENGIRL_PRIM_TANGENTS=0 opts out to the old constant T=(1,0,0,1), which is
-- also the fix oracle's NEG arm). With the constant, a normal map on a prim
-- bent the normal along object +X whatever the face's texture direction was,
-- and on the +-X sides T was parallel to N. See 'withSweepTangents'.
-- [PRIMTAN-CPP] The tangents are now filled in C++ at buffer creation
-- (Materials.hs createPrimBuffers -> engine/prim_tangents.cpp); 'sweep'
-- returns the constant T plus 'vmCapRange', and this flag gates the C++ call.
{-# NOINLINE primTangentsEnabled #-}
primTangentsEnabled :: Bool
primTangentsEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PRIM_TANGENTS"
  pure $! mv /= Just "0"

-- ================================================================
-- Types
-- ================================================================

data VolumeMesh = VolumeMesh
  { vmVertices   :: ![PBRVertex]
  , vmIndices    :: ![Word16]
  , vmFaceRanges :: ![(Int, Int)]  -- ^ (startIndex, indexCount) per TE face
  , vmCapRange   :: !(Int, Int)
    -- ^ [PRIMTAN-CPP] vertex range [capLo, capHi) of the two cap blocks, whose
    -- normals point out of the solid; every other vertex is side-type. Input to
    -- the C++ tangent fill. 'vmVertices' carries the constant T = (1,0,0,1).
  } deriving (Show)

-- | Profile point: (x, y, t) where x,y are 2D position, t is parametric [0,1].
type ProfilePt = (Float, Float, Float)

-- | Path point: position, rotation quaternion (x,y,z,w), scale (x,y), texT.
data PathPt = PathPt
  { ppPos   :: !(Float, Float, Float)
  , ppQuat  :: !(Float, Float, Float, Float)  -- ^ (qx, qy, qz, qw)
  , ppScale :: !(Float, Float)
  , ppTexT  :: !Float
  } deriving (Show)

-- | Dequantized volume parameters (all floats).
data DequantizedParams = DequantizedParams
  { dpPathCurve        :: !Word8
  , dpProfileCurve     :: !Word8   -- ^ lower nibble only
  , dpHoleType         :: !Word8   -- ^ upper nibble of profile curve
  , dpPathBegin        :: !Float   -- ^ [0, 1]
  , dpPathEnd          :: !Float   -- ^ [0, 1]
  , dpPathScaleX       :: !Float   -- ^ [0, 2]
  , dpPathScaleY       :: !Float   -- ^ [0, 2]
  , dpPathShearX       :: !Float
  , dpPathShearY       :: !Float
  , dpPathTwist        :: !Float   -- ^ [-1.28, 1.27]
  , dpPathTwistBegin   :: !Float
  , dpPathRadiusOffset :: !Float
  , dpPathTaperX       :: !Float
  , dpPathTaperY       :: !Float
  , dpPathRevolutions  :: !Float   -- ^ [1, 4]
  , dpPathSkew         :: !Float
  , dpProfileBegin     :: !Float   -- ^ [0, 1]
  , dpProfileEnd       :: !Float   -- ^ [0, 1]
  , dpProfileHollow    :: !Float   -- ^ [0, 1]
  } deriving (Show)

-- | Face descriptor: how the profile maps to TE faces.
data FaceDesc
  = FdCapTop              -- ^ Cap at path end (top of extrusion, z=+0.5)
  | FdCapBottom           -- ^ Cap at path begin (bottom of extrusion, z=-0.5)
  | FdSide !Int !Int      -- ^ Side strip: (beginS, numS) profile point range
  | FdInnerSide !Int !Int -- ^ Inner side (hollow): (beginS, numS)
  deriving (Show)

-- | Profile generation result.
data ProfileResult = ProfileResult
  { prPoints    :: ![ProfilePt]
  , prSideFaces :: ![FaceDesc]  -- ^ Side face descriptors (no caps)
  , prEdgeFaces :: ![FaceDesc]  -- ^ Profile edge cap faces (PROFILE_END, PROFILE_BEGIN)
  , prOpen      :: !Bool        -- ^ Profile is open (has cut)
  , prHasHollow :: !Bool
  , prOuterCount :: !Int        -- ^ Number of outer profile points
  , prInnerCount :: !Int        -- ^ Number of inner (hollow) profile points
  , prProfileType :: !Word8     -- ^ Profile type (for cap generation)
  } deriving (Show)

-- ================================================================
-- Constants matching llvolume.h
-- ================================================================

-- Profile types (lower nibble of profileCurve)
pattern PROFILE_CIRCLE, PROFILE_SQUARE, PROFILE_EQUILATERAL, PROFILE_HALF_CIRCLE :: Word8
pattern PROFILE_CIRCLE       = 0
pattern PROFILE_SQUARE       = 1
pattern PROFILE_EQUILATERAL  = 3
pattern PROFILE_HALF_CIRCLE  = 5

-- Path types
pattern PATH_LINE, PATH_CIRCLE :: Word8
pattern PATH_LINE   = 0x10
pattern PATH_CIRCLE = 0x20

-- | Table of radius scale factors by side count.
tableScale :: Int -> Float
tableScale n = case min (max n 0) 7 of
  0 -> 1; 1 -> 1; 2 -> 1; 3 -> 0.5
  4 -> 0.707107; 5 -> 0.53; 6 -> 0.525; _ -> 0.5

-- ================================================================
-- Dequantization: wire values -> floats
-- ================================================================

-- | Convert raw wire VolumeParams to dequantized floats.
dequantizeParams :: VolumeParams -> DequantizedParams
dequantizeParams vp = DequantizedParams
  { dpPathCurve        = vpPathCurve vp .&. 0x7F  -- strip flexible flag
  , dpProfileCurve     = vpProfileCurve vp .&. 0x0F
  , dpHoleType         = vpProfileCurve vp .&. 0xF0
  , dpPathBegin        = fromIntegral (vpPathBegin vp) * 0.00002
  , dpPathEnd          = 1.0 - fromIntegral (vpPathEnd vp) * 0.00002
  , dpPathScaleX       = fromIntegral (200 - fromIntegral (vpPathScaleX vp) :: Int) * 0.01
  , dpPathScaleY       = fromIntegral (200 - fromIntegral (vpPathScaleY vp) :: Int) * 0.01
  , dpPathShearX       = toS8 (vpPathShearX vp) * 0.01
  , dpPathShearY       = toS8 (vpPathShearY vp) * 0.01
  , dpPathTwist        = toS8 (vpPathTwist vp) * 0.01
  , dpPathTwistBegin   = toS8 (vpPathTwistBegin vp) * 0.01
  , dpPathRadiusOffset = toS8 (vpPathRadiusOffset vp) * 0.01
  , dpPathTaperX       = toS8 (vpPathTaperX vp) * 0.01
  , dpPathTaperY       = toS8 (vpPathTaperY vp) * 0.01
  , dpPathRevolutions  = fromIntegral (vpPathRevolutions vp) * 0.015 + 1.0
  , dpPathSkew         = toS8 (vpPathSkew vp) * 0.01
  , dpProfileBegin     = fromIntegral (vpProfileBegin vp) * 0.00002
  , dpProfileEnd       = 1.0 - fromIntegral (vpProfileEnd vp) * 0.00002
  , dpProfileHollow    = fromIntegral (vpProfileHollow vp) * 0.00002
  }
  where
    toS8 :: Int -> Float
    toS8 x = fromIntegral (if x > 127 then x - 256 else x)

-- ================================================================
-- Profile Generation (2D cross-section)
-- ================================================================

-- | Generate the N-gon profile points.
-- offset is in turns (e.g. -0.375 for square), angScale is sweep fraction.
genNGon :: Int -> Float -> Float -> Float -> Float -> [ProfilePt]
genNGon sides offset angScale begin end =
  let totalSides = round (fromIntegral sides / angScale) :: Int
      scale = tableScale totalSides
      step = 1.0 / fromIntegral sides
      -- Integer step positions within [begin, end]
      allSteps = takeWhile (\t -> t <= end + 1e-7)
                   $ dropWhile (\t -> t < begin - 1e-7)
                   $ map (\i -> fromIntegral i * step) [0 .. sides]
      -- Add fractional begin if not on a step boundary
      firstStep = if null allSteps then begin
                  else head allSteps
      beginPts = if abs (begin - firstStep) > 1e-5
                 then [mkPt scale offset angScale begin]
                 else []
      -- Add fractional end if not on a step boundary
      lastStep = if null allSteps then end
                 else last allSteps
      endPts = if abs (end - lastStep) > 1e-5
               then [mkPt scale offset angScale end]
               else []
      stepPts = map (mkPt scale offset angScale) allSteps
      result = beginPts ++ stepPts ++ endPts
  -- C++ always produces at least begin+end points.
  -- When the cut range is narrower than one step, no quantized steps
  -- fall inside [begin,end] and all three lists can be empty.
  -- Guarantee at least 2 points (begin, end) for valid geometry.
  in if null result
     then [mkPt scale offset angScale begin, mkPt scale offset angScale end]
     else if length result == 1 && abs (end - begin) > 1e-7
          then result ++ [mkPt scale offset angScale end]
          else result

mkPt :: Float -> Float -> Float -> Float -> ProfilePt
mkPt scale offset angScale t =
  let ang = 2 * pi * (t * angScale + offset)
  in (cos ang * scale, sin ang * scale, t)

-- | Number of sides for a circle profile at given detail level.
-- C++: MIN_DETAIL_FACES (6) * detail
circleSides :: Int -> Int
circleSides detail = max 3 (detail * 6)

-- | Generate 2D profile with face structure for the given profile type.
-- Returns profile points and face descriptors matching SL's TE numbering.
generateProfile :: DequantizedParams -> Int -> Bool -> ProfileResult
generateProfile dp detail pathOpen =
  let profType = dpProfileCurve dp
      begin    = dpProfileBegin dp
      end      = dpProfileEnd dp
      hollow   = dpProfileHollow dp
      hasHollow = hollow > 0.001
      -- Is profile open (cut)?
      -- For HALF_CIRCLE: C++ genNGon sets mOpen based on (end-begin)*0.5 < 0.99,
      -- but generate() overrides to mOpen=false for full sphere (!hollow, end-begin >= 1).
      isOpen = case profType of
        PROFILE_SQUARE      -> (end - begin) < 0.99
        PROFILE_EQUILATERAL -> (end - begin) < 0.99
        PROFILE_CIRCLE      -> (end - begin) < 0.99
        PROFILE_HALF_CIRCLE -> (end - begin) < 0.99
        _                   -> (end - begin) < 0.99
  in case profType of
    PROFILE_SQUARE ->
      -- STRETCH FIX stage 1 (2026-06-10, attack-plan R1): LL scales the square
      -- profile's stored tex-coord (the point's t) by ×4 so EACH SIDE of the box
      -- spans a full 0..1 of the texture (llvolume.cpp genNGon square path).
      -- Without it every box side rendered a quarter-strip of the texture
      -- magnified 4× and wrapping around the prim — THE long-standing
      -- picture-frame/sign/brick stretch bug. Angle math is untouched (mkPt
      -- consumed raw t already); hollow inner points derive from these and
      -- inherit the scale; beginStex (floor of the first scaled t) keeps cut
      -- prims anchored per LL parity. Stage 2 (corner-vertex duplication for
      -- fractional TE repeats/rotation parity) is a follow-up — under REPEAT
      -- sampling with integer/identity repeats, stage 1 is pixel-exact.
      -- 2026-06-10 PARKED (yeuph-verified regression): stage 1 alone broke a
      -- previously-correct picture face (TE offsets / fractional repeats need
      -- stage 2's per-face corner duplication first). Opt-IN via
      -- OPENGIRL_PRIM_UV_SCALE=1 until stage 2 lands; default = old behavior.
      let scaleT4 (x, y, t) = if primUvScaleEnabled then (x, y, t * 4) else (x, y, t)
          outer = map scaleT4 (genNGon 4 (-0.375) 1.0 begin end)
          nOuter = length outer
          nSides = 4 :: Int
          -- C++ uses face_num starting from 0, incrementing for each visible edge
          numVisibleEdges = floor (end * fromIntegral nSides + 0.999) - floor (begin * fromIntegral nSides) :: Int
          sideFaces = [ FdSide j 2 | j <- [0 .. numVisibleEdges - 1] ]
          inner = if hasHollow then hollowSquare outer hollow else []
          innerFace = if hasHollow then [FdInnerSide nOuter (length inner)] else []
          (edgePts, edgeCaps) = profileEdgeCaps isOpen hasHollow nOuter (length inner) outer
          pts = outer ++ inner ++ edgePts
      in ProfileResult pts (sideFaces ++ innerFace) edgeCaps isOpen hasHollow nOuter (length inner) PROFILE_SQUARE

    PROFILE_EQUILATERAL ->
      -- STRETCH FIX stage 1: equilateral-triangle profiles scale t ×3 (one full
      -- texture per side) — same LL parity as the ×4 square case above.
      let scaleT3 (x, y, t) = if primUvScaleEnabled then (x, y, t * 3) else (x, y, t)
          outer = map scaleT3 (genNGon 3 0 1.0 begin end)
          nOuter = length outer
          nSides = 3 :: Int
          numVisibleEdges = floor (end * fromIntegral nSides + 0.999) - floor (begin * fromIntegral nSides) :: Int
          sideFaces = [ FdSide j 2 | j <- [0 .. numVisibleEdges - 1] ]
          inner = if hasHollow then hollowProfile outer (hollow / 2.0) else []
          innerFace = if hasHollow then [FdInnerSide nOuter (length inner)] else []
          (edgePts, edgeCaps) = profileEdgeCaps isOpen hasHollow nOuter (length inner) outer
          pts = outer ++ inner ++ edgePts
      in ProfileResult pts (sideFaces ++ innerFace) edgeCaps isOpen hasHollow nOuter (length inner) PROFILE_EQUILATERAL

    PROFILE_CIRCLE ->
      let sides = circleSides detail
          outer = genNGon sides 0 1.0 begin end
          nOuter = length outer
          sideFace = [FdSide 0 nOuter]   -- all outer points; the centre of a cut profile is not one of them
          inner = if hasHollow then hollowProfile outer hollow else []
          innerFace = if hasHollow then [FdInnerSide nOuter (length inner)] else []
          (edgePts, edgeCaps) = profileEdgeCaps isOpen hasHollow nOuter (length inner) outer
          pts = outer ++ inner ++ edgePts
      in ProfileResult pts (sideFace ++ innerFace) edgeCaps isOpen hasHollow nOuter (length inner) PROFILE_CIRCLE

    PROFILE_HALF_CIRCLE ->
      let sides = circleSides detail
          halfSides = max 2 (sides `div` 2)
          outer = genNGon halfSides 0.5 0.5 begin end
          nOuter = length outer
          sideFace = [FdSide 0 nOuter]
          inner = if hasHollow then hollowProfile outer hollow else []
          innerFace = if hasHollow then [FdInnerSide nOuter (length inner)] else []
          (edgePts, edgeCaps) = profileEdgeCaps isOpen hasHollow nOuter (length inner) outer
          pts = outer ++ inner ++ edgePts
      in ProfileResult pts (sideFace ++ innerFace) edgeCaps isOpen hasHollow nOuter (length inner) PROFILE_HALF_CIRCLE

    _ -> -- fallback to square
      let outer = genNGon 4 (-0.375) 1.0 begin end
          nOuter = length outer
          sideFaces = [FdSide (i * 1) 2 | i <- [0..3]]
          pts = outer
      in ProfileResult pts sideFaces [] isOpen hasHollow nOuter 0 PROFILE_SQUARE

-- | Generate extra profile points and face descriptors for cut profile edges.
-- When a profile is open (cut), C++ adds PROFILE_BEGIN and PROFILE_END faces
-- at the cut edges. These are thin side faces spanning the path.
--
-- For non-hollow: center point (0,0,0) + copy of first outer point appended.
--   PROFILE_END: last outer → center
--   PROFILE_BEGIN: center → outer0 copy
--
-- For hollow: copy of first outer point appended.
--   PROFILE_END: last outer → first inner (already adjacent)
--   PROFILE_BEGIN: last inner → outer0 copy
profileEdgeCaps :: Bool -> Bool -> Int -> Int -> [ProfilePt] -> ([ProfilePt], [FaceDesc])
profileEdgeCaps isOpen hasHollow nOuter nInner outerPts
  | not isOpen      = ([], [])
  | null outerPts   = ([], [])  -- degenerate: no outer points to cap
  | hasHollow  =
      let nTotal = nOuter + nInner
          -- PROFILE_END: last outer to first inner (indices nOuter-1, nOuter)
          profEnd = FdSide (nOuter - 1) 2
          -- PROFILE_BEGIN: last inner to first outer (copy appended at nTotal)
          outer0Copy = [head outerPts]
          profBegin = FdSide (nTotal - 1) 2
      in (outer0Copy, [profEnd, profBegin])
  | otherwise  =
      let -- Center point at profile origin
          center = (0 :: Float, 0 :: Float, 0 :: Float)
          -- Append center at index nOuter, then copy of outer[0] at nOuter+1
          outer0Copy = head outerPts
          -- PROFILE_END: last outer (nOuter-1) to center (nOuter)
          profEnd = FdSide (nOuter - 1) 2
          -- PROFILE_BEGIN: center (nOuter) to outer0 copy (nOuter+1)
          profBegin = FdSide nOuter 2
      in ([center, outer0Copy], [profEnd, profBegin])

-- | Scale profile inward for hollow (square-to-square).
-- Inner profile is reversed for correct winding.
hollowSquare :: [ProfilePt] -> Float -> [ProfilePt]
hollowSquare outer hollow =
  reverse [(x * hollow, y * hollow, t) | (x, y, t) <- outer]

-- | Scale profile inward for hollow (general).
hollowProfile :: [ProfilePt] -> Float -> [ProfilePt]
hollowProfile outer hollow =
  reverse [(x * hollow, y * hollow, t) | (x, y, t) <- outer]

-- ================================================================
-- Path Generation
-- ================================================================

-- | Compute number of path steps for LINE path.
linePathSteps :: DequantizedParams -> Int
linePathSteps dp =
  let twistDelta = abs (dpPathTwistBegin dp - dpPathTwist dp)
  in max 2 (floor (twistDelta * 3.5 * 1.5) + 2)

-- | Generate LINE path points (extrusion along Z).
generateLinePath :: DequantizedParams -> [PathPt]
generateLinePath dp =
  let np = linePathSteps dp
      begin = dpPathBegin dp
      end   = dpPathEnd dp
      scaleX = dpPathScaleX dp
      scaleY = dpPathScaleY dp
      beginScaleX = if scaleX > 1.0 then 2.0 - scaleX else 1.0
      endScaleX   = if scaleX < 1.0 then scaleX       else 1.0
      beginScaleY = if scaleY > 1.0 then 2.0 - scaleY else 1.0
      endScaleY   = if scaleY < 1.0 then scaleY       else 1.0
      shearX = dpPathShearX dp
      shearY = dpPathShearY dp
      twistBegin = dpPathTwistBegin dp * pi
      twistEnd   = dpPathTwist dp * pi
  in [ let frac = fromIntegral i / fromIntegral (np - 1)
           t = lerp begin end frac
           px = lerp 0 shearX t
           py = lerp 0 shearY t
           pz = t - 0.5
           angle = lerp twistBegin twistEnd t
           qx = 0; qy = 0
           qz = sin (angle / 2)
           qw = cos (angle / 2)
           sx = lerp beginScaleX endScaleX t
           sy = lerp beginScaleY endScaleY t
           taperX = dpPathTaperX dp
           taperY = dpPathTaperY dp
           taperScaleX = 1.0 - t * taperX
           taperScaleY = 1.0 - t * taperY
       in PathPt
            { ppPos   = (px, py, pz)
            , ppQuat  = (qx, qy, qz, qw)
            , ppScale = (sx * taperScaleX, sy * taperScaleY)
            , ppTexT  = t
            }
     | i <- [0 .. np - 1]
     ]

-- | Hamilton quaternion product (x,y,z,w) convention.
quatMul :: (Float,Float,Float,Float) -> (Float,Float,Float,Float) -> (Float,Float,Float,Float)
quatMul (x1,y1,z1,w1) (x2,y2,z2,w2) =
  ( w1*x2 + x1*w2 + y1*z2 - z1*y2
  , w1*y2 - x1*z2 + y1*w2 + z1*x2
  , w1*z2 + x1*y2 - y1*x2 + z1*w2
  , w1*w2 - x1*x2 - y1*y2 - z1*z2
  )

-- | Generate CIRCLE path points (torus, sphere, tube paths).
-- Returns (path points, pathOpen).
generateCirclePath :: DequantizedParams -> Int -> ([PathPt], Bool)
generateCirclePath dp detail =
  let revolutions = dpPathRevolutions dp
      skew        = dpPathSkew dp
      skew_mag    = abs skew
      scaleX      = dpPathScaleX dp
      scaleY      = dpPathScaleY dp
      hole_x      = scaleX * (1.0 - skew_mag)
      hole_y      = scaleY

      -- Taper
      taperX      = dpPathTaperX dp
      taperY      = dpPathTaperY dp
      taper_x_end_raw = 1.0 - taperX
      taper_y_end_raw = 1.0 - taperY
      (taper_x_begin, taper_x_end) =
        if taper_x_end_raw > 1.0 then (2.0 - taper_x_end_raw, 1.0)
        else (1.0, taper_x_end_raw)
      (taper_y_begin, taper_y_end) =
        if taper_y_end_raw > 1.0 then (2.0 - taper_y_end_raw, 1.0)
        else (1.0, taper_y_end_raw)

      -- Radius
      sides = circlePathSides dp detail
      radius_start_base = if sides < 8 then tableScale sides else 0.5
      radius_start_hole = radius_start_base * (1.0 - hole_y)
      radius_offset = dpPathRadiusOffset dp
      (radius_start, radius_end) =
        if radius_offset < 0
        then (radius_start_hole * (1.0 + radius_offset), radius_start_hole)
        else (radius_start_hole, radius_start_hole * (1.0 - radius_offset))

      -- Path open?
      begin = dpPathBegin dp
      end   = dpPathEnd dp
      pathOpen = (end - begin < 1.0)
              || skew_mag > 0.001
              || abs (taper_x_end - taper_x_begin) > 0.001
              || abs (taper_y_end - taper_y_begin) > 0.001
              || abs (radius_end - radius_start) > 0.001

      -- Twist
      twist_begin = dpPathTwistBegin dp
      twist_end   = dpPathTwist dp

      -- Shear
      shearX = dpPathShearX dp
      shearY = dpPathShearY dp

      step = 1.0 / fromIntegral sides

      -- Make one path point at parameter t
      mkPathPt t =
        let ang = 2.0 * pi * revolutions * t
            radius = lerp radius_start radius_end t
            c = cos ang * radius
            s = sin ang * radius
            px = lerp 0 shearX s + lerp (-skew) skew t * 0.5
            py = c + lerp 0 shearY s
            pz = s
            -- Twist quaternion (around Z)
            twistAngle = lerp twist_begin twist_end t * 2.0 * pi - pi
            twistQ = (0, 0, sin (twistAngle / 2), cos (twistAngle / 2))
            -- Path angle quaternion (around X)
            angQ = (sin (ang / 2), 0, 0, cos (ang / 2))
            -- Twist the slice in its own plane first, then turn it around the ring.
            -- quatMul is the Hamilton product: the right-hand side acts first.
            (qx, qy, qz, qw) = quatMul angQ twistQ
            -- Scale with taper
            sx = hole_x * lerp taper_x_begin taper_x_end t
            sy = hole_y * lerp taper_y_begin taper_y_end t
        in PathPt { ppPos = (px, py, pz), ppQuat = (qx, qy, qz, qw)
                  , ppScale = (sx, sy), ppTexT = t }

      -- Begin point
      beginPt = [mkPathPt begin]

      -- Quantized interior points
      t_after_begin = begin + step
      t_snapped = fromIntegral (floor (t_after_begin * fromIntegral sides) :: Int)
                / fromIntegral sides
      interiorPts = takeWhile (\pp -> ppTexT pp < end - 1e-7)
                  $ map mkPathPt
                  $ takeWhile (< end)
                  $ iterate (+ step) t_snapped

      -- End point
      endPt = [mkPathPt end]

      pts = beginPt ++ interiorPts ++ endPt
  in (pts, pathOpen)

-- | Number of sides for a CIRCLE path at given detail level.
circlePathSides :: DequantizedParams -> Int -> Int
circlePathSides dp detail =
  let twistMag = abs (dpPathTwistBegin dp - dpPathTwist dp)
      revs     = dpPathRevolutions dp
      sides    = floor (fromIntegral (floor (6 * fromIntegral detail + twistMag * 3.5 * (fromIntegral detail - 0.5) :: Float) :: Int) * revs :: Float)
  in max 1 sides

-- ================================================================
-- Sweep: Profile x Path -> Mesh (per-face index generation)
-- ================================================================

-- | Apply path transform to a profile point.
-- C++ order: rot * (profile * scale, 0) + path_pos
-- Profile is 2D (px, py), scaled by path scale, extended to 3D with Z=0,
-- then rotated by path quaternion. All 3 rotation output components matter
-- (CIRCLE paths map profile Y into world Z to form spheres/tori).
-- | The path frame's LOCAL +Z axis in world space — i.e. the THIRD column of the same
-- rotation matrix 'transformProfilePt' builds.
--
-- ⚠ WHY THIS EXISTS (2026-08-17). 'transformProfilePt' only ever needed the first two
-- columns, because the profile is 2-D with z=0 — see the r00..r21 block below, which stops
-- at column two. So the third column was never computed anywhere, and the path-cut CAP
-- normals were hardcoded as world constants @(0,0,1)@ / @(0,0,-1)@ instead.
--
-- That is correct for PATH_LINE, whose quaternion is a pure twist about Z: there
-- @qx = qy = 0@, so this function returns exactly @(0,0,1)@ and the caps are unchanged.
-- **Every box, cylinder and prism is bit-identical under this fix.**
--
-- It is WRONG for PATH_CIRCLE (sphere, torus, tube, ring), whose quaternion carries a
-- rotation about X by @ang = 2*pi*revolutions*t@. There the cap plane's true normal is
-- @(0, -sin ang, cos ang)@, not @(0,0,±1)@. For a half-revolution path cut — a hemispherical
-- lamp shade — the path-END cap lands at @ang = pi@, where the true normal is @(0,0,-1)@ and
-- the hardcoded constant said @(0,0,+1)@: exactly negated, on exactly one of the prim's three
-- faces, with its WINDING correct (the winding rotates with the path, because the positions
-- go through 'transformProfilePt'). That is the owner's "one face looks normal-inverted"
-- on the Blue Moon shade, and it is immune to the engine's view-vector shading fix, which
-- can repair a sign but not an axis. See _WALLSFIX_RESULT_2026-08-17.md §4bis.
pathLocalZ :: PathPt -> (Float, Float, Float)
pathLocalZ pp =
  let (qx, qy, qz, qw) = ppQuat pp
  in ( 2*(qx*qz + qy*qw)
     , 2*(qy*qz - qx*qw)
     , 1 - 2*(qx*qx + qy*qy)
     )

transformProfilePt :: PathPt -> ProfilePt -> (Float, Float, Float)
transformProfilePt pp (px, py, _profT) =
  let (sx, sy) = ppScale pp
      -- Scale profile first (C++: LLVector2 scale = profile * mScale)
      spx = sx * px
      spy = sy * py
      -- spz = 0 (profile is 2D, extended to 3D with Z=0)
      (qx, qy, qz, qw) = ppQuat pp
      -- Full 3D rotation matrix (row-major)
      r00 = 1 - 2*(qy*qy + qz*qz)
      r01 = 2*(qx*qy - qz*qw)
      r10 = 2*(qx*qy + qz*qw)
      r11 = 1 - 2*(qx*qx + qz*qz)
      r20 = 2*(qx*qz - qy*qw)
      r21 = 2*(qy*qz + qx*qw)
      -- R * (spx, spy, 0): rotate scaled 2D profile point
      rx = r00*spx + r01*spy
      ry = r10*spx + r11*spy
      rz = r20*spx + r21*spy
      (offx, offy, offz) = ppPos pp
  in (rx + offx, ry + offy, rz + offz)

-- | Generate the swept mesh with per-face index ranges matching SL TE numbering.
--
-- For LINE path (pathOpen=True), face order is:
--   [PATH_BEGIN cap (top), side faces..., PATH_END cap (bottom)]
--
-- PATH_BEGIN cap uses the LAST path step (top of extrusion, z=+0.5).
-- PATH_END cap uses the FIRST path step (bottom of extrusion, z=-0.5).
sweep :: ProfileResult -> [PathPt] -> Bool -> VolumeMesh
sweep profResult pathPts pathOpen =
  let profile = prPoints profResult
      sideFaceDescs = prSideFaces profResult
      numS = length profile
      numT = length pathPts
      -- VOLGEN-FAST (rung 14, 2026-09-09): every (!!) below was O(n) on a list; on the TestVenue
      -- replay a 380-vertex torus took 20 ms to generate (46 of them in one frame = 345 ms).
      profV = V.fromList profile
      pathV = V.fromList pathPts

      -- Generate all vertex positions: path-major order (t outer, s inner)
      positions = [ transformProfilePt pp pt
                  | pp <- pathPts
                  , pt <- profile
                  ]

      -- Normals: computed from triangle cross products.
      -- For each quad [bl,br,tl,tr] compute face normal, accumulate at vertices.
      -- This gives flat normals for flat profiles (box) and smooth for round ones.
      posArr = V.fromList positions  -- indexed by t * numS + s
      idx t s = t * numS + s
      getPos i = posArr V.! i

      -- Accumulate face normals into per-vertex sums
      zeroNormals = V.replicate (numS * numT) (0::Float, 0::Float, 0::Float)
      addNorm (ax,ay,az) (bx,by,bz) = (ax+bx, ay+by, az+bz)
      -- V.accum applies the contributions in list order per index, exactly as the old
      -- updateAt fold did; addNorm n old == old + n bitwise (IEEE addition is commutative).
      accumNormals = V.toList (V.accum (\o n -> addNorm n o) zeroNormals quadNormals)
      quadNormals = concat
        [ let bli = idx t s; bri = idx t (s+1); tli = idx (t+1) s; tri = idx (t+1) (s+1)
              (blx,bly,blz) = getPos bli
              (brx,bry,brz) = getPos bri
              (tlx,tly,tlz) = getPos tli
              -- edges: bl→br and bl→tl
              e1x = brx-blx; e1y = bry-bly; e1z = brz-blz
              e2x = tlx-blx; e2y = tly-bly; e2z = tlz-blz
              -- cross product e2 × e1 (CCW winding)
              nx = e2y*e1z - e2z*e1y
              ny = e2z*e1x - e2x*e1z
              nz = e2x*e1y - e2y*e1x
              fn = (nx, ny, nz)
          in [(bli, fn), (bri, fn), (tli, fn), (tri, fn)]
        | t <- [0 .. numT - 2]
        , s <- [0 .. numS - 2]
        ]
      normals = map normalize3 accumNormals

      -- UV coordinates (C++: ss = profile[index][2] - begin_stex for flat profiles)
      -- begin_stex = floor(profile[mBeginS][2]) — for non-cut full prims this is 0,
      -- but for cut prims it adjusts UV origin to the face's starting parametric value.
      isFlatUV = prProfileType profResult `elem` [PROFILE_SQUARE, PROFILE_EQUILATERAL]
      beginStex = if isFlatUV
                  then let (_, _, t0) = head profile
                       in fromIntegral (floor t0 :: Int) :: Float
                  else 0
      uvs = [ let (_, _, profT) = profV V.! s
                  ss = if isFlatUV then profT - beginStex else profT
                  pathT = ppTexT (pathV V.! t)
              in (ss, 1.0 - pathT)  -- V-flip: SL/OpenGL V-up → Vulkan V-down
            | t <- [0 .. numT - 1]
            , s <- [0 .. numS - 1]
            ]

      -- Build base PBRVertex array (profile x path grid)
      baseVerts = [ PBRVertex pos norm uv (1, 0, 0, 1) (255, 255, 255, 255)
                  | (pos, norm, uv) <- zip3 positions normals uvs
                  ]

      -- For non-square caps on closed profiles, we need center vertices.
      -- These are appended after the grid vertices.
      -- For open (cut) profiles, center is already in the profile from profileEdgeCaps.
      needsCenterVert = pathOpen
                     && not isUncutSquare
                     && not (prOpen profResult)
                     && not (prHasHollow profResult)

      -- Number of profile points participating in cap triangulation.
      -- Excludes edge cap points appended by profileEdgeCaps.
      numCapPts
        | prOpen profResult && not (prHasHollow profResult) = prOuterCount profResult + 1  -- outer + center
        | prOpen profResult && prHasHollow profResult       = prOuterCount profResult + prInnerCount profResult  -- outer + inner
        | otherwise = numS

      -- Cap vertices with planar-mapped UVs (C++ generates separate verts per face).
      -- Top cap: u = profX + 0.5, v = profY + 0.5
      --   (C++ createUnCutCubeCap swaps corners[0]↔[3],[1]↔[2] which converts
      --    the bottom formula to profY+0.5; createCap top uses profY+0.5 directly)
      -- Bottom cap: u = profX + 0.5, v = 0.5 - profY
      topCapBase = length baseVerts
      topCapVerts = if pathOpen
        then let pp = last pathPts
                 -- Path-END cap: outward normal is the path frame's +localZ. Reduces to
                 -- the historical (0,0,1) for every PATH_LINE prim. See 'pathLocalZ'.
                 topNorm = pathLocalZ pp
                 topUV (px, py) = (px + 0.5, 0.5 - py)  -- V-flip: SL V-up → Vulkan V-down
             in [ let pt@(px, py, _) = profV V.! s
                      pos = transformProfilePt pp pt
                  in PBRVertex pos topNorm (topUV (px, py)) (1,0,0,1) (255,255,255,255)
                | s <- [0 .. numCapPts - 1]
                ]
             ++ if needsCenterVert
                then let (cx,cy,cz) = ppPos pp
                     in [PBRVertex (cx,cy,cz) topNorm (0.5,0.5) (1,0,0,1) (255,255,255,255)]
                else []
        else []

      botCapBase = topCapBase + length topCapVerts
      botCapVerts = if pathOpen
        then let pp = head pathPts
                 -- Path-BEGIN cap: outward normal is -localZ. Reduces to the historical
                 -- (0,0,-1) for every PATH_LINE prim. See 'pathLocalZ'.
                 botNorm = let (lx, ly, lz) = pathLocalZ pp in (-lx, -ly, -lz)
             in [ let pt@(px, py, _) = profV V.! s
                      pos = transformProfilePt pp pt
                      -- Bottom: u = profX + 0.5, v = profY + 0.5 (V-flipped from SL's 0.5-py)
                      u = px + 0.5
                      v = py + 0.5
                  in PBRVertex pos botNorm (u, v) (1,0,0,1) (255,255,255,255)
                | s <- [0 .. numCapPts - 1]
                ]
             ++ if needsCenterVert
                then let (cx,cy,cz) = ppPos pp
                     in [PBRVertex (cx,cy,cz) botNorm (0.5,0.5) (1,0,0,1) (255,255,255,255)]
                else []
        else []

      -- Flat inner side vertex doubling (C++ vf.mNumS *= 2 for FLAT_MASK inner)
      -- For flat profiles (SQUARE, EQUILATERAL), inner side vertices are doubled
      -- so each edge gets its own vertex pair for flat normals.
      isFlatProfile = prProfileType profResult `elem` [PROFILE_SQUARE, PROFILE_EQUILATERAL]
      isFlatInner = isFlatProfile && prHasHollow profResult
      innerBeginS = prOuterCount profResult
      innerNumS = prInnerCount profResult
      flatInnerBase = length baseVerts + length topCapVerts + length botCapVerts
      flatInnerDoubledS = innerNumS * 2

      flatInnerVerts = if isFlatInner && innerNumS > 2
        then concatMap (\t ->
          let pp = pathV V.! t
              pathT = ppTexT pp
              makeVert s =
                let pt = profV V.! (innerBeginS + s)
                    pos = transformProfilePt pp pt
                    (_, _, profT) = pt
                    uv = (profT, 1.0 - pathT)  -- V-flip: SL V-up → Vulkan V-down
                    (cx, cy, cz) = ppPos pp
                    (vx, vy, vz) = pos
                    dx = vx - cx; dy = vy - cy; dz = vz - cz
                    len = sqrt (dx*dx + dy*dy + dz*dz)
                    norm = if len > 1e-9 then (dx/len, dy/len, dz/len) else (0, 0, 1)
                in PBRVertex pos norm uv (1, 0, 0, 1) (255, 255, 255, 255)
              -- s=0: single vertex
              v0 = [makeVert 0]
              -- s=1..innerNumS-1: doubled vertices
              doubled = concatMap (\s -> let v = makeVert s in [v, v]) [1..innerNumS-1]
              -- trailing: copy of s=0 (closed profile) or s=innerNumS-1 (open)
              trailS = if prOpen profResult then innerNumS - 1 else 0
              trailing = [makeVert trailS]
          in v0 ++ doubled ++ trailing
          ) [0..numT-1]
        else []

      -- Stage 2 (2026-06-11): flat OUTER side vertex doubling + per-face UV
      -- rebase. Each outer edge j gets its own vertex PAIR per path row, with
      -- u rebased to the face's own 0..1 window (u = scaledT − floor(edge's
      -- first scaledT)) — LL's begin_stex per FLAT face. This is what makes TE
      -- offsets / fractional repeats / rotation act identically on every box
      -- side (the stage-1-alone regression). Normals are per-side FLAT (hard
      -- box edges — LL parity; the shared base-grid corners average them).
      -- The base grid is untouched: caps, edge-cut faces, hollow and non-flat
      -- profiles keep indexing it; only FdSide faces within the outer ring
      -- route to this block (genSideIdxs).
      isFlatOuterSplit = isFlatProfile && primUvScaleEnabled
      nOuterPts = prOuterCount profResult
      flatOuterDoubledS = (nOuterPts - 1) * 2
      flatOuterBase = length baseVerts + length topCapVerts + length botCapVerts
                    + length flatInnerVerts
      flatOuterVerts = if isFlatOuterSplit && nOuterPts >= 2
        then concatMap (\t ->
          let pp = pathV V.! t
              pathT = ppTexT pp
              mkSideVert j right =
                let ptL@(_, _, tL) = profV V.! j
                    pt@(_, _, tP)  = profV V.! (if right then j + 1 else j)
                    faceBase = fromIntegral (floor (tL + 1e-4) :: Int) :: Float
                    pos = transformProfilePt pp pt
                    -- flat per-side normal from the side quad (same e2×e1
                    -- convention as quadNormals); last row reuses the
                    -- previous row's quad.
                    tA = min t (numT - 2)
                    ppA = pathV V.! tA
                    ppB = pathV V.! (tA + 1)
                    (blx,bly,blz) = transformProfilePt ppA ptL
                    (brx,bry,brz) = transformProfilePt ppA (profV V.! (j + 1))
                    (tlx,tly,tlz) = transformProfilePt ppB ptL
                    e1x = brx-blx; e1y = bry-bly; e1z = brz-blz
                    e2x = tlx-blx; e2y = tly-bly; e2z = tlz-blz
                    norm = normalize3 ( e2y*e1z - e2z*e1y
                                      , e2z*e1x - e2x*e1z
                                      , e2x*e1y - e2y*e1x )
                in PBRVertex pos norm (tP - faceBase, 1.0 - pathT)
                     (1, 0, 0, 1) (255, 255, 255, 255)
          in concatMap (\j -> [mkSideVert j False, mkSideVert j True])
                       [0 .. nOuterPts - 2]
          ) [0 .. numT - 1]
        else []

      rawVerts = baseVerts ++ topCapVerts ++ botCapVerts ++ flatInnerVerts
              ++ flatOuterVerts
      -- PRIMTAN: the cap blocks are [topCapBase, flatInnerBase); every other
      -- block is side-type (base grid incl. profile-cut faces, flat inner,
      -- flat outer). [PRIMTAN-CPP] the tangents are filled from this range in
      -- C++ at buffer creation (Materials.hs createPrimVertexBuffer), so the
      -- sweep returns the constant-T vertices.
      capRange = (topCapBase, flatInnerBase)

      -- Index of center vertices for cap fans (appended after cap ring verts)
      topCenterIdx = topCapBase + numCapPts
      botCenterIdx = botCapBase + numCapPts

      -- === Index generation per face ===

      -- Generate side indices for a face with profile range [beginS, beginS+numS-1]
      -- Each adjacent pair of profile points forms a quad strip along the path.
      -- Stage 2: flat-profile outer side faces (entirely within the outer
      -- ring) index the doubled flat-outer block — per-side rebased UVs +
      -- flat normals. Edge-cut faces (PROFILE_BEGIN/END reference center/copy
      -- points at/after index nOuterPts) and non-flat profiles fall through
      -- to the shared base grid unchanged.
      genSideIdxs (FdSide beginS faceNumS)
        | isFlatOuterSplit, faceNumS == 2, beginS >= 0, beginS + 1 < nOuterPts =
        concat [ let bl = flatOuterBase + t * flatOuterDoubledS + beginS * 2
                     br = bl + 1
                     tl = flatOuterBase + (t + 1) * flatOuterDoubledS + beginS * 2
                     tr = tl + 1
                 in map fromIntegral [bl, tr, tl, bl, br, tr]
               | t <- [0 .. numT - 2]
               ]
      genSideIdxs (FdSide beginS faceNumS)
        | beginS < 0 || faceNumS < 2 = []
        | otherwise =
        concat [ let bl = t * numS + s
                     br = t * numS + (s + 1)
                     tl = (t + 1) * numS + s
                     tr = (t + 1) * numS + (s + 1)
                 in map fromIntegral [bl, tr, tl, bl, br, tr]
               | t <- [0 .. numT - 2]
               , s <- [beginS .. beginS + faceNumS - 2]
               ]
      genSideIdxs (FdInnerSide _beginS faceNumS)
        | isFlatInner && faceNumS > 2 =
          -- Flat inner: use doubled vertex range
          let dNumS = flatInnerDoubledS
          in concat [ let bl = flatInnerBase + t * dNumS + s
                          br = flatInnerBase + t * dNumS + (s + 1)
                          tl = flatInnerBase + (t + 1) * dNumS + s
                          tr = flatInnerBase + (t + 1) * dNumS + (s + 1)
                      in map fromIntegral [bl, tr, tl, bl, br, tr]
                    | t <- [0 .. numT - 2]
                    , s <- [0 .. dNumS - 2]
                    ]
      genSideIdxs (FdInnerSide beginS faceNumS) =
        -- Non-flat inner side: reversed winding over base grid
        concat [ let bl = t * numS + s
                     br = t * numS + (s + 1)
                     tl = (t + 1) * numS + s
                     tr = (t + 1) * numS + (s + 1)
                 in map fromIntegral [bl, tr, tl, bl, br, tr]
               | t <- [0 .. numT - 2]
               , s <- [beginS .. beginS + faceNumS - 2]
               ]
      genSideIdxs _ = []  -- caps handled separately

      -- Generate cap indices.
      -- For uncut square (box cap): use quad grid like C++ createUnCutCubeCap.
      -- For other profiles: triangle fan from center.
      --
      -- Top cap: PATH_BEGIN = last path step (z=+0.5), winding is CW from above.
      -- Bottom cap: PATH_END = first path step (z=-0.5), winding is CCW from above.

      isUncutSquare = prProfileType profResult == PROFILE_SQUARE
                   && not (prOpen profResult)
                   && not (prHasHollow profResult)

      genTopCapIdxs =
        let base = topCapBase  -- cap verts with planar UVs
            nOuter = prOuterCount profResult
        in if isUncutSquare
           then -- Quad cap: 4 corners, U-mirrored for top
                map fromIntegral
                  [ base + 0, base + 3, base + 2
                  , base + 0, base + 2, base + 1
                  ]
           else if prHasHollow profResult
           then -- Hollow cap: zipper triangulation of outer+inner ring
                zipperCap base numCapPts (prPoints profResult) True
           else if prOpen profResult
           then -- Open non-hollow: fan from center vertex (at cap index nOuter)
                let centerIdx = base + nOuter
                in concat [ map fromIntegral [centerIdx, base + s, base + s + 1]
                          | s <- [0 .. nOuter - 2]
                          ]
           else if needsCenterVert
           then -- Closed non-hollow, non-square: fan from external center vertex
                concat [ map fromIntegral [topCenterIdx, base + s + 1, base + s]
                       | s <- [0 .. nOuter - 2]
                       ]
           else -- Shouldn't reach here for typical profiles
                concat [ map fromIntegral [base, base + s + 1, base + s]
                       | s <- [1 .. nOuter - 2]
                       ]

      genBotCapIdxs =
        let base = botCapBase  -- cap verts with planar UVs
            nOuter = prOuterCount profResult
        in if isUncutSquare
           then map fromIntegral
                  [ base + 0, base + 1, base + 2
                  , base + 0, base + 2, base + 3
                  ]
           else if prHasHollow profResult
           then -- Hollow cap: zipper triangulation
                zipperCap base numCapPts (prPoints profResult) False
           else if prOpen profResult
           then -- Open non-hollow: fan from center vertex (at cap index nOuter)
                let centerIdx = base + nOuter
                in concat [ map fromIntegral [centerIdx, base + s + 1, base + s]
                          | s <- [0 .. nOuter - 2]
                          ]
           else if needsCenterVert
           then concat [ map fromIntegral [botCenterIdx, base + s, base + s + 1]
                       | s <- [0 .. nOuter - 2]
                       ]
           else concat [ map fromIntegral [base, base + s, base + s + 1]
                       | s <- [1 .. nOuter - 2]
                       ]

      -- Build face list in SL TE order:
      -- [PATH_BEGIN cap, sides..., PATH_END cap, PROFILE_END edge, PROFILE_BEGIN edge]
      -- Caps only for open paths (LINE path)
      -- Edge caps only for open profiles (cut prims)
      topCapIdxs = if pathOpen then genTopCapIdxs else []
      botCapIdxs = if pathOpen then genBotCapIdxs else []
      sideIdxLists = map genSideIdxs sideFaceDescs
      edgeFaceDescs = prEdgeFaces profResult
      edgeIdxLists = map genSideIdxs edgeFaceDescs

      -- Assemble all indices and compute face ranges
      allFaceIdxLists = (if pathOpen then [topCapIdxs] else [])
                     ++ sideIdxLists
                     ++ (if pathOpen then [botCapIdxs] else [])
                     ++ edgeIdxLists

      (allIdxs, faceRanges) = buildFaceRanges allFaceIdxLists

  in VolumeMesh rawVerts allIdxs faceRanges capRange

-- | Zipper cap triangulation for hollow profiles.
-- Walks from both ends of the profile point array toward the center,
-- choosing the shorter diagonal at each step (matching C++ createCap).
-- Produces (N-2) triangles for N profile points.
zipperCap :: Int -> Int -> [ProfilePt] -> Bool -> [Word16]
zipperCap base nPts profilePts isTop = go 0 (nPts - 1) []
  where
    pv = V.fromList profilePts   -- VOLGEN-FAST
    go pt1 pt2 acc
      | pt2 - pt1 <= 1 = concat (reverse acc)
      | otherwise =
          let (p1x, p1y, _) = pv V.! pt1
              (p2x, p2y, _) = pv V.! pt2
              (pax, pay, _) = pv V.! (pt1 + 1)
              (pbx, pby, _) = pv V.! (pt2 - 1)
              -- Signed area tests (2D, using profile XY)
              area_1a2 = (p1x*pay - pax*p1y) + (pax*p2y - p2x*pay) + (p2x*p1y - p1x*p2y)
              area_2ab = (p2x*pay - pax*p2y) + (pax*pby - pbx*pay) + (pbx*p2y - p2x*pby)
              area_21b = (p2x*p1y - p1x*p2y) + (p1x*pby - pbx*p1y) + (pbx*p2y - p2x*pby)
              area_1ba = (p1x*pby - pbx*p1y) + (pbx*pay - pax*pby) + (pax*p1y - p1x*pay)
              tri_1a2 = area_1a2 >= 0 && area_2ab >= 0
              tri_21b = area_21b >= 0 && area_1ba >= 0
              -- Distance tiebreaker
              d1sq = (p1x - pax)^(2::Int) + (p1y - pay)^(2::Int)
              d2sq = (p2x - pbx)^(2::Int) + (p2y - pby)^(2::Int)
              useTri1a2 = if not tri_1a2 then False
                          else if not tri_21b then True
                          else d1sq < d2sq
              tri = if useTri1a2
                    then if isTop
                         then map fromIntegral [base + pt1, base + pt1 + 1, base + pt2]
                         else map fromIntegral [base + pt1, base + pt2, base + pt1 + 1]
                    else if isTop
                         then map fromIntegral [base + pt1, base + pt2 - 1, base + pt2]
                         else map fromIntegral [base + pt1, base + pt2, base + pt2 - 1]
          in if useTri1a2
             then go (pt1 + 1) pt2 (tri : acc)
             else go pt1 (pt2 - 1) (tri : acc)

-- | PRIMTAN: per-vertex tangents for a swept prim, from the same triangle
-- UV-gradient pass the mesh path uses ('computeTangents'), so a prim face gets
-- the frame a front-facing mesh face gets (T = +dP/du, B = -dP/dv as stored:
-- green-up, 'meshTangentWSign' inside computeTangents).
--
-- Handedness. Only the two cap blocks, vertex range [capLo, capHi), carry
-- normals that point out of the solid. Every side-type block's normal points
-- INTO the solid (e2 x e1 over a profile that runs CCW, the hollow's inner
-- radial included), so a side seen from outside, or from inside the hollow, is
-- a flipped face: the shader negates N and B there and keeps T. Negating w on
-- those blocks makes the visible frame come out the same as a cap's. No vertex
-- is shared between a cap block and a side block, so the split is clean.
--
-- Degenerate vertices (cone tips, cap centres, zero-area triangles) take
-- computeTangents' (1,0,0) fallback.
--
-- [PRIMTAN-CPP] No longer on the product path: engine/prim_tangents.cpp is its
-- port and fills the tangents at buffer creation. This stays as the Haskell
-- REFERENCE for [PRIMTAN-CPP-ORACLE] (Materials.hs), the only caller.
withSweepTangents :: Int -> Int -> [PBRVertex] -> [Word16] -> [PBRVertex]
withSweepTangents capLo capHi vs idxs =
  let vv   = V.fromList vs
      n    = V.length vv
      tans = computeTangents (V.map pvPos vv) (V.map pvNormal vv)
                             (V.map pvTexCoord vv) (VS.fromList idxs) n
      setT i v (tx, ty, tz, w) =
        let w' = if i >= capLo && i < capHi then w else negate w
        in v { pvTangent = (tx, ty, tz, w') }
  in V.toList (V.izipWith setT vv tans)

-- | Build concatenated index list and face ranges from per-face index lists.
buildFaceRanges :: [[Word16]] -> ([Word16], [(Int, Int)])
buildFaceRanges faceLists =
  -- VOLGEN-FAST: same (offset, count) pairs in the same order, without the (++) folds.
  let lens = map length faceLists
  in (concat faceLists, zip (scanl (+) 0 lens) lens)

-- ================================================================
-- Main entry point
-- ================================================================

-- | The one detail level of every prim we draw, pick or show in a HUD: 4 = 24 sides on a full circle, the highest
-- level of the Second Life Viewer (indra/llmath/llvolumemgr.cpp:42 mDetailScales, llvolume.h:65 MIN_DETAIL_FACES,
-- commit 6ecec638). No distance levels, so nothing pops. Until 2026-12-23 straight prims had 1 = six-sided cylinders.
primDetail :: Int
primDetail = 4
{-# INLINE primDetail #-}

-- | A prim at 'primDetail'. Drawing, HUDs and picking all call this, so a click meets the shape on the screen.
generatePrim :: VolumeParams -> VolumeMesh
generatePrim vp = generateVolume vp primDetail
{-# INLINE generatePrim #-}

-- | Generate volume mesh from raw wire VolumeParams.
-- detail controls tessellation quality (higher = more triangles).
generateVolume :: VolumeParams -> Int -> VolumeMesh
generateVolume vp detail =
  let dp = dequantizeParams vp
      pathType = dpPathCurve dp .&. 0x7F
  in case pathType of
    PATH_LINE ->
      let profResult = generateProfile dp detail True  -- LINE always open
          path = generateLinePath dp
      in sweep profResult path True

    PATH_CIRCLE ->
      let (path, pathOpen) = generateCirclePath dp detail
          profResult = generateProfile dp detail pathOpen
      in sweep profResult path pathOpen

    _ ->
      -- Unknown path type: fall back to LINE
      let profResult = generateProfile dp detail True
          path = generateLinePath dp
      in sweep profResult path True

-- ================================================================
-- Utility
-- ================================================================

lerp :: Float -> Float -> Float -> Float
lerp a b t = a + t * (b - a)

-- | Normalize a 3-tuple vector, returning (0,0,1) for zero-length.
normalize3 :: (Float, Float, Float) -> (Float, Float, Float)
normalize3 (x, y, z) =
  let len = sqrt (x*x + y*y + z*z)
  in if len > 1e-9 then (x/len, y/len, z/len) else (0, 0, 1)
