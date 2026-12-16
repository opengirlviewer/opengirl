-- | Prim mesh generation for basic SL prim types.
-- Generates unit-sized meshes ([-0.5, 0.5]³) with normals, UVs, and tangents.
-- Model matrix scale handles actual sizing.
module Viewer.PrimMesh
  ( MeshType(..)
  , FaceRange
  , selectMeshType
  , generateCylinder
  , generateSphere
  , generatePrism
  , generateTorus
  , boxFaces
  , cylinderFaces
  , sphereFaces
  , prismFaces
  , torusFaces
  ) where

import Data.Bits ((.&.))
import Data.Word (Word8, Word16)
import Renderer.Types (PBRVertex(..))
import Viewer.SceneTypes (VolumeParams(..))

-- | Mesh type enum for cache lookup.
data MeshType = MeshBox | MeshCylinder | MeshSphere | MeshPrism | MeshTorus
  deriving (Show, Eq, Ord)

-- | Face range: (startIndex, indexCount) into the index buffer.
type FaceRange = (Int, Int)

-- | Profile/path curve constants from LL protocol.
pattern LL_PROFILE_CIRCLE, LL_PROFILE_SQUARE, LL_PROFILE_EQUILATERAL, LL_PROFILE_HALF_CIRCLE :: Word8
pattern LL_PROFILE_CIRCLE       = 0
pattern LL_PROFILE_SQUARE       = 1
pattern LL_PROFILE_EQUILATERAL  = 3
pattern LL_PROFILE_HALF_CIRCLE  = 5

pattern LL_PATH_LINE, LL_PATH_CIRCLE, LL_PATH_CIRCLE2 :: Word8
pattern LL_PATH_LINE    = 0x10
pattern LL_PATH_CIRCLE  = 0x20
pattern LL_PATH_CIRCLE2 = 0x30

-- | Select mesh type from volume params.
-- Profile curve lower nibble determines shape, path curve determines extrusion.
-- Path curve masked with 0x7F to strip LL_PCODE_PATH_FLEXIBLE (0x80) flag.
selectMeshType :: VolumeParams -> MeshType
selectMeshType vp =
  let profile = vpProfileCurve vp .&. 0x0F  -- lower nibble = profile type
      path    = vpPathCurve vp .&. 0x7F     -- strip flexible flag
  in case (profile, path) of
    -- LINE path (extrusion)
    (LL_PROFILE_SQUARE,      LL_PATH_LINE)    -> MeshBox
    (LL_PROFILE_CIRCLE,      LL_PATH_LINE)    -> MeshCylinder
    (LL_PROFILE_EQUILATERAL, LL_PATH_LINE)    -> MeshPrism
    (LL_PROFILE_HALF_CIRCLE, LL_PATH_LINE)    -> MeshCylinder  -- dome-ish, cylinder is closest
    -- CIRCLE path (revolution)
    (LL_PROFILE_CIRCLE,      LL_PATH_CIRCLE)  -> MeshTorus
    (LL_PROFILE_HALF_CIRCLE, LL_PATH_CIRCLE)  -> MeshSphere
    (LL_PROFILE_SQUARE,      LL_PATH_CIRCLE)  -> MeshTorus     -- tube ≈ square torus
    (LL_PROFILE_EQUILATERAL, LL_PATH_CIRCLE)  -> MeshTorus     -- ring ≈ triangular torus
    -- CIRCLE2 path (legacy, treat as CIRCLE)
    (LL_PROFILE_CIRCLE,      LL_PATH_CIRCLE2) -> MeshTorus
    (LL_PROFILE_HALF_CIRCLE, LL_PATH_CIRCLE2) -> MeshSphere
    (LL_PROFILE_SQUARE,      LL_PATH_CIRCLE2) -> MeshTorus
    (LL_PROFILE_EQUILATERAL, LL_PATH_CIRCLE2) -> MeshTorus
    _                                          -> MeshBox      -- fallback

-- | Generate a cylinder mesh with N sides, top and bottom caps.
-- Unit size: radius 0.5, height 1.0 (from -0.5 to 0.5 on Y axis in local space).
-- In SL local space: Z-up, so cylinder runs along Z from -0.5 to 0.5.
generateCylinder :: Int -> ([PBRVertex], [Word16])
generateCylinder sides =
  let n = max 3 sides
      angleStep = 2 * pi / fromIntegral n
      -- Side vertices: 2 rings of N vertices each (top and bottom)
      sideVerts = concat
        [ let a = fromIntegral i * angleStep
              x = 0.5 * cos a
              y = 0.5 * sin a
              nx = cos a
              ny = sin a
              u = fromIntegral i / fromIntegral n
          in [ PBRVertex (x, y, -0.5) (nx, ny, 0) (u, 1) (0, 0, -1, 1) (255,255,255,255)  -- bottom ring
             , PBRVertex (x, y,  0.5) (nx, ny, 0) (u, 0) (0, 0,  1, 1) (255,255,255,255)  -- top ring
             ]
        | i <- [0..n-1]
        ]
      -- Close the seam with one more pair at angle=2π (same position, u=1.0)
      seamVerts =
        let x = 0.5  -- cos(0) = cos(2π)
            y = 0.0  -- sin(0) = sin(2π)
        in [ PBRVertex (x, y, -0.5) (1, 0, 0) (1, 1) (0, 0, -1, 1) (255,255,255,255)
           , PBRVertex (x, y,  0.5) (1, 0, 0) (1, 0) (0, 0,  1, 1) (255,255,255,255)
           ]
      sideAll = sideVerts ++ seamVerts
      -- Side indices: N quads, each 2 triangles
      sideIdxs = concat
        [ let b = fromIntegral (i * 2)
          in [b, b+2, b+1, b+1, b+2, b+3]
        | i <- [0..n-1]
        ]
      -- Bottom cap: fan from center
      botCenter = length sideAll
      botVerts = PBRVertex (0, 0, -0.5) (0, 0, -1) (0.5, 0.5) (1, 0, 0, 1) (255,255,255,255)
               : [ let a = fromIntegral i * angleStep
                       x = 0.5 * cos a
                       y = 0.5 * sin a
                   in PBRVertex (x, y, -0.5) (0, 0, -1) (0.5 + 0.5 * cos a, 0.5 + 0.5 * sin a) (1, 0, 0, 1) (255,255,255,255)
                 | i <- [0..n-1]
                 ]
      botIdxs = concat
        [ let c = fromIntegral botCenter
              v1 = fromIntegral (botCenter + 1 + i)
              v2 = fromIntegral (botCenter + 1 + (i + 1) `mod` n)
          in [c, v2, v1]  -- winding for -Z face
        | i <- [0..n-1]
        ]
      -- Top cap: fan from center
      topCenter = botCenter + length botVerts
      topVerts = PBRVertex (0, 0, 0.5) (0, 0, 1) (0.5, 0.5) (1, 0, 0, 1) (255,255,255,255)
               : [ let a = fromIntegral i * angleStep
                       x = 0.5 * cos a
                       y = 0.5 * sin a
                   in PBRVertex (x, y, 0.5) (0, 0, 1) (0.5 + 0.5 * cos a, 0.5 - 0.5 * sin a) (1, 0, 0, 1) (255,255,255,255)
                 | i <- [0..n-1]
                 ]
      topIdxs = concat
        [ let c = fromIntegral topCenter
              v1 = fromIntegral (topCenter + 1 + i)
              v2 = fromIntegral (topCenter + 1 + (i + 1) `mod` n)
          in [c, v1, v2]  -- winding for +Z face
        | i <- [0..n-1]
        ]
      allVerts = sideAll ++ botVerts ++ topVerts
      allIdxs  = sideIdxs ++ botIdxs ++ topIdxs
  in (allVerts, map fromIntegral allIdxs)

-- | Generate a UV sphere mesh with given stacks and slices.
-- Unit size: radius 0.5, centered at origin.
generateSphere :: Int -> Int -> ([PBRVertex], [Word16])
generateSphere stacks slices =
  let nStacks = max 2 stacks
      nSlices = max 3 slices
      -- Generate vertices: (nStacks+1) rings of (nSlices+1) vertices
      verts = [ let phi   = pi * fromIntegral j / fromIntegral nStacks  -- 0 to π (top to bottom)
                    theta = 2 * pi * fromIntegral i / fromIntegral nSlices
                    sp = sin phi
                    cp = cos phi
                    st = sin theta
                    ct = cos theta
                    nx = sp * ct
                    ny = sp * st
                    nz = cp
                    u = fromIntegral i / fromIntegral nSlices
                    v = fromIntegral j / fromIntegral nStacks
                in PBRVertex (0.5 * nx, 0.5 * ny, 0.5 * nz)
                             (nx, ny, nz)
                             (u, v)
                             (1, 0, 0, 1)  -- tangent (approximate)
                             (255, 255, 255, 255)
              | j <- [0..nStacks]
              , i <- [0..nSlices]
              ]
      -- Indices: quads between adjacent rings
      ringSize = nSlices + 1
      idxs = concat
        [ let tl = j * ringSize + i
              tr = j * ringSize + i + 1
              bl = (j + 1) * ringSize + i
              br = (j + 1) * ringSize + i + 1
          in [ fromIntegral tl, fromIntegral bl, fromIntegral tr
             , fromIntegral tr, fromIntegral bl, fromIntegral br
             ]
        | j <- [0..nStacks-1]
        , i <- [0..nSlices-1]
        ]
  in (verts, idxs)

-- | Generate a triangular prism mesh (equilateral triangle profile, linear path).
-- Unit size: fits in [-0.5, 0.5]³.
generatePrism :: ([PBRVertex], [Word16])
generatePrism =
  let -- Equilateral triangle vertices at z=-0.5 and z=0.5
      -- Triangle inscribed in circle of radius 0.5
      angles = [pi/2, pi/2 + 2*pi/3, pi/2 + 4*pi/3] :: [Float]
      triPts = [(0.5 * cos a, 0.5 * sin a) | a <- angles]
      -- 3 side faces (quads), 2 cap faces (triangles)
      -- Side faces
      sideVerts = concat
        [ let (x0, y0) = triPts !! i
              (x1, y1) = triPts !! ((i + 1) `mod` 3)
              -- Face normal: outward from edge midpoint
              mx = (x0 + x1) / 2
              my = (y0 + y1) / 2
              nl = sqrt (mx*mx + my*my)
              (nx, ny) = if nl > 1e-9 then (mx/nl, my/nl) else (0, 1)
          in [ PBRVertex (x0, y0, -0.5) (nx, ny, 0) (0, 1) (0, 0, -1, 1) (255,255,255,255)
             , PBRVertex (x1, y1, -0.5) (nx, ny, 0) (1, 1) (0, 0, -1, 1) (255,255,255,255)
             , PBRVertex (x1, y1,  0.5) (nx, ny, 0) (1, 0) (0, 0,  1, 1) (255,255,255,255)
             , PBRVertex (x0, y0,  0.5) (nx, ny, 0) (0, 0) (0, 0,  1, 1) (255,255,255,255)
             ]
        | i <- [0..2 :: Int]
        ]
      sideIdxs = concat
        [ let b = fromIntegral (i * 4) :: Word16
          in [b, b+1, b+2, b, b+2, b+3]
        | i <- [0..2 :: Int]
        ]
      -- Bottom cap (z = -0.5)
      botOff = 12 :: Word16
      [(bx0,by0),(bx1,by1),(bx2,by2)] = triPts
      botVerts = [ PBRVertex (bx0, by0, -0.5) (0, 0, -1) (0.5 + bx0, 0.5 + by0) (1,0,0,1) (255,255,255,255)
                 , PBRVertex (bx1, by1, -0.5) (0, 0, -1) (0.5 + bx1, 0.5 + by1) (1,0,0,1) (255,255,255,255)
                 , PBRVertex (bx2, by2, -0.5) (0, 0, -1) (0.5 + bx2, 0.5 + by2) (1,0,0,1) (255,255,255,255)
                 ]
      botIdxs = [botOff, botOff+2, botOff+1]  -- CW for -Z
      -- Top cap (z = 0.5)
      topOff = 15 :: Word16
      topVerts = [ PBRVertex (bx0, by0, 0.5) (0, 0, 1) (0.5 + bx0, 0.5 - by0) (1,0,0,1) (255,255,255,255)
                 , PBRVertex (bx1, by1, 0.5) (0, 0, 1) (0.5 + bx1, 0.5 - by1) (1,0,0,1) (255,255,255,255)
                 , PBRVertex (bx2, by2, 0.5) (0, 0, 1) (0.5 + bx2, 0.5 - by2) (1,0,0,1) (255,255,255,255)
                 ]
      topIdxs = [topOff, topOff+1, topOff+2]  -- CCW for +Z
  in (sideVerts ++ botVerts ++ topVerts, sideIdxs ++ botIdxs ++ topIdxs)

-- ================================================================
-- Face ranges for per-face texture mapping
-- ================================================================

-- | Box face ranges. cubeIndices has 6 faces, each 2 triangles (6 indices).
boxFaces :: [FaceRange]
boxFaces = [(i * 6, 6) | i <- [0..5]]

-- | Cylinder face ranges matching SL TextureEntry numbering:
--   TE 0: PATH_BEGIN   — bottom cap
--   TE 1: OUTER_SIDE_0 — curved side
--   TE 2: PATH_END     — top cap
cylinderFaces :: Int -> [FaceRange]
cylinderFaces sides =
  let n = max 3 sides
      sideCount = n * 6   -- N quads * 2 tris * 3 indices
      capCount  = n * 3   -- N triangles * 3 indices
  in [(sideCount, capCount), (0, sideCount), (sideCount + capCount, capCount)]

-- | Sphere face ranges: single face (all indices).
sphereFaces :: Int -> Int -> [FaceRange]
sphereFaces stacks slices =
  let nStacks = max 2 stacks
      nSlices = max 3 slices
      totalIdx = nStacks * nSlices * 6
  in [(0, totalIdx)]

-- | Prism face ranges matching SL TextureEntry numbering:
--   TE 0: PATH_BEGIN   — bottom cap
--   TE 1: OUTER_SIDE_0 — first side
--   TE 2: OUTER_SIDE_1 — second side
--   TE 3: OUTER_SIDE_2 — third side
--   TE 4: PATH_END     — top cap
prismFaces :: [FaceRange]
prismFaces = [(18, 3)] ++ [(i * 6, 6) | i <- [0..2]] ++ [(21, 3)]

-- | Generate a torus mesh.
-- Unit size: fits in [-0.5, 0.5]³. Major radius 0.3, minor radius 0.2.
-- Torus lies in XY plane, tube cross-section goes around Z.
generateTorus :: Int -> Int -> ([PBRVertex], [Word16])
generateTorus ringSegs tubeSegs =
  let nRing = max 3 ringSegs
      nTube = max 3 tubeSegs
      majorR = 0.3 :: Float   -- center to tube center
      minorR = 0.2 :: Float   -- tube radius
      -- (nRing+1) * (nTube+1) vertices for seamless UV wrapping
      verts =
        [ let phi   = 2 * pi * fromIntegral i / fromIntegral nRing
              theta = 2 * pi * fromIntegral j / fromIntegral nTube
              ct = cos theta; st = sin theta
              cp = cos phi;   sp = sin phi
              -- Position
              x = (majorR + minorR * ct) * cp
              y = (majorR + minorR * ct) * sp
              z = minorR * st
              -- Normal (outward from tube surface)
              nx = ct * cp
              ny = ct * sp
              nz = st
              u = fromIntegral i / fromIntegral nRing
              v = fromIntegral j / fromIntegral nTube
          in PBRVertex (x, y, z) (nx, ny, nz) (u, v) (1, 0, 0, 1) (255,255,255,255)
        | i <- [0..nRing]
        , j <- [0..nTube]
        ]
      ringSize = nTube + 1
      idxs = concat
        [ let tl = i * ringSize + j
              tr = i * ringSize + j + 1
              bl = (i + 1) * ringSize + j
              br = (i + 1) * ringSize + j + 1
          in [ fromIntegral tl, fromIntegral bl, fromIntegral tr
             , fromIntegral tr, fromIntegral bl, fromIntegral br
             ]
        | i <- [0..nRing-1]
        , j <- [0..nTube-1]
        ]
  in (verts, idxs)

-- | Torus face ranges: single outer face (all indices).
torusFaces :: Int -> Int -> [FaceRange]
torusFaces ringSegs tubeSegs =
  let nRing = max 3 ringSegs
      nTube = max 3 tubeSegs
      totalIdx = nRing * nTube * 6
  in [(0, totalIdx)]
