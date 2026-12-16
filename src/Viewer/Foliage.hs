{-# LANGUAGE BangPatterns #-}

-- | Procedural 3D foliage mesh generation (v2) — OUR OWN implementation.
--
-- Replaces the v1 flat crossed-quad billboard (which "looks like sprites") with a
-- real 3D mesh per species: a tapered trunk + spreading branches + a volumetric
-- canopy of leaf-cluster quads, so it reads as actual leaves from any angle.
--
-- This is a PURE generator (same pattern as 'Viewer.PrimMesh.generateCylinder'):
-- given a species it returns ([PBRVertex],[Word16]); the caller uploads it once
-- per species and the draw loop instances it per tree.
--
-- CLEAN-ROOM: this is our own code and our own per-species shape parameters,
-- derived from how each plant looks (classified by name), NOT copied from any LL
-- tuning table. The only borrowed FACT is the leaf-atlas sub-rect (where leaves
-- live in the shared grid texture) — a texture-layout fact, like the asset UUID.
module Viewer.Foliage
  ( generateTreeMesh
  , generateGrassMesh
  ) where

import Data.Word (Word8, Word16)
import Data.Char (toLower)
import Data.List (isInfixOf)
import Linear (V3(..), cross, dot, (^*), (^+^), (^-^))
import Renderer.Types (PBRVertex(..))
import LLPrimitive.TreeSpecies (TreeSpecies(..), GrassSpecies(..))

type Mesh = ([PBRVertex], [Word16])

-- Leaf atlas sub-rect: the region of the species grid texture that holds the
-- leaf/frond shapes (texture-layout fact, shared across viewers). Trunk/branch
-- quads sample the OPAQUE centre of this region to avoid the alpha-mask discard.
leafUL, leafUR, leafVT, leafVB :: Float
leafUL = 0.52; leafUR = 0.98; leafVT = 0.52; leafVB = 1.0

barkU, barkV :: Float
barkU = 0.75; barkV = 0.78   -- opaque interior of the leaf region (keeps wood visible)

zAxis :: V3 Float
zAxis = V3 0 0 1

norm3 :: V3 Float -> V3 Float
norm3 v = let l = sqrt (dot v v) in if l < 1e-6 then V3 0 0 1 else v ^* (1 / l)
{-# INLINE norm3 #-}

toT :: V3 Float -> (Float, Float, Float)
toT (V3 x y z) = (x, y, z)
{-# INLINE toT #-}

-- Deterministic pseudo-random in [0,1) from an integer key (pure, reproducible).
rand01 :: Int -> Float
rand01 i =
  let x = (i * 2654435761 + 1013904223) `mod` 1000003
  in fromIntegral (abs x) / 1000003.0
{-# INLINE rand01 #-}

-- Concatenate sub-meshes, offsetting each part's indices by the running vertex count.
combine :: [Mesh] -> Mesh
combine parts =
  let (_, vss, iss) = foldl step (0 :: Word16, [], []) parts
      step (!off, vacc, iacc) (vs, is) =
        ( off + fromIntegral (length vs)
        , vs : vacc
        , map (+ off) is : iacc )
  in (concat (reverse vss), concat (reverse iss))

-- A single quad (two triangles) from 4 (position, uv) corners + a vertex colour.
-- Winding bl->br->tr->tl; normal from the first triangle.
mkQuad :: (Word8C) -> V3 Float -> (Float,Float)
       -> V3 Float -> (Float,Float)
       -> V3 Float -> (Float,Float)
       -> V3 Float -> (Float,Float)
       -> Mesh
mkQuad col p0 uv0 p1 uv1 p2 uv2 p3 uv3 =
  let nrm = toT (norm3 (cross (p1 ^-^ p0) (p2 ^-^ p0)))
      v p (u,vv) = PBRVertex (toT p) nrm (u, vv) (1,0,0,1) col
  in ([v p0 uv0, v p1 uv1, v p2 uv2, v p3 uv3], [0,1,2, 0,2,3])

type Word8C = (Word8, Word8, Word8, Word8)

white :: Word8C
white = (255,255,255,255)

bark :: Word8C
bark = (96, 66, 38, 255)   -- brown tint for trunk/branch (multiplies the texture)

-- A leaf-cluster "puff" at point p: 3 vertical quads at 0/60/120 deg, each sized
-- ~s, mapped to the leaf sub-rect so each shows a leaf shape. Reads as foliage
-- from every angle without per-frame camera-facing.
leafCluster :: Float -> Int -> V3 Float -> Mesh
leafCluster s seed p =
  combine [ oneLeaf (fromIntegral k * (pi / 3) + jitter k) | k <- [0..2] ]
  where
    jitter k = (rand01 (seed * 7 + k) - 0.5) * 0.6
    half = s * 0.5
    oneLeaf phi =
      let d = V3 (cos phi) (sin phi) 0
          bl = p ^-^ (d ^* half) ^-^ (zAxis ^* half)
          br = p ^+^ (d ^* half) ^-^ (zAxis ^* half)
          tr = p ^+^ (d ^* half) ^+^ (zAxis ^* half)
          tl = p ^-^ (d ^* half) ^+^ (zAxis ^* half)
      in mkQuad white bl (leafUL, leafVB) br (leafUR, leafVB)
                       tr (leafUR, leafVT) tl (leafUL, leafVT)

-- A tapered tube (trunk/branch) from p0 to p1, radius r0->r1, `sides` ring segs.
-- Samples the opaque bark point + brown tint so wood stays visible under the mask.
tube :: Int -> V3 Float -> V3 Float -> Float -> Float -> Mesh
tube sides p0 p1 r0 r1 =
  let dir = norm3 (p1 ^-^ p0)
      ref = if abs (dot dir zAxis) > 0.9 then V3 1 0 0 else zAxis
      e1 = norm3 (cross dir ref)
      e2 = cross dir e1
      ringPt p r i = p ^+^ (e1 ^* (r * cos (ang i))) ^+^ (e2 ^* (r * sin (ang i)))
      ang i = 2 * pi * fromIntegral i / fromIntegral sides
      mkV p r i = let q = ringPt p r i
                  in PBRVertex (toT q) (toT (norm3 (q ^-^ p))) (barkU, barkV) (1,0,0,1) bark
      ring0 = [ mkV p0 r0 i | i <- [0 .. sides - 1] ]
      ring1 = [ mkV p1 r1 i | i <- [0 .. sides - 1] ]
      verts = ring0 ++ ring1
      n = sides
      idxs = concat
        [ let a = fromIntegral i
              b = fromIntegral ((i + 1) `mod` n)
              a' = a + fromIntegral n
              b' = b + fromIntegral n
          in [a, b, a', b, b', a']
        | i <- [0 .. n - 1] ]
  in (verts, idxs)

-- Tree shape archetype, chosen from the species NAME (names are interop-OK).
data Arch = Palm | Conifer | Broadleaf | Bush deriving (Eq)

archetypeOf :: String -> Arch
archetypeOf nm0
  | has "palm"                          = Palm
  | any has ["pine","cypress","spruce"] = Conifer
  | any has ["bush","fern","grass","kelp","eelgrass","sword","undergrowth"] = Bush
  | otherwise                           = Broadleaf
  where nm = map toLower nm0
        has k = k `isInfixOf` nm

-- | Generate a 3D tree mesh for a species. SL-local space: up = +Z, base at origin
-- (the draw uses buildFoliageModelMatrix with scale 1 — the mesh is already sized).
generateTreeMesh :: TreeSpecies -> Mesh
generateTreeMesh ts = combine (trunkParts ++ branchParts ++ canopyParts)
  where
    arch = archetypeOf (tsName ts)
    h    = max 1.0 (tsHeight ts)        -- our overall height (metres)
    w    = max 0.5 (tsWidth ts)         -- our overall width (metres)
    seed = length (tsName ts) * 131 + round (h * 10)

    -- Per-archetype shape (OUR OWN values).
    trunkFrac    -- trunk height as fraction of total
      | arch == Palm    = 0.78
      | arch == Conifer = 0.22
      | arch == Bush    = 0.10
      | otherwise       = 0.45
    trunkH = h * trunkFrac
    trunkR = case arch of
               Palm    -> max 0.08 (h * 0.018)
               Conifer -> max 0.10 (h * 0.022)
               Bush    -> 0.05
               _       -> max 0.12 (h * 0.030)
    leafSize = case arch of
                 Palm    -> w * 0.55
                 Conifer -> w * 0.30
                 Bush    -> w * 0.45
                 _       -> w * 0.40
    nClusters = case arch of
                  Palm    -> 7
                  Conifer -> 34
                  Bush    -> 16
                  _       -> 30

    -- Trunk (skip the woody trunk for low bushes).
    trunkParts
      | arch == Bush = []
      | otherwise    = [ tube 5 (V3 0 0 0) (V3 0 0 trunkH) trunkR (trunkR * 0.35) ]

    -- A few spreading branches from the upper trunk (broadleaf/conifer).
    branchParts = case arch of
      Broadleaf -> [ branch i | i <- [0 .. 4] ]
      Conifer   -> [ branch i | i <- [0 .. 5] ]
      _         -> []
      where
        branch i =
          let phi = fromIntegral i * (2 * pi / 5) + 0.4
              z0  = trunkH * (0.55 + 0.08 * fromIntegral (i `mod` 3))
              len = w * 0.45
              tip = V3 (len * cos phi) (len * sin phi) (z0 + len * 0.25)
          in tube 4 (V3 0 0 z0) tip (trunkR * 0.5) (trunkR * 0.18)

    -- Volumetric canopy: scatter leaf clusters in an archetype-shaped volume.
    canopyParts = [ leafCluster leafSize (seed + k * 17) (canopyPoint k) | k <- [0 .. nClusters - 1] ]

    canopyPoint k =
      let r1 = rand01 (seed + k * 3)
          r2 = rand01 (seed + k * 3 + 1)
          r3 = rand01 (seed + k * 3 + 2)
          ang = r1 * 2 * pi
      in case arch of
           Palm ->
             -- top tuft of drooping fronds
             let rad = w * 0.5 * (0.5 + 0.5 * r2)
             in V3 (rad * cos ang) (rad * sin ang) (h * (0.92 + 0.08 * r3))
           Conifer ->
             -- cone: radius shrinks toward the top
             let t   = r2                       -- 0 base .. 1 top of canopy
                 z   = trunkH + (h - trunkH) * t
                 rad = (w * 0.5) * (1 - t) * (0.5 + 0.5 * r3)
             in V3 (rad * cos ang) (rad * sin ang) z
           Bush ->
             -- low rounded mound
             let rad = w * 0.5 * (0.3 + 0.7 * r2)
             in V3 (rad * cos ang) (rad * sin ang) (h * (0.2 + 0.7 * r3))
           _ ->
             -- broadleaf: rough sphere centred above the trunk
             let cz  = trunkH + (h - trunkH) * 0.5
                 rad = w * 0.5 * (0.4 + 0.6 * r2)
                 zr  = (h - trunkH) * 0.5 * (0.4 + 0.6 * r3)
             in V3 (rad * cos ang) (rad * sin ang) (cz + zr * (r1 - 0.5) * 2)

-- | Generate a grass patch mesh: several crossed blade quads, scattered + sized
-- by our own params, all sampling the grass species texture (alpha-mask cutout).
generateGrassMesh :: GrassSpecies -> Mesh
generateGrassMesh gs = combine [ blade k | k <- [0 .. nBlades - 1] ]
  where
    w = max 0.3 (grWidth gs)
    h = max 0.3 (grHeight gs)
    nBlades = 9
    seed = length (grName gs) * 97
    blade k =
      let r1 = rand01 (seed + k * 5)
          r2 = rand01 (seed + k * 5 + 1)
          r3 = rand01 (seed + k * 5 + 2)
          ox = (r1 - 0.5) * w
          oy = (r2 - 0.5) * w
          phi = r3 * pi
          d  = V3 (cos phi) (sin phi) 0
          bw = w * 0.5
          bh = h * (0.7 + 0.5 * r1)
          base = V3 ox oy 0
          bl = base ^-^ (d ^* (bw * 0.5))
          br = base ^+^ (d ^* (bw * 0.5))
          tr = br ^+^ (zAxis ^* bh)
          tl = bl ^+^ (zAxis ^* bh)
      in mkQuad white bl (0.0, 1.0) br (1.0, 1.0) tr (1.0, 0.0) tl (0.0, 0.0)
