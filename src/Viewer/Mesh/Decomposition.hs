{-# LANGUAGE StrictData #-}
-- | Smart decomposition pipeline for physics meshes.
--
--   Pipeline:
--   1. Split mesh into connected components
--   2. Test each component for convexity
--   3. Already-convex components pass through as-is
--   4. Non-convex components get decomposed via CoACD
--   5. Clamp to SL limits (256 hulls, 256 verts per hull)
module Viewer.Mesh.Decomposition
  ( decompose
  , DecompSettings(..)
  , defaultSettings
  , DecompResult(..)
  ) where

import Data.List (foldl', sortBy)
import Data.Ord (comparing, Down(..))
import Linear (V3(..))
import qualified Data.Vector.Unboxed as VU

import Viewer.Mesh.Types
import Viewer.Mesh.Convexity (convexHull3D, isConvexMesh, uniqueVertices)
import Viewer.Mesh.Components (splitComponents)
import Viewer.Mesh.CoACD (CoACDSettings(..), qualityToSettings, coacdDecompose)

-- | Decomposition settings.
data DecompSettings = DecompSettings
  { dsMaxHulls    :: !Int     -- ^ Maximum hulls (SL limit: 256)
  , dsMaxVertsPerHull :: !Int -- ^ Max vertices per hull (SL limit: 256)
  , dsQuality     :: !Float   -- ^ Quality threshold 0.01-1.0 (for future CoACD)
  } deriving (Show)

defaultSettings :: DecompSettings
defaultSettings = DecompSettings
  { dsMaxHulls        = maxHullCount      -- 256
  , dsMaxVertsPerHull = maxHullVertices   -- 256
  , dsQuality         = 0.5
  }

-- | Result of decomposition.
data DecompResult = DecompResult
  { drShape          :: !PhysicsShape
  , drConvexCount    :: !Int   -- ^ Components that were already convex
  , drDecomposedCount :: !Int  -- ^ Components that needed decomposition
  , drTotalHulls     :: !Int   -- ^ Final hull count
  } deriving (Show)

-- | Smart decomposition pipeline.
--
--   Phase 1: convexity test + connected components.
--   Convex components pass through as single hulls.
--   Phase 2: Non-convex components decomposed via CoACD.
decompose :: DecompSettings -> TriMesh -> DecompResult
decompose settings mesh =
  let -- Step 1: Split into connected components
      components = splitComponents mesh
      -- Step 2: Process each component
      (hulls, nConvex, nDecomposed) = processComponents settings components
      -- Step 3: Clamp hull count to SL limit
      clamped = take (dsMaxHulls settings) hulls
      -- Compute bounding box from all hull vertices
      allVerts = concatMap chVertices clamped
      bbox = case bboxFromPoints allVerts of
               Just bb -> bb
               Nothing -> BBox (V3 0 0 0) (V3 0 0 0)
  in DecompResult
       { drShape = PhysicsShape clamped bbox
       , drConvexCount = nConvex
       , drDecomposedCount = nDecomposed
       , drTotalHulls = length clamped
       }

-- | Process all connected components.
processComponents :: DecompSettings -> [TriMesh] -> ([ConvexHull], Int, Int)
processComponents settings = foldl' processOne ([], 0, 0)
  where
    processOne (hulls, nc, nd) comp =
      let verts = extractPositions comp
      in if null verts
         then (hulls, nc, nd)
         else if isConvexMesh comp
              then -- Already convex: use as-is (just compute hull for clean vertices)
                let hull = clampHull (dsMaxVertsPerHull settings) (convexHull3D verts)
                in (hulls ++ [hull], nc + 1, nd)
              else -- Non-convex: use CoACD for proper decomposition
                let coacdSettings = (qualityToSettings (dsQuality settings))
                      { cacdMaxHulls        = dsMaxHulls settings - length hulls
                      , cacdMaxVertsPerHull = dsMaxVertsPerHull settings
                      }
                    shape = coacdDecompose coacdSettings comp
                    newHulls = psHulls shape
                in (hulls ++ newHulls, nc, nd + 1)

-- | Clamp a hull to the maximum vertex count by keeping the most spread vertices.
clampHull :: Int -> ConvexHull -> ConvexHull
clampHull maxVerts hull
  | hullVertexCount hull <= maxVerts = hull
  | otherwise =
      -- Simple strategy: recompute hull with subsampled vertices
      -- This preserves the extremes since they define the hull
      let verts = chVertices hull
          -- Keep vertices sorted by distance from centroid (most extreme first)
          centroid = let n = fromIntegral (length verts) :: Float
                         s = foldl' (\a v -> a + v) (V3 0 0 0) verts
                     in s * (V3 (1/n) (1/n) (1/n))
          sorted = sortBy (comparing (Down . sqDist centroid)) verts
          kept = take maxVerts sorted
      in convexHull3D kept

sqDist :: V3 Float -> V3 Float -> Float
sqDist (V3 ax ay az) (V3 bx by bz) =
  let dx = ax - bx; dy = ay - by; dz = az - bz
  in dx*dx + dy*dy + dz*dz

-- | Extract V3 positions from flat position array.
extractPositions :: TriMesh -> [V3 Float]
extractPositions tm =
  let pos = tmPositions tm
      n   = VU.length pos `div` 3
  in [ V3 (pos VU.! (i*3)) (pos VU.! (i*3+1)) (pos VU.! (i*3+2))
     | i <- [0 .. n-1] ]
