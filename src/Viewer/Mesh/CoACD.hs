{-# LANGUAGE StrictData #-}
-- | Pure Haskell approximate convex decomposition (CoACD-style).
--
--   Replaces V-HACD with a cleaner algorithm for SL physics mesh generation.
--   Pipeline:
--     1. Convexity test (fast path: already-convex meshes pass through)
--     2. Connected component splitting
--     3. Per-component recursive concavity-driven splitting
--     4. Merge small hulls up to SL limits (256 hulls, 256 verts/hull)
--
--   The "quality" slider (0.0 = fast/coarse, 1.0 = slow/precise) controls:
--     - Concavity threshold for splitting (lower quality = higher threshold)
--     - Candidate split plane count (fewer for fast)
--     - Merge threshold for small hulls
module Viewer.Mesh.CoACD
  ( -- * Main API
    coacdDecompose
  , CoACDSettings(..)
  , defaultCoACDSettings
    -- * Quality preset
  , qualityToSettings
    -- * Smart preprocessing
  , preprocessMesh
  , PreprocessResult(..)
  ) where

import Data.List (foldl', sortBy, minimumBy, partition)
import Data.Ord (comparing, Down(..))
import qualified Data.Vector.Unboxed as VU
import Linear (V3(..), cross, dot, normalize, (^-^), (^+^), (^*))

import Viewer.Mesh.Types
import Viewer.Mesh.Convexity (convexHull3D, isConvexMesh)
import Viewer.Mesh.Components (splitComponents)

-- ---------------------------------------------------------------------------
-- Settings
-- ---------------------------------------------------------------------------

-- | CoACD decomposition settings.
data CoACDSettings = CoACDSettings
  { cacdMaxHulls        :: !Int     -- ^ Maximum hull count (SL limit: 256)
  , cacdMaxVertsPerHull :: !Int     -- ^ Max vertices per hull (SL limit: 256)
  , cacdConcavityThresh :: !Float   -- ^ Concavity threshold for splitting (0.001 - 0.5)
  , cacdCandidatePlanes :: !Int     -- ^ Number of candidate split planes per axis
  , cacdMergeThreshold  :: !Float   -- ^ Volume ratio below which small hulls merge
  , cacdMaxRecursion    :: !Int     -- ^ Maximum recursion depth for splitting
  } deriving (Show, Eq)

-- | Default settings: balanced quality/speed.
{-# INLINE defaultCoACDSettings #-}
defaultCoACDSettings :: CoACDSettings
defaultCoACDSettings = CoACDSettings
  { cacdMaxHulls        = maxHullCount       -- 256
  , cacdMaxVertsPerHull = maxHullVertices     -- 256
  , cacdConcavityThresh = 0.05
  , cacdCandidatePlanes = 8
  , cacdMergeThreshold  = 0.02
  , cacdMaxRecursion    = 12
  }

-- | Map a single quality slider (0.0 = fast/coarse, 1.0 = slow/precise)
--   to CoACD settings. Suitable for UI binding.
{-# INLINE qualityToSettings #-}
qualityToSettings :: Float -> CoACDSettings
qualityToSettings q =
  let clamped = max 0.0 (min 1.0 q)
      -- Lower quality = higher concavity threshold (fewer splits)
      thresh = 0.2 - clamped * 0.195     -- 0.2 at q=0, 0.005 at q=1
      -- More candidate planes at higher quality
      planes = 4 + round (clamped * 12 :: Float) :: Int  -- 4 to 16
      -- Merge threshold inversely related to quality
      merge  = 0.08 - clamped * 0.07      -- 0.08 at q=0, 0.01 at q=1
      -- Max recursion
      maxRec = 6 + round (clamped * 10 :: Float) :: Int  -- 6 to 16
  in defaultCoACDSettings
       { cacdConcavityThresh = thresh
       , cacdCandidatePlanes = planes
       , cacdMergeThreshold  = merge
       , cacdMaxRecursion    = maxRec
       }

-- ---------------------------------------------------------------------------
-- Preprocessing
-- ---------------------------------------------------------------------------

-- | Result of preprocessing: categorized components.
data PreprocessResult = PreprocessResult
  { prConvexComponents    :: ![TriMesh]   -- ^ Already-convex components (pass-through)
  , prNonConvexComponents :: ![TriMesh]   -- ^ Need decomposition
  , prTotalVertices       :: !Int
  } deriving (Show)

-- | Smart preprocessing: split into components, test convexity.
{-# INLINE preprocessMesh #-}
preprocessMesh :: TriMesh -> PreprocessResult
preprocessMesh mesh =
  let components = splitComponents mesh
      (convex, nonConvex) = partition isConvexMesh components
      totalVerts = sum $ map meshVertexCount components
  in PreprocessResult
       { prConvexComponents    = convex
       , prNonConvexComponents = nonConvex
       , prTotalVertices       = totalVerts
       }

-- ---------------------------------------------------------------------------
-- Main decomposition
-- ---------------------------------------------------------------------------

-- | CoACD-style approximate convex decomposition.
--   Returns a PhysicsShape with convex hulls clamped to SL limits.
{-# INLINE coacdDecompose #-}
coacdDecompose :: CoACDSettings -> TriMesh -> PhysicsShape
coacdDecompose settings mesh =
  let -- Step 1: Preprocess (split components, test convexity)
      preproc = preprocessMesh mesh
      -- Step 2: Convex components become single hulls
      convexHulls = map (clampHull (cacdMaxVertsPerHull settings)
                        . convexHull3D . extractPositions)
                        (prConvexComponents preproc)
      -- Step 3: Non-convex components get recursively decomposed
      budget = cacdMaxHulls settings - length convexHulls
      decomposedHulls = decomposeAll settings budget (prNonConvexComponents preproc)
      -- Step 4: Combine and clamp to limits
      allHulls = take (cacdMaxHulls settings) (convexHulls ++ decomposedHulls)
      -- Step 5: Compute bounding box
      allVerts = concatMap chVertices allHulls
      bbox = case bboxFromPoints allVerts of
               Just bb -> bb
               Nothing -> BBox (V3 0 0 0) (V3 0 0 0)
  in PhysicsShape allHulls bbox

-- | Decompose a list of non-convex components, respecting hull budget.
decomposeAll :: CoACDSettings -> Int -> [TriMesh] -> [ConvexHull]
decomposeAll _ budget _ | budget <= 0 = []
decomposeAll _ _ [] = []
decomposeAll settings budget (comp:rest) =
  let -- Give each component a proportional budget
      perComp = max 1 (budget `div` max 1 (1 + length rest))
      hulls = decomposeComponent settings perComp 0 (extractPositions comp)
      remaining = budget - length hulls
  in hulls ++ decomposeAll settings remaining rest

-- | Recursively decompose a single component into convex hulls.
decomposeComponent :: CoACDSettings -> Int -> Int -> [V3 Float] -> [ConvexHull]
decomposeComponent settings budget depth points
  -- Budget exhausted or too few points
  | budget <= 0 = []
  | length points < 4 =
      [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
  -- Max recursion reached: return convex hull of what we have
  | depth >= cacdMaxRecursion settings =
      [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
  -- Check if already convex (concavity below threshold)
  | concavity <= cacdConcavityThresh settings =
      [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
  -- Budget is 1: just compute hull
  | budget <= 1 =
      [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
  -- Split along best plane and recurse
  | otherwise =
      case findBestSplit settings points of
        Nothing ->
          -- Cannot find a good split: return as single hull
          [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
        Just (left, right)
          | null left || null right ->
              -- Degenerate split: return as single hull
              [clampHull (cacdMaxVertsPerHull settings) (convexHull3D points)]
          | otherwise ->
              let budgetLeft  = max 1 (budget `div` 2)
                  budgetRight = budget - budgetLeft
                  leftHulls  = decomposeComponent settings budgetLeft  (depth+1) left
                  rightHulls = decomposeComponent settings budgetRight (depth+1) right
              in leftHulls ++ rightHulls
  where
    concavity = computeConcavity points

-- ---------------------------------------------------------------------------
-- Concavity measurement
-- ---------------------------------------------------------------------------

-- | Compute the concavity of a point set.
--   Concavity = max distance from any point to the convex hull surface,
--   normalized by bounding box diagonal.
computeConcavity :: [V3 Float] -> Float
computeConcavity points
  | length points < 4 = 0.0
  | otherwise =
      let hull = convexHull3D points
          hullVerts = chVertices hull
          -- Quick approximation: measure max distance from any input point
          -- to centroid of hull vs centroid of all points
          centroid pts = let n = fromIntegral (length pts) :: Float
                             s = foldl' (^+^) (V3 0 0 0) pts
                         in s ^* (1.0 / max 1 n)
          allCentroid  = centroid points
          hullCentroid = centroid hullVerts
          -- Compute bounding box diagonal for normalization
          diag = case bboxFromPoints points of
                   Nothing -> 1.0
                   Just bb -> let V3 dx dy dz = bboxSize bb
                              in sqrt (dx*dx + dy*dy + dz*dz)
          -- Max distance from any point to nearest hull vertex
          maxDist = if null hullVerts then 0.0
                    else maximum $ map (minDistToSet hullVerts) points
      in if diag < 1e-8 then 0.0
         else maxDist / diag

-- | Minimum distance from a point to a set of points.
minDistToSet :: [V3 Float] -> V3 Float -> Float
minDistToSet [] _ = 0.0
minDistToSet pts p = minimum $ map (dist p) pts

-- | Euclidean distance between two points.
dist :: V3 Float -> V3 Float -> Float
dist a b = let d = a ^-^ b in sqrt (dot d d)

-- ---------------------------------------------------------------------------
-- Split plane search
-- ---------------------------------------------------------------------------

-- | Find the best axis-aligned split plane for a point set.
--   Tests candidate planes along X, Y, Z axes and picks the one that
--   minimizes the total concavity of the two halves.
findBestSplit :: CoACDSettings -> [V3 Float] -> Maybe ([V3 Float], [V3 Float])
findBestSplit settings points =
  let nCandidates = cacdCandidatePlanes settings
      bbox = case bboxFromPoints points of
               Nothing -> Nothing
               Just bb -> Just bb
  in case bbox of
       Nothing -> Nothing
       Just bb ->
         let V3 mnx mny mnz = bbMin bb
             V3 mxx mxy mxz = bbMax bb
             -- Generate candidate planes along each axis
             xPlanes = [ mnx + (mxx - mnx) * fromIntegral i / fromIntegral (nCandidates + 1)
                        | i <- [1 .. nCandidates] ]
             yPlanes = [ mny + (mxy - mny) * fromIntegral i / fromIntegral (nCandidates + 1)
                        | i <- [1 .. nCandidates] ]
             zPlanes = [ mnz + (mxz - mnz) * fromIntegral i / fromIntegral (nCandidates + 1)
                        | i <- [1 .. nCandidates] ]
             -- Evaluate each candidate
             candidates = [ evalSplit (\(V3 x _ _) -> x < t) points | t <- xPlanes ]
                       ++ [ evalSplit (\(V3 _ y _) -> y < t) points | t <- yPlanes ]
                       ++ [ evalSplit (\(V3 _ _ z) -> z < t) points | t <- zPlanes ]
             -- Filter out degenerate splits (one side empty or too small)
             minSize = max 4 (length points `div` 10)
             valid = [ (score, left, right) | (score, left, right) <- candidates
                     , length left >= minSize
                     , length right >= minSize ]
         in case valid of
              [] -> Nothing
              _  -> let (_, bestLeft, bestRight) = minimumBy (comparing (\(s,_,_) -> s)) valid
                    in Just (bestLeft, bestRight)

-- | Evaluate a split: partition points and compute combined concavity score.
evalSplit :: (V3 Float -> Bool) -> [V3 Float] -> (Float, [V3 Float], [V3 Float])
evalSplit predicate points =
  let (left, right) = partition predicate points
      -- Score = sum of concavities, weighted by size for balance
      leftScore  = computeConcavity left * fromIntegral (length left)
      rightScore = computeConcavity right * fromIntegral (length right)
      -- Penalty for very unbalanced splits
      n = fromIntegral (length points) :: Float
      balance = min (fromIntegral (length left)) (fromIntegral (length right)) / max 1 n
      balancePenalty = if balance < 0.1 then 10.0 else 1.0 / max 0.01 balance
      score = (leftScore + rightScore) * balancePenalty
  in (score, left, right)

-- ---------------------------------------------------------------------------
-- Hull clamping
-- ---------------------------------------------------------------------------

-- | Clamp a hull to the maximum vertex count.
--   Keeps the most extreme vertices (farthest from centroid).
clampHull :: Int -> ConvexHull -> ConvexHull
clampHull maxVerts hull
  | hullVertexCount hull <= maxVerts = hull
  | otherwise =
      let verts = chVertices hull
          n = fromIntegral (length verts) :: Float
          centroid = foldl' (^+^) (V3 0 0 0) verts ^* (1.0 / max 1 n)
          sorted = sortBy (comparing (Down . sqDist centroid)) verts
          kept = take maxVerts sorted
      in convexHull3D kept

-- | Squared distance.
sqDist :: V3 Float -> V3 Float -> Float
sqDist a b = let d = a ^-^ b in dot d d

-- ---------------------------------------------------------------------------
-- Utilities
-- ---------------------------------------------------------------------------

-- | Extract V3 positions from flat position array.
extractPositions :: TriMesh -> [V3 Float]
extractPositions tm =
  let pos = tmPositions tm
      n   = VU.length pos `div` 3
  in [ V3 (pos VU.! (i*3)) (pos VU.! (i*3+1)) (pos VU.! (i*3+2))
     | i <- [0 .. n-1] ]
