{-# LANGUAGE StrictData #-}
-- | Convex hull computation (3D Quickhull) and convexity testing.
module Viewer.Mesh.Convexity
  ( -- * Convex hull computation
    convexHull3D
    -- * Convexity test
  , isConvex
  , isConvexMesh
    -- * Utilities
  , uniqueVertices
  ) where

import Linear (V3(..), cross, dot, normalize, (^-^), (^+^), (^*))
import Data.List (foldl', maximumBy, minimumBy, partition)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as VU

import Viewer.Mesh.Types

-- | Convex hull face: three vertex indices (CCW winding) + outward normal.
data HullFace = HullFace
  { hfA      :: !Int
  , hfB      :: !Int
  , hfC      :: !Int
  , hfNormal :: !(V3 Float)
  , hfDist   :: !Float          -- ^ Plane distance from origin (n . v_a)
  } deriving (Show)

-- | Small epsilon for floating-point comparisons.
eps :: Float
eps = 1e-6

-- | Compute the 3D convex hull of a set of points.
--   Returns the vertices that lie on the hull boundary.
--   Uses the Quickhull algorithm.
convexHull3D :: [V3 Float] -> ConvexHull
convexHull3D pts
  | length unique < 4 = ConvexHull unique   -- degenerate: all points on hull
  | otherwise = case buildInitialTetra unique of
      Nothing    -> ConvexHull unique         -- degenerate (coplanar/collinear)
      Just faces ->
        let finalFaces = quickhull unique faces
            idxSet = foldl' (\s f -> Set.insert (hfA f)
                                   $ Set.insert (hfB f)
                                   $ Set.insert (hfC f) s)
                            Set.empty finalFaces
        in ConvexHull [ unique !! i | i <- Set.toList idxSet ]
  where
    unique = uniqueVertices pts

-- | Deduplicate vertices (within epsilon).
uniqueVertices :: [V3 Float] -> [V3 Float]
uniqueVertices = foldl' addIfNew []
  where
    addIfNew acc v
      | any (\u -> sqDist u v < eps * eps) acc = acc
      | otherwise = acc ++ [v]
    sqDist (V3 ax ay az) (V3 bx by bz) =
      let dx = ax - bx; dy = ay - by; dz = az - bz
      in dx*dx + dy*dy + dz*dz

-- | Build initial tetrahedron from the point set.
--   Returns Nothing if points are coplanar or collinear.
buildInitialTetra :: [V3 Float] -> Maybe [HullFace]
buildInitialTetra pts = do
  -- Find two most distant points along any axis
  let (iMin, iMax) = findExtremes pts
  -- Find point farthest from line (iMin, iMax)
  let lineDir = (pts !! iMax) ^-^ (pts !! iMin)
  iThird <- findFarthestFromLine pts (pts !! iMin) lineDir [iMin, iMax]
  -- Find point farthest from plane (iMin, iMax, iThird)
  let n = faceNormal (pts !! iMin) (pts !! iMax) (pts !! iThird)
  iFourth <- findFarthestFromPlane pts (pts !! iMin) n [iMin, iMax, iThird]
  -- Build 4 faces with consistent outward-pointing normals
  let center = ((pts !! iMin) ^+^ (pts !! iMax) ^+^
                (pts !! iThird) ^+^ (pts !! iFourth)) ^* 0.25
  Just $ orientFaces pts center
    [ (iMin, iMax, iThird)
    , (iMin, iThird, iFourth)
    , (iMin, iFourth, iMax)
    , (iMax, iFourth, iThird)
    ]

-- | Find the two most extreme points (max spread along any axis).
findExtremes :: [V3 Float] -> (Int, Int)
findExtremes pts =
  let indexed = zip [0..] pts
      -- Find extremes along each axis
      xMin = fst $ minimumBy (comparing (\(_, V3 x _ _) -> x)) indexed
      xMax = fst $ maximumBy (comparing (\(_, V3 x _ _) -> x)) indexed
      yMin = fst $ minimumBy (comparing (\(_, V3 _ y _) -> y)) indexed
      yMax = fst $ maximumBy (comparing (\(_, V3 _ y _) -> y)) indexed
      zMin = fst $ minimumBy (comparing (\(_, V3 _ _ z) -> z)) indexed
      zMax = fst $ maximumBy (comparing (\(_, V3 _ _ z) -> z)) indexed
      -- Pick the pair with greatest spread
      spread (i, j) = sqDist3 (pts !! i) (pts !! j)
      pairs = [(xMin, xMax), (yMin, yMax), (zMin, zMax)]
  in maximumBy (comparing spread) pairs

-- | Find the point farthest from a line through origin point with given direction.
findFarthestFromLine :: [V3 Float] -> V3 Float -> V3 Float -> [Int] -> Maybe Int
findFarthestFromLine pts origin dir exclude =
  let indexed = [ (i, distToLine (pts !! i) origin dir)
                | i <- [0 .. length pts - 1]
                , i `notElem` exclude ]
  in case indexed of
       [] -> Nothing
       _  -> let (bestIdx, bestDist) = maximumBy (comparing snd) indexed
             in if bestDist < eps then Nothing else Just bestIdx

-- | Distance from a point to a line (origin + direction).
distToLine :: V3 Float -> V3 Float -> V3 Float -> Float
distToLine p origin dir =
  let v = p ^-^ origin
      c = cross v dir
  in sqrt (dot c c) / max eps (sqrt (dot dir dir))

-- | Find the point farthest from a plane defined by a point and normal.
findFarthestFromPlane :: [V3 Float] -> V3 Float -> V3 Float -> [Int] -> Maybe Int
findFarthestFromPlane pts origin n exclude =
  let indexed = [ (i, abs (dot ((pts !! i) ^-^ origin) n))
                | i <- [0 .. length pts - 1]
                , i `notElem` exclude ]
  in case indexed of
       [] -> Nothing
       _  -> let (bestIdx, bestDist) = maximumBy (comparing snd) indexed
             in if bestDist < eps then Nothing else Just bestIdx

-- | Face normal (unnormalized) from three points (CCW winding).
faceNormal :: V3 Float -> V3 Float -> V3 Float -> V3 Float
faceNormal a b c = cross (b ^-^ a) (c ^-^ a)

-- | Build HullFace from indices, ensuring outward-pointing normal.
orientFaces :: [V3 Float] -> V3 Float -> [(Int, Int, Int)] -> [HullFace]
orientFaces pts center = map orient
  where
    orient (i, j, k) =
      let n = faceNormal (pts !! i) (pts !! j) (pts !! k)
          midFace = ((pts !! i) ^+^ (pts !! j) ^+^ (pts !! k)) ^* (1/3)
          toCenter = center ^-^ midFace
          -- If normal points toward center, flip winding
          (i', j', k', n') = if dot n toCenter > 0
                             then (i, k, j, faceNormal (pts !! i) (pts !! k) (pts !! j))
                             else (i, j, k, n)
          nn = normalize n'
          d  = dot nn (pts !! i')
      in HullFace i' j' k' nn d

-- | Quickhull: iteratively expand hull by processing points above each face.
quickhull :: [V3 Float] -> [HullFace] -> [HullFace]
quickhull pts initialFaces =
  let -- Assign each non-hull point to its visible face (farthest above)
      hullIdxs = Set.fromList $ concatMap (\f -> [hfA f, hfB f, hfC f]) initialFaces
      outsidePts = [ i | i <- [0 .. length pts - 1], not (Set.member i hullIdxs) ]
      assigned = assignPoints pts initialFaces outsidePts
  in iterate_ pts initialFaces assigned

-- | Assign outside points to the face they are farthest above.
--   Returns list of (faceIndex, [pointIndex]) pairs.
assignPoints :: [V3 Float] -> [HullFace] -> [Int] -> [[Int]]
assignPoints pts faces outside =
  let nFaces = length faces
      faceList = zip [0..] faces
      -- For each outside point, find which face it's above (if any)
      assignments = replicate nFaces []
      addPoint buckets ptIdx =
        case bestFace ptIdx of
          Nothing -> buckets
          Just fi -> updateAt fi (ptIdx:) buckets
      bestFace ptIdx =
        let p = pts !! ptIdx
            dists = [ (fi, dot (hfNormal f) p - hfDist f) | (fi, f) <- faceList ]
            above = filter (\(_, d) -> d > eps) dists
        in case above of
             [] -> Nothing
             _  -> Just $ fst $ maximumBy (comparing snd) above
  in foldl' addPoint assignments outside

-- | Update element at index in a list.
updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt _ _ []     = []
updateAt 0 f (x:xs) = f x : xs
updateAt n f (x:xs) = x : updateAt (n-1) f xs

-- | Iterative Quickhull expansion.
iterate_ :: [V3 Float] -> [HullFace] -> [[Int]] -> [HullFace]
iterate_ pts faces buckets
  | all null buckets = faces
  | otherwise =
      -- Find the bucket with the farthest point
      let faceBuckets = zip3 [0..] faces buckets
          nonEmpty = [ (fi, f, b) | (fi, f, b) <- faceBuckets, not (null b) ]
      in case nonEmpty of
           [] -> faces
           _  ->
             -- Pick first non-empty bucket, find farthest point in it
             let (_, face, bucket) = head nonEmpty
                 farthestPt = maximumBy (comparing (\i ->
                   dot (hfNormal face) (pts !! i) - hfDist face)) bucket
                 -- Find all faces visible from this point
                 (visible, hidden) = partition
                   (\f -> dot (hfNormal f) (pts !! farthestPt) - hfDist f > eps) faces
             in if null visible
                then faces  -- shouldn't happen, but safety
                else
                  -- Find horizon edges (edges of visible faces not shared with another visible)
                  let visSet = Set.fromList [ (hfA f, hfB f, hfC f) | f <- visible ]
                      edges f = [(hfA f, hfB f), (hfB f, hfC f), (hfC f, hfA f)]
                      allEdges = concatMap (\f -> map (\e -> (e, f)) (edges f)) visible
                      isHorizon ((a, b), _) =
                        not $ any (\f -> edgeIn (b, a) f) visible
                      horizonEdges = [ (a, b) | ((a, b), _) <- filter isHorizon allEdges ]
                      -- Create new faces from horizon edges to farthest point
                      center = computeCenter pts (hidden ++ visible)
                      newFaces = [ mkFace pts center a b farthestPt | (a, b) <- horizonEdges ]
                      allFaces = hidden ++ newFaces
                      -- Collect orphaned points from visible face buckets
                      visibleIdxs = Set.fromList $ map (\f -> (hfA f, hfB f, hfC f)) visible
                      orphanedPts = concat [ b
                                           | (_, f, b) <- faceBuckets
                                           , (hfA f, hfB f, hfC f) `Set.member` visibleIdxs ]
                      -- Filter out the point we just added
                      orphaned' = filter (/= farthestPt) orphanedPts
                      newBuckets = assignPoints pts allFaces orphaned'
                  in iterate_ pts allFaces newBuckets

-- | Check if edge (a,b) appears in a face.
edgeIn :: (Int, Int) -> HullFace -> Bool
edgeIn (a, b) f =
  (hfA f == a && hfB f == b) ||
  (hfB f == a && hfC f == b) ||
  (hfC f == a && hfA f == b)

-- | Compute centroid of all hull vertices.
computeCenter :: [V3 Float] -> [HullFace] -> V3 Float
computeCenter pts faces =
  let idxs = Set.toList $ foldl' (\s f -> Set.insert (hfA f)
                                        $ Set.insert (hfB f)
                                        $ Set.insert (hfC f) s) Set.empty faces
      n = fromIntegral (length idxs) :: Float
  in foldl' (^+^) (V3 0 0 0) (map (pts !!) idxs) ^* (1/n)

-- | Make a hull face with outward-pointing normal.
mkFace :: [V3 Float] -> V3 Float -> Int -> Int -> Int -> HullFace
mkFace pts center i j k =
  let n = faceNormal (pts !! i) (pts !! j) (pts !! k)
      midFace = ((pts !! i) ^+^ (pts !! j) ^+^ (pts !! k)) ^* (1/3)
      toCenter = center ^-^ midFace
      (i', j', k', n') = if dot n toCenter > 0
                          then (i, k, j, faceNormal (pts !! i) (pts !! k) (pts !! j))
                          else (i, j, k, n)
      nn = normalize n'
      d  = dot nn (pts !! i')
  in HullFace i' j' k' nn d

-- | Squared distance between two points.
sqDist3 :: V3 Float -> V3 Float -> Float
sqDist3 a b = let d = a ^-^ b in dot d d

-- ---------------------------------------------------------------------------
-- Convexity testing
-- ---------------------------------------------------------------------------

-- | Test if a set of points is already convex.
--   Computes convex hull and checks if all input vertices are on the hull.
isConvex :: [V3 Float] -> Bool
isConvex pts =
  let unique = uniqueVertices pts
      hull   = convexHull3D unique
  in length (chVertices hull) >= length unique

-- | Test if a TriMesh is convex.
isConvexMesh :: TriMesh -> Bool
isConvexMesh tm = isConvex (extractPositions tm)

-- | Extract V3 positions from a TriMesh.
extractPositions :: TriMesh -> [V3 Float]
extractPositions tm =
  let pos = tmPositions tm
      n   = VU.length pos `div` 3
  in [ V3 (pos VU.! (i*3)) (pos VU.! (i*3+1)) (pos VU.! (i*3+2))
     | i <- [0 .. n-1] ]
