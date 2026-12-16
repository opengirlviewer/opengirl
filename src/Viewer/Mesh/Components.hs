{-# LANGUAGE StrictData #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Connected component detection for triangle meshes.
--   Uses union-find on triangle adjacency (shared edges).
module Viewer.Mesh.Components
  ( -- * Connected components
    connectedComponents
  , splitComponents
  ) where

import Data.Word (Word32)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import qualified Data.Map.Strict as Map
import qualified Data.IntMap.Strict as IntMap
import Control.Monad (forM_)
import Control.Monad.ST (runST, ST)

import Viewer.Mesh.Types

-- | An edge key: ordered pair of vertex indices.
type Edge = (Word32, Word32)

mkEdge :: Word32 -> Word32 -> Edge
mkEdge a b = if a <= b then (a, b) else (b, a)

-- | Find connected components in a triangle mesh by edge adjacency.
--   Returns a list of index lists — each list contains the triangle numbers
--   belonging to one component.
connectedComponents :: TriMesh -> [[Int]]
connectedComponents tm =
  let idxs = tmIndices tm
      nTris = VU.length idxs `div` 3
  in if nTris == 0
     then []
     else runST $ do
       -- Union-Find arrays
       parent <- VUM.generate nTris id
       rank_  <- VUM.replicate nTris (0 :: Int)

       -- Build edge → triangle map, union triangles sharing an edge
       let edgeMap = buildEdgeMap idxs nTris
       forM_ (Map.elems edgeMap) $ \tris ->
         case tris of
           (t1:rest) -> forM_ rest $ \t2 -> ufUnion parent rank_ t1 t2
           _ -> return ()

       -- Collect components
       compMap <- foldM' (\acc i -> do
         r <- ufFind parent i
         return $ IntMap.insertWith (++) r [i] acc
         ) IntMap.empty [0 .. nTris - 1]

       return $ IntMap.elems compMap

-- | Strict foldM over a list.
foldM' :: Monad m => (a -> b -> m a) -> a -> [b] -> m a
foldM' _ z []     = return z
foldM' f z (x:xs) = do z' <- f z x; foldM' f z' xs

-- | Build map from edge → list of triangle indices that share that edge.
buildEdgeMap :: VU.Vector Word32 -> Int -> Map.Map Edge [Int]
buildEdgeMap idxs nTris =
  foldl' addTriEdges Map.empty [0 .. nTris - 1]
  where
    addTriEdges m tri =
      let base = tri * 3
          i0 = idxs VU.! base
          i1 = idxs VU.! (base + 1)
          i2 = idxs VU.! (base + 2)
      in Map.insertWith (++) (mkEdge i0 i1) [tri]
       $ Map.insertWith (++) (mkEdge i1 i2) [tri]
       $ Map.insertWith (++) (mkEdge i2 i0) [tri] m

-- | Union-Find: find with path compression.
ufFind :: VUM.MVector s Int -> Int -> ST s Int
ufFind parent i = do
  p <- VUM.read parent i
  if p == i
    then return i
    else do
      r <- ufFind parent p
      VUM.write parent i r
      return r

-- | Union-Find: union by rank.
ufUnion :: VUM.MVector s Int -> VUM.MVector s Int -> Int -> Int -> ST s ()
ufUnion parent rank_ a b = do
  ra <- ufFind parent a
  rb <- ufFind parent b
  if ra == rb
    then return ()
    else do
      rankA <- VUM.read rank_ ra
      rankB <- VUM.read rank_ rb
      if rankA < rankB
        then VUM.write parent ra rb
        else if rankA > rankB
          then VUM.write parent rb ra
          else do
            VUM.write parent rb ra
            VUM.write rank_ ra (rankA + 1)

-- | Split a TriMesh into its connected components.
--   Returns a list of TriMeshes, one per component.
splitComponents :: TriMesh -> [TriMesh]
splitComponents tm =
  let comps = connectedComponents tm
  in case comps of
       []  -> []
       [_] -> [tm]   -- Single component, return as-is
       _   -> map (extractComponent tm) comps

-- | Extract a subset of triangles from a mesh.
extractComponent :: TriMesh -> [Int] -> TriMesh
extractComponent tm triIdxs =
  let srcIdx = tmIndices tm
      srcPos = tmPositions tm
      srcNrm = tmNormals tm
      srcTex = tmTexCoords tm
      hasNormals = not (VU.null srcNrm)
      hasTexCoords = not (VU.null srcTex)

      -- Collect all unique vertex indices used by these triangles
      usedSet :: Map.Map Word32 ()
      usedSet = foldl' (\s tri ->
        let base = tri * 3
            i0 = srcIdx VU.! base
            i1 = srcIdx VU.! (base + 1)
            i2 = srcIdx VU.! (base + 2)
        in Map.insert i0 () $ Map.insert i1 () $ Map.insert i2 () s
        ) Map.empty triIdxs

      -- Build old→new vertex index mapping
      vertList = Map.keys usedSet
      remap = Map.fromList $ zip vertList [0 :: Word32 ..]
      nVerts = length vertList

      -- R2-06: vi is an untrusted glTF index VALUE (the glTF loader emits raw
      -- indices with no <nVerts check), so srcPos/srcNrm/srcTex VU.! (vi*..)
      -- could read past the source array → an exception inside the unguarded
      -- runDecomposition forkIO → silent worker death + a hung Decompose UI.
      -- Clamp an out-of-range component read to 0 (a malformed mesh yields a
      -- degenerate vertex, never a crash).
      -- Build new position array
      newPos = VU.generate (nVerts * 3) $ \i ->
        let vi = fromIntegral (vertList !! (i `div` 3)) :: Int
            j  = vi * 3 + (i `mod` 3)
        in if j >= 0 && j < VU.length srcPos then srcPos VU.! j else 0

      -- Build new normal array
      newNrm = if hasNormals
               then VU.generate (nVerts * 3) $ \i ->
                 let vi = fromIntegral (vertList !! (i `div` 3)) :: Int
                     j  = vi * 3 + (i `mod` 3)
                 in if j >= 0 && j < VU.length srcNrm then srcNrm VU.! j else 0
               else VU.empty

      -- Build new texcoord array
      newTex = if hasTexCoords
               then VU.generate (nVerts * 2) $ \i ->
                 let vi = fromIntegral (vertList !! (i `div` 2)) :: Int
                     j  = vi * 2 + (i `mod` 2)
                 in if j >= 0 && j < VU.length srcTex then srcTex VU.! j else 0
               else VU.empty

      -- Build new index array
      newIdxs = VU.fromList $ concatMap (\tri ->
        let base = tri * 3
            i0 = srcIdx VU.! base
            i1 = srcIdx VU.! (base + 1)
            i2 = srcIdx VU.! (base + 2)
        in [ remap Map.! i0, remap Map.! i1, remap Map.! i2 ]
        ) triIdxs

  in TriMesh newPos newNrm newTex newIdxs
