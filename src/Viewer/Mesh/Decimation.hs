{-# LANGUAGE BangPatterns #-}

-- | Mesh-decimation arc (2026-06-07): derive a visually-honest, lower-vertex
-- distance LOD by per-submesh GRID-WELD (vertex clustering) from a higher-quality
-- source LOD — replacing Second Life's own LOW/LOWEST LODs, which drop/merge whole
-- submeshes into toothpicks/ovoids and so were capped out at MEDIUM by the reconciler.
--
-- WHY GRID-WELD (not triangle-stride): stride deletes whole faces on a fixed cadence
-- and shatters thin features (hems, straps, fingers) into the exact LOWEST-class shards
-- yeuph banned. Grid-weld MERGES nearby vertices instead, preserving silhouette far
-- better, and is dependency-free pure Haskell.
--
-- SKINNING SAFETY — DOMINANT-ENDPOINT VERBATIM COPY: each welded cell keeps ONE real
-- source vertex (the one with the largest primary bone weight), copying its full
-- 'PBRVertex' AND its 'BoneWeight' verbatim as a unit. There is NO averaging, NO top-4
-- reselection, NO weight renormalization — so 'spvJointIndices' (absolute palette slots)
-- and 'spvJointWeights' (already clamp+normalized by the artist) survive exactly. This
-- makes spindly/ovoid skinning impossible and means the joint-overflow lane cannot worsen
-- (no new joint reference is ever introduced). Normals/tangents are likewise carried
-- verbatim from the representative (a real surface normal, approximately correct at the
-- level-1 distance band where this LOD is used). Topology-aware normal/tangent RECOMPUTE
-- is a deferred refinement (see the build plan §3) — verbatim is the NaN-free v1 default.
--
-- INVARIANTS (asserted by Viewer.Properties): submesh count + order preserved;
-- 'msVertices'/'msWeights' length lockstep (so decodeMeshLODSimple never silently
-- substitutes defaultBoneWeight on a mismatch); every output index is submesh-LOCAL and
-- in range; surviving triangles are non-degenerate; a submesh that would empty under an
-- over-coarse cell falls back UNDECIMATED rather than shipping a shard or a vanished face.
--
-- The decimator runs on the PARSED 'MeshLOD' ('[MeshSubmesh]', pre-merge); the existing
-- 'decodeMeshLODSimple' then does the global @+vOff@ renumber, BSM application, joint
-- remap, and Word16 overflow guard. So we emit submesh-LOCAL indices (NOT pre-offset).
module Viewer.Mesh.Decimation
  ( decimateMeshLODGridWeld
  , decimateMeshLODGridWeldStats
  , decimateSubmeshGridWeld
  ) where

import           Data.List (foldl', sort)
import qualified Data.Map.Strict as Map
import           Data.Word (Word16)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS

import           Renderer.Types (PBRVertex(..))
import           Viewer.MeshDecode (MeshLOD(..), MeshSubmesh(..), BoneWeight(..), defaultBoneWeight)

-- | Grid-cell floor (metres) so a near-zero AABB diagonal on a tiny submesh can't
-- produce a degenerate cell that welds everything to one vertex.
minCellMeters :: Float
minCellMeters = 0.005

-- | Decimate every submesh of a 'MeshLOD' by grid-weld, preserving submesh count + order.
-- 'cellFrac' = grid-cell size as a fraction of each submesh's AABB diagonal (≈0.018 default).
{-# INLINE decimateMeshLODGridWeld #-}
decimateMeshLODGridWeld :: Float -> MeshLOD -> MeshLOD
decimateMeshLODGridWeld cellFrac = fst . decimateMeshLODGridWeldStats cellFrac

-- | As 'decimateMeshLODGridWeld', but also returns the count of submeshes that fell back
-- to UNDECIMATED (cell too coarse → would have emptied the submesh). A nonzero count is
-- the over-coarsening signal the @[SynthLOD]@ telemetry surfaces for cellFrac tuning.
{-# INLINE decimateMeshLODGridWeldStats #-}
decimateMeshLODGridWeldStats :: Float -> MeshLOD -> (MeshLOD, Int)
decimateMeshLODGridWeldStats cellFrac ml =
  let results = map (decimateSubmeshGridWeld cellFrac) (mlSubmeshes ml)
      subs'   = map fst results
      !undec  = length (filter snd results)
  in (ml { mlSubmeshes = subs' }, undec)

-- | Per-submesh grid-weld. Returns @(decimatedSubmesh, fellBackUndecimated)@ where the
-- Bool is True only when an over-coarse cell would have emptied a non-empty submesh and we
-- returned the ORIGINAL (never a shard, never empty).
{-# INLINE decimateSubmeshGridWeld #-}
decimateSubmeshGridWeld :: Float -> MeshSubmesh -> (MeshSubmesh, Bool)
decimateSubmeshGridWeld cellFrac sm
  | nv == 0 || VS.null ix = (sm, False)   -- nothing to weld; keep as-is (not a fallback)
  | newTriCount == 0      = (sm, True)    -- would empty the submesh → keep ORIGINAL, flag it
  | otherwise             =
      ( sm { msVertices = newVerts
           , msIndices  = newIdx
           , msWeights  = newWeights }    -- msNormalizedScale carried verbatim by the record update
      , False )
  where
    vs = msVertices sm
    ix = msIndices sm
    nv = VS.length vs

    -- O(1) weight access (msWeights is a list 1:1 with msVertices when present).
    mwv = fmap V.fromList (msWeights sm)
    weightAt i = case mwv of
      Just wv | i >= 0 && i < V.length wv -> wv V.! i
      _                                   -> defaultBoneWeight
    primaryW i = let BoneWeight _ (w0,_,_,_) = weightAt i in w0

    -- AABB over positions → per-submesh-relative cell size (auto-scales to garment size).
    (mn, mx) = aabb vs
    diag     = vdist mn mx
    cell     = max (diag * cellFrac) minCellMeters

    keyOf i = let (px,py,pz) = pvPos (vs `VS.unsafeIndex` i)
              in ( floor (px / cell) :: Int
                 , floor (py / cell) :: Int
                 , floor (pz / cell) :: Int )

    -- Cell → representative SOURCE index (largest primary weight; tie → lowest index).
    cellMap :: Map.Map (Int,Int,Int) Int
    cellMap = foldl' (\m i -> Map.insertWith pickRep (keyOf i) i m) Map.empty [0 .. nv - 1]
    pickRep newI oldI               -- insertWith f gives (newValue, oldValue)
      | primaryW newI >  primaryW oldI = newI
      | primaryW newI <  primaryW oldI = oldI
      | otherwise                      = min newI oldI

    -- Compact new vertex order = sorted representative source indices.
    repList     = sort (Map.elems cellMap)
    repIndexMap = Map.fromList (zip repList [0 :: Int ..])
    remap i = repIndexMap Map.! (cellMap Map.! keyOf i)   -- total: every i is in cellMap

    -- Representative vertices/weights copied VERBATIM, lockstep (length == length repList).
    newVerts   = VS.fromList [ vs `VS.unsafeIndex` r | r <- repList ]
    newWeights = case msWeights sm of
                   Just _  -> Just [ weightAt r | r <- repList ]
                   Nothing -> Nothing

    -- Remap + drop degenerate (post-weld zero-area) triangles. Emit submesh-LOCAL indices.
    numTris = VS.length ix `div` 3
    tris = [ (a,b,c)
           | t <- [0 .. numTris - 1]
           , let a = remap (fromIntegral (ix `VS.unsafeIndex` (3*t)))
                 b = remap (fromIntegral (ix `VS.unsafeIndex` (3*t+1)))
                 c = remap (fromIntegral (ix `VS.unsafeIndex` (3*t+2)))
           , a /= b, b /= c, a /= c ]
    newTriCount = length tris
    newIdx :: VS.Vector Word16
    newIdx = VS.fromList
      (concatMap (\(a,b,c) -> [fromIntegral a, fromIntegral b, fromIntegral c]) tris)

-- | Axis-aligned bounding box over vertex positions. Caller guarantees @vs@ non-empty.
aabb :: VS.Vector PBRVertex -> ((Float,Float,Float),(Float,Float,Float))
aabb vs =
  let p0 = pvPos (VS.head vs)
      step (!mn, !mx) v =
        let (x,y,z)         = pvPos v
            (mnx,mny,mnz)   = mn
            (mxx,mxy,mxz)   = mx
        in ( (min mnx x, min mny y, min mnz z)
           , (max mxx x, max mxy y, max mxz z) )
  in VS.foldl' step (p0, p0) vs

-- | Euclidean distance between two points.
vdist :: (Float,Float,Float) -> (Float,Float,Float) -> Float
vdist (ax,ay,az) (bx,by,bz) =
  let dx = ax - bx; dy = ay - by; dz = az - bz
  in sqrt (dx*dx + dy*dy + dz*dz)
