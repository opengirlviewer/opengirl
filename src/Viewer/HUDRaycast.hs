{-# LANGUAGE BangPatterns #-}
-- | Viewer.HUDRaycast — exact face + surface-ST for HUD mesh touches.
--
-- The HUD tap path (M2, 2026-07-10) estimated llDetectedTouchFace\/ST from the
-- prim's bounding box (@hitS@\/@hitT@ from @soScaleY@\/@soScaleZ@ in
-- 'Viewer.HUDInteraction.handleHUDPick'). For MESH HUDs the mesh geometry does
-- not fill the scale box, so T saturated toward 0\/1 (live data 2026-07-10:
-- 29% of 320 taps pinned at the extremes) and buttons resolved to the wrong
-- script region. This module raycasts the actual mesh in HUD ortho space:
-- inverse-transform the click ray into mesh-local coordinates, Möller–Trumbore
-- over each face's triangles, and interpolate the winning triangle's vertex UVs
-- barycentrically — the mesh UV IS the SL surface coordinate for mesh faces.
--
-- Coordinate chain (per PrimGeom.buildHUDModelMatrix): the model matrix maps
-- mesh-local (decoder output, soScale folded in) to HUD ortho-world where
-- X∈[-aspect\/2,aspect\/2], Y∈[-0.5,0.5] and Z is the ortho view axis (camera at
-- Z=-hudDepth looking +Z). The click is a point in that plane; the ray is that
-- point with direction +Z. UV caveat: MeshDecode.dequantizeTC flips V to
-- Vulkan V-down, and llDetectedTouchST is V-up, so we emit @t = 1 - v@.
--
-- Fallbacks (caller keeps the bbox estimate): rigged meshes (dmStaticVerts is
-- empty for rigged assets, and raycasting rest-pose verts would be wrong
-- anyway), asset not on disk, decode failure, or no triangle hit.
--
-- Face-index caveat (accepted, documented): dmRanges order equals the TE face
-- index EXCEPT when the decoder drops NoGeometry submeshes (default
-- preserveSubmeshSlots OFF shifts later indices). Button HUDs virtually never
-- ship NoGeometry submeshes; if one surfaces, the fix is decode-side slot
-- preservation, not here.
module Viewer.HUDRaycast
  ( raycastHudMeshCached
  , raycastHudMesh
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Storable as VS
import System.IO.Unsafe (unsafePerformIO)
import Linear (M44, V3(..), V4(..), (!*), inv44, cross, dot)

import LLCommon.UUID (LLUUID)
import Renderer.Types (PBRVertex(..))
import Viewer.SceneTypes (SceneObject(..))
import Viewer.MeshCache (MeshCache, DecodedMesh(..), loadDecodedMeshForOcclusion)

-- | Decode memo: taps re-raycast on every press; the disk decode is sub-ms but
-- not free. Keyed by mesh UUID; a handful of HUD meshes exist per outfit,
-- capped defensively so a pathological session can't grow it unbounded.
{-# NOINLINE hudMeshMemoRef #-}
hudMeshMemoRef :: IORef (Map.Map LLUUID DecodedMesh)
hudMeshMemoRef = unsafePerformIO (newIORef Map.empty)

memoCap :: Int
memoCap = 32

-- | Memoized entry point for the pick path: resolve the hit prim's mesh
-- CPU-side (disk-cache decode, memoized) and raycast it. Nothing = caller
-- falls back to the bbox ST estimate.
raycastHudMeshCached
  :: MeshCache
  -> SceneObject      -- ^ the hit prim (its soMeshID names the asset)
  -> M44 Float        -- ^ mesh-local -> HUD-world model matrix (pre-drag-offset)
  -> (Float, Float)   -- ^ click point in HUD-world XY (drag\/snap delta removed)
  -> IO (Maybe (Int, Float, Float))  -- ^ (TE face, s, t) — t already V-up
raycastHudMeshCached meshCache so mm clickPt = case soMeshID so of
  Nothing  -> pure Nothing
  Just mid -> do
    memo <- readIORef hudMeshMemoRef
    mdm <- case Map.lookup mid memo of
      Just dm -> pure (Just dm)
      Nothing -> do
        mdm' <- loadDecodedMeshForOcclusion meshCache mid
        case mdm' of
          Just dm -> modifyIORef' hudMeshMemoRef $ \m ->
            Map.insert mid dm (if Map.size m >= memoCap then Map.empty else m)
          Nothing -> pure ()
        pure mdm'
    pure (mdm >>= raycastHudMesh mm clickPt)

-- | Pure ray/mesh intersection in HUD ortho space. Returns the NEAREST hit's
-- (face index, s, t). No backface culling — HUD meshes freely mix windings and
-- a back-facing hit still names the right button region.
raycastHudMesh :: M44 Float -> (Float, Float) -> DecodedMesh -> Maybe (Int, Float, Float)
raycastHudMesh mm (cx, cy) dm
  | dmIsRigged dm             = Nothing
  | VS.null (dmStaticVerts dm) = Nothing
  | otherwise =
      let inv = inv44 mm
          -- Ray in HUD-world: origin on the click point well behind the HUD
          -- depth range ([0, hudDepth=2]), direction +Z (the ortho view axis).
          V4 ox oy oz _ = inv !* V4 cx cy (-4.0) 1
          V4 dx dy dz _ = inv !* V4 0  0  1     0
          !o = V3 ox oy oz
          !d = V3 dx dy dz
          verts  = dmStaticVerts dm
          idxs   = dmIdxs dm
          nVerts = VS.length verts
          nIdxs  = VS.length idxs
          pos i = let (x, y, z) = pvPos (verts `VS.unsafeIndex` i) in V3 x y z
          -- Möller–Trumbore, double-sided; epsilon-padded barycentric bounds so
          -- an edge-exact tap on a shared boundary still hits one triangle.
          hitTri !i0 !i1 !i2 =
            let p0 = pos i0
                e1 = pos i1 - p0
                e2 = pos i2 - p0
                pv = d `cross` e2
                det = e1 `dot` pv
            in if abs det < 1e-9 then Nothing else
               let invDet = 1 / det
                   tv = o - p0
                   u = (tv `dot` pv) * invDet
               in if u < -1e-4 || u > 1.0001 then Nothing else
                  let qv = tv `cross` e1
                      v = (d `dot` qv) * invDet
                  in if v < -1e-4 || u + v > 1.0001 then Nothing else
                     let tRay = (e2 `dot` qv) * invDet
                     in if tRay <= 0 then Nothing else Just (tRay, u, v)
          clamp01 x = max 0.0 (min 1.0 x)
          hits =
            [ (tRay, fi, s, t)
            | (fi, (start, count)) <- zip [0 ..] (dmRanges dm)
            , triBase <- [0, 3 .. count - 3]
            , let j = start + triBase
            , j >= 0 && j + 2 < nIdxs
            , let i0 = fromIntegral (idxs `VS.unsafeIndex` j)
                  i1 = fromIntegral (idxs `VS.unsafeIndex` (j + 1))
                  i2 = fromIntegral (idxs `VS.unsafeIndex` (j + 2))
            , i0 < nVerts && i1 < nVerts && i2 < nVerts
            , Just (tRay, u, v) <- [hitTri i0 i1 i2]
            , let w = 1 - u - v
                  (u0, v0) = pvTexCoord (verts `VS.unsafeIndex` i0)
                  (u1, v1) = pvTexCoord (verts `VS.unsafeIndex` i1)
                  (u2, v2) = pvTexCoord (verts `VS.unsafeIndex` i2)
                  s = clamp01 (w * u0 + u * u1 + v * u2)
                  -- decoder stores Vulkan V-down; llDetectedTouchST is V-up
                  t = clamp01 (1 - (w * v0 + u * v1 + v * v2))
            ]
      in case hits of
           [] -> Nothing
           _  -> let (_, fi, s, t) = minimum hits in Just (fi, s, t)
{-# INLINABLE raycastHudMesh #-}
