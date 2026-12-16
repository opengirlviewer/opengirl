{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE BangPatterns #-}
-- | Water surface plane: GPU buffers + per-frame draw submission.
--
-- Phase 2 ship (water-arc): tessellated 64×64-cell grid (65×65 verts =
-- 4225 verts, 24576 indices) — supplies the per-vertex sampling density
-- the Gerstner vertex shader needs to express 3D wave displacement
-- without aliasing the largest wave (50 m wavelength) at our 16-m grid
-- cell size.
--
-- Mesh-local y is always 0; vertical world Y is set by the model matrix
-- (camera-tracked translation to (cameraX, waterHeightEngineY, cameraZ)).
-- Vertex displacement happens entirely in water.vert from the Gerstner
-- summation, not in the buffer data.
module Viewer.WaterPlane
  ( WaterPlaneState
  , initWaterPlane
  , submitWaterDraws
  , destroyWaterPlane
  ) where

import Data.Word (Word16, Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (poke)
import Linear (V4(..))

import Renderer.FFI
  ( rendererSubmitWaterDraws
  , rendererDestroyBuffer
  )
import Renderer.Types
  ( BufferHandle
  , PBRVertex(..)
  , DrawCommand(..)
  , defaultDrawCommand
  , RenderLayer(..)
  , pattern INVALID_MATERIAL
  )
import Viewer.Materials (createVertexBuffer, createIndexBuffer)

-- | Opaque handle for the water plane's GPU buffers, allocated once at init.
data WaterPlaneState = WaterPlaneState
  { wpsVB         :: !BufferHandle
  , wpsIB         :: !BufferHandle
  , wpsVertexCount :: !Word32
  , wpsIndexCount  :: !Word32
  }

-- | Half-extent of the grid in world meters. ±512 m → 1024×1024 m total
-- footprint, comfortably outside any draw-distance BG supports on BoxName's
-- iGPU baseline (~64 m DD).
halfExtent :: Float
halfExtent = 512.0

-- | Grid cell count per axis. 64 cells → 65 verts per axis → 4225 verts +
-- 24576 indices. With ±512 m extent that's 16 m per cell, ¼ of the 50 m
-- swell wavelength — enough resolution for Gerstner without aliasing.
gridCells :: Int
gridCells = 64

-- | Build VB + IB for the tessellated water grid (mesh-local y = 0).
initWaterPlane :: IO WaterPlaneState
initWaterPlane = do
  let n      = gridCells               -- cell count per axis
      verts  = n + 1                   -- vert count per axis (65)
      step   = (halfExtent * 2.0) / fromIntegral n
      pos i  = -halfExtent + fromIntegral i * step
      mkVert i j =
        let !x  = pos j
            !z  = pos i
            !uv = (fromIntegral j / fromIntegral n,
                   fromIntegral i / fromIntegral n)
        in PBRVertex (x, 0, z) (0, 1, 0) uv (1, 0, 0, 1) (255, 255, 255, 255)
      vs = [ mkVert i j | i <- [0 .. n], j <- [0 .. n] ]
      -- Indices: 2 triangles per cell, CCW from top.
      -- Vert layout: row-major, vert(i,j) = i * verts + j.
      idxs :: [Word16]
      idxs = concat
        [ let a = fromIntegral (i       * verts + j)       :: Word16
              b = fromIntegral (i       * verts + (j + 1)) :: Word16
              c = fromIntegral ((i + 1) * verts + (j + 1)) :: Word16
              d = fromIntegral ((i + 1) * verts + j)       :: Word16
          in [a, b, c, a, c, d]
        | i <- [0 .. n - 1], j <- [0 .. n - 1]
        ]
  vb <- createVertexBuffer vs
  ib <- createIndexBuffer idxs
  return $ WaterPlaneState
    { wpsVB          = vb
    , wpsIB          = ib
    , wpsVertexCount = fromIntegral (length vs)
    , wpsIndexCount  = fromIntegral (length idxs)
    }

-- | Free the GPU buffers. Called at shutdown.
destroyWaterPlane :: WaterPlaneState -> IO ()
destroyWaterPlane s = do
  rendererDestroyBuffer (wpsVB s)
  rendererDestroyBuffer (wpsIB s)

-- | Submit one water-plane draw for this frame.
--
-- @cameraXZ@ — camera position in engine coords (X, Z) used to slide the
-- plane so its centre tracks the camera. Hides the 1024-m horizontal edge.
--
-- @waterHeightEngineY@ — water surface y-coord in engine coords (already
-- converted from SL Z by caller via `slToEnginePos`).
submitWaterDraws :: WaterPlaneState -> (Float, Float) -> Float -> IO ()
submitWaterDraws s (camX, camZ) waterHeightEngineY = do
  let model = V4 (V4 1 0 0 camX)
                 (V4 0 1 0 waterHeightEngineY)
                 (V4 0 0 1 camZ)
                 (V4 0 0 0 1)
      dc = defaultDrawCommand
        { dcVertexBuffer = wpsVB s
        , dcIndexBuffer  = wpsIB s
        , dcVertexCount  = wpsVertexCount s
        , dcIndexCount   = wpsIndexCount s
        , dcMaterial     = INVALID_MATERIAL
        , dcModelMatrix  = model
        , dcWorldCenter  = (camX, waterHeightEngineY, camZ)
        , dcWorldRadius  = halfExtent * 1.5  -- ensures frustum-culling keeps it
        , dcRenderLayer  = RenderTransparent
        , dcIndex32      = False
        }
  alloca $ \p -> do
    poke p dc
    rendererSubmitWaterDraws p 1
