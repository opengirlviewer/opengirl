{-# LANGUAGE OverloadedStrings #-}
-- | GPU resource creation: vertex/index buffers, material variants.
module Viewer.Materials
  ( -- * Buffer creation
    createVertexBuffer, createIndexBuffer
  , createPrimBuffers
    -- * Material creation
  , createSimpleMaterial, createTexturedMaterial
  , createTexturedMaterialWithUV, createTexturedMaterialWithColor
  , createTexturedMaterialWithColorUV
  , createTexturedMaterialWith, createTexturedMaterialWith'
  , createTexturedMaterialWithColorXform, khrToCenterXform
    -- * Alpha-mode-aware variants (world foliage soft alpha-blend)
  , createTexturedMaterialWithColorA, createTexturedMaterialWithUVA
  , createTexturedMaterialWithColorUVA, createTexturedMaterialWithColorXformA
    -- * Default texture entry
  , defaultTE
    -- * TE property checks
  , hasNonDefaultUV, hasNonDefaultColor, hasFullbrightOrGlow
    -- * Legacy TE tint -> linear (twin of draw_builder.cpp legacyTintToParams)
  , linearizeTint
    -- * TE cache keys
  , teFBGlowKey, teUVKey, teColorKey
    -- * Keeping a material's number
  , rememberMaterial
    -- * Material cache destroy-drain (session-17 Option E)
  , queueMatCacheDestroy, queueMaterialsDestroy
  ) where

import Control.Monad (unless, when)
import Data.Bits (shiftR)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word64)
import Foreign
import Foreign.C.Types (CInt)
import GHC.Float (castFloatToWord32)
import qualified Data.ByteString as BS
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (nullUUID)
import LLPrimitive.TextureEntry (LLTextureEntry(..), teGetFullbright)
import Renderer.FFI (rendererCreateBuffer, rendererCreateMaterial, rendererQueueMaterialDestroyBatch, enginePrimFillTangents)
import Renderer.Types
import Viewer.Volume (primTangentsEnabled)

-- ================================================================
-- GPU Resource Helpers
-- ================================================================

{-# INLINE createVertexBuffer #-}
createVertexBuffer :: [PBRVertex] -> IO BufferHandle
createVertexBuffer verts = do
  let count = length verts
      byteSize = count * sizeOf (undefined :: PBRVertex)
  allocaBytes byteSize $ \p -> do
    mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] verts)
    rendererCreateBuffer 0 (fromIntegral byteSize) (castPtr p)

{-# INLINE createIndexBuffer #-}
createIndexBuffer :: [Word16] -> IO BufferHandle
createIndexBuffer idxs = do
  let count = length idxs
      byteSize = count * sizeOf (undefined :: Word16)
  allocaBytes byteSize $ \p -> do
    mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] idxs)
    rendererCreateBuffer 1 (fromIntegral byteSize) (castPtr p)

-- | [PRIMTAN-CPP] (lane-MAT 2026-10-17) Vertex + index buffers of a generated prim volume, with its
-- per-vertex tangents filled in C++ (engine/prim_tangents.cpp, the port of Volume.hs withSweepTangents)
-- over the poked vertex array before upload. @capRange@ = 'vmCapRange'. Each array is poked once; the
-- index array feeds both the fill and the index buffer. Same creation order as before (vertex buffer, then
-- index buffer). OPENGIRL_PRIM_TANGENTS=0 skips the fill (the constant T = (1,0,0,1), PRIMTAN's NEG arm).
-- PIN_RENDER: runs inside the buffer-create node; the C++ works on POD the render thread has already forced.
{-# INLINE createPrimBuffers #-}
createPrimBuffers :: [PBRVertex] -> [Word16] -> (Int, Int) -> IO (BufferHandle, BufferHandle)
createPrimBuffers verts idxs (capLo, capHi) = do
  let nv = length verts
      ni = length idxs
      vStride = sizeOf (undefined :: PBRVertex)
      vBytes = nv * vStride
      iBytes = ni * sizeOf (undefined :: Word16)
  allocaBytes vBytes $ \vp -> allocaBytes iBytes $ \ip -> do
    mapM_ (\(i, v) -> pokeElemOff vp i v) (zip [0..] verts)
    mapM_ (\(i, x) -> pokeElemOff ip i x) (zip [0..] idxs)
    when (primTangentsEnabled && nv > 0) $ do
      rc <- enginePrimFillTangents (castPtr vp) (fromIntegral nv) (fromIntegral vStride)
                                   ip (fromIntegral ni) (fromIntegral capLo) (fromIntegral capHi)
      when (rc /= 0) $ primTanNoteFailure rc nv ni capLo capHi
    vb <- rendererCreateBuffer 0 (fromIntegral vBytes) (castPtr vp)
    ib <- rendererCreateBuffer 1 (fromIntegral iBytes) (castPtr ip)
    pure (vb, ib)

-- | [PRIMTAN-CPP] a non-zero fill return leaves that volume's constant T; logged (first 8), never fatal.
{-# NOINLINE primTanFailRef #-}
primTanFailRef :: IORef Int
primTanFailRef = unsafePerformIO (newIORef 0)

{-# INLINE primTanNoteFailure #-}
primTanNoteFailure :: CInt -> Int -> Int -> Int -> Int -> IO ()
primTanNoteFailure rc nv ni capLo capHi = do
  k <- readIORef primTanFailRef
  writeIORef primTanFailRef (k + 1)
  when (k < 8) $ putStrLn $ "[PRIMTAN-CPP] fill rc=" ++ show rc ++ " nv=" ++ show nv ++ " ni=" ++ show ni
    ++ " cap=" ++ show capLo ++ ".." ++ show capHi ++ " (constant T kept)"

{-# INLINE createSimpleMaterial #-}
createSimpleMaterial :: (Float,Float,Float,Float) -> Float -> Float -> IO MaterialHandle
createSimpleMaterial (r,g,b,a) metallic roughness =
  alloca $ \p -> do
    poke p defaultMaterialParams
      { mpBaseColor = (r, g, b, a)
      , mpMetallic  = metallic
      , mpRoughness = roughness
      }
    rendererCreateMaterial p

{-# INLINE defaultTE #-}
-- | Default texture entry for faces with no TE data.
defaultTE :: LLTextureEntry
defaultTE = LLTextureEntry
  { teID = nullUUID, teColorR = 1, teColorG = 1, teColorB = 1, teColorA = 1
  , teScaleS = 1, teScaleT = 1, teOffsetS = 0, teOffsetT = 0, teRotation = 0
  , teBump = 0, teMediaFlags = 0, teGlow = 0, teMaterialID = nullUUID }

{-# INLINE createTexturedMaterial #-}
-- | Create a material with a texture applied as albedo.
createTexturedMaterial :: TextureHandle -> IO MaterialHandle
createTexturedMaterial texH =
  alloca $ \p -> do
    poke p defaultMaterialParams
      { mpBaseColor    = (1, 1, 1, 1)  -- white tint (texture provides color)
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpDoubleSided  = True
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithUV #-}
-- | Create a textured material with UV transform from TE data.
-- Keeps white base color (no tint) — only applies UV rotation/offset/scale.
createTexturedMaterialWithUV :: TextureHandle -> LLTextureEntry -> IO MaterialHandle
createTexturedMaterialWithUV texH te =
  alloca $ \p -> do
    let fb = teGetFullbright te
        glow = teGlow te
        -- Fullbright base 1.0 (self-lit). Glow adds HDR above bloom threshold (1.0).
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = (1, 1, 1, 1)  -- white tint (same as old path)
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      -- LL xform parity (2026-06-11 45° fix): V-offset negated (V-up → V-down);
      -- rotation passed RAW — the shader's matrix is already the V-flip
      -- conjugate of LL's, so negating here rotated builders' textures the
      -- wrong way (45° rendered as 315° — yeuph's stove/sink annotations).
      , mpUVTransform = ( TextureTransform
                            (teOffsetS te, -(teOffsetT te))
                            (teScaleS te, teScaleT te)
                            (teRotation te)
                        , defaultTextureTransform
                        , defaultTextureTransform
                        , defaultTextureTransform
                        )
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithColor #-}
-- | Create a textured material with face color tint (for translucent/tinted objects).
createTexturedMaterialWithColor :: TextureHandle -> (Float,Float,Float,Float) -> Maybe LLTextureEntry -> IO MaterialHandle
createTexturedMaterialWithColor texH rgba mTE =
  alloca $ \p -> do
    let fb = maybe False teGetFullbright mTE
        glow = maybe 0 teGlow mTE
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithColorUV #-}
-- | Create a textured material with both face color and UV transform.
createTexturedMaterialWithColorUV :: TextureHandle -> (Float,Float,Float,Float) -> LLTextureEntry -> IO MaterialHandle
createTexturedMaterialWithColorUV texH rgba te =
  alloca $ \p -> do
    let fb = teGetFullbright te
        glow = teGlow te
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      , mpUVTransform = ( TextureTransform
                            (teOffsetS te, -(teOffsetT te))
                            (teScaleS te, teScaleT te)
                            (teRotation te)   -- RAW (LL parity, 45° fix)
                        , defaultTextureTransform
                        , defaultTextureTransform
                        , defaultTextureTransform
                        )
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWith #-}
-- | Unified material creation with optional alpha mask, color, and UV.
-- Used for mesh head parts (eyelash/eyebrow) that need AlphaModeMask to
-- discard transparent pixels in the forward shader.
createTexturedMaterialWith :: TextureHandle -> (Float,Float,Float,Float) -> Maybe LLTextureEntry -> Bool -> IO MaterialHandle
createTexturedMaterialWith texH color mTE useAlphaMask =
  createTexturedMaterialWith' texH color mTE useAlphaMask 0.05

{-# INLINE createTexturedMaterialWith' #-}
-- | Same as above but with explicit alpha cutoff.
createTexturedMaterialWith' :: TextureHandle -> (Float,Float,Float,Float) -> Maybe LLTextureEntry -> Bool -> Float -> IO MaterialHandle
createTexturedMaterialWith' texH color mTE useAlphaMask cutoff =
  alloca $ \p -> do
    let uvXform = case mTE of
          Just te -> ( TextureTransform
                         (teOffsetS te, -(teOffsetT te))
                         (teScaleS te, teScaleT te)
                         (-(teRotation te))
                     , defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
          Nothing -> (defaultTextureTransform, defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
        fb = maybe False teGetFullbright mTE
        glow = maybe 0 teGlow mTE
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = color
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpAlphaMode    = if useAlphaMask then AlphaModeMask else AlphaModeOpaque  -- M10: Mask (not Blend) so the cutoff-discard fires; matches engine draw_builder.cpp:545
      , mpAlphaCutoff  = cutoff
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      , mpUVTransform  = uvXform
      }
    rendererCreateMaterial p

-- | Textured material with face-color tint + an EXPLICIT shader-space UV
-- transform (the glTF/PBR path — TE scale/offset/rotation do NOT apply to a
-- PBR base-color channel; the material's own KHR transform, already converted
-- by 'khrToCenterXform', replaces them).
{-# INLINE createTexturedMaterialWithColorXform #-}
createTexturedMaterialWithColorXform
  :: TextureHandle -> (Float,Float,Float,Float) -> TextureTransform -> IO MaterialHandle
createTexturedMaterialWithColorXform texH rgba xf =
  alloca $ \p -> do
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpDoubleSided  = True
      , mpUVTransform  = (xf, defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
      }
    rendererCreateMaterial p

-- ================================================================
-- Alpha-mode-aware material variants (world foliage soft alpha-blend)
--
-- These mirror the four base creators above but accept an explicit
-- 'AlphaMode' + cutoff so the caller can route WORLD mesh foliage
-- (flowers/clover/ivy/bushes whose GLTF material declares BLEND/MASK)
-- through the engine's forward TRANSPARENT pass (Blend) or a feathered
-- cutoff-discard (Mask), instead of the deferred hard <0.01 cutout.
-- AlphaModeOpaque reproduces the base creators exactly (default for all
-- legacy callers, which keep using the unsuffixed functions).
--
-- SCOPE: callers MUST gate these to non-avatar WORLD objects only — avatar
-- attachments / clothing stay opaque (sheer-occlusion sort problem). The
-- gate lives at the call site in DrawLoopBody.getMaterialForFace''.
-- ================================================================

{-# INLINE createTexturedMaterialWithColorA #-}
-- | 'createTexturedMaterialWithColor' + explicit alpha mode/cutoff.
createTexturedMaterialWithColorA
  :: TextureHandle -> (Float,Float,Float,Float) -> Maybe LLTextureEntry
  -> AlphaMode -> Float -> IO MaterialHandle
createTexturedMaterialWithColorA texH rgba mTE amode acut =
  alloca $ \p -> do
    let fb = maybe False teGetFullbright mTE
        glow = maybe 0 teGlow mTE
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpAlphaMode    = amode
      , mpAlphaCutoff  = acut
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithUVA #-}
-- | 'createTexturedMaterialWithUV' + explicit alpha mode/cutoff.
createTexturedMaterialWithUVA
  :: TextureHandle -> LLTextureEntry -> AlphaMode -> Float -> IO MaterialHandle
createTexturedMaterialWithUVA texH te amode acut =
  alloca $ \p -> do
    let fb = teGetFullbright te
        glow = teGlow te
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = (1, 1, 1, 1)
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpAlphaMode    = amode
      , mpAlphaCutoff  = acut
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      , mpUVTransform = ( TextureTransform
                            (teOffsetS te, -(teOffsetT te))
                            (teScaleS te, teScaleT te)
                            (teRotation te)
                        , defaultTextureTransform
                        , defaultTextureTransform
                        , defaultTextureTransform
                        )
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithColorUVA #-}
-- | 'createTexturedMaterialWithColorUV' + explicit alpha mode/cutoff.
createTexturedMaterialWithColorUVA
  :: TextureHandle -> (Float,Float,Float,Float) -> LLTextureEntry
  -> AlphaMode -> Float -> IO MaterialHandle
createTexturedMaterialWithColorUVA texH rgba te amode acut =
  alloca $ \p -> do
    let fb = teGetFullbright te
        glow = teGlow te
        emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpAlphaMode    = amode
      , mpAlphaCutoff  = acut
      , mpDoubleSided  = True
      , mpFullbright   = fb
      , mpEmissive     = (emF, emF, emF)
      , mpUVTransform = ( TextureTransform
                            (teOffsetS te, -(teOffsetT te))
                            (teScaleS te, teScaleT te)
                            (teRotation te)
                        , defaultTextureTransform
                        , defaultTextureTransform
                        , defaultTextureTransform
                        )
      }
    rendererCreateMaterial p

{-# INLINE createTexturedMaterialWithColorXformA #-}
-- | 'createTexturedMaterialWithColorXform' + explicit alpha mode/cutoff.
createTexturedMaterialWithColorXformA
  :: TextureHandle -> (Float,Float,Float,Float) -> TextureTransform
  -> AlphaMode -> Float -> IO MaterialHandle
createTexturedMaterialWithColorXformA texH rgba xf amode acut =
  alloca $ \p -> do
    poke p defaultMaterialParams
      { mpBaseColor    = rgba
      , mpAlbedoTex    = texH
      , mpMetallic     = 0.0
      , mpRoughness    = 0.6
      , mpAlphaMode    = amode
      , mpAlphaCutoff  = acut
      , mpDoubleSided  = True
      , mpUVTransform  = (xf, defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
      }
    rendererCreateMaterial p

-- | THE glTF→shader UV-transform conversion (single documented choke point,
-- yeuph 2026-06-11 directive). KHR_texture_transform semantics: uv' = O +
-- R(θ)·S·uv — scale, then CCW rotation, then offset, ALL pivoted at the UV
-- ORIGIN, in raw asset UV space. Our pipeline V-flips asset UVs at parse
-- (MeshDecode.hs dequantize: (u, 1−v)) and the shader transformUV pivots at
-- CENTER (rotate→scale about 0.5). Conjugating KHR by the flip F and matching
-- the shader form gives (derivation in the 45°-diamond arc memo):
--   shader rotation = −θ
--   shader scale    = (sS, sT)            [exact when uniform or θ=0;
--                                          non-uniform+rotated approximates]
--   shader offset   = c1 − c + S·R(−θ)·c, c = (0.5, 0.5)
--   c1 = (oS − sT·sinθ, 1 − oT − sT·cosθ)
-- Identity sanity: θ=0,S=1,O=0 → offset 0. V-offset negates like the TE path.
{-# INLINE khrToCenterXform #-}
khrToCenterXform :: (Float, Float, Float, Float, Float) -> TextureTransform
khrToCenterXform (oS, oT, theta, sS, sT) =
  let c1x = oS - sT * sin theta
      c1y = 1 - oT - sT * cos theta
      -- S·R(−θ)·c with c=(0.5,0.5); R(−θ) = [[cosθ, sinθ],[−sinθ, cosθ]]
      srcX = sS * (0.5 * cos theta + 0.5 * sin theta)
      srcY = sT * (negate (0.5 * sin theta) + 0.5 * cos theta)
      offX = c1x - 0.5 + srcX
      offY = c1y - 0.5 + srcY
  in TextureTransform (offX, offY) (sS, sT) (negate theta)

{-# INLINE hasNonDefaultUV #-}
-- | Check if a TE has non-default UV transform (needs special material).
hasNonDefaultUV :: LLTextureEntry -> Bool
hasNonDefaultUV te = teScaleS te /= 1.0 || teScaleT te /= 1.0
                  || teOffsetS te /= 0.0 || teOffsetT te /= 0.0
                  || teRotation te /= 0.0

{-# INLINE hasNonDefaultColor #-}
-- | Check if a TE has non-default face color (needs color-variant material).
hasNonDefaultColor :: LLTextureEntry -> Bool
hasNonDefaultColor te = teColorR te /= 1.0 || teColorG te /= 1.0
                     || teColorB te /= 1.0 || teColorA te /= 1.0

-- | [TINT-LINEAR] opt-out, read once. Default ON; OPENGIRL_TINT_LINEAR=0 = raw tint.
{-# NOINLINE tintLinearOn #-}
tintLinearOn :: Bool
tintLinearOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TINT_LINEAR"
  pure $ case v of
    Just ('0':_) -> False
    _            -> True

{-# INLINE linearizeTint #-}
-- | Legacy TE colour is sRGB-authored, like the texel it multiplies; the texel is
-- hardware-decoded, so decode the tint too (exact sRGB EOTF, not a 2.2 power).
-- RGB only, alpha untouched; 0 and 1 pass through exactly (white faces byte-equal).
-- Must match draw_builder.cpp srgbToLinearTint. PIN: FREE.
linearizeTint :: (Float,Float,Float,Float) -> (Float,Float,Float,Float)
linearizeTint rgba@(r, g, b, a)
  | not tintLinearOn = rgba
  | otherwise        = (lin r, lin g, lin b, a)
  where
    lin c | not (c > 0) = c
          | c >= 1      = c
          | c <= 0.04045 = c / 12.92
          | otherwise   = ((c + 0.055) / 1.055) ** 2.4

{-# INLINE hasFullbrightOrGlow #-}
-- | Check if a TE has fullbright or glow (needs emissive-variant material).
hasFullbrightOrGlow :: LLTextureEntry -> Bool
hasFullbrightOrGlow te = teGetFullbright te || teGlow te > 0

{-# INLINE teFBGlowKey #-}
-- | Cache key suffix for fullbright/glow variant materials (5 bytes: 1 bool + 1 float).
teFBGlowKey :: LLTextureEntry -> BS.ByteString
teFBGlowKey te = BS.pack $ [if teGetFullbright te then 1 else 0] ++ encF32 (teGlow te)
  where
    encF32 f = let w = castFloatToWord32 f
               in [ fromIntegral w, fromIntegral (w `shiftR` 8)
                  , fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24) ]

{-# INLINE teUVKey #-}
-- | Cache key suffix for UV-variant materials (20 bytes: 5 floats).
teUVKey :: LLTextureEntry -> BS.ByteString
teUVKey te = BS.pack $ concatMap encF32
  [teScaleS te, teScaleT te, teOffsetS te, teOffsetT te, teRotation te]
  where
    encF32 f = let w = castFloatToWord32 f
               in [ fromIntegral w, fromIntegral (w `shiftR` 8)
                  , fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24) ]

{-# INLINE teColorKey #-}
-- | Cache key suffix for color-variant materials (16 bytes: 4 floats).
teColorKey :: LLTextureEntry -> BS.ByteString
teColorKey te = BS.pack $ concatMap encF32
  [teColorR te, teColorG te, teColorB te, teColorA te]
  where
    encF32 f = let w = castFloatToWord32 f
               in [ fromIntegral w, fromIntegral (w `shiftR` 8)
                  , fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24) ]

-- ================================================================
-- Material cache destroy-drain (session-17 Option E)
-- ================================================================

-- | [POOLFULL] Keep a material's number under its key. "None" (the card's pool of materials was full) is never kept:
-- it would stand for the part's finished material, and the part would stay invisible after there is room again.
rememberMaterial :: Ord k => IORef (Map.Map k MaterialHandle) -> k -> MaterialHandle -> IO ()
rememberMaterial ref key mh = when (mh /= INVALID_MATERIAL) $ modifyIORef' ref (Map.insert key mh)
{-# INLINE rememberMaterial #-}

-- | Atomically reset a MaterialHandle cache + bulk-enqueue its entries
-- for FIF-deferred render-thread-safe destruction in the engine.
--
-- Replaces the pre-session-17 pattern `writeIORef cacheRef Map.empty` which
-- leaked descriptor sets. The engine-side drain happens at frame boundary
-- after vkWaitForFences, guaranteeing the descriptors aren't in-flight on GPU.
--
-- See @resource_manager.h@ in the engine for queue semantics.
{-# INLINE queueMatCacheDestroy #-}
queueMatCacheDestroy :: IORef (Map.Map k MaterialHandle) -> IO ()
queueMatCacheDestroy ref = do
  old <- readIORef ref
  writeIORef ref Map.empty
  queueMaterialsDestroy (Map.elems old)

-- | The same queue for some materials: nothing may name them any more in the draws of the next frames.
{-# INLINE queueMaterialsDestroy #-}
queueMaterialsDestroy :: [MaterialHandle] -> IO ()
queueMaterialsDestroy handles =
  unless (null handles) $
    withArray (map (fromIntegral :: MaterialHandle -> Word64) handles) $ \ptr ->
      rendererQueueMaterialDestroyBatch ptr (fromIntegral (length handles))
