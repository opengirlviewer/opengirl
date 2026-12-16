{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
-- | Viewer.Frame.DrawEmit
--
-- Phase 0F Wave 2 extraction (2026-05-27) — surgical reduction of the
-- per-object draw loop body in @app\/OpenGirl.hs@. Extracts the
-- /unconditional/ inner per-face / per-object emit helpers (the
-- functions that write 'DrawCommand' \/ 'SkinnedDrawCommand' entries
-- into the FFI bump arrays for the renderer to consume each frame).
--
-- == Scope of this wave
--
-- Wave 2 extracts the four /unbranched/ emit helpers:
--
--   * @emitSingleDraw@   — single static \/ opaque draw
--   * @emitPerFace@      — per-face static \/ opaque draws
--   * @emitSkinnedSingle@ — single skinned (identity palette)
--   * @emitSkinnedPerFace@ — per-face skinned (identity palette)
--
-- The four /classifier-coupled/ helpers
-- (@emitSkinnedSingle'@, @emitSkinnedPerFace'@, @unitFallback@,
-- and the avatar-root helpers @findAvatarParent@ \/ @avatarRootM44@ \/
-- @avatarTexV@ \/ @resolveBakedTex@) are NOT extracted here because
-- their closure surfaces span the visibility-classifier predicates
-- (@isNonSentinel@, @isBodyDetail@, @isMeshHeadPart@,
-- @isMeshClothing@) plus the diagnostic-log infrastructure
-- (@diagOn@, @tpDiagFire@, @settleNow@, frame counters). Wave 3 will
-- carve those out as part of the outer DrawLoop iterator extraction
-- where the classifier predicates can be moved together with the
-- branch logic that consumes them.
--
-- == /Critical landmines — DO NOT RE-INTRODUCE/
--
-- > **Visibility classifier UNTOUCHED.** The predicates
-- > 'isNonSentinel', 'isBodyDetail', 'isMeshHeadPart',
-- > 'isMeshClothing' are computed at the call site in
-- > @app\/OpenGirl.hs@ and never reach this module. Sclera fix lives
-- > in c8778c8 and must be preserved verbatim. See
-- > @<repo>\/CLAUDE.md@ "CRITICAL — Do NOT reintroduce these bugs".
--
-- > **'crashPhasePtr' diagnostic pokes preserved verbatim.** The
-- > 'deDrawCrashRef' field is the @drawCrashRef :: IORef String@
-- > consumed by the @pokeDrawCrash@ helper in @app\/OpenGirl.hs@.
-- > Every call site that previously poked the @"DC-S"@, @"DC-F"@,
-- > @"SDC-S"@, @"SDC-F"@ section markers writes the same string shape
-- > here. CLAUDE.md: "DO NOT remove crashPhasePtr poke calls — they're
-- > crash diagnostics."
--
-- > **'paletteInvalidQueueRef' is NOT read or written by this module.**
-- > Carried forward from Wave 1's PaletteEngine extraction: palette
-- > buffers are freed on the render thread only. This module only
-- > reads 'PaletteEngineCtx' for 'peBonePalettePtr' (a pointer; no
-- > free); it does not allocate or free palette state.
--
-- > **No 'forkIO' anywhere.** Draw emission is render-thread-only.
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@. This is required
-- by the project-wide module extraction rule
-- (@<repo>\/CLAUDE.md@): @"Module extraction REQUIRES INLINE pragmas
-- on all exported functions — GHC binary layout sensitivity breaks TP
-- without them."@ These per-face per-object emit functions sit in the
-- hottest loop of the renderer; missing INLINE here would constitute
-- a catastrophic allocation regression.
--
module Viewer.Frame.DrawEmit
  ( -- * Context (stable across-frame state)
    DrawEmitCtx(..)
  , newDrawEmitCtx

    -- * Per-object arguments (loop-iteration values)
  , PerObjectArgs(..)
  , PerObjectFns(..)

    -- * Static \/ opaque emitters
  , emitSingleDraw
  , emitPerFace

    -- * Skinned (identity-palette) emitters
  , emitSkinnedSingle
  , emitSkinnedPerFace

    -- * Diagnostic helper (re-exported for call-site reuse)
  , PokeDrawCrash
  ) where

import Foreign.Ptr (Ptr, ptrToWordPtr)
import Foreign.Storable (peek, poke, pokeElemOff)
import Data.IORef
import Data.Word (Word32)
import Control.Monad (when, forM_)
import System.IO (hFlush, stdout)
import Linear (M44)

import Renderer.Types
  ( DrawCommand(..), SkinnedDrawCommand(..)
  , RenderLayer(..)
  , defaultDrawCommand, defaultSkinnedDrawCommand
  , BufferHandle, MaterialHandle
  )
import Viewer.Skinning.PaletteEngine (PaletteEngineCtx(..))

-- ---------------------------------------------------------------------------
-- | The 'pokeDrawCrash' callback shape carried forward from
-- @app\/OpenGirl.hs@. Marks the current emit section + object so that
-- if a crash hits inside one of the @pokeElemOff dcArray@ /
-- @pokeElemOff sdcArray@ writes the @drawCrashRef@ IORef carries
-- enough context to identify the offending object.
--
-- Signature: @section -> objLID -> objMeshStr -> faceIdx -> dcIdx -> sdcIdx -> IO ()@
type PokeDrawCrash =
  String -> Word32 -> String -> Int -> Int -> Int -> IO ()

-- ---------------------------------------------------------------------------
-- DrawEmitCtx
-- ---------------------------------------------------------------------------

-- | Bundle of stable across-frame state used by the draw-emit helpers.
-- Allocated once in 'main' (see 'newDrawEmitCtx'); never freed during
-- the program's lifetime.
--
-- All 'Ptr' fields are /borrowed/ — they point at FFI bump-allocator
-- buffers owned by @app\/OpenGirl.hs@. 'DrawEmitCtx' does NOT free
-- them. The two 'IORef' fields are also /borrowed/.
--
-- The 'depCtx' field bundles the dependency on Wave 1's
-- 'PaletteEngineCtx' so that 'emitSkinnedSingle' \/ 'emitSkinnedPerFace'
-- can read the 159-joint identity bone palette pointer.
data DrawEmitCtx = DrawEmitCtx
  { -- | Wave 1 dependency: provides 'peBonePalettePtr' for non-baked
    -- sentinel skinned draws (the identity palette path).
    depCtx        :: !PaletteEngineCtx
    -- | Per-frame draw command bump array.
  , deDcArray     :: !(Ptr DrawCommand)
    -- | Per-frame skinned draw command bump array.
  , deSdcArray    :: !(Ptr SkinnedDrawCommand)
    -- | Per-draw hover-hash array (Word32 per slot, parallels deDcArray).
  , deHashArray   :: !(Ptr Word32)
    -- | Per-skinned-draw hover-hash array.
  , deSkinnedHashArray :: !(Ptr Word32)
    -- | Bump index for deDcArray. Incremented after each successful
    -- emit. Cleared at frame start.
  , deDcIdxPtr    :: !(Ptr Int)
    -- | Bump index for deSdcArray.
  , deSdcIdxPtr   :: !(Ptr Int)
    -- | Upper bound on deDcArray slot index.
  , deMaxDraws    :: !Int
    -- | Upper bound on deSdcArray slot index.
  , deMaxSkinnedDraws :: !Int
    -- | Per-object angular-velocity recording. The draw loop appends
    -- @(objLID, dcIdx)@ for every emitted draw whose object (or
    -- ancestor) has nonzero angular velocity, so the post-loop pass
    -- can patch in the per-instance rotation tick.
  , deAngVelRecsRef :: !(IORef [(Word32, Int)])
    -- | Diagnostic marker IORef written by 'PokeDrawCrash'. Read by
    -- the crash dumper. DO NOT REMOVE — CLAUDE.md "DO NOT remove
    -- crashPhasePtr poke calls — they're crash diagnostics."
  , deDrawCrashRef  :: !(IORef String)
  }

-- | Construct a fresh 'DrawEmitCtx'. All inputs are /borrowed/ — the
-- caller retains ownership and is responsible for freeing the FFI
-- pointers + IORefs at shutdown.
--
-- Wire order matches the corresponding allocations in
-- @app\/OpenGirl.hs@ main.
newDrawEmitCtx
  :: PaletteEngineCtx
  -> Ptr DrawCommand
  -> Ptr SkinnedDrawCommand
  -> Ptr Word32
  -> Ptr Word32
  -> Ptr Int
  -> Ptr Int
  -> Int
  -> Int
  -> IORef [(Word32, Int)]
  -> IORef String
  -> IO DrawEmitCtx
newDrawEmitCtx peCtx dcA sdcA hashA sHashA dcIx sdcIx mxD mxSD avRef crashRef =
  pure $ DrawEmitCtx
    { depCtx              = peCtx
    , deDcArray           = dcA
    , deSdcArray          = sdcA
    , deHashArray         = hashA
    , deSkinnedHashArray  = sHashA
    , deDcIdxPtr          = dcIx
    , deSdcIdxPtr         = sdcIx
    , deMaxDraws          = mxD
    , deMaxSkinnedDraws   = mxSD
    , deAngVelRecsRef     = avRef
    , deDrawCrashRef      = crashRef
    }
{-# INLINE newDrawEmitCtx #-}

-- ---------------------------------------------------------------------------
-- Per-object arguments (loop-iteration values)
-- ---------------------------------------------------------------------------

-- | The raw per-object data the emit helpers need to fill the
-- 'DrawCommand' \/ 'SkinnedDrawCommand' record fields. Recomputed
-- once per iteration of the @forM_ drawLoopList@ body in
-- @app\/OpenGirl.hs@.
data PerObjectArgs = PerObjectArgs
  { -- | LocalID of the current 'SceneObject'.
    poObjLID       :: !Word32
    -- | First-8-chars rendering of the soMeshID UUID (or @"no-mesh"@).
    -- Used only by the 'PokeDrawCrash' callback.
  , poObjMeshStr   :: !String
    -- | Per-object hover-hash (UUID CRC32, 0→1 sentinel). All draws
    -- emitted for this object share the same hash so hover-highlight
    -- treats the whole object as a unit.
  , poObjHoverHash :: !Word32
    -- | Whether this object OR any ancestor has nonzero angular velocity.
    -- When true, every emit records @(objLID, dcIdx)@ into
    -- 'deAngVelRecsRef' for post-loop per-instance rotation patching.
  , poObjHasAngVel :: !Bool
    -- | World-space model matrix (already transposed into M44 form by
    -- 'buildModelMatrix' at the call site).
  , poObjModelMatrix :: !(M44 Float)
    -- | World-space center (x,y,z).
  , poObjWorldCenter :: !(Float, Float, Float)
    -- | World-space bounding-sphere radius.
  , poObjWorldRadius :: !Float
  }

-- | The pre-computed per-iteration /callbacks/ the emit helpers
-- close over. Built once per object in @app\/OpenGirl.hs@ from the
-- texFaces \/ texIDs \/ getMaterialForFace'' chain (which has a
-- large transitive closure over render-mats, GLTF overrides,
-- texture-handle caches, etc., kept inline in main).
data PerObjectFns = PerObjectFns
  { -- | @faceInvisible fi@ — true when the face should be skipped
    -- entirely. Combines alpha\<0.01, IMG_TRANSPARENT \/ IMG_ALPHA_GRAD
    -- texture, and \"object-level black\" heuristic.
    poFaceInvisible    :: Int -> Bool
    -- | @layerForFace fi@ — RenderTransparent for alpha\<1.0, else
    -- RenderOpaque. Routes draws between the deferred pipeline (opaque)
    -- and the forward transparent pipeline.
  , poLayerForFace     :: Int -> RenderLayer
    -- | @getMaterialForFace fi@ — looks up or creates the
    -- 'MaterialHandle' for face @fi@. The full body lives at the call
    -- site (giant closure over GLTF caches, texture caches, alpha-mask
    -- flags, fullbright/glow paths, etc.) — exposed here as an IO
    -- callback to keep the extraction surface manageable.
  , poGetMaterialForFace :: Int -> IO MaterialHandle
    -- | 'PokeDrawCrash' callback bound for this iteration. Identical
    -- to the top-level @pokeDrawCrash@ from main; threaded explicitly
    -- so the module need not depend on the diag-log infrastructure.
  , poPokeDrawCrash    :: PokeDrawCrash
  }

-- ---------------------------------------------------------------------------
-- Static \/ opaque emitters
-- ---------------------------------------------------------------------------

-- | Single-draw static emit. Writes one 'DrawCommand' covering the
-- whole mesh (no per-face split). Used when the mesh has \<= 1
-- submesh range OR when all faces share the same texture +
-- no per-face materials.
--
-- Verbatim port of the @emitSingleDraw@ @let@-binding that lived at
-- @app\/OpenGirl.hs:5815@ pre-extraction.
emitSingleDraw
  :: DrawEmitCtx
  -> PerObjectArgs
  -> PerObjectFns
  -> BufferHandle    -- ^ vertex buffer
  -> BufferHandle    -- ^ index buffer
  -> Word32          -- ^ total index count
  -> IO ()
emitSingleDraw DrawEmitCtx{..} PerObjectArgs{..} PerObjectFns{..}
               vb ib totalIdxCount = do
  when (not (poFaceInvisible 0)) $ do
    idx <- peek deDcIdxPtr
    when (idx < deMaxDraws) $ do
      -- Validate buffer handles and index count
      when (vb == 0 || ib == 0) $ do
        putStrLn $ "!!! DC-INVALID obj=" ++ show poObjLID
          ++ " vb=" ++ show vb ++ " ib=" ++ show ib
        hFlush stdout
      when (totalIdxCount > 1000000 || totalIdxCount == 0) $ do
        putStrLn $ "!!! DC-BADCOUNT obj=" ++ show poObjLID
          ++ " idxCount=" ++ show totalIdxCount
        hFlush stdout
      sdcCur <- peek deSdcIdxPtr
      poPokeDrawCrash "DC-S" poObjLID poObjMeshStr 0 idx sdcCur
      mat <- poGetMaterialForFace 0
      let (wcx, wcy, wcz) = poObjWorldCenter
      pokeElemOff deDcArray idx $ defaultDrawCommand
        { dcVertexBuffer = vb
        , dcIndexBuffer  = ib
        , dcFirstIndex   = 0
        , dcIndexCount   = totalIdxCount
        , dcMaterial     = mat
        , dcModelMatrix  = poObjModelMatrix
        , dcWorldCenter  = (wcx, wcy, wcz)
        , dcWorldRadius  = poObjWorldRadius
        , dcRenderLayer  = poLayerForFace 0
        }
      pokeElemOff deHashArray idx poObjHoverHash
      poke deDcIdxPtr (idx + 1)
      when poObjHasAngVel $
        modifyIORef' deAngVelRecsRef ((poObjLID, idx) :)
{-# INLINE emitSingleDraw #-}

-- | Per-face static emit. Writes one 'DrawCommand' per submesh range
-- (each with its own face material). Used when the mesh has >1 submesh
-- range AND faces differ in texture / per-face materials.
--
-- Verbatim port of @emitPerFace@ at @app\/OpenGirl.hs:5845@.
emitPerFace
  :: DrawEmitCtx
  -> PerObjectArgs
  -> PerObjectFns
  -> BufferHandle    -- ^ vertex buffer
  -> BufferHandle    -- ^ index buffer
  -> [(Int, Int)]    -- ^ submesh ranges (startIdx, idxCount)
  -> IO ()
emitPerFace DrawEmitCtx{..} PerObjectArgs{..} PerObjectFns{..}
            vb ib faces =
  forM_ (zip [0..] faces) $ \(fi, (startIdx, idxCount)) -> do
    when (not (poFaceInvisible fi)) $ do
      idx <- peek deDcIdxPtr
      when (idx < deMaxDraws) $ do
        sdcCur <- peek deSdcIdxPtr
        poPokeDrawCrash "DC-F" poObjLID poObjMeshStr fi idx sdcCur
        mat <- poGetMaterialForFace fi
        let (wcx, wcy, wcz) = poObjWorldCenter
        pokeElemOff deDcArray idx $ defaultDrawCommand
          { dcVertexBuffer = vb
          , dcIndexBuffer  = ib
          , dcFirstIndex   = fromIntegral startIdx
          , dcIndexCount   = fromIntegral idxCount
          , dcMaterial     = mat
          , dcModelMatrix  = poObjModelMatrix
          , dcWorldCenter  = (wcx, wcy, wcz)
          , dcWorldRadius  = poObjWorldRadius
          , dcRenderLayer  = poLayerForFace fi
          }
        pokeElemOff deHashArray idx poObjHoverHash
        poke deDcIdxPtr (idx + 1)
        when poObjHasAngVel $
          modifyIORef' deAngVelRecsRef ((poObjLID, idx) :)
{-# INLINE emitPerFace #-}

-- ---------------------------------------------------------------------------
-- Skinned (identity-palette) emitters — read 'peBonePalettePtr' from
-- the bundled 'PaletteEngineCtx'. These run for skinned meshes whose
-- baked-texture-classification has NOT yet been computed; the call
-- site picks between this path and the 'rigged-baked-resolved path
-- (left inline in main for Wave 3) based on the rigged-mesh branch.
-- ---------------------------------------------------------------------------

-- | Single-draw skinned emit. Identity palette path (uses
-- 'peBonePalettePtr' from the bundled 'PaletteEngineCtx').
--
-- Verbatim port of @emitSkinnedSingle@ at @app\/OpenGirl.hs:5909@.
emitSkinnedSingle
  :: DrawEmitCtx
  -> PerObjectArgs
  -> PerObjectFns
  -> Int             -- ^ numBones
  -> M44 Float       -- ^ skinned model matrix (avatar root)
  -> BufferHandle    -- ^ vertex buffer
  -> BufferHandle    -- ^ index buffer
  -> Word32          -- ^ total index count
  -> IO ()
emitSkinnedSingle DrawEmitCtx{..} PerObjectArgs{..} PerObjectFns{..}
                  numBones smm vb ib totalIdxCount = do
  when (not (poFaceInvisible 0)) $ do
    idx <- peek deSdcIdxPtr
    when (idx < deMaxSkinnedDraws) $ do
      when (vb == 0 || ib == 0) $ do
        putStrLn $ "!!! SDC-INVALID obj=" ++ show poObjLID
          ++ " vb=" ++ show vb ++ " ib=" ++ show ib
        hFlush stdout
      dcCur <- peek deDcIdxPtr
      poPokeDrawCrash "SDC-S" poObjLID poObjMeshStr 0 dcCur idx
      mat <- poGetMaterialForFace 0
      pokeElemOff deSdcArray idx $ defaultSkinnedDrawCommand
        { sdcVertexBuffer  = vb
        , sdcIndexBuffer   = ib
        , sdcFirstIndex    = 0
        , sdcIndexCount    = totalIdxCount
        , sdcMaterial      = mat
        , sdcModelMatrix   = smm
        , sdcRenderLayer   = RenderOpaque
        , sdcJointCount    = fromIntegral numBones
        , sdcJointMatrices = ptrToWordPtr (peBonePalettePtr depCtx)
        }
      pokeElemOff deSkinnedHashArray idx poObjHoverHash
      poke deSdcIdxPtr (idx + 1)
{-# INLINE emitSkinnedSingle #-}

-- | Per-face skinned emit. Verbatim port of @emitSkinnedPerFace@ at
-- @app\/OpenGirl.hs:5933@.
emitSkinnedPerFace
  :: DrawEmitCtx
  -> PerObjectArgs
  -> PerObjectFns
  -> Int             -- ^ numBones
  -> M44 Float       -- ^ skinned model matrix
  -> BufferHandle    -- ^ vertex buffer
  -> BufferHandle    -- ^ index buffer
  -> [(Int, Int)]    -- ^ submesh ranges
  -> IO ()
emitSkinnedPerFace DrawEmitCtx{..} PerObjectArgs{..} PerObjectFns{..}
                   numBones smm vb ib faces =
  forM_ (zip [0..] faces) $ \(fi, (startIdx, idxCount)) -> do
    when (not (poFaceInvisible fi)) $ do
      idx <- peek deSdcIdxPtr
      when (idx < deMaxSkinnedDraws) $ do
        dcCur <- peek deDcIdxPtr
        poPokeDrawCrash "SDC-F" poObjLID poObjMeshStr fi dcCur idx
        mat <- poGetMaterialForFace fi
        pokeElemOff deSdcArray idx $ defaultSkinnedDrawCommand
          { sdcVertexBuffer  = vb
          , sdcIndexBuffer   = ib
          , sdcFirstIndex    = fromIntegral startIdx
          , sdcIndexCount    = fromIntegral idxCount
          , sdcMaterial      = mat
          , sdcModelMatrix   = smm
          , sdcRenderLayer   = RenderOpaque
          , sdcJointCount    = fromIntegral numBones
          , sdcJointMatrices = ptrToWordPtr (peBonePalettePtr depCtx)
          }
        pokeElemOff deSkinnedHashArray idx poObjHoverHash
        poke deSdcIdxPtr (idx + 1)
{-# INLINE emitSkinnedPerFace #-}
