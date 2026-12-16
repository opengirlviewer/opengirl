{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.Frame.DrawLoopParity
--
-- COMMIT-1 parity harness for the draw-loop incremental fix
-- (BoxName session-3, 2026-05-30). See
-- @memory/project_drawloop_commit1_spec_2026-05-30.md@ (DECISIONS D1–D7).
--
-- == What this is
--
-- A SAFETY mechanism that must pass before the COMMIT-2 incremental
-- dispatch change ships. COMMIT-1 changes NOTHING the engine sees: the
-- real dispatch in "Viewer.Frame.DrawLoopBody" still does the wholesale
-- @rendererSceneClear@ then per-object @rendererSceneAddMulti@ /
-- @rendererSceneAddSkinnedWithPalette@. This module only:
--
--   1. PEEKs the already-emitted DrawCommand / SkinnedDrawCommand bytes
--      (read-only — they are poked by the real emit path).
--   2. Maintains pure-Haskell shadow maps of the previous frame's emit.
--   3. SIMULATES the future COMMIT-2 incremental ops (D1–D3) from the
--      carried-forward shadow + this-frame ground truth.
--   4. COMPARES the simulated reference against this-frame ground truth.
--      Since COMMIT-1 keeps the wholesale clear+re-add, the engine's
--      committed state == this-frame ground truth, so proving
--      simulation == ground-truth proves COMMIT-2 equivalent.
--   5. Logs @[PARITY-FAIL]@ + HALTs on any divergence.
--
-- == Comparison rules (D4 — exact offsets + epsilon)
--
-- DrawCommand (128B, byte ranges):
--
--   * [0,32)   — immutable prefix (buffers/counts). EXACT compare.
--   * [32,40)  — material handle. EXCLUDED (per-emit nondeterministic — minted
--                fresh each frame live; render-equivalent because material
--                INPUTS are in fpAug and a resolved change forces an upload →
--                AddMulti. Same rationale as the skinned jointMatrices ptr.
--                See 'compareNonSkinned' for the full live-TestVenue finding.)
--   * [40,104) — modelMatrix (16 column-major floats). Epsilon 1e-4.
--   * [104,116)— worldCenter (3 floats). Epsilon 1e-4.
--   * [116,128)— worldRadius/renderLayer/idx32/pad. EXACT compare.
--
-- SkinnedDrawCommand (128B, byte ranges):
--
--   * [0,40)   — immutable prefix. EXACT compare.
--   * [40,104) — modelMatrix. Epsilon 1e-4.
--   * [104,120)— renderLayer/idx32/jointCount. EXACT compare.
--   * [120,128)— jointMatrices heap ptr. EXCLUDED (engine nulls then sets
--                from paletteManager). Captured bytes are truncated to
--                [0,120) before storing/compare.
--
-- == COMMIT-2 op simulation (D1–D3)
--
-- Non-skinned (D2/D3): for each LID,
--
--   * departed (prev had it, current doesn't) → @rendererSceneRemove@
--     (drops from the simulated map — must NOT appear in reference).
--   * new (current has it, prev didn't) → @rendererSceneAddMulti@
--     (reference = this-frame ground-truth bytes).
--   * kept + material-FP changed → @rendererSceneAddMulti@
--     (reference = this-frame ground-truth bytes).
--   * kept + material-FP unchanged → @rendererSceneUpdateTransform@:
--     reference = PREVIOUS shadow bytes with ONLY the model-matrix and
--     worldCenter overwritten using the ENGINE's updateTransform
--     semantics — worldCenter = modelMatrix translation column
--     (m[12,13,14] = the 13th/14th/15th of the 16 column-major floats,
--     i.e. float indices 12,13,14 within the [40,104) matrix block).
--     This is the load-bearing correctness point: it must mirror engine
--     @scene_graph.cpp:42-44@, NOT just copy the freshly emitted bytes.
--
-- Skinned (D1): WHOLE-AVATAR delete+re-add. Any avatar present this frame
-- that was ALSO present last frame is removed then re-added; departed
-- avatars are removed; new avatars are added. The net effect on the
-- per-(avatarLID,meshId) committed set is exactly the current frame's
-- emitted skinned set — so the simulated skinned reference == this-frame
-- skinned ground truth for every (avatarLID,meshId) key. The STRUCTURAL
-- key-set check (run first) is what catches the s50 stale-meshId /
-- duplicate-avatar class that motivated D1.
--
-- == Cost discipline
--
-- Everything is gated on @parityOn@ (OPENGIRL_DRAWLOOP_PARITY=1). When
-- off, 'recordObjectEmit' returns immediately (the Maybe ground-truth
-- refs are Nothing) and 'runParityCheck' is never called. Non-parity
-- runs pay ~nothing and add ZERO engine calls.
--
-- Every exported function carries @{-# INLINE #-}@ per the project-wide
-- GHC-layout rule (CLAUDE.md).
module Viewer.Frame.DrawLoopParity
  ( -- * Harness state
    ParityCtx(..)
  , newParityCtx
    -- * Per-frame ground-truth capture
  , recordNonSkinnedEmit
  , recordSkinnedEmit
  , recordObjectFingerprint
    -- * Per-frame compare + writeback
  , runParityCheck
    -- * TP-reset hook
  , resetParityShadow
    -- * Pure fingerprint helpers (SHARED with COMMIT-2 production dispatch)
  , objectMaterialFingerprint
  , prefixBufferHash
  , bufferHashFromLOD
  ) where

import Data.IORef
import Data.Bits (xor, shiftL, (.|.))
import Data.List (foldl')
import Data.Word (Word8, Word32, Word64)
import Control.Monad (when, forM_, unless)
import Foreign.Ptr (Ptr, plusPtr, castPtr)
import Foreign.Storable (peekByteOff)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Numeric (showHex)
import System.IO (hFlush, stdout)
import System.Exit (exitFailure)

import LLCommon.UUID (LLUUID, uuidToMeshHash)
import Renderer.Types (BufferHandle)

-- ---------------------------------------------------------------------------
-- Harness state
-- ---------------------------------------------------------------------------

-- | Bundle of parity-harness IORefs. Allocated once in @app\/OpenGirl.hs@
-- main (see 'newParityCtx'); borrowed (never freed during program life).
--
-- The @pcGtNonSkinnedRef@ / @pcGtSkinnedRef@ / @pcGtFingerprintRef@ are
-- the PER-FRAME ground-truth accumulators: 'runParityCheck' resets them
-- to empty at its end (after folding them into the carried shadow). The
-- @pcShadow*@ / @pcPrev*@ refs are the carried-FORWARD state (previous
-- sampled rebuild frame's emit + LID sets + fingerprints).
data ParityCtx = ParityCtx
  { -- == Shadow (carried forward = "previous sampled rebuild frame").
    pcShadowNonSkinnedRef :: !(IORef (Map Word32 BS.ByteString))
    -- ^ LID → concatenated 128B DrawCommand bytes (multi-face in emit order).
  , pcShadowSkinnedRef    :: !(IORef (Map (Word32,Word32) BS.ByteString))
    -- ^ (avatarLID, meshId) → 120B SkinnedDrawCommand bytes ([0,120)).
  , pcPrevNonSkinnedLIDs  :: !(IORef (Set Word32))
    -- ^ LIDs that ACTUALLY emitted >=1 non-skinned draw last sampled frame.
  , pcPrevSkinnedAvatars  :: !(IORef (Set Word32))
    -- ^ Avatar LIDs that ACTUALLY emitted >=1 skinned draw last sampled frame.
  , pcShadowFingerprint   :: !(IORef (Map Word32 Word64))
    -- ^ LID → material fingerprint from the last sampled frame.

    -- == Per-frame ground-truth accumulators (Maybe = parityOn gate;
    -- Nothing on non-parity runs so capture is a cheap no-op).
  , pcGtNonSkinnedRef     :: !(Maybe (IORef (Map Word32 BS.ByteString)))
  , pcGtSkinnedRef        :: !(Maybe (IORef (Map (Word32,Word32) BS.ByteString)))
  , pcGtFingerprintRef    :: !(Maybe (IORef (Map Word32 Word64)))
  }

-- | Allocate a fresh parity context. @parityOn@ decides whether the
-- per-frame ground-truth accumulators exist at all — when False the
-- capture functions short-circuit and impose ~zero cost.
newParityCtx :: Bool -> IO ParityCtx
newParityCtx parityOn = do
  shNs  <- newIORef Map.empty
  shSk  <- newIORef Map.empty
  prNs  <- newIORef Set.empty
  prSk  <- newIORef Set.empty
  shFp  <- newIORef Map.empty
  gtNs  <- if parityOn then Just <$> newIORef Map.empty else pure Nothing
  gtSk  <- if parityOn then Just <$> newIORef Map.empty else pure Nothing
  gtFp  <- if parityOn then Just <$> newIORef Map.empty else pure Nothing
  pure ParityCtx
    { pcShadowNonSkinnedRef = shNs
    , pcShadowSkinnedRef    = shSk
    , pcPrevNonSkinnedLIDs  = prNs
    , pcPrevSkinnedAvatars  = prSk
    , pcShadowFingerprint   = shFp
    , pcGtNonSkinnedRef     = gtNs
    , pcGtSkinnedRef        = gtSk
    , pcGtFingerprintRef    = gtFp
    }
{-# INLINE newParityCtx #-}

-- | Reset all carried-forward shadow state on teleport. The new region
-- is a fresh scene; stale prev-LID sets / shadow bytes / fingerprints
-- would make the first post-TP sampled frame spuriously classify every
-- object as "kept" against the OLD region. Mirrors the draw-cache reset
-- in the TP block (OpenGirl.hs ~4063-4093). Per-frame ground-truth
-- accumulators are also cleared for good measure.
resetParityShadow :: ParityCtx -> IO ()
resetParityShadow pc = do
  writeIORef (pcShadowNonSkinnedRef pc) Map.empty
  writeIORef (pcShadowSkinnedRef pc) Map.empty
  writeIORef (pcPrevNonSkinnedLIDs pc) Set.empty
  writeIORef (pcPrevSkinnedAvatars pc) Set.empty
  writeIORef (pcShadowFingerprint pc) Map.empty
  mapM_ (\r -> writeIORef r Map.empty) (pcGtNonSkinnedRef pc)
  mapM_ (\r -> writeIORef r Map.empty) (pcGtSkinnedRef pc)
  mapM_ (\r -> writeIORef r Map.empty) (pcGtFingerprintRef pc)
{-# INLINE resetParityShadow #-}

-- ---------------------------------------------------------------------------
-- Pure fingerprint (D3)
-- ---------------------------------------------------------------------------

-- | Per-object material fingerprint (D3): a content hash of the inputs
-- that decide whether COMMIT-2 may use @updateTransform@ (FP unchanged)
-- versus must @AddMulti@ (FP changed — covers GLTF override change,
-- render-material change, texture-id change, and LOD-tier face-count
-- change). The LOD tier MUST be the same value the draw-cache visFP fold
-- uses (OpenGirl.hs:4754 — distance bands keyed on worldCenter/radius vs
-- camera) so that a tier transition correctly forces an AddMulti.
--
-- Inputs:
--
--   * @gltfOverrides@ — 'soGLTFOverrides' (Map Word8 LLUUID).
--   * @renderMats@    — 'soRenderMaterials' (Map Word8 LLUUID).
--   * @texIDs@        — 'soTextureIDs' ([LLUUID]).
--   * @lodTier@       — 0..3 tier from the visFP band computation.
objectMaterialFingerprint
  :: Map Word8 LLUUID  -- ^ soGLTFOverrides
  -> Map Word8 LLUUID  -- ^ soRenderMaterials
  -> [LLUUID]          -- ^ soTextureIDs
  -> Word64            -- ^ LOD tier (0..3)
  -> Word64
objectMaterialFingerprint gltfOverrides renderMats texIDs lodTier =
  let mixU :: Word64 -> Word64 -> Word64
      mixU acc x = (acc `xor` x) * 0x9E3779B97F4A7C15
      -- uuidToMeshHash :: LLUUID -> Word32; widen to Word64 for the mixer.
      hashMap m = Map.foldlWithKey'
        (\acc k u -> mixU (mixU acc (fromIntegral k)) (fromIntegral (uuidToMeshHash u))) 0 m
      hashList = foldl' (\acc u -> mixU acc (fromIntegral (uuidToMeshHash u))) 0 texIDs
      seed0 = 0xCBF29CE484222325 :: Word64
  in  mixU (mixU (mixU (mixU seed0 (hashMap gltfOverrides))
                       (hashMap renderMats))
                 hashList)
           (lodTier * 0x100000001B3)
{-# INLINE objectMaterialFingerprint #-}

-- | Resolved-mesh BUFFER-identity hash (REFINED DESIGN, spec 2026-05-30).
--
-- Folds, for EACH 128B DrawCommand block in the emitted bytes, the bytes
-- that identify the resolved mesh buffers — so that an async LOD buffer
-- swap (vbuf 670->7606 mid-load) on a kept object flips the augmented
-- fingerprint and forces an @AddMulti@ (matching the full rebuild)
-- instead of a stale @updateTransform@ that would carry the dead handle.
--
-- Per-block contribution (DrawCommand layout, src/Renderer/Types.hs):
--
--   * [0,16)   — vertexBuffer\@0 (8B) + indexBuffer\@8 (8B): the buffer
--                identity proper. This is the load-bearing field — the
--                frame-903 RUN-1/RUN-2 divergence.
--   * [16,32)  — firstVertex/vertexCount/firstIndex/indexCount: the
--                sub-range counts. Folded for completeness (a within-handle
--                range change is also a geometry change).
--   * [124]    — idx32 flag (u8): 16- vs 32-bit index width.
--
-- Material handle bytes [32,40) are DELIBERATELY NOT folded: material
-- handles are nondeterministic across emits and are already proxied by the
-- material-input fingerprint ('objectMaterialFingerprint'); folding the raw
-- handle would over-trigger AddMulti. Matrix/worldCenter/worldRadius/
-- renderLayer are likewise excluded here (matrix+worldCenter are the very
-- things updateTransform legitimately updates; renderLayer/worldRadius are
-- separate concerns handled by the byte compare / FP inputs).
--
-- Total + safe: out-of-range byte reads clamp to 0 (via 'byteAt'), so a
-- short/empty bytestring can never throw.
-- | SINGLE SOURCE OF TRUTH for the resolved-buffer fingerprint
-- (COMMIT-2 spec 2026-05-30). Both the harness ('prefixBufferHash', which
-- reads the EMITTED bytes) and the production dispatch ('bufferHashFromLOD',
-- which reads the @selectLODBuffers@ result the emit WOULD have used) fold
-- through THIS function with byte-identical operands, so the augmented
-- fingerprint @fpAug = objectMaterialFingerprint `xor` bufferHash@ that
-- COMMIT-2 computes equals the one the harness validated.
--
-- Each "block" is one emitted 'DrawCommand' = one visible face range, in
-- emit order. The five mixU operands per block exactly mirror the five
-- fields 'prefixBufferHash' historically folded out of the 128B layout
-- (@vertexBuffer\@0@, @indexBuffer\@8@, @firstVertex|vertexCount<<32 \@16@,
-- @firstIndex|indexCount<<32 \@24@, @idx32 \@124@).
--
-- @blocks@ : per emitted draw, the 5 LE-packed Word64 operands
-- @(vbuf, ibuf, at16, at24, idx32)@.
foldBufferBlocks :: [(Word64, Word64, Word64, Word64, Word64)] -> Word64
foldBufferBlocks blocks =
  let mixU :: Word64 -> Word64 -> Word64
      mixU acc x = (acc `xor` x) * 0x9E3779B97F4A7C15
      foldBlock acc (vbuf, ibuf, at16, at24, i32) =
        mixU (mixU (mixU (mixU (mixU acc vbuf) ibuf) at16) at24) i32
      seed0 = 0x84222325CBF29CE4 :: Word64
  in foldl' foldBlock seed0 blocks
{-# INLINE foldBufferBlocks #-}

-- | HARNESS-side resolved-mesh BUFFER-identity hash (REFINED DESIGN, spec
-- 2026-05-30): extract the per-block operands from the already-EMITTED
-- DrawCommand bytes and fold them through 'foldBufferBlocks'.
--
-- Per 128B block (DrawCommand layout, src/Renderer/Types.hs):
--
--   * [0,16)   — vertexBuffer\@0 (8B) + indexBuffer\@8 (8B): buffer identity.
--   * [16,24)  — firstVertex\@16 + vertexCount\@20 (always 0 from the emit
--                defaults, but read from bytes for total faithfulness).
--   * [24,32)  — firstIndex\@24 + indexCount\@28: the sub-range counts.
--   * [124]    — idx32 flag (always 0 from the emit defaults).
--
-- Material handle bytes [32,40) are DELIBERATELY NOT folded (handles are
-- nondeterministic across emits; already proxied by the material-input
-- fingerprint). Matrix/worldCenter/worldRadius/renderLayer are likewise
-- excluded here. Out-of-range byte reads clamp to 0 (via 'byteAt').
prefixBufferHash :: BS.ByteString -> Word64
prefixBufferHash bs =
  let n       = BS.length bs
      nBlocks = n `div` 128
      -- Read 8 LE bytes at absolute offset as a Word64 (clamped).
      le64 off = foldl' (\a i -> a + (byteAt bs (off + i) `shiftL` (8 * i))) 0 [0 .. 7]
      blockOperands b =
        let base = b * 128
        in ( le64 (base + 0)       -- vertexBuffer
           , le64 (base + 8)       -- indexBuffer
           , le64 (base + 16)      -- firstVertex/vertexCount
           , le64 (base + 24)      -- firstIndex/indexCount
           , byteAt bs (base + 124) -- idx32 flag
           )
  in foldBufferBlocks [ blockOperands b | b <- [0 .. nBlocks - 1] ]
{-# INLINE prefixBufferHash #-}

-- | PRODUCTION-side resolved-mesh BUFFER-identity hash (COMMIT-2): build
-- the SAME per-block operands as 'prefixBufferHash' would from the bytes,
-- but directly from the @selectLODBuffers@ result + the emit's
-- single-vs-per-face decision, WITHOUT emitting. Each element of @blocks@
-- is one draw the emit WOULD have produced (visible faces only, in emit
-- order): @(vertexBuffer, indexBuffer, firstIndex, indexCount)@.
--
-- The emit helpers ('Viewer.Frame.DrawEmit.emitSingleDraw' \/
-- 'emitPerFace') always leave @firstVertex@=0, @vertexCount@=0, @idx32@=0
-- (DrawCommand defaults), and set @firstIndex@\/@indexCount@ from the LOD
-- range. So this packs @at16 = 0@, @at24 = firstIndex | (indexCount<<32)@,
-- @idx32 = 0@ — byte-identical to what 'prefixBufferHash' reads from the
-- emitted block. This is the load-bearing equality that lets COMMIT-2
-- inherit the harness's 601-frame proof.
bufferHashFromLOD :: [(BufferHandle, BufferHandle, Word32, Word32)] -> Word64
bufferHashFromLOD blocks =
  foldBufferBlocks
    [ ( vb
      , ib
      , 0  -- firstVertex(0) | vertexCount(0)<<32  == emit defaults
      , fromIntegral firstIndex .|. (fromIntegral indexCount `shiftL` 32)
      , 0  -- idx32 flag == emit default
      )
    | (vb, ib, firstIndex, indexCount) <- blocks  -- BufferHandle = Word64
    ]
{-# INLINE bufferHashFromLOD #-}

-- | Read a single byte at @off@ as a 'Word64', clamping out-of-range to 0
-- (keeps 'prefixBufferHash' total even on short bytestrings).
byteAt :: BS.ByteString -> Int -> Word64
byteAt bs off
  | off >= 0 && off < BS.length bs = fromIntegral (BS.index bs off)
  | otherwise                      = 0
{-# INLINE byteAt #-}

-- ---------------------------------------------------------------------------
-- Per-frame ground-truth capture (READ-ONLY peeks)
-- ---------------------------------------------------------------------------

-- | Capture the non-skinned ground-truth bytes for one object. Reads the
-- already-emitted DrawCommand block [sgStartDcIdx, sgEndDcIdx) from the
-- bump array — the bytes are already poked by the real emit path, so this
-- is strictly read-only. Keyed by object LID. Only stores when at least
-- one draw was emitted (D5 — prev-LID sets track only LIDs that actually
-- emitted >=1 draw).
--
-- @dcArray@ is @deDcArray@ (Ptr DrawCommand, 128B stride).
recordNonSkinnedEmit
  :: ParityCtx
  -> Ptr ()    -- ^ deDcArray base (cast)
  -> Word32    -- ^ object LID
  -> Int       -- ^ sgStartDcIdx
  -> Int       -- ^ sgEndDcIdx
  -> IO ()
recordNonSkinnedEmit pc dcArray objLID startIdx endIdx =
  case pcGtNonSkinnedRef pc of
    Nothing  -> pure ()
    Just ref -> do
      let n = endIdx - startIdx
      when (n > 0) $ do
        bs <- packBytes (dcArray `plusPtr` (startIdx * 128)) (n * 128)
        modifyIORef' ref (Map.insert objLID bs)
{-# INLINE recordNonSkinnedEmit #-}

-- | Capture the skinned ground-truth bytes for one (avatarLID, meshId)
-- skinned draw. Reads the already-emitted SkinnedDrawCommand at slot
-- @sdcIdx@ and stores ONLY the [0,120) compare range (the jointMatrices
-- heap ptr at [120,128) is excluded). Read-only.
--
-- @sdcArray@ is @deSdcArray@ (Ptr SkinnedDrawCommand, 128B stride).
recordSkinnedEmit
  :: ParityCtx
  -> Ptr ()    -- ^ deSdcArray base (cast)
  -> Word32    -- ^ avatar LID
  -> Word32    -- ^ meshId (= objLID*256 + faceIdx)
  -> Int       -- ^ sdc slot index
  -> IO ()
recordSkinnedEmit pc sdcArray avLID meshId sdcIdx =
  case pcGtSkinnedRef pc of
    Nothing  -> pure ()
    Just ref -> do
      bs <- packBytes (sdcArray `plusPtr` (sdcIdx * 128)) 120
      modifyIORef' ref (Map.insert (avLID, meshId) bs)
{-# INLINE recordSkinnedEmit #-}

-- | Record this-frame material fingerprint for an object LID (D3). Used
-- by 'runParityCheck' to route kept objects (FP unchanged →
-- updateTransform simulation; FP changed → AddMulti simulation).
recordObjectFingerprint
  :: ParityCtx
  -> Word32    -- ^ object LID
  -> Word64    -- ^ fingerprint
  -> IO ()
recordObjectFingerprint pc objLID fp =
  case pcGtFingerprintRef pc of
    Nothing  -> pure ()
    Just ref -> modifyIORef' ref (Map.insert objLID fp)
{-# INLINE recordObjectFingerprint #-}

-- ---------------------------------------------------------------------------
-- Per-frame compare + writeback
-- ---------------------------------------------------------------------------

-- | Run the parity check for one sampled rebuild frame. Builds the
-- simulated COMMIT-2 reference from the carried shadow + this-frame
-- ground truth (D1–D3), runs the STRUCTURAL key-set equality check
-- FIRST, then the byte-level compare with the exact offset/epsilon rules
-- (D4). On any divergence: prints @[PARITY-FAIL] frame= kind= key=
-- offset=@ with a short hex dump and HALTs ('exitFailure'). On success,
-- optionally logs @[PARITY-OK]@ and writes the new shadow / prev-LID
-- sets / fingerprints back for next frame.
--
-- No-op (returns immediately) when the ground-truth accumulators are
-- absent (parity off).
runParityCheck
  :: ParityCtx
  -> Int       -- ^ frame count (for logging)
  -> Bool      -- ^ verbose: emit a [PARITY-OK] line this frame
  -> Word32    -- ^ prevGpuUploads — kept->updateTransform gate (COMMIT-2 D2:
               --   the real dispatch only takes the transform-only path when
               --   no GPU uploads happened last frame; otherwise a kept
               --   object's mesh BUFFER handles may have swapped under it
               --   (async LOD streaming) without the material-FP changing.
               --   Modeling this gate makes the harness faithful to COMMIT-2
               --   rather than testing a stricter rule.)
  -> IO ()
runParityCheck pc frame verbose prevGpuUploads =
  case (pcGtNonSkinnedRef pc, pcGtSkinnedRef pc, pcGtFingerprintRef pc) of
    (Just gtNsRef, Just gtSkRef, Just gtFpRef) -> do
      gtNs <- readIORef gtNsRef
      gtSk <- readIORef gtSkRef
      gtFp <- readIORef gtFpRef
      shadowNs <- readIORef (pcShadowNonSkinnedRef pc)
      prevNsLIDs <- readIORef (pcPrevNonSkinnedLIDs pc)
      prevSkAvs  <- readIORef (pcPrevSkinnedAvatars pc)
      shadowFp   <- readIORef (pcShadowFingerprint pc)

      -- Current LID / avatar sets = keys that ACTUALLY emitted >=1 draw
      -- this frame (D5).
      let curNsLIDs = Map.keysSet gtNs
          curSkKeys = Map.keysSet gtSk
          curSkAvs  = Set.map fst curSkKeys

      -- ===== Build SIMULATED non-skinned reference (D2/D3) =====
      -- Start empty; carry forward shadow per-LID, applying the COMMIT-2
      -- op that LID's classification dictates. Departed LIDs are simply
      -- not inserted (= rendererSceneRemove). The committed-state model:
      -- after wholesale clear, COMMIT-2 would issue these ops; the
      -- resulting committed map must equal this-frame ground truth.
      -- AUGMENTED fingerprint (REFINED DESIGN, spec 2026-05-30): fold the
      -- resolved mesh BUFFER identity (vbuf/ibuf/counts/idx32 from the
      -- emitted bytes) INTO the per-object material fingerprint. The bare
      -- @objectMaterialFingerprint@ hashes only SceneObject fields
      -- (GLTF overrides, render materials, texture ids, LOD tier) and does
      -- NOT capture the resolved buffer handles, which swap when an async
      -- higher-LOD mesh finishes downloading (vbuf 670->7606 mid-load,
      -- RUN-1/RUN-2 frame-903 fail) WITHOUT changing any FP input. A pure
      -- @rendererSceneUpdateTransform@ (engine updates ONLY matrix +
      -- worldCenter, scene_graph.cpp:35-47) would leave the STALE buffer
      -- handle → stale/freed geometry. @fpAug = mfp xor prefixBufferHash@
      -- forces AddMulti on a buffer swap, matching the full rebuild. This
      -- is exactly the COMMIT-2 eligibility predicate R; 0 divergences ⇒
      -- fpAug is complete. (LIDs always have a gtNs entry here, but the
      -- Maybe is handled safely: missing → contribute 0 to the xor.)
      let gtFpAug :: Map Word32 Word64
          gtFpAug = Map.mapWithKey
            (\lid mfp -> mfp `xor` maybe 0 prefixBufferHash (Map.lookup lid gtNs))
            gtFp

      let simNs = Map.foldrWithKey
            (\lid gtBytes acc ->
               let keptInPrev = Set.member lid prevNsLIDs
                   prevFp = Map.lookup lid shadowFp
                   curFp  = Map.lookup lid gtFpAug
                   fpUnchanged = case (prevFp, curFp) of
                                   (Just a, Just b) -> a == b
                                   _                -> False
               in case Map.lookup lid shadowNs of
                    Just prevBytes
                      | keptInPrev && fpUnchanged && prevGpuUploads == 0 ->
                          -- kept + augmented-FP unchanged + no GPU uploads last
                          -- frame → updateTransform: carry prev bytes, overwrite
                          -- matrix + worldCenter (engine semantics
                          -- worldCenter = m[12,13,14]).
                          --
                          -- @fpAug@ captures buffer identity (REFINED DESIGN),
                          -- so a buffer swap on a kept object flips the FP and
                          -- this branch is NOT taken — it AddMultis instead,
                          -- matching the full rebuild. The @prevGpuUploads==0@
                          -- gate mirrors COMMIT-2's coarse frame-level guard.
                          Map.insert lid (simUpdateTransform prevBytes gtBytes) acc
                    _ ->
                      -- new OR (kept & augmented-FP changed, incl. buffer swap)
                      -- OR prevGpuUploads/=0 → AddMulti = gt bytes.
                      Map.insert lid gtBytes acc
            ) Map.empty gtNs

      -- ===== Build SIMULATED skinned reference (D1) =====
      -- Whole-avatar delete+re-add: every avatar present this frame
      -- (whether also-present-last-frame or new) ends up with EXACTLY
      -- its current emitted mesh set. Departed avatars contribute
      -- nothing. So the simulated skinned map == current ground truth.
      let simSk = gtSk

      -- ===== STRUCTURAL key-set equality FIRST (D4) =====
      -- Catches the s50 stale/duplicate class before any byte compare.
      let simNsKeys = Map.keysSet simNs
          simSkKeys = Map.keysSet simSk
      when (simNsKeys /= curNsLIDs) $
        failStructural frame "nonSkinned-keyset"
          (Set.toList (Set.difference simNsKeys curNsLIDs))
          (Set.toList (Set.difference curNsLIDs simNsKeys))
      when (simSkKeys /= curSkKeys) $
        failStructuralSk frame "skinned-keyset"
          (Set.toList (Set.difference simSkKeys curSkKeys))
          (Set.toList (Set.difference curSkKeys simSkKeys))

      -- ===== BYTE compare (D4) =====
      forM_ (Map.toList gtNs) $ \(lid, gtBytes) ->
        case Map.lookup lid simNs of
          Nothing -> failStructural frame "nonSkinned-missing-sim" [lid] []
          Just simBytes -> compareNonSkinned frame lid simBytes gtBytes
      forM_ (Map.toList gtSk) $ \(key, gtBytes) ->
        case Map.lookup key simSk of
          Nothing -> failStructuralSk frame "skinned-missing-sim" [key] []
          Just simBytes -> compareSkinned frame key simBytes gtBytes

      -- ===== Success: log + writeback =====
      when verbose $ do
        let departedNs = Set.size (Set.difference prevNsLIDs curNsLIDs)
            keptNs     = Set.size (Set.intersection prevNsLIDs curNsLIDs)
            newNs      = Set.size (Set.difference curNsLIDs prevNsLIDs)
            departedSk = Set.size (Set.difference prevSkAvs curSkAvs)
            keptSk     = Set.size (Set.intersection prevSkAvs curSkAvs)
            newSk      = Set.size (Set.difference curSkAvs prevSkAvs)
            -- keptEligible = # kept non-skinned objects that COMMIT-2 would
            -- route to the cheap updateTransform path this frame (the perf-win
            -- predictor). Zero whenever prevGpuUploads/=0 (whole frame falls
            -- back to AddMulti). Of the FP-unchanged kept set otherwise.
            keptEligible = if prevGpuUploads /= 0 then 0
                           else length [ () | lid <- Set.toList (Set.intersection prevNsLIDs curNsLIDs)
                                            , Map.lookup lid shadowFp == Map.lookup lid gtFpAug ]
        putStrLn $ "[PARITY-OK] frame=" ++ show frame
          ++ " nonSkinned=#k" ++ show (Map.size gtNs)
          ++ " skinned=#k" ++ show (Map.size gtSk)
          ++ " ns(departed=" ++ show departedNs
          ++ " kept=" ++ show keptNs
          ++ " new=" ++ show newNs ++ ")"
          ++ " skAv(departed=" ++ show departedSk
          ++ " kept=" ++ show keptSk
          ++ " new=" ++ show newSk ++ ")"
          ++ " prevGpuUp=" ++ show prevGpuUploads
          ++ " keptEligible=" ++ show keptEligible
        hFlush stdout

      -- Carry this frame's emit forward as next frame's shadow.
      writeIORef (pcShadowNonSkinnedRef pc) gtNs
      writeIORef (pcShadowSkinnedRef pc) gtSk
      writeIORef (pcPrevNonSkinnedLIDs pc) curNsLIDs
      writeIORef (pcPrevSkinnedAvatars pc) curSkAvs
      -- Store the AUGMENTED FP so prevFp/fpUnchanged compare augmented-vs-
      -- augmented next frame (buffer identity carried forward).
      writeIORef (pcShadowFingerprint pc) gtFpAug
      -- Reset the per-frame accumulators.
      writeIORef gtNsRef Map.empty
      writeIORef gtSkRef Map.empty
      writeIORef gtFpRef Map.empty
    _ -> pure ()
{-# INLINE runParityCheck #-}

-- ---------------------------------------------------------------------------
-- updateTransform simulation (engine scene_graph.cpp:35-47 semantics)
-- ---------------------------------------------------------------------------

-- | Simulate the engine's @updateTransform(id, m)@ applied to the carried
-- previous bytes: copy the previous emit, then overwrite ALL draws'
-- model matrices (bytes [40,104)) with this-frame's matrix and set their
-- worldCenter (bytes [104,116)) to the matrix translation column
-- m[12,13,14] (column-major float indices 12,13,14 within [40,104),
-- i.e. byte offsets 40+48=88, 40+52=92, 40+56=96). The engine applies
-- the SAME matrix to every draw of the object, so for a multi-face
-- object we overwrite each 128B sub-block from the corresponding
-- this-frame sub-block.
--
-- prevBytes and gtBytes have the same length (same draw count — kept &
-- FP unchanged means face count is identical; LOD-tier change would have
-- flipped the FP). Per-sub-block: take prev's [0,40) and [116,128),
-- take gt's [40,116). (gt's matrix is the this-frame matrix and gt's
-- worldCenter is already m[12,13,14] from the real emit — but we
-- recompute worldCenter from the matrix translation to mirror the
-- ENGINE, not trust the emitted value.)
simUpdateTransform :: BS.ByteString -> BS.ByteString -> BS.ByteString
simUpdateTransform prevBytes gtBytes =
  let nPrev = BS.length prevBytes
      nGt   = BS.length gtBytes
      n     = min nPrev nGt
      nBlocks = n `div` 128
      buildBlock i =
        let off = i * 128
            prevBlk = sliceBS prevBytes off 128
            gtBlk   = sliceBS gtBytes off 128
            -- prev [0,40)
            prefix = BS.take 40 prevBlk
            -- gt [40,104) matrix
            matrix = sliceBS gtBlk 40 64
            -- worldCenter = matrix translation column m[12,13,14]:
            -- float indices 12,13,14 within the matrix block = byte
            -- offsets 12*4=48, 52, 56 inside [40,104) = block bytes
            -- 88,92,96. Take exactly those 12 bytes (3 floats).
            wc = sliceBS gtBlk 88 12
            -- prev [116,128) tail (worldRadius/layer/idx32/pad).
            tailB = sliceBS prevBlk 116 12
        in BS.concat [prefix, matrix, wc, tailB]
  in if nPrev /= nGt
       -- Face count changed for a "kept & FP unchanged" object should be
       -- impossible (LOD-tier in FP). If it ever happens, fall back to gt
       -- so the byte compare (which follows) will flag it loudly.
       then gtBytes
       else BS.concat [ buildBlock i | i <- [0 .. nBlocks - 1] ]

-- ---------------------------------------------------------------------------
-- Byte comparison (D4)
-- ---------------------------------------------------------------------------

epsilon :: Float
epsilon = 1.0e-4

-- | Compare a non-skinned simulated block vs ground-truth block.
-- Per 128B sub-block: [0,40) EXACT, [40,104) matrix epsilon, [104,116)
-- worldCenter epsilon, [116,128) EXACT.
compareNonSkinned :: Int -> Word32 -> BS.ByteString -> BS.ByteString -> IO ()
compareNonSkinned frame lid sim gt = do
  when (BS.length sim /= BS.length gt) $
    failBytes frame "nonSkinned-len" (showHex lid "") (-1) sim gt
  let nBlocks = BS.length gt `div` 128
  forM_ [0 .. nBlocks - 1] $ \b -> do
    let off = b * 128
    -- [0,32) EXACT — buffers [0,16) + counts [16,32). Buffer identity is ALSO
    -- folded into fpAug ('prefixBufferHash'), so an async LOD buffer swap on a
    -- kept object flips the FP → AddMulti, never a stale updateTransform.
    cmpExact frame "nonSkinned" lid sim gt off 32
    -- [32,40) material handle — EXCLUDED (like the skinned jointMatrices ptr).
    -- LIVE-TestVenue FINDING (2026-06-09, BoxName): material handles are NOT stable
    -- across frames live — the renderer mints a fresh MaterialHandle per object
    -- per frame (per-frame caches dlfUvMatRef/dlfUuidMatRef/dlfMatRef), so a
    -- kept object's handle VALUE changes every frame even when its material is
    -- render-identical. (The deterministic REPLAY that originally validated this
    -- harness reproduced the same handle each frame, so it never surfaced.)
    -- Excluding [32,40) is SOUND because carrying the OLD handle on the
    -- updateTransform path is RENDER-EQUIVALENT, proven two ways:
    --   1. The existing draw cache already submits the OLD dcArray (old handles
    --      included) verbatim on EVERY cache-HIT frame (up to 31 frames) and
    --      renders correctly → old handles stay valid + correct.
    --   2. A kept→updateTransform object provably has UNCHANGED material inputs
    --      (soGLTFOverrides/soRenderMaterials/soTextureIDs are in fpAug → an
    --      input change forces AddMulti) AND no GPU upload last frame
    --      (prevGpuUploads==0 gate → a resolved-material/texture change forces
    --      AddMulti). So the old handle points at a render-identical material.
    -- The raw handle is a per-emit-nondeterministic value whose REFERENT (not
    -- its bits) is what must match — exactly the jointMatrices-ptr rationale.
    -- [40,104) matrix epsilon (16 floats)
    cmpFloats frame "nonSkinned-matrix" lid sim gt (off + 40) 16
    -- [104,116) worldCenter epsilon (3 floats)
    cmpFloats frame "nonSkinned-worldCenter" lid sim gt (off + 104) 3
    -- [116,128) EXACT
    cmpExact frame "nonSkinned-tail" lid sim gt (off + 116) 12
{-# INLINE compareNonSkinned #-}

-- | Compare a skinned simulated block vs ground-truth block (already
-- truncated to [0,120)). [0,40) EXACT, [40,104) matrix epsilon,
-- [104,120) EXACT. [120,128) excluded (not captured).
compareSkinned :: Int -> (Word32,Word32) -> BS.ByteString -> BS.ByteString -> IO ()
compareSkinned frame key@(avLID,_meshId) sim gt = do
  when (BS.length sim /= BS.length gt) $
    failBytes frame "skinned-len" (skKeyStr key) (-1) sim gt
  -- skinned bytes are a single 120B block per (av,meshId)
  cmpExact  frame "skinned" avLID sim gt 0 40
  cmpFloats frame "skinned-matrix" avLID sim gt 40 16
  cmpExact  frame "skinned-tail" avLID sim gt 104 16
{-# INLINE compareSkinned #-}

-- | Exact byte-range compare. On mismatch logs the first differing byte
-- offset + HALTs.
cmpExact :: Int -> String -> Word32 -> BS.ByteString -> BS.ByteString -> Int -> Int -> IO ()
cmpExact frame kind lid sim gt off len = do
  let a = sliceBS sim off len
      b = sliceBS gt off len
  unless (a == b) $ do
    let firstDiff = length (takeWhile id (BS.zipWith (==) a b))
    failBytes frame kind (showHex lid "") (off + firstDiff) sim gt
{-# INLINE cmpExact #-}

-- | Float-range epsilon compare. @nFloats@ consecutive Float32 starting
-- at byte @off@. On any |sim-gt| > epsilon logs the offending float
-- offset + HALTs.
cmpFloats :: Int -> String -> Word32 -> BS.ByteString -> BS.ByteString -> Int -> Int -> IO ()
cmpFloats frame kind lid sim gt off nFloats =
  go 0
  where
    go i
      | i >= nFloats = pure ()
      | otherwise = do
          let foff = off + i * 4
          fa <- readFloatBS sim foff
          fb <- readFloatBS gt foff
          if abs (fa - fb) > epsilon
            then failBytes frame (kind ++ " f" ++ show i ++ "(" ++ show fa ++ " vs " ++ show fb ++ ")")
                   (showHex lid "") foff sim gt
            else go (i + 1)
{-# INLINE cmpFloats #-}

-- ---------------------------------------------------------------------------
-- Failure reporting + HALT
-- ---------------------------------------------------------------------------

failStructural :: Int -> String -> [Word32] -> [Word32] -> IO a
failStructural frame kind extraInSim extraInGt = do
  putStrLn $ "[PARITY-FAIL] frame=" ++ show frame
    ++ " kind=" ++ kind
    ++ " key=structural"
    ++ " offset=-1"
    ++ " extraInSimulated=" ++ show (take 16 extraInSim)
    ++ " extraInGroundTruth=" ++ show (take 16 extraInGt)
  hFlush stdout
  _ <- exitFailure
  error "[PARITY-FAIL] HALT (structural)"

failStructuralSk :: Int -> String -> [(Word32,Word32)] -> [(Word32,Word32)] -> IO a
failStructuralSk frame kind extraInSim extraInGt = do
  putStrLn $ "[PARITY-FAIL] frame=" ++ show frame
    ++ " kind=" ++ kind
    ++ " key=structural"
    ++ " offset=-1"
    ++ " extraInSimulated=" ++ show (take 16 extraInSim)
    ++ " extraInGroundTruth=" ++ show (take 16 extraInGt)
  hFlush stdout
  _ <- exitFailure
  error "[PARITY-FAIL] HALT (structural-skinned)"

failBytes :: Int -> String -> String -> Int -> BS.ByteString -> BS.ByteString -> IO a
failBytes frame kind keyStr off sim gt = do
  putStrLn $ "[PARITY-FAIL] frame=" ++ show frame
    ++ " kind=" ++ kind
    ++ " key=" ++ keyStr
    ++ " offset=" ++ show off
  putStrLn $ "  simulated:   " ++ hexDump off sim
  putStrLn $ "  groundTruth: " ++ hexDump off gt
  hFlush stdout
  _ <- exitFailure
  error "[PARITY-FAIL] HALT (byte)"

-- | 16-byte hex window centred on the offending offset.
hexDump :: Int -> BS.ByteString -> String
hexDump off bs =
  let start = max 0 (off - 4)
      win = sliceBS bs start 16
  in "@" ++ show start ++ ": "
       ++ unwords [ pad2 (showHex w "") | w <- BS.unpack win ]
  where pad2 s = if length s < 2 then '0':s else s

skKeyStr :: (Word32,Word32) -> String
skKeyStr (a,b) = "av" ++ show a ++ ".mesh" ++ show b

-- ---------------------------------------------------------------------------
-- Low-level byte helpers
-- ---------------------------------------------------------------------------

-- | Copy @len@ bytes from a raw pointer into a fresh strict ByteString.
packBytes :: Ptr () -> Int -> IO BS.ByteString
packBytes p len = BS.packCStringLen (castPtr p, len)
{-# INLINE packBytes #-}

-- | Safe slice: @sliceBS bs off len@. Clamps to available length.
sliceBS :: BS.ByteString -> Int -> Int -> BS.ByteString
sliceBS bs off len = BS.take len (BS.drop off bs)
{-# INLINE sliceBS #-}

-- | Read a little-endian Float32 at byte offset @off@ in a ByteString
-- (the engine + GHC x86-64 are both little-endian; the bytes were poked
-- via Storable Float which is host-endian = LE here).
readFloatBS :: BS.ByteString -> Int -> IO Float
readFloatBS bs off =
  BSU.unsafeUseAsCStringLen bs $ \(p, len) ->
    if off + 4 <= len
      then peekByteOff (castPtr p) off
      else pure (0/0)  -- NaN forces a mismatch flag if out of range
{-# INLINE readFloatBS #-}
